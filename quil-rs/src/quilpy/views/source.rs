//! Describe where a mapping view gets its data, by implementing [`MappingSource`].
//!
//! A source says _how_ to read from (and, for [`MutableMappingSource`], write to)
//! a collection owned by a Python object of type [`MappingSource::Owner`].
//! It is passed to [`MappingOf::new`](super::MappingOf::new) or
//! [`MutableMappingOf::new`](super::MutableMappingOf::new),
//! along with the owner.
//!
//! Prefer, in order:
//!
//! 1. [`IndexMapSource`], for a collection that is just an [`IndexMap`] field of the owner;
//! 2. a type of your own that implements the trait (the method names and signatures document themselves,
//!    and it can hold any state it needs); or
//! 3. [`FnSource`], to build a read-only source from three closures.

use std::hash::Hash;
use std::marker::PhantomData;

use indexmap::IndexMap;
use pyo3::{conversion::FromPyObjectOwned, prelude::*, PyClass};

/// How to read a mapping from data held by an `Owner`.
///
/// Keys must have a stable order so that they can be looked up by position;
/// see the [module documentation](super::mapping) for details.
pub(crate) trait MappingSource: Send + Sync + 'static {
    /// The type of the Python object that holds the data.
    type Owner: PyClass + Sync;
    /// The type of the keys, both returned to Python and extracted from Python for lookups.
    type Key: for<'py> IntoPyObject<'py> + for<'py> FromPyObjectOwned<'py> + Send + 'static;
    /// The type of the values returned to Python.
    type Value: for<'py> IntoPyObject<'py> + Send;

    /// The number of entries.
    fn len(&self, owner: &Self::Owner) -> usize;

    /// The value for a key, or `None` if there is no such entry.
    fn get(&self, owner: &Self::Owner, key: &Self::Key) -> Option<Self::Value>;

    /// The key at the given position (counting from zero), or `None` if past the end.
    fn key_at(&self, owner: &Self::Owner, position: usize) -> Option<Self::Key>;
}

/// How to modify a mapping held by an `Owner`, in addition to reading it.
///
/// The owner is mutably borrowed (at runtime) for each call,
/// and keys and values are converted before it is borrowed.
pub(crate) trait MutableMappingSource: MappingSource {
    /// The type that Python values are converted to when they are inserted.
    type Input: for<'py> FromPyObjectOwned<'py>;

    /// Set all of a batch of entries.
    ///
    /// Implementations must validate the whole batch (for instance, that each value
    /// agrees with its key) before changing anything, so that the update is atomic.
    fn insert(&self, owner: &mut Self::Owner, pairs: Vec<(Self::Key, Self::Input)>)
        -> PyResult<()>;

    /// Remove an entry (preserving the order of the others), returning its value if it had one.
    ///
    /// Returns an error only if creating the value to return fails.
    fn remove(&self, owner: &mut Self::Owner, key: &Self::Key) -> PyResult<Option<Self::Value>>;
}

/// Marker for the types a [`FnSource`] is over, without owning any of them.
type Types<T, K, V> = fn(&T) -> (K, V);

/// A read-only source built from three closures.
///
/// This is for one-off cases where a dedicated type would be more ceremony than it's worth.
pub(crate) struct FnSource<T, K, V, L, G, N> {
    len: L,
    get: G,
    key_at: N,
    types: PhantomData<Types<T, K, V>>,
}

impl<T, K, V, L, G, N> FnSource<T, K, V, L, G, N>
where
    L: Fn(&T) -> usize,
    G: Fn(&T, &K) -> Option<V>,
    N: Fn(&T, usize) -> Option<K>,
{
    /// Create a source from functions that return the number of entries,
    /// the value for a key, and the key at a position, respectively.
    pub(crate) fn new(len: L, get: G, key_at: N) -> Self {
        Self {
            len,
            get,
            key_at,
            types: PhantomData,
        }
    }
}

impl<T, K, V, L, G, N> MappingSource for FnSource<T, K, V, L, G, N>
where
    T: PyClass + Sync,
    K: for<'py> IntoPyObject<'py> + for<'py> FromPyObjectOwned<'py> + Send + 'static,
    V: for<'py> IntoPyObject<'py> + Send + 'static,
    L: Fn(&T) -> usize + Send + Sync + 'static,
    G: Fn(&T, &K) -> Option<V> + Send + Sync + 'static,
    N: Fn(&T, usize) -> Option<K> + Send + Sync + 'static,
{
    type Owner = T;
    type Key = K;
    type Value = V;

    fn len(&self, owner: &T) -> usize {
        (self.len)(owner)
    }

    fn get(&self, owner: &T, key: &K) -> Option<V> {
        (self.get)(owner, key)
    }

    fn key_at(&self, owner: &T, position: usize) -> Option<K> {
        (self.key_at)(owner, position)
    }
}

/// Shared and mutable access to a field of type `M` of an owner of type `T`.
///
/// Create one with [`field!`](crate::quilpy::views::field).
pub(crate) struct Field<T, M> {
    pub(crate) get: fn(&T) -> &M,
    pub(crate) get_mut: fn(&mut T) -> &mut M,
}

/// Create a [`Field`], for example `field!(Program: frames.frames)`.
macro_rules! field {
    ($owner:ty: $($path:tt)+) => {
        $crate::quilpy::views::source::Field {
            get: |owner: &$owner| &owner.$($path)+,
            get_mut: |owner: &mut $owner| &mut owner.$($path)+,
        }
    };
}
pub(crate) use field;

/// A mutable source for an [`IndexMap<K, S>`] field of an owner.
///
/// Values are stored as `S` but are presented to Python as `V` and received from it as `VI`
/// (for instance, a `MemoryRegion` is presented as a `Declaration`, which includes its name).
///
/// * `map` is the field, as made by [`field!`](crate::quilpy::views::field).
/// * `view` converts a stored value (and its key) to the value shown to Python.
/// * `store` converts a value received from Python (and its key) to the stored value,
///   and is where to check that a value's own name matches its key.
///   It is called for every entry of a batch before any is stored.
pub(crate) struct IndexMapSource<T, K, S, V, VI> {
    pub(crate) map: Field<T, IndexMap<K, S>>,
    pub(crate) view: fn(&K, &S) -> V,
    pub(crate) store: fn(&K, VI) -> PyResult<S>,
}

impl<T, K, S, V, VI> MappingSource for IndexMapSource<T, K, S, V, VI>
where
    T: PyClass + Sync,
    K: for<'py> IntoPyObject<'py>
        + for<'py> FromPyObjectOwned<'py>
        + Hash
        + Eq
        + Clone
        + Send
        + 'static,
    S: 'static,
    V: for<'py> IntoPyObject<'py> + Send + 'static,
    VI: 'static,
{
    type Owner = T;
    type Key = K;
    type Value = V;

    fn len(&self, owner: &T) -> usize {
        (self.map.get)(owner).len()
    }

    fn get(&self, owner: &T, key: &K) -> Option<V> {
        (self.map.get)(owner)
            .get(key)
            .map(|value| (self.view)(key, value))
    }

    fn key_at(&self, owner: &T, position: usize) -> Option<K> {
        (self.map.get)(owner)
            .get_index(position)
            .map(|(key, _)| key.clone())
    }
}

impl<T, K, S, V, VI> MutableMappingSource for IndexMapSource<T, K, S, V, VI>
where
    T: PyClass + Sync,
    K: for<'py> IntoPyObject<'py>
        + for<'py> FromPyObjectOwned<'py>
        + Hash
        + Eq
        + Clone
        + Send
        + 'static,
    S: 'static,
    V: for<'py> IntoPyObject<'py> + Send + 'static,
    VI: for<'py> FromPyObjectOwned<'py> + 'static,
{
    type Input = VI;

    fn insert(&self, owner: &mut T, pairs: Vec<(K, VI)>) -> PyResult<()> {
        let entries = pairs
            .into_iter()
            .map(|(key, value)| {
                let value = (self.store)(&key, value)?;
                Ok((key, value))
            })
            .collect::<PyResult<Vec<_>>>()?;
        (self.map.get_mut)(owner).extend(entries);
        Ok(())
    }

    fn remove(&self, owner: &mut T, key: &K) -> PyResult<Option<V>> {
        Ok((self.map.get_mut)(owner)
            .shift_remove(key)
            .map(|value| (self.view)(key, &value)))
    }
}
