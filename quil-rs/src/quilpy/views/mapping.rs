//! Create and manipulate live `collections.abc.Mapping`/`MutableMapping` views exposed to Python.
//!
//! This is the mapping counterpart to [`super::sequence`]:
//! [`MappingOf`] and [`MutableMappingOf`] allow functions to wrap closures
//! that read from (and write to) a collection owned by some Python object
//! and send them to Python via the [`Mapping`] and [`MutableMapping`] classes.
//! See the [parent module's](super) documentation for
//! the details of runtime borrow checking and of the owner types supported;
//! the same [`BorrowMode`] machinery is used here.
//!
//! # Required Interface
//!
//! A [`MappingOf`] is a read-only view, created from the owner and a [`MappingSource`],
//! which provides
//!
//! * `len`, the number of entries in the collection,
//! * `get`, the value for a key, or `None` if there is no such entry, and
//! * `key_at`, the key at a position, used for iteration; see below.
//!
//! A [`MutableMappingOf`] allows mutation and needs a [`MutableMappingSource`],
//! which additionally provides
//!
//! * `insert`, which sets all of a batch of `(key, value)` pairs, and
//! * `remove`, which removes an entry and returns its value if it had one
//!   (or an error, if creating the value to return fails).
//!
//! See [`super::source`] for ready-made sources for common cases.
//!
//! # Liveness and Iteration
//!
//! Unlike the [`super::sequence::SequenceOf`] and [`super::sequence::MutableSequenceOf`] types,
//! these views are always live, as there is limited room for optimization for static mappings.
//!
//! Iteration is not live: we can't derive an iterator from the underlying collection
//! because we can't (safely) keep it borrowed when we return control to Python.
//! Instead, an iterator tracks its own position, and the way it does so depends on the [`Keys`]
//! given when the view was created:
//!
//! * [`Keys::positional`] is for collections with a stable order that can be indexed (such as `IndexMap`).
//!   The iterator remembers an index and asks for the key at that index each time it advances,
//!   so it needs no memory of its own and no `O(n)` copy of the keys.
//!   This is the preferred strategy.
//! * [`Keys::snapshot`] works for any collection, including unordered ones (such as `HashMap`).
//!   The keys are copied when iteration starts, and the iterator walks through that copy.
//!
//! The behavior of iteration when the collection is modified concurrently
//! (including through the view itself) is **unspecified and subject to change**.
//! Currently, the positional strategy may skip a key (if an earlier one is removed) and sees keys added
//! at the end, while the snapshot strategy skips keys removed after iteration begins
//! and does not see keys added afterwards.
//! Views returned by `values()` and `items()` may raise `KeyError`
//! if an entry is removed between iteration and lookup,
//! but callers should not rely on any of this;
//! a future strategy may instead raise an error, as Python's built-in `dict` does.
//!
//! # Ordering
//!
//! Positional keys are only meaningful if the order of the collection is stable
//! and the same each time it is read. Don't use them for hash-based collections.
//!
//! Mappings over ordered collections (such as `IndexMap`) must preserve the order of the remaining entries
//! when one is removed, as Python's `dict` does (use `IndexMap::shift_remove`, not `swap_remove`),
//! even though that is `O(n)`; the order may be significant, for example when it determines
//! the order in which definitions are written as Quil.
//!
//! # Mutability and Invariants
//!
//! The indexing/`get` methods on these classes return **a new Python object** for each value,
//! not a reference to the underlying data, so the returned object cannot be modified in-place.
//! This is the same restriction we see elsewhere with PyO3 bindings,
//! and applies to [`super::sequence::SequenceOf`] and [`super::sequence::MutableSequenceOf`] as well.
//!
//! For a mapping, it's not uncommon for the collection's keys to be derived from values,
//! such as a `d: dict[str, V]` where `d[k].name == k` is an invariant of the collection.
//! For mutable mappings, you must decide what to do for `d["foo"] = V(name="bar")`:
//! - reject the value because it doesn't match the key, or
//! - remove the old key and insert a new one.
//!
//! You must enforce the invariant in `insert`.
//! It receives the whole batch, so it can validate every pair before changing anything,
//! keeping update operations themselves atomic.
//! If you choose to remove old keys and insert new ones, it can be done atomically,
//! but may confuse Python users, since the following code would be valid:
//!
//! ```python
//! d = {"foo": V(name="foo")}
//! d["foo"] = V(name="bar")
//! assert "foo" not in d
//! assert "bar" in d
//! assert d["bar"].name == "bar"
//! ```
//!
//! On the other hand, if you choose to reject values in order to maintain the invariant,
//! users will need to remove the old key and insert a new one;
//! they'll need to handle atomicity themselves, but it'll be more explicit and less surprising.
//!
//! A future implementation may provide methods/types to help make this distinction clearer,
//! or to offer atomic replacement methods.
//!
//! Python keys that cannot be converted to the target key type are treated as absent for lookups
//! (so `KeyError` or `False` rather than `TypeError`), as they would for a `dict`.
//! A `KeyError` raised for a missing key (by lookups, `del`, and `pop`) carries that key.
//!
//! Keys and values passed to mutating methods are converted before the owner is borrowed,
//! and a conversion error will result in an early return, leaving the collection unchanged.

use std::marker::PhantomData;
use std::sync::Arc;

use pyo3::{
    conversion::FromPyObjectOwned,
    exceptions::{PyKeyError, PyStopIteration, PyTypeError},
    prelude::*,
    pyclass::boolean_struct::False,
    types::{PyDict, PyTuple},
    IntoPyObjectExt, PyClass, PyClassInitializer,
};

#[cfg(feature = "stubs")]
use pyo3_stub_gen::{
    derive::{gen_stub_pyclass, gen_stub_pymethods},
    runtime::PyRuntimeType,
    PyStubType, TypeInfo,
};

use super::borrow::BorrowMode;
use super::source::{MappingSource, MutableMappingSource};

/// Returns the number of entries.
type LenFn = dyn for<'py> Fn(Python<'py>) -> PyResult<usize> + Send + Sync;

/// Returns the value for a key, or `None` if there is no such entry (or the key is invalid).
type GetFn =
    dyn for<'py> Fn(Python<'py>, &Bound<'py, PyAny>) -> PyResult<Option<Py<PyAny>>> + Send + Sync;

/// Returns the current keys.
type KeysFn = dyn for<'py> Fn(Python<'py>) -> PyResult<Vec<Py<PyAny>>> + Send + Sync;

/// Returns the key at a position, or `None` if there is none.
type NthKeyFn = dyn for<'py> Fn(Python<'py>, usize) -> PyResult<Option<Py<PyAny>>> + Send + Sync;

/// Sets every `(key, value)` pair, or none of them if any is invalid.
type InsertFn =
    dyn for<'py> Fn(Python<'py>, Vec<(Py<PyAny>, Py<PyAny>)>) -> PyResult<()> + Send + Sync;

/// Removes an entry, returning its value if there was one.
type RemoveFn =
    dyn for<'py> Fn(Python<'py>, &Bound<'py, PyAny>) -> PyResult<Option<Py<PyAny>>> + Send + Sync;

/// Register the `Mapping` and `MutableMapping` classes with the `collections.abc` classes.
///
/// This should be called once during module initialization,
/// after the classes have been added to the module.
pub(crate) fn register_abcs(py: Python<'_>) -> PyResult<()> {
    let abc = py.import("collections.abc")?;
    abc.getattr("Mapping")?
        .call_method1("register", (py.get_type::<Mapping>(),))?;
    abc.getattr("MutableMapping")?
        .call_method1("register", (py.get_type::<MutableMapping>(),))?;
    Ok(())
}

/// Collect the `(key, value)` pairs of a Python mapping or of an iterable of pairs,
/// as `dict.update` does.
pub(crate) fn collect_pairs<'py>(
    other: &Bound<'py, PyAny>,
) -> PyResult<Vec<(Bound<'py, PyAny>, Bound<'py, PyAny>)>> {
    let mut pairs = Vec::new();
    if other.hasattr("keys")? {
        for key in other.call_method0("keys")?.try_iter()? {
            let key = key?;
            let value = other.get_item(&key)?;
            pairs.push((key, value));
        }
    } else {
        for pair in other.try_iter()? {
            pairs.push(pair?.extract()?);
        }
    }
    Ok(pairs)
}

/// Gets all of the keys of a `T` at once.
type AllKeysFn<T, K> = dyn Fn(&T) -> Vec<K> + Send + Sync;

/// Gets the key of a `T` at a position.
type NthKeyOfFn<T, K> = dyn Fn(&T, usize) -> Option<K> + Send + Sync;

/// The entries of a Python mapping (or iterable of pairs), as `dict.update` accepts them,
/// extracted eagerly as the given key and value types.
///
/// Because they are extracted before a function body runs, nothing is borrowed while they are,
/// so it is safe for the entries to come from a view of the same owner.
pub(crate) struct KVPairs<K, V>(pub(crate) Vec<(K, V)>);

impl<'a, 'py, K, V> FromPyObject<'a, 'py> for KVPairs<K, V>
where
    K: FromPyObjectOwned<'py>,
    V: FromPyObjectOwned<'py>,
{
    type Error = PyErr;

    fn extract(obj: Borrowed<'a, 'py, PyAny>) -> PyResult<Self> {
        collect_pairs(&obj)?
            .into_iter()
            .map(|(key, value)| {
                Ok((
                    key.extract::<K>().map_err(Into::into)?,
                    value.extract::<V>().map_err(Into::into)?,
                ))
            })
            .collect::<PyResult<Vec<_>>>()
            .map(Self)
    }
}

#[cfg(feature = "stubs")]
impl<K: PyStubType, V: PyStubType> PyStubType for KVPairs<K, V> {
    fn type_input() -> TypeInfo {
        abc_mapping_type_info::<K, V>("Mapping")
    }

    fn type_output() -> TypeInfo {
        abc_mapping_type_info::<K, V>("Mapping")
    }
}

#[cfg(feature = "stubs")]
impl<K, V> PyRuntimeType for KVPairs<K, V> {
    fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
        py.import("collections.abc")?.getattr("Mapping")
    }
}

/// How the keys of a mapping owned by a `T` are obtained for iteration.
///
/// See the module documentation for the details and tradeoffs of each strategy.
pub(crate) enum Keys<T, K> {
    /// Get all of the keys at once, when iteration starts.
    Snapshot(Box<AllKeysFn<T, K>>),
    /// Get the key at a position, for collections that are ordered and indexable.
    Positional(Box<NthKeyOfFn<T, K>>),
}

impl<T, K> Keys<T, K> {
    /// Copy all of the keys when iteration starts. This works for any collection.
    pub(crate) fn snapshot(keys: impl Fn(&T) -> Vec<K> + Send + Sync + 'static) -> Self {
        Self::Snapshot(Box::new(keys))
    }

    /// Get the key at a given position (counting from zero) in a stable order.
    pub(crate) fn positional(nth: impl Fn(&T, usize) -> Option<K> + Send + Sync + 'static) -> Self {
        Self::Positional(Box::new(nth))
    }
}

impl<T, K> Keys<T, K>
where
    T: PyClass + Sync,
    <T as PyClass>::Frozen: BorrowMode,
    K: for<'py> IntoPyObject<'py> + Send + 'static,
{
    pub(super) fn into_source(self, owner: &Bound<'_, T>) -> KeySource {
        let owner = owner.clone().unbind();
        match self {
            Self::Snapshot(keys) => KeySource::Snapshot(Arc::new(move |py: Python<'_>| {
                <T::Frozen as BorrowMode>::with(py, &owner, |obj| keys(obj))?
                    .into_iter()
                    .map(|key| key.into_py_any(py))
                    .collect()
            })),
            Self::Positional(nth) => {
                KeySource::Positional(Arc::new(move |py: Python<'_>, position: usize| {
                    <T::Frozen as BorrowMode>::with(py, &owner, |obj| nth(obj, position))?
                        .map(|key| key.into_py_any(py))
                        .transpose()
                }))
            }
        }
    }
}

/// How a [`Mapping`] gets the keys to iterate over.
#[derive(Clone)]
pub(super) enum KeySource {
    /// Get all of the keys at once, when iteration starts.
    Snapshot(Arc<KeysFn>),
    /// Get one key at a time by position.
    Positional(Arc<NthKeyFn>),
}

impl KeySource {
    /// The current keys.
    pub(super) fn snapshot(&self, py: Python<'_>) -> PyResult<Vec<Py<PyAny>>> {
        match self {
            Self::Snapshot(keys) => keys(py),
            Self::Positional(nth) => {
                let mut keys = Vec::new();
                while let Some(key) = nth(py, keys.len())? {
                    keys.push(key);
                }
                Ok(keys)
            }
        }
    }

    pub(super) fn cursor(&self, py: Python<'_>) -> PyResult<KeyCursor> {
        Ok(match self {
            Self::Snapshot(_) => KeyCursor::Snapshot {
                keys: self.snapshot(py)?,
                position: 0,
            },
            Self::Positional(nth) => KeyCursor::Positional {
                nth: Arc::clone(nth),
                position: 0,
            },
        })
    }
}

/// The state of an in-progress iteration over a [`Mapping`]'s keys.
pub(super) enum KeyCursor {
    Snapshot {
        keys: Vec<Py<PyAny>>,
        position: usize,
    },
    Positional {
        nth: Arc<NthKeyFn>,
        position: usize,
    },
}

impl KeyCursor {
    /// The next candidate key.
    ///
    /// If [`Self::may_be_stale`], the key may have since been removed from the mapping.
    pub(super) fn next_key(&mut self, py: Python<'_>) -> PyResult<Option<Py<PyAny>>> {
        match self {
            Self::Snapshot { keys, position } => {
                let Some(key) = keys.get(*position) else {
                    return Ok(None);
                };
                *position += 1;
                Ok(Some(key.clone_ref(py)))
            }
            Self::Positional { nth, position } => {
                let key = nth(py, *position)?;
                if key.is_some() {
                    *position += 1;
                }
                Ok(key)
            }
        }
    }

    /// Whether keys from [`Self::next_key`] must be checked against the mapping.
    pub(super) fn may_be_stale(&self) -> bool {
        matches!(self, Self::Snapshot { .. })
    }

    /// An upper bound on the number of keys left, given the current length of the mapping.
    pub(super) fn remaining(&self, len: usize) -> usize {
        match self {
            Self::Snapshot { keys, position } => keys.len().saturating_sub(*position),
            Self::Positional { position, .. } => len.saturating_sub(*position),
        }
    }

    pub(super) fn traverse(
        &self,
        visit: &::pyo3::PyVisit<'_>,
    ) -> Result<(), ::pyo3::PyTraverseError> {
        match self {
            Self::Snapshot { keys, .. } => keys.iter().try_for_each(|key| visit.call(key)),
            Self::Positional { .. } => Ok(()),
        }
    }
}

/// An internal Rust type that provides a live, read-only view of a mapping
/// over data owned by a Python object.
///
/// `K` and `V` are the types of the keys and values returned to Python,
/// and are used only for type stub generation.
pub(crate) struct MappingOf<K, V> {
    mapping: Mapping,
    types: PhantomData<(K, V)>,
}

impl<K, V> MappingOf<K, V>
where
    K: for<'py> IntoPyObject<'py> + Send + 'static,
    V: for<'py> IntoPyObject<'py> + Send,
{
    /// Create a new `MappingOf` over data owned by a Python object, as described by a source.
    pub(crate) fn new<S>(owner: Bound<'_, S::Owner>, source: S) -> Self
    where
        K: for<'py> FromPyObjectOwned<'py>,
        S: MappingSource<Key = K, Value = V>,
        <S::Owner as PyClass>::Frozen: BorrowMode,
    {
        let source = Arc::new(source);
        let (len_source, get_source, keys_source) =
            (Arc::clone(&source), Arc::clone(&source), source);
        Self::from_fns::<S::Owner, K, _, _>(
            owner,
            move |owner| len_source.len(owner),
            move |owner, key| get_source.get(owner, key),
            Keys::positional(move |owner, position| keys_source.key_at(owner, position)),
        )
    }

    fn from_fns<T, Q, L, G>(owner: Bound<'_, T>, len: L, get: G, keys: Keys<T, K>) -> Self
    where
        T: PyClass + Sync,
        <T as PyClass>::Frozen: BorrowMode,
        Q: for<'py> FromPyObjectOwned<'py>,
        L: Fn(&T) -> usize + Send + Sync + 'static,
        G: Fn(&T, &Q) -> Option<V> + Send + Sync + 'static,
    {
        let len_owner = owner.clone().unbind();
        let len: Arc<LenFn> = Arc::new(move |py: Python<'_>| {
            <T::Frozen as BorrowMode>::with(py, &len_owner, |obj| len(obj))
        });

        let get_owner = owner.clone().unbind();
        let get: Arc<GetFn> = Arc::new(move |py: Python<'_>, key: &Bound<'_, PyAny>| {
            let Ok(key) = key.extract::<Q>() else {
                return Ok(None);
            };
            <T::Frozen as BorrowMode>::with(py, &get_owner, |obj| get(obj, &key))?
                .map(|value| value.into_py_any(py))
                .transpose()
        });

        let keys = keys.into_source(&owner);

        Self {
            mapping: Mapping {
                inner: owner.unbind().into_any(),
                len,
                get,
                keys,
            },
            types: PhantomData,
        }
    }
}

impl<'py, K, V> IntoPyObject<'py> for MappingOf<K, V>
where
    K: Send,
    V: Send,
{
    type Target = Mapping;
    type Output = Bound<'py, Self::Target>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> Result<Self::Output, Self::Error> {
        self.mapping.into_pyobject(py)
    }
}

/// The type for `collections.abc.<abc_name>[K, V]`.
#[cfg(feature = "stubs")]
fn abc_mapping_type_info<K: PyStubType, V: PyStubType>(abc_name: &str) -> TypeInfo {
    // Use the logic of `dict_of`, but replace it with the abstract base class.
    let TypeInfo {
        name,
        source_module,
        mut import,
        type_refs,
    } = TypeInfo::dict_of::<K, V>();

    // `dict_of` automatically adds `builtins`, so we should remove it,
    // unless it were already in the original key or value imports.
    let builtins = "builtins".into();
    if !K::type_output().import.contains(&builtins) && !V::type_output().import.contains(&builtins)
    {
        import.remove(&builtins);
    }
    import.insert("collections.abc".into());

    TypeInfo {
        name: name.replacen("builtins.dict", &format!("collections.abc.{abc_name}"), 1),
        source_module,
        import,
        type_refs,
    }
}

#[cfg(feature = "stubs")]
impl<K: PyStubType, V: PyStubType> PyStubType for MappingOf<K, V> {
    fn type_output() -> TypeInfo {
        abc_mapping_type_info::<K, V>("Mapping")
    }
}

#[cfg(feature = "stubs")]
impl<K: PyRuntimeType, V: PyRuntimeType> PyRuntimeType for MappingOf<K, V> {
    fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
        Ok(py.get_type::<Mapping>().into_any())
    }
}

/// A Python class that supports the `Mapping` protocol over data owned by a Rust type.
///
/// This is an internal class not intended for direct construction by Python users.
/// Some classes in `quil` return this type to provide idiomatic and optimized data access.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil", name = "_Mapping", frozen, subclass)]
pub(crate) struct Mapping {
    /// A reference to a Python object that owns the data,
    /// kept for integration with Python's garbage collector.
    inner: Py<PyAny>,
    len: Arc<LenFn>,
    get: Arc<GetFn>,
    keys: KeySource,
}

impl Mapping {
    fn clone_ref(&self, py: Python<'_>) -> Self {
        Self {
            inner: self.inner.clone_ref(py),
            len: Arc::clone(&self.len),
            get: Arc::clone(&self.get),
            keys: self.keys.clone(),
        }
    }

    /// Return the value for `key` if it is present, otherwise `None`.
    fn lookup(&self, py: Python<'_>, key: &Bound<'_, PyAny>) -> PyResult<Option<Py<PyAny>>> {
        (self.get)(py, key)
    }
}

/// Create one of the live view classes from `collections.abc` over a mapping.
fn abc_view<'py>(slf: &Bound<'py, Mapping>, name: &str) -> PyResult<Bound<'py, PyAny>> {
    let py = slf.py();
    // TODO: intern the import using PyO3's cached import helper.
    py.import("collections.abc")?
        .getattr(name)?
        .call1((slf.clone(),))
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl Mapping {
    /// Return the number of entries in the mapping.
    fn __len__(&self, py: Python<'_>) -> PyResult<usize> {
        (self.len)(py)
    }

    /// Return the value for `key` if it is present, otherwise raise `KeyError`.
    fn __getitem__(&self, py: Python<'_>, key: Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        self.lookup(py, &key)?
            .ok_or_else(|| PyKeyError::new_err(key.unbind()))
    }

    /// Return `True` if the mapping has an entry for `key`, otherwise `False`.
    fn __contains__(&self, py: Python<'_>, key: Bound<'_, PyAny>) -> PyResult<bool> {
        Ok(self.lookup(py, &key)?.is_some())
    }

    /// Return the value for `key` if it is present, otherwise `default`.
    #[pyo3(signature = (key, default = None))]
    fn get(
        &self,
        py: Python<'_>,
        key: Bound<'_, PyAny>,
        default: Option<Py<PyAny>>,
    ) -> PyResult<Py<PyAny>> {
        Ok(match self.lookup(py, &key)? {
            Some(value) => value,
            None => default.unwrap_or_else(|| py.None()),
        })
    }

    /// A live view of the mapping's keys.
    fn keys<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, PyAny>> {
        abc_view(slf, "KeysView")
    }

    /// A live view of the mapping's values.
    fn values<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, PyAny>> {
        abc_view(slf, "ValuesView")
    }

    /// A live view of the mapping's `(key, value)` pairs.
    fn items<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, PyAny>> {
        abc_view(slf, "ItemsView")
    }

    /// Get an iterator over the mapping's keys.
    fn __iter__(&self, py: Python<'_>) -> PyResult<MappingIterator> {
        Ok(MappingIterator {
            mapping: self.clone_ref(py),
            cursor: self.keys.cursor(py)?,
        })
    }

    /// Compare equal to any `Mapping` with the same items, as `collections.abc.Mapping.__eq__` does.
    ///
    /// By "same item", we mean that they compare equal, not that they are the same object.
    fn __eq__(&self, py: Python<'_>, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let abc_mapping = py.import("collections.abc")?.getattr("Mapping")?;
        if !other.is_instance(&abc_mapping)? {
            return Ok(py.NotImplemented());
        }
        let mine = PyDict::new(py);
        for key in self.keys.snapshot(py)? {
            let key = key.into_bound(py);
            if let Some(value) = self.lookup(py, &key)? {
                mine.set_item(key, value)?;
            }
        }
        let theirs = py.get_type::<PyDict>().call1((other,))?;
        mine.eq(theirs)?.into_py_any(py)
    }

    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let mut items = Vec::new();
        for key in self.keys.snapshot(py)? {
            let key = key.into_bound(py);
            if let Some(value) = self.lookup(py, &key)? {
                items.push(format!("{}: {}", key.repr()?, value.bind(py).repr()?));
            }
        }
        Ok(format!("{{{}}}", items.join(", ")))
    }

    #[gen_stub(skip)]
    fn __traverse__(&self, visit: ::pyo3::PyVisit<'_>) -> Result<(), ::pyo3::PyTraverseError> {
        visit.call(&self.inner)
    }
}

/// A standalone, single-pass iterator over the keys of a [`Mapping`].
///
/// This is an internal class not intended for direct construction by Python users.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil")]
pub(crate) struct MappingIterator {
    mapping: Mapping,
    cursor: KeyCursor,
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl MappingIterator {
    fn __next__(&mut self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        while let Some(key) = self.cursor.next_key(py)? {
            // Skip keys that were removed after iteration began.
            if !self.cursor.may_be_stale() || self.mapping.lookup(py, key.bind(py))?.is_some() {
                return Ok(key);
            }
        }
        Err(PyStopIteration::new_err(()))
    }

    fn __iter__(slf: PyRef<'_, Self>) -> PyRef<'_, Self> {
        slf
    }

    fn __length_hint__(&self, py: Python<'_>) -> usize {
        self.cursor.remaining((self.mapping.len)(py).unwrap_or(0))
    }

    #[gen_stub(skip)]
    fn __traverse__(&self, visit: ::pyo3::PyVisit<'_>) -> Result<(), ::pyo3::PyTraverseError> {
        visit.call(&self.mapping.inner)?;
        self.cursor.traverse(&visit)
    }
}

/// An internal Rust type that provides a live, mutable view of a mapping
/// over data owned by a (non-frozen) Python object.
///
/// `K` and `V` are the types of the keys and values returned to Python,
/// and are used only for type stub generation.
pub(crate) struct MutableMappingOf<K, V> {
    mapping: Mapping,
    insert: Arc<InsertFn>,
    remove: Arc<RemoveFn>,
    types: PhantomData<(K, V)>,
}

impl<K, V> MutableMappingOf<K, V>
where
    K: for<'py> IntoPyObject<'py> + Send + 'static,
    V: for<'py> IntoPyObject<'py> + Send,
{
    /// Create a new `MutableMappingOf` over data owned by a mutable Python object,
    /// as described by a source.
    ///
    /// The owner is mutably borrowed (at runtime) for the duration of each mutation,
    /// so a mutation fails with an error if the owner is already borrowed.
    /// Both keys and values are converted before the owner is borrowed,
    /// so `insert` is only called with valid conversions
    /// (but must still check any other requirements of the whole batch before changing anything).
    pub(crate) fn new<S>(owner: Bound<'_, S::Owner>, source: S) -> Self
    where
        K: for<'py> FromPyObjectOwned<'py>,
        S: MutableMappingSource<Key = K, Value = V>,
        S::Owner: PyClass<Frozen = False>,
    {
        let source = Arc::new(source);
        let (len_source, get_source, keys_source, insert_source, remove_source) = (
            Arc::clone(&source),
            Arc::clone(&source),
            Arc::clone(&source),
            Arc::clone(&source),
            source,
        );
        Self::from_fns::<S::Owner, K, S::Input, _, _, _, _>(
            owner,
            move |owner| len_source.len(owner),
            move |owner, key| get_source.get(owner, key),
            Keys::positional(move |owner, position| keys_source.key_at(owner, position)),
            move |owner, pairs| insert_source.insert(owner, pairs),
            move |owner, key| remove_source.remove(owner, key),
        )
    }

    fn from_fns<T, Q, VI, L, G, I, R>(
        owner: Bound<'_, T>,
        len: L,
        get: G,
        keys: Keys<T, K>,
        insert: I,
        remove: R,
    ) -> Self
    where
        T: PyClass<Frozen = False> + Sync,
        Q: for<'py> FromPyObjectOwned<'py>,
        VI: for<'py> FromPyObjectOwned<'py>,
        L: Fn(&T) -> usize + Send + Sync + 'static,
        G: Fn(&T, &Q) -> Option<V> + Send + Sync + 'static,
        I: Fn(&mut T, Vec<(Q, VI)>) -> PyResult<()> + Send + Sync + 'static,
        R: Fn(&mut T, &Q) -> PyResult<Option<V>> + Send + Sync + 'static,
    {
        let insert_owner = owner.clone().unbind();
        let insert: Arc<InsertFn> = Arc::new(move |py: Python<'_>, pairs| {
            let pairs = pairs
                .into_iter()
                .map(|(key, value)| {
                    Ok((
                        key.into_bound(py).extract::<Q>().map_err(Into::into)?,
                        value.into_bound(py).extract::<VI>().map_err(Into::into)?,
                    ))
                })
                .collect::<PyResult<Vec<_>>>()?;
            let mut owner = insert_owner.bind(py).try_borrow_mut()?;
            insert(&mut owner, pairs)
        });

        let remove_owner = owner.clone().unbind();
        let remove: Arc<RemoveFn> = Arc::new(move |py: Python<'_>, key: &Bound<'_, PyAny>| {
            let Ok(key) = key.extract::<Q>() else {
                return Ok(None);
            };
            let mut owner = remove_owner.bind(py).try_borrow_mut()?;
            remove(&mut owner, &key)?
                .map(|value| value.into_py_any(py))
                .transpose()
        });

        let MappingOf { mapping, .. } =
            MappingOf::<K, V>::from_fns::<T, Q, _, _>(owner, len, get, keys);
        Self {
            mapping,
            insert,
            remove,
            types: PhantomData,
        }
    }
}

impl<'py, K, V> IntoPyObject<'py> for MutableMappingOf<K, V>
where
    K: Send,
    V: Send,
{
    type Target = MutableMapping;
    type Output = Bound<'py, Self::Target>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> Result<Self::Output, Self::Error> {
        Bound::new(
            py,
            PyClassInitializer::from(self.mapping).add_subclass(MutableMapping {
                insert: self.insert,
                remove: self.remove,
            }),
        )
    }
}

#[cfg(feature = "stubs")]
impl<K: PyStubType, V: PyStubType> PyStubType for MutableMappingOf<K, V> {
    fn type_output() -> TypeInfo {
        abc_mapping_type_info::<K, V>("MutableMapping")
    }
}

#[cfg(feature = "stubs")]
impl<K: PyRuntimeType, V: PyRuntimeType> PyRuntimeType for MutableMappingOf<K, V> {
    fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
        Ok(py.get_type::<MutableMapping>().into_any())
    }
}

/// A Python class that supports the `MutableMapping` protocol over data owned by a Rust type.
///
/// This is an internal class not intended for direct construction by Python users.
/// It inherits all of the read-only behavior from [`Mapping`].
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil", name = "_MutableMapping", extends = Mapping, frozen)]
pub(crate) struct MutableMapping {
    insert: Arc<InsertFn>,
    remove: Arc<RemoveFn>,
}

impl MutableMapping {
    /// The read-only [`Mapping`] this class extends.
    fn base<'a>(slf: &'a Bound<'_, Self>) -> &'a Mapping {
        slf.as_super().get()
    }

    fn insert_pairs(slf: &Bound<'_, Self>, pairs: Vec<(Py<PyAny>, Py<PyAny>)>) -> PyResult<()> {
        (slf.get().insert)(slf.py(), pairs)
    }

    fn remove(slf: &Bound<'_, Self>, key: &Bound<'_, PyAny>) -> PyResult<Option<Py<PyAny>>> {
        (slf.get().remove)(slf.py(), key)
    }
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl MutableMapping {
    /// Set the value for `key`, replacing any existing entry.
    ///
    /// Note that some mapping types may have invariants
    /// that require the key and value to be consistent.
    /// See the documentation of the specific method that returned this mapping for details.
    fn __setitem__(
        slf: &Bound<'_, Self>,
        key: Bound<'_, PyAny>,
        value: Bound<'_, PyAny>,
    ) -> PyResult<()> {
        Self::insert_pairs(slf, vec![(key.unbind(), value.unbind())])
    }

    /// Remove `key` and its value, raising `KeyError` if it is not present.
    fn __delitem__(slf: &Bound<'_, Self>, key: Bound<'_, PyAny>) -> PyResult<()> {
        match Self::remove(slf, &key)? {
            Some(_) => Ok(()),
            None => Err(PyKeyError::new_err(key.unbind())),
        }
    }

    /// Remove `key` and return its value.
    ///
    /// If `key` is not present, return `default` if one is given, otherwise raise `KeyError`.
    #[pyo3(signature = (key, *default))]
    fn pop(
        slf: &Bound<'_, Self>,
        key: Bound<'_, PyAny>,
        default: &Bound<'_, PyTuple>,
    ) -> PyResult<Py<PyAny>> {
        if default.len() > 1 {
            return Err(PyTypeError::new_err(format!(
                "pop expected at most 2 arguments, got {}",
                default.len() + 1
            )));
        }
        match Self::remove(slf, &key)? {
            Some(value) => Ok(value),
            None if default.len() == 1 => Ok(default.get_item(0)?.unbind()),
            None => Err(PyKeyError::new_err(key.unbind())),
        }
    }

    /// Remove and return an arbitrary `(key, value)` pair, preferring the most recently added.
    ///
    /// Raises `KeyError` if the mapping is empty.
    fn popitem(slf: &Bound<'_, Self>) -> PyResult<(Py<PyAny>, Py<PyAny>)> {
        let py = slf.py();
        for key in Self::base(slf).keys.snapshot(py)?.into_iter().rev() {
            if let Some(value) = Self::remove(slf, key.bind(py))? {
                return Ok((key, value));
            }
        }
        Err(PyKeyError::new_err("popitem(): mapping is empty"))
    }

    /// Remove all entries.
    fn clear(slf: &Bound<'_, Self>) -> PyResult<()> {
        let py = slf.py();
        for key in Self::base(slf).keys.snapshot(py)? {
            Self::remove(slf, key.bind(py))?;
        }
        Ok(())
    }

    /// Set the value for `key` if it is not present, and return the value now stored.
    ///
    /// Like `__setitem__`, this method may be subject to invariants of the mapping type.
    #[pyo3(signature = (key, default = None))]
    fn setdefault(
        slf: &Bound<'_, Self>,
        key: Bound<'_, PyAny>,
        default: Option<Bound<'_, PyAny>>,
    ) -> PyResult<Py<PyAny>> {
        let py = slf.py();
        let base = Self::base(slf);
        if let Some(value) = base.lookup(py, &key)? {
            return Ok(value);
        }
        let default = default.unwrap_or_else(|| py.None().into_bound(py));
        Self::insert_pairs(slf, vec![(key.clone().unbind(), default.clone().unbind())])?;
        Ok(base.lookup(py, &key)?.unwrap_or_else(|| default.unbind()))
    }

    /// Set all of the entries from a mapping or an iterable of pairs, and from keyword arguments.
    ///
    /// If any key or value is invalid, no entries are changed.
    #[pyo3(signature = (other = None, /, **kwargs))]
    fn update(
        slf: &Bound<'_, Self>,
        other: Option<Bound<'_, PyAny>>,
        kwargs: Option<&Bound<'_, PyDict>>,
    ) -> PyResult<()> {
        let mut pairs = match other {
            Some(other) => collect_pairs(&other)?
                .into_iter()
                .map(|(key, value)| (key.unbind(), value.unbind()))
                .collect(),
            None => Vec::new(),
        };
        if let Some(kwargs) = kwargs {
            pairs.extend(
                kwargs
                    .iter()
                    .map(|(key, value)| (key.unbind(), value.unbind())),
            );
        }
        Self::insert_pairs(slf, pairs)
    }

    /// Implements `|=`, which is the same as `update`.
    fn __ior__(slf: &Bound<'_, Self>, other: Bound<'_, PyAny>) -> PyResult<()> {
        Self::update(slf, Some(other), None)
    }
}

#[cfg(test)]
mod tests {
    use indexmap::IndexMap;
    use pyo3::exceptions::{PyKeyError, PyValueError};

    use super::*;

    #[pyo3::pyclass]
    struct Owner {
        data: IndexMap<String, i64>,
    }

    fn make<'py>(
        py: Python<'py>,
        entries: &[(&str, i64)],
    ) -> (Bound<'py, Owner>, Bound<'py, MutableMapping>) {
        make_with(py, entries, false)
    }

    fn make_with<'py>(
        py: Python<'py>,
        entries: &[(&str, i64)],
        snapshot: bool,
    ) -> (Bound<'py, Owner>, Bound<'py, MutableMapping>) {
        let keys = if snapshot {
            Keys::snapshot(|owner: &Owner| owner.data.keys().cloned().collect())
        } else {
            Keys::positional(|owner: &Owner, position| {
                owner.data.get_index(position).map(|(key, _)| key.clone())
            })
        };
        let data = entries.iter().map(|&(k, v)| (k.to_string(), v)).collect();
        let owner = Bound::new(py, Owner { data }).unwrap();
        let mapping = MutableMappingOf::<String, i64>::from_fns(
            owner.clone(),
            |owner: &Owner| owner.data.len(),
            |owner: &Owner, key: &String| owner.data.get(key).copied(),
            keys,
            // Stand-in for the validation a real collection would do on a whole batch.
            |owner: &mut Owner, pairs: Vec<(String, i64)>| {
                if pairs.iter().any(|(_, value)| *value < 0) {
                    return Err(PyValueError::new_err("values must not be negative"));
                }
                owner.data.extend(pairs);
                Ok(())
            },
            |owner: &mut Owner, key: &String| Ok(owner.data.shift_remove(key)),
        )
        .into_pyobject(py)
        .unwrap();
        (owner, mapping)
    }

    /// Helper function to constructing a Python object from a Rust value.
    fn pyany<'py, T: IntoPyObject<'py>>(py: Python<'py>, value: T) -> Bound<'py, PyAny> {
        value.into_bound_py_any(py).unwrap()
    }

    fn entries(owner: &Bound<'_, Owner>) -> Vec<(String, i64)> {
        owner
            .borrow()
            .data
            .iter()
            .map(|(k, v)| (k.clone(), *v))
            .collect()
    }

    fn dict<'py>(py: Python<'py>, entries: &[(&str, i64)]) -> Bound<'py, PyAny> {
        let dict = PyDict::new(py);
        for (k, v) in entries {
            dict.set_item(k, v).unwrap();
        }
        dict.into_any()
    }

    fn keys_of(py: Python<'_>, mapping: &Bound<'_, MutableMapping>) -> Vec<String> {
        let mut iterator = mapping.as_super().get().__iter__(py).unwrap();
        let mut keys = Vec::new();
        while let Ok(key) = iterator.__next__(py) {
            keys.push(key.extract(py).unwrap());
        }
        keys
    }

    #[test]
    fn is_a_live_mutable_mapping() {
        Python::initialize();
        Python::attach(|py| {
            register_abcs(py).unwrap();
            let (owner, mapping) = make(py, &[("a", 1)]);
            let abc = py.import("collections.abc").unwrap();
            for name in ["Mapping", "MutableMapping"] {
                assert!(mapping.is_instance(&abc.getattr(name).unwrap()).unwrap());
            }

            let base = mapping.as_super().get();
            assert_eq!(base.__len__(py).unwrap(), 1);
            owner.borrow_mut().data.insert("b".into(), 2);
            assert_eq!(base.__len__(py).unwrap(), 2);
            assert_eq!(
                base.__getitem__(py, pyany(py, "b"))
                    .unwrap()
                    .extract::<i64>(py)
                    .unwrap(),
                2
            );
        });
    }

    #[test]
    fn lookups_of_missing_or_invalid_keys() {
        Python::initialize();
        Python::attach(|py| {
            let (_owner, mapping) = make(py, &[("a", 1)]);
            let base = mapping.as_super().get();
            for key in [pyany(py, "missing"), pyany(py, 3), py.None().into_bound(py)] {
                assert!(base
                    .__getitem__(py, key.clone())
                    .unwrap_err()
                    .is_instance_of::<PyKeyError>(py));
                assert!(!base.__contains__(py, key.clone()).unwrap());
                assert!(base.get(py, key, Some(0.into_py_any(py).unwrap())).is_ok());
            }
            assert!(base.__contains__(py, pyany(py, "a")).unwrap());
            assert!(base
                .get(py, pyany(py, "missing"), None)
                .unwrap()
                .is_none(py));
        });
    }

    fn next_key(iterator: &mut MappingIterator, py: Python<'_>) -> Option<String> {
        iterator
            .__next__(py)
            .ok()
            .map(|key| key.extract::<String>(py).unwrap())
    }

    #[test]
    fn snapshot_iteration_skips_removed_keys_and_ignores_new_ones() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, mapping) = make_with(py, &[("a", 1), ("b", 2), ("c", 3)], true);
            let mut iterator = mapping.as_super().get().__iter__(py).unwrap();
            assert_eq!(iterator.__length_hint__(py), 3);
            assert_eq!(next_key(&mut iterator, py).as_deref(), Some("a"));
            MutableMapping::__delitem__(&mapping, pyany(py, "b")).unwrap();
            owner.borrow_mut().data.insert("d".into(), 4);
            assert_eq!(next_key(&mut iterator, py).as_deref(), Some("c"));
            assert_eq!(next_key(&mut iterator, py), None);
        });
    }

    #[test]
    fn positional_iteration_follows_the_current_order() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, mapping) = make_with(py, &[("a", 1), ("b", 2), ("c", 3)], false);
            let mut iterator = mapping.as_super().get().__iter__(py).unwrap();
            assert_eq!(iterator.__length_hint__(py), 3);
            assert_eq!(next_key(&mut iterator, py).as_deref(), Some("a"));
            // Removing an earlier key shifts the others, but nothing is repeated.
            MutableMapping::__delitem__(&mapping, pyany(py, "a")).unwrap();
            assert_eq!(next_key(&mut iterator, py).as_deref(), Some("c"));
            // Keys added at the end while iterating are seen.
            owner.borrow_mut().data.insert("d".into(), 4);
            assert_eq!(next_key(&mut iterator, py).as_deref(), Some("d"));
            assert_eq!(next_key(&mut iterator, py), None);
        });
    }

    #[test]
    fn views_are_live() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, mapping) = make(py, &[("a", 1)]);
            let keys = Mapping::keys(mapping.as_super()).unwrap();
            let items = Mapping::items(mapping.as_super()).unwrap();
            owner.borrow_mut().data.insert("e".into(), 5);
            assert_eq!(keys.len().unwrap(), 2);
            assert!(items.contains(("e", 5).into_pyobject(py).unwrap()).unwrap());
        });
    }

    #[test]
    fn repr() {
        Python::initialize();
        Python::attach(|py| {
            let (_owner, mapping) = make(py, &[("a", 1), ("b", 2)]);
            let base = mapping.as_super().get();
            assert_eq!(base.__repr__(py).unwrap(), "{'a': 1, 'b': 2}");

            let eq =
                |other: Bound<'_, PyAny>| base.__eq__(py, &other).unwrap().extract::<bool>(py).ok();
            assert_eq!(eq(dict(py, &[("b", 2), ("a", 1)])), Some(true));
            assert_eq!(eq(dict(py, &[("a", 1)])), Some(false));
            assert_eq!(eq(dict(py, &[("a", 1), ("b", 3)])), Some(false));
            // Not a mapping, so `NotImplemented` (which is not a `bool`).
            assert_eq!(eq(py.None().into_bound(py)), None);
        });
    }

    #[test]
    fn setitem_delitem_pop_popitem_clear() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, mapping) = make(py, &[("a", 1)]);

            MutableMapping::__setitem__(&mapping, pyany(py, "b"), pyany(py, 2)).unwrap();
            MutableMapping::__setitem__(&mapping, pyany(py, "a"), pyany(py, 10)).unwrap();
            assert_eq!(entries(&owner), [("a".into(), 10), ("b".into(), 2)]);

            // Invalid keys and values raise without changing anything.
            assert!(MutableMapping::__setitem__(&mapping, pyany(py, 1), pyany(py, 1)).is_err());
            assert!(MutableMapping::__setitem__(&mapping, pyany(py, "c"), pyany(py, "x")).is_err());
            assert!(MutableMapping::__setitem__(&mapping, pyany(py, "c"), pyany(py, -1)).is_err());
            assert_eq!(owner.borrow().data.len(), 2);

            assert!(MutableMapping::__delitem__(&mapping, pyany(py, "missing")).is_err());
            let no_default = PyTuple::empty(py);
            assert!(MutableMapping::pop(&mapping, pyany(py, "missing"), &no_default).is_err());
            let default = PyTuple::new(py, [7]).unwrap();
            let popped = MutableMapping::pop(&mapping, pyany(py, "missing"), &default).unwrap();
            assert_eq!(popped.extract::<i64>(py).unwrap(), 7);
            let popped = MutableMapping::pop(&mapping, pyany(py, "a"), &no_default).unwrap();
            assert_eq!(popped.extract::<i64>(py).unwrap(), 10);

            MutableMapping::__setitem__(&mapping, pyany(py, "z"), pyany(py, 26)).unwrap();
            let (key, value) = MutableMapping::popitem(&mapping).unwrap();
            assert_eq!(key.extract::<String>(py).unwrap(), "z");
            assert_eq!(value.extract::<i64>(py).unwrap(), 26);

            MutableMapping::clear(&mapping).unwrap();
            assert!(owner.borrow().data.is_empty());
            assert!(MutableMapping::popitem(&mapping).is_err());
            assert_eq!(keys_of(py, &mapping), Vec::<String>::new());
        });
    }

    #[test]
    fn setdefault_and_update() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, mapping) = make(py, &[("a", 1)]);

            let value =
                MutableMapping::setdefault(&mapping, pyany(py, "a"), Some(pyany(py, 5))).unwrap();
            assert_eq!(value.extract::<i64>(py).unwrap(), 1);
            let value =
                MutableMapping::setdefault(&mapping, pyany(py, "b"), Some(pyany(py, 5))).unwrap();
            assert_eq!(value.extract::<i64>(py).unwrap(), 5);

            // From a mapping, from pairs, and from keyword arguments.
            MutableMapping::update(&mapping, Some(dict(py, &[("c", 3)])), None).unwrap();
            let pairs = pyo3::types::PyList::new(py, [("d", 4)]).unwrap();
            MutableMapping::update(&mapping, Some(pairs.into_any()), None).unwrap();
            let kwargs = PyDict::new(py);
            kwargs.set_item("e", 5).unwrap();
            MutableMapping::update(&mapping, None, Some(&kwargs)).unwrap();
            MutableMapping::__ior__(&mapping, dict(py, &[("f", 6)])).unwrap();
            assert_eq!(
                entries(&owner),
                [("a", 1), ("b", 5), ("c", 3), ("d", 4), ("e", 5), ("f", 6)]
                    .map(|(k, v)| (k.to_string(), v))
            );

            // A batch with any invalid entry changes nothing.
            let before = entries(&owner);
            let bad = dict(py, &[("g", 7), ("h", -1)]);
            assert!(MutableMapping::update(&mapping, Some(bad), None).is_err());
            let bad = dict(py, &[("g", 7)]);
            bad.set_item("h", "not an int").unwrap();
            assert!(MutableMapping::update(&mapping, Some(bad), None).is_err());
            assert_eq!(entries(&owner), before);
        });
    }

    #[test]
    fn mutating_while_the_owner_is_borrowed_is_an_error() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, mapping) = make(py, &[("a", 1)]);
            let _guard = owner.borrow_mut();
            assert!(MutableMapping::__setitem__(&mapping, pyany(py, "b"), pyany(py, 1)).is_err());
            assert!(MutableMapping::__delitem__(&mapping, pyany(py, "a")).is_err());
        });
    }

    #[test]
    fn read_only_mapping_reads_through_the_owner() {
        Python::initialize();
        Python::attach(|py| {
            let owner = Bound::new(
                py,
                Owner {
                    data: [("a".to_string(), 1)].into_iter().collect(),
                },
            )
            .unwrap();
            let mapping: Bound<'_, Mapping> = MappingOf::<String, i64>::from_fns(
                owner.clone(),
                |owner: &Owner| owner.data.len(),
                |owner: &Owner, key: &String| owner.data.get(key).copied(),
                Keys::snapshot(|owner: &Owner| owner.data.keys().cloned().collect()),
            )
            .into_pyobject(py)
            .unwrap();

            assert_eq!(mapping.get().__len__(py).unwrap(), 1);
            owner.borrow_mut().data.insert("b".into(), 2);
            assert_eq!(mapping.get().__len__(py).unwrap(), 2);
            assert!(mapping.get().__contains__(py, pyany(py, "b")).unwrap());
        });
    }

    #[cfg(feature = "stubs")]
    #[test]
    fn stub_types_name_the_abcs() {
        let read_only = <MappingOf<String, i64> as PyStubType>::type_output();
        assert_eq!(
            read_only.name,
            "collections.abc.Mapping[builtins.str, builtins.int]"
        );
        let mutable = <MutableMappingOf<String, i64> as PyStubType>::type_output();
        assert_eq!(
            mutable.name,
            "collections.abc.MutableMapping[builtins.str, builtins.int]"
        );
    }
}
