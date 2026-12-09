//! Create and manipulate `collections.abc.Sequence`-compatible views exposed to Python.
//!
//! The core struct here is [`SequenceOf<R>`], which wraps a closure
//! that fetches an item at a given index from some Python-based data structure.
//! This struct (together with a reference to the Python object that owns the data)
//! can be provided to Python users via the [`Sequence`] Python class,
//! which implements the `Sequence` protocol, so from a Python user's perspective
//! it behaves much like a `list`, except that it does not provide mutation operations.
//!
//! Views come in two flavors, each of which has a constructor for `frozen` vs mutable owner types:
//!
//! * *fixed* views ([`SequenceOf::new_fixed`]) hold a static length stored at construction time
//!   and are appropriate when the collection cannot change length while the view is alive;
//! * *live* views ([`SequenceOf::new_live`]) look up the collection length on every operation
//!   and so allow the view to reflect mutation that impact the underlying collection length.
//!
//! Note that whether a view should be fixed or live is independent whether the type is frozen:
//! a [`pyo3::PyClass<Frozen = True>`] _can_ be mutated, if it handles runtime borrow checking.
//! You must choose between a fixed or live view based on the semantics of the collection exposed.
//! Furthermore, _fixed_ vs _live_ is only in terms of the collection's length,
//! as it is up to the provided closure to determine what item to return for a given index.
//!
//! ## Runtime Borrow Checking, Frozen `PyClass`es, and Implementation Details
//!
//! Much of the views' efficiency comes because they do not clone the underlying collection,
//! but instead borrow the owner object each time they need to return an item.
//! Such a borrow will fail at runtime if the owner object is borrowed mutably elsewhere.
//!
//! For example, suppose we have this `PyClass`:
//!
//! ```rust,ignore
//! #[pyclass]
//! struct MyClass {
//!    data: Vec<i32>,
//! }
//!
//! #[pymethods]
//! impl MyClass {
//!     #[new]
//!     fn new(data: Vec<i32>) -> Self {
//!         Self { data }
//!     }
//!
//!     #[getter]
//!     fn data<'py>(slf: &Bound<'py, Self>, py: Python<'py>) -> iter::SequenceOf<i32> {
//!         iter::SequenceOf::new_fixed(slf, slf.get().data.len(), |obj: &Self, index| {
//!             Ok(*obj.data.get(index))
//!         })
//!     }
//!
//!     fn add_values(&mut self, values: Vec<i32>) {
//!         for (x, y) in self.data.iter_mut().zip(values) {
//!             *x += y;
//!         }
//!     }
//! }
//! ```
//!
//! Then the following Python code would work just fine:
//!
//! ```python
//! a = MyClass(list(range(10)))
//! b = MyClass(list(a.data))
//! b.add_values(a.data)
//! assert all(bd == 2 * ad for bd, ad in zip(b.data, a.data))
//! ```
//!
//! But this code would fail at runtime indicating that the object is already _mutably_ borrowed:
//!
//! ```python
//! a = MyClass(list(range(10)))
//! a.add_values(a.data)
//! ```
//!
//! Note that the error would indicate that the object is _mutably_ borrowed!
//! The `a.data` descriptor _successfully_ constructs and returns the `SequenceOf` view,
//! and then the `add_values` method _successfully_ mutably borrows `a`,
//! but when PyO3 attempts to extract the `Vec<i32>`, it calls the iterator's `__next__` method
//! which dispatches to the `SequenceOf`'s `getitem` closure,
//! at which point it attempts to (immutably!) borrow `a` again, but fails.
//!
//! The code above could be fixed by making `MyClass` `#[pyclass(frozen)]`,
//! but then the `add_values` method would need to take an immutable reference instead,
//! and the `data` field would need to be wrapped in something that allows interior mutability.
//!
//! Alternatively, it could take a `Bound<'_, Self>` instance and manage the mutable borrow itself;
//! as written, because the `Vec<i32>` extraction happens before PyO3 delegates to the method body,
//! it would not attempt to borrow `a` until after the iterator has been dropped.
//!
//!
//! Typically, PyO3 handles this check for us using Python's referencing counting system,
//! but it allows us to opt-out of this runtime borrow checking using `#[pyclass(frozen)]`,
//! in which case we cannot get a mutable reference to the data from a Python object instance.
//! The upshot is that we can reference the data without interacting with the Python interpreter,
//! and hence can avoid any chance of a runtime borrow check failure.
//!
//!
//!
//! The different constructors for each flavor are provided for efficiency,
//! so you only need to choose between fixed vs live based on the semantics of the collection.
//!
//! The constructor differences are mostly an optimization around runtime borrow checking,
//!
//! The types in this module provide efficient views over collections owned by a Python object,
//! implementing the `Sequence` protocol in a manner meant to be idiomatic for Python users.
//!
//! These types usually must know the current length of the underlying collection.
//! If the collection length cannot change after the object is constructed,
//! that length can be captured once at construction time, making view operations more efficient.
//! Conversely, if the collection can change, the view must re-read the length on each operation,
//!
//! at a slight performance cost to that essentially amounts to a vtable indirection.

use std::marker::PhantomData;
use std::ops::Range;
use std::sync::Arc;

use pyo3::{
    conversion::FromPyObjectOwned,
    exceptions::{PyIndexError, PyRuntimeError, PyStopIteration, PyValueError},
    prelude::*,
    pyclass::boolean_struct::{False, True},
    types::{PySlice, PySliceIndices},
    IntoPyObjectExt, PyClass, PyClassInitializer,
};

#[cfg(feature = "stubs")]
use pyo3_stub_gen::derive::{gen_stub_pyclass, gen_stub_pymethods};

/// A function that returns an item at a given index.
type GetItemFn = dyn for<'py> Fn(Python<'py>, usize) -> PyResult<Py<PyAny>> + Send + Sync;

/// A function that returns the current length of a root collection.
type LenFn = dyn for<'py> Fn(Python<'py>) -> PyResult<usize> + Send + Sync;

pub(crate) fn register_abcs(py: Python<'_>) -> PyResult<()> {
    pyo3::types::PySequence::register::<Sequence>(py)?;
    py.import("collections.abc")?
        .getattr("MutableSequence")?
        .call_method1("register", (py.get_type::<MutableSequence>(),))?;
    Ok(())
}

/// An internal Rust type that provides access to sequences of Python items owned by a Rust type.
pub(crate) struct SequenceOf<R> {
    /// The underlying Sequence.
    sequence: Sequence,
    /// The result type of the Sequence's getitem function, used for type stub generation.
    result_type: PhantomData<R>,
}

impl<R> SequenceOf<R>
where
    R: for<'py> IntoPyObject<'py> + Send,
{
    /// Create a new fixed `SequenceOf` over data owned by an Python object.
    ///
    /// The given `len` is used as the sequence length.
    /// Use [`SequenceOf::new_live`] if the sequence length can change.
    pub(crate) fn new_fixed<T, F>(owner: Bound<'_, T>, len: usize, getitem: F) -> Self
    where
        T: PyClass + Sync,
        F: Fn(&T, usize) -> PyResult<Option<R>> + Send + Sync + 'static,
        <T as PyClass>::Frozen: BorrowMode,
    {
        let obj = owner.clone().unbind();
        let getitem = Arc::new(move |py: Python<'_>, index| {
            <T::Frozen as BorrowMode>::with(py, &obj, |obj| getitem(obj, index))??
                .ok_or_else(|| PyIndexError::new_err(format!("failed to get item at {index}")))
                .and_then(|r| r.into_py_any(py))
        });

        Self::from_parts(owner.unbind().into_any(), getitem, Len::new_fixed(len))
    }

    /// Create a new live `SequenceOf` over data owned by a Python object.
    ///
    /// `len` is called on every operation to get the current length of the underlying data.
    pub(crate) fn new_live<T, F, L>(owner: Bound<'_, T>, len: L, getitem: F) -> Self
    where
        T: PyClass + Sync,
        F: Fn(&T, usize) -> PyResult<Option<R>> + Send + Sync + 'static,
        L: Fn(&T) -> usize + Send + Sync + 'static,
        <T as PyClass>::Frozen: BorrowMode,
    {
        let obj = owner.clone().unbind();
        let getitem = Arc::new(move |py: Python<'_>, index| {
            <T::Frozen as BorrowMode>::with(py, &obj, |obj| getitem(obj, index))??
                .ok_or_else(|| PyIndexError::new_err(format!("failed to get item at {index}")))
                .and_then(|r| r.into_py_any(py))
        });

        Self::from_parts(
            owner.clone().unbind().into_any(),
            getitem,
            Len::new_live(owner.unbind(), len),
        )
    }

    fn from_parts(inner: Py<PyAny>, getitem: Arc<GetItemFn>, len: Len) -> Self {
        Self {
            sequence: Sequence {
                inner,
                getitem,
                start: 0,
                step: 1,
                len,
            },
            result_type: PhantomData,
        }
    }

    /// Convert this `SequenceOf` into a standalone, single-pass [`SequenceIterator`].
    ///
    /// Used by [`IteratorOf`] to hand back an iterator
    /// simplifying the ability to return instances from other classes' `__iter__`s.
    fn into_iterator(self) -> SequenceIterator {
        SequenceIterator {
            sequence: self.sequence,
            position: 0,
            reverse: false,
        }
    }
}

/// Where a [`Sequence`] gets its length.
///
/// See the module documentation for a discussion of the tradeoffs between fixed and live views.
#[derive(Clone)]
enum Len {
    /// The length of the view, fixed at construction.
    Fixed(usize),
    /// The length is derived from the root collection's current length.
    Live {
        /// Returns the root collection's current length.
        root: Arc<LenFn>,
        /// An upper bound on the view's length, for views whose end was fixed when sliced.
        /// `None` means the view extends to the end of the root collection.
        count: Option<usize>,
    },
}

impl Len {
    /// Create a new [`Len::Fixed`] with the given length.
    ///
    /// This is appropriate for views over collections that cannot change while the view is alive.
    fn new_fixed(len: usize) -> Self {
        Len::Fixed(len)
    }

    /// Create a new [`Len::Live`] that uses the given `len` function
    /// to get the collection length using a reference to the Python owner.
    fn new_live<T, L>(obj: Py<T>, len: L) -> Self
    where
        T: PyClass + Sync,
        L: Fn(&T) -> usize + Send + Sync + 'static,
        <T as PyClass>::Frozen: BorrowMode,
    {
        Len::Live {
            root: Arc::new(move |py: Python<'_>| {
                <T::Frozen as BorrowMode>::with(py, &obj, |obj| len(obj))
            }),
            count: None,
        }
    }
}

/// The number of items in the view `root[start::step]` (bounded by `count`)
/// of a root collection with `root_len` items.
fn live_len(root_len: usize, start: usize, step: isize, count: Option<usize>) -> usize {
    let available = if start >= root_len {
        0
    } else if step > 0 {
        (root_len - 1 - start) / step.unsigned_abs() + 1
    } else {
        start / step.unsigned_abs() + 1
    };
    count.map_or(available, |count| count.min(available))
}

/// Send [`SequenceOf`] to Python by dropping the generic parameters.
impl<'py, R> IntoPyObject<'py> for SequenceOf<R>
where
    R: for<'py2> IntoPyObject<'py2> + Send,
{
    type Target = Sequence;
    type Output = Bound<'py, Self::Target>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> Result<Self::Output, Self::Error> {
        self.sequence.into_pyobject(py)
    }
}

#[cfg(feature = "stubs")]
mod stubs {
    use super::{
        GetItemIndex, GetItemValue, IteratorOf, MutableSequence, MutableSequenceOf, SequenceOf,
    };

    use pyo3::{
        prelude::*,
        types::{PyIterator, PySlice},
    };

    use pyo3_stub_gen::{runtime::PyRuntimeType, PyStubType, TypeInfo};

    /// Helper method to generate `TypeInfo` for `SequenceOf` and `MutableSequenceOf`.
    ///
    /// The value of `abc` is the ABC type used in the name,
    /// for example `"Sequence"` or `"MutableSequence"`.
    fn sequence_type_info<R: PyStubType>(abc: &str) -> TypeInfo {
        // Use the logic of `list_of`, but replace it with `collections.abc.{Mutable}Sequence`.
        let TypeInfo {
            name: _,
            source_module,
            mut import,
            type_refs,
        } = TypeInfo::list_of::<R>();

        let inner = <R as PyStubType>::type_output();

        // `list_of` automatically adds `builtins`, so we should remove it,
        // unless it were already in the original `inner` imports.
        let builtins = "builtins".into();
        if !inner.import.contains(&builtins) {
            import.remove(&builtins);
        }
        import.insert("collections.abc".into());

        TypeInfo {
            name: format!("collections.abc.{abc}[{}]", inner.name),
            source_module,
            import,
            type_refs,
        }
    }

    impl<R: PyStubType> PyStubType for SequenceOf<R> {
        fn type_output() -> TypeInfo {
            sequence_type_info::<R>("Sequence")
        }
    }

    impl<R: PyStubType, I> PyStubType for MutableSequenceOf<R, I> {
        fn type_output() -> TypeInfo {
            sequence_type_info::<R>("MutableSequence")
        }
    }

    impl<R: PyStubType> PyStubType for IteratorOf<R> {
        fn type_output() -> TypeInfo {
            sequence_type_info::<R>("Iterator")
        }
    }

    impl<R: PyRuntimeType> PyRuntimeType for SequenceOf<R> {
        fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
            Ok(py.get_type::<PyIterator>().into_any())
        }
    }

    impl<R: PyRuntimeType, I> PyRuntimeType for MutableSequenceOf<R, I> {
        fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
            Ok(py.get_type::<MutableSequence>().into_any())
        }
    }

    impl<T: PyStubType> PyStubType for GetItemValue<T> {
        fn type_output() -> TypeInfo {
            <T as PyStubType>::type_output() | <SequenceOf<T> as PyStubType>::type_output()
        }
    }

    impl<R: PyRuntimeType> PyRuntimeType for IteratorOf<R> {
        fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
            Ok(py.get_type::<PyIterator>().into_any())
        }
    }

    pyo3_stub_gen::impl_stub_type!(GetItemIndex<'_> = isize | PySlice);
}

/// An index or slice passed to `Sequence.__getitem__`.
#[derive(Debug, FromPyObject)]
enum GetItemIndex<'py> {
    Int(isize),
    Slice(Bound<'py, PySlice>),
}

/// The result of `Sequence.__getitem__`: a single item or another lazy sub-view.
///
/// The sub-view is itself a [`Sequence`], sharing the root's `getitem` with a composed
/// `start`/`step` (see [`Sequence::slice_view`]).
#[derive(IntoPyObject)]
enum GetItemValue<T> {
    One(T),
    Many(Sequence),
}

/// Resolve a (possibly negative) Python index against a sequence of length `len`,
/// following the usual Python convention that negative indices count from the end.
fn resolve_index(mut index: isize, len: usize) -> PyResult<usize> {
    if index < 0 {
        index = index
            .checked_add_unsigned(len)
            .ok_or_else(|| PyIndexError::new_err("index out of range"))?;
    }
    usize::try_from(index)
        .ok()
        .filter(|&index| index < len)
        .ok_or_else(|| PyIndexError::new_err("index out of range"))
}

/// Resolve a (possibly negative or out-of-range) `(start, stop)` pair
/// against a sequence of length `len`,
/// following the clamping convention used by `list.index`/`list.count`
/// (as opposed to the error-on-out-of-range convention used by plain indexing).
fn resolve_range(start: isize, stop: Option<isize>, len: usize) -> (usize, usize) {
    let signed_len = isize::try_from(len).unwrap_or(isize::MAX);
    let clamp = |index: isize| index.clamp(-signed_len, signed_len);
    let to_unsigned = |index: isize| {
        if index < 0 {
            len - usize::try_from(-index).unwrap_or(len).min(len)
        } else {
            usize::try_from(index).unwrap_or(len)
        }
    };

    let start = to_unsigned(clamp(start));
    let stop = stop.map(clamp).map(to_unsigned).unwrap_or(len);
    (start, stop.clamp(start, len))
}

/// Resolve a logical index `i` to an index into a view's root sequence,
/// via the affine map `start + i * step`.
fn resolve_affine(start: usize, step: isize, i: usize) -> PyResult<usize> {
    isize::try_from(start)
        .ok()
        .and_then(|start| {
            let offset = isize::try_from(i).ok()?.checked_mul(step)?;
            offset.checked_add(start)
        })
        .and_then(|index| usize::try_from(index).ok())
        .ok_or_else(|| PyIndexError::new_err("index inconsistent with sequence length"))
}

/// A Python class that supports the `Sequence` protocol over data owned by a Rust type.
///
/// This is an internal class not intended for direct construction by Python users.
/// Some classes in `quil` return this type to provide idiomatic and optimized data access.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil", name = "_Sequence", frozen, subclass)]
pub(crate) struct Sequence {
    /// A reference to a Python object that owns sequence data.
    ///
    /// We need to keep a reference to integrate with Python's garbage collector,
    /// but we erase the type here so that we don't require it as a generic parameter.
    inner: Py<PyAny>,
    /// A function to access data from the Python object given an index.
    getitem: Arc<GetItemFn>,
    /// This view's offset into the root sequence, i.e. `self[0]` is `getitem(start)`.
    start: usize,
    /// This view's stride over the root sequence, i.e. `self[i]` is `getitem(start + i * step)`.
    step: isize,
    /// The length of this view.
    ///
    /// For [`Len::Fixed`] views, the underlying sequence length must not change
    /// while the `SequenceOf` is alive; doing so is not unsafe, but it is a logic error.
    /// [`Len::Live`] views re-read the underlying length on each operation.
    len: Len,
}

impl Sequence {
    /// Return a new `Sequence` with the same underlying data and `getitem` function,
    fn clone_ref(&self, py: Python<'_>) -> Self {
        Sequence {
            inner: self.inner.clone_ref(py),
            getitem: Arc::clone(&self.getitem),
            start: self.start,
            step: self.step,
            len: self.len.clone(),
        }
    }

    /// The current number of items in this view.
    fn len(&self, py: Python<'_>) -> PyResult<usize> {
        match &self.len {
            Len::Fixed(len) => Ok(*len),
            Len::Live { root, count } => Ok(live_len(root(py)?, self.start, self.step, *count)),
        }
    }

    /// Get the item at logical index `i` (`0 <= i < self.len`)
    /// via the root sequence's `getitem` via this view's `start`/`step` affine map.
    fn getitem_at(&self, py: Python<'_>, i: usize) -> PyResult<Py<PyAny>> {
        let parent_index = resolve_affine(self.start, self.step, i)?;
        (self.getitem)(py, parent_index)
    }

    /// Build a new, independent `Sequence` re-indexed over this one
    /// by `start + i * step` for `i` in `0..len`.
    ///
    /// The affine maps are composed directly:
    /// `self[new_start + i * new_step]` is `root[self.start + (new_start + i * new_step) * self.step]`,
    /// i.e. `root[(self.start + new_start * self.step) + i * (new_step * self.step)]`.
    fn slice_view(
        &self,
        py: Python<'_>,
        start: usize,
        step: isize,
        len: usize,
        open_ended: bool,
    ) -> PyResult<Sequence> {
        let composed_start = resolve_affine(self.start, self.step, start)?;
        let composed_step = self
            .step
            .checked_mul(step)
            .ok_or_else(|| PyIndexError::new_err("index inconsistent with sequence length"))?;

        Ok(Sequence {
            inner: self.inner.clone_ref(py),
            getitem: Arc::clone(&self.getitem),
            start: composed_start,
            step: composed_step,
            len: match &self.len {
                Len::Fixed(_) => Len::Fixed(len),
                Len::Live { root, count } => Len::Live {
                    root: Arc::clone(root),
                    // An open-ended slice of an open-ended view keeps growing with the root;
                    // otherwise the end was fixed by the slice.
                    count: (!(open_ended && count.is_none() && step > 0)).then_some(len),
                },
            },
        })
    }

    fn iterator(&self, py: Python<'_>, reverse: bool) -> PyResult<SequenceIterator> {
        // Forward iterators count items consumed; reverse iterators count items remaining.
        let position = if reverse { self.len(py)? } else { 0 };
        Ok(SequenceIterator {
            sequence: self.clone_ref(py),
            position,
            reverse,
        })
    }
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl Sequence {
    fn __len__(&self, py: Python<'_>) -> PyResult<usize> {
        self.len(py)
    }

    fn __length_hint__(&self, py: Python<'_>) -> usize {
        self.len(py).unwrap_or(0)
    }

    fn __getitem__<'py>(
        &self,
        py: Python<'py>,
        index: GetItemIndex<'py>,
    ) -> PyResult<GetItemValue<Py<PyAny>>> {
        match index {
            GetItemIndex::Int(index) => {
                let index = resolve_index(index, self.len(py)?)?;
                self.getitem_at(py, index).map(GetItemValue::One)
            }

            GetItemIndex::Slice(slice) => {
                let len = isize::try_from(self.len(py)?)
                    .map_err(|_| PyValueError::new_err("sequence too long to slice"))?;
                let PySliceIndices {
                    start,
                    step,
                    slicelength,
                    ..
                } = slice.indices(len)?;

                let open_ended = slice.getattr("stop")?.is_none();
                let view = self.slice_view(py, start as usize, step, slicelength, open_ended)?;
                Ok(GetItemValue::Many(view))
            }
        }
    }

    fn __contains__(&self, py: Python<'_>, value: Bound<'_, PyAny>) -> PyResult<bool> {
        for index in 0..self.len(py)? {
            if self.getitem_at(py, index)?.bind(py).eq(&value)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Return the index of the first occurrence of `value`.
    ///
    /// Raises `ValueError` if `value` is not present.
    ///
    /// Part of the `collections.abc.Sequence` interface.
    #[pyo3(signature = (value, start = 0, stop = None))]
    fn index(
        &self,
        py: Python<'_>,
        value: Bound<'_, PyAny>,
        start: isize,
        stop: Option<isize>,
    ) -> PyResult<usize> {
        let (start, stop) = resolve_range(start, stop, self.len(py)?);
        for index in start..stop {
            if self.getitem_at(py, index)?.bind(py).eq(&value)? {
                return Ok(index);
            }
        }
        Err(PyValueError::new_err(format!("{value} is not in sequence")))
    }

    /// Return the number of occurrences of `value`.
    ///
    /// Part of the `collections.abc.Sequence` interface.
    fn count(&self, py: Python<'_>, value: Bound<'_, PyAny>) -> PyResult<usize> {
        let mut count = 0;
        for index in 0..self.len(py)? {
            if self.getitem_at(py, index)?.bind(py).eq(&value)? {
                count += 1;
            }
        }
        Ok(count)
    }

    fn __eq__(&self, py: Python<'_>, other: Bound<'_, PyAny>) -> PyResult<bool> {
        let Ok(other_len) = other.len() else {
            return Ok(false);
        };
        let len = self.len(py)?;
        if other_len != len {
            return Ok(false);
        }
        for index in 0..len {
            let Ok(other_item) = other.get_item(index) else {
                return Ok(false);
            };
            if !self.getitem_at(py, index)?.bind(py).eq(&other_item)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let len = self.len(py)?;
        let mut items = Vec::with_capacity(len);
        for index in 0..len {
            items.push(self.getitem_at(py, index)?.bind(py).repr()?.to_string());
        }
        Ok(format!("[{}]", items.join(", ")))
    }

    fn __iter__<'py>(slf: &Bound<'py, Self>, py: Python<'py>) -> PyResult<SequenceIterator> {
        slf.get().iterator(py, false)
    }

    fn __reversed__<'py>(slf: &Bound<'py, Self>, py: Python<'py>) -> PyResult<SequenceIterator> {
        slf.get().iterator(py, true)
    }

    #[gen_stub(skip)]
    fn __traverse__(&self, visit: ::pyo3::PyVisit<'_>) -> Result<(), ::pyo3::PyTraverseError> {
        visit.call(&self.inner)
    }
}

/// An internal Rust type that provides iteration over Python items owned by a Rust type.
///
/// This is used to automate type stub generation.
pub(crate) struct IteratorOf<R> {
    inner: SequenceIterator,
    return_type: PhantomData<R>,
}

impl<R> IteratorOf<R>
where
    R: for<'py> IntoPyObject<'py> + Send,
{
    /// Create a new `IteratorOf` over data owned by an immutable `obj` using a closure.
    pub(crate) fn new<T, F>(obj: Bound<'_, T>, len: usize, getitem: F) -> Self
    where
        T: PyClass<Frozen = True> + Sync,
        F: Fn(&T, usize) -> PyResult<Option<R>> + Send + Sync + 'static,
    {
        Self {
            inner: SequenceOf::new_fixed(obj, len, getitem).into_iterator(),
            return_type: PhantomData,
        }
    }
}

impl<'py, R> IntoPyObject<'py> for IteratorOf<R>
where
    R: for<'py2> IntoPyObject<'py2> + Send,
{
    type Target = SequenceIterator;
    type Output = Bound<'py, Self::Target>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> Result<Self::Output, Self::Error> {
        self.inner.into_pyobject(py)
    }
}

/// A standalone, single-pass iterator handed back by `Sequence.__iter__`/`Sequence.__reversed__`.
///
/// This is an internal class not intended for direct construction by Python users.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil")]
pub(crate) struct SequenceIterator {
    sequence: Sequence,
    position: usize,
    reverse: bool,
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl SequenceIterator {
    fn __next__(&mut self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        let len = self.sequence.len(py)?;
        let index = if self.reverse {
            // If the sequence shrank, the iterator is exhausted, as for a `list`.
            if self.position == 0 || self.position > len {
                self.position = 0;
                return Err(PyStopIteration::new_err(()));
            }
            self.position -= 1;
            self.position
        } else {
            if self.position >= len {
                return Err(PyStopIteration::new_err(()));
            }
            self.position += 1;
            self.position - 1
        };
        self.sequence.getitem_at(py, index)
    }

    fn __iter__(slf: PyRef<'_, Self>) -> PyRef<'_, Self> {
        slf
    }

    fn __length_hint__(&self, py: Python<'_>) -> usize {
        let len = self.sequence.len(py).unwrap_or(0);
        if self.reverse {
            self.position.min(len)
        } else {
            len.saturating_sub(self.position)
        }
    }

    #[gen_stub(skip)]
    fn __traverse__(&self, visit: ::pyo3::PyVisit<'_>) -> Result<(), ::pyo3::PyTraverseError> {
        visit.call(&self.sequence.inner)
    }
}

/// A function that replaces the items in a range of the root collection with new items.
///
/// Items are Python objects that the function must convert (and validate) itself
/// before it mutates anything, so that a failed conversion leaves the collection unchanged.
type SpliceFn =
    dyn for<'py> Fn(Python<'py>, Range<usize>, Vec<Py<PyAny>>) -> PyResult<()> + Send + Sync;

/// An internal Rust type that provides a mutable, live `collections.abc.MutableSequence` view
/// over a collection of items owned by a (non-frozen) Python object.
///
/// `R` is the type of items read from the collection,
/// and `I` is the type that Python values are converted to when written to the collection.
///
/// All mutation is expressed through one primitive,
/// the `splice` closure given to [`MutableSequenceOf::new`],
/// from which `append`, `insert`, `extend`, `__setitem__`, `__delitem__`, `pop`, `remove`,
/// `reverse`, `clear` and `+=` are derived.
///
/// Mutable views are always live.
/// Slicing a mutable view yields a read-only [`Sequence`] view, not another mutable view.
#[allow(dead_code)] // Not yet used outside of tests.
pub(crate) struct MutableSequenceOf<R, I> {
    sequence: Sequence,
    splice: Arc<SpliceFn>,
    types: PhantomData<(R, I)>,
}

impl<R, I> MutableSequenceOf<R, I>
where
    R: for<'py> IntoPyObject<'py> + Send,
    I: for<'py> FromPyObjectOwned<'py> + Send,
{
    /// Create a new `MutableSequenceOf` over data owned by a mutable Python object.
    ///
    /// * `len` returns the current length of the collection.
    /// * `getitem` returns the item at an index, or `None` if there is none.
    /// * `splice` replaces `range` with `items`; it is only called with
    ///   a range that is within the collection's current length.
    ///
    /// The owner is mutably borrowed (at runtime) for the duration of each `splice`,
    /// so a mutation fails with an error if the owner is already borrowed.
    #[allow(dead_code)] // Not yet used outside of tests.
    pub(crate) fn new<T, F, L, S>(owner: Bound<'_, T>, len: L, getitem: F, splice: S) -> Self
    where
        T: PyClass<Frozen = False> + Sync,
        F: Fn(&T, usize) -> PyResult<Option<R>> + Send + Sync + 'static,
        L: Fn(&T) -> usize + Send + Sync + 'static,
        S: Fn(&mut T, Range<usize>, Vec<I>) -> PyResult<()> + Send + Sync + 'static,
    {
        let obj = owner.clone().unbind();
        let len = Arc::new(len);
        let current_len = Arc::clone(&len);
        let splice: Arc<SpliceFn> = Arc::new(move |py: Python<'_>, range, items| {
            let items = items
                .into_iter()
                .map(|item| item.into_bound(py).extract::<I>().map_err(Into::into))
                .collect::<PyResult<Vec<I>>>()?;
            let mut owner = obj.bind(py).try_borrow_mut()?;
            // Converting items can run arbitrary Python code, which may have resized the collection.
            if range.end > current_len(&owner) {
                return Err(PyRuntimeError::new_err(
                    "sequence changed size during modification",
                ));
            }
            splice(&mut owner, range, items)
        });

        let SequenceOf { sequence, .. } =
            SequenceOf::<R>::new_live(owner, move |owner: &T| len(owner), getitem);

        Self {
            sequence,
            splice,
            types: PhantomData,
        }
    }
}

impl<'py, R, I> IntoPyObject<'py> for MutableSequenceOf<R, I>
where
    R: for<'py2> IntoPyObject<'py2> + Send,
    I: Send,
{
    type Target = MutableSequence;
    type Output = Bound<'py, Self::Target>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> Result<Self::Output, Self::Error> {
        Bound::new(
            py,
            PyClassInitializer::from(self.sequence).add_subclass(MutableSequence {
                splice: self.splice,
            }),
        )
    }
}

/// A Python class that supports the `MutableSequence` protocol over data owned by a Rust type.
///
/// This is an internal class not intended for direct construction by Python users.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil", name = "_MutableSequence", extends = Sequence, frozen)]
pub(crate) struct MutableSequence {
    splice: Arc<SpliceFn>,
}

/// Collect the items of an arbitrary Python iterable.
///
/// This is done before the sequence is inspected or modified,
/// so that iterating (even over this same sequence) cannot observe a partial modification.
fn collect_items(iterable: &Bound<'_, PyAny>) -> PyResult<Vec<Py<PyAny>>> {
    iterable
        .try_iter()?
        .map(|item| item.map(Bound::unbind))
        .collect()
}

impl MutableSequence {
    /// The read-only [`Sequence`] this class extends.
    fn base<'a>(slf: &'a Bound<'_, Self>) -> &'a Sequence {
        slf.as_super().get()
    }

    /// Replace `range` with `items`.
    fn splice(slf: &Bound<'_, Self>, range: Range<usize>, items: Vec<Py<PyAny>>) -> PyResult<()> {
        (slf.get().splice)(slf.py(), range, items)
    }

    /// Resolve a slice against this sequence's current length.
    ///
    /// Returns the (signed) start, step, and length of the slice.
    fn resolve_slice(
        slf: &Bound<'_, Self>,
        slice: &Bound<'_, PySlice>,
    ) -> PyResult<(isize, isize, usize)> {
        let len = isize::try_from(Self::base(slf).len(slf.py())?)
            .map_err(|_| PyValueError::new_err("sequence too long to slice"))?;
        let PySliceIndices {
            start,
            step,
            slicelength,
            ..
        } = slice.indices(len)?;
        Ok((start, step, slicelength))
    }
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl MutableSequence {
    /// Replace the item at an index, or the items in a slice, like `list.__setitem__`.
    ///
    /// Assigning to a slice with a step of 1 may change the sequence's length;
    /// assigning to an extended slice requires exactly as many items as the slice selects.
    fn __setitem__<'py>(
        slf: &Bound<'py, Self>,
        index: GetItemIndex<'py>,
        value: Bound<'py, PyAny>,
    ) -> PyResult<()> {
        match index {
            GetItemIndex::Int(index) => {
                let index = resolve_index(index, Self::base(slf).len(slf.py())?)?;
                Self::splice(slf, index..index + 1, vec![value.unbind()])
            }
            GetItemIndex::Slice(slice) => {
                let items = collect_items(&value)?;
                let (start, step, length) = Self::resolve_slice(slf, &slice)?;
                if step == 1 {
                    let start = start as usize;
                    return Self::splice(slf, start..start + length, items);
                }

                if items.len() != length {
                    return Err(PyValueError::new_err(format!(
                        "attempt to assign sequence of size {} to extended slice of size {length}",
                        items.len()
                    )));
                }
                // Replacing items one-for-one does not move any of the others.
                for (i, item) in items.into_iter().enumerate() {
                    let index = (start + i as isize * step) as usize;
                    Self::splice(slf, index..index + 1, vec![item])?;
                }
                Ok(())
            }
        }
    }

    /// Delete the item at an index, or the items in a slice, like `list.__delitem__`.
    fn __delitem__<'py>(slf: &Bound<'py, Self>, index: GetItemIndex<'py>) -> PyResult<()> {
        match index {
            GetItemIndex::Int(index) => {
                let index = resolve_index(index, Self::base(slf).len(slf.py())?)?;
                Self::splice(slf, index..index + 1, Vec::new())
            }
            GetItemIndex::Slice(slice) => {
                let (start, step, length) = Self::resolve_slice(slf, &slice)?;
                if step == 1 {
                    let start = start as usize;
                    return Self::splice(slf, start..start + length, Vec::new());
                }

                // Delete from the highest index down so earlier deletions don't shift later ones.
                // The slice yields indices in descending order when `step < 0`, ascending otherwise.
                let indices = (0..length).map(|i| (start + i as isize * step) as usize);
                let descending: Vec<usize> = if step > 0 {
                    indices.rev().collect()
                } else {
                    indices.collect()
                };
                for index in descending {
                    Self::splice(slf, index..index + 1, Vec::new())?;
                }
                Ok(())
            }
        }
    }

    /// Insert `value` before `index`.
    ///
    /// Like `list.insert`, an out-of-range `index` is clamped to the start or end.
    fn insert(slf: &Bound<'_, Self>, index: isize, value: Bound<'_, PyAny>) -> PyResult<()> {
        let len = Self::base(slf).len(slf.py())?;
        let (index, _) = resolve_range(index, None, len);
        Self::splice(slf, index..index, vec![value.unbind()])
    }

    /// Append `value` to the end of the sequence.
    fn append(slf: &Bound<'_, Self>, value: Bound<'_, PyAny>) -> PyResult<()> {
        let len = Self::base(slf).len(slf.py())?;
        Self::splice(slf, len..len, vec![value.unbind()])
    }

    /// Append all of the items in `iterable` to the end of the sequence.
    ///
    /// If any item is invalid, none are appended.
    fn extend(slf: &Bound<'_, Self>, iterable: Bound<'_, PyAny>) -> PyResult<()> {
        let items = collect_items(&iterable)?;
        let len = Self::base(slf).len(slf.py())?;
        Self::splice(slf, len..len, items)
    }

    /// Implements `+=`, which is the same as `extend`.
    fn __iadd__(slf: &Bound<'_, Self>, iterable: Bound<'_, PyAny>) -> PyResult<()> {
        Self::extend(slf, iterable)
    }

    /// Remove and return the item at `index` (the last item by default).
    ///
    /// Raises `IndexError` if the sequence is empty or `index` is out of range.
    #[pyo3(signature = (index = -1))]
    fn pop(slf: &Bound<'_, Self>, index: isize) -> PyResult<Py<PyAny>> {
        let py = slf.py();
        let base = Self::base(slf);
        let len = base.len(py)?;
        if len == 0 {
            return Err(PyIndexError::new_err("pop from empty sequence"));
        }
        let index = resolve_index(index, len)?;
        let item = base.getitem_at(py, index)?;
        Self::splice(slf, index..index + 1, Vec::new())?;
        Ok(item)
    }

    /// Remove the first occurrence of `value`.
    ///
    /// Raises `ValueError` if `value` is not present.
    fn remove(slf: &Bound<'_, Self>, value: Bound<'_, PyAny>) -> PyResult<()> {
        let py = slf.py();
        let base = Self::base(slf);
        for index in 0..base.len(py)? {
            if base.getitem_at(py, index)?.bind(py).eq(&value)? {
                return Self::splice(slf, index..index + 1, Vec::new());
            }
        }
        Err(PyValueError::new_err(format!("{value} is not in sequence")))
    }

    /// Reverse the sequence in place.
    fn reverse(slf: &Bound<'_, Self>) -> PyResult<()> {
        let py = slf.py();
        let base = Self::base(slf);
        let len = base.len(py)?;
        let items = (0..len)
            .rev()
            .map(|index| base.getitem_at(py, index))
            .collect::<PyResult<Vec<_>>>()?;
        Self::splice(slf, 0..len, items)
    }

    /// Remove all items from the sequence.
    fn clear(slf: &Bound<'_, Self>) -> PyResult<()> {
        let len = Self::base(slf).len(slf.py())?;
        Self::splice(slf, 0..len, Vec::new())
    }
}

/// Type-trickery to allow specialization of `SequenceOf`/`IteratorOf`
/// for frozen vs. mutable owners.
#[doc(hidden)]
pub(crate) trait BorrowMode {
    /// Run `f` on a shared reference to some Python-owened data,
    /// using runtime borrowing if needed.
    fn with<T: PyClass<Frozen = Self> + Sync, R>(
        py: Python<'_>,
        obj: &Py<T>,
        f: impl Fn(&T) -> R,
    ) -> PyResult<R>;
}

/// When a [`PyClass`] is frozen, we can use `obj.get()`
/// to avoid runtime borrow checking and interaction with the Python interpreter.
impl BorrowMode for True {
    fn with<T: PyClass<Frozen = Self> + Sync, R>(
        _py: Python<'_>,
        obj: &Py<T>,
        f: impl Fn(&T) -> R,
    ) -> PyResult<R> {
        Ok(f(obj.get()))
    }
}

/// When a [`PyClass`] is mutable, we must use `obj.bind(py).try_borrow()`,
/// with the possibility of a runtime borrow error if the object is already mutably borrowed.
impl BorrowMode for False {
    fn with<T: PyClass<Frozen = Self>, R>(
        py: Python<'_>,
        obj: &Py<T>,
        f: impl Fn(&T) -> R,
    ) -> PyResult<R> {
        Ok(f(&*obj.bind(py).try_borrow()?))
    }
}

#[cfg(test)]
mod tests {
    use pyo3::types::PySlice;
    use rstest::rstest;

    use super::*;

    #[rstest]
    #[case::first(0, 5, 0)]
    #[case::last(4, 5, 4)]
    #[case::negative_last(-1, 5, 4)]
    #[case::negative_first(-5, 5, 0)]
    fn resolve_index_valid(#[case] index: isize, #[case] len: usize, #[case] expected: usize) {
        assert_eq!(resolve_index(index, len).unwrap(), expected);
    }

    #[rstest]
    #[case::positive_out_of_range(5, 5)]
    #[case::negative_out_of_range(-6, 5)]
    #[case::empty(0, 0)]
    fn resolve_index_out_of_range(#[case] index: isize, #[case] len: usize) {
        assert!(resolve_index(index, len).is_err());
    }

    #[rstest]
    // Plain in-range start/stop.
    #[case::plain(1, Some(3), 5, (1, 3))]
    // Negative indices count from the end.
    #[case::negative_start(-3, Some(4), 5, (2, 4))]
    #[case::negative_stop(1, Some(-1), 5, (1, 4))]
    // Out-of-range values clamp rather than error, matching `list.index`/`list.count`.
    #[case::start_too_large(10, None, 5, (5, 5))]
    #[case::stop_too_large(0, Some(10), 5, (0, 5))]
    #[case::start_too_negative(-10, None, 5, (0, 5))]
    // `stop` defaults to `len`.
    #[case::no_stop(2, None, 5, (2, 5))]
    // A `stop` before `start` clamps up to `start`, yielding an empty range rather than panicking.
    #[case::stop_before_start(3, Some(1), 5, (3, 3))]
    #[case::empty(0, None, 0, (0, 0))]
    fn resolve_range_cases(
        #[case] start: isize,
        #[case] stop: Option<isize>,
        #[case] len: usize,
        #[case] expected: (usize, usize),
    ) {
        assert_eq!(resolve_range(start, stop, len), expected);
    }

    #[rstest]
    #[case::zero(0, 1, 0, 0)]
    #[case::offset_only(3, 1, 0, 3)]
    #[case::positive_step(0, 2, 5, 10)]
    #[case::negative_step(10, -2, 3, 4)]
    fn resolve_affine_valid(
        #[case] start: usize,
        #[case] step: isize,
        #[case] i: usize,
        #[case] expected: usize,
    ) {
        assert_eq!(resolve_affine(start, step, i).unwrap(), expected);
    }

    #[test]
    fn resolve_affine_overflow_errors_instead_of_panicking() {
        // `i * step` overflows `isize` here; this must raise rather than wrap or panic
        // (in a debug build, the unchecked equivalent would panic).
        assert!(resolve_affine(0, isize::MAX, 2).is_err());
        assert!(resolve_affine(usize::MAX, 1, 1).is_err());
    }

    /// A frozen owner pyclass, used to test the `SequenceOf::new`/`IteratorOf::new` paths.
    #[pyo3::pyclass(frozen)]
    struct FrozenOwner {
        data: Vec<i64>,
    }

    /// A non-frozen owner pyclass, used to test the
    /// `SequenceOf::new_mut`/`IteratorOf::new_mut` paths.
    #[pyo3::pyclass]
    struct MutOwner {
        data: Vec<i64>,
    }

    /// Build a `Sequence` (bound to Python) over `data`, via `SequenceOf::new`.
    fn make_sequence(py: Python<'_>, data: Vec<i64>) -> Bound<'_, Sequence> {
        let len = data.len();
        let owner = Bound::new(py, FrozenOwner { data }).unwrap();
        SequenceOf::new_fixed(owner, len, |owner: &FrozenOwner, index| {
            Ok(owner.data.get(index).copied())
        })
        .into_pyobject(py)
        .unwrap()
    }

    /// Extract a `Py<PyAny>` returned by `Sequence`/`SequenceIterator` machinery back to `i64`.
    fn as_i64(py: Python<'_>, value: &Py<PyAny>) -> i64 {
        value.bind(py).extract().unwrap()
    }

    /// Collect a (possibly sliced) `Sequence` by indexing `0..len`, for comparison against
    /// the equivalent plain `Vec` slice.
    fn collect(py: Python<'_>, seq: &Bound<'_, Sequence>) -> Vec<i64> {
        let len = seq.borrow().len(py).unwrap();
        (0..len)
            .map(|i| {
                let GetItemValue::One(value) = seq
                    .borrow()
                    .__getitem__(py, GetItemIndex::Int(i as isize))
                    .unwrap()
                else {
                    panic!("indexing with an int must return `GetItemValue::One`");
                };
                as_i64(py, &value)
            })
            .collect()
    }

    /// Slice `seq` using Python's own `slice.indices()` semantics, by building a real
    /// `PySlice` and passing it through `Sequence::__getitem__`.
    fn slice<'py>(
        py: Python<'py>,
        seq: &Bound<'py, Sequence>,
        start: isize,
        stop: isize,
        step: isize,
    ) -> Bound<'py, Sequence> {
        let index = GetItemIndex::Slice(PySlice::new(py, start, stop, step));
        match seq.borrow().__getitem__(py, index).unwrap() {
            GetItemValue::Many(sub) => sub.into_pyobject(py).unwrap(),
            GetItemValue::One(_) => panic!("slicing must return `GetItemValue::Many`"),
        }
    }

    #[test]
    fn len_and_plain_indexing() {
        Python::initialize();
        Python::attach(|py| {
            let seq = make_sequence(py, vec![10, 20, 30, 40, 50]);
            assert_eq!(seq.borrow().__len__(py).unwrap(), 5);
            assert_eq!(collect(py, &seq), vec![10, 20, 30, 40, 50]);

            let GetItemValue::One(last) =
                seq.borrow().__getitem__(py, GetItemIndex::Int(-1)).unwrap()
            else {
                panic!("expected `GetItemValue::One`");
            };
            assert_eq!(as_i64(py, &last), 50);

            assert!(seq.borrow().__getitem__(py, GetItemIndex::Int(5)).is_err());
            assert!(seq.borrow().__getitem__(py, GetItemIndex::Int(-6)).is_err());
        });
    }

    #[test]
    fn slicing_matches_vec_slicing() {
        Python::initialize();
        Python::attach(|py| {
            let data = vec![0, 1, 2, 3, 4, 5, 6, 7, 8, 9];
            let seq = make_sequence(py, data.clone());

            let cases: &[(isize, isize, isize)] = &[
                (0, 10, 1),
                (2, 8, 1),
                (0, 10, 2),
                (1, 10, 3),
                (9, isize::MIN, -1),
                (9, -1, -2),
                (3, 3, 1),
                (0, isize::MAX, 1),
            ];
            for &(start, stop, step) in cases {
                let view = slice(py, &seq, start, stop, step);
                let expected: Vec<i64> = {
                    let py_slice = PySlice::new(py, start, stop, step);
                    let PySliceIndices {
                        start, stop, step, ..
                    } = py_slice.indices(data.len() as isize).unwrap();
                    let mut out = Vec::new();
                    let mut i = start;
                    if step > 0 {
                        while i < stop {
                            out.push(data[i as usize]);
                            i += step;
                        }
                    } else {
                        while i > stop {
                            out.push(data[i as usize]);
                            i += step;
                        }
                    }
                    out
                };
                assert_eq!(
                    collect(py, &view),
                    expected,
                    "slice({start}, {stop}, {step}) mismatch"
                );
            }
        });
    }

    #[test]
    fn chained_slicing_composes_without_revisiting_skipped_items() {
        Python::initialize();
        Python::attach(|py| {
            let data: Vec<i64> = (0..30).collect();
            let seq = make_sequence(py, data);

            // `x[::2][::3]` should behave exactly like `x[::6]`.
            let double_sliced = slice(py, &slice(py, &seq, 0, 30, 2), 0, isize::MAX, 3);
            let direct = slice(py, &seq, 0, 30, 6);
            assert_eq!(collect(py, &double_sliced), collect(py, &direct));
            assert_eq!(collect(py, &direct), vec![0, 6, 12, 18, 24]);

            // Slicing a negative-step view with another negative step composes to a
            // positive step, matching plain `list` semantics.
            let reversed = slice(py, &seq, 29, isize::MIN, -1);
            let re_reversed = slice(py, &reversed, 29, isize::MIN, -1);
            assert_eq!(collect(py, &re_reversed), collect(py, &seq));
        });
    }

    #[test]
    fn deeply_chained_slicing_does_not_panic_at_realistic_depths() {
        Python::initialize();
        Python::attach(|py| {
            let data: Vec<i64> = (0..1_000_000).collect();
            let seq = make_sequence(py, data);

            // Chain 20 levels of `[::2]`: the effective composed step doubles each time
            // (up to `2^20`), well within `isize`, and must resolve in `O(1)` per access
            // regardless of depth (no nested closures to walk through).
            let mut view = seq;
            for _ in 0..20 {
                view = slice(py, &view, 0, isize::MAX, 2);
            }
            assert_eq!(collect(py, &view), vec![0]);
        });
    }

    #[test]
    fn composed_step_overflow_errors_instead_of_panicking() {
        Python::initialize();
        Python::attach(|py| {
            let seq = make_sequence(py, vec![1, 2, 3]);
            let once = slice(py, &seq, 0, isize::MAX, isize::MAX);
            // Composing another non-trivial step must overflow `isize::MAX * 2`
            // and raise `IndexError` rather than panicking.
            let index = GetItemIndex::Slice(PySlice::new(py, 0, isize::MAX, 2));
            assert!(once.borrow().__getitem__(py, index).is_err());
        });
    }

    #[test]
    fn contains_index_and_count() {
        Python::initialize();
        Python::attach(|py| {
            let seq = make_sequence(py, vec![1, 2, 2, 3]);
            let value = |v: i64| v.into_pyobject(py).unwrap().into_any();

            assert!(seq.borrow().__contains__(py, value(2)).unwrap());
            assert!(!seq.borrow().__contains__(py, value(99)).unwrap());

            assert_eq!(seq.borrow().index(py, value(2), 0, None).unwrap(), 1);
            assert_eq!(seq.borrow().index(py, value(2), 2, None).unwrap(), 2);
            assert!(seq.borrow().index(py, value(99), 0, None).is_err());

            assert_eq!(seq.borrow().count(py, value(2)).unwrap(), 2);
            assert_eq!(seq.borrow().count(py, value(99)).unwrap(), 0);
        });
    }

    #[test]
    fn eq_and_repr() {
        Python::initialize();
        Python::attach(|py| {
            let a = make_sequence(py, vec![1, 2, 3]);
            let b = make_sequence(py, vec![1, 2, 3]);
            let c = make_sequence(py, vec![1, 2]);

            assert!(a.borrow().__eq__(py, b.clone().into_any()).unwrap());
            assert!(!a.borrow().__eq__(py, c.into_any()).unwrap());

            let list = pyo3::types::PyList::new(py, [1, 2, 3]).unwrap();
            assert!(a.borrow().__eq__(py, list.into_any()).unwrap());

            assert_eq!(a.borrow().__repr__(py).unwrap(), "[1, 2, 3]");
        });
    }

    #[test]
    fn iter_is_single_pass_and_reiterable() {
        Python::initialize();
        Python::attach(|py| {
            let seq = make_sequence(py, vec![1, 2, 3]);

            let mut iterator = Sequence::__iter__(&seq, py).unwrap();
            let mut collected = Vec::new();
            while let Ok(value) = iterator.__next__(py) {
                collected.push(as_i64(py, &value));
            }
            assert_eq!(collected, vec![1, 2, 3]);
            // Exhausted iterators keep raising `StopIteration`, matching real iterators.
            assert!(iterator.__next__(py).is_err());

            // A fresh call to `__iter__` must produce an independent, fully-reset iterator.
            let mut second = Sequence::__iter__(&seq, py).unwrap();
            assert_eq!(as_i64(py, &second.__next__(py).unwrap()), 1);
        });
    }

    #[test]
    fn reversed_iterates_back_to_front() {
        Python::initialize();
        Python::attach(|py| {
            let seq = make_sequence(py, vec![1, 2, 3]);
            let mut iterator = Sequence::__reversed__(&seq, py).unwrap();
            let mut collected = Vec::new();
            while let Ok(value) = iterator.__next__(py) {
                collected.push(as_i64(py, &value));
            }
            assert_eq!(collected, vec![3, 2, 1]);
        });
    }

    #[test]
    fn iterator_of_yields_a_single_pass_sequence_iterator() {
        Python::initialize();
        Python::attach(|py| {
            let data = vec![4, 5, 6];
            let len = data.len();
            let owner = Bound::new(py, FrozenOwner { data }).unwrap();
            let iterator_of = IteratorOf::new(owner, len, |owner: &FrozenOwner, index| {
                Ok(owner.data.get(index).copied())
            });

            let bound = iterator_of.into_pyobject(py).unwrap();
            let mut collected = Vec::new();
            loop {
                let mut this = bound.borrow_mut();
                match this.__next__(py) {
                    Ok(value) => collected.push(as_i64(py, &value)),
                    Err(_) => break,
                }
            }
            assert_eq!(collected, vec![4, 5, 6]);
        });
    }

    #[test]
    fn new_mut_reads_through_a_mutable_owner() {
        Python::initialize();
        Python::attach(|py| {
            let data = vec![7, 8, 9];
            let len = data.len();
            let owner = Bound::new(py, MutOwner { data }).unwrap();
            let seq: Bound<'_, Sequence> =
                SequenceOf::new_fixed(owner, len, |owner: &MutOwner, index| {
                    Ok(owner.data.get(index).copied())
                })
                .into_pyobject(py)
                .unwrap();

            assert_eq!(collect(py, &seq), vec![7, 8, 9]);
        });
    }

    /// Build a live `Sequence` over a `MutOwner`, returning the owner so tests can mutate it.
    fn make_live(py: Python<'_>, data: Vec<i64>) -> (Bound<'_, MutOwner>, Bound<'_, Sequence>) {
        let owner = Bound::new(py, MutOwner { data }).unwrap();
        let seq = SequenceOf::new_live(
            owner.clone(),
            |owner: &MutOwner| owner.data.len(),
            |owner: &MutOwner, index| Ok(owner.data.get(index).copied()),
        )
        .into_pyobject(py)
        .unwrap();
        (owner, seq)
    }

    fn open_slice<'py>(
        py: Python<'py>,
        seq: &Bound<'py, Sequence>,
        start: isize,
    ) -> Bound<'py, Sequence> {
        // `PySlice::new` always sets an explicit stop, so build `start:` via Python.
        let slice = py
            .import("builtins")
            .unwrap()
            .getattr("slice")
            .unwrap()
            .call1((start, py.None()))
            .unwrap()
            .cast_into::<PySlice>()
            .unwrap();
        match seq
            .borrow()
            .__getitem__(py, GetItemIndex::Slice(slice))
            .unwrap()
        {
            GetItemValue::Many(sub) => sub.into_pyobject(py).unwrap(),
            GetItemValue::One(_) => panic!("slicing must return `GetItemValue::Many`"),
        }
    }

    #[test]
    fn live_view_tracks_growth_and_shrinkage() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_live(py, vec![1, 2, 3]);
            assert_eq!(seq.borrow().__len__(py).unwrap(), 3);

            owner.borrow_mut().data.push(4);
            assert_eq!(collect(py, &seq), vec![1, 2, 3, 4]);

            owner.borrow_mut().data.truncate(2);
            assert_eq!(collect(py, &seq), vec![1, 2]);
            assert!(seq.borrow().__getitem__(py, GetItemIndex::Int(2)).is_err());
        });
    }

    #[test]
    fn live_slices_follow_the_root() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_live(py, vec![0, 1, 2, 3, 4]);
            let bounded = slice(py, &seq, 1, 4, 1);
            let open = open_slice(py, &seq, 1);
            let reversed = slice(py, &seq, 4, isize::MIN, -1);
            assert_eq!(collect(py, &bounded), vec![1, 2, 3]);
            assert_eq!(collect(py, &open), vec![1, 2, 3, 4]);

            // Growth extends only the open-ended slice.
            owner.borrow_mut().data.extend([5, 6]);
            assert_eq!(collect(py, &bounded), vec![1, 2, 3]);
            assert_eq!(collect(py, &open), vec![1, 2, 3, 4, 5, 6]);
            assert_eq!(collect(py, &reversed), vec![4, 3, 2, 1, 0]);

            // Shrinkage truncates every slice rather than erroring.
            owner.borrow_mut().data.truncate(2);
            assert_eq!(collect(py, &bounded), vec![1]);
            assert_eq!(collect(py, &open), vec![1]);
            assert!(collect(py, &reversed).is_empty());
        });
    }

    #[test]
    fn live_iterators_see_mutation() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_live(py, vec![1, 2]);
            let mut forward = Sequence::__iter__(&seq, py).unwrap();
            assert_eq!(as_i64(py, &forward.__next__(py).unwrap()), 1);
            owner.borrow_mut().data.push(3);
            assert_eq!(as_i64(py, &forward.__next__(py).unwrap()), 2);
            assert_eq!(as_i64(py, &forward.__next__(py).unwrap()), 3);
            assert!(forward.__next__(py).is_err());

            let mut backward = Sequence::__reversed__(&seq, py).unwrap();
            assert_eq!(as_i64(py, &backward.__next__(py).unwrap()), 3);
            owner.borrow_mut().data.truncate(1);
            assert!(backward.__next__(py).is_err());
        });
    }

    fn make_mutable(
        py: Python<'_>,
        data: Vec<i64>,
    ) -> (Bound<'_, MutOwner>, Bound<'_, MutableSequence>) {
        let owner = Bound::new(py, MutOwner { data }).unwrap();
        let seq = MutableSequenceOf::<i64, i64>::new(
            owner.clone(),
            |owner| owner.data.len(),
            |owner, index| Ok(owner.data.get(index).copied()),
            |owner, range, items| {
                owner.data.splice(range, items);
                Ok(())
            },
        )
        .into_pyobject(py)
        .unwrap();
        (owner, seq)
    }

    fn py_list<'py>(py: Python<'py>, values: &[i64]) -> Bound<'py, PyAny> {
        pyo3::types::PyList::new(py, values.iter().copied())
            .unwrap()
            .into_any()
    }

    fn int<'py>(py: Python<'py>, value: i64) -> Bound<'py, PyAny> {
        value.into_pyobject(py).unwrap().into_any()
    }

    fn py_slice<'py>(
        py: Python<'py>,
        start: Option<isize>,
        stop: Option<isize>,
        step: Option<isize>,
    ) -> GetItemIndex<'py> {
        let slice = py
            .import("builtins")
            .unwrap()
            .getattr("slice")
            .unwrap()
            .call1((start, stop, step))
            .unwrap()
            .cast_into::<PySlice>()
            .unwrap();
        GetItemIndex::Slice(slice)
    }

    #[test]
    fn mutable_sequence_is_a_live_mutable_sequence() {
        Python::initialize();
        Python::attach(|py| {
            register_abcs(py).unwrap();
            let (owner, seq) = make_mutable(py, vec![1, 2, 3]);
            let abc = py.import("collections.abc").unwrap();
            for name in ["Sequence", "MutableSequence"] {
                assert!(
                    seq.is_instance(&abc.getattr(name).unwrap()).unwrap(),
                    "{name}"
                );
            }

            MutableSequence::append(&seq, int(py, 4)).unwrap();
            assert_eq!(owner.borrow().data, vec![1, 2, 3, 4]);
            // The inherited, read-only behavior sees the change.
            assert_eq!(seq.as_super().get().len(py).unwrap(), 4);
        });
    }

    #[test]
    fn insert_extend_pop_remove_reverse_clear() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_mutable(py, vec![1, 2, 3]);
            let data = || owner.borrow().data.clone();

            MutableSequence::insert(&seq, 0, int(py, 0)).unwrap();
            MutableSequence::insert(&seq, 100, int(py, 9)).unwrap();
            MutableSequence::insert(&seq, -100, int(py, -1)).unwrap();
            assert_eq!(data(), vec![-1, 0, 1, 2, 3, 9]);

            MutableSequence::extend(&seq, py_list(py, &[7, 8])).unwrap();
            assert_eq!(data(), vec![-1, 0, 1, 2, 3, 9, 7, 8]);
            // Extending with itself reads the items before modifying anything.
            MutableSequence::__iadd__(&seq, seq.clone().into_any()).unwrap();
            assert_eq!(data().len(), 16);

            MutableSequence::clear(&seq).unwrap();
            MutableSequence::extend(&seq, py_list(py, &[1, 2, 3, 2])).unwrap();
            assert_eq!(as_i64(py, &MutableSequence::pop(&seq, -1).unwrap()), 2);
            assert_eq!(as_i64(py, &MutableSequence::pop(&seq, 0).unwrap()), 1);
            assert_eq!(data(), vec![2, 3]);
            assert!(MutableSequence::pop(&seq, 2).is_err());

            MutableSequence::remove(&seq, int(py, 3)).unwrap();
            assert!(MutableSequence::remove(&seq, int(py, 3)).is_err());
            MutableSequence::extend(&seq, py_list(py, &[4, 5])).unwrap();
            MutableSequence::reverse(&seq).unwrap();
            assert_eq!(data(), vec![5, 4, 2]);

            MutableSequence::clear(&seq).unwrap();
            assert!(MutableSequence::pop(&seq, -1).is_err());
        });
    }

    #[test]
    fn setitem_and_delitem_match_list_semantics() {
        Python::initialize();
        Python::attach(|py| {
            // Run the same operations against a plain list as the oracle.
            let (owner, seq) = make_mutable(py, (0..10).collect());
            let list = py_list(py, &(0..10).collect::<Vec<_>>());
            let list_ops = |op: &str, index: Bound<'_, PyAny>, value: Option<Bound<'_, PyAny>>| {
                match value {
                    Some(value) => list.set_item(index, value),
                    None => list.del_item(index),
                }
                .unwrap_or_else(|e| panic!("{op}: {e}"));
            };

            // Same-size, growing, and shrinking step-1 slice assignment.
            let cases = vec![
                (Some(1), Some(3), None, vec![20, 30]),
                (Some(1), Some(3), None, vec![40, 50, 60, 70]),
                (Some(2), Some(6), None, vec![]),
                (Some(100), None, None, vec![99]),
                (None, None, Some(2), vec![0, 1, 2, 3, 4]),
                (None, None, Some(-2), vec![8, 7, 6, 5, 4]),
            ];
            for (start, stop, step, values) in cases {
                let index = || py_slice(py, start, stop, step);
                let list_index = py
                    .import("builtins")
                    .unwrap()
                    .getattr("slice")
                    .unwrap()
                    .call1((start, stop, step))
                    .unwrap();
                let value = py_list(py, &values);
                MutableSequence::__setitem__(&seq, index(), value.clone()).unwrap();
                list_ops("set", list_index, Some(value));
                assert_eq!(
                    owner.borrow().data.as_slice(),
                    list.extract::<Vec<i64>>().unwrap()
                );
            }

            // Deletion, including extended slices in either direction.
            for (start, stop, step) in [
                (Some(1), Some(3), None),
                (None, None, Some(2)),
                (None, None, Some(-3)),
            ] {
                MutableSequence::__delitem__(&seq, py_slice(py, start, stop, step)).unwrap();
                let list_index = py
                    .import("builtins")
                    .unwrap()
                    .getattr("slice")
                    .unwrap()
                    .call1((start, stop, step))
                    .unwrap();
                list_ops("del", list_index, None);
                assert_eq!(
                    owner.borrow().data.as_slice(),
                    list.extract::<Vec<i64>>().unwrap()
                );
            }

            // Integer indices, including negative ones.
            MutableSequence::__setitem__(&seq, GetItemIndex::Int(-1), int(py, 42)).unwrap();
            assert_eq!(*owner.borrow().data.last().unwrap(), 42);
            let len = owner.borrow().data.len();
            MutableSequence::__delitem__(&seq, GetItemIndex::Int(0)).unwrap();
            assert_eq!(owner.borrow().data.len(), len - 1);
            assert!(
                MutableSequence::__setitem__(&seq, GetItemIndex::Int(100), int(py, 1)).is_err()
            );
            assert!(MutableSequence::__delitem__(&seq, GetItemIndex::Int(100)).is_err());
        });
    }

    #[test]
    fn extended_slice_assignment_requires_matching_length() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_mutable(py, vec![0, 1, 2, 3]);
            let result = MutableSequence::__setitem__(
                &seq,
                py_slice(py, None, None, Some(2)),
                py_list(py, &[9]),
            );
            assert!(result.is_err());
            assert_eq!(owner.borrow().data, vec![0, 1, 2, 3]);
        });
    }

    #[test]
    fn invalid_items_leave_the_collection_unchanged() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_mutable(py, vec![1, 2, 3]);
            let bad = pyo3::types::PyList::new(py, [py.None()])
                .unwrap()
                .into_any();

            assert!(MutableSequence::append(&seq, py.None().into_bound(py)).is_err());
            assert!(MutableSequence::extend(&seq, py_list(py, &[4]).get_item(0).unwrap()).is_err());
            // The valid prefix of an iterable is not applied if a later item is invalid.
            let mixed =
                pyo3::types::PyList::new(py, [int(py, 4), py.None().into_bound(py)]).unwrap();
            assert!(MutableSequence::extend(&seq, mixed.into_any()).is_err());
            assert!(MutableSequence::__setitem__(&seq, GetItemIndex::Int(0), bad).is_err());
            assert_eq!(owner.borrow().data, vec![1, 2, 3]);
        });
    }

    #[test]
    fn mutating_while_the_owner_is_borrowed_is_an_error() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, seq) = make_mutable(py, vec![1]);
            let _guard = owner.borrow_mut();
            assert!(MutableSequence::append(&seq, int(py, 2)).is_err());
        });
    }

    #[test]
    fn slices_of_a_mutable_sequence_are_read_only_views() {
        Python::initialize();
        Python::attach(|py| {
            let (_owner, seq) = make_mutable(py, vec![1, 2, 3]);
            let view = seq
                .as_super()
                .get()
                .__getitem__(py, py_slice(py, Some(1), None, None))
                .unwrap();
            let GetItemValue::Many(view) = view else {
                panic!("slicing must return a view");
            };
            let view = view.into_pyobject(py).unwrap();
            assert_eq!(collect(py, &view), vec![2, 3]);
            assert!(view.cast::<MutableSequence>().is_err());
        });
    }
}
