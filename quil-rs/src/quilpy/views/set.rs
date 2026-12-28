//! Create and manipulate live, read-only `collections.abc.Set` views exposed to Python.
//!
//! [`SetOf`] wraps closures that read from a set-like collection owned by some Python object
//! and sends them to Python via the [`Set`] class.
//! See the [parent module's](super) documentation for
//! the details of runtime borrow checking and of the owner types supported;
//! the same `BorrowMode` machinery is used here.
//!
//! There is intentionally no mutable counterpart:
//! the only sets we expose are derived from other data (such as `Program.used_qubits`),
//! and letting Python change them would make them inconsistent with their source.
//! Mutating methods are simply absent, so attempting to use one raises `AttributeError`.
//!
//! # Required Interface
//!
//! A [`SetOf`] needs three things when created:
//!
//! * `len` returns the number of elements,
//! * `contains` returns whether an element is present, and
//! * `keys` describes how to get the elements to iterate over, as a [`Keys`].
//!   See [`super::mapping`] for the iteration strategies and the behavior under concurrent modification,
//!   which is the same as for mappings and is **unspecified and subject to change**.
//!
//! # Set Operations
//!
//! We only implement the three methods that every set must have (`__len__`, `__contains__`, `__iter__`).
//! The comparison and arithmetic operators and `isdisjoint` are delegated to the functions in
//! `collections.abc.Set` itself, so they behave exactly as they do for the standard library's sets:
//! they compare equal to any `Set` (including built-in `set` and `frozenset`) with the same elements,
//! and the binary operators return a plain `set`.
//! Elements of a [`SetOf`] are returned as new Python objects, as for the other views.
//!
//! Python values that cannot be converted to the element type are treated as absent,
//! so `x in view` is `False` rather than raising `TypeError`.

use std::marker::PhantomData;
use std::sync::Arc;

use pyo3::{
    conversion::FromPyObjectOwned,
    exceptions::PyStopIteration,
    prelude::*,
    types::{PyAnyMethods, PySet},
    PyClass,
};

#[cfg(feature = "stubs")]
use pyo3_stub_gen::{
    derive::{gen_stub_pyclass, gen_stub_pymethods},
    runtime::PyRuntimeType,
    PyStubType, TypeInfo,
};

use super::borrow::BorrowMode;
use super::mapping::{KeyCursor, KeySource, Keys};

/// Returns the number of elements.
type LenFn = dyn for<'py> Fn(Python<'py>) -> PyResult<usize> + Send + Sync;

/// Returns whether a Python value is an element (`false` if it isn't a valid element type).
type ContainsFn = dyn for<'py> Fn(Python<'py>, &Bound<'py, PyAny>) -> PyResult<bool> + Send + Sync;

/// Register the `Set` class with `collections.abc.Set`.
///
/// This should be called once during module initialization,
/// after the class has been added to the module.
pub(crate) fn register_abcs(py: Python<'_>) -> PyResult<()> {
    py.import("collections.abc")?
        .getattr("Set")?
        .call_method1("register", (py.get_type::<Set>(),))?;
    Ok(())
}

/// An internal Rust type that provides a live, read-only view of a set
/// over data owned by a Python object.
///
/// `E` is the type of the elements returned to Python, and is used only for type stub generation.
pub(crate) struct SetOf<E> {
    set: Set,
    types: PhantomData<E>,
}

impl<E> SetOf<E>
where
    E: for<'py> IntoPyObject<'py> + Send + 'static,
{
    /// Create a new `SetOf` over data owned by a Python object.
    ///
    /// `Q` is the type that Python values are converted to for `contains`.
    pub(crate) fn new<T, Q, L, C>(
        owner: Bound<'_, T>,
        len: L,
        contains: C,
        keys: Keys<T, E>,
    ) -> Self
    where
        T: PyClass + Sync,
        <T as PyClass>::Frozen: BorrowMode,
        Q: for<'py> FromPyObjectOwned<'py>,
        L: Fn(&T) -> usize + Send + Sync + 'static,
        C: Fn(&T, &Q) -> bool + Send + Sync + 'static,
    {
        let len_owner = owner.clone().unbind();
        let len: Arc<LenFn> = Arc::new(move |py: Python<'_>| {
            <T::Frozen as BorrowMode>::with(py, &len_owner, |obj| len(obj))
        });

        let contains_owner = owner.clone().unbind();
        let contains: Arc<ContainsFn> =
            Arc::new(move |py: Python<'_>, value: &Bound<'_, PyAny>| {
                let Ok(value) = value.extract::<Q>() else {
                    return Ok(false);
                };
                <T::Frozen as BorrowMode>::with(py, &contains_owner, |obj| contains(obj, &value))
            });

        let keys = keys.into_source(&owner);

        Self {
            set: Set {
                inner: owner.unbind().into_any(),
                len,
                contains,
                keys,
            },
            types: PhantomData,
        }
    }
}

impl<'py, E> IntoPyObject<'py> for SetOf<E>
where
    E: Send,
{
    type Target = Set;
    type Output = Bound<'py, Self::Target>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> Result<Self::Output, Self::Error> {
        self.set.into_pyobject(py)
    }
}

#[cfg(feature = "stubs")]
impl<E: PyStubType> PyStubType for SetOf<E> {
    fn type_output() -> TypeInfo {
        let TypeInfo {
            name,
            source_module,
            mut import,
            type_refs,
        } = TypeInfo::set_of::<E>();

        // `set_of` automatically adds `builtins`; remove it unless the element type needs it.
        let builtins = "builtins".into();
        if !E::type_output().import.contains(&builtins) {
            import.remove(&builtins);
        }
        import.insert("collections.abc".into());

        TypeInfo {
            name: name.replacen("builtins.set", "collections.abc.Set", 1),
            source_module,
            import,
            type_refs,
        }
    }
}

#[cfg(feature = "stubs")]
impl<E: PyRuntimeType> PyRuntimeType for SetOf<E> {
    fn runtime_type_object(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
        Ok(py.get_type::<Set>().into_any())
    }
}

/// A Python class that supports the read-only `Set` protocol over data owned by a Rust type.
///
/// This is an internal class not intended for direct construction by Python users.
/// Some classes in `quil` return this type to provide idiomatic and optimized data access.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil", name = "_Set", frozen)]
pub(crate) struct Set {
    /// A reference to a Python object that owns the data,
    /// kept for integration with Python's garbage collector.
    inner: Py<PyAny>,
    len: Arc<LenFn>,
    contains: Arc<ContainsFn>,
    keys: KeySource,
}

impl Set {
    fn clone_ref(&self, py: Python<'_>) -> Self {
        Self {
            inner: self.inner.clone_ref(py),
            len: Arc::clone(&self.len),
            contains: Arc::clone(&self.contains),
            keys: self.keys.clone(),
        }
    }

    /// Call the function named `name` from `collections.abc.Set` on this set and `other`.
    fn delegate<'py>(
        slf: &Bound<'py, Self>,
        name: &str,
        other: &Bound<'py, PyAny>,
    ) -> PyResult<Py<PyAny>> {
        let py = slf.py();
        // TODO: intern the import using PyO3's cached import helper.
        py.import("collections.abc")?
            .getattr("Set")?
            .getattr(name)?
            .call1((slf, other))
            .map(Bound::unbind)
    }
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl Set {
    /// Return the number of elements in the set.
    fn __len__(&self, py: Python<'_>) -> PyResult<usize> {
        (self.len)(py)
    }

    /// Return `True` if `value` is an element of the set, otherwise `False`.
    fn __contains__(&self, py: Python<'_>, value: Bound<'_, PyAny>) -> PyResult<bool> {
        (self.contains)(py, &value)
    }

    /// Get an iterator over the set's elements.
    fn __iter__(&self, py: Python<'_>) -> PyResult<SetIterator> {
        Ok(SetIterator {
            set: self.clone_ref(py),
            cursor: self.keys.cursor(py)?,
        })
    }

    /// Return `True` if this set has no elements in common with `other`.
    fn isdisjoint<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "isdisjoint", other)
    }

    fn __le__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__le__", other)
    }

    fn __lt__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__lt__", other)
    }

    fn __ge__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__ge__", other)
    }

    fn __gt__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__gt__", other)
    }

    /// Compare equal to any `Set` with the same elements.
    fn __eq__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__eq__", other)
    }

    fn __and__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__and__", other)
    }

    fn __rand__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__rand__", other)
    }

    fn __or__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__or__", other)
    }

    fn __ror__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__ror__", other)
    }

    fn __sub__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__sub__", other)
    }

    fn __rsub__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__rsub__", other)
    }

    fn __xor__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__xor__", other)
    }

    fn __rxor__<'py>(slf: &Bound<'py, Self>, other: &Bound<'py, PyAny>) -> PyResult<Py<PyAny>> {
        Self::delegate(slf, "__rxor__", other)
    }

    /// Used by the operators inherited from `collections.abc.Set` to build their results,
    /// which are always built-in `set`s.
    #[classmethod]
    fn _from_iterable<'py>(
        _cls: &Bound<'py, pyo3::types::PyType>,
        iterable: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PySet>> {
        PySet::new(
            iterable.py(),
            iterable.try_iter()?.collect::<PyResult<Vec<_>>>()?,
        )
    }

    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let mut elements = Vec::new();
        for element in self.keys.snapshot(py)? {
            elements.push(element.bind(py).repr()?.to_string());
        }
        Ok(if elements.is_empty() {
            "set()".to_string()
        } else {
            format!("{{{}}}", elements.join(", "))
        })
    }

    #[gen_stub(skip)]
    fn __traverse__(&self, visit: ::pyo3::PyVisit<'_>) -> Result<(), ::pyo3::PyTraverseError> {
        visit.call(&self.inner)
    }
}

/// A standalone, single-pass iterator over the elements of a [`Set`].
///
/// This is an internal class not intended for direct construction by Python users.
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil")]
pub(crate) struct SetIterator {
    set: Set,
    cursor: KeyCursor,
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl SetIterator {
    fn __next__(&mut self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        while let Some(element) = self.cursor.next_key(py)? {
            // Skip elements that were removed after iteration began.
            if !self.cursor.may_be_stale() || (self.set.contains)(py, element.bind(py))? {
                return Ok(element);
            }
        }
        Err(PyStopIteration::new_err(()))
    }

    fn __iter__(slf: PyRef<'_, Self>) -> PyRef<'_, Self> {
        slf
    }

    fn __length_hint__(&self, py: Python<'_>) -> usize {
        self.cursor.remaining((self.set.len)(py).unwrap_or(0))
    }

    #[gen_stub(skip)]
    fn __traverse__(&self, visit: ::pyo3::PyVisit<'_>) -> Result<(), ::pyo3::PyTraverseError> {
        visit.call(&self.set.inner)?;
        self.cursor.traverse(&visit)
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use pyo3::types::PyFrozenSet;

    use super::*;

    #[pyo3::pyclass]
    struct Owner {
        data: BTreeSet<i64>,
    }

    fn make<'py>(py: Python<'py>, elements: &[i64]) -> (Bound<'py, Owner>, Bound<'py, Set>) {
        let owner = Bound::new(
            py,
            Owner {
                data: elements.iter().copied().collect(),
            },
        )
        .unwrap();
        let set = SetOf::<i64>::new(
            owner.clone(),
            |owner: &Owner| owner.data.len(),
            |owner: &Owner, value: &i64| owner.data.contains(value),
            Keys::snapshot(|owner: &Owner| owner.data.iter().copied().collect()),
        )
        .into_pyobject(py)
        .unwrap();
        (owner, set)
    }

    fn pyset<'py>(py: Python<'py>, elements: &[i64]) -> Bound<'py, PyAny> {
        PySet::new(py, elements).unwrap().into_any()
    }

    fn to_set(value: Bound<'_, PyAny>) -> BTreeSet<i64> {
        value
            .try_iter()
            .unwrap()
            .map(|x| x.unwrap().extract().unwrap())
            .collect()
    }

    #[test]
    fn is_a_live_set() {
        Python::initialize();
        Python::attach(|py| {
            register_abcs(py).unwrap();
            let (owner, set) = make(py, &[1, 2]);
            let abc = py.import("collections.abc").unwrap();
            assert!(set.is_instance(&abc.getattr("Set").unwrap()).unwrap());
            assert!(!set
                .is_instance(&abc.getattr("MutableSet").unwrap())
                .unwrap());

            assert_eq!(set.len().unwrap(), 2);
            assert!(set.contains(2).unwrap());
            owner.borrow_mut().data.insert(3);
            assert_eq!(set.len().unwrap(), 3);
            assert!(set.contains(3).unwrap());
            // Invalid types are simply not members.
            assert!(!set.contains("x").unwrap());
            assert_eq!(to_set(set.into_any()), BTreeSet::from([1, 2, 3]));
        });
    }

    #[test]
    fn comparisons_and_operators_match_builtin_sets() {
        Python::initialize();
        Python::attach(|py| {
            register_abcs(py).unwrap();
            let (_owner, set) = make(py, &[1, 2, 3]);
            let set = set.into_any();

            assert!(set.eq(pyset(py, &[3, 2, 1])).unwrap());
            assert!(set.eq(PyFrozenSet::new(py, [1, 2, 3]).unwrap()).unwrap());
            assert!(!set.eq(pyset(py, &[1, 2])).unwrap());
            assert!(set.ne(pyset(py, &[1, 2])).unwrap());
            // An unrelated type is simply unequal.
            assert!(!set.eq(py.None()).unwrap());

            assert!(set.ge(pyset(py, &[1, 2])).unwrap());
            assert!(set.gt(pyset(py, &[1, 2])).unwrap());
            assert!(set.le(pyset(py, &[1, 2, 3, 4])).unwrap());
            assert!(!set.lt(pyset(py, &[1, 2, 3])).unwrap());

            assert_eq!(
                to_set(set.bitand(pyset(py, &[2, 3, 4])).unwrap()),
                BTreeSet::from([2, 3])
            );
            assert_eq!(
                to_set(set.bitor(pyset(py, &[4])).unwrap()),
                BTreeSet::from([1, 2, 3, 4])
            );
            assert_eq!(
                to_set(set.sub(pyset(py, &[1])).unwrap()),
                BTreeSet::from([2, 3])
            );
            assert_eq!(
                to_set(set.bitxor(pyset(py, &[3, 4])).unwrap()),
                BTreeSet::from([1, 2, 4])
            );
            // Reflected operators, where the built-in `set` is on the left.
            assert_eq!(
                to_set(pyset(py, &[3, 4]).sub(&set).unwrap()),
                BTreeSet::from([4])
            );
            assert_eq!(
                to_set(pyset(py, &[3, 4]).bitand(&set).unwrap()),
                BTreeSet::from([3])
            );

            let method = |name: &str, other: &[i64]| {
                set.call_method1(name, (pyset(py, other),))
                    .unwrap()
                    .extract::<bool>()
                    .unwrap()
            };
            assert!(method("isdisjoint", &[7, 8]));
            assert!(!method("isdisjoint", &[3, 8]));
        });
    }

    #[test]
    fn iteration_and_repr() {
        Python::initialize();
        Python::attach(|py| {
            let (owner, set) = make(py, &[1, 2, 3]);
            assert_eq!(set.get().__repr__(py).unwrap(), "{1, 2, 3}");
            assert_eq!(make(py, &[]).1.get().__repr__(py).unwrap(), "set()");

            let mut iterator = set.get().__iter__(py).unwrap();
            assert_eq!(iterator.__length_hint__(py), 3);
            assert_eq!(
                iterator.__next__(py).unwrap().extract::<i64>(py).unwrap(),
                1
            );
            owner.borrow_mut().data.remove(&2);
            assert_eq!(
                iterator.__next__(py).unwrap().extract::<i64>(py).unwrap(),
                3
            );
            assert!(iterator.__next__(py).is_err());
        });
    }
}
