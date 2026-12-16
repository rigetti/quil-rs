//! Runtime borrow checking for views over Python-owned data.
//!
//! [`BorrowMode`] lets the sequence and mapping views share one code path
//! for frozen and mutable owner types.

use pyo3::{
    prelude::*,
    pyclass::boolean_struct::{False, True},
    PyClass,
};

/// Type-trickery to allow specialization of the sequence and mapping views
/// for frozen vs. mutable owners.
#[doc(hidden)]
pub(crate) trait BorrowMode {
    /// Run `f` on a shared reference to some Python-owned data,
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
