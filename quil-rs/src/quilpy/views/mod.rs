//! Live views over Python-owned collections, exposed as `collections.abc` types.
//!
//! * [`sequence`] provides [`sequence::SequenceOf`], [`MutableSequenceOf`], and [`IteratorOf`],
//!   which are sent to Python as the `Sequence`, `MutableSequence`, and iterator classes.
//! * [`mapping`] provides [`mapping::MappingOf`] and [`mapping::MutableMappingOf`],
//!   which are sent to Python as the `Mapping` and `MutableMapping` classes.
//! * [`borrow`] holds [`borrow::BorrowMode`], the machinery shared by both
//!   to borrow the owner object depending on whether its `PyClass` is frozen.
//!
//! Each view wraps closures that read from (and, for mutable views, write to)
//! a collection owned by some Python object, and none of them copy that collection.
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
//!     fn data<'py>(slf: &Bound<'py, Self>, py: Python<'py>) -> views::sequence::SequenceOf<i32> {
//!         views::sequence::SequenceOf::new_fixed(slf, slf.get().data.len(), |obj: &Self, index| {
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
//! Typically, PyO3 handles this check for us using Python's reference counting system,
//! but it allows us to opt-out of this runtime borrow checking using `#[pyclass(frozen)]`,
//! in which case we cannot get a mutable reference to the data from a Python object instance.
//! The upshot is that we can reference the data without interacting with the Python interpreter,
//! and hence can avoid any chance of a runtime borrow check failure.

mod borrow;
pub(crate) mod mapping;
pub(crate) mod sequence;
pub(crate) mod set;
pub(crate) mod source;

use pyo3::prelude::*;

pub(crate) use mapping::{
    KVPairs, Keys, Mapping, MappingIterator, MappingOf, MutableMapping, MutableMappingOf,
};
pub(crate) use sequence::{
    IteratorOf, MutableSequence, MutableSequenceOf, Sequence, SequenceIterator, SequenceOf,
};
pub(crate) use set::{Set, SetIterator, SetOf};
pub(crate) use source::{field, FnSource, IndexMapSource, MappingSource, MutableMappingSource};

/// Register all of the view classes with the corresponding `collections.abc` classes.
pub(crate) fn register_abcs(py: Python<'_>) -> PyResult<()> {
    sequence::register_abcs(py)?;
    mapping::register_abcs(py)?;
    set::register_abcs(py)
}
