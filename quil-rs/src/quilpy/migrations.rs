//! Helpers for migrating Python APIs.

use std::borrow::Cow;

use pyo3::{exceptions::PyTypeError, prelude::*};
#[cfg(feature = "stubs")]
use pyo3_stub_gen::PyStubType;

use crate::quilpy::errors::PyValueError;

/// Accept one of two mutually exclusive parameters, converting them to a single type.
///
/// The first two arguments must be `Option` types.
/// If exactly one of them is `Some`, then it is the value that will be returned.
/// If both are `Some`, then this returns a [`PyValueError::MutuallyExclusive`].
/// If both are `None`, then this returns a default value inferred for the return type.
///
/// If you need to convert the parameters, use a closure instead of just the parameter name.
/// If you need to specify a different default value, provide a closure that returns a `PyResult`.
///
/// As a special case, you can set the default argument as `None` to get `PyResult<Option<_>>`,
/// which will be `Ok(None)` if both parameters are `None` or `Ok(Some(_))` if not an `Err`;
/// the other arguments, if not closures, will be wrapped in `Ok(Some(...))` automatically.
/// In other words, these are all equivalent:
///
/// ```rust,ignore
/// let _: Option<_> = aliased!(a, b, None)?;
/// let _: Option<_> = aliased!(a,               |b| Ok(Some(b)), || Ok(None))?;
/// let _: Option<_> = aliased!(|a| Ok(Some(a)),  b,              || Ok(None))?;
/// let _: Option<_> = aliased!(|a| Ok(Some(a)), |b| Ok(Some(b)), || Ok(None))?;
/// ```
///
/// # Examples
///
/// Below is a function that shows the typical expected usage of this macro.
/// It accepts `foo("X")`, `foo(name="X")`, and `foo(nm="X")`,
/// but not `foo(name="X", nm="X")` nor `foo("X", nm="X")`.
/// The old `nm` parameter has been made keyword-only, so `foo("X", "X")` is also rejected.
/// If both arguments are `None`, this returns the default value for `String`, which is `""`.
/// Note that this permits `foo()`, `foo(name=None, nm=None)`, and `foo("X", nm=None)`;
/// use `@overload`s to provide type stubs that indicate the accepted parameter combinations.
///
/// ```rust,ignore
/// #[pyfunction(signature = (name=None, *, nm=None))]
/// fn foo(name: Option<String>, nm: Option<String>) -> PyResult<String> {
///     aliased!(name, nm)
/// }
/// ```
///
/// This is like the above example, but explicitly rejects both parameters being `None`:
///
/// ```rust,ignore
/// #[pyfunction(signature = (name=None, *, nm=None))]
/// fn foo(name: Option<String>, nm: Option<String>) -> PyResult<String> {
///     aliased!(name, nm, || Err(ValueError::new_err("need a `name`")))
/// }
/// ```
///
/// This shows the macro in its most general form:
///
/// ```rust,ignore
/// #[pyo3(signature = (name=None, *, nm=None))]
/// fn foo(&self, name: Option<String>, nm: Option<i64>) -> PyResult<String> {
///     aliased!(
///         |name| if name.is_empty() {
///             Err(errors::ValueError::new_err("`name` must not be empty"))
///         } else {
///             Ok(name)
///         },
///         |nm| { Ok(nm.to_string()) },
///         || Err(errors::ValueError::new_err("missing required parameter `name`"))
///     )
/// }
/// ```
macro_rules! aliased {
    (
        $(|)?$a:ident$(| $a_to_r:expr)?,
        $(|)?$b:ident$(| $b_to_r:expr)?
    $(, $($default:tt)*)?) => {
        $crate::quilpy::migrations::aliased_impl(
            $a,
            $b,
            $crate::quilpy::migrations::aliased!(@conv    [$($($default)*)?] |$a| $($a_to_r)?),
            $crate::quilpy::migrations::aliased!(@conv    [$($($default)*)?] |$b| $($b_to_r)?),
            $crate::quilpy::migrations::aliased!(@default [$($($default)*)?]),
            stringify!($a),
            stringify!($b),
        )
    };

    (@conv [None]        |$x:ident|        ) => { |$x| Ok(Some($x)) };
    (@conv [$($d:expr)?] |$x:ident|        ) => { |$x| Ok($x) };
    (@conv [$($d:expr)?] |$x:ident| $e:expr) => { |$x| $e };
    (@default [|| $default:expr]) => { || $default };
    (@default [   $default:expr]) => { || Ok($default) };
    (@default []                ) => { || Ok(Default::default()) };
}

pub(crate) use aliased;

#[doc(hidden)]
#[inline]
pub(crate) fn aliased_impl<A, B, R>(
    a: Option<A>,
    b: Option<B>,
    a_to_r: impl FnOnce(A) -> PyResult<R>,
    b_to_r: impl FnOnce(B) -> PyResult<R>,
    default: impl FnOnce() -> PyResult<R>,
    name_a: &'static str,
    name_b: &'static str,
) -> PyResult<R> {
    match (a, b) {
        (Some(a), None) => a_to_r(a),
        (None, Some(b)) => b_to_r(b),
        (None, None) => default(),
        (Some(_), Some(_)) => {
            Err(PyValueError::MutuallyExclusive(name_a.to_string(), name_b.to_string()).into())
        }
    }
}

/// A helper enum to migrate parameters from one signature to another.
///
/// Both `New` and `Old` must implement [`FromPyObject`].
/// If they both implement [`PyStubType`], then so does `Migrate<New, Old>`.
///
/// Typically, you'll want to wrap this in [`Option`]
/// and specify `#[pyo3(signature = (...))]` on the function with default `None`s
/// in order to continue to accept callers that used keyword-based arguments;
/// You should also provide type stub `@overload`s for the different accepted signatures,
/// marking the old signatures with `@deprecated` in the docstring.
///
/// For examples, see the methods in the [`crate::instruction::quilpy`] module,
/// or consider the constructor [`crate::instruction::PauliTerm::__new__`].
pub(crate) enum Migrate<New, Old> {
    New(New),
    Old(Old),
}

impl<'a, 'py, New, Old> FromPyObject<'a, 'py> for Migrate<New, Old>
where
    New: FromPyObject<'a, 'py>,
    Old: FromPyObject<'a, 'py>,
{
    type Error = PyErr;

    fn extract(ob: Borrowed<'a, 'py, PyAny>) -> PyResult<Self> {
        let err_new = match ob.extract::<New>() {
            Ok(v) => return Ok(Self::New(v)),
            Err(e) => e,
        };

        let err_old = match ob.extract::<Old>() {
            Ok(v) => return Ok(Self::Old(v)),
            Err(e) => e,
        };

        let got_name = ob.get_type().qualname();
        let got_name = got_name
            .as_ref()
            .map(|name| name.to_string_lossy())
            .unwrap_or_else(|_| Cow::Borrowed("<failed to extract type name>"));

        let repr = ob.repr();
        let repr = repr
            .as_ref()
            .map(|r| r.to_string_lossy())
            .unwrap_or_else(|_| Cow::Borrowed("<failed to extract obj repr>"));

        let err = PyTypeError::new_err(format!(
            "invalid argument '{got_name}' ({repr}):\n - {}\n - {} (deprecated)",
            err_new.into(),
            err_old.into(),
        ));

        Err(err)
    }
}

#[cfg(feature = "stubs")]
impl<New: PyStubType, Old: PyStubType> PyStubType for Migrate<New, Old> {
    fn type_input() -> pyo3_stub_gen::TypeInfo {
        New::type_input() | Old::type_input()
    }

    fn type_output() -> pyo3_stub_gen::TypeInfo {
        New::type_output() | Old::type_output()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn aliased_impl_prefers_a_when_only_a_is_given() {
        let result = aliased_impl(Some(1), None::<i32>, Ok, Ok, || Ok(0), "a", "b").unwrap();
        assert_eq!(result, 1);
    }

    #[test]
    fn aliased_impl_prefers_b_when_only_b_is_given() {
        let result = aliased_impl(None::<i32>, Some(2), Ok, Ok, || Ok(0), "a", "b").unwrap();
        assert_eq!(result, 2);
    }

    #[test]
    fn aliased_impl_uses_the_default_when_neither_is_given() {
        let result = aliased_impl(None::<i32>, None::<i32>, Ok, Ok, || Ok(42), "a", "b").unwrap();
        assert_eq!(result, 42);
    }

    #[test]
    fn aliased_impl_errors_when_both_are_given() {
        let err = aliased_impl(Some(1), Some(2), Ok, Ok, || Ok(0), "a", "b").unwrap_err();
        let message = err.to_string();
        assert!(message.contains('a') && message.contains('b'));
    }

    #[test]
    fn aliased_impl_runs_the_conversion_closure_for_the_given_side() {
        let result: usize = aliased_impl(
            Some("hello"),
            None::<&str>,
            |s: &str| Ok(s.len()),
            |s: &str| Ok(s.len()),
            || Ok(0),
            "a",
            "b",
        )
        .unwrap();
        assert_eq!(result, 5);
    }

    #[test]
    fn aliased_macro_defaults_to_identity_and_default_value() {
        fn pick(a: Option<String>, b: Option<String>) -> PyResult<String> {
            aliased!(a, b)
        }
        assert_eq!(pick(Some("x".to_string()), None).unwrap(), "x");
        assert_eq!(pick(None, Some("y".to_string())).unwrap(), "y");
        assert_eq!(pick(None, None).unwrap(), "");
        assert!(pick(Some("x".to_string()), Some("y".to_string())).is_err());
    }

    #[test]
    fn aliased_macro_accepts_a_custom_default_value() {
        fn pick(a: Option<u64>, b: Option<u64>) -> PyResult<u64> {
            aliased!(a, b, 99)
        }
        assert_eq!(pick(None, None).unwrap(), 99);
        assert_eq!(pick(Some(5), None).unwrap(), 5);
    }

    #[test]
    fn aliased_macro_accepts_a_custom_default_closure() {
        fn pick(a: Option<u64>, b: Option<u64>) -> PyResult<u64> {
            aliased!(a, b, || Err(pyo3::exceptions::PyValueError::new_err(
                "need `a`"
            )))
        }
        assert!(pick(None, None).is_err());
        assert_eq!(pick(Some(5), None).unwrap(), 5);
    }

    #[test]
    fn aliased_macro_none_default_wraps_results_in_option() {
        fn pick(a: Option<u64>, b: Option<u64>) -> PyResult<Option<u64>> {
            aliased!(a, b, None)
        }
        assert_eq!(pick(None, None).unwrap(), None);
        assert_eq!(pick(Some(5), None).unwrap(), Some(5));
        assert_eq!(pick(None, Some(6)).unwrap(), Some(6));
    }

    #[test]
    fn aliased_macro_supports_custom_conversion_closures_for_both_sides() {
        fn pick(name: Option<String>, nm: Option<i64>) -> PyResult<String> {
            aliased!(
                |name| if name.is_empty() {
                    Err(pyo3::exceptions::PyValueError::new_err(
                        "`name` must not be empty",
                    ))
                } else {
                    Ok(name)
                },
                |nm| Ok(nm.to_string()),
                || Err(pyo3::exceptions::PyValueError::new_err(
                    "missing required parameter `name`"
                ))
            )
        }
        assert_eq!(pick(Some("ok".to_string()), None).unwrap(), "ok");
        assert_eq!(pick(None, Some(5)).unwrap(), "5");
        assert!(pick(Some(String::new()), None).is_err());
        assert!(pick(None, None).is_err());
    }

    #[test]
    fn migrate_from_py_object_prefers_new_over_old() {
        Python::initialize();
        Python::attach(|py| {
            let value = 5i64.into_pyobject(py).unwrap().into_any();
            let migrated: Migrate<i64, String> = value.extract().unwrap();
            assert!(matches!(migrated, Migrate::New(5)));
        });
    }

    #[test]
    fn migrate_from_py_object_falls_back_to_old_when_new_extraction_fails() {
        Python::initialize();
        Python::attach(|py| {
            let value = "x".into_pyobject(py).unwrap().into_any();
            let migrated: Migrate<i64, String> = value.extract().unwrap();
            assert!(matches!(migrated, Migrate::Old(s) if s == "x"));
        });
    }

    #[test]
    fn migrate_from_py_object_errors_when_neither_matches() {
        Python::initialize();
        Python::attach(|py| {
            let value = pyo3::types::PyList::empty(py).into_any();
            let result = value.extract::<Migrate<i64, String>>();
            assert!(result.is_err());
        });
    }
}
