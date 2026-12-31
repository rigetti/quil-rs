use std::convert::Infallible;

use pyo3::{
    prelude::*,
    types::{IntoPyDict as _, PyDict},
    IntoPyObjectExt as _,
};
use rigetti_pyo3::create_init_submodule;

#[cfg(feature = "stubs")]
use pyo3_stub_gen::derive::{gen_stub_pyclass, gen_stub_pymethods};

use crate::{
    expression::{quilpy::ExpressionLike, Expression},
    instruction::WaveformInvocation,
    quilpy::{errors, Seq2},
    waveform::WaveformParameterError,
};

use super::{
    builtin::{quilpy::*, BoxcarKernel, ExplicitCommonBuiltinParameters},
    Waveform, WaveformData,
};

mod sampling {
    use rigetti_pyo3::create_init_submodule;

    use crate::quilpy::errors;

    use super::super::sampling::quilpy::*;

    create_init_submodule! {
        classes: [
            PyIqSamplesIter,
            PyIqSamplesRevIter,
        ],
        complex_enums: [
            PyIqSamples
        ],
        errors: [
            errors::SamplingError,
        ],
    }
}

create_init_submodule! {
    classes: [
        PyWaveform,
        PyBuiltinWaveform,
        PyCommonBuiltinParameters,
        ExplicitCommonBuiltinParameters,
        PyFlat,
        PyGaussian,
        PyDragGaussian,
        PyErfSquare,
        PyHermiteGaussian,
        PyRaisedCosine,
        BoxcarKernel,
    ],
    errors: [
        errors::WaveformError,
        errors::WaveformParameterError,
        errors::WaveformInvocationError,
    ],
    funcs: [ py_apply_phase_and_detuning ],
    submodules: [
        "sampling": sampling::init_submodule,
    ],
}

/// A wrapper around <code>[Py]&lt;[PyAny]&gt;</code> that exposes the simplest useful Rust traits:
///
/// - [`std::fmt::Debug`], which tries to use the Python `repr` if it can and prints out the
///   underlying pointer if it can't.
/// - [`PartialEq`] and [`Eq`], which compare object identity
/// - [`Clone`], which attaches to the Python interpreter and calls [`Py::clone_ref`].
#[derive(FromPyObject, IntoPyObject)]
pub struct PyAnyRust(pub Py<PyAny>);

impl std::fmt::Debug for PyAnyRust {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let Self(any) = self;
        Python::try_attach(|py| any.bind(py).repr().ok().map(|repr| write!(f, "{repr}")))
            .flatten()
            .unwrap_or_else(|| f.debug_tuple("PyAnyRust").field(any).finish())
    }
}

impl PartialEq for PyAnyRust {
    fn eq(&self, other: &Self) -> bool {
        self.0.is(&other.0)
    }
}

impl Eq for PyAnyRust {}

impl Clone for PyAnyRust {
    fn clone(&self) -> Self {
        Python::attach(|py| self.clone_ref(py))
    }
}

impl PyAnyRust {
    pub fn clone_ref<'py>(&self, py: Python<'py>) -> Self {
        Self(self.0.clone_ref(py))
    }

    pub fn clone_ref_ok<'py>(&self, py: Python<'py>) -> Result<Self, Infallible> {
        Ok(self.clone_ref(py))
    }

    pub fn py_eq<'py>(&self, py: Python<'py>, other: &PyAnyRust) -> PyResult<bool> {
        PyAnyMethods::eq(self.0.bind(py), other.0.bind(py))
    }
}

/// A [`WaveformData`] implementor for use from Python, where the individual complex and real fields
/// can be any Python object.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub enum Pythonic {}

impl WaveformData for Pythonic {
    type Real = PyAnyRust;
    type Complex = PyAnyRust;
}

#[derive(Clone, Debug)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[cfg_attr(
    feature = "python",
    pyo3::pyclass(
        module = "quil._quil.waveform",
        name = "Waveform",
        generic,
        subclass,
        from_py_object
    )
)]
pub struct PyWaveform(pub Waveform<Pythonic>);

fn call_on_py_any_rust<'py>(f: &Bound<'py, PyAny>, x: &PyAnyRust) -> PyResult<PyAnyRust> {
    let PyAnyRust(x) = x;
    Ok(PyAnyRust(f.call1((x,))?.unbind()))
}

// This is in its own module so that `Waveform` can refer to the instruction type,
// rather than the (generic) `waveform::Waveform` imported above.
// We could use the full path in the `impl` block, but other than being a little ugly,
// our homegrown PyO3 linter doesn't like it, and it's easier to make that work here.
mod instruction_waveform {
    use super::*;
    use crate::instruction::Waveform;

    #[cfg_attr(feature = "stubs", gen_stub_pymethods)]
    #[pymethods]
    impl Waveform {
        #[new]
        fn __new__(matrix: Seq2<ExpressionLike, Expression>, parameters: Vec<String>) -> Self {
            Self::new(matrix.into(), parameters)
        }
    }
}

/// Wrap the `try_evaluate` methods on the various waveform types to expose them to Python as
/// `evaluate`.
macro_rules! define_py_evaluate {
    ($($name:ident),* $(,)?) => {
        $(
            pastey::paste! {
                #[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
                #[cfg_attr(feature = "stubs", pyo3_stub_gen::derive::gen_stub_pymethods)]
                #[pyo3::pymethods]
                impl [<Py$name>] {
                    #[gen_stub(override_return_type(
                            type_repr = $name "[_OtherReal, _OtherComplex]")
                    )]
                    fn evaluate<'py>(
                        &self,
                        #[gen_stub(override_type(
                            type_repr = "collections.abc.Callable[[_Real], _OtherReal]",
                            imports = ("collections.abc"),
                        ))]
                        real: &Bound<'py, PyAny>,
                        #[gen_stub(override_type(
                            type_repr = "collections.abc.Callable[[_Complex], _OtherComplex]",
                            imports = ("collections.abc"),
                        ))]
                        complex: &Bound<'py, PyAny>
                    ) -> PyResult<Self> {
                        Ok(Self(
                            self.0.as_ref().try_evaluate(
                                |r| call_on_py_any_rust(real, r),
                                |c| call_on_py_any_rust(complex, c),
                            )?
                        ))
                    }
                }
            }
        )*
    };
}

define_py_evaluate! {
    Waveform,
    BuiltinWaveform,
    CommonBuiltinParameters,
    Flat,
    Gaussian,
    DragGaussian,
    ErfSquare,
    HermiteGaussian,
    RaisedCosine,
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl PyWaveform {
    #[staticmethod]
    #[gen_stub(override_return_type(
        type_repr = "Waveform[expression.Expression, expression.Expression]",
        imports = ("quil._quil.expression")
    ))]
    fn from_quil<'py>(py: Python<'py>, invocation: WaveformInvocation) -> PyResult<Self> {
        let into_py_any = |expr: crate::expression::Expression| expr.into_py_any(py).map(PyAnyRust);
        Waveform::new(invocation)?
            .try_evaluate(into_py_any, into_py_any)
            .map(Self)
    }

    #[gen_stub(override_return_type(type_repr = "Waveform[_Real, _Complex]"))]
    #[staticmethod]
    fn builtin(
        #[gen_stub(override_type(type_repr = "BuiltinWaveform[_Real, _Complex]"))]
        waveform: PyBuiltinWaveform,
        #[gen_stub(override_type(type_repr = "CommonBuiltinParameters[_Real, _Complex]"))]
        common_parameters: PyCommonBuiltinParameters,
    ) -> PyResult<Self> {
        Ok(Self(Waveform::Builtin {
            waveform: waveform.0,
            common_parameters: common_parameters.0,
        }))
    }

    #[staticmethod]
    fn custom(
        name: String,
        #[gen_stub(override_type(
            type_repr = "builtins.dict[builtins.str, _Complex]",
            imports = ("builtins")
        ))]
        parameters: Bound<'_, PyDict>,
    ) -> PyResult<Self> {
        Ok(Self(Waveform::Custom {
            name,
            parameters: parameters
                .iter()
                .map(|(name, value)| Ok((name.extract::<String>()?, PyAnyRust(value.unbind()))))
                .collect::<PyResult<_>>()?,
        }))
    }

    #[gen_stub(override_return_type(
        type_repr = "typing.Optional[builtins.tuple[\
                         BuiltinWaveform[_Real, _Complex], \
                         CommonBuiltinParameters[_Real, _Complex]\
                     ]]",
        imports = ("builtins", "typing")
    ))]
    fn as_builtin<'py>(
        &self,
        py: Python<'py>,
    ) -> Option<(PyBuiltinWaveform, PyCommonBuiltinParameters)> {
        match &self.0 {
            Waveform::Builtin {
                waveform,
                common_parameters,
            } => Some((
                PyBuiltinWaveform(
                    waveform
                        .as_ref()
                        .try_evaluate(|r| r.clone_ref_ok(py), |c| c.clone_ref_ok(py))
                        .unwrap_or_else(|never| match never {}),
                ),
                PyCommonBuiltinParameters(
                    common_parameters
                        .as_ref()
                        .try_evaluate(|r| r.clone_ref_ok(py), |c| c.clone_ref_ok(py))
                        .unwrap_or_else(|never| match never {}),
                ),
            )),
            Waveform::Custom { .. } => None,
        }
    }

    #[gen_stub(override_return_type(
        type_repr = "typing.Optional[builtins.tuple[\
                         builtins.str, \
                         builtins.dict[builtins.str, _Complex]\
                     ]]",
        imports = ("builtins", "typing")
    ))]
    fn as_custom<'py>(&self, py: Python<'py>) -> PyResult<Option<(String, Bound<'py, PyDict>)>> {
        Ok(match &self.0 {
            Waveform::Custom { name, parameters } => Some((
                name.clone(),
                parameters
                    .iter()
                    .map(|(pname, PyAnyRust(pvalue))| (pname.clone(), pvalue.bind(py)))
                    .into_py_dict(py)?,
            )),
            Waveform::Builtin { .. } => None,
        })
    }

    fn __eq__<'py>(
        &self,
        py: Python<'py>,
        #[gen_stub(override_type(type_repr = "builtins.object", imports = ("builtins")))]
        other: Bound<'py, PyAny>,
    ) -> PyResult<bool> {
        let Ok(Self(other)) = other.extract() else {
            return Ok(false);
        };

        match (&self.0, other) {
            (
                Waveform::Builtin {
                    waveform,
                    common_parameters,
                },
                Waveform::Builtin {
                    waveform: other_waveform,
                    common_parameters: other_common_parameters,
                },
            ) => Ok(waveform.py_eq_this_type(py, other_waveform)?
                && common_parameters.py_eq_this_type(py, other_common_parameters)?),

            (
                Waveform::Custom { name, parameters },
                Waveform::Custom {
                    name: other_name,
                    parameters: other_parameters,
                },
            ) => {
                if !(name == &other_name && parameters.len() == other_parameters.len()) {
                    return Ok(false);
                }
                for (pname, pvalue1) in parameters {
                    let Some(pvalue2) = other_parameters.get(pname) else {
                        return Ok(false);
                    };
                    if !pvalue1.py_eq(py, pvalue2)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }

            (Waveform::Builtin { .. }, Waveform::Custom { .. })
            | (Waveform::Custom { .. }, Waveform::Builtin { .. }) => Ok(false),
        }
    }

    fn __repr__<'py>(&self, py: Python<'py>) -> PyResult<String> {
        match &self.0 {
            Waveform::Builtin {
                waveform,
                common_parameters,
            } => Ok(format!(
                "waveform.builtin(waveform={}, common_parameters={})",
                waveform.py_repr(py)?,
                common_parameters.py_repr(py)?
            )),
            Waveform::Custom { name, parameters } => Ok(format!(
                "waveform.custom(name={name:?}, parameters={parameters:?})"
            )),
        }
    }

    // PyQuil v4-compatible methods.
    fn get_parameter<'py>(&self, py: Python<'py>, name: &str) -> PyResult<Bound<'py, PyAny>> {
        match &self.0 {
            Waveform::Builtin {
                common_parameters, ..
            } => match name {
                "duration" => common_parameters.duration.into_bound_py_any(py),
                "scale" => common_parameters.scale.clone().into_bound_py_any(py),
                "phase" => common_parameters.phase.clone().into_bound_py_any(py),
                "detuning" => common_parameters.detuning.clone().into_bound_py_any(py),
                _ => py.None().into_bound_py_any(py),
            },
            Waveform::Custom { parameters, .. } => match parameters.get(name) {
                Some(value) => value.clone_ref(py).into_bound_py_any(py),
                None => py.None().into_bound_py_any(py),
            },
        }
    }

    fn set_parameter<'py>(&mut self, name: &str, value: Bound<'py, PyAny>) -> PyResult<()> {
        match &mut self.0 {
            Waveform::Builtin {
                ref mut common_parameters,
                ..
            } => match name {
                "duration" => {
                    common_parameters.duration = value.extract()?;
                }
                "scale" => {
                    common_parameters.scale = value.extract()?;
                }
                "phase" => {
                    common_parameters.phase = value.extract()?;
                }
                "detuning" => {
                    common_parameters.detuning = value.extract()?;
                }
                _ => {
                    Err(WaveformParameterError::Extra(vec![name.to_string()]))?;
                }
            },
            Waveform::Custom { parameters, .. } => {
                if value.is_none() {
                    parameters.shift_remove(name);
                } else {
                    parameters.insert(name.to_string(), PyAnyRust(value.unbind()));
                }
            }
        }
        Ok(())
    }
}
