use std::collections::HashSet;
use std::ops::Range;
use std::str::FromStr;

use indexmap::IndexMap;
use numpy::{Complex64, PyArray2, ToPyArray};
use pyo3::{
    conversion::FromPyObjectOwned,
    exceptions::{PyTypeError, PyUnicodeDecodeError, PyValueError},
    prelude::*,
    types::{PyBytes, PyFunction, PyRange, PyTuple},
    PyErr,
};
use rigetti_pyo3::{create_init_submodule, impl_repr};

#[cfg(feature = "stubs")]
use pyo3_stub_gen::derive::{gen_stub_pyclass, gen_stub_pyclass_complex_enum, gen_stub_pymethods};

use crate::instruction::quilpy::AnyInstruction;
use crate::instruction::{CircuitDefinition, GateDefinition, Label};
use crate::quilpy::{OneOrMore, Seq2};
use crate::{
    instruction::{
        quilpy::OwnedGateSignature, CalibrationDefinition, Declaration, DefaultHandler,
        ExternPragmaMap, FrameAttributes, FrameIdentifier, Gate, Instruction,
        MeasureCalibrationDefinition, Measurement, MemoryReference, Qubit, QubitPlaceholder,
        Target, TargetPlaceholder, Waveform,
    },
    quil::Quil,
    quilpy::{errors, impl_to_quil, py_deprecated, views},
};

use super::{
    analysis::{
        BasicBlock, BasicBlockOwned, BasicBlockScheduleError, BasicBlockTerminator,
        ControlFlowGraph, ControlFlowGraphOwned, QubitGraph, QubitGraphError,
    },
    scheduling::{ComputedScheduleItem, Schedule, Seconds, TimeSpan},
    CalibrationExpansion, CalibrationSource, Calibrations, DefGateSequenceExpansion,
    ExpansionResult, FrameSet, InstructionIndex, MemoryRegion, Program, Result, Section, SourceMap,
    SourceMapEntry, SourceMapIndexable,
};

create_init_submodule! {
    classes: [
        BasicBlockOwned, // Python name: BasicBlock
        CalibrationExpansion,
        CalibrationSource,
        Calibrations, // Python: CalibrationSet
        ControlFlowGraphOwned, // Python: ControlFlowGraph
        FlatExpansionResult,
        FrameSet,
        InstructionSourceMap,
        InstructionSourceMapEntry,
        MemoryRegion,
        OwnedDefGateSequenceExpansion,
        Program,
        PyScheduleSeconds,
        ScheduleSecondsItem,
        TimeSpanSeconds
    ],
    complex_enums: [ CalibrationSource, FlatExpansionResult ],
    errors: [
        errors::ProgramError,
        errors::ComputedScheduleError,
        errors::BasicBlockScheduleError,
        errors::QubitGraphError
    ],
}

pub(crate) fn post_init(m: &Bound<'_, PyModule>) -> PyResult<()> {
    let py = m.py();

    m.add("InstructionIndex", py.get_type::<pyo3::types::PyInt>())?;
    m.add("Seconds", py.get_type::<pyo3::types::PyFloat>())?;

    Ok(())
}

impl_repr!(BasicBlockOwned);
impl_repr!(CalibrationExpansion);
impl_repr!(Calibrations);
impl_repr!(CalibrationSource);
impl_repr!(ControlFlowGraphOwned);
impl_repr!(FrameSet);
impl_repr!(FlatExpansionResult);
impl_repr!(MemoryRegion);
impl_repr!(Program);
impl_repr!(PyScheduleSeconds);
impl_repr!(ScheduleSecondsItem);
impl_repr!(TimeSpanSeconds);

impl_to_quil!(Program);

type ExpandedProgram = (Program, InstructionSourceMap);

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl Program {
    /// Parse a `Program` from a string.
    ///
    /// # Errors
    ///
    /// Raises a `ProgramError` if the string isn't a valid ``Quil`` expression.
    #[staticmethod]
    fn parse(input: &str) -> Result<Self> {
        <Self as std::str::FromStr>::from_str(input)
    }

    // TODO: The remaining properties (`frames`, `calibrations`, `pragma_extern_map`, `used_qubits`)
    // should have live views for getters, similar to `instructions` and the definition mappings.

    // TODO(migration-guide):
    // Previously, `quil` used auto-generated setters for `Program` attributes,
    // but that has a high risk of breaking the `Program`'s internal state.
    // PyQuil wraps `quil`'s `Program` class, and currently relies on being able to do that.
    // We could probably just make those properties read-only
    // and provide methods to add/remove/modify the relevant instructions,
    // particularly if a "live mapping view" implementation is too unwieldy to implement.
    // It would be a breaking change for `quil` users, but it can hidden by PyQuil.

    // Note: The overrides below are to work around mypy issues with the type names.
    // See: https://github.com/python/mypy/issues/4146
    // See: https://github.com/Jij-Inc/pyo3-stub-gen/issues/493
    // Note: Some of these fields use auto-generated getters from PyO3.  See the `Program` struct.
    #[setter]
    fn set_calibrations(&mut self, calibrations: Calibrations) {
        self.calibrations = calibrations;
    }

    #[gen_stub(override_return_type(
        type_repr = "builtins.dict[typing.Optional[builtins.str], builtins.list[_quil.instructions.Instruction]]",
        imports = ("quil._quil", "builtins", "typing"),
    ))]
    #[getter]
    fn pragma_extern_map(&self) -> ExternPragmaMap {
        self.extern_pragma_map.clone()
    }

    #[setter]
    fn set_frames(&mut self, frames: FrameSet) {
        self.frames = frames;
    }

    /// Return a live, mutable view of the program's memory declarations, keyed by name.
    ///
    /// This is a view over the same data as `memory_regions`,
    /// but the returned values are `Declaration`s rather than `MemoryRegion`s.
    /// See the documentation on the `Program` class for important caveats about such views.
    #[getter(declarations)]
    fn py_declarations(slf: Bound<'_, Self>) -> views::MutableMappingOf<String, Declaration> {
        string_map_view(
            slf,
            |program| &program.memory_regions,
            |program| &mut program.memory_regions,
            |name, region: &MemoryRegion| Declaration {
                name: name.to_string(),
                size: region.size.clone(),
                sharing: region.sharing.clone(),
            },
            |key, declaration: Declaration| {
                check_key_matches_name("declaration", key, &declaration.name)?;
                Ok(MemoryRegion {
                    size: declaration.size,
                    sharing: declaration.sharing,
                })
            },
        )
    }

    /// Return a live, mutable view of the program's memory regions, keyed by name.
    ///
    /// See the documentation on the `Program` class for important caveats about such views.
    #[getter(memory_regions)]
    fn py_memory_regions(slf: Bound<'_, Self>) -> views::MutableMappingOf<String, MemoryRegion> {
        string_map_view(
            slf,
            |program| &program.memory_regions,
            |program| &mut program.memory_regions,
            |_, region: &MemoryRegion| region.clone(),
            |_, region: MemoryRegion| Ok(region),
        )
    }

    /// Replace all of the program's memory regions with the entries of the given mapping.
    #[setter(memory_regions)]
    fn set_memory_regions(
        slf: &Bound<'_, Self>,
        #[gen_stub(override_type(
            type_repr = "typing.Mapping[builtins.str, MemoryRegion]",
            imports = ("builtins", "typing"),
        ))]
        memory_regions: &Bound<'_, PyAny>,
    ) -> PyResult<()> {
        replace_string_map(
            slf,
            memory_regions,
            |program| &mut program.memory_regions,
            |_, region: MemoryRegion| Ok(region),
        )
    }

    /// Return a live, mutable view of the program's waveform definitions, keyed by name.
    ///
    /// See the documentation on the `Program` class for important caveats about such views.
    #[getter(waveforms)]
    fn py_waveforms(slf: Bound<'_, Self>) -> views::MutableMappingOf<String, Waveform> {
        string_map_view(
            slf,
            |program| &program.waveforms,
            |program| &mut program.waveforms,
            |_, waveform: &Waveform| waveform.clone(),
            |_, waveform: Waveform| Ok(waveform),
        )
    }

    /// Replace all of the program's waveforms with the entries of the given mapping.
    #[setter(waveforms)]
    fn set_waveforms(
        slf: &Bound<'_, Self>,
        #[gen_stub(override_type(
            type_repr = "typing.Mapping[builtins.str, _quil.instructions.Waveform]",
            imports = ("quil._quil", "builtins", "typing"),
        ))]
        waveforms: &Bound<'_, PyAny>,
    ) -> PyResult<()> {
        replace_string_map(
            slf,
            waveforms,
            |program| &mut program.waveforms,
            |_, waveform: Waveform| Ok(waveform),
        )
    }

    /// Returns a live, mutable view of the program's gate definitions, keyed by name.
    ///
    /// See the documentation on the `Program` class for important caveats about such views.
    ///
    /// A `GateDefinition` can only be stored under its own `name`;
    /// attempting to store it under another key raises a `ValueError`.
    #[getter(gate_definitions)]
    fn py_gate_definitions(
        slf: Bound<'_, Self>,
    ) -> views::MutableMappingOf<String, GateDefinition> {
        string_map_view(
            slf,
            |program| &program.gate_definitions,
            |program| &mut program.gate_definitions,
            |_, definition: &GateDefinition| definition.clone(),
            store_gate_definition,
        )
    }

    /// Replace all of the program's gate definitions with the entries of the given mapping.
    ///
    /// A `GateDefinition` can only be stored under its own `name`;
    /// attempting to store it under another key raises a `ValueError`.
    #[setter(gate_definitions)]
    fn set_gate_definitions(
        slf: &Bound<'_, Self>,
        #[gen_stub(override_type(
            type_repr = "typing.Mapping[builtins.str, _quil.instructions.GateDefinition]",
            imports = ("quil._quil", "builtins", "typing"),
        ))]
        gate_definitions: &Bound<'_, PyAny>,
    ) -> PyResult<()> {
        replace_string_map(
            slf,
            gate_definitions,
            |program| &mut program.gate_definitions,
            store_gate_definition,
        )
    }

    /// Return a live, mutable view of the program's circuit definitions, keyed by name.
    ///
    /// See the documentation on the `Program` class for important caveats about such views.
    ///
    /// A `CircuitDefinition` can only be stored under its own `name`;
    /// attempting to store it under another key raises a `ValueError`.
    #[getter(circuits)]
    fn py_circuits(slf: Bound<'_, Self>) -> views::MutableMappingOf<String, CircuitDefinition> {
        string_map_view(
            slf,
            |program| &program.circuits,
            |program| &mut program.circuits,
            |_, circuit: &CircuitDefinition| circuit.clone(),
            store_circuit_definition,
        )
    }

    /// Replace all of the program's circuit definitions with the entries of the given mapping.
    ///
    /// A `CircuitDefinition` can only be stored under its own `name`;
    /// attempting to store it under another key raises a `ValueError`.
    #[setter(circuits)]
    fn set_circuits(
        slf: &Bound<'_, Self>,
        #[gen_stub(override_type(
            type_repr = "typing.Mapping[builtins.str, _quil.instructions.CircuitDefinition]",
            imports = ("quil._quil", "builtins", "typing"),
        ))]
        circuits: &Bound<'_, PyAny>,
    ) -> PyResult<()> {
        replace_string_map(
            slf,
            circuits,
            |program| &mut program.circuits,
            store_circuit_definition,
        )
    }

    /// Return a live, mutable view over the program's instructions.
    ///
    /// The return value is a `collections.abc.MutableSequence` over the instructions
    /// that reflects later changes to the program.
    /// See the documentation on the `Program` class for important caveats about such view.
    ///
    /// The view reflects only the program's body instructions,
    /// that is, instructions _other than_ definitions, memory declarations, and `PRAGMA EXTERN`s.
    ///
    /// You can use this view to mutate the program's instructions,
    /// by appending/extending it, inserting/deleting from it, or assigning to a slice of it;
    /// however, you only do so with body instructions, as described above.
    /// Attempting to add other instructions will raise a `ValueError`;
    /// use `add_instruction`/`add_instructions` instead.
    #[getter(instructions)]
    fn py_instructions(
        slf: Bound<'_, Self>,
    ) -> views::MutableSequenceOf<Instruction, AnyInstruction> {
        views::MutableSequenceOf::new(
            slf,
            |program| program.instructions.len(),
            |program, index| Ok(program.instructions.get(index).cloned()),
            |program, range, items| {
                program.splice_instructions(range, items.into_iter().map(Into::into))
            },
        )
    }

    // TODO(migration-guide):
    // PyQuil v4's `instruction` property returned a list of `p.declarations + p.instructions`,
    // although setting it only replaced the program's body instructions,
    // keeping all existing declarations, definitions, and pragmas.
    // For consistency, our `instruction` property only provides access to the body instructions,
    // if set to another list of instructions, it only permits body instructions.
    // This is no doubt a behavioral change, but arguably a bug fix:
    // existing code that sets the instructions will only break if it were buggy,
    // but code that relied on `p.instructions` starting with memory declarations may break;
    // however, `quil`'s `instruction` property always returned only body instructions,
    // and PyQuil v5 still has its own `Program` wrapper, so we can provide the old behavior there.

    /// Replace the program's instructions with the given sequence of instructions.
    ///
    /// This method is equivalent to clearing the program's current `instructions`
    /// and then calling `add_instructions` with the given instructions.
    /// Like modifications via `Program.instructions`, it only accepts body `Instruction`s,
    /// and will raise an error if any other instruction kind is provided.
    #[setter(instructions)]
    fn set_instructions(
        // See py_add_instruction for why we don't use `&mut self` here.
        slf: Bound<'_, Self>,
        instructions: Seq2<AnyInstruction, Instruction>,
    ) -> PyResult<()> {
        let mut program = slf.try_borrow_mut()?;
        let range = 0..program.instructions.len();
        program.splice_instructions(range, instructions)
    }

    /// This is an alternative alias for `instructions`.
    #[getter(body_instructions)]
    fn py_body_instructions(
        slf: Bound<'_, Self>,
    ) -> views::MutableSequenceOf<Instruction, AnyInstruction> {
        Self::py_instructions(slf)
    }

    /// This is an alternative alias for `instructions`.
    #[setter(body_instructions)]
    fn set_body_instructions(
        slf: Bound<'_, Self>,
        instructions: Seq2<AnyInstruction, Instruction>,
    ) -> PyResult<()> {
        Self::set_instructions(slf, instructions)
    }

    #[gen_stub(override_return_type(
        type_repr = "builtins.set[_quil.instructions.Qubit]",
        imports = ("quil._quil", "builtins"),
    ))]
    #[getter]
    fn used_qubits(&self) -> HashSet<Qubit> {
        self.used_qubits.clone()
    }

    /// Return the [control flow graph][] of the program.
    ///
    /// [control flow graph]: https://en.wikipedia.org/wiki/Control-flow_graph
    fn control_flow_graph(&self) -> ControlFlowGraphOwned {
        ControlFlowGraphOwned::from(ControlFlowGraph::from(self))
    }

    /// Return a deep copy of the `Program`.
    fn copy(&self) -> Self {
        self.clone()
    }

    /// Expand any instructions in the program which have a matching calibration,
    /// leaving the others unchanged.
    /// Return the expanded copy of the program
    /// and a source mapping describing the expansions made.
    #[pyo3(name = "expand_calibrations_with_source_map")]
    fn py_expand_calibrations_with_source_map(&self) -> Result<ExpandedProgram> {
        let (expanded, source_map) = self.expand_calibrations_with_source_map()?;
        Ok((expanded, source_map.into()))
    }

    /// Expand any instructions in the program which have a matching sequence gate definition, leaving
    /// the others unchanged. Note, the new program will drop any gate definitions which are no longer
    /// referenced in the program.
    ///
    /// Recurses through each instruction while ensuring there is no cycle in the expansion graph (i.e. no sequence
    /// gate definitions expand directly or indirectly into itself).
    ///
    /// :param predicate: If provided, only sequence gate definitions which match the predicate will be expanded.
    /// Defaults to expanding all sequence gate definitions.
    ///
    /// Return the expanded copy of the program and a source mapping describing the expansions made.
    ///
    /// # Example
    ///
    /// See `expand_defgate_sequences`.
    #[pyo3(
        signature = (predicate = None),
        name = "expand_defgate_sequences_with_source_map",
    )]
    fn py_expand_defgate_sequences_with_source_map<'py>(
        &self,
        py: Python<'py>,
        #[gen_stub(
            override_type(
                type_repr="typing.Optional[collections.abc.Callable[[builtins.str], builtins.bool]]",
                imports=("collections.abc", "builtins", "typing")
            )
        )]
        predicate: Option<&Bound<'py, PyFunction>>,
    ) -> Result<ExpandedProgram> {
        let (expanded_program, source_map) =
            self.expand_defgate_sequences_with_source_map(|key: &str| -> bool {
                predicate.is_none_or(|f| match call_user_func(py, f, key) {
                    Ok(val) => val,
                    Err(err) => panic!("error calling predicate: {err}"),
                })
            })?;

        Ok((expanded_program, source_map.into()))
    }

    /// Expand any instructions in the program which have a matching sequence gate definition, leaving
    /// the others unchanged.
    ///
    /// Recurses through each instruction while ensuring there is no cycle in the expansion graph (i.e. no sequence
    /// gate definitions expand directly or indirectly into itself).
    ///
    /// :param predicate: If provided, only sequence gate definitions which match the predicate will be expanded.
    ///     Defaults to expanding all sequence gate definitions.
    ///
    /// # Example
    ///
    /// Below, we show the results of gate sequence expansion on a program that has two gate
    /// sequence definitions. The first, `seq1`, has a matching calibration and we do not
    /// want to expand it. The second, `seq2`, does not have a matching calibration and
    /// we do want to expand it.
    ///
    /// >>> quil = '''
    /// ... DEFCAL seq1 0 1:
    /// ...     FENCE 0 1
    /// ...     NONBLOCKING PULSE 0 "rf" drag_gaussian(duration: 6.000000000000001e-08, fwhm: 1.5000000000000002e-08, t0: 3.0000000000000004e-08, anh: -190000000.0, alpha: -1.6453719598238201, scale: 0.168265925924524, phase: 0.0, detuning: 0)
    /// ...     NONBLOCKING PULSE 1 "rf" drag_gaussian(duration: 6.000000000000001e-08, fwhm: 1.5000000000000002e-08, t0: 3.0000000000000004e-08, anh: -190000000.0, alpha: -1.6453719598238201, scale: 0.168265925924524, phase: 0.0, detuning: 0)
    /// ...     FENCE 0 1
    /// ...
    /// ... DEFGATE seq1() a b AS SEQUENCE:
    /// ...     RX(pi/2) a
    /// ...     RX(pi/2) b
    /// ...
    /// ... DEFGATE seq2(%theta, %psi, %phi) a AS SEQUENCE:
    /// ...     RZ(%theta) a
    /// ...     RX(pi/2) a
    /// ...     RZ(%phi) a
    /// ...
    /// ... seq1 0 1
    /// ... seq2(1.5707963267948966, 3.141592653589793, 0) 0
    /// ... seq2(3.141592653589793, 0, 1.5707963267948966) 1
    /// ... '''
    /// >>> program = Program.parse(quil);
    /// >>> calibrated_gate_names = {calibration.identifier.name for calibration in program.calibrations.calibrations}
    /// >>> expanded_program = program.expand_defgate_sequences(lambda name: name not in calibrated_gate_names)
    /// >>>
    /// >>> expected_quil = '''
    /// ... DEFCAL seq1 0 1:
    /// ...     FENCE 0 1
    /// ...     NONBLOCKING PULSE 0 "rf" drag_gaussian(duration: 6.000000000000001e-08, fwhm: 1.5000000000000002e-08, t0: 3.0000000000000004e-08, anh: -190000000.0, alpha: -1.6453719598238201, scale: 0.168265925924524, phase: 0.0, detuning: 0)
    /// ...     NONBLOCKING PULSE 1 "rf" drag_gaussian(duration: 6.000000000000001e-08, fwhm: 1.5000000000000002e-08, t0: 3.0000000000000004e-08, anh: -190000000.0, alpha: -1.6453719598238201, scale: 0.168265925924524, phase: 0.0, detuning: 0)
    /// ...     FENCE 0 1
    /// ...
    /// ... DEFGATE seq1 a b AS SEQUENCE:
    /// ...     RX(pi/2) a
    /// ...     RX(pi/2) b
    /// ...
    /// ... seq1 0 1
    /// ...
    /// ... RZ(1.5707963267948966) 0
    /// ... RX(pi/2) 0
    /// ... RZ(3.141592653589793) 0
    /// ... RX(pi/2) 0
    /// ... RZ(0) 0
    /// ...
    /// ... RZ(3.141592653589793) 1
    /// ... RX(pi/2) 1
    /// ... RZ(0) 1
    /// ... RX(pi/2) 1
    /// ... RZ(1.5707963267948966) 1
    /// ... '''
    /// >>>
    /// >>> expected_program = Program.parse(expected_quil)
    /// >>>
    /// >>> assert expanded_program == expected_program
    ///
    // NOTE: A similar example is documented in the Rust documentation for `Program::expand_defgate_sequences`.
    // These examples should be kept in sync.
    #[pyo3(signature = (predicate = None), name = "expand_defgate_sequences")]
    fn py_expand_defgate_sequences<'py>(
        &self,
        py: Python<'py>,
        #[gen_stub(
            override_type(
                type_repr="typing.Optional[collections.abc.Callable[[builtins.str], builtins.bool]]",
                imports=("collections.abc", "builtins", "typing")
            )
        )]
        predicate: Option<&Bound<'py, PyAny>>,
    ) -> Result<Self> {
        self.clone().expand_defgate_sequences(|key: &str| -> bool {
            predicate.is_none_or(|f| match call_user_func(py, f, key) {
                Ok(val) => val,
                Err(err) => panic!("error calling predicate: {err}"),
            })
        })
    }

    /// Add an instruction to the end of the program.
    ///
    /// Note, parsing extern signatures is deferred here to maintain infallibility
    /// of [`Program::add_instruction`]. This means that invalid `PRAGMA EXTERN`
    /// instructions are still added to the [`Program::extern_pragma_map`];
    /// duplicate `PRAGMA EXTERN` names are overwritten.
    #[pyo3(name = "add_instruction")]
    fn py_add_instruction(&mut self, instruction: AnyInstruction) {
        self.add_instruction(instruction.into());
    }

    /// Add one or more instructions to the end of the program.
    #[pyo3(name = "add_instructions", signature = (instructions, *more))]
    fn py_add_instructions<'py>(
        // This manages borrowing itself so that `pgm.add_instructions(pgm.instructions)` works;
        // if we used `&mut self`, `pgm` is mutably borrowed before `instructions` is extracted,
        // and so an attempt to (immutably) borrow `pgm.instructions` would cause a borrow error.
        slf: &Bound<'py, Self>,
        instructions: OneOrMore<AnyInstruction, Instruction>,
        more: Seq2<AnyInstruction, Instruction>,
    ) -> PyResult<()> {
        // At the moment, has `Seq2`/`OneOrMore` have done their extractions,
        // so there's no danger that iterating over `instructions` conflicts with borrowing `slf`
        // (though as usual, it's possible `slf` is borrowed elsewhere).
        // Consequently, at this point we can simply iterate the instructions and add them.
        //
        // Hypothetically, we could use a different implementation or type for those parameters
        // to have a delayed extraction method, mainly to be more memory efficient,
        // though at the cost of a more complex implementation to handle the borrow errors.
        let mut program = slf.try_borrow_mut()?;
        instructions
            .into_iter()
            .chain(more)
            .for_each(|i| program.add_instruction(i));
        Ok(())
    }

    /// Return a new ``Program`` containing only the instructions
    /// for which `predicate` returns true.
    #[pyo3(name = "filter_instructions")]
    fn py_filter_instructions<'py>(
        &self,
        py: Python<'py>,
        #[gen_stub(
            override_type(
                type_repr="collections.abc.Callable[[_quil.instructions.Instruction], builtins.bool]",
                imports=("quil._quil", "collections.abc", "builtins")
            )
        )]
        predicate: &Bound<'py, PyAny>,
    ) -> Self {
        self.filter_instructions(|inst| match call_user_func(py, predicate, inst.clone()) {
            Ok(val) => val,
            Err(err) => panic!("error calling predicate: {err}"),
        })
    }

    /// Resolve ``TargetPlaceholder``s and ``QubitPlaceholder``s within the program.
    ///
    /// The resolved values will remain unique to that placeholder within the scope of the program.
    /// If you provide ``target_resolver`` and/or ``qubit_resolver``,
    /// those will be used to resolve those values respectively.
    /// If your resolver returns `None` for a particular placeholder,
    /// it will not be replaced but will be left as a placeholder.
    /// If you do not provide a resolver for a placeholder,
    /// a default resolver will be used which will generate
    /// a unique value for that placeholder within the scope of the program
    /// using an auto-incrementing value (for qubit) or suffix (for target)
    /// while ensuring that unique value is not already in use within the program.
    // Because we can't bubble up an error from inside the closures, they panic when the given
    // Python functions return an error or an unexpected type. This is unusual, but in a Python
    // program, this function will only raise because [`pyo3`] wraps Rust panics in a
    // `PanicException`.
    #[pyo3(
        name = "resolve_placeholders_with_custom_resolvers",
        signature = (*, target_resolver = None, qubit_resolver = None)
    )]
    fn py_resolve_placeholders_with_custom_resolvers(
        &mut self,
        #[gen_stub(override_type(
            type_repr = "typing.Optional[collections.abc.Callable[[_quil.instructions.TargetPlaceholder], typing.Optional[builtins.str]]]",
            imports = ("quil._quil", "collections.abc", "builtins", "typing")
        ))]
        target_resolver: Option<PyTargetResolver>,
        #[gen_stub(override_type(
            type_repr = "typing.Optional[collections.abc.Callable[[_quil.instructions.QubitPlaceholder], typing.Optional[builtins.int]]]",
            imports = ("quil._quil", "collections.abc", "builtins", "typing")
        ))]
        qubit_resolver: Option<PyQubitResolver>,
    ) {
        #[allow(clippy::type_complexity)]
        let rs_qubit_resolver: Box<dyn Fn(&QubitPlaceholder) -> Option<u64>> =
            if let Some(resolver) = qubit_resolver {
                Box::new(move |placeholder: &QubitPlaceholder| -> Option<u64> {
                    Python::attach(|py| {
                        let placeholder = placeholder
                            .clone()
                            .into_pyobject(py)
                            .expect("QubitPlaceholder.into_python() should be infallible");
                        let resolved_qubit =
                            resolver.0.call1(py, (placeholder,)).unwrap_or_else(|err| {
                                panic!("qubit_resolver returned an error: {err}")
                            });
                        resolved_qubit.extract(py).unwrap_or_else(|err| {
                            panic!("qubit_resolver must return None or int: {err}")
                        })
                    })
                })
            } else {
                self.default_qubit_resolver()
            };

        #[allow(clippy::type_complexity)]
        let rs_target_resolver: Box<dyn Fn(&TargetPlaceholder) -> Option<String>> =
            if let Some(resolver) = target_resolver {
                Box::new(move |placeholder: &TargetPlaceholder| -> Option<String> {
                    Python::attach(|py| {
                        let placeholder = placeholder
                            .clone()
                            .into_pyobject(py)
                            .expect("TargetPlaceholder.into_python() should be infallible");
                        let resolved_target =
                            resolver.0.call1(py, (placeholder,)).unwrap_or_else(|err| {
                                panic!("target_resolver returned an error: {err}")
                            });
                        resolved_target.extract(py).unwrap_or_else(|err| {
                            panic!("target_resolver must return None or str: {err}")
                        })
                    })
                })
            } else {
                self.default_target_resolver()
            };

        self.resolve_placeholders_with_custom_resolvers(rs_target_resolver, rs_qubit_resolver);
    }

    // These docs are copied from [`Program::simplify`].
    /// Simplify this program into a new [`Program`] which contains only instructions
    /// and definitions which are executed; effectively, perform dead code removal.
    ///
    /// Removes:
    /// - All calibrations, following calibration expansion
    /// - Frame definitions which are not used by any instruction such as `PULSE` or `CAPTURE`
    /// - Waveform definitions which are not used by any instruction
    /// - `PRAGMA EXTERN` instructions which are not used by any `CALL` instruction (see
    ///   [`Program::extern_pragma_map`]).
    ///
    /// When a valid program is simplified, it remains valid.
    #[pyo3(name = "into_simplified")]
    fn py_into_simplified(&self) -> Result<Self> {
        self.simplify(&DefaultHandler)
    }

    /// Return the unitary of a program.
    ///
    /// # Errors
    ///
    /// Returns an error if the program contains instructions other than `Gate`s.
    #[pyo3(name = "to_unitary")]
    fn py_to_unitary<'py>(
        &self,
        py: Python<'py>,
        n_qubits: u64,
    ) -> PyResult<Bound<'py, PyArray2<Complex64>>> {
        Ok(self.to_unitary(n_qubits)?.to_pyarray(py))
    }

    #[gen_stub(skip)]
    #[pyo3(
        name = "wrap_in_loop",
        signature = (loop_count_reference, start_target, end_target = None, iterations = None),
    )]
    fn backwards_compatible_py_wrap_in_loop(
        &self,
        py: pyo3::Python<'_>,
        loop_count_reference: MemoryReference,
        start_target: Target,
        end_target: Option<EndTargetParam>,
        iterations: Option<u32>,
    ) -> pyo3::PyResult<Self> {
        let iterations = match (end_target, iterations) {
            // - `program.wrap_in_loop(loop_count_reference, start_target, iterations)`
            // - `program.wrap_in_loop(loop_count_reference, start_target, iterations = iterations)`
            (Some(EndTargetParam::Iterations(iterations)), None) | (None, Some(iterations)) => {
                iterations
            }

            // - `program.wrap_in_loop(loop_count_reference, start_target, end_target, iterations)`
            // - `program.wrap_in_loop(loop_count_reference, start_target, end_target, iterations = iterations)`
            (Some(EndTargetParam::Target(_)), Some(iterations)) => {
                py_deprecated!(py, c"`end_target` is deprecated and will be ignored")?;
                iterations
            }

            // - `program.wrap_in_loop(loop_count_reference, start_target, end_target)`
            // - `program.wrap_in_loop(loop_count_reference, start_target)`
            (Some(EndTargetParam::Target(_)) | None, None) => {
                return Err(PyTypeError::new_err(
                    "wrap_in_loop missing required positional argument: 'iterations'",
                ));
            }

            // - `program.wrap_in_loop(loop_count_reference, start_target, iterations, iterations2)`
            // - `program.wrap_in_loop(loop_count_reference, start_target, iterations, iterations2)`
            (Some(EndTargetParam::Iterations(_)), Some(_)) => {
                return Err(PyTypeError::new_err(
                    "wrap_in_loop got multiple values for argument: 'iterations'",
                ));
            }
        };

        if iterations == 0 {
            return Err(PyValueError::new_err(
                "wrap_in_loop got a value of 0 for 'iterations'; \
                 this will produce an empty Program in future releases",
            ));
        }

        Ok(self.wrap_in_loop(loop_count_reference, start_target, iterations))
    }

    fn __add__(&self, rhs: Self) -> Self {
        // TODO (#471): Can we reuse `rhs` to avoid an extra `clone`?
        self.clone() + rhs
    }

    fn __iadd__(&mut self, rhs: Self) {
        *self += rhs;
    }

    // Provided for compatibility with PyQuil v4.
    /// Return a copy of the `Program` wrapped in a loop that repeats `iterations` times.
    ///
    /// The loop is constructed by wrapping the body of the program in classical Quil instructions.
    /// The given `loop_count_reference` must refer to an INTEGER memory region. The value at the
    /// reference given will be set to `iterations` and decremented in the loop. The loop will
    /// terminate when the reference reaches 0. For this reason your program should not itself
    /// modify the value at the reference unless you intend to modify the remaining number of
    /// iterations (i.e. to break the loop).
    ///
    /// The given `start_target` is used as a label to mark the start of the loop.
    /// The default (`None`) will generate a `Target.Placeholder` which must be resolved
    /// using `Program.resolve_placeholders` before you can generate Quil from the `Program`;
    /// if you provide a `Target`, it must be unique within the `Program`.
    ///
    /// If `iterations` is 0, then a copy of the program is returned without any changes.
    #[pyo3(
        signature = (
            num_iterations,
            iteration_count_reference,
            start_label,
            *,
            end_label=None,
    ))]
    fn with_loop(
        &self,
        py: Python<'_>,
        num_iterations: u32,
        #[gen_stub(override_type(
            type_repr = "_quil.instructions.MemoryReference",
            imports = ("quil._quil")
        ))]
        iteration_count_reference: MemoryReference,
        #[gen_stub(override_type(
            type_repr = "typing.Optional[_quil.instructions.Label]",
            imports = ("quil._quil", "typing")
        ))]
        start_label: Option<&Label>,
        #[gen_stub(override_type(
            type_repr = "typing.Optional[_quil.instructions.Label]",
            imports = ("quil._quil", "typing")
        ))]
        end_label: Option<&Label>,
    ) -> PyResult<Self> {
        if end_label.is_some() {
            py_deprecated!(py, c"`end_label` is deprecated and will be ignored")?;
        }
        let start_label = start_label
            .map(|label| label.target.clone())
            .unwrap_or_else(|| {
                Target::Placeholder(TargetPlaceholder::new("LOOPSTART".to_string()))
            });
        Ok(self.wrap_in_loop(iteration_count_reference, start_label, num_iterations))
    }

    /// This will raise an error if the program contains any unresolved placeholders.
    /// This is because they can't be converted to valid quil,
    /// nor can they be serialized and deserialized in a consistent way.
    fn __getstate__<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyBytes>> {
        Ok(PyBytes::new(py, self.to_quil()?.as_bytes()))
    }

    pub fn __setstate__(&mut self, py: Python<'_>, state: &Bound<'_, PyBytes>) -> PyResult<()> {
        let quil = std::str::from_utf8(state.as_bytes())
            .map_err(|e| PyUnicodeDecodeError::new_err_from_utf8(py, state.as_bytes(), e))?;
        *self = Self::from_str(quil)?;
        Ok(())
    }
}

impl Program {
    /// Replace the body instructions in `range` with `items`.
    ///
    /// This is used to implement the `MutableSequence` interface for `Program.instructions`.
    ///
    /// Unlike [`Program::add_instruction`], this places every item at the requested position,
    /// and so it fails (without modifying the program) if any item is not a body instruction,
    /// i.e., if [`Program::add_instruction`] would store it somewhere other than
    /// [`Program::instructions`].
    /// If given a non-body `Instruction`, it'll return an error and leave the program unchanged.
    ///
    /// # Panics
    ///
    /// Note that `range` must be valid for [`Vec::splice`].
    /// This is verified by the `MutableSequence` before dispatching to this function,
    /// but other callers should do so as well.
    fn splice_instructions(
        &mut self,
        range: std::ops::Range<usize>,
        instructions: impl IntoIterator<Item = Instruction>,
    ) -> PyResult<()> {
        // Use a temporary set to track new qubits used by the `Instruction`s being added.
        // For efficiency, we do this as we validate the `Instruction`s are body instructions.
        let mut new_qubits = HashSet::<Qubit>::new();
        let items = instructions
            .into_iter()
            .inspect(|i| {
                new_qubits.extend(i.get_qubits().into_iter().cloned());
            })
            .map(|i| {
                if Section::of(&i) != Section::Body {
                    return Err(PyValueError::new_err(
                        "only body instructions (not definitions or PRAGMA EXTERN) can be set by index; \
                         use add_instruction(s) to add definitions or PRAGMA EXTERN",
                    ));
                }
                Ok(i)
            }).collect::<PyResult<Vec<_>>>()?;

        // Finish updating Qubit cache.
        // Other instructions may still use the removed qubits, so a removal requires a rebuild.
        let removed_qubits = self
            .instructions
            .splice(range, items)
            .any(|removed| !removed.get_qubits().is_empty());
        if removed_qubits {
            self.rebuild_used_qubits();
        } else {
            self.used_qubits.extend(new_qubits);
        }

        Ok(())
    }
}

/// A view of a program's [`IndexMap<String, S>`] field as a live,
/// mutable Python mapping whose values are of type `V`.
///
/// The `store` function converts a value from Python into the stored type
/// and is the place to enforce that a value's own name matches the key it is stored under;
/// it is called for every entry of a batch before any of them are stored.
fn string_map_view<S: 'static, V, VI>(
    slf: Bound<'_, Program>,
    map: fn(&Program) -> &IndexMap<String, S>,
    map_mut: fn(&mut Program) -> &mut IndexMap<String, S>,
    view: fn(&str, &S) -> V,
    store: fn(&str, VI) -> PyResult<S>,
) -> views::MutableMappingOf<String, V>
where
    V: for<'py> IntoPyObject<'py> + Send + 'static,
    VI: for<'py> FromPyObjectOwned<'py> + 'static,
{
    views::MutableMappingOf::new(
        slf,
        move |program: &Program| map(program).len(),
        move |program: &Program, key: &String| map(program).get(key).map(|value| view(key, value)),
        move |program: &Program| map(program).keys().cloned().collect(),
        move |program: &mut Program, pairs: Vec<(String, VI)>| {
            let entries = pairs
                .into_iter()
                .map(|(key, value)| {
                    let value = store(&key, value)?;
                    Ok((key, value))
                })
                .collect::<PyResult<Vec<_>>>()?;
            map_mut(program).extend(entries);
            Ok(())
        },
        move |program: &mut Program, key: &String| {
            map_mut(program)
                .shift_remove(key)
                .map(|value| view(key, &value))
        },
    )
}

/// Replace the contents of a program's [`IndexMap<String, S>`] field
/// with the entries of a Python mapping (or iterable of pairs).
///
/// The entries are all converted and checked before the program is borrowed,
/// so the program is unchanged if any of them is invalid,
/// and it is safe to assign a view of the program's own data back to it.
fn replace_string_map<S, VI>(
    slf: &Bound<'_, Program>,
    entries: &Bound<'_, PyAny>,
    map_mut: fn(&mut Program) -> &mut IndexMap<String, S>,
    store: fn(&str, VI) -> PyResult<S>,
) -> PyResult<()>
where
    VI: for<'py> FromPyObjectOwned<'py>,
{
    let entries = views::collect_pairs(entries)?
        .into_iter()
        .map(|(key, value)| {
            let key = key.extract::<String>()?;
            let value = value.extract::<VI>().map_err(Into::into)?;
            let value = store(&key, value)?;
            Ok((key, value))
        })
        .collect::<PyResult<IndexMap<_, _>>>()?;
    *map_mut(&mut *slf.try_borrow_mut()?) = entries;
    Ok(())
}

/// Check that a value stored under `key` has the same name as that key.
fn check_key_matches_name(kind: &str, key: &str, name: &str) -> PyResult<()> {
    if key == name {
        Ok(())
    } else {
        Err(PyValueError::new_err(format!(
            "cannot store {kind} named {name:?} under the key {key:?}; the name and key must match"
        )))
    }
}

fn store_gate_definition(key: &str, definition: GateDefinition) -> PyResult<GateDefinition> {
    check_key_matches_name("gate definition", key, &definition.name)?;
    Ok(definition)
}

fn store_circuit_definition(key: &str, circuit: CircuitDefinition) -> PyResult<CircuitDefinition> {
    check_key_matches_name("circuit definition", key, &circuit.name)?;
    Ok(circuit)
}

/// Backwards-compatible trailing argument type for the `wrap_in_loop` function.
///
/// This is used to support the old signature of `wrap_in_loop` in Python,
/// which previously accepted an `end_target` argument that is now deprecated and ignored.
/// It allows it to accept either a `Target` or an `iterations` count in the same position.
#[derive(pyo3::FromPyObject)]
enum EndTargetParam {
    #[expect(
        dead_code,
        reason = "the field isn't read, but we still want it type-checked"
    )]
    #[pyo3(annotation = "quil.instructions.Target")]
    Target(Target),
    #[pyo3(annotation = "int")]
    Iterations(u32),
}

#[cfg(feature = "stubs")]
pyo3_stub_gen::inventory::submit! {
    // The last two overloads are just here to make `stubtest` happy
    pyo3_stub_gen::derive::gen_methods_from_python! {
        r#"
        import builtins
        from quil._quil import instructions

        class Program:
            @overload
            def wrap_in_loop(
                self,
                loop_count_reference: _quil.instructions.MemoryReference,
                start_target: _quil.instructions.Target,
                iterations: builtins.int,
            ) -> Program:
                r"""
                Return a copy of the [`Program`] wrapped in a loop that repeats `iterations` times.

                The loop is constructed by wrapping the body of the program in classical Quil instructions.
                The given `loop_count_reference` must refer to an INTEGER memory region. The value at the
                reference given will be set to `iterations` and decremented in the loop. The loop will
                terminate when the reference reaches 0. For this reason your program should not itself
                modify the value at the reference unless you intend to modify the remaining number of
                iterations (i.e. to break the loop).

                The given `start_target` will be used as the entry point for the loop. You should provide
                [`Target::Placeholder`] or otherwise choose a unique [`Target`] that won't be used elsewhere
                in the program.

                If `iterations` is `1`, then a copy of the program is returned without any changes.

                **Note:** For backwards compatibility with earlier releases of `quil-rs`, this function has
                three behaviors that will change in future releases.

                1. If `iterations` is 0, then an error is raised.

                   - In the future, an empty program will be returned – specifically, [a program with no
                     body instructions, but retaining all of the calibrations,
                     etc.][Self::clone_without_body_instructions].

                   - In prior releases of `quil-rs`, the input program was returned unmodified instead, as
                     though `iterations` had been `1`.

                2. This function additionally accepts an `end_target` argument either by name or
                   positionally before `iterations`.  This argument is no longer used, and its presence will
                   raise a `DeprecationWarning`.  In future releases, providing this argument will be an
                   error.

                   - As an edge case, it is currently possible to call this function as
                     `program.wrap_in_loop(loop_count_reference, start_target, end_target = 3)` and get a
                     3-iteration loop.  This behavior is not supported and will be removed without warning
                     in a future release of Quil.

                3. Either or both of the `end_target` and `iterations` parameters can be given as `None`
                   instead of being omitted.  This is the same as being omitted, which is or is not allowed
                   as provided above.  In future releases, `None` will not be accepted.
                r"""

            @overload
            @deprecated("the `end_target` parameter is deprecated and will be ignored")
            def wrap_in_loop(
                self,
                loop_count_reference: _quil.instructions.MemoryReference,
                start_target: _quil.instructions.Target,
                end_target: _quil.instructions.Target,
                iterations: int,
            ) -> Program: ...
            @overload
            @deprecated("the `iterations` parameter must be provided")
            def wrap_in_loop(
                self,
                loop_count_reference: _quil.instructions.MemoryReference,
                start_target: _quil.instructions.Target,
                end_target: None,
                iterations: None,
            ) -> Program: ...
            @overload
            @deprecated("the `iterations` parameter must be provided")
            def wrap_in_loop(
                self,
                loop_count_reference: _quil.instructions.MemoryReference,
                start_target: _quil.instructions.Target,
            ) -> Program: ...
        "#
    }
}

/// Errors returned when calling a user-supplied `Callable`.
#[derive(Debug, thiserror::Error)]
enum UserFunctionError {
    #[error("calling the function resulted in an error: {0}")]
    CallError(#[source] PyErr),
    #[error("function returned the wrong type")]
    TypeError(#[source] PyErr),
}

/// Given `user_func: fn(T) -> U` and `param: T`, return `user_func(param)`.
///
/// # Errors
///
/// This returns a [`UserFunctionError::CallError`] if calling the user's function fails,
/// or a [`UserFunctionError::TypeError`] if the user's function returns the wrong type.
#[inline]
fn call_user_func<'a, 'py, T, U>(
    py: Python<'py>,
    user_func: &'a Bound<'py, PyAny>,
    param: T,
) -> std::result::Result<U, UserFunctionError>
where
    T: IntoPyObject<'py>,
    U: FromPyObjectOwned<'py>,
{
    let args: Bound<'py, PyTuple> = (param,)
        .into_pyobject(py)
        .expect("Tuple::into_pyobject() should be infallible");
    user_func
        .call1(args)
        .map_err(UserFunctionError::CallError)?
        .extract::<U>()
        .map_err(Into::<PyErr>::into)
        .map_err(UserFunctionError::TypeError)
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl Calibrations {
    #[new]
    fn new(
        calibrations: Vec<CalibrationDefinition>,
        measure_calibrations: Vec<MeasureCalibrationDefinition>,
    ) -> Self {
        Self {
            calibrations: calibrations.into(),
            measure_calibrations: measure_calibrations.into(),
        }
    }

    /// Return a list of all [`CalibrationDefinition`]s in the set.
    #[getter(calibrations)]
    fn py_calibrations(&self) -> Vec<CalibrationDefinition> {
        self.iter_calibrations().cloned().collect()
    }

    /// Return a list of all [`MeasureCalibrationDefinition`]s in the set.
    #[getter(measure_calibrations)]
    fn py_measure_calibrations(&self) -> Vec<MeasureCalibrationDefinition> {
        self.iter_measure_calibrations().cloned().collect()
    }

    /// Given an instruction, return the instructions to which it is expanded if there is a match.
    /// Recursively calibrate instructions, returning an error if a calibration directly or indirectly
    /// expands into itself.
    ///
    /// Return only the expanded instructions; for more information about the expansion process,
    /// see [`Self::expand_with_detail`].
    #[pyo3(name = "expand")]
    fn py_expand(
        &self,
        instruction: Instruction,
        previous_calibrations: Vec<Instruction>,
    ) -> Result<Option<Vec<Instruction>>> {
        self.expand(&instruction, &previous_calibrations)
    }

    /// Returns the last-specified ``MeasureCalibrationDefinition`` that matches the target
    /// qubit (if any), or otherwise the last-specified one that specified no qubit.
    ///
    /// If multiple calibrations match the measurement, the precedence is as follows:
    ///
    ///   1. Match fixed qubit.
    ///   2. Match variable qubit.
    ///   3. Match no qubit.
    ///
    /// In the case of multiple calibrations with equal precedence, the last one wins.
    #[pyo3(name = "get_match_for_measurement")]
    fn py_get_match_for_measurement(
        &self,
        measurement: &Measurement,
    ) -> Option<MeasureCalibrationDefinition> {
        self.get_match_for_measurement(measurement).cloned()
    }

    /// Return the final calibration which matches the gate per the `QuilT` specification:
    ///
    /// A calibration matches a gate if:
    /// 1. It has the same name
    /// 2. It has the same modifiers
    /// 3. It has the same qubit count (any mix of fixed & variable)
    /// 4. It has the same parameter count (both specified and unspecified)
    /// 5. All fixed qubits in the calibration definition match those in the gate
    /// 6. All specified parameters in the calibration definition match those in the gate
    #[pyo3(name = "get_match_for_gate")]
    fn py_get_match_for_gate(&self, gate: &Gate) -> Option<CalibrationDefinition> {
        self.get_match_for_gate(gate).cloned()
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[pymethods]
impl CalibrationExpansion {
    /// The range of instructions in the expanded list
    /// which were generated by this expansion.
    #[gen_stub(override_return_type(type_repr = "range"))]
    #[getter(range)]
    pub fn py_range<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyRange>> {
        PyRange::new(
            py,
            self.range.start.0.try_into()?,
            self.range.end.0.try_into()?,
        )
    }

    /// The source map describing the nested expansions made.
    #[getter(expansions)]
    fn py_expansions(&self) -> InstructionSourceMap {
        (&self.expansions).into()
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl FrameSet {
    /// Retrieve the `FrameAttributes` of a `Frame` by its `FrameIdentifier`.
    #[pyo3(name = "get")]
    fn py_get(&self, identifier: &FrameIdentifier) -> Option<FrameAttributes> {
        self.get(identifier).cloned()
    }

    /// Return a list of all `FrameIdentifier`s described by this `FrameSet`.
    #[pyo3(name = "get_keys")]
    fn py_get_keys(&self) -> Vec<FrameIdentifier> {
        self.get_keys().into_iter().cloned().collect()
    }

    /// Return all frames and their attributes, in the order they were defined.
    fn get_all_frames(&self) -> IndexMap<FrameIdentifier, FrameAttributes> {
        self.frames.clone()
    }

    /// Return a new `FrameSet` which describes only the given `FrameIdentifier`s.
    #[pyo3(name = "intersection")]
    pub fn py_intersection(&self, identifiers: HashSet<FrameIdentifier>) -> Self {
        self.intersection(&identifiers)
    }
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl CalibrationSource {
    #[gen_stub(override_return_type(
        type_repr = "builtins.tuple[_quil.instructions.CalibrationIdentifier | _quil.instructions.MeasureCalibrationIdentifier]",
        imports = ("quil._quil.instructions", "builtins")
    ))]
    fn __getnewargs__<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyTuple>> {
        match self {
            Self::Calibration(value) => (value.clone(),).into_pyobject(py),
            Self::MeasureCalibration(value) => (value.clone(),).into_pyobject(py),
        }
    }
}

// --------------------------------

/// A source map describing how instructions in a source program were
/// expanded into a target program. Each entry describes an instruction
/// index in the source program which was expanded according to either
/// a calibration or a sequence gate definition.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyclass(
    name = "InstructionSourceMap",
    module = "quil._quil.program",
    frozen,
    from_py_object
)]
pub(crate) struct InstructionSourceMap(SourceMap<InstructionIndex, FlatExpansionResult>);

/// A source map entry, mapping a range of source instructions by index to an
/// `InstructionTarget`.
///
/// Note that both `source_location` and `target_location` are relative to the scope of expansion.
/// In the case of a nested expansion, both describe the location relative only to that
/// level of expansion and *not* the original program.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyclass(
    name = "InstructionSourceMapEntry",
    module = "quil._quil.program",
    frozen,
    from_py_object
)]
pub(crate) struct InstructionSourceMapEntry(SourceMapEntry<InstructionIndex, FlatExpansionResult>);

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl InstructionSourceMapEntry {
    /// The instruction index within the source program's body instructions.
    pub fn source_location(&self) -> InstructionIndex {
        *self.0.source_location()
    }

    /// The location of the expanded instruction within the target program's body instructions.
    pub fn target_location(&self) -> FlatExpansionResult {
        self.0.target_location().clone()
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl InstructionSourceMap {
    fn entries(&self) -> Vec<InstructionSourceMapEntry> {
        self.0
            .entries
            .iter()
            .cloned()
            .map(InstructionSourceMapEntry)
            .collect()
    }

    /// Return all source ranges in the source map
    /// which were used to generate the target index.
    ///
    /// This is `O(n)` where `n` is the number of first-level expansions performed,
    /// which is at worst `O(i)` where `i` is the number of source instructions.
    fn list_sources_for_target_index(
        &self,
        target_index: InstructionIndex,
    ) -> Vec<&InstructionIndex> {
        self.0.list_sources(&target_index)
    }

    /// Given a particular calibration (`DEFCAL` or `DEFCAL MEASURE`),
    /// return the locations in the source which were expanded using that calibration.
    ///
    /// This is `O(n)` where `n` is the number of first-level calibration expansions performed,
    /// which is at worst `O(i)` where `i` is the number of source instructions.
    fn list_sources_for_calibration_used(
        &self,
        calibration_used: CalibrationSource,
    ) -> Vec<&InstructionIndex> {
        self.0.list_sources(&calibration_used)
    }

    /// Given a gate signature, return the locations in the source program which were
    /// expanded using that gate signature.
    ///
    /// This is `O(n)` where `n` is the number of first-level sequence gate expansions performed,
    /// which is at worst `O(i)` where `i` is the number of source instructions.
    pub fn list_sources_for_gate_expansion(
        &self,
        gate_signature: OwnedGateSignature,
    ) -> Vec<&InstructionIndex> {
        self.0.list_sources(&gate_signature)
    }

    /// Return all target ranges which were used to generate the source range.
    ///
    /// This is `O(n)` where `n` is the number of first-level expansions performed,
    /// which is at worst `O(i)` where `i` is the number of source instructions.
    fn list_targets_for_source_index(
        &self,
        source_index: InstructionIndex,
    ) -> Vec<FlatExpansionResult> {
        self.0
            .list_targets(&source_index)
            .into_iter()
            .cloned()
            .collect()
    }
}

impl<R: Into<FlatExpansionResult> + Clone> From<SourceMap<InstructionIndex, ExpansionResult<R>>>
    for InstructionSourceMap
{
    fn from(value: SourceMap<InstructionIndex, ExpansionResult<R>>) -> Self {
        let entries = value
            .entries
            .into_iter()
            .map(|entry| SourceMapEntry {
                source_location: entry.source_location,
                target_location: FlatExpansionResult::from(entry.target_location),
            })
            .collect();
        InstructionSourceMap(SourceMap::new(entries))
    }
}

impl<R: Into<FlatExpansionResult> + Clone> From<&SourceMap<InstructionIndex, ExpansionResult<R>>>
    for InstructionSourceMap
{
    fn from(value: &SourceMap<InstructionIndex, ExpansionResult<R>>) -> Self {
        let entries = value
            .entries
            .iter()
            .map(|entry| SourceMapEntry {
                source_location: *entry.source_location(),
                target_location: FlatExpansionResult::from(entry.target_location()),
            })
            .collect();
        InstructionSourceMap(SourceMap::new(entries))
    }
}

/// [`DefGateSequenceExpansion`] references data from [`crate::instruction::GateDefinition`]s used
/// to expand instructions.  As such, it is incompatible with Python's memory management, so we
/// define an owned type here.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyo3::pyclass(module = "quil._quil.program", eq, from_py_object)]
pub struct OwnedDefGateSequenceExpansion {
    /// The signature of the sequence gate definition which was used to expand the instruction.
    #[pyo3(get)]
    source_signature: OwnedGateSignature,
    range: Range<InstructionIndex>,
    nested_expansions: SourceMap<InstructionIndex, ExpansionResult<OwnedDefGateSequenceExpansion>>,
}

impl<'a> From<&'a DefGateSequenceExpansion<'a>> for OwnedDefGateSequenceExpansion {
    fn from(value: &'a DefGateSequenceExpansion<'a>) -> Self {
        Self {
            source_signature: value.source_signature().clone().into(),
            range: value.range().clone(),
            nested_expansions: SourceMap::new(
                value
                    .nested_expansions()
                    .entries()
                    .iter()
                    .map(|entry| {
                        let target_location = entry.target_location();
                        SourceMapEntry {
                            source_location: *entry.source_location(),
                            target_location: match target_location {
                                ExpansionResult::Unmodified(index) => {
                                    ExpansionResult::Unmodified(*index)
                                }
                                ExpansionResult::Rewritten(rewrite) => ExpansionResult::Rewritten(
                                    OwnedDefGateSequenceExpansion::from(rewrite),
                                ),
                            },
                        }
                    })
                    .collect(),
            ),
        }
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[pymethods]
impl OwnedDefGateSequenceExpansion {
    /// The range of instructions in the expanded list which were generated by this expansion.
    #[gen_stub(override_return_type(type_repr = "range"))]
    #[getter(range)]
    pub fn py_range<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyRange>> {
        PyRange::new(
            py,
            self.range.start.0.try_into()?,
            self.range.end.0.try_into()?,
        )
    }

    /// The source map describing the nested expansions made.
    #[pyo3(name = "expansions")]
    fn py_expansions(&self) -> InstructionSourceMap {
        (&self.nested_expansions).into()
    }
}

/// The result of having expanded a certain instruction within a program.
///
/// - `calibration`: The instruction has a matching Quil-T calibration and was expanded by it into
///   other instructions, as described by a `CalibrationExpansion`.
/// - `defgate_sequence`: The instruction has a matching `DEFGATE ... AS SEQUENCE` and was expanded
///   by it into other instructions, as described by a `DefGateSequenceExpansion`.
/// - `unmodified`: The instruction was not expanded and is described by an integer, the index of the instruction
///   within the resulting program's body instructions.
//
// Note, should we want to support rewrites from Python, we can expose an additional
// pyo3 type that wraps classes implementing the required Python interface. See the pyo3
// [trait bound](https://pyo3.rs/main/trait-bounds.html) documentation.
#[derive(Clone, Debug, PartialEq, FromPyObject)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass_complex_enum)]
#[pyo3::pyclass(
    name = "InstructionTarget",
    module = "quil._quil.program",
    eq,
    frozen,
    skip_from_py_object
)]
pub enum FlatExpansionResult {
    Unmodified(InstructionIndex),
    Calibration(CalibrationExpansion),
    DefGateSequence(OwnedDefGateSequenceExpansion),
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl FlatExpansionResult {
    #[gen_stub(override_return_type(type_repr = "tuple[CalibrationExpansion, builtins.int]"))]
    fn __getnewargs__<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyTuple>> {
        match self {
            Self::Unmodified(value) => (value,).into_pyobject(py),
            Self::Calibration(value) => (value.clone(),).into_pyobject(py),
            Self::DefGateSequence(value) => (value.clone(),).into_pyobject(py),
        }
    }
}

impl From<CalibrationExpansion> for FlatExpansionResult {
    fn from(value: CalibrationExpansion) -> Self {
        Self::Calibration(value)
    }
}

impl<'a> From<DefGateSequenceExpansion<'a>> for FlatExpansionResult {
    fn from(value: DefGateSequenceExpansion<'a>) -> Self {
        Self::DefGateSequence(OwnedDefGateSequenceExpansion::from(&value))
    }
}

impl From<OwnedDefGateSequenceExpansion> for FlatExpansionResult {
    fn from(value: OwnedDefGateSequenceExpansion) -> Self {
        Self::DefGateSequence(value)
    }
}

impl<R: Into<FlatExpansionResult> + Clone> From<&ExpansionResult<R>> for FlatExpansionResult {
    fn from(value: &ExpansionResult<R>) -> Self {
        match value {
            ExpansionResult::Unmodified(index) => Self::Unmodified(*index),
            ExpansionResult::Rewritten(rewrite) => rewrite.clone().into(),
        }
    }
}

impl<R: Into<FlatExpansionResult>> From<ExpansionResult<R>> for FlatExpansionResult {
    fn from(value: ExpansionResult<R>) -> Self {
        match value {
            ExpansionResult::Unmodified(index) => Self::Unmodified(index),
            ExpansionResult::Rewritten(rewrite) => rewrite.into(),
        }
    }
}

impl SourceMapIndexable<InstructionIndex> for FlatExpansionResult {
    fn contains(&self, other: &InstructionIndex) -> bool {
        match self {
            Self::Unmodified(index) => index == other,
            Self::Calibration(expansion) => expansion.contains(other),
            Self::DefGateSequence(expansion) => expansion.contains(other),
        }
    }
}

impl SourceMapIndexable<CalibrationSource> for FlatExpansionResult {
    fn contains(&self, other: &CalibrationSource) -> bool {
        if let Self::Calibration(expansion) = self {
            expansion.contains(other)
        } else {
            false
        }
    }
}

impl SourceMapIndexable<InstructionIndex> for OwnedDefGateSequenceExpansion {
    fn contains(&self, other: &InstructionIndex) -> bool {
        self.range.contains(other)
    }
}

impl SourceMapIndexable<OwnedGateSignature> for OwnedDefGateSequenceExpansion {
    fn contains(&self, other: &OwnedGateSignature) -> bool {
        &self.source_signature == other
    }
}

impl<R> SourceMapIndexable<OwnedGateSignature> for ExpansionResult<R>
where
    R: SourceMapIndexable<OwnedGateSignature>,
{
    fn contains(&self, other: &OwnedGateSignature) -> bool {
        if let Self::Rewritten(rewrite) = self {
            rewrite.contains(other)
        } else {
            false
        }
    }
}

impl SourceMapIndexable<OwnedGateSignature> for FlatExpansionResult {
    fn contains(&self, other: &OwnedGateSignature) -> bool {
        if let Self::DefGateSequence(expansion) = self {
            expansion.contains(other)
        } else {
            false
        }
    }
}

#[derive(FromPyObject, IntoPyObject, IntoPyObjectRef)]
struct PyQubitResolver(Py<PyAny>);
#[derive(FromPyObject, IntoPyObject, IntoPyObjectRef)]
struct PyTargetResolver(Py<PyAny>);

#[cfg(feature = "stubs")]
mod stubs {
    use pyo3_stub_gen::{impl_stub_type, type_alias};

    use super::{EndTargetParam, Target};

    impl_stub_type!(EndTargetParam = Target | u32);
    impl_stub_type!(super::InstructionIndex = usize);
    impl_stub_type!(super::Seconds = f64);
    type_alias!(
        "quil._quil.program",
        InstructionIndex = super::InstructionIndex
    );
    type_alias!("quil._quil.program", Seconds = super::Seconds);
}

/// A Schedule is a ``DependencyGraph`` flattened into a linear sequence of instructions,
/// each of which is assigned a start time and duration.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyclass(
    name = "ScheduleSeconds",
    module = "quil._quil.program",
    subclass,
    eq,
    frozen,
    from_py_object
)]
pub(crate) struct PyScheduleSeconds(pub Schedule<Seconds>);

/// A single item within a schedule, representing a single instruction within a basic block.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyclass(
    name = "ScheduleSecondsItem",
    module = "quil._quil.program",
    subclass,
    eq,
    frozen,
    from_py_object
)]
pub(crate) struct ScheduleSecondsItem(pub ComputedScheduleItem<Seconds>);

/// A time span, in seconds.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(feature = "stubs", gen_stub_pyclass)]
#[pyclass(
    name = "TimeSpanSeconds",
    module = "quil._quil.program",
    subclass,
    eq,
    frozen,
    from_py_object
)]
pub(crate) struct TimeSpanSeconds(pub TimeSpan<Seconds>);

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl PyScheduleSeconds {
    /// Scheduled items, in an unspecified order.
    #[getter]
    fn items(&self) -> Vec<ScheduleSecondsItem> {
        self.0
            .items
            .iter()
            .map(|item| ScheduleSecondsItem(item.clone()))
            .collect()
    }

    /// The schedule duration, in seconds.
    ///
    /// This is the maximum end time among all scheduled items.
    #[getter]
    fn duration(&self) -> Seconds {
        self.0.duration().clone()
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl ScheduleSecondsItem {
    /// The index of the instruction within the basic block.
    #[getter]
    fn time_span(&self) -> TimeSpanSeconds {
        TimeSpanSeconds(self.0.time_span.clone())
    }

    /// The time span during which the instruction is scheduled.
    #[getter]
    fn instruction_index(&self) -> usize {
        self.0.instruction_index
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl TimeSpanSeconds {
    /// The inclusive start time of the time span,
    /// in seconds relative to the start of the scheduling context (such as the basic block).
    #[getter]
    fn start(&self) -> Seconds {
        self.0.start_time().clone()
    }

    /// The duration of the time span, in seconds.
    #[getter]
    fn duration(&self) -> Seconds {
        self.0.duration().clone()
    }

    /// The end time of the time span, in seconds.
    ///
    /// This is the sum of the start time and duration.
    #[getter]
    fn end(&self) -> Seconds {
        self.0.end()
    }
}

#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl ControlFlowGraphOwned {
    #[new]
    fn new(instance: Self) -> Self {
        instance
    }

    /// Return ``True`` if the program has dynamic control flow, i.e. contains a conditional branch instruction.
    ///
    /// ``False`` does not imply that there is only one basic block in the program.
    /// Multiple basic blocks may have non-conditional control flow among them,
    /// in which the execution order is deterministic and does not depend on program state.
    /// This may be a sequence of basic blocks with fixed `JUMP`s or without explicit terminators.
    fn has_dynamic_control_flow(&self) -> bool {
        ControlFlowGraph::from(self).has_dynamic_control_flow()
    }

    /// Return a list of all the basic blocks in the control flow graph, in order of definition.
    fn basic_blocks(&self) -> Vec<BasicBlockOwned> {
        self.blocks.clone()
    }
}

#[cfg_attr(not(feature = "stubs"), optipy::strip_pyo3(only_stubs))]
#[cfg_attr(feature = "stubs", gen_stub_pymethods)]
#[pymethods]
impl BasicBlockOwned {
    #[new]
    fn new(instance: Self) -> Self {
        instance
    }

    fn as_schedule_seconds(
        &self,
        program: &Program,
    ) -> std::result::Result<PyScheduleSeconds, BasicBlockScheduleError> {
        BasicBlock::from(self)
            .as_schedule_seconds(program, &DefaultHandler)
            .map(PyScheduleSeconds)
    }

    #[expect(clippy::doc_markdown)]
    /// Return the length of the longest path
    /// from an initial instruction (one with no prerequisite instructions)
    /// to a final instruction (one with no dependent instructions),
    /// where the length of a path is the number of gate instructions in the path.
    ///
    /// :param gate_minimum_qubit_count:
    ///     The minimum number of qubits in a gate
    ///     for it to be counted in the depth.
    fn gate_depth(
        &self,
        gate_minimum_qubit_count: usize,
    ) -> std::result::Result<usize, QubitGraphError> {
        // TODO (#472): This copies everything twice: once to make the block,
        // and again for the graph. Then it throws them both away. There's got to be a better way.
        let block = BasicBlock::from(self);
        QubitGraph::try_from_basic_block(&block, &DefaultHandler)
            .map(|graph| graph.gate_depth(gate_minimum_qubit_count))
    }

    /// The label of the block, if any.
    ///
    /// This is used to target this block in control flow.
    #[gen_stub(override_return_type(
        type_repr = "typing.Optional[_quil.instructions.Target]",
        imports = ("quil._quil", "typing"),
    ))]
    #[getter]
    fn label(&self) -> Option<Target> {
        self.label.clone()
    }

    #[gen_stub(override_return_type(
        type_repr = "builtins.list[_quil.instructions.Instruction]",
        imports=("quil._quil", "builtins"),
    ))]
    #[getter]
    fn instructions(&self) -> Vec<Instruction> {
        self.instructions.clone()
    }

    /// The control flow terminator instruction of the block, if any.
    ///
    /// If this is ``None``, the implicit behavior is to "continue" to the subsequent block.
    #[gen_stub(override_return_type(
        type_repr = "typing.Optional[_quil.instructions.Instruction]",
        imports = ("quil._quil", "typing"),
    ))]
    #[getter]
    fn terminator(&self) -> Option<Instruction> {
        BasicBlockTerminator::from(&self.terminator).into_instruction()
    }
}
