"""Stateful tests comparing `Program`'s live views to plain `list`/`dict` models.

Each machine applies random sequences of operations to both a view and a model
and checks that they never disagree, including about which operations raise.
The models are the specification; the generated values are arbitrary.
"""

import operator
from collections.abc import Callable
from operator import methodcaller
from typing import Any, ClassVar

import pytest
import quil
from hypothesis import settings
from hypothesis import strategies as st
from hypothesis.stateful import RuleBasedStateMachine, invariant, rule
from quil.instructions import Declaration, ScalarType
from quil.program import CalibrationSet, Program

from ..strategies import (
    CIRCUITS,
    DECLARATIONS,
    FRAMES,
    GATE_DEFINITIONS,
    MEMORY_REGIONS,
    PRAGMA_EXTERN_MAP,
    WAVEFORMS,
    MappingSpec,
    body_instructions,
    calibration_instructions,
    qubits,
)

# Errors that views must raise exactly when the built-in collections do.
EXPECTED_ERRORS = (IndexError, KeyError, ValueError)

SETTINGS = settings(max_examples=50, stateful_step_count=25, deadline=None)

SET_OPERATIONS = [
    operator.and_,
    operator.or_,
    operator.sub,
    operator.xor,
    operator.le,
    operator.lt,
    operator.ge,
    operator.gt,
    operator.eq,
    operator.ne,
]

indices = st.integers(-8, 8)
slices = st.builds(slice, st.none() | indices, st.none() | indices, st.none() | st.sampled_from([-2, -1, 1, 2, 3]))


class ViewMachine(RuleBasedStateMachine):
    """Applies operations to a view and a model, checking that both succeed or fail alike."""

    def __init__(self, view: Any, model: Any):
        super().__init__()
        self.view = view
        self.model = model

    def apply(self, operation: Callable[[Any], Any]) -> None:
        # Run the operation on a copy of the model first, to learn what the view should do.
        expected = self.model.copy()
        try:
            expected_result = operation(expected)
        except EXPECTED_ERRORS as error:
            with pytest.raises(type(error)):
                operation(self.view)
            return
        assert operation(self.view) == expected_result
        self.model = expected


class InstructionsMachine(ViewMachine):
    """`Program.instructions` should behave like a `list` of its body instructions."""

    def __init__(self):
        self.program = Program()
        self.declaration = Declaration("keep", ScalarType.BIT)
        self.program.add_instruction(self.declaration)
        super().__init__(self.program.instructions, [])

    @rule(item=body_instructions())
    def append(self, item):
        self.apply(methodcaller("append", item))

    @rule(index=indices, item=body_instructions())
    def insert(self, index, item):
        self.apply(methodcaller("insert", index, item))

    @rule(items=st.lists(body_instructions(), max_size=4))
    def extend(self, items):
        self.apply(methodcaller("extend", items))

    @rule(index=st.one_of(indices, slices), item=body_instructions(), items=st.lists(body_instructions(), max_size=4))
    def set_item(self, index, item, items):
        # A slice takes an iterable; an integer index takes a single item.
        self.apply(lambda seq: operator.setitem(seq, index, items if isinstance(index, slice) else item))

    @rule(index=st.one_of(indices, slices))
    def delete(self, index):
        self.apply(lambda seq: operator.delitem(seq, index))

    @rule(index=indices)
    def pop(self, index):
        self.apply(methodcaller("pop", index))

    @rule(item=body_instructions())
    def remove(self, item):
        self.apply(methodcaller("remove", item))

    @rule()
    def reverse(self):
        self.apply(methodcaller("reverse"))

    @rule()
    def extend_with_itself(self):
        # Adding to a view from itself must not trip over its own borrow.
        self.apply(lambda seq: seq.extend(seq))

    @rule()
    def clear(self):
        self.apply(methodcaller("clear"))

    @invariant()
    def matches_model(self):
        assert len(self.view) == len(self.model)
        assert list(self.view) == self.model
        assert list(reversed(self.view)) == self.model[::-1]

    @invariant()
    def used_qubits_are_up_to_date(self):
        expected = Program()
        expected.add_instructions(self.model)
        assert self.program.used_qubits == expected.used_qubits

    @rule(other=st.sets(qubits()), op=st.sampled_from(SET_OPERATIONS))
    def used_qubits_support_set_operations(self, other, op):
        expected = set(self.reference_used_qubits())
        for operand in (other, frozenset(other)):
            assert op(self.program.used_qubits, operand) == op(expected, operand)
            assert op(operand, self.program.used_qubits) == op(operand, expected)

    @rule(other=st.sets(qubits()))
    def used_qubits_membership_and_disjointness(self, other):
        used = self.program.used_qubits
        expected = set(self.reference_used_qubits())
        assert used.isdisjoint(other) == expected.isdisjoint(other)
        assert all((qubit in used) == (qubit in expected) for qubit in other)
        assert repr(used) == "set()" if not expected else repr(used).startswith("{")

    def reference_used_qubits(self):
        reference = Program()
        reference.add_instructions(self.model)
        return reference.used_qubits

    @invariant()
    def definitions_are_untouched(self):
        assert dict(self.program.declarations) == {self.declaration.name: self.declaration}


class MappingMachine(ViewMachine):
    """A `Program` mapping property should behave like a `dict`.

    Subclasses set `spec` to choose the property under test.
    """

    spec: ClassVar[MappingSpec]

    def __init__(self):
        self.program = Program()
        super().__init__(getattr(self.program, self.spec.attribute), {})

    @rule(data=st.data())
    def set_item(self, data):
        key = data.draw(self.spec.key)
        value = data.draw(self.spec.value(key))
        self.apply(lambda mapping: operator.setitem(mapping, key, value))

    @rule(data=st.data())
    def set_item_with_mismatched_name(self, data):
        key = data.draw(self.spec.key)
        rejected = self.spec.rejected_values(key)
        if rejected is None:
            return
        value = data.draw(rejected)
        with pytest.raises(quil.ValueError):
            self.view[key] = value
        assert dict(self.view) == self.model

    @rule(data=st.data())
    def delete(self, data):
        key = data.draw(self.spec.key)
        self.apply(lambda mapping: operator.delitem(mapping, key))

    @rule(data=st.data())
    def pop(self, data):
        self.apply(methodcaller("pop", data.draw(self.spec.key)))

    @rule(data=st.data())
    def pop_with_default(self, data):
        self.apply(methodcaller("pop", data.draw(self.spec.key), None))

    @rule()
    def popitem(self):
        self.apply(methodcaller("popitem"))

    @rule(data=st.data())
    def setdefault(self, data):
        key = data.draw(self.spec.key)
        self.apply(methodcaller("setdefault", key, data.draw(self.spec.value(key))))

    @rule(data=st.data())
    def update(self, data):
        keys = data.draw(st.lists(self.spec.key, max_size=4, unique=True))
        self.apply(methodcaller("update", {key: data.draw(self.spec.value(key)) for key in keys}))

    @rule(data=st.data())
    def get(self, data):
        self.apply(methodcaller("get", data.draw(self.spec.key)))

    @rule()
    def clear(self):
        self.apply(methodcaller("clear"))

    @invariant()
    def matches_model(self):
        assert len(self.view) == len(self.model)
        assert list(self.view) == list(self.model)
        assert list(self.view.items()) == list(self.model.items())
        assert self.view == self.model
        assert all(key in self.view for key in self.model)


class CalibrationsMachine(RuleBasedStateMachine):
    """`Program.calibrations` reflects `DEFCAL`s added to the program, replacing those with equal signatures."""

    def __init__(self):
        super().__init__()
        self.program = Program()
        self.view = self.program.calibrations
        self.model: dict[str, Any] = {}

    @rule(calibration=calibration_instructions())
    def add(self, calibration):
        signature, instruction = calibration
        self.program.add_instruction(instruction)
        self.model[signature] = instruction

    @rule()
    def reassign_view(self):
        # Assigning a view back must leave the calibrations as they were.
        self.program.calibrations = self.program.calibrations

    @rule()
    def clear(self):
        self.program.calibrations = CalibrationSet([], [])
        self.model.clear()

    @invariant()
    def matches_model(self):
        gate = [ins for sig, ins in self.model.items() if "MEASURE" not in sig]
        measure = [ins for sig, ins in self.model.items() if "MEASURE" in sig]
        assert len(self.view) == len(self.model)
        assert self.view.is_empty() == (not self.model)
        assert len(self.view.calibrations) == len(gate)
        assert len(self.view.measure_calibrations) == len(measure)
        assert [c.to_quil() for c in self.view.calibrations] == [i.to_quil() for i in gate]
        assert [c.to_quil() for c in self.view.measure_calibrations] == [i.to_quil() for i in measure]


TestInstructions = InstructionsMachine.TestCase


class DeclarationsMachine(MappingMachine):
    spec = DECLARATIONS


class MemoryRegionsMachine(MappingMachine):
    spec = MEMORY_REGIONS


class GateDefinitionsMachine(MappingMachine):
    spec = GATE_DEFINITIONS


class CircuitsMachine(MappingMachine):
    spec = CIRCUITS


class WaveformsMachine(MappingMachine):
    spec = WAVEFORMS


class FramesMachine(MappingMachine):
    spec = FRAMES


class PragmaExternMapMachine(MappingMachine):
    spec = PRAGMA_EXTERN_MAP


TestDeclarations = DeclarationsMachine.TestCase
TestMemoryRegions = MemoryRegionsMachine.TestCase
TestGateDefinitions = GateDefinitionsMachine.TestCase
TestCircuits = CircuitsMachine.TestCase
TestWaveforms = WaveformsMachine.TestCase
TestFrames = FramesMachine.TestCase
TestCalibrations = CalibrationsMachine.TestCase
TestPragmaExternMap = PragmaExternMapMachine.TestCase

for test_case in (
    TestInstructions,
    TestDeclarations,
    TestMemoryRegions,
    TestGateDefinitions,
    TestCircuits,
    TestWaveforms,
    TestFrames,
    TestPragmaExternMap,
    TestCalibrations,
):
    test_case.settings = SETTINGS
