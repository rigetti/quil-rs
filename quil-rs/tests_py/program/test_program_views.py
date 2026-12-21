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
from hypothesis import settings
from hypothesis import strategies as st
from hypothesis.stateful import RuleBasedStateMachine, invariant, rule
from quil.instructions import Declaration, ScalarType
from quil.program import Program

from ..strategies import (
    CIRCUITS,
    DECLARATIONS,
    GATE_DEFINITIONS,
    MEMORY_REGIONS,
    WAVEFORMS,
    MappingSpec,
    body_instructions,
)

# Errors that views must raise exactly when the built-in collections do.
EXPECTED_ERRORS = (IndexError, KeyError, ValueError)

SETTINGS = settings(max_examples=50, stateful_step_count=25, deadline=None)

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
        if not self.spec.stored_under_own_name:
            return
        key = data.draw(self.spec.key)
        value = data.draw(self.spec.other_name_value(key))
        with pytest.raises(ValueError):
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


TestDeclarations = DeclarationsMachine.TestCase
TestMemoryRegions = MemoryRegionsMachine.TestCase
TestGateDefinitions = GateDefinitionsMachine.TestCase
TestCircuits = CircuitsMachine.TestCase
TestWaveforms = WaveformsMachine.TestCase

for test_case in (TestInstructions, TestDeclarations, TestMemoryRegions, TestGateDefinitions, TestCircuits, TestWaveforms):
    test_case.settings = SETTINGS
