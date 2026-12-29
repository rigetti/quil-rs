from collections.abc import Iterable, Mapping, MutableMapping, MutableSequence, Sequence
import inspect
import pickle
from typing import Optional

import pytest
import quil
from syrupy.assertion import SnapshotAssertion

from quil.instructions import Gate, Instruction, Jump, Qubit, QubitPlaceholder, TargetPlaceholder, Measurement, Declaration, JumpWhen, ScalarType, Label
from quil.program import InstructionTarget, Program
from quil import QuilError

@pytest.fixture
def program():
    return Program.parse(
        """
DECLARE ro BIT[2]
H 0
CNOT 0 1
MEASURE 0 ro[0]
MEASURE 1 ro[1]
"""
    )


def test_pickle(program: Program):
    pickled = pickle.dumps(program)
    unpickled = pickle.loads(pickled)
    assert program == unpickled


class TestInstructions:
    """Tests for the `instructions` (Sequence) property of `Program`."""

    def test_is_sequence(self, program: Program):
        assert isinstance(program.instructions, Sequence)

    def test_iteration(self, program: Program):
        assert len(program.instructions) > 0, "The `Program` fixture needs to have at least one instruction."

        i, l = 0, len(program.instructions)
        for i, (a, b) in enumerate(zip(program.instructions, program.instructions[::])):
            assert a == b == program.instructions[i] == program.instructions[-(l - i)]
            assert isinstance(a, Instruction)
            assert isinstance(b, Instruction)
        assert i == l - 1, f"Expected {l} iterations, but got {i + 1}."

    def test_reverse_instructions(self, program: Program):
        assert len(program.instructions) > 0, "The `Program` fixture needs to have at least one instruction."

        i, l = 0, len(program.instructions)
        for i, (a, b) in enumerate(zip(reversed(program.instructions), program.instructions[::-1])):
            assert a == b == program.instructions[-(i+1)] == program.instructions[l - i - 1]
        assert i == l - 1, f"Expected {l} iterations, but got {i + 1}."

    def test_iter_empty(self):
        assert list(Program().instructions) == []

    def test_reverse_empty(self):
        assert list(reversed(Program().instructions)) == []

    def test_borrowing(self, program: Program):
        """Confirm that we can work with `instructions` despite `Program` allowing mutable borrows.

        We would like for this to work::

            program.add_instructions(program.instructions)

        But depending on the implementation of `add_instructions` and the `instructions` iterator,
        it will fail if `add_instructions` borrows `program` mutably,
        and iterating `program.instructions` borrows `program` (immutably) again.

        This test checks several related ways
        that borrowing the `Program` and `instructions` at the same time might fail,
        but in general other ways are almost certainly possible.
        The only real way to prevent that would be to make `Program` frozen.
        """

        assert len(program.instructions) > 0, "The `Program` fixture needs to have at least one instruction."
        initial = list(program.instructions)
        view = program.instructions

        program.add_instructions(initial)
        assert list(view) == initial * 2

        program.add_instructions(program.instructions)
        assert list(view) == initial * 4

        # Note: because it's a live view, we need to limit the iteration to avoid an infinite loop.
        for inst in program.instructions[:len(initial)]:
            program.add_instruction(inst)
        assert list(view) == initial * 5

        # Indexing and subslicing work.
        program.add_instruction(program.instructions[0])
        program.add_instructions(*program.instructions[1:3])
        assert list(program.instructions) == initial * 5 + initial[:3]



class TestMutableInstructions:
    """Tests for mutating `Program.instructions` as a `MutableSequence`."""

    @staticmethod
    def H(qubit: int):
        return Gate("H", (), (Qubit(qubit),), ())

    def test_is_mutable_sequence(self, program: Program):
        assert isinstance(program.instructions, MutableSequence)

    def test_append_insert_extend(self, program: Program):
        view = program.instructions
        initial = list(view)
        view.append(self.H(5))
        view.insert(0, self.H(6))
        view.extend([self.H(7), self.H(8)])
        view += [self.H(9)]
        assert list(program.instructions) == [self.H(6), *initial, self.H(5), self.H(7), self.H(8), self.H(9)]
        assert Qubit(9) in program.used_qubits

    def test_setitem_and_delitem_match_list(self, program: Program):
        expected = list(program.instructions)
        replacements = [self.H(10), self.H(11), self.H(12)]

        program.instructions[1:3] = replacements
        expected[1:3] = replacements
        assert list(program.instructions) == expected

        program.instructions[0] = self.H(13)
        expected[0] = self.H(13)
        del program.instructions[-1]
        del expected[-1]
        assert list(program.instructions) == expected

        step_two = [self.H(20 + i) for i in range(len(expected[::2]))]
        program.instructions[::2] = step_two
        expected[::2] = step_two
        assert list(program.instructions) == expected

        del program.instructions[::-2]
        del expected[::-2]
        assert list(program.instructions) == expected

        with pytest.raises(ValueError):
            program.instructions[::2] = []

    def test_pop_remove_reverse_clear(self, program: Program):
        expected = list(program.instructions)
        assert program.instructions.pop() == expected.pop()
        assert program.instructions.pop(0) == expected.pop(0)
        program.instructions.remove(expected[0])
        expected.remove(expected[0])
        program.instructions.reverse()
        expected.reverse()
        assert list(program.instructions) == expected
        program.instructions.clear()
        assert len(program.instructions) == 0
        # Declarations are stored separately from the instructions, so they are unaffected.
        assert len(program.memory_regions) == 1

    def test_slices_are_read_only(self, program: Program):
        assert not isinstance(program.instructions[1:], MutableSequence)

    @pytest.mark.parametrize(
        "modify",
        [
            pytest.param(lambda instructions, d: instructions.append(d), id="append"),
            pytest.param(lambda instructions, d: instructions.insert(0, d), id="insert"),
            pytest.param(lambda instructions, d: instructions.extend([Gate("H", (), (Qubit(5),), ()), d]), id="extend"),
            pytest.param(lambda instructions, d: instructions.__setitem__(slice(0, 2), [d]), id="set-slice"),
            pytest.param(lambda instructions, d: instructions.__setitem__(0, d), id="set-index"),
        ],
    )
    def test_definitions_are_rejected_without_changes(self, program: Program, modify):
        before = list(program.instructions)
        with pytest.raises(quil.ValueError):
            modify(program.instructions, Declaration("other", ScalarType.INTEGER))
        assert list(program.instructions) == before
        assert "other" not in program.memory_regions

    def test_invalid_items_are_rejected_without_changes(self, program: Program):
        before = list(program.instructions)
        with pytest.raises(TypeError):
            program.instructions.extend([self.H(5), "not an instruction"])
        assert list(program.instructions) == before

    def test_self_aliasing(self, program: Program):
        initial = list(program.instructions)
        program.instructions.extend(program.instructions)
        assert list(program.instructions) == initial * 2
        program.instructions[:] = program.instructions
        assert list(program.instructions) == initial * 2


DEFINITIONS = """
DECLARE ro BIT[2]
DECLARE theta REAL
DEFGATE FOO AS MATRIX:
    0, 1
    1, 0

DEFGATE BAR AS MATRIX:
    1, 0
    0, 1

DEFCIRCUIT CIRC:
    X 0

DEFWAVEFORM wf:
    1.0, 2.0
"""

# The name of each property, and the keys that `DEFINITIONS` puts in it.
MAPPINGS = {
    "declarations": ["ro", "theta"],
    "memory_regions": ["ro", "theta"],
    "gate_definitions": ["FOO", "BAR"],
    "circuits": ["CIRC"],
    "waveforms": ["wf"],
}


@pytest.fixture
def definitions():
    return Program.parse(DEFINITIONS)


@pytest.mark.parametrize("name", MAPPINGS)
class TestDefinitionMappings:
    """Tests for the live `MutableMapping` properties of `Program`."""

    def test_is_mutable_mapping(self, definitions: Program, name: str):
        view = getattr(definitions, name)
        assert isinstance(view, Mapping)
        assert isinstance(view, MutableMapping)

    def test_reads(self, definitions: Program, name: str):
        view = getattr(definitions, name)
        keys = MAPPINGS[name]
        assert len(view) == len(keys)
        assert list(view) == keys
        assert list(view.keys()) == keys
        assert all(key in view for key in keys)
        assert "missing" not in view
        assert 3 not in view
        assert view.get("missing") is None
        assert list(view.items()) == [(key, view[key]) for key in keys]
        assert list(view.values()) == [view[key] for key in keys]
        with pytest.raises(KeyError):
            view["missing"]
        assert dict(view) == view

    def test_is_live(self, definitions: Program, name: str):
        view = getattr(definitions, name)
        keys = view.keys()
        value = view[MAPPINGS[name][0]]
        del view[MAPPINGS[name][0]]
        assert len(view) == len(MAPPINGS[name]) - 1
        assert MAPPINGS[name][0] not in keys
        assert getattr(definitions, name) == view

        view[MAPPINGS[name][0]] = value
        assert MAPPINGS[name][0] in keys

    def test_delete_and_pop(self, definitions: Program, name: str):
        view = getattr(definitions, name)
        key = MAPPINGS[name][0]
        value = view[key]
        assert view.pop(key) == value
        assert key not in view
        assert view.pop(key, "default") == "default"
        with pytest.raises(KeyError):
            view.pop(key)
        with pytest.raises(KeyError):
            del view[key]

    def test_clear(self, definitions: Program, name: str):
        view = getattr(definitions, name)
        view.clear()
        assert len(view) == 0
        assert len(getattr(definitions, name)) == 0


@pytest.mark.parametrize("name", [name for name in MAPPINGS if name != "declarations"])
class TestAssignableDefinitionMappings:
    """Tests for the properties of `Program` that can be assigned a new mapping."""

    def test_replace_via_property(self, definitions: Program, name: str):
        other = Program.parse(DEFINITIONS)
        view = getattr(definitions, name)
        del view[MAPPINGS[name][0]]
        setattr(definitions, name, getattr(other, name))
        assert definitions == other

    def test_assigning_own_view_is_a_no_op(self, definitions: Program, name: str):
        before = definitions.copy()
        setattr(definitions, name, getattr(definitions, name))
        assert definitions == before


def test_declarations_cannot_be_assigned(definitions: Program):
    # `declarations` is a view over `memory_regions`, so assign to that instead.
    with pytest.raises(AttributeError):
        definitions.declarations = {}


class TestDefinitionMappingValidation:
    @pytest.mark.parametrize(
        "modify",
        [
            pytest.param(lambda p: p.gate_definitions.__setitem__("OTHER", p.gate_definitions["FOO"]), id="gate-setitem"),
            pytest.param(
                lambda p: p.gate_definitions.update({"FOO": p.gate_definitions["FOO"], "OTHER": p.gate_definitions["FOO"]}),
                id="gate-update-partly-valid",
            ),
            pytest.param(lambda p: p.circuits.__setitem__("OTHER", p.circuits["CIRC"]), id="circuit-setitem"),
            pytest.param(lambda p: p.declarations.__setitem__("other", p.declarations["ro"]), id="declaration-setitem"),
            pytest.param(lambda p: setattr(p, "gate_definitions", {"OTHER": p.gate_definitions["FOO"]}), id="gate-assign"),
            pytest.param(lambda p: setattr(p, "circuits", {"OTHER": p.circuits["CIRC"]}), id="circuit-assign"),
        ],
    )
    def test_mismatched_names_are_rejected_without_changes(self, definitions: Program, modify):
        before = definitions.copy()
        with pytest.raises(quil.ValueError):
            modify(definitions)
        assert definitions == before

    @pytest.mark.parametrize(
        "modify",
        [
            pytest.param(lambda p: p.gate_definitions.__setitem__("FOO", "not a gate definition"), id="wrong-value-type"),
            pytest.param(lambda p: p.gate_definitions.__setitem__(3, p.gate_definitions["FOO"]), id="wrong-key-type"),
            pytest.param(lambda p: setattr(p, "waveforms", {"wf": 3}), id="assign-wrong-value-type"),
            pytest.param(lambda p: setattr(p, "memory_regions", 3), id="assign-non-mapping"),
        ],
    )
    def test_invalid_types_are_rejected_without_changes(self, definitions: Program, modify):
        before = definitions.copy()
        with pytest.raises((TypeError, ValueError)):
            modify(definitions)
        assert definitions == before

    def test_declarations_and_memory_regions_are_the_same_data(self, definitions: Program):
        definitions.declarations["count"] = Declaration("count", ScalarType.INTEGER)
        assert "count" in definitions.memory_regions
        assert "count" in definitions.to_quil()

        del definitions.memory_regions["count"]
        assert "count" not in definitions.declarations

    def test_matches_add_instruction(self, definitions: Program):
        view = definitions.declarations
        definitions.add_instruction(Declaration("later", ScalarType.BIT))
        assert "later" in view

        definitions.gate_definitions["FOO"] = definitions.gate_definitions["FOO"]
        assert list(definitions.gate_definitions) == ["FOO", "BAR"]

    def test_update_from_other_program(self, definitions: Program):
        other = Program.parse("DEFGATE BAZ AS MATRIX:\n    1, 0\n    0, 1\n")
        definitions.gate_definitions.update(other.gate_definitions)
        definitions.gate_definitions |= {}
        assert list(definitions.gate_definitions) == ["FOO", "BAR", "BAZ"]


def test_construction():
    def H(qubit: Qubit | str | int):
        return Gate("H", (), (qubit,), ())
    def CNOT(q0: Qubit | str | int, q1: Qubit | str | int):
        return Gate("CNOT", (), (q0, q1), ())

    prog = Program()
    prog.add_instructions(
        counter := Declaration("counter", ScalarType.INTEGER),
        counter[0].move(10),
        top := Label("top"),
        ro := Declaration("ro", "BIT", 2),
        H(0),
        CNOT(0, 1),
        Measurement(0, ro[0]),
        Measurement(1, ro[1]),
        counter[0].sub(1),
        JumpWhen(top, counter),
    )

    prog.resolve_placeholders()
    text = prog.to_quil()
    assert text == r"""DECLARE counter INTEGER[1]
DECLARE ro BIT[2]
MOVE counter[0] 10
LABEL @top
H 0
CNOT 0 1
MEASURE 0 ro[0]
MEASURE 1 ro[1]
SUB counter[0] 1
JUMP-WHEN @top counter[0]
"""

def test_custom_resolver():
    qubit_placeholder = Qubit()

    def qubit_resolver(qubit: QubitPlaceholder) -> Optional[int]:
        return {qubit_placeholder: 9}.get(qubit)

    target_placeholder = TargetPlaceholder("base-target")

    def target_resolver(target: TargetPlaceholder) -> Optional[str]:
        print("resolving target", target)
        return {target_placeholder: "test"}.get(target)

    program = Program()
    program.add_instructions(
        Gate("H", [], [qubit_placeholder], []),
        Jump(target_placeholder),
    )

    with pytest.raises(QuilError):
        program.to_quil()

    program.resolve_placeholders_with_custom_resolvers(target_resolver=target_resolver, qubit_resolver=qubit_resolver)

    print(program.to_quil_or_debug())

    assert program.to_quil() == "H 9\nJUMP @test\n"


def test_single_block_control_flow_analysis():
    program = Program.parse(
        """
DECLARE ro BIT[2]
H 0
CNOT 0 1
MEASURE 0 ro[0]
MEASURE 1 ro[1]
"""
    )
    assert program.used_qubits == {Qubit(0), Qubit(1)}
    cfg = program.control_flow_graph()
    blocks = cfg.basic_blocks()
    assert len(blocks) == 1
    assert blocks[0].terminator is None
    block_program = Program()
    block_program.add_instructions(blocks[0].instructions)
    assert (
        block_program.to_quil()
        == """H 0
CNOT 0 1
MEASURE 0 ro[0]
MEASURE 1 ro[1]
"""
    )


def test_multi_block_control_flow_analysis():
    program = Program.parse(
        """
DECLARE ro BIT[1]
LABEL @start
MEASURE 0 ro[0]
JUMP-UNLESS @end ro[0]
X 0
JUMP @start
LABEL @end
HALT
"""
    )
    assert program.used_qubits == {Qubit(0)}
    cfg = program.control_flow_graph()

    assert cfg.has_dynamic_control_flow()

    blocks = cfg.basic_blocks()
    assert len(blocks) == 3


def test_basic_block_fixed_schedule():
    """Test that a simple, realistic program can be scheduled as expected."""
    program = Program.parse(
        """DEFFRAME 0 "flux_tx_cz":
    TEST: 1

DEFFRAME 1 "flux_tx_iswap":
    TEST: 1

DEFFRAME 1 "flux_tx_cz":
    TEST: 1

DEFFRAME 1 "flux_tx_iswap":
    TEST: 1

DEFFRAME 2 "flux_tx_cz":
    TEST: 1

DEFFRAME 2 "flux_tx_iswap":
    TEST: 1

DEFFRAME 3 "flux_tx_cz":
    TEST: 1

DEFFRAME 3 "flux_tx_iswap":
    TEST: 1

# Simplified version
DEFCAL CZ q0 q1:
    FENCE q0 q1
    SET-PHASE q0 "flux_tx_cz" 0.0
    SET-PHASE q1 "flux_tx_iswap" 0.0
    NONBLOCKING PULSE q0 "flux_tx_cz" erf_square(duration: 6.000000000000001e-08, pad_left: 0.1e-08, pad_right: 0.1e-08)
    NONBLOCKING PULSE q1 "flux_tx_iswap" erf_square(duration: 6.000000000000001e-08, pad_left: 0.1e-08, pad_right: 0.1e-08)
    SHIFT-PHASE q0 "flux_tx_cz" 1.0
    SHIFT-PHASE q1 "flux_tx_iswap" 1.0
    FENCE q0 q1

CZ 0 1
CZ 2 3
CZ 0 2
"""
    )
    cfg = program.control_flow_graph()
    blocks = cfg.basic_blocks()
    assert len(blocks) == 1
    block = blocks[0]

    schedule = block.as_schedule_seconds(program)
    items = schedule.items

    # One for each CZ
    assert len(items) == 3

    items = {item.instruction_index: item for item in items}

    # The first CZ should start at 0
    assert items[0].time_span.start == 0.0

    # The first CZ should start and end at the same times
    assert items[0].time_span.start == items[1].time_span.start
    assert items[0].time_span.duration == items[1].time_span.duration

    # The third CZ should start when the first and second ones end and be of the same duration
    assert items[0].time_span.start + items[0].time_span.duration == items[2].time_span.start
    assert items[0].time_span.duration == items[2].time_span.duration


def test_filter_instructions(snapshot: SnapshotAssertion):
    input = """DECLARE foo REAL[1]
DEFFRAME 1 "rx":
\tHARDWARE-OBJECT: "hardware"
DEFCAL I 1:
\tDELAY 0 1
DEFGATE BAR AS MATRIX:
\t0, 1
\t1, 0

H 1
CNOT 2 3
"""
    program = Program.parse(input)
    program_without_quil_t = program.filter_instructions(lambda instruction: not instruction.is_quil_t())
    assert program_without_quil_t.to_quil() == snapshot


def test_calibration_expansion():
    """
    Assert that program calibration expansion happens as expected and that the source map is correct.
    """
    import inspect

    program_text = inspect.cleandoc(
        """
        DEFCAL X 0:
            Y 0

        DEFCAL Y 0:
            Z 0

        X 0
        Y 0
        """
    )
    program = Program.parse(program_text)

    expanded_program, source_map = program.expand_calibrations_with_source_map()

    expected_program_text = inspect.cleandoc(
        """
        DEFCAL X 0:
            Y 0

        DEFCAL Y 0:
            Z 0

        Z 0
        Z 0
        """
    )

    assert expanded_program.to_quil() == Program.parse(expected_program_text).to_quil()

    # The X at index 0 should have been replaced with a Z at index 0
    targets = source_map.list_targets_for_source_index(0)
    match targets:
        case [InstructionTarget.Calibration(expanded)]:
            pass
        case _:
            assert False, f"unexpected targets: {targets}"

    assert expanded.range == range(0, 1)
    assert source_map.list_sources_for_target_index(0) == [0]

    # The Y at index 1 should have been replaced with a Z at index 1
    targets = source_map.list_targets_for_source_index(1)
    match targets:
        case [InstructionTarget.Calibration(expanded)]:
            pass
        case _:
            assert False, f"unexpected targets: {targets}"

    assert expanded.range == range(1, 2)
    assert source_map.list_sources_for_target_index(1) == [1]

    # There is no source index 2 and so there should be no mapping
    assert source_map.list_targets_for_source_index(2) == []


def test_defgate_sequence_expansion_triple_recursive():
    """
    Assert that program sequence gate definition expansion happens as expected and that the source map
    is correct.
    """
    import inspect

    program_text = inspect.cleandoc(
        """
        DEFGATE some_u2_cycle(%param1, %param2, %param3, %param4, %param5, %param6) a b AS SEQUENCE:
            pmw3(%param1, %param2, %param3) a
            pmw3(%param4, %param5, %param6) b

        DEFGATE pmw3(%param1, %param2, %param3) a AS SEQUENCE:
            pmw(%param1) a
            pmw(%param2) a
            pmw(%param3) a

        DEFGATE pmw(%param1) a AS SEQUENCE:
            RZ(%param1) a
            RX(pi/2) a
            RZ(-%param1) a

        some_u2_cycle(-pi, -pi/2, -pi/4, pi/4, pi/2, pi) 0 1
        """
    )
    program = Program.parse(program_text)
    expanded_program, source_map = program.expand_defgate_sequences_with_source_map()

    expected_program_text = inspect.cleandoc(
        """
        RZ(-pi) 0
        RX(pi/2) 0
        RZ(-(-pi)) 0
        RZ(-pi/2) 0
        RX(pi/2) 0
        RZ(-(-pi/2)) 0
        RZ(-pi/4) 0
        RX(pi/2) 0
        RZ(-(-pi/4)) 0

        RZ(pi/4) 1
        RX(pi/2) 1
        RZ(-(pi/4)) 1
        RZ(pi/2) 1
        RX(pi/2) 1
        RZ(-(pi/2)) 1
        RZ(pi) 1
        RX(pi/2) 1
        RZ(-(pi)) 1
        """
    )

    assert expanded_program.to_quil() == Program.parse(expected_program_text).to_quil()

    # The X at index 0 should have been replaced with a Z at index 0
    targets = source_map.list_targets_for_source_index(0)
    match targets:
        case [InstructionTarget.DefGateSequence(expanded)]:
            pass
        case _:
            assert False, f"unexpected targets: {targets}"

    assert expanded.range == range(0, 18)
    assert source_map.list_sources_for_target_index(0) == [0]
    assert source_map.list_sources_for_target_index(10) == [0]
    assert source_map.list_sources_for_target_index(17) == [0]

    # There is no source index 1 and so there should be no mapping
    targets = source_map.list_targets_for_source_index(1)
    assert len(targets) == 0


def test_defgate_sequence_expansion_with_filtering():
    """
    Assert that program sequence gate definition expansion happens as expected and that the source map
    is correct.
    """
    import inspect

    program_text = inspect.cleandoc(
        """
        DECLARE ro BIT[2]

        DEFGATE seq1(%param1) a AS SEQUENCE:
            RZ(%param1) a
            seq2() a

        DEFGATE seq2() a AS SEQUENCE:
            H a

        DEFGATE seq3() a AS SEQUENCE:
            X a

        seq1(pi/2) 0
        seq2() 1
        seq3 2

        MEASURE 0 ro[0]
        MEASURE 1 ro[1]
        """
    )
    program = Program.parse(program_text)
    expansion_filter = lambda key: key != "seq1"
    expanded_program, source_map = program.expand_defgate_sequences_with_source_map(predicate=expansion_filter)

    expected_program_text = inspect.cleandoc(
        """
        DECLARE ro BIT[2]
        DEFGATE seq1(%param1) a AS SEQUENCE:
            RZ(%param1) a
            seq2() a

        DEFGATE seq2() a AS SEQUENCE:
            H a

        seq1(pi/2) 0
        H 1
        X 2
        MEASURE 0 ro[0]
        MEASURE 1 ro[1]
        """
    )

    assert expanded_program.to_quil() == Program.parse(expected_program_text).to_quil()

    targets = source_map.list_targets_for_source_index(0)
    match targets:
        case [InstructionTarget.Unmodified(0)]:
            pass
        case _:
            assert False, f"unexpected targets: {targets}"

    assert source_map.list_sources_for_target_index(0) == [0]
    assert source_map.list_sources_for_target_index(1) == [1]
    assert source_map.list_sources_for_target_index(2) == [2]

    targets = source_map.list_targets_for_source_index(1)
    match targets:
        case [InstructionTarget.DefGateSequence(expanded)]:
            pass
        case _:
            assert False, f"unexpected targets: {targets}"

    assert expanded.range == range(1, 2)

def test_defgate_sequence_expansion_with_error_handling():
    """
    Ensure that filter function errors are handled as expected during defgate sequence expansion.
    """
    def filter_fn(key: str) -> bool:
        raise KeyError(f"Gate {key} not found")
    program = Program.parse(
        inspect.cleandoc(
        """
        DEFGATE seq1() a AS SEQUENCE:
            H a

        seq1() 0
        """
        )
    )

    with pytest.raises(BaseException):
        _, _ = program.expand_defgate_sequences_with_source_map(predicate=filter_fn)


def test_parse_heavy_nesting():
    """We should be able to _fail_ at parsing a heavily-nested program without crashing the process.

    If the parser gets smarter, we might need to come up with a different way to overflow the stack.
    """
    n = 1
    while n < 1_000_000_000:
        if n > 1_000:
            pytest.xfail(
                reason="Deep nesting crashes the process due to stack overflow."
                "This needs to be fixed by setting a recursion limit in the parser."
            )

        program_text = f"RX{'':(<{n}}1.0{'':)>{n}} 0\n"
        try:
            pgm = Program.parse(program_text)
        except QuilError:
            return

        assert isinstance(g := pgm.instructions[0], Gate)
        assert g.to_quil() == "RX(1) 0"
        assert float(g.parameters[0]) == 1.0

        n *= 10

    assert False, "Did not raise a QuilError for deeply nested expression."

