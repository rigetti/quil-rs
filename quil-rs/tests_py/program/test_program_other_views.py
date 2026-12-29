"""Tests for the live views of `Program.frames`, `pragma_extern_map`, `calibrations`, and `used_qubits`."""

from collections.abc import Mapping, MutableMapping, Sequence
from collections.abc import Set as AbstractSet

import pytest
import quil
from quil.instructions import AttributeValue, FrameIdentifier, Instruction, Pragma, Qubit
from quil.program import CalibrationSet, FrameSet, Program

FRAMES = 'DEFFRAME 0 "rf":\n    SAMPLE-RATE: 1.0\nDEFFRAME 1 "ro":\n    SAMPLE-RATE: 2.0\n'
EXTERNS = 'PRAGMA EXTERN foo "BIT (a: REAL[1])"\nPRAGMA EXTERN bar "BIT (b: REAL[1])"\n'
CALIBRATIONS = "DEFCAL X 0:\n    NOP\nDEFCAL MEASURE 0 addr:\n    NOP\n"

RF = FrameIdentifier(name="rf", qubits=[Qubit(0)])
RO = FrameIdentifier(name="ro", qubits=[Qubit(1)])
NEW_ATTRIBUTES = {"SAMPLE-RATE": AttributeValue.String("fast")}


class TestFrames:
    def test_is_a_live_mutable_mapping(self):
        program = Program.parse(FRAMES)
        frames = program.frames
        assert isinstance(frames, MutableMapping)
        assert list(frames) == [RF, RO]
        program.add_instructions(Program.parse('DEFFRAME 2 "new":\n    SAMPLE-RATE: 3.0\n').to_instructions())
        assert len(frames) == 3

    def test_attributes_are_a_live_read_only_mapping(self):
        program = Program.parse(FRAMES)
        attributes = program.frames[RF]
        assert isinstance(attributes, Mapping)
        assert not isinstance(attributes, MutableMapping)
        assert list(attributes) == ["SAMPLE-RATE"]
        with pytest.raises(TypeError):
            attributes["SAMPLE-RATE"] = AttributeValue.String("lost")

        program.frames[RF] = NEW_ATTRIBUTES
        assert attributes["SAMPLE-RATE"] == AttributeValue.String("fast")

    def test_removed_frames_read_as_empty_but_pop_returns_the_attributes(self):
        program = Program.parse(FRAMES)
        attributes = program.frames[RF]
        popped = program.frames.pop(RF)
        assert len(attributes) == 0
        assert list(popped) == ["SAMPLE-RATE"]
        assert list(program.frames) == [RO]

    def test_assignment_accepts_a_frame_set_or_any_mapping(self):
        source = Program.parse(FRAMES)
        program = Program()
        program.frames = source.frames
        assert list(program.frames) == [RF, RO]
        program.frames = {RO: NEW_ATTRIBUTES}
        assert dict(program.frames[RO]) == NEW_ATTRIBUTES
        assert len(program.frames) == 1
        program.frames = FrameSet()
        assert len(program.frames) == 0

    def test_invalid_assignment_leaves_the_program_unchanged(self):
        program = Program.parse(FRAMES)
        with pytest.raises(TypeError):
            program.frames = {RF: {"SAMPLE-RATE": 1.0}}
        with pytest.raises(TypeError):
            program.frames[RF] = {"SAMPLE-RATE": 1.0}
        assert list(program.frames) == [RF, RO]
        assert program.to_quil() == Program.parse(FRAMES).to_quil()


class TestPragmaExternMap:
    def test_is_a_live_mutable_mapping_keyed_by_name(self):
        program = Program.parse(EXTERNS)
        externs = program.pragma_extern_map
        assert isinstance(externs, MutableMapping)
        assert list(externs) == ["foo", "bar"]
        assert externs["foo"].name == "EXTERN"

        popped = externs.pop("foo")
        assert list(externs) == ["bar"]
        assert "foo" not in program.to_quil()
        externs["foo"] = popped
        assert list(externs) == ["bar", "foo"]
        assert "PRAGMA EXTERN foo" in program.to_quil()

    def test_only_extern_pragmas_under_their_own_name_can_be_stored(self):
        program = Program.parse(EXTERNS)
        extern = program.pragma_extern_map["foo"]
        with pytest.raises(quil.ValueError, match="must match"):
            program.pragma_extern_map["other"] = extern
        with pytest.raises(quil.ValueError, match="PRAGMA EXTERN"):
            program.pragma_extern_map["bar"] = Pragma("OTHER", ["bar"], None)
        assert list(program.pragma_extern_map) == ["foo", "bar"]

    def test_cannot_be_assigned(self):
        with pytest.raises(AttributeError):
            Program().pragma_extern_map = {}


class TestCalibrations:
    def test_is_a_live_read_only_view(self):
        program = Program.parse(CALIBRATIONS)
        calibrations = program.calibrations
        assert len(calibrations) == 2
        assert not calibrations.is_empty()
        assert isinstance(calibrations.calibrations, Sequence)
        assert isinstance(calibrations.measure_calibrations, Sequence)
        assert len(calibrations.calibrations) == len(calibrations.measure_calibrations) == 1

        program.add_instructions(Program.parse("DEFCAL Y 0:\n    NOP\n").to_instructions())
        assert len(calibrations) == 3
        assert [c.identifier.name for c in calibrations.calibrations] == ["X", "Y"]
        assert len(calibrations.to_instructions()) == 3

    @pytest.mark.parametrize("name", ["insert_calibration", "insert_measurement_calibration", "extend"])
    def test_has_no_mutating_methods(self, name):
        with pytest.raises(AttributeError):
            getattr(Program().calibrations, name)

    def test_can_assign_a_calibration_set_or_a_view(self):
        source = Program.parse(CALIBRATIONS)
        program = Program()
        program.calibrations = source.calibrations
        assert len(program.calibrations) == 2
        program.calibrations = CalibrationSet([], [])
        assert program.calibrations.is_empty()
        with pytest.raises(TypeError):
            program.calibrations = 3

    def test_matching_methods_use_the_current_calibrations(self):
        program = Program.parse(CALIBRATIONS)
        gate = Program.parse("X 0").to_instructions()[0]
        assert program.calibrations.get_match_for_gate(gate) is not None
        program.calibrations = CalibrationSet([], [])
        assert program.calibrations.get_match_for_gate(gate) is None


class TestUsedQubits:
    def test_is_a_live_set(self):
        program = Program()
        used = program.used_qubits
        assert isinstance(used, AbstractSet)
        program.add_instruction(Program.parse("X 0").to_instructions()[0])
        assert used == {Qubit(0)}

    def test_is_read_only(self):
        used = Program.parse("X 0").used_qubits
        assert not hasattr(used, "add")
        with pytest.raises(AttributeError):
            Program().used_qubits = set()

    def test_unrelated_values_are_not_members(self):
        assert 3 not in Program.parse("X 0").used_qubits
