"""Hypothesis strategies for generating `quil` values and their parts.

The strategies are deliberately small and composable,
so that tests can say exactly which parts of a value matter to them
and leave the rest to be chosen arbitrarily.
Names are drawn from a small pool so that generated operations often collide with each other.
"""

from typing import Callable

from hypothesis import strategies as st
from hypothesis.strategies import SearchStrategy
from quil.instructions import (
    CircuitDefinition,
    Declaration,
    Delay,
    Fence,
    Gate,
    GateDefinition,
    GateModifier,
    Halt,
    Instruction,
    Jump,
    JumpUnless,
    JumpWhen,
    Label,
    Measurement,
    Move,
    Nop,
    PauliSum,
    PauliTerm,
    Pragma,
    Qubit,
    Reset,
    ScalarType,
    Vector,
    Wait,
    Waveform,
)
from quil.program import MemoryRegion

NAME_POOL_SIZE = 4


def names(prefix: str) -> SearchStrategy[str]:
    """Names from a small pool; the prefix keeps them from colliding with Quil keywords."""
    return st.integers(0, NAME_POOL_SIZE - 1).map(lambda i: f"{prefix}_{i}")


scalar_types = st.sampled_from([ScalarType.BIT, ScalarType.INTEGER, ScalarType.REAL, ScalarType.OCTET])
real_numbers = st.one_of(
    st.integers(-5, 5),
    st.floats(-5, 5, allow_nan=False, allow_infinity=False),
)
numbers = st.one_of(
    st.integers(-5, 5),
    st.floats(-5, 5, allow_nan=False, allow_infinity=False),
    st.complex_numbers(max_magnitude=5, allow_nan=False, allow_infinity=False),
)


def qubits() -> SearchStrategy[Qubit]:
    return st.integers(0, 15).map(Qubit)


def memory_references() -> SearchStrategy[tuple[str, int]]:
    return st.tuples(names("mem"), st.integers(0, 3))


def targets() -> SearchStrategy[str]:
    return names("label")


def gates() -> SearchStrategy[Gate]:
    return st.builds(
        Gate,
        st.sampled_from(["H", "X", "RX", "CNOT", "FOO"]),
        st.lists(numbers, max_size=2),
        st.lists(qubits(), min_size=1, max_size=3, unique_by=lambda qubit: qubit.index),
        st.lists(st.sampled_from([GateModifier.DAGGER, GateModifier.CONTROLLED]), max_size=2),
    )


def body_instructions() -> SearchStrategy[Instruction]:
    """Instructions that `Program.instructions` stores (as opposed to definitions)."""
    return st.one_of(
        gates(),
        st.builds(Measurement, qubits(), st.none() | memory_references()),
        st.builds(Reset, st.none() | qubits()),
        st.builds(Delay, numbers, st.lists(qubits(), max_size=2), st.just([])),
        st.builds(Fence, st.lists(qubits(), max_size=3)),
        st.builds(Move, memory_references(), real_numbers),
        st.builds(Label, targets()),
        st.builds(Jump, targets()),
        st.builds(JumpWhen, targets(), memory_references()),
        st.builds(JumpUnless, targets(), memory_references()),
        st.builds(Pragma, names("pragma"), st.just([]), st.none() | st.just("data")),
        st.just(Halt),
        st.just(Nop),
        st.just(Wait),
    )


def declarations(name: str | None = None) -> SearchStrategy[Declaration]:
    return st.builds(
        Declaration,
        names("mem") if name is None else st.just(name),
        scalar_types,
        st.integers(1, 4),
    )


def memory_regions() -> SearchStrategy[MemoryRegion]:
    return st.builds(
        lambda data_type, length: MemoryRegion(Vector(data_type, length), None),
        scalar_types,
        st.integers(1, 4),
    )


def matrices() -> SearchStrategy[list[list]]:
    """Unitary matrices (as required by `DEFGATE`): permutation matrices with a unit phase on each row."""

    def build(permutation: list[int], phases: list[complex]) -> list[list]:
        size = len(permutation)
        return [[phases[row] if column == permutation[row] else 0 for column in range(size)] for row in range(size)]

    return st.integers(1, 2).flatmap(
        lambda qubit_count: st.builds(
            build,
            st.permutations(range(2**qubit_count)).map(list),
            st.lists(st.sampled_from([1, -1, 1j, -1j]), min_size=2**qubit_count, max_size=2**qubit_count),
        )
    )


def permutations() -> SearchStrategy[list[int]]:
    return st.integers(1, 2).flatmap(lambda qubit_count: st.permutations(range(2**qubit_count)).map(list))


def pauli_sums() -> SearchStrategy[PauliSum]:
    arguments = ["a", "b"]
    term = st.builds(PauliTerm, st.sampled_from(["X", "Y", "Z"]), st.sampled_from(arguments), numbers)
    return st.builds(PauliSum, st.lists(term, min_size=1, max_size=3), st.just(arguments))


def gate_definitions(name: str | None = None) -> SearchStrategy[GateDefinition]:
    """Gate definitions of every specification kind; parameters only where they are meaningful."""
    parameters = st.lists(st.sampled_from(["alpha", "beta"]), max_size=2, unique=True)
    return st.builds(
        lambda name, parameters, specification: GateDefinition(name, parameters, specification),
        names("gate") if name is None else st.just(name),
        parameters,
        st.one_of(matrices(), permutations(), pauli_sums()),
    )


def waveforms() -> SearchStrategy[Waveform]:
    parameters = st.lists(st.sampled_from(["alpha", "beta"]), max_size=2, unique=True)
    return st.builds(Waveform, st.lists(numbers, min_size=1, max_size=4), parameters)


def circuit_definitions(name: str | None = None) -> SearchStrategy[CircuitDefinition]:
    return st.builds(
        CircuitDefinition,
        names("circuit") if name is None else st.just(name),
        st.lists(st.sampled_from(["alpha", "beta"]), max_size=2, unique=True),
        st.lists(st.sampled_from(["q", "r", "s"]), min_size=1, max_size=3, unique=True),
        st.lists(body_instructions(), max_size=3),
    )


class MappingSpec:
    """Describes one of the `Program` properties that is a `MutableMapping`.

    `value` takes a key and returns a strategy for values that may be stored under it.
    """

    def __init__(
        self,
        attribute: str,
        key: SearchStrategy[str],
        value: Callable[[str], SearchStrategy],
        *,
        stored_under_own_name: bool,
    ):
        self.attribute = attribute
        self.key = key
        self.value = value
        self.stored_under_own_name = stored_under_own_name

    def other_name_value(self, key: str) -> SearchStrategy:
        """Values that are named for some key _other than_ `key`."""
        return st.sampled_from(
            [f"{key}_other", f"{key}_x"],
        ).flatmap(self.value)


DECLARATIONS = MappingSpec("declarations", names("mem"), declarations, stored_under_own_name=True)
MEMORY_REGIONS = MappingSpec("memory_regions", names("mem"), lambda _: memory_regions(), stored_under_own_name=False)
GATE_DEFINITIONS = MappingSpec("gate_definitions", names("gate"), gate_definitions, stored_under_own_name=True)
CIRCUITS = MappingSpec("circuits", names("circuit"), circuit_definitions, stored_under_own_name=True)
WAVEFORMS = MappingSpec("waveforms", names("wf"), lambda _: waveforms(), stored_under_own_name=False)
