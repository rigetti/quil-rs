"""Run the Python examples in the docstrings of `Program`'s properties and methods."""

import doctest

import pytest
from quil.program import Program

PARSER = doctest.DocTestParser()


# The properties that return (or are assigned) live views.
PROPERTIES = [
    "calibrations",
    "circuits",
    "declarations",
    "frames",
    "gate_definitions",
    "instructions",
    "memory_regions",
    "pragma_extern_map",
    "used_qubits",
    "waveforms",
]


def documented_examples():
    for name in PROPERTIES:
        # PyO3 merges the getter's and setter's documentation into the property's.
        yield pytest.param(name, getattr(Program, name).__doc__, id=name)


@pytest.mark.parametrize(("name", "doc"), documented_examples())
def test_docstring_examples(name, doc):
    # Blank out the Markdown fences, so that they don't count as expected output.
    doc = "\n".join("" if line.strip().startswith("```") else line for line in doc.splitlines())
    test = PARSER.get_doctest(doc, {}, f"Program.{name}", None, 0)
    runner = doctest.DocTestRunner(optionflags=doctest.ELLIPSIS)
    runner.run(test)
    assert runner.failures == 0, f"Examples in `Program.{name}` failed; run this test with `-s` for details."
