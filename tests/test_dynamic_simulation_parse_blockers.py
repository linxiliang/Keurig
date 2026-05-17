from pathlib import Path


SOURCE = Path("Two-Step-Demand/Machine-Adoption/DynamicSimulation.jl")


def test_dynamic_simulation_has_no_incomplete_bellman_expression():
    source = SOURCE.read_text(encoding="utf-8")

    assert "log(exp(discount*W(s)) +)" not in source


def test_dynamic_simulation_has_no_misspelled_end_statement():
    lines = SOURCE.read_text(encoding="utf-8").splitlines()

    assert "en" not in {line.strip() for line in lines}
