import unittest
from pathlib import Path


SOURCE = Path("Two-Step-Demand/Machine-Adoption/DynamicSimulation.jl")


class DynamicSimulationParseBlockerTest(unittest.TestCase):
    def test_dynamic_simulation_has_no_incomplete_bellman_expression(self):
        source = SOURCE.read_text(encoding="utf-8")

        self.assertNotIn("log(exp(discount*W(s)) +)", source)

    def test_dynamic_simulation_has_no_misspelled_end_statement(self):
        lines = SOURCE.read_text(encoding="utf-8").splitlines()

        self.assertNotIn("en", {line.strip() for line in lines})


if __name__ == "__main__":
    unittest.main()
