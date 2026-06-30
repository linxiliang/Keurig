import re
import unittest
from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[1]
SIMULATION_FUNCTIONS = (
    REPO_ROOT
    / "Two-Step-Demand"
    / "Machine-Adoption"
    / "simulation-functions.jl"
)


def function_body(source, name):
    match = re.search(
        rf"function {re.escape(name)}\(.*?\n(?P<body>.*?)\nend",
        source,
        flags=re.DOTALL,
    )
    if match is None:
        raise AssertionError(f"Could not find Julia function {name}")
    return match.group("body")


class SimulationFunctionsStaticTest(unittest.TestCase):
    def test_w0cheby_uses_supplied_state_for_adoption_value(self):
        source = SIMULATION_FUNCTIONS.read_text(encoding="utf-8")
        body = function_body(source, "W0Cheby")
        compact_body = re.sub(r"\s+", "", body)

        self.assertIn("theta[2]*s[1]", compact_body)
        self.assertIn("wappx(s[3])", compact_body)
        self.assertNotRegex(body, r"\bnodes_[13]\s*\[\s*[ik]\s*\]")

    def test_w0cheby_discounts_wait_value_like_bellman_helpers(self):
        source = SIMULATION_FUNCTIONS.read_text(encoding="utf-8")
        body = function_body(source, "W0Cheby")
        compact_body = re.sub(r"\s+", "", body)

        self.assertIn("exp(\u03b2*EW0/abs(theta[3]))", compact_body)


if __name__ == "__main__":
    unittest.main()
