from pathlib import Path
import re
import unittest


REPO_ROOT = Path(__file__).resolve().parents[1]
SCRIPT = REPO_ROOT / "Two-Step-Demand" / "Machine-Adoption" / "Machine-Adoption.jl"


class MachineAdoptionInitializationTests(unittest.TestCase):
    def test_stild_initialization_materializes_matrix(self):
        source = SCRIPT.read_text()
        match = re.search(r"^stild\s*=\s*(.+)$", source, re.MULTILINE)

        self.assertIsNotNone(match, "Machine-Adoption.jl should initialize stild")
        self.assertIn("Matrix(", match.group(1))


if __name__ == "__main__":
    unittest.main()
