import re
import unittest
from pathlib import Path


class MachineAdoptionLikelihoodTest(unittest.TestCase):
    def test_accepted_mcmc_draw_records_new_likelihood(self):
        source = Path(
            "Two-Step-Demand/Machine-Adoption/Machine-Adoption.jl"
        ).read_text()

        accepted_branch = re.search(
            r"if \(rand\(\)<=alpha\)(?P<body>.*?)else",
            source,
            flags=re.DOTALL,
        )

        self.assertIsNotNone(accepted_branch)
        body = accepted_branch.group("body")
        self.assertIn("ll0 = -opt_new.minimum", body)
        self.assertNotIn("ll0 = -opt_old.minimum", body)
