import unittest
from pathlib import Path


SOURCE_FILES = [
    Path("Counterfactuals/functions.jl"),
    Path("Counterfactuals/Keurig-Adoption-Price-Index-Brands.jl"),
    Path("Two-Step-Demand/Machine-Adoption/functions-log.jl"),
    Path("Two-Step-Demand/Machine-Adoption/Keurig-Adoption-Price-Index-Simulation.jl"),
    Path("Bayes-Normal-MCMC/Julia/IJC-Estimation/Codes-Version.jl"),
    Path("Bayes-Normal-MCMC/Julia/IJC-Estimation/Keurig-Adoption-Price-Index.jl"),
]


class CoefunUpperExtrapolationTest(unittest.TestCase):
    def test_upper_extrapolation_evaluates_coefun_at_boundary(self):
        for path in SOURCE_FILES:
            with self.subTest(path=str(path)):
                source = path.read_text()
                self.assertIn("bbase = coefun(ccoef, b)", source)
                self.assertNotIn("bbase = ccoef(ccoef, b)", source)


if __name__ == "__main__":
    unittest.main()
