import unittest
from pathlib import Path


SIMULATION_FILES = [
    Path("GMM-Agg-Demand/Simulation.jl"),
    Path("GMM-Agg-Demand/Discrete/Simulation.jl"),
    Path("GMM-Agg-Demand/Non-Identification/Simulation.jl"),
]


class GMMSimulationParametersTest(unittest.TestCase):
    def test_simulations_use_passed_preferences(self):
        for path in SIMULATION_FILES:
            with self.subTest(path=str(path)):
                source = path.read_text()
                self.assertIn("SP.pref[1:(end-1)]", source)
                self.assertNotIn("meanU  = pref[1:(end-1)]", source)

    def test_all_unavailable_fallback_updates_availability(self):
        for path in SIMULATION_FILES:
            with self.subTest(path=str(path)):
                source = path.read_text()
                self.assertIn("avail[1] = true", source)
                self.assertNotIn("avall[1] = true", source)


if __name__ == "__main__":
    unittest.main()
