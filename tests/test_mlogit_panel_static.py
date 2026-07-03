import pathlib
import re
import unittest


PANEL_BUILDER = (
    pathlib.Path(__file__).resolve().parents[1]
    / "MLogit-Data"
    / "4-HH-Market-Panel-MDC.R"
)


class MLogitPanelKeurigFlagTest(unittest.TestCase):
    def test_appended_keurig_brands_keep_product_type_flag(self):
        source = PANEL_BUILDER.read_text()

        self.assertIn('brand_descr := paste(brand_descr, "KEURIG")', source)
        self.assertNotRegex(
            source,
            re.compile(r'grepl\(" KEURIG",\s*brand_descr\).*keurig\s*:=\s*0'),
            "Top Keurig brands are relabeled for brand fixed effects, but they must "
            "keep keurig == 1 so downstream K matrices do not treat K-Cups as ground coffee.",
        )


if __name__ == "__main__":
    unittest.main()
