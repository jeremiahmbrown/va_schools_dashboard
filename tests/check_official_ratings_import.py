import importlib.util
from pathlib import Path
import json
import tempfile
import unittest

spec = importlib.util.spec_from_file_location(
    "stage_official_ratings", Path(__file__).resolve().parents[1]
    / "data-raw" / "stage_official_ratings.py")
spsf = importlib.util.module_from_spec(spec)
spec.loader.exec_module(spsf)

COLUMNS = {"division": "Division", "school": "School", "rating": "Final rating",
           "score": "Points"}


class OfficialRatingsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.schools = [
            {"school_id": "001", "division_name": "Test City Public Schools",
             "school_name": "New Name Elementary"},
            {"school_id": "002", "division_name": "Elsewhere",
             "school_name": "New Name Elementary"},
        ]
        self.renames = [{"school_id": "001", "prior_name": "Old Name Elementary",
                         "first_current_year": "2026"}]
        self.old = "Test City,Old Name Elementary,On Track,81.5\n"
        self.new = "Test City,New Name Elementary,Approaching Expectations,*\n"

    def csv(self, name, rows):
        path = self.root / name
        path.write_text("Division,School,Final rating,Points\n" + rows, encoding="utf-8")
        return path

    def stage(self, year, data):
        return spsf.stage_release(
            {"columns": COLUMNS}, year, self.csv("inputs.csv", data),
            spsf.name_index(self.schools, self.renames, year))

    def test_year_specific_identity_and_no_recomputed_rating(self):
        rows, missing, count, matched = self.stage(2025, self.old)
        self.assertEqual((rows, missing, count, matched), (
            [("001", 2025, "On Track", "81.5")], [], 1, 1))
        rows, missing, _, _ = self.stage(2026, self.new)
        self.assertEqual(rows, [("001", 2026, "Approaching Expectations", None)])
        self.assertFalse(missing)
        rows, missing, _, _ = self.stage(
            2026, "Test City,Old Name Elementary,Distinguished,95\n")
        self.assertTrue(missing)
        self.assertFalse(rows)

    def test_blocks_duplicate_school_and_wrong_year_category(self):
        for data in [self.old * 2, self.old.replace("On Track", "Meets Expectations")]:
            with self.assertRaises(ValueError):
                self.stage(2025, data)

    def test_never_guesses_ambiguous_match_or_invalid_score(self):
        self.schools.append(dict(self.schools[0], school_id="003"))
        rows, missing, _, _ = self.stage(2026, self.new)
        self.assertFalse(rows)
        self.assertEqual(missing[0][-1], "ambiguous match")
        with self.assertRaises(ValueError):
            spsf.official_score("Infinity")
        self.assertEqual(spsf.official_score("117"), "117")

    def test_xlsx_sheet_and_one_based_header(self):
        try:
            from openpyxl import Workbook
        except ImportError:
            self.skipTest("openpyxl is not installed")
        path = self.root / "source.xlsx"
        book = Workbook()
        page = book.active
        page.title = "School level"
        page.append(["Report title"])
        page.append(list(COLUMNS.values()))
        page.append(["Test City", "Old Name Elementary", "On Track", 81.5])
        book.save(path)
        rows, _, count, _ = spsf.stage_release(
            {"columns": COLUMNS, "sheet": "School level", "header_row": 2}, 2025,
            path, spsf.name_index(self.schools, self.renames, 2025))
        self.assertEqual((rows, count), ([("001", 2025, "On Track", "81.5")], 1))

    def test_too_small_and_release_footer(self):
        notes = "Results as of October 26,2026"
        # The archived XLSX stores this string in the first cell, not as a CSV
        # comma separator. A school row after the footer is not valid.
        data = 'Test City,New Name Elementary,Too Small,^\n'
        data += f'"{notes}",,,\n'
        rows, missing, count, matched = self.stage(2026, data)
        self.assertEqual((rows, missing, count, matched),
                         ([("001", 2026, "Too Small", None)], [], 1, 1))
        with self.assertRaisesRegex(ValueError, "after the release date footer"):
            self.stage(2026, data + self.new)

    def test_opt_in_retrospective_name_and_explicit_workbook_alias(self):
        names = spsf.name_index(self.schools, self.renames, 2025,
                                accept_current_names=True)
        self.assertEqual(names[("test city", "new name elementary")], {"001"})
        self.assertEqual(names[("test city", "old name elementary")], {"001"})
        names = spsf.name_index(self.schools, self.renames, 2026,
                                source_names={"001": "New Name Elementary School"})
        self.assertEqual(names[("test city", "new name elementary school")], {"001"})
        self.assertNotIn(("test city", "old name elementary"), names)
        with self.assertRaisesRegex(ValueError, "unknown dashboard school"):
            spsf.name_index(self.schools, self.renames, 2026,
                            source_names={"999": "New Name Elementary School"})

    def test_stages_but_will_not_publish_a_partial_dataset(self):
        spsf.write_csv(self.root / "schools.csv", tuple(self.schools[0]),
                       [list(row.values()) for row in self.schools])
        spsf.write_csv(self.root / "school_renames.csv", tuple(self.renames[0]),
                       [list(self.renames[0].values())])
        cfg = {}
        for year, rows in (("2025", self.old), ("2026", self.new)):
            cfg[year] = dict(file=self.csv(year + ".csv", rows).name, columns=COLUMNS,
                             source_url="https://www.doe.virginia.gov/")
        path = self.root / "sources.json"
        path.write_text(json.dumps(cfg), encoding="utf-8")
        output = self.root / "staged"
        with self.assertRaisesRegex(ValueError, "Coverage gate failed"):
            spsf.build(path, self.root, output, publish=True)
        self.assertFalse((self.root / "school_official_ratings.csv").exists())
        self.assertTrue((output / "school_official_ratings.csv").exists())


if __name__ == "__main__":
    unittest.main()
