# SPDX-License-Identifier: GPL-3.0-or-later
"""Regression checks for the case-study retirement criteria."""
from copy import deepcopy
from pathlib import Path
import tempfile
import unittest

from case_studies import Case, catalog, compare, load_case


class CaseStudies(unittest.TestCase):
    def test_inventory(self):
        cases = catalog()
        self.assertEqual(len(cases), 15)
        self.assertEqual(sum(len(case.formulas) for case in cases.values()), 200)

    def test_archive_must_match_formula_number_and_text(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary)
            model = directory / "sample.smv"
            model.touch()
            manifest = directory / "input.txt"
            manifest.write_text(f"Model checker:\nNuSMV\nModel name:\n{model}\nrLTLspecs: \n1\np\nflags:\n")
            report = directory / "archive.txt"
            for number, formula in ((2, "p"), (1, "q")):
                with self.subTest(number=number, formula=formula):
                    report.write_text(f"Original rLTL Formula No{number}:\n{formula}\ntruth value 1111.\n")
                    with self.assertRaisesRegex(ValueError, "formula 1 differs"):
                        load_case(manifest, report=report)

    def test_exact_result_requires_both_boundaries_and_the_matching_trace(self):
        case = Case(Path("/model.smv"), ["rG p"], ["0011"], "nusmv")
        result = {"index": 1, "formula": "rG p", "status": "exact", "value": "0011",
                  "checks": [{"bit": "b3", "outcome": "holds"}, {"bit": "b2", "outcome": "violated"}],
                  "counterexample": {"bit": "b2", "trace": "witness\n"}}
        report = {"model": str(case.model), "backend": "nusmv", "results": [result]}
        companion = "Evrostos counterexamples\nFormula 1: rG p\nViolated bit: b2\n\nwitness\n"
        self.assertEqual(list(compare(case, report, companion)), [])
        for change in ({"index": 2}, {"formula": "q"}, {"value": "0111"}, {"checks": []},
                       {"counterexample": {"bit": "b1", "trace": "witness\n"}}):
            with self.subTest(change=change):
                altered = deepcopy(report)
                altered["results"][0].update(change)
                self.assertTrue(list(compare(case, altered, companion)))
        self.assertTrue(list(compare(case, report, "")))
        self.assertTrue(list(compare(case, report, companion + "extra step")))

    def test_range_including_archived_value_keeps_the_case_open(self):
        case = Case(Path("/model.smv"), ["p"], ["0001"], "nusmv")
        result = {"index": 1, "formula": "p", "status": "inconclusive", "possible_values": ["0000", "0001"],
                  "checks": [{"bit": "b4", "outcome": "inconclusive", "stage": "checking",
                              "message": "deadline exceeded"}]}
        issues = list(compare(case, {"model": str(case.model), "backend": "nusmv", "results": [result]}, ""))
        self.assertEqual(len(issues), 1)
        self.assertIn("b4 (checking): deadline exceeded", issues[0])
        result["possible_values"] = ["0011", "0111", "1111"]
        issues = list(compare(case, {"model": str(case.model), "backend": "nusmv", "results": [result]}, ""))
        self.assertIn("#1: evidence excludes expected value 0001", issues)


if __name__ == "__main__":
    unittest.main()
