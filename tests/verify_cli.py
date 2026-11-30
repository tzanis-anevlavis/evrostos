# SPDX-License-Identifier: GPL-3.0-or-later
"""Exercise CLI reports through the selected build's pinned checker."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from concurrent.futures import ThreadPoolExecutor

CLI, BACKEND = sys.argv[1:]
CLI = str(Path(CLI).resolve())
VALUES = ["0000", "0001", "0011", "0111", "1111"]


def model_source(initial, successor):
    if BACKEND == "nusmv":
        return (f"MODULE main\nVAR p : boolean;\nASSIGN init(p) := {initial};\n"
                f"next(p) := {successor};\n")
    return f"bool p = {initial.lower()}; init {{ do :: p = {successor.lower()} od }}\n"


class VerifyCli(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.model = self.root / ('state "α".smv' if BACKEND == "nusmv" else 'state "α".pml')
        self.report = self.root / "report.json"
        self.companion = self.root / "counterexamples.txt"

    def run_cli(self, formula="rG p", *extra):
        return subprocess.run([CLI, "verify", "--backend", BACKEND, "--model", self.model.name,
                               "--formula", formula, *extra], cwd=self.root,
                              text=True, capture_output=True, timeout=60)

    def read_report(self, path=None):
        return json.loads((path or self.report).read_text(encoding="utf-8"))

    def run_list(self, path, *extra):
        return subprocess.run([CLI, "verify", "--backend", BACKEND, "--model", str(self.model),
                               "--formula-list", str(path), *extra], cwd=self.root,
                              text=True, capture_output=True, timeout=90)

    def test_selected_root_in_each_backend_dialect(self):
        # On an alternating trace, rG p has four distinct LTL roots and value 0011.
        self.model.write_text(model_source("FALSE", "!p"))
        roots = (["(G p)", "(F (G p))", "(G (F p))", "(F p)"] if BACKEND == "nusmv"
                 else ["([] p)", "(<> ([] p))", "([] (<> p))", "(<> p)"])
        for index, ltl in enumerate(roots, 1):
            bit = f"b{index}"
            outcome = "violated" if index <= 2 else "holds"
            with self.subTest(bit=bit):
                run = self.run_cli("rG p", "--bit", bit)
                self.assertEqual(run.returncode, 0, run.stderr + run.stdout)
                self.assertEqual(run.stdout.splitlines()[0], f"{bit}: {outcome}")
                report = self.read_report()
                self.assertEqual((report["selected_bit"], report["ltl_formula"]), (bit, ltl))
                self.assertEqual(report["status"], outcome)
                self.assertEqual([(c["bit"], c["outcome"]) for c in report["checks"]], [(bit, outcome)])
                self.assertNotIn("value", report)
                self.assertNotIn("possible_values", report)
                if outcome == "violated":
                    witness = report["counterexample"]
                    self.assertEqual(witness["bit"], bit)
                    self.assertTrue(witness["trace"])
                    self.assertTrue(self.companion.read_text().endswith(witness["trace"]))
                else:
                    self.assertNotIn("counterexample", report)
                    self.assertFalse(self.companion.exists())

    def test_selected_bit_batch_and_errors(self):
        # A malformed entry preserves the selected bit and later entries still run.
        self.model.write_text(model_source("FALSE", "FALSE"))
        path = self.root / "list.json"
        for formulas, status, code in [(["p", "!p"], "completed", 0),
                                       (["p", "p &", "!p"], "error", 2)]:
            path.write_text(json.dumps(formulas))
            run = self.run_list(path, "--bit", "b3")
            self.assertEqual(run.returncode, code, run.stdout + run.stderr)
            report = self.read_report()
            self.assertEqual((report["selected_bit"], report["status"]), ("b3", status))
            results = report["results"]
            self.assertEqual([r["formula"] for r in results], formulas)
            self.assertEqual((results[0]["status"], results[-1]["status"]), ("violated", "holds"))
            self.assertIn("Formula 1: p\nViolated bit: b3", self.companion.read_text())
            if code == 2:
                self.assertIn("line", results[1]["diagnostic"])
                self.assertNotIn("checks", results[1])

        # An undefined model atom reaches the checker with a valid LTL query.
        self.assertEqual(self.run_cli("undeclared", "--bit", "b1").returncode, 1)
        report = self.read_report()
        self.assertEqual((report["status"], report["ltl_formula"]), ("inconclusive", "undeclared"))
        self.assertEqual(len(report["checks"]), 1)
        self.assertEqual(report["checks"][0]["outcome"], "execution_error")
        self.assertTrue(report["checks"][0]["message"])
        self.assertNotIn("possible_values", report)

    def test_invalid_bit_fails_before_verification(self):
        for args in [[], ["1"], ["B3"], ["b0"], ["b5"], ["b3", "--bit", "b2"]]:
            with self.subTest(args=args):
                run = self.run_cli("p", "--bit", *args)
                self.assertEqual(run.returncode, 2)
                self.assertIn("--bit", run.stderr)
                self.assertFalse(self.report.exists())

    @unittest.skipUnless(BACKEND == "spin", "exercises a bounded SPIN search")
    def test_selected_bit_memory_cutoff(self):
        self.model.write_text(model_source("TRUE", "TRUE"))
        run = self.run_cli("p", "--backend-args", "compile", "-DMEMLIM=1", "--bit", "b3")
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr)
        self.assertEqual(run.stdout.splitlines()[0], "b3: inconclusive")
        report = self.read_report()
        self.assertEqual(report["status"], "inconclusive")
        check, = report["checks"]
        self.assertEqual((check["bit"], check["outcome"]), ("b3", "inconclusive"))
        self.assertIn("reached -DMEMLIM bound", check["command"]["stdout"])
        self.assertFalse(self.companion.exists())

    def test_ordered_batch_and_numbered_witnesses(self):
        self.model.write_text(model_source("FALSE", "FALSE"))
        formulas = ["p", "p &", "!p", "p"]
        for name in ("requirements.txt", "requirements.json"):
            with self.subTest(name=name):
                path = self.root / name
                if path.suffix == ".txt":
                    path.write_bytes(("\r\n \t\r\n".join(formulas) + "\r\n").encode())
                else:
                    path.write_text(json.dumps(formulas))
                run = self.run_list(path)
                self.assertEqual(run.returncode, 2, run.stderr + run.stdout)
                report = self.read_report()
                self.assertEqual(report["status"], "error")
                self.assertEqual(Path(report["formula_list"]).resolve(), path.resolve())
                results = report["results"]
                self.assertEqual([r["index"] for r in results], [1, 2, 3, 4])
                self.assertEqual([r["formula"] for r in results], formulas)
                self.assertEqual([r.get("value") for r in results], ["0000", None, "1111", "0000"])
                self.assertIn("line", results[1]["diagnostic"])
                self.assertNotIn("counterexample", results[2])
                traces = self.companion.read_bytes()
                for index in (1, 4):
                    witness = results[index - 1]["counterexample"]
                    section = f"Formula {index}: p\nViolated bit: b4\n\n".encode()
                    self.assertIn(section + witness["trace"].encode(), traces)
                    self.assertIn(f"Formula {index}: p", run.stdout)
                self.assertEqual(traces.count(b"Violated bit:"), 2)
                self.assertLess(traces.index(b"Formula 1:"), traces.index(b"Formula 4:"))

    def test_batch_status_and_input_errors(self):
        path = self.root / "requirements.json"
        self.model.write_text(model_source("TRUE", "TRUE"))
        path.write_text(json.dumps(["p", "rG\np"]))
        self.assertEqual(self.run_list(path).returncode, 0)
        self.assertEqual(self.read_report()["status"], "exact")
        self.assertFalse(self.companion.exists())
        self.model.write_text("broken model\n")
        self.assertEqual(self.run_list(path).returncode, 1)
        report = self.read_report()
        self.assertEqual(report["status"], "inconclusive")
        self.assertTrue(all(r["possible_values"] == VALUES for r in report["results"]))
        for contents in ('["p",', '["p", 2]', '[1e9999]', '"p"', "[]"):
            path.write_text(contents)
            self.assertEqual(self.run_list(path).returncode, 2)
            report = self.read_report()
            self.assertTrue(report["diagnostic"]["message"])
            self.assertEqual(report["results"], [])
        path.write_text('["p"]')
        self.assertEqual(self.run_list(path, "--output", str(path)).returncode, 2)
        self.assertEqual(path.read_text(), '["p"]')
        self.assertIn("exactly one", self.run_cli("p", "--formula-list", str(path)).stderr)
        for name, contents in (("empty.txt", "\r\n \t\n"), ("list.csv", "p"), ("missing.txt", None)):
            other = self.root / name
            if contents is not None:
                other.write_text(contents)
            result = self.run_list(other)
            self.assertEqual(result.returncode, 2)
            self.assertEqual(self.read_report()["results"], [])

    def test_json_list_rejects_literal_nul_before_checking_any_formula(self):
        path = self.root / "requirements.json"
        self.model.write_text(model_source("TRUE", "TRUE"))
        for contents in (b'["p"]\0["q"]', b'["p"]\0', b'["p\0q"]', b'\0["p"]'):
            with self.subTest(contents=contents):
                path.write_bytes(contents)
                self.assertEqual(self.run_list(path).returncode, 2)
                report = self.read_report()
                self.assertEqual(report["status"], "error")
                self.assertEqual(report["results"], [])
                self.assertIn("NUL", report["diagnostic"]["message"])

        # An escaped NUL is valid JSON. Formula validation handles the decoded string.
        path.write_text(json.dumps(["p\0q", "p"]))
        self.run_list(path)
        self.assertEqual([r["formula"] for r in self.read_report()["results"]], ["p\0q", "p"])

    def test_report_name_case_follows_the_output_filesystem(self):
        self.model.write_text(model_source("FALSE", "FALSE"))
        alias = self.root / "REPORT.JSON"
        self.assertEqual(self.run_cli("p", "--output", alias.name).returncode, 0)
        named_companion = self.root / "REPORT.JSON.counterexamples.txt"
        if self.report.exists():
            # The first run used the alternate spelling before either output existed.
            self.assertTrue(alias.samefile(self.report))
            self.assertTrue(self.companion.exists())
            self.assertFalse(named_companion.exists())
            self.assertEqual(self.run_cli("!p").returncode, 0)
            self.assertFalse(self.companion.exists())
            self.assertEqual(self.run_cli("p").returncode, 0)
            self.assertEqual(self.run_cli("!p", "--output", alias.name).returncode, 0)
            self.assertFalse(self.companion.exists())
        else:
            # Distinct report files keep independent witnesses.
            self.assertTrue(named_companion.exists())
            self.assertEqual(self.run_cli("!p").returncode, 0)
            self.assertTrue(named_companion.exists())
            self.assertFalse(self.companion.exists())

    def test_concurrent_runs_publish_matching_outputs(self):
        self.model.write_text(model_source("FALSE", "FALSE"))
        # One process produces a trace while the other has an exact 1111.
        with ThreadPoolExecutor(max_workers=2) as pool:
            runs = list(pool.map(self.run_cli, ["p", "!p"]))
        self.assertTrue(all(run.returncode == 0 for run in runs))
        last = self.read_report()
        if last["formula"] == "p":
            self.assertIn(last["counterexample"]["trace"].encode(), self.companion.read_bytes())
        else:
            self.assertEqual(last["formula"], "!p")
            self.assertFalse(self.companion.exists())

    def test_exact_values_and_witnesses(self):
        # These five infinite traces distinguish every robust always value.
        for value, initial, successor, witness in zip(
                VALUES, ["FALSE", "TRUE", "FALSE", "FALSE", "TRUE"],
                ["FALSE", "FALSE", "!p", "TRUE", "TRUE"], ["b4", "b3", "b2", "b1", None]):
            with self.subTest(value=value):
                source = model_source(initial, successor)
                self.model.write_text(source)
                result = self.run_cli()
                self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
                report = self.read_report()
                self.assertEqual((report["backend"], report["formula"]), (BACKEND, "rG p"))
                self.assertEqual(Path(report["model"]).resolve(), self.model.resolve())
                self.assertEqual((report["status"], report["value"]), ("exact", value))
                self.assertNotIn("possible_values", report)
                self.assertIn("Exact value: " + value, result.stdout)
                self.assertIn("Report: report.json", result.stdout)
                expected = ["b4", "b3", "b2", "b1"]
                if witness:
                    expected = expected[:expected.index(witness) + 1]
                    self.assertEqual(report["counterexample"]["bit"], witness)
                    self.assertEqual(report["checks"][-1]["outcome"], "violated")
                    marker = "-> State: 1.1 <-" if BACKEND == "nusmv" else "spin: trail ends after"
                    self.assertIn(marker, report["counterexample"]["trace"])
                    self.assertNotIn(marker, result.stdout)
                    self.assertIn("Counterexamples: counterexamples.txt", result.stdout)
                    heading, trace = self.companion.read_bytes().split(b"\n\n", 1)
                    self.assertIn(f"Formula: rG p\nViolated bit: {witness}".encode(), heading)
                    self.assertEqual(trace, report["counterexample"]["trace"].encode())
                else:
                    self.assertNotIn("counterexample", report)
                self.assertEqual([check["bit"] for check in report["checks"]], expected)
                self.assertEqual(self.model.read_text(), source)
                files = {self.model, self.report}
                if witness:
                    files.add(self.companion)
                self.assertEqual(set(self.root.iterdir()), files)

    def test_named_reports_keep_their_own_traces(self):
        self.model.write_text(model_source("FALSE", "FALSE"))
        self.assertEqual(self.run_cli().returncode, 0)
        original = self.companion.read_bytes()
        custom = self.root / "other.json.counterexamples.txt"
        self.assertEqual(self.run_cli("p", "--output", "other.json").returncode, 0)
        self.assertIn("Formula: p\n", custom.read_text())
        self.assertEqual(self.run_cli("p &", "--output", "other.json").returncode, 2)
        self.assertFalse(custom.exists())
        self.assertEqual(self.companion.read_bytes(), original)

    def test_companion_collision_preserves_model_and_existing_files(self):
        self.model.write_text(model_source("FALSE", "FALSE"))
        self.report.write_text("previous report\n")
        self.companion.write_text("user notes\n")
        result = self.run_cli()
        self.assertEqual(result.returncode, 2)
        self.assertEqual(self.companion.read_text(), "user notes\n")
        self.assertEqual(self.report.read_text(), "previous report\n")
        self.companion.unlink()
        self.companion.hardlink_to(self.model)
        self.assertEqual(self.run_cli().returncode, 2)
        self.assertEqual(self.model.read_text(), model_source("FALSE", "FALSE"))

    def test_unresolved_model_errors(self):
        self.model.write_text("broken model\n")
        result = self.run_cli()
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Inconclusive: {" + ", ".join(VALUES) + "}", result.stdout)
        report = self.read_report()
        self.assertEqual(report["status"], "inconclusive")
        self.assertEqual(report["possible_values"], VALUES)
        self.assertNotIn("value", report)
        self.assertNotIn("counterexample", report)
        self.assertEqual([c["bit"] for c in report["checks"]], ["b4", "b3", "b2", "b1"])
        for check in report["checks"]:
            self.assertEqual(check["outcome"], "execution_error")
            self.assertTrue(check["message"])
            command = check["command"]
            self.assertTrue(command["stdout"] or command["stderr"] or command["diagnostic"])

    def test_input_and_report_failures(self):
        self.assertEqual(self.run_cli().returncode, 2)
        self.assertEqual(self.read_report()["status"], "error")
        self.model.write_text(model_source("TRUE", "TRUE"))
        alternate = self.root / "custom report.json"
        formula = 'p &\n"'
        result = self.run_cli(formula, "--output", str(alternate))
        self.assertEqual(result.returncode, 2)
        report = self.read_report(alternate)
        self.assertEqual(report["formula"], formula)
        self.assertEqual(report["diagnostic"]["line"], 2)
        self.assertNotIn("value", report)
        self.assertIn(str(alternate), result.stdout)
        # The model must survive aliased output paths, including hard links.
        alias = self.root / "other"
        alias.hardlink_to(self.model)
        for path in (self.model, alias, self.root / "missing" / "report.json"):
            result = self.run_cli("p", "--output", str(path))
            self.assertEqual(result.returncode, 2)
            self.assertNotIn("Report:", result.stdout)
        self.assertEqual(self.model.read_text(), model_source("TRUE", "TRUE"))

    @unittest.skipUnless(BACKEND == "spin", "uses the Promela preprocessor")
    def test_deadline_records_the_reason(self):
        # A header with no writer blocks preprocessing until each bit's deadline.
        os.mkfifo(self.root / "pending.h")
        self.model.write_text('#include "pending.h"\n' + model_source("FALSE", "!p"))
        result = self.run_cli("rG p", "--timeout-s", "1")
        self.assertEqual(result.returncode, 1, result.stderr + result.stdout)
        report = self.read_report()
        self.assertEqual(report["status"], "inconclusive")
        timed = [c for c in report["checks"] if c["outcome"] == "inconclusive"]
        self.assertEqual([check["bit"] for check in timed], ["b4", "b3", "b2", "b1"])
        for check in timed:
            self.assertTrue(check["command"]["timed_out"])
            self.assertIn("deadline", check["message"])
            self.assertIn(check["bit"], result.stdout)

    def test_backend_arguments_and_effective_defaults(self):
        self.model.write_text(model_source("TRUE", "TRUE"))
        self.assertEqual(self.run_cli("p").returncode, 0)
        defaults = self.read_report()["backend_configuration"]
        self.assertEqual(defaults["requested"], [])
        self.assertEqual(defaults["max_output_bytes"], 4 * 1024 * 1024)
        if BACKEND == "spin":
            self.assertEqual(defaults["pinned_version"], "6.5.2")
            self.assertEqual(defaults["effective"]["compile"],
                             ["-O0", "-DNOREDUCE", "-DMEMLIM=256", "-o", "pan", "pan.c"])
            self.assertEqual(defaults["effective"]["search"][-2:], ["-m100000", "-w18"])
            self.assertEqual(defaults["effective"]["replay"], ["-r", "-N", "evrostos_property"])
            groups = [("compile", ["-DMEMLIM=512", "-O2", "-DCOLLAPSE"]), ("search", ["-m250000", "-w20"]),
                      ("replay", ["-v"]), ("search", ["-w20"]), ("compile", ["-DMEMLIM=512"])]
        else:
            self.assertEqual(defaults["pinned_version"], "2.7.1")
            self.assertIn("1000", defaults["effective"]["check"])
            groups = [("check", ["-df", "-thresh", "2000", "-df"])]

        # Options can precede the checker selection. A batch records each
        # requested group once, including groups repeated with the same value.
        path = self.root / "list.txt"
        path.write_text("p\n!p\n")
        args = []
        for stage, tokens in groups:
            args.extend(["--backend-args", stage, *tokens])
        run = subprocess.run([CLI, "verify", *args, "--max-output-mib", "8", "--backend", BACKEND, "--model", self.model,
                              "--formula-list", path], cwd=self.root, capture_output=True, text=True, timeout=60)
        self.assertEqual(run.returncode, 0, run.stderr + run.stdout)
        report = self.read_report()
        config = report["backend_configuration"]
        self.assertEqual(config["max_output_bytes"], 8 * 1024 * 1024)
        self.assertEqual(config["requested"], [{"stage": name, "arguments": args} for name, args in groups])
        self.assertEqual([r["value"] for r in report["results"]], ["1111", "0000"])
        self.assertTrue(all("backend_configuration" not in r for r in report["results"]))
        if BACKEND == "spin":
            self.assertEqual(config["effective"]["compile"],
                             ["-O2", "-DNOREDUCE", "-DMEMLIM=512", "-DCOLLAPSE", "-o", "pan", "pan.c"])
            self.assertEqual(config["effective"]["search"], ["-a", "-N", "evrostos_property", "-m250000", "-w20"])
            self.assertEqual(config["effective"]["replay"], ["-r", "-N", "evrostos_property", "-v"])
            self.assertIn("depth 1:", report["results"][1]["counterexample"]["trace"])
        else:
            self.assertEqual(config["effective"]["check"], ["-s", "-thresh", "2000", "-df", "-source", "check.commands"])

    def test_invalid_backend_arguments_fail_before_verification(self):
        bad = [[], ["unknown", "-v"], ["--output", "file"]]
        if BACKEND == "spin":
            bad += [["compile", "-DMEMLIM="], ["compile", "-DMEMLIM=0"], ["compile", "-DMEMLIM=2147483648"],
                    ["compile", "-DMEMLIM=7x"], ["compile", "-DBITSTATE"], ["search", "-DMEMLIM=512"],
                    ["compile", "-DMA="], ["compile", "-DMA=0"], ["compile", "-DMA=1024"],
                    ["compile", "-DMA=16x"], ["compile", "-DMA=8", "-DMA=16"],
                    ["compile", "-O1"], ["compile", "-O0", "-O2"], ["search", "-DCOLLAPSE"],
                    ["compile", "-DMEMLIM=256", "--backend-args", "compile", "-DMEMLIM=512"],
                    ["search"], ["search", "-N", "other"], ["search", "-f"], ["replay", "-w20"],
                    ["search", "-w64"], ["search", "-m1"], ["search", "-m2147483648"],
                    ["search", "-w20", "--backend-args", "search", "-w19"], ["search", "-w18 -m100"]]
        else:
            bad += [["search", "-w20"], ["check", "-source", "other"], ["check", "-thresh"],
                    ["check", "-thresh", "0"], ["check", "-thresh", "2x"], ["check", "-thresh", "3000000000"],
                    ["check", "-thresh", "100", "--backend-args", "check", "-thresh", "200"]]
        for args in bad:
            with self.subTest(args=args):
                run = self.run_cli("p", "--backend-args", *args)
                self.assertEqual(run.returncode, 2)
                self.assertTrue(run.stderr)
                self.assertFalse(self.report.exists())

    @unittest.skipUnless(BACKEND == "spin", "exercises SPIN state storage")
    def test_automaton_storage_proves_and_replays(self):
        # Alternation has a true b3 and a false b2 with a repeating witness.
        self.model.write_text(model_source("FALSE", "!p"))
        for flags in (["-DMA", "-DMA=100", "-DMA=1"], ["-DCOLLAPSE", "-DMA=64"]):
            with self.subTest(flags=flags):
                run = self.run_cli("rG p", "--backend-args", "compile", *flags)
                self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
                report = self.read_report()
                self.assertEqual(report["value"], "0011")
                self.assertEqual(report["counterexample"]["bit"], "b2")
                self.assertTrue(self.companion.read_text().endswith(report["counterexample"]["trace"]))
                width = "-DMA=100" if "-DMA" in flags else "-DMA=64"
                compile_args = report["backend_configuration"]["effective"]["compile"]
                self.assertEqual([arg for arg in compile_args if arg.startswith("-DMA")], [width])
                self.assertIn("-DNOREDUCE", compile_args)

    @unittest.skipUnless(BACKEND == "spin", "exercises SPIN's encoding width")
    def test_undersized_automaton_is_inconclusive(self):
        self.model.write_text(model_source("TRUE", "TRUE"))
        run = self.run_cli("p", "--backend-args", "compile", "-DMA=2")
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr)
        report = self.read_report()
        self.assertEqual(report["possible_values"], VALUES)
        self.assertNotIn("counterexample", report)
        for check in report["checks"]:
            self.assertEqual((check["outcome"], check["stage"]), ("inconclusive", "search"))
            self.assertIn("MA too small", check["command"]["stdout"])

    def test_invalid_output_bound_creates_no_report(self):
        for operand in ("0", str(1 << 64), "-1", "1.5", "4MiB"):
            with self.subTest(operand=operand):
                run = self.run_cli("p", "--max-output-mib", operand)
                self.assertEqual(run.returncode, 2)
                self.assertIn("--max-output-mib", run.stderr)
                self.assertFalse(self.report.exists())

    @unittest.skipUnless(BACKEND == "spin", "exercises a long native trail")
    def test_replay_limit_preserves_the_complete_witness(self):
        # One pass through the counter is the shortest repeating execution.
        self.model.write_text("bool p = false; short x; init { do :: x = (x+1)%12000 od }\n")
        limited = self.run_cli("rF p", "--max-output-mib", "1")
        self.assertEqual(limited.returncode, 1, limited.stderr + limited.stdout)
        for check in self.read_report()["checks"]:
            self.assertEqual(check["stage"], "replay")
            self.assertTrue(check["command"]["output_truncated"])
        raised = self.run_cli("rF p", "--max-output-mib", "8")
        self.assertEqual(raised.returncode, 0, raised.stderr + raised.stdout)
        result = self.read_report()
        self.assertEqual(result["value"], "0000")
        trace = result["counterexample"]["trace"]
        self.assertGreater(len(trace), 1024 * 1024)
        self.assertTrue(self.companion.read_text().endswith(trace))

    @unittest.skipUnless(BACKEND == "spin", "checks the generated verifier's allocator")
    def test_memory_override_reaches_the_verifier(self):
        # The default hash table alone exceeds one MiB. The verifier identifies
        # the exhausted allocator in the search output for each unfinished bit.
        self.model.write_text(model_source("TRUE", "TRUE"))
        limited = self.run_cli("p", "--backend-args", "compile", "-DMEMLIM=1")
        self.assertEqual(limited.returncode, 1, limited.stderr + limited.stdout)
        report = self.read_report()
        self.assertEqual(report["possible_values"], VALUES)
        self.assertEqual([c["bit"] for c in report["checks"]], ["b4", "b3", "b2", "b1"])
        for check in report["checks"]:
            self.assertEqual((check["stage"], check["outcome"]), ("search", "inconclusive"))
            self.assertIn("reached -DMEMLIM bound", check["command"]["stdout"])
        # A large memory budget still allocates only what the model needs.
        raised = self.run_cli("p", "--backend-args", "compile", "-DMEMLIM=65537")
        self.assertEqual(raised.returncode, 0, raised.stderr + raised.stdout)
        self.assertEqual(self.read_report()["value"], "1111")

    @unittest.skipUnless(BACKEND == "spin", "checks the generated verifier's search depth")
    def test_depth_override_reaches_the_verifier(self):
        # The counter needs more than two steps to close its cycle. Restricting
        # search depth must retain uncertainty about the unfinished queries.
        self.model.write_text("bool p = true; byte x; init { do :: x = (x+1)%16 od }\n")
        self.assertEqual(self.run_cli("rG p").returncode, 0)
        self.assertEqual(self.read_report()["value"], "1111")
        limited = self.run_cli("rG p", "--backend-args", "search", "-m2")
        self.assertEqual(limited.returncode, 1, limited.stderr + limited.stdout)
        report = self.read_report()
        self.assertEqual(report["status"], "inconclusive")
        unfinished = [c for c in report["checks"] if c["outcome"] == "inconclusive"]
        self.assertTrue(unfinished)
        for check in unfinished:
            self.assertIn("max search depth too small", check["command"]["stdout"])

    def test_large_resource_budgets(self):
        self.model.write_text(model_source("TRUE", "TRUE"))
        run = self.run_cli("p", "--bit", "b1", "--timeout-s", "90000", "--max-output-mib", "257")
        self.assertEqual(run.returncode, 0, run.stderr + run.stdout)
        report = self.read_report()
        self.assertEqual(report["status"], "holds")
        self.assertEqual(report["backend_configuration"]["max_output_bytes"], 257 * 1024 * 1024)

    @unittest.skipUnless(BACKEND == "spin", "checks native search arguments")
    def test_large_search_arguments_reach_pan(self):
        # Force an allocator cutoff before pan allocates the large stack or table.
        self.model.write_text(model_source("TRUE", "TRUE"))
        width = "-w28" if sys.maxsize > 2**32 else "-w27"
        run = self.run_cli("p", "--bit", "b1", "--backend-args", "compile", "-DMEMLIM=1",
                           "--backend-args", "search", "-m20000000", width)
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr)
        report = self.read_report()
        self.assertEqual(report["backend_configuration"]["effective"]["search"][-2:], ["-m20000000", width])
        check, = report["checks"]
        self.assertEqual((check["stage"], check["outcome"]), ("search", "inconclusive"))
        self.assertIn("reached -DMEMLIM bound", check["command"]["stdout"])

    @unittest.skipUnless(BACKEND == "spin", "uses original RERS Promela models")
    def test_compact_replay_recovers_long_rers_counterexamples(self):
        from case_studies import catalog
        cases = catalog()
        for name, index, bit in (("rers16-103", 8, "b2"), ("rers16-104", 1, "b3")):
            with self.subTest(case=name, formula=index):
                case = cases[name]
                run = subprocess.run([CLI, "verify", "--backend", BACKEND, "--model", case.model,
                                      "--formula", case.formulas[index - 1]], cwd=self.root,
                                     capture_output=True, text=True, timeout=120)
                self.assertEqual(run.returncode, 0, run.stderr + run.stdout)
                result = self.read_report()
                self.assertEqual(result["value"], case.expected[index - 1])
                self.assertEqual(result["counterexample"]["bit"], bit)
                trace = result["counterexample"]["trace"]
                self.assertIn("<<<<<START OF CYCLE>>>>>", trace)
                self.assertIn("spin: trail ends after", trace)
                self.assertEqual(self.companion.read_text().split("\n\n", 1)[1], trace)

    def test_timeout_seconds(self):
        self.model.write_text(model_source("FALSE", "FALSE"))
        for seconds in ("1", "86400"):
            with self.subTest(seconds=seconds):
                # A syntax diagnostic distinguishes an accepted option from a usage error.
                result = self.run_cli("p &", "--timeout-s", seconds)
                self.assertEqual(result.returncode, 2)
                self.assertIn("Report:", result.stdout)
                self.assertIn("line", self.read_report()["diagnostic"])
        for seconds in ("-1", "0", "1.5", str(1 << 63)):
            with self.subTest(seconds=seconds):
                result = self.run_cli("p", "--timeout-s", seconds)
                self.assertEqual(result.returncode, 2)
                self.assertIn("--timeout-s must be an integer", result.stderr)

    def test_usage(self):
        for extra in (("--backend", BACKEND), ("--formula", "q"), ("--output",), ("--timeout-ms", "1"), ("--unknown", "x")):
            self.assertEqual(self.run_cli("p", *extra).returncode, 2)
        self.assertFalse(self.report.exists())


if __name__ == "__main__":
    unittest.main(argv=[sys.argv[0]])
