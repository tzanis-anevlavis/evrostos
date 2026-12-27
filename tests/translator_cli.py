# SPDX-License-Identifier: GPL-3.0-or-later
"""Exercise translator selection, the real Lean bridge and faulty peers."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

from case_studies import catalog, compare

CLI = Path(sys.argv[1]).resolve()
BACKEND = sys.argv[2]
LEAN = Path(sys.argv[3]).resolve() if len(sys.argv) > 3 else None
KEY = "EVROSTOS_LEAN_TRANSLATOR"


class TranslatorTests(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.peer = self.root / "peer"
        self.log = self.root / "requests"
        if BACKEND == "spin":
            self.model = self.root / "model.pml"
            self.model.write_text("bool p = false; init { do :: p = !p od }\n")
        else:
            self.model = self.root / "model.smv"
            self.model.write_text("MODULE main\nVAR p : boolean;\nASSIGN init(p) := FALSE; next(p) := !p;\n")

    def invoke(self, *options, executable=None, formulas="rG p", expected=0):
        args = [CLI, "verify", "--backend", BACKEND, "--model", self.model]
        if isinstance(formulas, list):
            inputs = self.root / "list.json"
            inputs.write_text(json.dumps(formulas))
            args.extend(["--formula-list", inputs])
        else:
            args.extend(["--formula", formulas])
        env = os.environ.copy()
        env.pop(KEY, None)
        if executable is not None:
            env[KEY] = str(executable)
        report = self.root / "report.json"
        report.unlink(missing_ok=True)
        run = subprocess.run([*args, *options], cwd=self.root, env=env, text=True,
                             capture_output=True, timeout=60)
        self.assertEqual(run.returncode, expected, (run.stdout, run.stderr))
        if not report.exists():
            self.assertIn("--translator", run.stderr)
            return None
        return json.loads(report.read_text())

    def test_grouping_and_temporal_chain_errors(self):
        for translator in (["cpp", "lean"] if LEAN else ["cpp"]):
            with self.subTest(translator=translator):
                # Single-formula errors have no evidence, even with full verification.
                invalid = self.invoke("--translator", translator, expected=2, formulas="p rU p rR p")
                self.assertEqual(invalid["status"], "error")
                self.assertIn("chained temporal", invalid["diagnostic"]["message"])
                self.assertNotIn("checks", invalid)
                # (p & p) => p always holds. With p initially false, p & (p => p) fails.
                full = self.invoke("--translator", translator, formulas="p & p => p")
                self.assertEqual(full["value"], "1111")

                # The batch continues after the invalid middle entry.
                batch = self.invoke("--translator", translator, "--bit", "b1", expected=2,
                                    formulas=["p & p => p", "p rU p rR p", "p & (p => p)"])
                implicit, chain, explicit = batch["results"]
                self.assertEqual(implicit["status"], "holds")
                self.assertEqual(chain["status"], "error")
                self.assertEqual(chain["diagnostic"]["offset"], 7)
                self.assertNotIn("checks", chain)
                self.assertEqual(explicit["status"], "violated")

    def test_arguments_and_default(self):
        for args in [("--translator",), ("--translator", "--bit", "b1"),
                     ("--translator", "other"), ("--translator", "cpp", "--translator", "lean")]:
            self.assertIsNone(self.invoke(*args, expected=2))
        # The nonexistent override must be ignored for both C++ invocations.
        default = self.invoke("--bit", "b1", executable=self.peer)
        explicit = self.invoke("--bit", "b1", "--translator", "cpp", executable=self.peer)
        self.assertEqual(default, explicit)
        self.assertEqual(default["translator"], "cpp")
        self.assertEqual(default["status"], "violated")
        self.assertIn("unavailable", self.failure())
        if LEAN is None:
            unavailable = self.invoke("--translator", "lean", expected=2)
            self.assertIn("unavailable", unavailable["diagnostic"]["message"])
        self.peer.write_text("not executable")
        self.assertIn("initialization", self.failure())

    def script(self, body):
        self.peer.write_text(f"#!{sys.executable}\nimport sys, os, json, time\n"
                             "assert sys.argv[1:] == ['--protocol-v1']\n" + body)
        self.peer.chmod(0o700)

    def failure(self):
        report = self.invoke("--translator", "lean", "--timeout-s", "1",
                             executable=self.peer, expected=2)
        self.assertEqual(report["status"], "error")
        self.assertEqual(report["translator"], "lean")
        self.assertFalse({"value", "checks", "counterexample", "possible_values"} & report.keys())
        return report["diagnostic"]["message"]

    def test_report_cannot_replace_worker(self):
        self.script("sys.exit(1)")
        original = self.peer.read_bytes()
        alias = self.root / "alias"
        os.link(self.peer, alias)
        for output in [self.peer, alias]:
            with self.subTest(output=output):
                result = subprocess.run(
                    [CLI, "verify", "--backend", BACKEND, "--model", self.model, "--translator", "lean",
                     "--formula", "p", "--output", output], cwd=self.root, text=True, capture_output=True,
                    env=dict(os.environ, EVROSTOS_LEAN_TRANSLATOR=str(self.peer)), timeout=10)
                self.assertEqual(result.returncode, 2)
                self.assertIn("input and output paths must differ", result.stderr)
                self.assertEqual(output.read_bytes(), original)

    def test_transport(self):
        for body, message in [("sys.exit(1)", "terminated"), ("time.sleep(5)", "timed out"),
                              ("sys.stdout.write('[')", "incomplete"),
                              ("print('x'*8192)", "byte limit"),
                              ("print('bad')", "malformed"), ("print('[1,1,1,{}]')", "incompatible"),
                              ("print('[' * 50 + ']' * 50)", "structure")]:
            with self.subTest(body=body):
                self.script("sys.stdin.readline()\n" + body)
                self.assertIn(message, self.failure())

    def test_protocol(self):
        atom = {"op": "atom", "atom": "p"}
        for nodes, roots in [
                ([atom], [0] * 3), ([atom], [0] * 5), ([atom], [False] * 4),
                ([atom], [1] * 4), ([atom], [-1] * 4), ([atom], [0.0] * 4),
                ([dict(atom, atom="q")], [0] * 4), ([dict(atom, atom="p;")], [0] * 4),
                ([dict(atom, left=0)], [0] * 4), ([atom] * 2, [0] * 4),
                ([{"op": "G", "left": 0}], [0] * 4),
                ([{"op": "G", "left": 1}, atom], [0] * 4),
                ([atom, {"op": "G", "left": 0, "right": 0}], [1] * 4),
                ([atom, {"op": "&", "left": 0}], [1] * 4),
                ([atom, {"op": "?", "left": 0}], [1] * 4),
                ([atom] * 25, [0] * 4)]:
            with self.subTest(nodes=nodes, roots=roots):
                reply = [1, 1, "evrostos-lean/1", dict(ok=True, nodes=nodes, roots=roots)]
                self.script(f"sys.stdin.readline()\nprint({json.dumps(reply)!r})")
                self.assertIn("Lean", self.failure())
        for version, sequence in [(2, 1), (1, 0), (1, 2), (1, True)]:
            reply = [version, sequence, "evrostos-lean/1", dict(ok=True, nodes=[atom], roots=[0]*4)]
            self.script(f"sys.stdin.readline()\nprint({json.dumps(reply)!r})")
            self.assertIn("invalid Lean", self.failure())
        self.script("""sys.stdin.readline()
print('{"op":"p","op":"q"}')
""")
        self.assertIn("duplicate", self.failure())

    def test_isolation(self):
        # The first process dies after one reply. The failed request must not
        # be retried. Only the next valid formula starts a fresh session.
        self.script("""for line in sys.stdin:
    version, number, tree = json.loads(line)
    with open("requests", "a") as f:
        print(os.getpid(), number, tree, file=f)
    if number == 2:
        sys.exit(1)
    print(json.dumps([1, number, "evrostos-lean/1",
          dict(ok=True, nodes=[dict(op="atom", atom=tree)], roots=[0]*4)]), flush=True)
""")
        report = self.invoke("--translator", "lean", "--bit", "b1", executable=self.peer,
                             formulas=["p", "rG", "p", "p"], expected=2)
        self.assertEqual([r["status"] for r in report["results"]], ["violated", "error", "error", "violated"])
        self.assertIn("offset", report["results"][1]["diagnostic"])
        self.assertIn("terminated", report["results"][2]["diagnostic"]["message"])
        rows = [s.split() for s in self.log.read_text().splitlines()]
        self.assertEqual([r[1] for r in rows], ["1", "2", "1"])
        self.assertEqual(rows[0][0], rows[1][0])
        self.assertNotEqual(rows[1][0], rows[2][0])
        for pid in {int(r[0]) for r in rows}:
            with self.assertRaises(ProcessLookupError):
                os.kill(pid, 0)

    @unittest.skipUnless(LEAN, "requires the compiled translator")
    def test_real(self):
        # Record launches, then replace the wrapper with the actual executable.
        self.script(f"""with open("requests", "a") as f:
    print(os.getpid(), file=f)
os.execv({str(LEAN)!r}, [{str(LEAN)!r}, *sys.argv[1:]])
""")
        for frame in [b'[2,1,"p"]', b'[1,2,"p"]', b'[1,1,["unknown","p"]]']:
            failed = subprocess.run([LEAN, "--protocol-v1"], input=frame + b"\n",
                                    capture_output=True, timeout=5)
            self.assertGreater(failed.returncode, 0)
            self.assertFalse(failed.stdout)
        single = self.invoke("--translator", "lean", executable=self.peer)
        self.assertEqual(single["value"], "0011")
        self.assertEqual(single["translator_protocol"], 1)
        self.assertEqual(single["counterexample"]["bit"], "b2")
        self.assertIn(single["counterexample"]["trace"], (self.root / "counterexamples.txt").read_text())
        batch = self.invoke("--translator", "lean", "--bit", "b3", executable=self.peer,
                            formulas=["rG p", "rG", "p"], expected=2)
        self.assertEqual([r["status"] for r in batch["results"]], ["holds", "error", "violated"])
        self.assertEqual(len(self.log.read_text().splitlines()), 2)
        self.assertEqual(batch["translator_implementation"], "evrostos-lean/1")

    @unittest.skipUnless(LEAN, "requires the compiled translator")
    def test_limits_and_recovery(self):
        # A small shared graph can exceed the backend text limit. The next
        # formula fails in the parser. Neither failure affects the final bit.
        chain = "rG p"
        for _ in range(100):
            chain = f"({chain}) => (rG p)"
        formulas = [chain, "p" * (1024 * 1024 + 1), "p"]
        reports = []
        for args in [[], ["--translator", "cpp"], ["--translator", "lean"]]:
            report = self.invoke("--bit", "b1", *args, formulas=formulas, expected=2)
            reports.append(report)
            items = report["results"]
            self.assertEqual([item["status"] for item in items], ["inconclusive", "error", "violated"])
            self.assertIn("output byte limit", items[0]["checks"][0]["message"])
            self.assertIn("input byte limit", items[1]["diagnostic"]["message"])
            self.assertNotIn("checks", items[1])
        self.assertEqual(reports[0], reports[1])

    @unittest.skipUnless(LEAN, "requires the compiled translator")
    def test_case_study(self):
        study = catalog()["train" if BACKEND == "spin" else "wbs"]
        self.model = study.model
        for translator in ["cpp", "lean"]:
            report = self.invoke("--translator", translator, formulas=study.formulas)
            companion = self.root / "counterexamples.txt"
            self.assertEqual(list(compare(study, report, companion.read_text() if companion.exists() else "")), [])
            self.assertEqual(report["translator"], translator)


if __name__ == "__main__":
    unittest.main(argv=[sys.argv[0]], verbosity=2)
