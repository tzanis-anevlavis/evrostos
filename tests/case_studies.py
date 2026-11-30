# SPDX-License-Identifier: GPL-3.0-or-later
"""Replay the tracked rLTL case studies with the public verification CLI."""
import argparse
from dataclasses import dataclass
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
STUDIES = ROOT / "case_studies"
TRUE_BIT = {"0001": "b4", "0011": "b3", "0111": "b2", "1111": "b1"}
FALSE_BIT = {"0000": "b4", "0001": "b3", "0011": "b2", "0111": "b1"}


@dataclass(frozen=True)
class Case:
    model: Path
    formulas: list[str]
    expected: list[str]
    backend: str


def load_case(manifest, *, model=None, report=None, expected=None):
    """Read the academic input format. Only the formula list goes to the CLI."""
    lines = [line.strip() for line in manifest.read_text(encoding="utf-8").splitlines()]
    backend = lines[lines.index("Model checker:") + 1].lower()
    model = model or ROOT / lines[lines.index("Model name:") + 1]
    start = lines.index("rLTLspecs:") + 1
    count = int(lines[start])
    formulas = [line for line in lines[start + 1:lines.index("flags:")] if line]
    if len(formulas) != count or count < 1:
        raise ValueError(f"{manifest}: expected {count} formulas, found {len(formulas)}")
    if {"spin": ".pml", "nusmv": ".smv"}.get(backend) != model.suffix or not model.is_file():
        raise ValueError(f"{manifest}: invalid {backend} model {model}")

    if report is not None:
        # Associate each verdict with its own numbered formula. A shifted or
        # missing report entry would otherwise compare unrelated properties.
        source = report.read_text(encoding="utf-8")
        reported_model = re.search(r"^Model name: (.+)$", source, re.MULTILINE)
        if reported_model is not None and Path(reported_model[1]).name != model.name:
            raise ValueError(f"{report}: model differs from {model}")
        sections = re.split(r"^Original rLTL Formula No\s*(\d+):[ \t]*\n",
                            source, flags=re.MULTILINE)
        if len(sections) != 1 + 2 * count:
            raise ValueError(f"{report}: expected {count} numbered entries")
        archived = []
        for i, formula in enumerate(formulas, 1):
            number, body = sections[2 * i - 1:2 * i + 1]
            if int(number) != i or body.partition("\n")[0].strip() != formula:
                raise ValueError(f"{report}: formula {i} differs from {manifest}")
            values = re.findall(r"\btruth value (0000|0001|0011|0111|1111)\.", body)
            if len(values) != 1:
                raise ValueError(f"{report}: expected one verdict for formula {i}")
            archived.append(values[0])
        if expected is not None and expected != archived:
            raise ValueError(f"{report}: values differ from the historical fixture")
        expected = archived
    if expected is None or len(expected) != count:
        raise ValueError(f"{manifest}: missing expected values")
    return Case(model, formulas, expected, backend)


def catalog():
    cases = {}
    historical = Path(__file__).with_name("semantics") / "historical_cases.json"
    for item in json.loads(historical.read_text(encoding="utf-8"))["cases"]:
        cases[item["id"]] = load_case(ROOT / item["input"], model=ROOT / item["replay_model"],
                                      report=ROOT / item["report"], expected=item["expected"])

    # The instructional examples have no archived reports. These regression
    # expectations come from exhaustive checks of the supplied models.
    examples = STUDIES / "instructional_example"
    cases["train"] = load_case(examples / "inputfileSPIN.txt", expected=["1111", "0000"])
    cases["pci"] = load_case(examples / "inputfileNuSMV.txt", expected=["0011"])

    for year, problems in ((16, range(101, 106)), (17, (101, 102)), (19, (101,))):
        directory = STUDIES / "RERS" / f"rers{year}"
        for problem in problems:
            filename = f"problem{problem}.txt"
            study = load_case(directory / filename, report=directory / f"evrostos-report-{filename}")
            if study.model != directory / f"problem{problem}.pml":
                raise ValueError(f"{directory / filename}: unexpected RERS model")
            cases[f"rers{year}-{problem}"] = study
    return cases


def compare(case, report, companion):
    """Yield discrepancies by formula, including diagnostics for unsettled bits."""
    results = report["results"]
    if report["backend"] != case.backend or Path(report["model"]).resolve() != case.model.resolve():
        yield "unexpected model or backend"
    if len(results) != len(case.formulas):
        yield f"expected {len(case.formulas)} results, received {len(results)}"

    for index, (formula, expected, result) in enumerate(zip(case.formulas, case.expected, results), 1):
        if result["index"] != index or result["formula"] != formula:
            yield f"#{index}: unexpected formula or index"
            continue
        if result["status"] != "exact":
            if result["status"] == "inconclusive" and expected not in result["possible_values"]:
                yield f"#{index}: evidence excludes expected value {expected}"
            reasons = [f"{c['bit']} ({c['stage']}): {c['message']}" for c in result.get("checks", [])
                       if c["outcome"] in ("inconclusive", "execution_error")]
            yield f"#{index}: {result['status']} {result.get('possible_values', '')}; " + (
                ", ".join(reasons) or str(result.get("diagnostic", "")))
            continue
        if result["value"] != expected:
            yield f"#{index}: expected {expected}, received {result['value']}"
            continue
        checks = {(check["bit"], check["outcome"]) for check in result["checks"]}
        if expected in TRUE_BIT and (TRUE_BIT[expected], "holds") not in checks:
            yield f"#{index}: missing proof for {TRUE_BIT[expected]}"
        witness = result.get("counterexample")
        if expected == "1111":
            if witness is not None:
                yield f"#{index}: unexpected counterexample for 1111"
            continue
        bit = FALSE_BIT[expected]
        if witness is None or witness["bit"] != bit or not witness["trace"]:
            yield f"#{index}: missing counterexample for {bit}"
            continue
        if (bit, "violated") not in checks:
            yield f"#{index}: missing violated check for {bit}"

    # Match the complete companion, including order and traces retained for
    # inconclusive results. A truncated JSON trace can still match a prefix.
    sections = []
    for result in results:
        witness = result.get("counterexample")
        if witness is not None:
            sections.append(f"Formula {result['index']}: {result['formula']}\n"
                            f"Violated bit: {witness['bit']}\n\n{witness['trace']}")
    expected_text = "Evrostos counterexamples\n" + "\n\n".join(sections) if sections else ""
    if companion != expected_text:
        yield "counterexamples.txt differs from the numbered traces in the report"


def run_case(cli, name, case, directory, timeout):
    directory.mkdir()
    inputs = directory / "formulas.json"
    inputs.write_text(json.dumps(case.formulas), encoding="utf-8")
    run = subprocess.run([cli, "verify", "--backend", case.backend, "--model", case.model,
                          "--formula-list", inputs, "--timeout-s", str(timeout)], cwd=directory,
                         capture_output=True, text=True)
    path = directory / "report.json"
    if not path.is_file():
        raise ValueError(f"CLI exited {run.returncode} without a report: {run.stderr}")
    report = json.loads(path.read_text(encoding="utf-8"))
    traces = directory / "counterexamples.txt"
    issues = list(compare(case, report, traces.read_text(encoding="utf-8") if traces.exists() else ""))
    if run.returncode != 0 or report["status"] != "exact":
        issues.append(f"batch status {report['status']}, CLI exit {run.returncode}")
    for issue in issues:
        print(f"{name}: {issue}", flush=True)
    if not issues:
        print(f"{name}: matched {len(case.formulas)} of {len(case.formulas)} formulas", flush=True)
    return not issues


def main():
    cases = catalog()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cli", type=Path)
    parser.add_argument("--case", choices=cases, action="append", help="repeat to select studies (default: all)")
    parser.add_argument("--timeout-s", type=int, default=300, help="seconds per LTL bit")
    parser.add_argument("--output-dir", type=Path, help="retain reports in a new run directory here")
    args = parser.parse_args()
    if not 1 <= args.timeout_s <= 86400:
        parser.error("--timeout-s must be between 1 and 86400")
    with tempfile.TemporaryDirectory() as temporary:
        directory = Path(temporary)
        if args.output_dir is not None:
            args.output_dir.mkdir(parents=True, exist_ok=True)
            directory = Path(tempfile.mkdtemp(prefix="run-", dir=args.output_dir.resolve()))
            print(f"Reports: {directory}", flush=True)
        passed = True
        for name in dict.fromkeys(args.case or cases):
            try:
                if not run_case(args.cli.resolve(), name, cases[name], directory / name, args.timeout_s):
                    passed = False
            except (OSError, ValueError, KeyError, TypeError) as error:
                print(f"{name}: {error}", file=sys.stderr, flush=True)
                passed = False
        return 0 if passed else 1


if __name__ == "__main__":
    sys.exit(main())
