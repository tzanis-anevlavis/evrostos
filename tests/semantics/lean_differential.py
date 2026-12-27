# SPDX-License-Identifier: GPL-3.0-or-later
"""Compare four ordered LTL trees without expanding shared subformulas."""
import argparse
from collections import Counter
import json
from pathlib import Path
import statistics
import subprocess
import time

from java_differential import traces
from lean_corpus import corpus
from source_parser import parse
from reference import Lasso, evaluate_ltl, freeze
from test_semantics import fixture


def intern(dag, table):
    """Give equal subtrees the same integer across both child-first node lists."""
    ids = []

    def lookup(i):
        if type(i) is not int or not 0 <= i < len(ids):
            raise ValueError(f"invalid DAG index {i}")
        return ids[i]

    if (dag["ok"] is not True or not isinstance(dag["nodes"], list)
            or not isinstance(dag["roots"], list) or len(dag["roots"]) != 4):
        raise ValueError("expected four projections")
    for node in dag["nodes"]:
        op = node["op"]
        if op == "atom" and isinstance(node.get("atom"), str):
            fields = ("atom",)
            key = (op, node["atom"])
        elif op in ("!", "G", "F", "X", "&", "|", "->", "U", "R"):
            fields = ("left",) if op in ("!", "G", "F", "X") else ("left", "right")
            key = (op, *(lookup(node[f]) for f in fields))
        else:
            raise ValueError(f"invalid LTL node {node}")
        if set(node) != {"op", *fields}:
            raise ValueError(f"unexpected fields in {node}")
        ids.append(table.setdefault(key, len(table)))
    return tuple(lookup(i) for i in dag["roots"])


def evaluate(table, prefix, cycle):
    """Evaluate each distinct node once using the existing lasso fixed points."""
    states = prefix + cycle
    word = Lasso(len(states), len(prefix))
    values = []
    for op, *args in table:
        if op == "atom":
            values.append(tuple(args[0] in state for state in states))
        else:
            env = {str(i): values[i] for i in args}
            values.append(evaluate_ltl((op, *map(str, args)), env, word))
    return [v[0] for v in values]


def compare(cpp, lean):
    table = {}
    a, b = intern(cpp, table), intern(lean, table)
    if a == b:
        return "identical", None
    names = {node[1] for node in table if node[0] == "atom"}
    for prefix, cycle in traces(names):
        values = evaluate(table, prefix, cycle)
        for bit, (i, j) in enumerate(zip(a, b), 1):
            if values[i] != values[j]:
                return "inequivalent", dict(bit=bit, prefix=prefix, cycle=cycle,
                                            cpp=values[i], lean=values[j])
    # traces covers every single-state assignment for at most two atoms.
    # Only propositional trees are completely determined by those assignments.
    if len(names) <= 2 and all(node[0] in ("atom", "!", "&", "|", "->") for node in table):
        return "equivalent", None
    return "inconclusive", None


def run(command, data):
    start = time.perf_counter()
    result = subprocess.run(command, input=data, capture_output=True, timeout=120)
    elapsed = time.perf_counter() - start
    if result.returncode or result.stderr:
        raise RuntimeError((command, result.stderr[-1000:], result.stdout[-1000:]))
    return elapsed, result.stdout


def batch(command, data, width, count):
    elapsed, output = run(command, data)
    start = time.perf_counter()
    lines = output.splitlines()
    if len(lines) != count * width:
        raise ValueError(f"{command}: expected {count * width} lines, got {len(lines)}")
    records = [list(map(json.loads, lines[i:i + width])) for i in range(0, len(lines), width)]
    decode = time.perf_counter() - start
    totals = [round(sum(column) / 1e6, 3) for column in zip(*(r[-1] for r in records))]
    sizes = [len(r[-2]["nodes"]) for r in records]
    print(command[0], dict(wall_ms=round(elapsed * 1000, 2), per_second=round(count / elapsed),
                           phase_ms=totals, output_bytes=len(output), python_decode_ms=round(decode * 1000, 2),
                           nodes=sum(sizes), max_nodes=max(sizes)))
    return records


def protocol_checks(cpp, lean):
    """Reject malformed records and verify that sharing cannot affect comparison."""
    for bad in [b'["rG"]', b'["unknown","p"]', b'null', b'{']:
        result = subprocess.run([lean], input=bad + b"\n", capture_output=True, timeout=10)
        if result.returncode <= 0 or result.stdout or not result.stderr:
            raise AssertionError((bad, result))
    _, data = run([lean], b'["rG","p"]\n')
    dag = json.loads(data)
    for roots in [[0], [-1] * 4, [True] * 4, [len(dag["nodes"])] * 4]:
        try:
            intern(dict(dag, roots=roots), {})
        except ValueError:
            continue
        raise AssertionError(roots)
    # Check the public C++ entry point as well as the instrumented batch path.
    _, public = run([cpp, "translate"], b"rG p")
    if compare(json.loads(public), dag)[0] != "identical":
        raise AssertionError("public translation differs on rG p")


def controls(lean):
    """Inject incorrect projections after translation. Neither translator is patched."""
    _, output = run([lean], b'["rG","p"]\n["rU","p","q"]\n["&","p","q"]\n')
    always, until, conjunction = map(json.loads, output.splitlines())
    for bit in range(4):
        roots = always["roots"].copy()
        roots[bit] = roots[(bit + 1) % 4]
        kind, witness = compare(dict(always, roots=roots), always)
        if kind != "inequivalent" or witness["bit"] != bit + 1:
            raise AssertionError((bit, kind, witness))
        print("injected projection error", witness)
    # G G p and G p agree on all words. The bounded temporal check alone
    # cannot certify this, so a structural difference must remain visible.
    nodes = always["nodes"] + [dict(op="G", left=always["roots"][0])]
    roots = [len(nodes) - 1, *always["roots"][1:]]
    if compare(dict(always, nodes=nodes, roots=roots), always)[0] != "inconclusive":
        raise AssertionError("bounded agreement was treated as proof")
    # Drop the weaker suffix from the strongest implication projection.
    _, data = run([lean], b'["=>",["rG","p"],["rG","q"]]\n')
    implication = json.loads(data)
    roots = implication["roots"].copy()
    roots[0] = implication["nodes"][roots[0]]["left"]
    kind, witness = compare(dict(implication, roots=roots), implication)
    if kind != "inequivalent" or witness["bit"] != 1:
        raise AssertionError((kind, witness))
    print("missing implication suffix", witness)
    for original, expected in [(until, "inequivalent"), (conjunction, "equivalent")]:
        swapped = [dict(n, left=n["right"], right=n["left"]) if "right" in n else n
                   for n in original["nodes"]]
        kind, witness = compare(dict(original, nodes=swapped), original)
        if kind != expected:
            raise AssertionError((expected, kind, witness))
        print("swapped operands", kind, witness)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cpp", type=Path)
    parser.add_argument("lean", type=Path)
    parser.add_argument("--benchmark", type=Path, help="directory for reproducible timing inputs")
    args = parser.parse_args()
    cases = list(corpus())
    print("distinct input trees", len({ast for _, _, ast in cases}))
    print("coverage", Counter(group.split("/")[0] for group, _, _ in cases))
    for group, source, ast in cases:
        if parse(source) != ast:
            raise AssertionError((group, source, ast))
    for source in fixture("parser_cases.json")["reject"]:
        try:
            parse(source)
        except ValueError:
            continue
        raise AssertionError(source)
    protocol_checks(args.cpp, args.lean)
    controls(args.lean)
    cpp_input = "".join(s + "\n" for _, s, _ in cases).encode()
    start = time.perf_counter()
    lean_input = "".join(json.dumps(a, separators=(",", ":")) + "\n" for _, _, a in cases).encode()
    print("Python AST encoding ms", round((time.perf_counter() - start) * 1000, 2))
    if args.benchmark:
        args.benchmark.mkdir(parents=True, exist_ok=True)
        (args.benchmark / "sources.txt").write_bytes(cpp_input)
        (args.benchmark / "trees.jsonl").write_bytes(lean_input)
        for command in ([args.cpp, "batch"], [args.lean, "--timing"]):
            startup = statistics.median(run(command, b"")[0] for _ in range(11))
            print(command[0], "empty process median ms", round(startup * 1000, 3))
    cpp = batch([args.cpp, "batch"], cpp_input, 3, len(cases))
    lean = batch([args.lean, "--timing"], lean_input, 2, len(cases))
    counts = Counter()
    for (group, source, ast), (parsed, left, t), (right, u) in zip(cases, cpp, lean, strict=True):
        if freeze(parsed) != ast:
            raise AssertionError((group, source, parsed, ast))
        kind, witness = compare(left, right)
        counts[kind] += 1
        if kind != "identical":
            print(json.dumps(dict(group=group, source=source, classification=kind, witness=witness,
                                  cpp=left, lean=right)))
        if group.startswith("chain/"):
            print(group, "nodes", len(left["nodes"]), len(right["nodes"]), "translate ns", t[1], u[1])
    print(len(cases), "formulas", 4 * len(cases), "projections", counts)
    if counts["identical"] != len(cases):
        raise SystemExit("review structural discrepancies")


if __name__ == "__main__":
    main()
