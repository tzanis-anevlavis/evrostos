# SPDX-License-Identifier: GPL-3.0-or-later
"""Independent source grouping and reproducible translator inputs."""
import random
import re
import sys
from pathlib import Path

from cpp_integration import generated_lasso_cases, source_of
from java_differential import BINARY, UNARY, generated
from reference import freeze
from serialization_integration import nested_sources
from test_semantics import RULES, fixture

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from case_studies import catalog


def parse(source):
    """Reduce operators on a stack using the precedence in docs/semantics.md."""
    priority = {"|": 1, "&": 2, "=>": 3, "rU": 4, "rR": 4}
    operands, operators = [], []

    def reduce_top():
        op = operators.pop()
        right = operands.pop()
        operands.append((op, right) if op in UNARY else (op, operands.pop(), right))

    need_operand = True
    for token in re.findall(r"[A-Za-z][A-Za-z0-9]*|=>|[^ \t\r\n]", source):
        if need_operand and (token in UNARY or token == "("):
            operators.append(token)
        elif need_operand and token not in priority and token[0].isascii() and token[0].isalpha():
            operands.append(token)
            need_operand = False
        elif not need_operand and token == ")":
            while operators and operators[-1] != "(":
                reduce_top()
            if not operators:
                raise ValueError(source)
            operators.pop()
        elif not need_operand and token in priority:
            while operators and operators[-1] != "(" and priority.get(operators[-1], 5) >= priority[token]:
                reduce_top()
            operators.append(token)
            need_operand = True
        else:
            raise ValueError(source)
    if need_operand or "(" in operators:
        raise ValueError(source)
    while operators:
        reduce_top()
    return operands[0]


def exhaustive():
    """Partition n-1 nodes among all ordered children of the root."""
    sizes = {1: ["p", "q"]}
    for n in range(2, 6):
        sizes[n] = [(op, a) for op in UNARY for a in sizes[n - 1]]
        for k in range(1, n - 1):
            sizes[n].extend((op, a, b) for op in BINARY
                            for a in sizes[k] for b in sizes[n - 1 - k])
    return [a for level in sizes.values() for a in level]


def nested():
    """Grow a spine of 6–18 operators with short branches on either side."""
    rng = random.Random(3491216)
    formulas = {}
    while len(formulas) < 1000:
        a = rng.choice("pq")
        for _ in range(rng.randint(6, 18)):
            op = rng.choice(UNARY + BINARY)
            if op in UNARY:
                a = (op, a)
            else:
                b = (rng.choice(UNARY), rng.choice("pq"))
                a = (op, a, b) if rng.getrandbits(1) else (op, b, a)
        formulas[a] = None
    return formulas


def regressions():
    for rule in RULES.values():
        args = [("rG", p) for p in "pq"[:rule["arity"]]]
        yield (rule["operator"], *args) if args else "p"
    for ast, _ in generated_lasso_cases():
        yield freeze(ast)
    # Reuse the optional historical suite's generators without launching Java.
    for args in [(3, 100, "no_implication"), (4, 100, "compatible"), (5, 40, "boolean", 6),
                 (6, 100, "general"), (7, 100, "optimized")]:
        yield from generated(*args)
    operands = generated(8, 40, "compatible", 3)
    yield from (("=>", a, b) for a, b in zip(operands, reversed(operands)))
    a, b = ("rG", "p"), ("rG", "q")
    implication = ("=>", a, b)
    yield from [("!", implication), ("=>", implication, "q"), ("rG", ("rX", a)),
                ("rR", a, ("rX", b)), ("&", a, a), ("rU", implication, ("!", a))]
    for op in BINARY:
        yield (op, implication, implication)


def corpus():
    for file, field in [("parser_cases", "accept"), ("trace_cases", "cases")]:
        for case in fixture(file + ".json")[field]:
            yield file, case["source"].replace("\n", " "), freeze(case["ast"])
    for source in nested_sources():
        yield "serialization", source, parse(source)
    for source in ["!" * 255 + "p", " & ".join(["p"] * 256), "(" * 255 + "p" + ")" * 255]:
        yield "boundary", source, parse(source)
    studies = catalog()
    if sum(len(c.formulas) for c in studies.values()) != 200:
        raise ValueError("expected all 200 case-study pairs")
    for name, case in studies.items():
        for i, source in enumerate(case.formulas, 1):
            yield f"study/{name}/{i}", source, parse(source)
    small = exhaustive()
    if len(set(small)) != 3262 or len(small) != 3262:
        raise ValueError("incomplete exhaustive corpus")
    for group, formulas in [("regression", regressions()), ("exhaustive", small), ("nested", nested())]:
        for ast in formulas:
            yield group, source_of(ast), ast
    for depth in (1, 2, 4, 8, 16, 32, 64, 100, 128, 192, 254):
        for side in ("left", "right"):
            a, b = ("rG", "p"), ("rG", "q")
            for _ in range(depth):
                a = ("=>", a, b) if side == "left" else ("=>", b, a)
            # Omit the outer group to fit a height-256 tree within the nesting limit.
            yield f"chain/{side}/{depth}", source_of(a)[1:-1], a
