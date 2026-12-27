# SPDX-License-Identifier: GPL-3.0-or-later
"""Independent precedence-climbing oracle for rLTL source expressions."""
import re


def parse(source):
    priority = {"=>": 1, "|": 2, "&": 3, "rU": 4, "rR": 4}
    tokens = iter(re.findall(r"[A-Za-z][A-Za-z0-9]*|=>|[^ \t\r\n]", source))
    current = next(tokens, None)

    def consume():
        nonlocal current
        token, current = current, next(tokens, None)
        return token

    def expression(minimum):
        op = consume()
        if op == "(":
            left = expression(1)
            if consume() != ")":
                raise ValueError(source)
        elif op in ("!", "rX", "rF", "rG"):
            left = (op, expression(5))
        elif op and op not in priority and op[0].isascii() and op[0].isalpha():
            left = op
        else:
            raise ValueError(source)
        previous = None
        while priority.get(current, 0) >= minimum:
            op = consume()
            if previous in ("rU", "rR") and op in ("rU", "rR"):
                raise ValueError(source)
            # Only implication allows an equal-precedence operator on its right.
            right = expression(priority[op] if op == "=>" else priority[op] + 1)
            left = (op, left, right)
            previous = op
        return left

    result = expression(1)
    if current is not None:
        raise ValueError(source)
    return result
