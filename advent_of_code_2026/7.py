import operator
from collections import defaultdict
from functools import reduce

import aocd
import numpy as np
import z3


def add_op(op: str, known_instr: set[str]) -> set:
    if op.startswith("at"):
        return {op}
    elif len(known_instr) == 1:
        o = known_instr.pop()
        return {o} if o.startswith("at") else {o, op}
    else:
        return known_instr.union({op})


def read_data(txt: str) -> z3.Solver:
    s = z3.Solver()
    for l in txt.splitlines():
        orig, op = l.split(" is ", 1)
        x = z3.Complex(orig)
        match op[:3]:
            case "at ":
                a, b = op[3:].split(",")
                s.add(x == int(a) + int(b) * 1j)
            case "bet":
                a, b = op[8:].split(" and ")
                s.add(x == (z3.Complex(a) + z3.Complex(b)) / 2)
            case _:
                vect, b = op.split(" from ")
                r, i = (int(n) for n in vect.split(","))
                s.add(x == r + i * 1j + z3.Complex(b))
    return s


raw_input_example = """A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"""


def part1(s: z3.Solver, goal="SHOVEL") -> str:
    s.check()
    m = s.model()
    c = z3.Complex(goal)
    answer = f"{m.evaluate(z3.RealPart(c))},{m.evaluate(z3.ImagPart(c))}"
    return answer


example_solver = read_data(raw_input_example)
assert part1(example_solver) == "10185,13797", "Error: part 1 on example"

puzzle_solver = read_data(aocd.data)
p1 = part1(puzzle_solver, goal="SHOVEL")
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")

# Tests
assert part1(puzzle_solver, goal="JSD") == "10268,10997"

p2 = part1(puzzle_solver, goal="X")
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
