import operator
from collections import defaultdict
from functools import reduce

import aocd
import numpy as np


def add_op(op: str, known_instr: set[str]) -> set:
    if op.startswith("at"):
        return {op}
    elif len(known_instr) == 1:
        o = known_instr.pop()
        return {o} if o.startswith("at") else {o, op}
    else:
        return known_instr.union({op})


def read_data(txt: str) -> tuple[dict[str, set[str]], dict[str, set[str]]]:
    name_to_instr = defaultdict(set)
    instr_to_names = defaultdict(set)
    for l in txt.splitlines():
        orig, op = l.split(" is ", 1)

        name_to_instr[orig] = add_op(op, name_to_instr[orig])
        instr_to_names[op].add(orig)
        if "from" in op:
            reverse_op = op.replace("-", "?").replace("+", "-").replace("?", "+")
            reverse_op, dest = reverse_op.split(" from ")
            reverse_op = f"{reverse_op} from {orig}"
            name_to_instr[dest] = add_op(reverse_op, name_to_instr[dest])
            instr_to_names[reverse_op].add(dest)
    return name_to_instr, instr_to_names


raw_input_example = """A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"""


def find(
    instr: dict[str, set[str]], name_to_instr=None, goal="SHOVEL", path: set = None
) -> complex:
    ops = instr[goal]
    print(f"Searching for {goal}, {path=}")
    for op in ops:
        print(f"{op=}")
        match op[:3]:
            case "at ":
                a, b = op[3:].split(",")
                return int(a) + int(b) * 1j
            case "bet":
                a, b = op[8:].split(" and ")
                ca, cb = find(instr, goal=a), find(instr, goal=b)
                return (ca + cb) / 2
            case _:
                vect, orig = op.split(" from ")
                if path and orig in path:
                    print("Already found this name, stopping there")
                    raise RecursionError(
                        f"Already went from {orig} when searching for {goal}. {path=}"
                    )
                r, i = (int(n) for n in vect.split(","))
                if path:
                    new_path = path.union({orig})
                else:
                    new_path = {orig}
                try:
                    c_goal = find(instr, goal=orig, path=new_path)
                except RecursionError:
                    continue
                if c_goal:
                    return r + i * 1j + c_goal
                continue
    raise RecursionError(f"No more paths to search for {goal}")


def part1(instr) -> str:
    c = find(instr, goal="SHOVEL")
    return f"{int(c.real)},{int(c.imag)}"


instr, name_to_instr = read_data(raw_input_example)
assert part1(instr) == "10185,13797", "Error: part 1 on example"

puzzle_instr, puzzle_names = read_data(aocd.data)
p1 = part1(puzzle_instr)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")

# Tests
# JSD is at 10268,10997
assert find(puzzle_instr, goal="JSD") == 10268 + 10997j
# FRWJH is -132,-2 from JSD
assert find(puzzle_instr, goal="FRWJH") == -10268 + 10997j - 132 - 2j
# DBWHD is +33,-6 from FRWJH
# MN is -11,-35 from DBWHD


def part2(name_to_instr, instr_to_name) -> str:
    c = find(name_to_instr, instr_to_name, goal="X")
    return f"{int(c.real)},{int(c.imag)}"


test_cases_part_2 = {}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(read_data(test_input))
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(puzzle_instr, puzzle_names)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
