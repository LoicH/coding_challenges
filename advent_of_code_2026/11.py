import operator
from functools import reduce

import aocd
import numpy as np


def parse_line(line: str):
    line = line[6:]  # remove "acc = "
    parts = line.split(" if ")

    op_words = parts[0].split(" ")
    match op_words[1]:
        case "+":
            f_op = int.__add__
        case "-":
            f_op = int.__sub__

    if len(parts) == 2:
        condition = parts[1].split(" ")
        if condition[1] == "<":
            f_cond = int.__lt__
        else:
            f_cond = int.__gt__
        compared = int(condition[2])
    else:
        f_cond = lambda a, b: True
        compared = None

    if op_words[0] == "acc":
        f = lambda n, n2=op_words[2], f_c=f_cond, compared=compared: (
            f_op(n, int(n2)) if f_c(n, compared) else n
        )
    else:
        f = lambda n, n2=op_words[0], f_c=f_cond, compared=compared: (
            f_op(int(n2), n) if f_c(n, compared) else n
        )
    return f


def read_data(txt: str):
    return [parse_line(l) for l in txt.splitlines()]


raw_input_example = """acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
"""


def part1(data) -> int:
    acc = 2026
    for f in data:
        acc = f(acc)
    return acc


input_example = read_data(raw_input_example)
assert part1(input_example) == 3545, "Error: part 1 on example"

input_data = read_data(aocd.data)
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def part2(inp):
    raise NotImplementedError


test_cases_part_2 = {
    raw_input_example: 40,
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(read_data(test_input))
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
