import operator
from functools import reduce

import aocd
import numpy as np


def read_data(txt: str):
    pass


raw_input_example = """[9] [*9] [/2] [1->9] [oct] [bksp]"""


def parse_ops(s: str) -> list:
    ops = []
    words = s[1:-1].split("] [")
    for w in words:
        if len(w) == 1:
            # default arg to capture value of 'w' in lambda closure:
            op = lambda n, a=int(w): a + 10 * n
        elif w.startswith("*"):
            op = lambda n, a=int(w[1:]): n * a
        elif w.startswith("/"):
            op = lambda n, a=int(w[1:]): n // a
        elif w[1:3] == "->":
            op = lambda n, a=w[0], b=w[-1]: int(str(n).replace(a, b))
        elif w == "oct":
            op = lambda n: int(oct(n)[2:])
        elif w == "bksp":
            op = lambda n: n // 10
        else:
            raise RuntimeError(f"Operation {w} unsupported")
        ops.append(op)
    return ops


def part1(data) -> int:
    seen_numbers = {0}
    numbers = [[0], [], [], []]
    # numbers[i] = all numbers reached with 'i' presses of buttons
    ops = parse_ops(data)
    for s in range(3):  # 3 steps
        for op in ops:
            for n in numbers[s]:
                next_n = op(n)
                if next_n in seen_numbers:
                    continue
                numbers[s + 1].append(next_n)
                seen_numbers.add(next_n)
    return sum(sum(l) for l in numbers)


assert part1(raw_input_example) == 4268, "Error: part 1 on example"

input_data = aocd.data
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def part2(data):
    seen_numbers = {0}
    numbers = [[0]]
    ops = parse_ops(data)
    still_discovering = True
    s = 0
    while still_discovering:
        still_discovering = False
        numbers.append([])
        for op in ops:
            for n in numbers[s]:
                next_n = op(n)
                if next_n in seen_numbers or next_n > 9999:
                    continue
                still_discovering = True
                numbers[s + 1].append(next_n)
                seen_numbers.add(next_n)
        s += 1
    return sum(sum(l) for l in numbers)


test_cases_part_2 = {
    raw_input_example: 35332647,
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(test_input)
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
