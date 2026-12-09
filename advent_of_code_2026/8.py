import math
import operator
from functools import reduce

import aocd
import numpy as np


def read_data(txt: str):
    [l1, l2, l3] = txt.splitlines()
    seed = l1.replace("Seed: ", "")
    start = int(l2.replace("Password start: ", ""))
    length = int(l3.replace("Password length: ", ""))
    return seed, start, length


raw_input_example = """Seed: abcde
Password start: 60
Password length: 8
"""


def part1(seed, start, length) -> int:
    """bruteforce method"""
    password = seed
    step = 1
    while len(password) < start + length:
        print(f"{step=}, {len(password)=}")
        if step == 1:
            password = password + password[0]
        else:
            # at step k I want str[2(k-1):k-2:-1]
            password = password + password[2 * (step - 1) : step - 2 : -1]
        step += 1
    return password[start - 1 : start + length - 1]


input_example = read_data(raw_input_example)
assert part1(*input_example) == "dceacbed", "Error: part 1 on example"

input_data = read_data(aocd.data)
p1 = part1(*input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def simplify_position(seed_length, position):
    if position <= seed_length:
        return position
    # to find n such as n(n+1)/2 >= position
    # I need n(n+1) >= 2*position and I can quick start at sqrt(2*position)
    position -= seed_length
    n = int(math.sqrt(2 * position))
    while n * (n + 1) / 2 < position:
        n += 1
    # n -= 1  # to correct because we overshot our target
    step_start = (n - 1) * n // 2 + 1
    pos_in_step = position - step_start + 1
    print(f"Letter at {position=} can be found at step {n}, at position {pos_in_step}")
    position = 2 * n - pos_in_step
    print(f"Which is the letter at {position=}")
    return simplify_position(seed_length, position)


# tests
assert simplify_position(5, 60) == 4
assert simplify_position(5, 61) == 3


def part2(seed, start, length):
    """smarter method"""
    l = len(seed)
    positions = []
    for k in range(length):
        pos = simplify_position(l, start + 100000000000000 + k)
        positions.append(pos)
    return "".join(seed[k - 1] for k in positions)


test_cases_part_2 = {
    raw_input_example: "edebcaac",
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(*read_data(test_input))
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(*input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
