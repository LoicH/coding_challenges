import operator
from collections import defaultdict
from functools import reduce

import aocd
import numpy as np

raw_input_example = """###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################
"""


def read_data(txt: str):
    return txt.split("\n\n")


def secure_robots(region: str) -> int:
    n_instructions = 0
    lines = region.splitlines()
    h, w = len(lines), len(lines[0])
    stack = [(i, j) for i in range(h) for j in range(w) if lines[i][j] == "@"]
    distances = defaultdict(lambda: np.inf)
    visited = set()
    for c in stack:
        distances[c] = 0
    while stack:
        cur_i, cur_j = stack.pop()
        visited.add((cur_i, cur_j))
        cur_dist = distances[(cur_i, cur_j)]
        if lines[cur_i][cur_j] == "S":
            n_instructions += cur_dist
            continue
        for di, dj in ((-1, 0), (0, 1), (1, 0), (0, -1)):
            if cur_i + di < 0 or cur_i + di >= h or cur_j + dj < 0 or cur_j + dj >= w:
                continue
            if lines[cur_i + di][cur_j + dj] == "#":
                continue
            neighb_dist = distances[(cur_i + di, cur_j + dj)]
            if cur_dist + 1 < neighb_dist:
                distances[(cur_i + di, cur_j + dj)] = cur_dist + 1
                stack.append((cur_i + di, cur_j + dj))
    return n_instructions


parsed_example_data = read_data(raw_input_example)
tests_secure_robots = dict(zip(parsed_example_data, [28, 36, 48]))
print("Computing test cases for securing robots...")
for i, (region, expected) in enumerate(tests_secure_robots.items()):
    print(f"Test case #{i+1}...")
    computed = secure_robots(region)
    assert computed == expected, f"Failed test #{i+1}"


def part1(regions: list[str]) -> int:
    product = 1
    for r in regions:
        n_instructions = secure_robots(r)
        product *= n_instructions
    return product


assert part1(parsed_example_data) == 48384, "Error: part 1 on example"

parsed_input_data = read_data(aocd.data)
p1 = part1(parsed_input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def part2(inp):
    return 0


test_cases_part_2 = {
    raw_input_example: 21 * 16 * 34,
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(read_data(test_input))
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(parsed_input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
