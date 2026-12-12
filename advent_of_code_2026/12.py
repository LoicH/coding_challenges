import operator
from collections import defaultdict
from functools import cache, reduce

import aocd
import numpy as np


def parse_data(txt: str):
    rooms_txt = txt.split(3 * "\n")
    rooms = {}
    for r_txt in rooms_txt:
        room_name = r_txt[6]
        maps = r_txt.split(2 * "\n")
        rec_map = maps[1]
        mundane_map = maps[2]
        rooms[room_name] = (rec_map, mundane_map)
    return rooms


raw_input_example = """Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room "t":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room "9":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room "2":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##
"""


def compute_mundane(txt_map: str):
    paths_lengths = {}
    lines = txt_map.split()
    h, w = len(lines), len(lines[0])
    traversables = {
        i + 1j * j for i in range(h) for j in range(w) if lines[i][j] == "."
    }
    border_nodes = {
        c for c in traversables if c.real in (0, h - 1) or c.imag in (0, w - 1)
    }
    while border_nodes:
        start = border_nodes.pop()
        dists = defaultdict(lambda: np.inf)
        dists[start] = 0
        stack = {start}
        visited = set()
        while stack:
            cur = stack.pop()
            cur_dist = dists[cur]
            for dir in (-1, 1, 1j, -1j):
                if cur + dir not in traversables or cur + dir in visited:
                    continue
                dists[cur + dir] = min(cur_dist + 1, dists[cur + dir])
                stack.add(cur + dir)
            visited.add(cur)

        for ex in border_nodes:
            if dists[ex] != np.inf:
                if start not in paths_lengths:
                    paths_lengths[start] = {}
                paths_lengths[start][ex] = dists[ex]
                if ex not in paths_lengths:
                    paths_lengths[ex] = {}
                paths_lengths[ex][start] = dists[ex]
    return paths_lengths


input_example = parse_data(raw_input_example)
tests_mundane = {
    "T": {
        2j: {2: 8, 4 + 2j: 6, 2 + 4j: 4},
        2: {2j: 8, 2 + 4j: 6, 4 + 2j: 4},
        4 + 2j: {2: 4, 2j: 6, 2 + 4j: 4},
        2 + 4j: {2: 6, 2j: 4, 4 + 2j: 4},
    },
    "t": {
        2j: {2 + 4j: 4},
        2 + 4j: {2j: 4},
        2: {4 + 2j: 4},
        4 + 2j: {2: 4},
    },
}

print(compute_mundane(input_example["T"][1]))
print("Computing test cases for mundane...")
for i, (room_name, expected) in enumerate(tests_mundane.items()):
    print(f"Test case #{i+1}...")
    computed = compute_mundane(input_example[room_name][1])
    assert computed == expected, f"Failed test #{i+1}"


@cache
def compute_paths(
    rooms, room_name, recursive_level
) -> dict[tuple[int, int], dict[tuple[int, int]], int]:
    """returns a mapping of coordinates to the other exits they can reach, with the min. nb of steps"""
    paths_lengths = {}
    if recursive_level == 0:
        pass


def part1(data) -> int:
    raise NotImplementedError


assert part1(input_example) == 0, "Error: part 1 on example"

input_data = aocd.data
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def part2(inp):
    raise NotImplementedError


test_cases_part_2 = {
    raw_input_example: 0,
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(parse_data(test_input))
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
