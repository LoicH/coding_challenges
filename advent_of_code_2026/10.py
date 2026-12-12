from dataclasses import dataclass, field
import operator
from collections import defaultdict
from queue import PriorityQueue
from functools import reduce
from typing import Any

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
    return int(n_instructions)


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


class NoSolutionFound(Exception):
    pass


@dataclass(order=True)
class PrioritizedItem:
    priority: float
    item: Any = field(compare=False)


def bfs(
    region_lines: list[str],
    h: int,
    w: int,
    goal: tuple[complex, ...],
    start: tuple[complex, ...],
) -> int:
    todo: PriorityQueue[PrioritizedItem] = PriorityQueue()
    # prioritized items are: priority=max dist to goal, item=(steps, current position, path)
    todo.put(PrioritizedItem(priority=np.inf, item=(0, start, "")))
    history = {start}
    while todo:
        steps, cur_state, path = todo.get().item
        # print(f"{steps=}, {cur_state=}, {path=}")

        if cur_state == goal:
            print(f"Found a solution in {steps=}: {path=}")
            return steps

        for c, dest in zip((1, -1, 1j, -1j), ("D", "U", "R", "L")):
            # print(f"Going {dest}")
            # Computing the next positions of the robots
            next_state = []
            for pos in cur_state:
                dest_char = region_lines[int((pos + c).real)][int((pos + c).imag)]
                if dest_char == "#":
                    # Can't go there, stay at the same spot:
                    next_state.append(pos)
                else:
                    next_state.append(pos + c)
            next_state = tuple(next_state)

            # Are we out of the grid? (This should never happen)
            if any(
                p.real < 0 or p.real >= h or p.imag < 0 or p.imag >= w
                for p in next_state
            ):
                # print(f"Going out of the grid, stopping there.")
                continue

            # The current state can be in history
            # So let's check if moving the robots does not change anything
            # or if we arrive to an already visited state
            if next_state in history:
                continue

            history.add(next_state)
            dist = max(
                abs(shelter.real - robot.real) + abs(shelter.imag - robot.imag)
                for robot, shelter in zip(next_state, goal)
            )
            todo.put(
                PrioritizedItem(
                    priority=steps + 1 + dist,
                    item=(steps + 1, next_state, path + dest),
                )
            )

    raise NoSolutionFound


def aux_bfs(region: str):
    lines = region.splitlines()
    h, w = len(lines), len(lines[0])
    goal = tuple((i + 1j * j) for i in range(h) for j in range(w) if lines[i][j] == "S")
    start = tuple(
        (i + 1j * j) for i in range(h) for j in range(w) if lines[i][j] == "@"
    )
    return bfs(lines, h, w, goal, start)


tests_bfs = dict(zip(parsed_example_data, [21, 16, 34]))
print("Computing test cases for BFS...")
for i, (region, expected) in enumerate(tests_bfs.items()):
    print(f"Test case #{i+1}...")
    computed = aux_bfs(region)
    assert computed == expected, f"Failed test #{i+1}"


def part2(regions):
    product = 1
    for r in regions:
        n_instructions = aux_bfs(r)
        product *= n_instructions
    return product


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
