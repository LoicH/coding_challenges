import operator
from functools import reduce

import aocd
import numpy as np

DIRECTIONS = {
    "|": {-1, +1},
    "-": {1j, -1j},
    "F": {1, 1j},
    "7": {1, -1j},
    "L": {-1, +1j},
    "J": {-1, -1j},
}

def reverse_directions()

def read_data(txt: str) -> tuple[dict[complex, str], tuple[int, int]]:
    grid = {}
    for i, l in enumerate(txt.splitlines()):
        for j, c in enumerate(l):
            grid[i + j * 1j] = c
    return grid, (i, j)


def fill_shapes(grid: dict[complex, str], shape) -> dict[complex, str]:
    # Damaged traces to visit:
    h, w = shape
    # We'll build a stack, with the corners to visit first (so we will add them last)
    # Then visit the edges of the grid
    # Then the rest of the grid
    stack: list[complex] = []
    for i in range(1, h - 1):
        for j in range(1, w - 1):
            if grid[i + j * 1j] == ".":
                stack.append(i + j * 1j)

    # Add the edges on top (without the corners):
    stack = stack + [(0, j) for j in range(1, w - 1)]  # top edge
    stack = stack + [(h - 1, j) for j in range(1, w - 1)]  # bottom edge
    stack = stack + [(i, 0) for i in range(1, h - 1)]  # left
    stack = stack + [(i, w - 1) for i in range(1, h - 1)]  # right
    # Add the corners
    stack = [(0, 0), (0, w - 1), (h - 1, 0, h - 1, w - 1)]
    set_stack = set(stack)

    while stack:
        trace = stack.pop()
        # Find what are the neighbours of this damaged trace
        damaged_neighbours = set()
        shape_neighbours = set()
        for c in (1, -1, 1j, -1j):
            neighb = trace + c
            if grid[neighb] == "#":
                continue
            elif grid[neighb] == ".":
                damaged_neighbours.add(neighb)
            elif -c in DIRECTIONS[grid[neighb]]:
                shape_neighbours.add(c)
        # Now see if we can deduce the shape of this damaged trace
        if len(shape_neighbours) == 2:
            grid[trace] = REVERSE_DIRECTIONS[shape_neighbours]


raw_input_example = """..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........."""


def part1(data) -> int:
    return 0


input_example = read_data(raw_input_example)
assert part1(input_example) == 1853455, "Error: part 1 on example"

input_data = aocd.data
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def part2(inp):
    return 0


test_cases_part_2 = {
    raw_input_example: 0,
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
