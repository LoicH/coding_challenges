import operator
from functools import reduce

import aocd
import numpy as np

DIRECTIONS = {
    "|": frozenset({-1, +1}),
    "-": frozenset({1j, -1j}),
    "F": frozenset({1, 1j}),
    "7": frozenset({1, -1j}),
    "L": frozenset({-1, +1j}),
    "J": frozenset({-1, -1j}),
}

REVERSE_DIRECTIONS = {v: k for k, v in DIRECTIONS.items()}


def read_data(txt: str) -> tuple[dict[complex, str], tuple[int, int]]:
    grid = {}
    for i, l in enumerate(txt.splitlines()):
        for j, c in enumerate(l):
            grid[i + j * 1j] = c
    return grid, (i + 1, j + 1)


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
    stack = stack + [j * 1j for j in range(1, w - 1)]  # top edge
    stack = stack + [h - 1 + j * 1j for j in range(1, w - 1)]  # bottom edge
    stack = stack + [i for i in range(1, h - 1)]  # left
    stack = stack + [i + (w - 1) * 1j for i in range(1, h - 1)]  # right
    # Add the corners
    stack = stack + [0, (w - 1) * 1j, h - 1, h - 1 + (w - 1) * 1j]
    set_stack = set(stack)

    while stack:
        trace = stack.pop()
        set_stack.remove(trace)
        print(
            f"Trying to deduce the shape of ({int(trace.real)}, {int(trace.imag)})..."
        )
        if grid[trace] == "#":
            continue
        # Find what are the neighbours of this damaged trace
        damaged_neighbours = set()
        dirs_to_damaged_neighb = set()
        shape_neighbours = set()
        for c in (1, -1, 1j, -1j):
            neighb = trace + c
            try:
                neighb_char = grid[neighb]
            except KeyError:
                continue
            if neighb_char == "#":
                continue
            elif neighb_char == ".":
                damaged_neighbours.add(neighb)
                dirs_to_damaged_neighb.add(c)
            elif -c in DIRECTIONS[neighb_char]:
                shape_neighbours.add(c)
        # Now see if we can deduce the shape of this damaged trace
        print(
            f"    {len(shape_neighbours)} neighbours pointing to here, and {len(damaged_neighbours)} free spaces."
        )
        if len(shape_neighbours) == 2:
            grid[trace] = REVERSE_DIRECTIONS[frozenset(shape_neighbours)]
        elif len(shape_neighbours) == 1 and len(damaged_neighbours) == 1:
            grid[trace] = REVERSE_DIRECTIONS[
                frozenset(shape_neighbours.union(dirs_to_damaged_neighb))
            ]
        elif not shape_neighbours and len(damaged_neighbours) == 2:
            grid[trace] = REVERSE_DIRECTIONS[frozenset(dirs_to_damaged_neighb)]
        if grid[trace] == ".":
            print(f"    Nothing new deduced.")
        else:
            print(f"    Character deduced: {grid[trace]}")
            neighbours_to_add = damaged_neighbours - set_stack
            print(f"    Adding these neighbours: {neighbours_to_add}")
            stack += list(neighbours_to_add)
            set_stack.update(neighbours_to_add)
    return grid


raw_input_example = """...#..
......
F...F.
L..7..
......
...#..
"""


def part1(data) -> int:
    return 0


def grid_to_str(grid, shape):
    s = ""
    h, w = shape
    for i in range(h):
        s = s + "".join(grid[i + j * 1j] for j in range(w)) + "\n"
    return s


example_grid, example_shape = read_data(raw_input_example)

tests_fill_grid = {
    raw_input_example: """F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ
""",
    """..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
""": """F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J
""",
}

print("Computing test cases for the grid filling part...")
for i, (test_input, expected) in enumerate(tests_fill_grid.items()):
    print(f"Test case #{i+1}...")

    grid, shape = read_data(test_input)
    filled = fill_shapes(grid, shape)
    filled_str = grid_to_str(filled, shape)
    assert filled_str == expected, f"Failed test #{i+1}"


assert part1(example_grid) == 1853455, "Error: part 1 on example"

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
