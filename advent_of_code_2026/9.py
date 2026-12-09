import operator
from functools import reduce

import aocd
import numpy as np

DIRECTIONS: dict[str, frozenset[complex]] = {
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
        # print(
        #     f"Trying to deduce the shape of ({int(trace.real)}, {int(trace.imag)})..."
        # )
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
        # print(
        #     f"    {len(shape_neighbours)} neighbours pointing to here, and {len(damaged_neighbours)} free spaces."
        # )
        if len(shape_neighbours) == 2:
            grid[trace] = REVERSE_DIRECTIONS[frozenset(shape_neighbours)]
        elif len(shape_neighbours) == 1 and len(damaged_neighbours) == 1:
            grid[trace] = REVERSE_DIRECTIONS[
                frozenset(shape_neighbours.union(dirs_to_damaged_neighb))
            ]
        elif not shape_neighbours and len(damaged_neighbours) == 2:
            grid[trace] = REVERSE_DIRECTIONS[frozenset(dirs_to_damaged_neighb)]
        if grid[trace] == ".":
            # print(f"    Nothing new deduced.")
            pass
        else:
            # print(f"    Character deduced: {grid[trace]}")
            neighbours_to_add = damaged_neighbours - set_stack
            # print(f"    Adding these neighbours: {neighbours_to_add}")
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


def grid_to_str(grid, shape=None):
    s = ""
    if not shape:
        h = int(max(c.real for c in grid.keys())) + 1
        w = int(max(c.imag for c in grid.keys())) + 1
    else:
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


def printing_cost(grid) -> int:
    shape_cost = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13, "#": 0, ".": 0}
    cost = 0
    for c, char in grid.items():
        pos_factor = 1 + c.real + 1000 * c.imag
        cost += shape_cost[char] * pos_factor
    return int(cost)


tests_printing_cost = {"""F7F-7F7F-7
|||FJ||L7|
||||FJL-J|
|LJLJF---J
L--7#L---7
F--JF-7F7|
|F7#L7||||
|||F7|LJLJ
|||||L---7
LJLJL----J
""": 2663193}

print("Computing test cases for the printing cost part...")
for i, (test_input, expected) in enumerate(tests_printing_cost.items()):
    print(f"Test case #{i+1}...")
    grid, shape = read_data(test_input)
    computed = printing_cost(grid)
    assert computed == expected, f"Failed test #{i+1}"


def part1(grid, shape) -> int:
    filled = fill_shapes(grid, shape)
    return printing_cost(filled)


tests_part_1 = {
    """...
.#.
...""": 50104,
    """..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........""": 1853455,
}

print("Computing test cases for part 1...")
for i, (test_input, expected) in enumerate(tests_part_1.items()):
    print(f"Test case #{i+1}...")
    computed = part1(*read_data(test_input))
    assert computed == expected, f"Failed test #{i+1}"

input_data = read_data(aocd.data)
p1 = part1(*input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


# def only_one_loop(grid: dict[complex, str]) -> bool:
#     loops = {k: i for i, (k, v) in enumerate(grid.items()) if v in DIRECTIONS}
#     stack = list(loops.keys())
#     seen = set()
#     while stack:
#         trace = stack.pop()
#         for dir in DIRECTIONS[grid[trace]]:
#             neighb = trace + dir
#             if grid[neighb] in DIRECTIONS:
#                 # merge these two loops

#     return True


def valid_shape(grid, c: complex, shape) -> bool:
    raise NotImplementedError


def compute_loops(grid):
    raise NotImplementedError


def merge_loops(grid, c: complex, shape, existing_loops: dict) -> dict:
    raise NotImplementedError


class MultipleLoopsException(Exception):
    pass


class FailedBacktracking(Exception):
    pass


def is_a_solution(grid) -> bool:
    n_obstructions = sum(1 for v in grid.values() if v == "#")
    if any(v == "." for v in grid.values()):
        return False
    for k, v in grid.items():
        if v != "#":
            break
    loop = {k}
    neighbours = {k + d for d in DIRECTIONS[grid[k]]}
    while not neighbours <= loop:
        k = list(neighbours - loop)[0]
        loop.add(k)
        try:
            neighbours = {k + d for d in DIRECTIONS[grid[k]]}
        except KeyError:
            return False

    # one single loop?
    return len(loop) + n_obstructions == len(grid)


assert is_a_solution(read_data("""F-7
L-J""")[0])

assert not is_a_solution(read_data("""---
F-7
L-J""")[0])


def examine_loop(grid, start: complex) -> tuple[bool, int]:
    loop: set[complex] = set()
    stack = [start]
    while stack:
        cur = stack.pop()
        if cur in loop:
            continue
        loop.add(cur)
        neighb = [cur + d for d in DIRECTIONS[grid[cur]] if grid[cur + d] in DIRECTIONS]
        stack += neighb

    return (len(neighb) == 2, len(loop))


assert (
    examine_loop(
        read_data("""F-7
L-J""")[0],
        1 + 0j,
    )
    == (True, 6)
)

assert (
    examine_loop(
        read_data("""F-7
L.J""")[0],
        1 + 0j,
    )
    == (False, 5)
)


def is_valid(grid: dict[complex, str], t: complex) -> bool:
    # Check that the other neighbours are not shapes that point to a closed path
    # For instance "-|" where 't' is the |
    trace_dirs = DIRECTIONS[grid[t]]
    for delta in (1, -1, 1j, -1j):
        # Does the trace connect to outside the grid?
        if t + delta not in grid:
            if delta in trace_dirs:
                return False
            continue

        neighb_shape = grid[t + delta]
        if neighb_shape == ".":
            continue
        # Does the trace connects to an obstruction?
        if neighb_shape == "#":
            if delta in trace_dirs:
                return False
            continue

        # Is there an incompatible neighbour?
        neighb_dirs = DIRECTIONS[neighb_shape]
        # it's all good if trace and neighb ignore each other OR if they connect
        # if one connect to the other, but not the other way around, not valid
        t_points_to_neighb = delta in trace_dirs
        neighb_points_to_t = t in {t + delta + d for d in neighb_dirs}
        if (neighb_points_to_t and not t_points_to_neighb) or (
            not neighb_points_to_t and t_points_to_neighb
        ):
            return False

    # Check that the new trace does not close an unfinished loop
    # Does this new trace close a loop?
    closed, loop_length = examine_loop(grid, t)
    n_obstructions = sum(1 for v in grid.values() if v == "#")
    return not closed or loop_length + n_obstructions == len(grid)


tests_is_valid = {
    (
        """F-7
L-.""",
        1 + 1j,
    ): True,
    (
        """F-7
L7.""",
        1 + 1j,
    ): False,
}


print("Computing test cases for is_valid...")
for i, ((raw_grid, t), expected) in enumerate(tests_is_valid.items()):
    print(f"Test case #{i+1}...")
    grid, _ = read_data(raw_grid)
    computed = is_valid(grid, t)
    assert computed == expected, f"Failed test #{i+1}"


def backtrack(grid: dict[complex, str]):  # maybe stack of damaged traces?
    print(grid_to_str(grid))
    if is_a_solution(grid):
        return grid

    # loops = compute_loops(grid)
    for t, v in grid.items():
        if v == ".":
            break
    valid_shapes = False
    for shape in DIRECTIONS.keys():
        new_grid = grid | {t: shape}
        if not is_valid(new_grid, t):
            continue
        try:
            result = backtrack(new_grid)
            return result
        except FailedBacktracking:
            continue
    raise FailedBacktracking


tests_backtrack = {
    """...
.#.
...""": """F-7
|#|
L-J
""",
    """F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ""": """F-7#F7
L7|FJ|
FJLJFJ
L7F7L7
FJ|L7|
L-J#LJ
""",
    """F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J""": """F7F-7F7F-7
|||FJ||L7|
||||FJL-J|
|LJLJF---J
L--7#L---7
F--JF-7F7|
|F7#L7||||
|||F7|LJLJ
|||||L---7
LJLJL----J
""",
}

print("Computing test cases for backtracking...")
for i, (test_input, expected) in enumerate(tests_backtrack.items()):
    print(f"Test case #{i+1}...")
    grid, _ = read_data(test_input)
    back_grid = backtrack(grid)
    computed = grid_to_str(back_grid)
    assert computed == expected, f"Failed test #{i+1}"


def part2(grid, shape) -> int:
    filled = fill_shapes(grid, shape)
    finished = backtrack(filled)
    return printing_cost(finished)


test_cases_part_2 = {
    """F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ""": 662985,
    """..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........""": 2663193,
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    grid, shape = read_data(test_input)
    computed = part2(grid, shape)
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(*input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
