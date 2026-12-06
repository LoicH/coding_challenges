import operator
from collections import defaultdict, deque
from functools import reduce

import aocd
import numpy as np


def read_data(txt: str) -> dict[set[int]]:
    cnx = defaultdict(set)
    for line in txt.splitlines():
        a, l = line.split("-")
        a = int(a)
        neighbours = [int(w) for w in l.split(",")]
        for n in neighbours:
            cnx[a].add(n)
            cnx[n].add(a)
    return cnx


raw_input_example = """7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"""

# parsing tests
example_data = read_data(raw_input_example)
assert len(example_data) == 9
assert example_data[2] == {5, 9}
assert len(example_data[6]) == 4


def compute_dists(cnx: dict) -> dict:
    # Start with corners
    todo = {c for c, l in cnx.items() if len(l) == 2}
    # distance from corners:
    dists = defaultdict(lambda: float("inf"))
    for c in todo:
        dists[c] = 0
    visited = set()
    while todo:
        c = todo.pop()
        neighbs = cnx[c]
        for n in neighbs:
            if n in visited:
                continue
            todo.add(n)
            dists[n] = min(dists[c] + 1, dists[n])
        visited.add(c)
    return dists


def part1(cnx: dict) -> int:
    # Computing the distance of every light to the corners
    # (the middle is the furthest light)
    dists = compute_dists(cnx)

    # Find the biggest distance:
    return max(dists, key=dists.get)


input_example = read_data(raw_input_example)
assert part1(input_example) == 6, "Error: part 1 on example"

input_data = read_data(aocd.data)
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def to_grid(cnx: dict, dists: dict) -> dict[int, tuple[int, int]]:
    # start with one corner that is (0, 0)
    for n, d in dists.items():
        if d == 0:
            break
    print(f"Starting with corner #{n}")
    a, b = cnx[n]
    coords = {n: (0, 0), a: (0, 1), b: (1, 0)}
    todo = deque((set(cnx[a]) | set(cnx[b])) - {n})
    visited = {n, a, b}
    while todo:
        n = todo.popleft()
        print(f"Processing #{n}...")
        neighbs = cnx[n]
        visited_neighbs = set(neighbs).intersection(visited)
        match len(visited_neighbs):
            case 0:
                raise RuntimeError(
                    f"How did we encounter light #{n} if none of its neighbours are visited??"
                )
            case 1:
                nb = visited_neighbs.pop()
                i, j = coords[nb]
                if i == 0:
                    coords[n] = (0, j + 1)
                elif j == 0:
                    coords[n] = (i + 1, j)
                else:
                    raise RuntimeError(f"Light #{n} has 1 visited neighb: {(i,j)}")
            case 2:
                a = visited_neighbs.pop()
                ia, ja = coords[a]
                b = visited_neighbs.pop()
                ib, jb = coords[b]
                coords[n] = ((ia + ib) // 2 + 1, (ja + jb) // 2 + 1)
            case _:
                raise RuntimeError(
                    f"Light #{n} has all these neighb. already seen: {visited_neighbs}"
                )
        nb_todo = set(neighbs) - visited - set(todo)
        todo.extend(nb_todo)
        visited.add(n)
    return coords


def part2(cnx, goal=2026, coord1=(47, 30), coord2=(29, 59), coord3=(56, 35)) -> str:
    dists = compute_dists(cnx)
    grid = to_grid(cnx, dists)
    print(f"{grid=}")
    c1 = grid[1][0] + grid[1][1] * 1j
    c2 = grid[2][0] + grid[2][1] * 1j
    # grid_i2, grid_j2 = grid[2]
    # grid_di = grid_i2 - grid_i1
    # grid_dj = grid_j2 - grid_j1
    print(f"1->2 in the grid: {c2-c1=}")
    true_di = coord2[0] - coord1[0]
    true_dj = coord2[1] - coord1[1]
    print(f"1->2 in the puzzle instructions: {(true_di, true_dj)=}")

    true_rot = None
    mirror = False
    for rot in (1, 1j, -1, -1j):
        if rot * (c2 - c1) == (true_di + true_dj * 1j):
            print(f"rotation {rot} works!")
            true_rot = rot
            break
    if not true_rot:
        # need to mirror
        for rot in (1, 1j, -1, -1j):
            if rot * (c2 - c1).conjugate() == (true_di + true_dj * 1j):
                print(f"rotation {rot} works with up/down mirroring!")
                true_rot = rot
                mirror = True
                break

    # Compute vector from #1 to goal
    c_goal = grid[goal][0] + grid[goal][1] * 1j
    to_goal = c_goal - c1
    if mirror:
        to_goal_corrected = to_goal.conjugate()
    to_goal_corrected = to_goal_corrected * true_rot

    real_c_goal = coord1[0] + coord1[1] * 1j + to_goal_corrected
    print(f"{real_c_goal=}")

    answer = f"{int(real_c_goal.real)},{int(real_c_goal.imag)}"
    return answer


test_cases_part_2 = {
    raw_input_example: "12,22",
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(
        read_data(test_input), goal=7, coord1=(11, 20), coord2=(10, 22), coord3=(12, 20)
    )
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
