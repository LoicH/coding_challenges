import operator
from collections import defaultdict, namedtuple
from functools import cache, reduce

import aocd
import numpy as np
from typing import NamedTuple, Type


class hashabledict(dict):
    def __key(self):
        return tuple((k, self[k]) for k in sorted(self))

    def __hash__(self):
        return hash(self.__key())

    def __eq__(self, other):
        return self.__key() == other.__key()


class Room(NamedTuple):
    name: str
    recursive: hashabledict  # dict of str: list of positions (i,j) of this subroom in the parent room
    mundane: str


type Layout = hashabledict  # dict of str: Room


def parse_data(txt: str) -> Layout:
    rooms_txt = txt.split(3 * "\n")
    rooms = {}
    for r_txt in rooms_txt:
        room_name = r_txt[6]
        maps = r_txt.split(2 * "\n")
        rec_map = maps[1]
        rec_rooms = defaultdict(set)
        for i, line in enumerate(rec_map.splitlines()):
            for j, c in enumerate(line):
                rec_rooms[c].add((i, j))
        hashable_rec_rooms = hashabledict(
            {c: frozenset(s) for c, s in rec_rooms.items()}
        )
        mundane_map = maps[2]
        rooms[room_name] = Room(room_name, hashable_rec_rooms, mundane_map)
    return hashabledict(rooms)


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

# print(compute_mundane(input_example["T"][1]))
# print("Computing test cases for mundane...")
# for i, (room_name, expected) in enumerate(tests_mundane.items()):
#     print(f"Test case #{i+1}...")
#     computed = compute_mundane(input_example[room_name][1])
#     assert computed == expected, f"Failed test #{i+1}"

type Node = complex
type Graph = dict[Node, dict[Node, int]]


def compute_paths(graph: Graph, start_nodes: set[Node]) -> Graph:
    """returns a mapping of coordinates to the other exits they can reach, with the min. nb of steps"""
    paths_lengths = {}
    nodes = {s for s in start_nodes}
    while nodes:
        start = nodes.pop()
        dists = defaultdict(lambda: np.inf)
        dists[start] = 0
        stack = {start}
        visited = set()
        while stack:
            cur = stack.pop()
            cur_dist = dists[cur]
            visited.add(cur)
            if cur not in graph:
                # can happen because a subroom will add paths to a supposed entrance to neighbouring rooms
                continue
            for neighb in graph[cur]:
                if (
                    neighb not in visited
                    and cur_dist + graph[cur][neighb] < dists[neighb]
                ):
                    dists[neighb] = cur_dist + graph[cur][neighb]
                    stack.add(neighb)
        for ex in nodes:
            if dists[ex] != np.inf:
                if start not in paths_lengths:
                    paths_lengths[start] = {}
                paths_lengths[start][ex] = dists[ex]
                if ex not in paths_lengths:
                    paths_lengths[ex] = {}
                paths_lengths[ex][start] = dists[ex]
    return paths_lengths


def add_paths(g: Graph, subroom_paths: Graph, shift: complex) -> Graph:
    for start, neighbs in subroom_paths.items():
        shifted_start = start + shift
        shifted_neighbs = {n + shift: v for n, v in neighbs.items()}
        if shifted_start not in g:
            g[shifted_start] = shifted_neighbs
        else:
            g[shifted_start] = g[shifted_start] | shifted_neighbs
    return g


def border_paths(g: Graph, w: int) -> tuple[Graph, Graph, Graph, Graph]:
    subroom_entrances = g.keys()
    # paths to the left
    left_entrances = [c for c in subroom_entrances if c.imag == 0]
    left_paths = {l: {l - 1j: 1} for l in left_entrances}
    # paths to the right
    right_entrances = [c for c in subroom_entrances if c.imag == w - 1]
    right_paths = {r: {r + 1j: 1} for r in right_entrances}

    # paths up
    up_entrances = [c for c in subroom_entrances if c.real == 0]
    up_paths = {l: {l - 1: 1} for l in up_entrances}
    # paths down
    down_entrances = [c for c in subroom_entrances if c.real == w - 1]
    down_paths = {r: {r + 1: 1} for r in down_entrances}
    return left_paths, right_paths, up_paths, down_paths


@cache
def room_paths(rooms: Layout, room_name, rec_level) -> Graph:
    if rec_level == 0:
        room = rooms[room_name].mundane
        lines = room.splitlines()
        h, w = len(lines), len(lines[0])
        traversables = {
            i + 1j * j for i in range(h) for j in range(w) if lines[i][j] == "."
        }
        start_nodes = {
            c for c in traversables if c.real in (0, h - 1) or c.imag in (0, w - 1)
        }
        graph: Graph = {}
        for cur in traversables:
            graph[cur] = {}
            for dir in (-1, 1, 1j, -1j):
                if cur + dir not in traversables:
                    continue
                graph[cur][cur + dir] = 1
        return compute_paths(graph, start_nodes)
    else:
        inside_paths: Graph = {}
        width = len(rooms[room_name].mundane.splitlines())
        for subroom_name, positions in rooms[room_name].recursive.items():
            # Add subrooms paths
            subroom_paths = room_paths(rooms, subroom_name, rec_level - 1)
            # Add paths to neighbouring subrooms
            left_paths, right_paths, up_paths, down_paths = border_paths(
                subroom_paths, width**rec_level
            )

            for i, j in positions:
                shift = (width**rec_level) * i + (width**rec_level) * j * 1j
                inside_paths = add_paths(inside_paths, subroom_paths, shift)
                if j != 0:
                    inside_paths = add_paths(inside_paths, left_paths, shift)
                if j != width - 1:
                    inside_paths = add_paths(inside_paths, right_paths, shift)
                if i != 0:
                    inside_paths = add_paths(inside_paths, up_paths, shift)
                if i != width - 1:
                    inside_paths = add_paths(inside_paths, down_paths, shift)
        border_nodes = {
            n
            for n in inside_paths
            if n.real in (0, width ** (rec_level + 1) - 1)
            or n.imag in (0, width ** (rec_level + 1) - 1)
        }
        simplified_paths = compute_paths(inside_paths, border_nodes)
        return simplified_paths


print(room_paths(rooms=input_example, room_name="T", rec_level=0))
print(room_paths(rooms=input_example, room_name="T", rec_level=1))
print(room_paths(rooms=input_example, room_name="2", rec_level=1))
print(room_paths(rooms=input_example, room_name="9", rec_level=1))
print(room_paths(rooms=input_example, room_name="T", rec_level=2))


def part1(room_layout) -> int:
    paths = room_paths(rooms=room_layout, room_name="T", rec_level=9)
    rec_level = 9
    width = len(room_layout["T"].mundane.splitlines()) ** (rec_level + 1)
    # Search for a path from the left side to the right side
    for start, neighbours in paths.items():
        if start.imag != 0:
            continue
        for nb, steps in neighbours.items():
            if nb.imag == width - 1:
                return steps
    return -1


assert part1(input_example) == 19472200, "Error: part 1 on example"

input_data = parse_data(aocd.data)
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")


def part2(inp):
    print("No part 2 today!")
