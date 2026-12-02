from functools import reduce
import itertools
import operator
import numpy as np
import aocd


def compute_distances(waypoints: str):
    distances = {}  # double hashmap to store distances from one waypoint to another
    for i, start in enumerate(waypoints):
        next = (
            waypoints[i + 1 :] + waypoints[: i + 1]
        )  # "oygbvr" for instance, for the 1st iteration
        cur_dists = {}
        for j, end in enumerate(next):
            cur_dists[end] = j + 1
        distances[start] = cur_dists
    return distances


WAYPOINTS = "roygbv"


def part1(data) -> int:
    current = WAYPOINTS[0]
    dist_traveled = 0
    distances = compute_distances(WAYPOINTS)
    for a in data:
        dist_traveled += distances[current][a]
        current = a
    return dist_traveled


assert part1("roygbv") == 11, "Error: part 1 on example 1"
assert part1("vbgyor") == 30, "Error: part 1 on example 2"
assert part1("vvvvvv") == 35, "Error: part 1 on example 3"

input_data = aocd.data
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
# aocd.submit(p1, part="a")

from collections import Counter

def furthest(start, destinations, distances):
    dists = sorted([(distances[start][dest], dest) for dest in destinations])
    return dists[-1][1]

def part2(data: str) -> int:
    counts = Counter(data)
    # Warning: there are no "b" in the input data
    current = WAYPOINTS[0]
    dist_traveled = 0
    distances = compute_distances(WAYPOINTS)
    for i in range(len(counts)):
        # find the furthest waypoints from current
        next_point = furthest(current, list(counts), distances)
        dist_traveled += distances[current][next_point] # to the next point
        dist_traveled += len(WAYPOINTS) * (counts[next_point] - 1) # cycling to the same point
        counts.pop(next_point)
        current = next_point
    return dist_traveled


test_cases_part_2 = {"vrvbvg": 33, "groovyyoyo": 55, "roygbvroygbvroygbv": 103}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(test_input)
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
