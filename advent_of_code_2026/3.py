from functools import reduce
import operator
import numpy as np
import aocd

raw_input_example = """.#..#
.....
.....
.#..#
....."""


def part1(data) -> int:
    squares = 0
    lines = data.splitlines()
    w, h = len(lines[0]), len(lines)
    for i, line in enumerate(lines):
        for j, char in enumerate(line):
            if char == ".":
                continue
            for dj, char2 in enumerate(line[j + 1 :]):
                if char2 == ".":
                    continue
                # dj = number of positions between two corners of a potential square, can be 0
                # checking if we have a left corner:
                if i + dj + 1 < h and lines[i + dj + 1][j] == "#":
                    # print("Found a bottom-left corner!")
                    if j + dj + 1 < w and lines[i + dj + 1][j + dj + 1] == "#":
                        # print("Found a bottom-right corner => new square!")
                        squares += 1
    return squares


assert part1(raw_input_example) == 1, "Error: part 1 on example"

input_data = aocd.data
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
# aocd.submit(p1, part="a")


def part2(data: str) -> int:
    squares = 0
    lines = data.splitlines()
    w, h = len(lines[0]), len(lines)
    for i, line in enumerate(lines):
        for j, char in enumerate(line):
            if char == ".":
                continue
            for k in range(i, h):
                for l in range(j + 1, w):
                    if lines[k][l] != "#":
                        continue
                    di, dj = k - i, l - j  # both always positive
                    left_i, left_j = i + dj, j - di
                    if (
                        0 <= left_i < h
                        and 0 <= left_j < w
                        and lines[left_i][left_j] == "#"
                    ):
                        # print("Found a bottom-left corner!")
                        right_i, right_j = k + dj, l - di
                        if (
                            0 <= right_i < h
                            and 0 <= right_j < w
                            and lines[right_i][right_j] == "#"
                        ):
                            # print(
                            #     f"Found a bottom-right corner => new square! (i,j,k,l) = {(i,j,k,l)}"
                            # )
                            squares += 1
    return squares


test_cases_part_2 = {
    """#...#
.....
.....
.....
#...#""": 1,
    """.#...
....#
.....
#....
...#.""": 1,
    """..#..
.....
#...#
.....
..#..""": 1,
    """....#..
.......
#......
.......
......#
.......
..#....""": 1,
    """#..#..#
.......
.......
#..#..#
.......
.......
#..#..#""": 6,
    """..#....
....#..
.#....#
...#...
#....#.
..#....
....#..""": 6,
    """#.###
.##.#
##.##
.#.#.
.##.#""": 5,
    """#######
#######
#######
#######
#######
#######
#######""": 196,
}

print("Computing test cases for part 2...")
for i, (test_input, expected) in enumerate(test_cases_part_2.items()):
    print(f"Test case #{i+1}...")
    computed = part2(test_input)
    assert computed == expected, f"Failed test #{i+1}"

print("Tests done, computing part 2 on full puzzle input...")
p2 = part2(input_data)
print(f"Result on puzzle input: {p2}")
aocd.submit(p2, part="b")
