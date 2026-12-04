from functools import reduce
import itertools
import operator
import numpy as np
import aocd
import math

raw_input_example = """rgbrgbrgbr"""


# TODO: add upper limit if we want to limit search
def shortest_cycle_length(s: str) -> int:
    for l in range(1, len(s)):
        base = s[0:l]
        k = 1
        while k < len(s) / l and base.find(s[k * l : (k + 1) * l]) == 0:
            k += 1
        # Ex for "rgb",
        if k >= len(s) / l:
            return l
    return len(s)


# Tests :
assert shortest_cycle_length("r") == 1
assert shortest_cycle_length("rr") == 1
assert shortest_cycle_length(10 * "r") == 1
assert shortest_cycle_length("rgb") == 3
assert shortest_cycle_length(10 * "rgb") == 3
assert shortest_cycle_length("rgbr") == 3
assert shortest_cycle_length("rgbrg") == 3
assert shortest_cycle_length(10 * "rgb" + "v") == 31
assert shortest_cycle_length("bogrrgrr") == 8


def fill(s: str, blanks: list, filling: tuple[str, ...]) -> str:
    if len(blanks) != len(filling):
        raise RuntimeError("You should have as many blanks as letters to fill.")
    filled = s[: blanks[0]]
    for j, (c, i) in enumerate(zip(filling, blanks)):
        filled = filled + c
        if j == len(blanks) - 1 and i < len(s) - 1:
            filled = filled + s[i + 1 :]
        elif j < len(blanks) - 1:
            filled = filled + s[i + 1 : blanks[j + 1]]
    return filled


assert fill("rgb?", [3], ("r",)) == "rgbr"
assert fill("o??v???y", [1, 2, 4, 5, 6], tuple(5 * ["o"])) == "ooovoooy"


def cost(s: str) -> int:
    letters = {c for c in s if c != "?"}
    if len(letters) <= 1:
        return 1
    blank_idx = [i for (i, c) in enumerate(s) if c == "?"]
    if not blank_idx:
        return shortest_cycle_length(s)

    combs = list(itertools.product(letters, repeat=len(blank_idx)))
    min_cost = None
    min_fill = None
    for i, comb in enumerate(combs):
        filled = fill(s, blank_idx, comb)
        cycle_length = shortest_cycle_length(filled)
        if min_cost is None or cycle_length < min_cost:
            min_cost = cycle_length
            min_fill = filled
    if not min_cost:
        raise RuntimeError("min_cost should not be None")
    # print(s, min_fill, min_cost)
    return min_cost


assert cost("???") == 1
assert cost("r???") == 1
assert cost("r???r") == 1
assert cost("rgbr") == 3
assert cost("rgb?") == 3
# Examples from Advent Of Code:
assert cost("rgbrgbrgbr") == 3
assert cost("?rv") == 2
assert cost("o??v???y") == 5
assert cost("??bg?v??") == 4
assert cost("??b?????") == 1  # "bvbg..."
assert cost("???") == 1
assert cost("r?y??o?g????") == 4


def part1(data: str) -> int:
    return sum(cost(l) for l in data.splitlines())


assert part1(raw_input_example) == 3, "Error: part 1 on example"

input_data = aocd.data
p1 = part1(input_data)
print(f"Result on puzzle input: {p1}")
aocd.submit(p1, part="a")
# 7624: too low
# exit()


def check_cycle(s: str, l: int) -> bool:
    for k in range(l):  # testing letters with idx multiple of l, plus k
        seen_letter = None
        for n in range(math.ceil((len(s) - k) / l)):
            c = s[n * l + k]
            if c == "?":
                continue
            elif seen_letter is None:
                seen_letter = c
            elif seen_letter != c:
                return False
    return True


assert check_cycle("r?y?y?r?", 3)


def cost2(s: str) -> int:
    letters = {c for c in s if c != "?"}
    min_length = len(letters)
    if min_length <= 1:
        return 1
    for l in range(min_length, len(s)):
        if check_cycle(s, l):
            break
    return l


assert cost2("???") == 1
assert cost2("r???") == 1
assert cost2("r???r") == 1
assert cost2("rgbr") == 3
assert cost2("rgb?") == 3
# Examples from Advent Of Code:
assert cost2("rgbrgbrgbr") == 3
assert cost2("?rv") == 2
assert cost2("o??v???y") == 5
assert cost2("??bg?v??") == 4
assert cost2("??b?????") == 1  # "bvbg..."
assert cost2("???") == 1
assert cost2("r?y??o?g????") == 4


def part2(data):
    return cost2(data.replace("\n", ""))


test_cases_part_2 = {
    """rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
""": 16,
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
