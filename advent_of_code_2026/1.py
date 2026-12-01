import aocd
import math
from collections import Counter

test_input = """57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"""


def read_data(s:str) -> list[int]:
    return [
        int(line) for line in s.strip().split("\n")
    ]


def part_1(ns):
    counter = Counter(ns)
    top_three = counter.most_common(3)
    return top_three[0][0] * top_three[1][0] * top_three[2][0]


test_data = read_data(test_input)
assert part_1(test_data) == 186276

d = aocd.data

with open("input_1.txt") as fp:
    input_data = read_data(fp.read())

print(part_1(input_data))


# Part 2
def part_2(ns):
    counter = Counter(ns)
    most_common = counter.most_common()
    return most_common[-1][0] * most_common[-2][0] * most_common[-3][0]

assert part_2(test_data) == 193050
print(part_2(input_data))
