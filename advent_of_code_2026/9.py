"""trying a solution from https://www.reddit.com/r/adventofcode/comments/1yghwul/2026_day_9_solutions/19tv9a4ejaow4/"""

import aocd

DIRS: dict[str, set[complex]] = {
    "#": set(),
    ".": {-1, +1, 1j, -1j},
    "|": {-1, +1},
    "-": {1j, -1j},
    "F": {1, 1j},
    "7": {1, -1j},
    "L": {-1, +1j},
    "J": {-1, -1j},
}

COSTS = dict(zip("|-F7LJ", [2, 3, 5, 7, 11, 13]))

example = """F---7
|..-J
|...7
|...|
|...|
L---J"""

grid = {
    a + b * 1j: DIRS[c]
    for a, line in enumerate(example.splitlines())
    for b, c in enumerate(line.strip())
}

for part in (1, 2):
    old_grid = {}
    while old_grid != grid:
        old_grid = grid.copy()
        for cur, dirs in grid.items():
            if len(dirs) <= 2:  # '#' or known shape
                continue
            potential_nb = {d for d in dirs if -d in grid.get(cur + d, set())}
            known_nb = {d for d in potential_nb if len(grid[cur + d]) == 2}

            if len(known_nb) == 2:
                potential_nb = known_nb

            # Checking if we are on a loop
            elif part == 2 and len(known_nb) == 1 and len(potential_nb) > 2:
                forward, back = cur + next(iter(known_nb)), cur
                while len(grid[forward]) == 2:
                    # grid[forward] = 2 directions, one goes to back (back-forward)
                    forward, back = (
                        forward + next(iter(grid[forward] - {back - forward})),
                        forward,
                    )
                # reached the end of a line, maybe the direction to forward was in potential_nb?
                potential_nb.discard(forward - cur)

            grid[cur] = potential_nb
    cost = int(
        sum(
            cost * (1 + pos.real + 1000 * pos.imag)
            for pos, dirs in grid.items()
            for letter, cost in COSTS.items()
            if DIRS[letter] == dirs
        )
    )
    print(f"{part=}, {cost=}")
