from dataclasses import dataclass

from puzzle_input import puzzle_input

NEIGHBOURS = {(-1, 0), (0, -1), (1, 0), (0, 1)}
TRACES = {
    "#": set[tuple[int, int]](),
    "|": {(0, 1), (0, -1)},
    "-": {(1, 0), (-1, 0)},
    "F": {(1, 0), (0, 1)},
    "7": {(-1, 0), (0, 1)},
    "L": {(1, 0), (0, -1)},
    "J": {(-1, 0), (0, -1)},
    ".": NEIGHBOURS,
}
REVERSE_TRACES = {frozenset(v): k for k, v in TRACES.items() if len(v) == 2}
PRINT_TIME = {
    "#": 0,
    ".": 0,
    "|": 2,
    "-": 3,
    "F": 5,
    "7": 7,
    "L": 11,
    "J": 13,
}


@dataclass
class Grid:
    grid: list[list[str]]

    def pprint(self) -> None:
        print("\n".join("".join(row) for row in self.grid))

    def _possible_directions(self, x: int, y: int) -> set[tuple[int, int]]:
        return {
            (dx, dy)
            for dx, dy in NEIGHBOURS
            if 0 <= x + dx < len(self.grid[0])
            and 0 <= y + dy < len(self.grid)
            and (-dx, -dy) in TRACES[self.grid[y + dy][x + dx]]
        }

    def _required_directions(self, x: int, y: int) -> set[tuple[int, int]]:
        return {
            (dx, dy)
            for dx, dy in self._possible_directions(x, y)
            if self.grid[y + dy][x + dx] != "."
        }

    def update_step(self) -> bool:
        any_update = False
        for y, row in enumerate(self.grid):
            for x, cell in enumerate(row):
                if cell != ".":
                    continue
                neighbours = self._possible_directions(x, y)
                assigned_neighbours = self._required_directions(x, y)
                for n in (neighbours, assigned_neighbours):
                    if len(n) == 2:
                        self.grid[y][x] = REVERSE_TRACES[frozenset(n)]
                        any_update = True
                        break
        return any_update

    def update(self) -> None:
        while self.update_step():
            continue

    def is_complete(self) -> bool:
        return not any("." in row for row in self.grid)

    def get_time(self) -> int:
        total = 0
        for y, row in enumerate(self.grid):
            y_score = y
            for x, cell in enumerate(row):
                x_score = x * 1000
                pos_fac = 1 + y_score + x_score
                total += pos_fac * PRINT_TIME[cell]
        return total


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    GRID = Grid(list(map(list, PUZZLE_INPUT.splitlines())))
    GRID.update()
    print("Part 1:", GRID.get_time())
