from collections.abc import Iterator
from dataclasses import dataclass
from math import prod, sqrt
from typing import Iterable, Self

from puzzle_input import puzzle_input

NEIGHBOURS = [(-1, 0), (0, -1), (1, 0), (0, 1)]


@dataclass(frozen=True)
class DijkstraState:
    map: "SingleMap"
    moves: int

    @property
    def score(self) -> float:
        return self.moves + self.map.mean_crow_distance

    @property
    def solved(self) -> bool:
        return self.map.solved


@dataclass(unsafe_hash=True, repr=False)
class SingleMap:
    grid: tuple[tuple[bool, ...], ...]
    robots: frozenset[tuple[int, int]]
    shelters: frozenset[tuple[int, int]]

    def __init__(
        self,
        grid: Iterable[Iterable[bool]],
        robots: Iterable[tuple[int, int]],
        shelters: Iterable[tuple[int, int]],
    ) -> None:
        self.grid = tuple(map(tuple, grid))
        self.robots = frozenset(robots)
        self.shelters = frozenset(shelters)

    @classmethod
    def from_string(cls, s: str) -> Self:
        text_grid = [list(row) for row in s.splitlines()]
        grid = [[c != "#" for c in row] for row in text_grid]
        robots = {
            (x, y)
            for y, row in enumerate(text_grid)
            for x, c in enumerate(row)
            if c == "@"
        }
        shelters = {
            (x, y)
            for y, row in enumerate(text_grid)
            for x, c in enumerate(row)
            if c == "S"
        }
        return cls(grid=grid, robots=robots, shelters=shelters)

    def is_path(self, xy: tuple[int, int]) -> bool:
        x, y = xy
        return (
            0 <= y < len(self.grid) and 0 <= x < len(self.grid[y]) and self.grid[y][x]
        )

    def is_free_path(self, xy: tuple[int, int]) -> bool:
        return self.is_path(xy) and xy not in self.robots

    def get_regions(self) -> Iterator["SingleMap"]:
        available_robots = set(self.robots)
        while available_robots:
            robot = available_robots.pop()
            explorable = {robot}
            region = set[tuple[int, int]]()
            while explorable:
                new = x, y = explorable.pop()
                if new in region or not self.is_path(new):
                    continue
                region.add(new)
                for dx, dy in NEIGHBOURS:
                    explorable.add((x + dx, y + dy))
            yield SingleMap(
                grid=[
                    [(x, y) in region for x in range(len(self.grid[y]))]
                    for y in range(len(self.grid))
                ],
                robots=self.robots & region,
                shelters=self.shelters & region,
            )
            available_robots -= region

    @property
    def mean_crow_distance(self) -> float:
        return sum(
            min(sqrt((rx - sx) ** 2 + (ry - sy) ** 2) for sx, sy in self.shelters)
            for rx, ry in self.robots
        ) / len(self.robots)

    @property
    def solved(self) -> bool:
        return self.robots <= self.shelters

    def move_robot(self, src: tuple[int, int], dest: tuple[int, int]) -> "SingleMap":
        assert src in self.robots
        assert self.is_free_path(dest)
        return SingleMap(self.grid, self.robots - {src} | {dest}, self.shelters)

    def shelter_robots(self) -> int:
        seen_maps = set[SingleMap]()
        states = [DijkstraState(self, 0)]
        del self
        while True:
            states.sort(key=lambda s: s.score)
            state = states.pop(0)
            if state.solved:
                return state.moves
            if state.map in seen_maps:
                continue
            seen_maps.add(state.map)

            for rx, ry in state.map.robots:
                for dx, dy in NEIGHBOURS:
                    if state.map.is_free_path((rx + dx, ry + dy)):
                        new_map = state.map.move_robot((rx, ry), (rx + dx, ry + dy))
                        if new_map not in seen_maps:
                            states.append(
                                DijkstraState(
                                    new_map,
                                    moves=state.moves + 1,
                                )
                            )

    def pprint(self) -> None:
        print(
            "\n".join(
                "".join(
                    "*"
                    if (x, y) in self.robots & self.shelters
                    else "@"
                    if (x, y) in self.robots
                    else "S"
                    if (x, y) in self.shelters
                    else "."
                    if self.is_path((x, y))
                    else "#"
                    for x in range(len(self.grid[y]))
                )
                for y in range(len(self.grid))
            )
        )


@dataclass
class Maps:
    maps: list[SingleMap]

    @classmethod
    def from_string(cls, s: str) -> Self:
        submaps = s.split("\r\n\r\n") if "\r" in s else s.split("\n\n")
        return cls(list(map(SingleMap.from_string, submaps)))

    def get_regions(self) -> Iterator[SingleMap]:
        for m in self.maps:
            yield from m.get_regions()

    def shelter_robots(self) -> int:
        return prod(sum(r.shelter_robots() for r in m.get_regions()) for m in self.maps)


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    MAPS = Maps.from_string(PUZZLE_INPUT)
    print("Part 1:", MAPS.shelter_robots())
