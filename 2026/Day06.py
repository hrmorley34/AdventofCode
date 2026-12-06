from collections.abc import Callable
from dataclasses import dataclass
from math import isqrt
from typing import Self

from puzzle_input import puzzle_input


@dataclass
class Light:
    id: int
    connections: set[int]


def lights(lines: list[str]) -> dict[int, Light]:
    lights: dict[int, Light] = {}
    for line in lines:
        src, dests = line.split("-")
        src = int(src)
        dests = list(map(int, dests.split(",")))
        for x in (src, *dests):
            if x not in lights:
                lights[x] = Light(x, set())
        lights[src].connections.update(dests)
        for d in dests:
            lights[d].connections.add(src)
    return lights


def find_centre(lights: dict[int, Light]) -> int:
    remaining = set(lights)
    while len(remaining) > 1:
        new = set[int]()
        for i in remaining:
            if len(lights[i].connections & remaining) < 4:
                new.add(i)
        remaining -= new
    (last,) = remaining
    return last


def size(lights: dict[int, Light]) -> int:
    s = isqrt(len(lights))
    assert s**2 == len(lights)
    return s


class Grid:
    pos: dict[tuple[int, int], int]
    reverse_pos: dict[int, tuple[int, int]]
    lights: dict[int, Light]
    size: int

    def set(self, pos: tuple[int, int], light: int) -> int:
        assert pos not in self.pos
        assert light not in self.reverse_pos
        assert light in self.lights
        self.pos[pos] = light
        self.reverse_pos[light] = pos
        return light

    def get(self, pos: tuple[int, int]) -> Light:
        return self.lights[self.pos[pos]]

    def __init__(
        self, lights: dict[int, Light], pos: dict[tuple[int, int], int]
    ) -> None:
        self.lights = lights
        self.size = size(lights)
        self.pos = pos
        self.reverse_pos = {v: k for k, v in pos.items()}

    @classmethod
    def create(cls, lights: dict[int, Light]) -> Self:
        self = cls(lights, {})

        corners = {i for i, light in self.lights.items() if len(light.connections) <= 2}
        origin = self.set((0, 0), corners.pop())

        directions = set(lights[origin].connections)
        coordfs: tuple[Callable[[int], tuple[int, int]], ...] = (
            lambda x: (x, 0),
            lambda x: (0, x),
        )
        for coord in coordfs:
            self.set(coord(1), directions.pop())
            seen_edge = {origin, self.pos[coord(1)]}
            for x in range(2, self.size):
                light = self.get(coord(x - 1))
                (new,) = {
                    i
                    for i in light.connections
                    if len(self.lights[i].connections) <= 3 and i not in seen_edge
                }
                self.set(coord(x), new)
                seen_edge.add(new)

            corners.remove(self.pos[coord(self.size - 1)])

        for x in range(1, self.size):
            for y in range(1, self.size):
                above = self.get((x, y - 1))
                left = self.get((x - 1, y))
                (new,) = above.connections & left.connections - set(self.reverse_pos)
                self.set((x, y), new)

        corners.remove(self.pos[self.size - 1, self.size - 1])

        return self

    def transform(self, points: dict[int, tuple[int, int]]) -> "Grid":
        moves = {self.reverse_pos[i]: new for i, new in points.items()}
        first, *_ = list(moves)

        translation = moves[first][0] - first[0], moves[first][1] - first[1]
        for matrix in [
            # rotations and flips
            ((1, 0), (0, 1)),
            ((1, 0), (0, -1)),
            ((-1, 0), (0, 1)),
            ((-1, 0), (0, -1)),
            ((0, 1), (1, 0)),
            ((0, 1), (-1, 0)),
            ((0, -1), (1, 0)),
            ((0, -1), (-1, 0)),
        ]:

            def transform(xy: tuple[int, int]) -> tuple[int, int]:
                x, y = xy

                tx, ty = translation
                x, y = x + tx, y + ty

                fx, fy = moves[first]
                (mxx, mxy), (myx, myy) = matrix
                x, y = x - fx, y - fy
                x, y = mxx * x + mxy * y, myx * x + myy * y
                x, y = x + fx, y + fy

                return x, y

            if all(transform(a) == b for a, b in moves.items()):
                return Grid(self.lights, {transform(p): i for p, i in self.pos.items()})

        raise RuntimeError


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    LIGHTS = lights(PUZZLE_INPUT.splitlines())
    print("Part 1:", find_centre(LIGHTS))
    GRID = Grid.create(LIGHTS)
    print("Part 1[g]:", GRID.pos[GRID.size // 2, GRID.size // 2])
    GT = GRID.transform({1: (47, 30), 2: (29, 59), 3: (56, 35)})
    print("Part 2:", ",".join(map(str, GT.reverse_pos[2026])))
