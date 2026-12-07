import re
from dataclasses import dataclass
from typing import Any

import Day07
import sympy
from puzzle_input import puzzle_input


@dataclass
class Location:
    id: str
    pos: tuple[int, int]

    @property
    def deps(self) -> set[str]:
        return set()

    def get_pos(self, positions: dict[str, tuple[Any, Any]]) -> tuple[int, int]:
        return self.pos


@dataclass
class RelativeLocation:
    id: str
    src: str
    offset: tuple[int, int]

    @property
    def deps(self) -> set[str]:
        return {self.src}

    def get_pos(self, positions: dict[str, tuple[Any, Any]]) -> tuple[int, int]:
        x, y = positions[self.src]
        dx, dy = self.offset
        return x + dx, y + dy


@dataclass
class BetweenLocation:
    id: str
    between: tuple[str, str]

    @property
    def deps(self) -> set[str]:
        return set(self.between)

    def get_pos(self, positions: dict[str, tuple[Any, Any]]) -> tuple[int, int]:
        x1, y1 = positions[self.between[0]]
        x2, y2 = positions[self.between[1]]
        return (x1 + x2) / 2, (y1 + y2) / 2


type AnyLocation = Location | RelativeLocation | BetweenLocation


def get_element(line: str) -> AnyLocation:
    if m := re.match(r"^(\w+) is at (-?\d+),(-?\d+)$", line):
        return Location(m[1], (int(m[2]), int(m[3])))
    elif m := re.match(r"^(\w+) is ([-+]\d+),([-+]\d+) from (\w+)$", line):
        return RelativeLocation(m[1], m[4], (int(m[2]), int(m[3])))
    elif m := re.match(r"^(\w+) is between (\w+) and (\w+)$", line):
        return BetweenLocation(m[1], (m[2], m[3]))
    else:
        raise ValueError(line)


def calc_values(
    locations: list[AnyLocation], easy_soln: dict[str, tuple[int, int]]
) -> dict[str, tuple[Any, Any]]:
    locs = [loc.id for loc in locations]
    all_deps = set(locs).union(*(loc.deps for loc in locations))
    symbols: dict[str, tuple[Any, Any]] = {
        id: sympy.symbols(f"x_{id} y_{id}") for id in all_deps
    }
    symbols.update(easy_soln)

    eqs_x, eqs_y = [], []
    for loc in locations:
        id = loc.id
        if id in easy_soln and all(dep in easy_soln for dep in loc.deps):
            continue
        sx, sy = symbols[id]
        cx, cy = loc.get_pos(symbols)
        eqs_x.append(sympy.Eq(sx, cx))
        eqs_y.append(sympy.Eq(sy, cy))
    print(f"Generated {len(eqs_x)} *2 eqns")

    soln_x = sympy.solve(eqs_x)
    soln_y = sympy.solve(eqs_y)

    return easy_soln | {
        id: (soln_x[symbols[id][0]], soln_y[symbols[id][1]])
        for id in all_deps
        if all(sym in soln_x or sym in soln_y for sym in symbols[id])
    }


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    easy_soln = Day07.calc_values(
        list(map(Day07.get_element, PUZZLE_INPUT.splitlines()))
    )
    LOCATIONS = list(map(get_element, PUZZLE_INPUT.splitlines()))
    positions = calc_values(LOCATIONS, easy_soln)
    print("Part 1:", ",".join(map(str, positions["SHOVEL"])))
    print("Part 2:", ",".join(map(str, positions["X"])))
