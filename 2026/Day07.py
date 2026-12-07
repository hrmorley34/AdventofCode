import re
from dataclasses import dataclass

from puzzle_input import puzzle_input


@dataclass
class Location:
    id: str
    pos: tuple[int, int]

    @property
    def deps(self) -> set[str]:
        return set()

    def get_pos(self, positions: dict[str, tuple[int, int]]) -> tuple[int, int]:
        return self.pos


@dataclass
class RelativeLocation:
    id: str
    src: str
    offset: tuple[int, int]

    @property
    def deps(self) -> set[str]:
        return {self.src}

    def get_pos(self, positions: dict[str, tuple[int, int]]) -> tuple[int, int]:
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

    def get_pos(self, positions: dict[str, tuple[int, int]]) -> tuple[int, int]:
        x1, y1 = positions[self.between[0]]
        x2, y2 = positions[self.between[1]]
        return (x1 + x2) // 2, (y1 + y2) // 2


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


def get_pos(name: str, locations: list[AnyLocation]) -> tuple[int, int]:
    locs = {loc.id: loc for loc in locations}

    found_deps = set[str]()
    exploring_deps = {name}
    while exploring_deps:
        n = exploring_deps.pop()
        if n in found_deps:
            continue
        found_deps.add(n)
        exploring_deps.update(locs[n].deps)

    known: dict[str, tuple[int, int]] = {}
    while len(known) < len(found_deps):
        any_step = False
        for n in found_deps - set(known):
            if locs[n].deps <= set(known):
                any_step = True
                known[n] = locs[n].get_pos(known)
        if not any_step:
            raise RuntimeError

    return known[name]


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    LOCATIONS = list(map(get_element, PUZZLE_INPUT.splitlines()))
    print("Part 1:", ",".join(map(str, get_pos("SHOVEL", LOCATIONS))))
