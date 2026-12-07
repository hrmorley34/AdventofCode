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

    def reverse(self) -> list["AnyLocation"]:
        return []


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

    def reverse(self) -> list["AnyLocation"]:
        dx, dy = self.offset
        return [RelativeLocation(self.src, self.id, (-dx, -dy))]


@dataclass
class BetweenLocation:
    id: str
    between: tuple[str, str]
    inverse: bool = False

    @property
    def deps(self) -> set[str]:
        return set(self.between)

    def get_pos(self, positions: dict[str, tuple[int, int]]) -> tuple[int, int]:
        x1, y1 = positions[self.between[0]]
        x2, y2 = positions[self.between[1]]
        if self.inverse:
            return x2 + (x2 - x1), y2 + (y2 - y1)
        else:
            return (x1 + x2) // 2, (y1 + y2) // 2

    def reverse(self) -> list["AnyLocation"]:
        a, b = self.between
        return [
            BetweenLocation(dest, (src, self.id), inverse=True)
            for src, dest in [(a, b), (b, a)]
        ]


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


def calc_values(locations: list[AnyLocation]) -> dict[str, tuple[int, int]]:
    locs = list(locations)
    for loc in locations:
        locs.extend(loc.reverse())

    names = set(loc.id for loc in locs)

    known: dict[str, tuple[int, int]] = {}
    while len(known) < len(names):
        any_step = False
        for n in names - set(known):
            nlocs = [loc for loc in locs if loc.id == n]
            for loc in nlocs:
                if loc.deps <= set(known):
                    any_step = True
                    known[n] = loc.get_pos(known)
                    break
        if not any_step:
            break

    return known


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    LOCATIONS = list(map(get_element, PUZZLE_INPUT.splitlines()))
    positions = calc_values(LOCATIONS)
    print("Part 1:", ",".join(map(str, positions["SHOVEL"])))
    # print("Part 2:", ",".join(map(str, positions["X"])))
