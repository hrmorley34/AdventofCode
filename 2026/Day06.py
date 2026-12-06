from dataclasses import dataclass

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


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    LIGHTS = lights(PUZZLE_INPUT.splitlines())
    print("Part 1:", find_centre(LIGHTS))
