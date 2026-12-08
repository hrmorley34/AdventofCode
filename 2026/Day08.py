import re

from puzzle_input import puzzle_input

DATA = re.compile(
    r"^Seed: ([a-z]+)\nPassword start: (\d+)\nPassword length: (\d+)$", re.MULTILINE
)


def extend(password: str, until: int) -> str:
    index = 0
    count = 1
    while len(password) < until:
        password += password[index : index + count][::-1]
        index += 1
        count += 1
    return password


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    d = DATA.fullmatch(PUZZLE_INPUT)
    assert d is not None
    SEED, START, LENGTH = d[1], int(d[2]), int(d[3])
    END = START + LENGTH
    print("Part 1:", extend(SEED, END)[START - 1 : END - 1])
