import re
from math import isqrt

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


def encode_inefficient(password: str, start: int, length: int) -> str:
    return extend(password, start + length)[start - 1 : start - 1 + length]


def triangle(i: int) -> int:
    return i * (i + 1) // 2


def inv_triangle(t: int) -> int:
    # inverse triangular number
    # n(n+1)/2 = T
    # => n^2 + 2/2*n + 1/4 - 1/4 = 2T
    # => (n+1/2)^2 = 2T + 1/4
    # => n = +- sqrt(2T + 1/4) - 1/2
    # => n = + (isqrt(2T*4 + 1) - 1) // 2
    return (isqrt(8 * t + 1) - 1) // 2
    # 0 <- 0
    # 1 <- 1
    # 3 <- 2
    # 6 <- 3


def get_extended_char(password: str, index: int) -> str:
    while index >= len(password):
        # Cause of new characters:
        # INITIAL122333444455555
        append_i = inv_triangle(index - len(password))
        copy_start = append_i
        copy_count = append_i + 1
        paste_start = len(password) + triangle(append_i)
        offset = index - paste_start
        new_index = copy_start + (copy_count - offset - 1)
        assert new_index < index
        index = new_index
    return password[index]


def encode_efficient(password: str, start: int, length: int) -> str:
    return "".join(
        get_extended_char(password, i) for i in range(start - 1, start - 1 + length)
    )


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    d = DATA.fullmatch(PUZZLE_INPUT)
    assert d is not None
    SEED, START, LENGTH = d[1], int(d[2]), int(d[3])
    END = START + LENGTH
    OFFSET2 = 100000000000000
    # print("Part 1:", encode_inefficient(SEED, START, LENGTH))
    print("Part 1:", encode_efficient(SEED, START, LENGTH))
    print("Part 2:", encode_efficient(SEED, START + OFFSET2, LENGTH))
