from collections import Counter

from puzzle_input import puzzle_input

if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    data = list(map(int, PUZZLE_INPUT.splitlines()))
    freq = Counter(data).most_common()
    (a, _), (b, _), (c, _) = freq[:3]
    print("Part 1:", a * b * c)
    (x, _), (y, _), (z, _) = freq[-3:]
    print("Part 2:", x * y * z)
