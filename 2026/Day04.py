from puzzle_input import puzzle_input


class PartialBarcode:
    data: list[str | None]

    def len(self) -> int:
        return len(self.data)

    def __init__(self, line: str) -> None:
        self.data = [None if c == "?" else c for c in line]

    def find_repeating_of_length(self, n: int) -> list[str | None] | None:
        pattern: list[str | None] = [None] * n
        for i, c in enumerate(self.data):
            if pattern[i % n] is None:
                pattern[i % n] = c
            elif c is not None and pattern[i % n] != c:
                return None
        return pattern

    def find_repeating_pattern(self) -> list[str | None]:
        for n in range(1, self.len()):
            if (p := self.find_repeating_of_length(n)) is not None:
                return p
        return list(self.data)  # of length self.len()


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input()
    BARCODES = list(map(PartialBarcode, PUZZLE_INPUT.splitlines()))
    print("Part 1:", sum(len(b.find_repeating_pattern()) for b in BARCODES))
    CONCAT = "".join(PUZZLE_INPUT.split())
    print("Part 2:", len(PartialBarcode(CONCAT).find_repeating_pattern()))
