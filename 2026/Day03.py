from puzzle_input import puzzle_input


class Grid:
    data: list[str]

    @property
    def width(self) -> int:
        return len(self.data[0])

    @property
    def height(self) -> int:
        return len(self.data)

    def __init__(self, data: list[str]) -> None:
        self.data = data

    def count_squares_at(self, x0: int, y0: int) -> int:
        if self.data[y0][x0] != "#":
            return 0

        size = 1
        count = 0
        while x0 + size < self.width and y0 + size < self.height:
            if all(
                self.data[y][x] == "#"
                for (x, y) in [(x0 + size, y0), (x0 + size, y0 + size), (x0, y0 + size)]
            ):
                count += 1
            size += 1
        return count

    def count_squares(self) -> int:
        return sum(
            self.count_squares_at(x, y)
            for x in range(self.width)
            for y in range(self.height)
        )


class RotatableGrid(Grid):
    def count_squares_at(self, x0: int, y0: int) -> int:
        if self.data[y0][x0] != "#":
            return 0

        size = 1
        count = 0
        while x0 + size < self.width and y0 + size < self.height:
            skew = 0
            # Vertices
            # x0, y0                    x0 + size, y0 + skew
            # x0 - skew, y0 + size      x0 + size - skew, y0 + size + skew
            while x0 - skew >= 0 and y0 + size + skew < self.height:
                if all(
                    self.data[y][x] == "#"
                    for (x, y) in [
                        (x0 + size, y0 + skew),
                        (x0 + size - skew, y0 + size + skew),
                        (x0 - skew, y0 + size),
                    ]
                ):
                    count += 1
                skew += 1
            size += 1
        return count


if __name__ == "__main__":
    PUZZLE_INPUT = puzzle_input().splitlines()
    grid = Grid(PUZZLE_INPUT)
    print("Part 1:", grid.count_squares())
    grid2 = RotatableGrid(PUZZLE_INPUT)
    print("Part 2:", grid2.count_squares())
