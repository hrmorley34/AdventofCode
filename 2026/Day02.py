from collections import Counter


class WaypointSeq:
    pattern = "roygbv"
    pos = 0

    def update(self, sym: str) -> None:
        assert len(sym) == 1
        pp = self.pattern * 2
        cmod = self.pos % len(self.pattern)
        nmod = pp.find(sym, cmod + 1)
        self.pos += nmod - cmod

    def feed(self, s: str) -> int:
        for c in s:
            self.update(c)
        return self.pos

    @classmethod
    def distance(cls, sym1: str, sym2: str) -> int:
        pp = cls.pattern * 2
        p1 = pp.find(sym1)
        return pp.find(sym2, p1 + 1) - p1

    @classmethod
    def rearrange(cls, s: str) -> str:
        c = Counter(s)
        current = cls.pattern[0]  # maximises when every char is in s
        out = ""
        while any(c.values()):
            current = max(c, key=lambda sym: cls.distance(current, sym))
            out += current * c[current]
            del c[current]
        return out


if __name__ == "__main__":
    PUZZLE_INPUT = input("> ")
    print("Part 1:", WaypointSeq().feed(PUZZLE_INPUT))
    new = WaypointSeq.rearrange(PUZZLE_INPUT)
    print("Part 2:", WaypointSeq().feed(new))
