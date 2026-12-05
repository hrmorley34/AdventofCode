import re
from dataclasses import dataclass
from typing import Protocol


class Action(Protocol):
    def apply(self, disp: int) -> int:
        raise NotImplementedError


def action(s: str) -> "Action":
    if m := re.match(r"\[(\d)]", s):
        return Append(int(m[1]))
    elif m := re.match(r"\[\*(\d)]", s):
        return Multiply(int(m[1]))
    elif m := re.match(r"\[/(\d)]", s):
        return Divide(int(m[1]))
    elif m := re.match(r"\[(\d)->(\d)]", s):
        return Replace(int(m[1]), int(m[2]))
    elif s == "[oct]":
        return Octal()
    elif s == "[bksp]":
        return Backspace()
    else:
        raise NotImplementedError(s)


@dataclass
class Append:
    value: int

    def apply(self, disp: int) -> int:
        return disp * 10 + self.value


@dataclass
class Multiply:
    value: int

    def apply(self, disp: int) -> int:
        return disp * self.value


@dataclass
class Divide:
    value: int

    def apply(self, disp: int) -> int:
        return disp // self.value


@dataclass
class Replace:
    old: int
    new: int

    def apply(self, disp: int) -> int:
        return int(str(disp).replace(str(self.old), str(self.new)))


class Octal:
    def apply(self, disp: int) -> int:
        return int(oct(disp).replace("0o", ""))


class Backspace:
    def apply(self, disp: int) -> int:
        return disp // 10


def cap_apply(action: Action, num: int, cap: int) -> int:
    new = action.apply(num)
    if new >= 10**cap:
        return num
    return new


def explore_reachable(
    buttons: list[Action], depth: int | None, cap: int = 4
) -> set[int]:
    seen = set[int]()
    current = {0}
    new: set[int] = set()
    cdepth = 0
    while (depth is None or cdepth <= depth) and current:
        for num in current:
            seen.add(num)
            new.update(cap_apply(b, num, cap) for b in buttons)
        current = new - seen
        new = set()
        cdepth += 1
    return seen


if __name__ == "__main__":
    PUZZLE_INPUT = input("> ")
    BUTTONS = list(map(action, PUZZLE_INPUT.split()))
    print("Part 1:", sum(explore_reachable(BUTTONS, 3)))
    print("Part 2:", sum(explore_reachable(BUTTONS, None, 4)))
