"""2026 Day 5: Rhythmic Factory"""
import fileinput
import re
from itertools import product
from collections.abc import Iterable, Iterator

re_num = re.compile(r'^(\d)$')
re_mul = re.compile(r'^\*(\d)$')
re_div = re.compile(r'^/(\d)$')
re_repl = re.compile(r'^(\d)->(\d)$')
re_oct = re.compile(r'oct')
re_bksp = re.compile(r'bksp')


def sequences(buttons: list[str], max_length: int = 3) -> Iterator[tuple[str, ...]]:
    """All button sequences of length 1 up to max_length, repeats allowed."""
    for length in range(1, max_length + 1):
        yield from product(buttons, repeat=length)


def press_button(screen:int, button: str) -> int:
    tmp: int = screen
    if m := re_num.match(button):
        tmp = tmp * 10 + int(m.groups()[0])
    elif m := re_mul.match(button):
        tmp *= int(m.groups()[0])
    elif m := re_div.match(button):
        tmp //= int(m.groups()[0])
    elif m := re_repl.match(button):
        a, b = m.groups()
        tmp = int(str(tmp).replace(a, b))
    elif m := re_oct.match(button):
        tmp = int(f'{tmp:o}')
    elif m := re_bksp.match(button):
        tmp //= 10
    else:
        raise ValueError(f'Unknown button: {button}')
    return tmp if tmp <= 9999 else screen

def press_buttons(buttons: Iterable[str]) -> int:
    """Press a some buttons on the fancy microwave."""
    screen: int = 0
    for button in buttons:
        screen = press_button(screen, button)
    return screen

def part_one(buttons: list[str]):
    """Solution to part one."""
    return sum(set(press_buttons(seq) for seq in sequences(buttons, max_length=3)))

def part_two(buttons: list[str]):
    """Solution to part two."""
    todo: list[int] = [0]
    seen: set[int] = set()

    while todo:
        screen = todo.pop()
        seen.add(screen)

        for button in buttons:
            new_screen = press_button(screen, button)
            if new_screen not in seen:
                todo.append(new_screen)

    return sum(seen)


def main():
    """Parse input file, pass to puzzle solvers."""

    buttons: list[str] = next(fileinput.input()).strip().replace('[','').replace(']','').split(' ')

    print('part_one', part_one(buttons))

    print('part_two', part_two(buttons))


if __name__ == '__main__':
    main()

def test_press_buttons():
    assert press_buttons(['9','oct','bksp']) == 1
    assert press_buttons(['9','/2','/2']) == 2
    assert press_buttons(['9','/2']) == 4
    assert press_buttons(['9','oct','/2']) == 5
    assert press_buttons(['9','*9','bksp']) == 8
    assert press_buttons(['9']) == 9
    assert press_buttons(['9','oct']) == 11
    assert press_buttons(['9','oct','oct']) == 13
    assert press_buttons(['9','/2','*9']) == 36
    assert press_buttons(['9','*9','/2']) == 40
    assert press_buttons(['9','9','/2']) == 49
    assert press_buttons(['9','*9']) == 81
    assert press_buttons(['9','*9','1->9']) == 89
    assert press_buttons(['9','9']) == 99
    assert press_buttons(['9','oct','9']) == 119
    assert press_buttons(['9','*9','oct']) == 121
    assert press_buttons(['9','9','oct']) == 143
    assert press_buttons(['9','*9','*9']) == 729
    assert press_buttons(['9','*9','9']) == 819
    assert press_buttons(['9','9','*9']) == 891
    assert press_buttons(['9','9','9']) == 999
