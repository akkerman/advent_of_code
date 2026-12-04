"""2018 Day 14: Chocolate Charts"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from utils import perf_timer




def part_one(after:int):
    """Solution to part one."""
    recipes = [3, 7]
    elf1 = 0
    elf2 = 1

    while len(recipes) < after + 10:
        new_recipe = recipes[elf1] + recipes[elf2]
        if new_recipe >= 10:
            recipes.append(new_recipe // 10)
        recipes.append(new_recipe % 10)
        elf1 = (elf1 + recipes[elf1] + 1) % len(recipes)
        elf2 = (elf2 + recipes[elf2] + 1) % len(recipes)

    return ''.join(str(x) for x in recipes[after:after+10])


def part_two(score:int):
    """Solution to part two."""
    recipes = [3, 7]
    elf1 = 0
    elf2 = 1
    score_str = str(score)
    score_len = len(score_str)

    while True:
        new_recipe = recipes[elf1] + recipes[elf2]
        if new_recipe >= 10:
            recipes.append(new_recipe // 10)
            if ''.join(str(x) for x in recipes[-score_len:]) == score_str:
                return len(recipes) - score_len
        recipes.append(new_recipe % 10)
        if ''.join(str(x) for x in recipes[-score_len:]) == score_str:
            return len(recipes) - score_len
        elf1 = (elf1 + recipes[elf1] + 1) % len(recipes)
        elf2 = (elf2 + recipes[elf2] + 1) % len(recipes)


def main():
    """Parse input file, pass to puzzle solvers."""

    after: int = int(next(fileinput.input()).strip())

    print('part_one', part_one(after))

    print('part_two', part_two(after))


if __name__ == '__main__':
    main()

def test_part_one_9():
    assert part_one(9) == '5158916779'

def test_part_one_5():
    assert part_one(5) == '0124515891'

def test_part_one_18():
    assert part_one(18) == '9251071085'

def test_part_one_2018():
    assert part_one(2018) == '5941429882'
