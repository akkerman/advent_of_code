"""2026 Day 8: Word Pass"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from utils import perf_timer

Parameters = tuple[str, int, int]


def part_one(parameters: Parameters):
    """Solution to part one."""
    seed, start, length = parameters

    string = seed

    i = 0
    while len(string) < start + length:
        part = string[i:i + i+ 1]
        string = string + part[::-1]
        i += 1

    return string[start-1:start+length-1]


def part_two(parameters: Parameters):
    """Solution to part two."""
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    lines: list[str] = []
    for line in fileinput.input():
        parts = line.strip().split(': ')
        lines.append(parts[1])

    # first: str = next(fileinput.input()).strip()

    parameters: Parameters = (lines[0], int(lines[1]), int(lines[2]))

    print('part_one', part_one(parameters))

    print('part_two', part_two(parameters))


if __name__ == '__main__':
    main()
