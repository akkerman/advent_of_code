"""2026 Day 1: Dusty Shed"""
import fileinput
from collections import  Counter
from math import prod

def part_one(ids:list[int]):
    """Solution to part one."""
    cnt = Counter(ids)
    return prod([x[0] for x in cnt.most_common(3)])

def part_two(ids:list[int]):
    """Solution to part two."""
    cnt = Counter(ids)
    return prod([x[0] for x in cnt.most_common()[:-4:-1]])

def main():
    """Parse input file, pass to puzzle solvers."""
    lines:list[int] = []
    for line in fileinput.input():
        line = line.strip()
        line = int(line)
        lines.append(line)

    print('part_one', part_one(lines))
    print('part_two', part_two(lines))

if __name__ == '__main__':
    main()
