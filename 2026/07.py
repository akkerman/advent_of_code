"""2026 Day 7: Lava Flows"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from utils import perf_timer

re_at = re.compile(r'^(\S+) is at (\d+),(\d+)$') 
re_from = re.compile(r'^(\S+) is ([+-]?\d+),([+-]?\d+) from (\S+)$')
re_between = re.compile(r'^(\S+) is between (\S+) and (\S+)$')

def part_one(instructions: list[str]):
    """Solution to part one."""
    found: dict[str, tuple[int, int]] = {}

    q: deque[str] = deque(instructions)

    while q:
        instruction: str = q.popleft()

        if 'SHOVEL' in found:
            x, y = found['SHOVEL']
            return f"SHOVEL is at {x},{y}"


        if m := re_at.match(instruction):
            name, x, y = m.groups()
            found[name] = (int(x), int(y))
            continue

        if m := re_from.match(instruction):
            name, dx, dy, other = m.groups()
            if other in found:
                x, y = found[other]
                found[name] = (x + int(dx), y + int(dy))
            else:
                q.append(instruction)
            continue

        if m := re_between.match(instruction):
            name, a, b = m.groups()
            if a in found and b in found:
                x1, y1 = found[a]
                x2, y2 = found[b]
                found[name] = ((x1 + x2) // 2, (y1 + y2) // 2)
            else:
                q.append(instruction)
            continue

def part_two(instructions: list[str]):
    """Solution to part two."""
    return 'todo'

def main():
    """Parse input file, pass to puzzle solvers."""
    instructions: list[str] = []
    for line in fileinput.input():
        line = line.strip()
        instructions.append(line)

    print('part_one', part_one(instructions))

    print('part_two', part_two(instructions))


if __name__ == '__main__':
    main()
