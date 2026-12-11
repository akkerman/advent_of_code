"""2026 Day 11: Sprawling Warehouse"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from utils import perf_timer

re_pred = re.compile(r'acc ([<>]) (-?\d+)')
re_left_acc = re.compile(r'acc = acc ([+-]) (-?\d+)')
re_right_acc = re.compile(r'acc = (-?\d+) ([+-]) acc')

def part_one(lines:list[str]):
    """Solution to part one."""

    acc: int = 2026

    def calc(line: str):
        nonlocal acc
        if m := re_left_acc.match(line):
            op, val = m.groups()
            if op == '+':
                acc = acc + int(val)
            elif op == '-':
                acc = acc - int(val)
            else:
                assert False, f'unknown op {op}'
        elif m := re_right_acc.match(line):
            val, op = m.groups()
            if op == '+':
                acc = int(val) + acc
            elif op == '-':
                acc = int(val) - acc
            else:
                assert False, f'unknown op {op}'



    def cond(line: str):
        nonlocal acc
        rest, pred = line.split(' if ')
        op, val = re_pred.match(pred).groups()
        if op == '<' and acc < int(val):
            calc(rest)
            return
        if op == '>' and acc > int(val):
            calc(rest)
            return

        if op != '<' and op != '>':
            assert False, f'unknown op {op}'


    for line in lines:
        if 'if' in line:
            cond(line)
        else:
            calc(line)

        
    return acc


def part_two(lines):
    """Solution to part two."""
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    lines: list[str] = []
    for line in fileinput.input():
        line = line.strip()
        lines.append(line)

    # first: str = next(fileinput.input()).strip()

    print('part_one', part_one(lines))

    print('part_two', part_two(lines))


if __name__ == '__main__':
    main()
