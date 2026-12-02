"""2026 Day 2: Fulminating Farmland"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from itertools import permutations

waypoints: str = 'roygbv'
num_waypoints: int = len(waypoints)

def distance(program:str):
    """Calculate the distance of the program."""
    location: int = 0
    steps: int = 0
    for i in program:
        found = False
        while not found:
            location = (location + 1) % num_waypoints
            steps += 1
            if waypoints[location] == i:
                found = True
    return steps

def longest_distance(program:str):
    """Calculate the longest distance of the program."""
    pass




def part_one(program:str):
    """Solution to part one."""
    return distance(program)


def part_two(program:str):
    """Solution to part two."""
    return longest_distance(program)


def main():
    """Parse input file, pass to puzzle solvers."""

    program: str = next(fileinput.input()).strip()

    print('part_one', part_one(program))

    print('part_two', part_two(program))


if __name__ == '__main__':
    main()


def test_distance_11():
    assert(distance('roygbv') == 11)
def test_distance_30():
    assert(distance('vbgyor') == 30)
def test_distance_35():
    assert(distance('vvvvvv') == 35)

def test_longest_distance_32():
    assert(longest_distance('rybryb') == 32)
def test_longest_distance_33():
    assert(longest_distance('vrvbvg') == 33)
def test_longest_distance_55():
    assert(longest_distance('groovyyoyo') == 55)
def test_longest_distance_103():
    assert(longest_distance('roygbvroygbvroygbv') == 103)
