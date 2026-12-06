"""2026 Day 6: Obscured Airfield"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from utils import perf_timer


Graph = defaultdict[str, set[str]] 

def distance_sum(g: Graph, start: str) -> int:
    """Som van de kortste-padafstanden van start naar alle andere nodes."""
    dist = {start: 0}
    q = deque([start])
    while q:
        node = q.popleft()
        for neighbor in g[node]:
            if neighbor not in dist:
                dist[neighbor] = dist[node] + 1
                q.append(neighbor)
    assert len(dist) == len(g)  # graaf moet samenhangend zijn
    return sum(dist.values())



def middle_point(g: Graph) -> str:
    """Vind de node met de kleinste som van kortste-padafstanden naar alle andere nodes."""
    return min(g, key=lambda start: distance_sum(g, start))

def part_one(g: Graph):
    """Solution to part one."""
    return middle_point(g)

def part_two(lines):
    """Solution to part two."""
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    g: Graph = defaultdict(set)

    for line in fileinput.input():
        line = line.strip()
        f, t = line.split('-')
        for n in t.split(','):
            g[f].add(n)
            g[n].add(f)
        
    print('part_one', part_one(g))

    print('part_two', part_two(g))


if __name__ == '__main__':
    main()
