"""2026 Day 12: Unfathomable Workshop"""
import fileinput
import heapq
import re
from collections import deque, defaultdict, Counter
from functools import lru_cache
from utils import perf_timer

Coord = tuple[int, int]
Graph = dict[str, dict[str, int]]

def list_to_grid(lines: list[str]) -> set[Coord]:
    """Convert a list of strings to a grid of coordinates."""
    grid: set[Coord] = set()
    for y, line in enumerate(lines):
        for x, char in enumerate(line):
            if char == '.':
                grid.add((x, y))
    return grid

def shortest_path(grid: set[Coord], start: Coord, end: Coord) -> int:
    """Find the shortest path from start to end in a weighted graph."""
    queue: deque[tuple[int, Coord]] = deque([(0, start)])
    visited: set[Coord] = set()

    while queue:
        distance, current = queue.popleft()
        if current == end:
            return distance
        if current in visited:
            continue
        visited.add(current)

        x, y = current
        for dx, dy in [(-1, 0), (1, 0), (0, -1), (0, 1)]:
            neighbor = (x + dx, y + dy)
            if neighbor in grid and neighbor not in visited:
                queue.append((distance + 1, neighbor))

    return -1  # Return -1 if no path is found



def grid_to_weighted_graph(grid: set[Coord]) -> Graph:
    """Convert a grid of coordinates to a weighted graph."""
    max_x = max(x for x, _ in grid)
    max_y = max(y for _, y in grid)

    mid_y = max_y // 2
    mid_x = max_x // 2

    vertices: dict[str, Coord] = {
            'T': (mid_x, 0),
            'R': (max_x, mid_y),
            'B': (mid_x, max_y),
            'L': (0, mid_y),
            }


    print(f'Vertices: {vertices}')
    print(f'Grid: {grid}')

    graph: Graph = defaultdict(defaultdict)

    calculated: set[tuple[Coord, Coord]] = set()

    for start_name in vertices:
        if start_name not in graph:
            graph[start_name] = {}
        start = vertices[start_name]
        for end_name in vertices:
            end = vertices[end_name]
            if start == end:
                continue
            if (start, end) in calculated or (end, start) in calculated:
                continue

            path_length = shortest_path(grid, start, end)
            if path_length == -1:
                continue

            graph[start_name][end_name] = path_length
            graph[end_name][start_name] = path_length
            calculated.add((start, end))

    return graph


class Room:
    """A room in the workshop."""

    def __init__(self, name: str):
        self.name = name
        self.recursive: list[str] = []
        self.mundane: list[str] = []

    def __repr__(self):
        return f'Room "{self.name}"'




def part_one(rooms: list[Room]):
    """Solution to part one."""
    for room in rooms:
        print("\nProcessing room:", room.name)
        grid = list_to_grid(room.mundane)
        graph = grid_to_weighted_graph(grid)

        for start, neighbours in graph.items():
            if not neighbours:
                print(f'No paths from {start}')
                continue
            for end, weight in neighbours.items():
                print(f'path from {start} to {end} has length {weight}')

    return 'todo'


def part_two(lines):
    """Solution to part two."""
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    room: Room|None = None
    rooms: list[Room] = []
    for line in fileinput.input():
        line = line.strip()
        if not line:
            continue

        if 'Room' in line:
            if room is not None:
                rooms.append(room)
            room = Room(line.split('"')[1])
            continue

        assert room is not None, f'Line "{line}" is not in a room'

        if '#' in line:
            room.mundane.append(line)
        else:
            room.recursive.append(line)



    if room is not None:
        rooms.append(room)


    # for r in rooms:
    #     print(r)
    #     print()
    #     for line in r.recursive:
    #         print(line)
    #     print()
    #     for line in r.mundane:
    #         print(line)
    #     print()


    print('part_one', part_one(rooms))

    print('part_two', part_two(rooms))


if __name__ == '__main__':
    main()
