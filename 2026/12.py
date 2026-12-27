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

def shortest_path(graph: Graph, start: str, end: str) -> int:
    """Find the shortest path from start to end in a weighted graph."""
    queue: list[tuple[int, str]] = [(0, start)]
    visited: set[str] = set()

    while queue:
        distance, current = heapq.heappop(queue)
        if current == end:
            return distance
        if current in visited:
            continue
        visited.add(current)

        for neighbor, weight in graph[current].items():
            if neighbor not in visited:
                heapq.heappush(queue, (distance + weight, neighbor))

    return -1  # Return -1 if no path is found



def grid_to_weighted_graph(grid: set[Coord]) -> Graph:
    """Convert a grid of coordinates to a weighted graph."""

    def shortest_path(start: Coord, end: Coord) -> int:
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


    # print(f'Vertices: {vertices}')
    # print(f'Grid: {grid}')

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

            path_length = shortest_path(start, end)
            if path_length == -1:
                continue

            graph[start_name][end_name] = path_length
            graph[end_name][start_name] = path_length
            calculated.add((start, end))

    return graph


class Room:
    """A room in the workshop."""

    def __init__(self, name: str, mundane: list[str], recursive: list[str], graph: Graph|None = None):
        self.name = name
        self.recursive = recursive
        self.mundane = mundane
        if graph is not None:
            self.graph = graph
        else:
            self.graph = grid_to_weighted_graph(list_to_grid(mundane))

    def __repr__(self):
        return f'Room "{self.name}"'

    def expand(self, rooms: dict[str, 'Room']):
        """Expand the room into a larger grid."""

        expanded: Graph = defaultdict(defaultdict)

        for y, line in enumerate(self.recursive):
            for x, name in enumerate(line):
                if name not in rooms:
                    raise ValueError(f'Room "{name}" not found in rooms')
                for start_name, neighbours in rooms[name].graph.items():
                    new_start = f'{start_name}_{x}_{y}'
                    expanded[new_start] = {f'{end_name}_{x}_{y}': weight for end_name, weight in neighbours.items()}
                    if start_name == 'T' and f'B_{x}_{y-1}' in expanded:
                        expanded[new_start][f'B_{x}_{y-1}'] = 1
                        expanded[f'B_{x}_{y-1}'][new_start] = 1
                    elif start_name == 'L' and f'R_{x-1}_{y}' in expanded:
                        expanded[new_start][f'R_{x-1}_{y}'] = 1
                        expanded[f'R_{x-1}_{y}'][new_start] = 1


        graph: Graph = defaultdict(defaultdict)

        n = len(self.recursive)

        mid = n // 2

        def middle(name: str) -> bool:
            """Is this one of the four middle entrances of the expanded room?"""
            side, x, y = name.split('_')
            x, y = int(x), int(y)
            return ((side == 'T' and (x, y) == (mid, 0))
                    or (side == 'B' and (x, y) == (mid, n - 1))
                    or (side == 'L' and (x, y) == (0, mid))
                    or (side == 'R' and (x, y) == (n - 1, mid)))

        for start, end in [(s,e) for s in expanded for e in expanded if s != e]:
            if not (middle(start) and middle(end)):
                continue
            s = start.split('_')[0]
            e = end.split('_')[0]
            if s not in graph:
                graph[s] = {}
            if e not in graph:
                graph[e] = {}
            weight = shortest_path(expanded, start, end)
            if weight > 0:
                graph[s][e] = weight
                graph[e][s] = weight


        return Room(self.name, self.mundane, self.recursive, graph)



def print_outer_paths(room: Room, rooms: dict[str, Room]):
    """Expand a room and print the paths between its outer vertices."""
    graph = room.expand(rooms).graph
    n = str(len(room.recursive)-1)
    def rand(name:str) -> bool:
        x,y= None, None
        if '_' in name:
            name, x, y = name.split('_')

        if name == 'T' and (y == '0' or y is None):
            return True
        if name == 'B' and (y == n or y is None):
            return True
        if name == 'L' and (x == '0' or x is None):
            return True
        if name == 'R' and (x == n or x is None):
            return True

        return False

    for start, neighbours in graph.items():
        for end, weight in neighbours.items():
            if rand(start) and rand(end):
                print(f'{start} -> {end}: {weight}')


def part_one(rooms: dict[str, Room]):
    """Solution to part one."""
     
    for _ in range(0, 8):
        new_rooms: dict[str, Room] = {}
        for name, room in rooms.items():
            new_rooms[name] = room.expand(rooms)
        rooms = new_rooms

    # for the last expansion only T is needed
    return rooms['T'].expand(rooms).graph['L']['R']


def part_two(lines):
    """Solution to part two."""
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    rooms: dict[str, Room] = {}

    name: str = ''
    mundane: list[str] = []
    recursive: list[str] = []

    for line in fileinput.input():
        line = line.strip()
        if not line:
            continue

        if 'Room' in line:
            if name != '':
                rooms[name] = Room(name, mundane, recursive)
            name = line.split('"')[1]
            mundane = []
            recursive = []
            continue


        if '#' in line:
            mundane.append(line)
        else:
            recursive.append(line)


    rooms[name] = Room(name, mundane, recursive)

    print('part_one', part_one(rooms))

    print('part_two', part_two(rooms))


if __name__ == '__main__':
    main()
