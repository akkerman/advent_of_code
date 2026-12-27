"""2026 Day 12: Unfathomable Workshop"""
import fileinput
import heapq
from collections import deque, defaultdict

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

def distances(graph: Graph, start: str) -> dict[str, int]:
    """Shortest distance from start to every reachable node."""
    dist: dict[str, int] = {}
    queue: list[tuple[int, str]] = [(0, start)]
    while queue:
        d, current = heapq.heappop(queue)
        if current in dist:
            continue
        dist[current] = d
        for neighbor, weight in graph[current].items():
            if neighbor not in dist:
                heapq.heappush(queue, (d + weight, neighbor))
    return dist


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

        return -1  # no path is found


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


        n = len(self.recursive)
        mid = n // 2

        names = {
            'T': f'T_{mid}_0',
            'B': f'B_{mid}_{n - 1}',
            'L': f'L_0_{mid}',
            'R': f'R_{n - 1}_{mid}',
        }
        graph: Graph = {side: {} for side in names}
        for side, begin in names.items():
            dist = distances(expanded, begin)
            for other, finish in names.items():
                if side != other and finish in dist:
                    graph[side][other] = dist[finish]


        return Room(self.name, self.mundane, self.recursive, graph)

def expand_all(rooms: dict[str, Room]) -> dict[str, Room]:
    """Expand every room one level, based on the current level."""
    return {name: room.expand(rooms) for name, room in rooms.items()}


def part_one(rooms: dict[str, Room]):
    """Solution to part one."""
    rooms = expand_all(rooms)  # recursive deployment: 5x5 rooms
    for _ in range(8):  # eight recursive expansions
        rooms = expand_all(rooms)

    return rooms['T'].graph['L']['R']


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


if __name__ == '__main__':
    main()
