"""2026 Day 10: Icy Expanse"""
import fileinput
from collections import deque
from functools import lru_cache

Coord = tuple[int, int]

class Maze:
    def __init__(self):
        self.paths: set[Coord] = set()
        self.robots: set[Coord] = set()
        self.shelters: set[Coord] = set()

    def __repr__(self):
        return f'Maze(paths={self.paths}, robots={self.robots}, shelters={self.shelters})'

    def shortest(self, start: Coord, end: Coord) -> int:
        """Return the shortest distance between two points in the maze."""
        queue = deque([(start, 0)])
        visited = set([start])

        while queue:
            current, distance = queue.popleft()
            if current == end:
                return distance

            for dx, dy in [(-1, 0), (1, 0), (0, -1), (0, 1)]:
                neighbor = (current[0] + dx, current[1] + dy)
                if neighbor in self.paths and neighbor not in visited:
                    visited.add(neighbor)
                    queue.append((neighbor, distance + 1))

        return float('inf')  # Return infinity if no path exists


    def all_shortest_per_robot(self) -> dict[Coord, dict[Coord, int]]:
        """Return a dictionary of shortest distances from each robot to each shelter."""
        distances: dict[Coord, dict[Coord, int]] = {}
        for robot in self.robots:
            distances[robot] = {}
            for shelter in self.shelters:
                distance = self.shortest(robot, shelter)
                distances[robot][shelter] = distance
        return distances


    def minimal_total_distance(self) -> int:
        """Return the minimal total distance for all robots to reach shelters."""
        distances = self.all_shortest_per_robot()
        robots = list(self.robots)

        @lru_cache(maxsize=None)
        def best(robot_index: int, free_shelters: frozenset[Coord]) -> int:
            if robot_index == len(self.robots):
                return 0  # All robots have been assigned

            min_distance = float('inf')

            for shelter in free_shelters:
                dist = distances[robots[robot_index]][shelter]
                if dist == float('inf'):
                    continue  # Skip if no path exists
                rest = best(robot_index + 1, free_shelters - {shelter})
                min_distance = min(min_distance, dist + rest)

            return int(min_distance)

        return best(0, frozenset(self.shelters))


    def print_maze(self):
        """Print the maze for debugging purposes."""
        if not self.paths:
            print("Maze is empty.")
            return

        min_x = min(x for x, _ in self.paths) - 1
        max_x = max(x for x, _ in self.paths) + 1
        min_y = min(y for _, y in self.paths) - 1
        max_y = max(y for _, y in self.paths) + 1

        for y in range(min_y, max_y + 1):
            row = ''
            for x in range(min_x, max_x + 1):
                coord = (x, y)
                if coord in self.robots:
                    row += '@'
                elif coord in self.shelters:
                    row += 'S'
                elif coord in self.paths:
                    row += '.'
                else:
                    row += '#'
            print(row)

def part_one(mazes: list[Maze]):
    """Solution to part one."""
    product = 1
    for i,maze in enumerate(mazes):
        minimal = maze.minimal_total_distance()
        product *= minimal 
    return product


def part_two(lines):
    """Solution to part two."""
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    mazes: list[Maze] = []
    maze: Maze = Maze()

    y = 0
    for line in fileinput.input():
        line = line.strip()
        if not line:
            mazes.append(maze)
            maze = Maze()
            y = 0
            continue

        for x, c in enumerate(line):
            if c == '.':
                maze.paths.add((x, y))
            elif c == '@':
                maze.paths.add((x, y))
                maze.robots.add((x, y))
            elif c == 'S':
                maze.paths.add((x, y))
                maze.shelters.add((x, y))

        y += 1
        

    mazes.append(maze)  # Append the last maze if not already appended

    print('part_one', part_one(mazes))

    print('part_two', part_two(mazes))


if __name__ == '__main__':
    main()
