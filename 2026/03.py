"""2026 Day 3: Foggy Forest"""
import fileinput

Coord = tuple[int, int]

def count_squares(trees: set[Coord], include_rotations:bool = False) -> int:
    squares: int = 0
    for tx, ty in trees: # top
        for rx, ry in [(x,y) for (x,y) in trees if x > tx and y >= ty]: # right
            # distance from top to right
            dx,dy = rx - tx, ry - ty

            # skip points not level with the top point
            if not include_rotations and dy != 0:
                continue

            # check if left coord exists
            lx, ly = tx - dy, ty + dx
            if (lx, ly) not in trees:
                continue

            # check if bottom coord exists
            bx, by = rx - dy, ry + dx
            if (bx, by) not in trees:
                continue

            squares += 1

    return squares

def part_one(trees: set[Coord]):
    """Solution to part one."""
    return count_squares(trees)

def part_two(trees: set[Coord]):
    """Solution to part two."""
    return count_squares(trees, include_rotations=True)


def main():
    """Parse input file, pass to puzzle solvers."""
    trees: set[Coord] = set()

    y:int = 0
    for line in fileinput.input():
        chars = line.strip()
        for x, c in enumerate(chars):
            if c == '#':
              trees.add((x, y))
        y += 1

    print('part_one', part_one(trees))
    print('part_two', part_two(trees))

    assert part_one(trees) == 277
    assert part_two(trees) == 1103


if __name__ == '__main__':
    main()
