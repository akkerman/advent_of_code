"""2026 Day 3: Foggy Forest"""
import fileinput

Coord = complex

def count_squares(trees: set[Coord], include_rotations:bool = False) -> int:
    squares: int = 0
    for top in trees:
        for right in trees:
            if not (right.real > top.real and right.imag >= top.imag):
                continue

            # distance from top to right
            dist2right = right - top
            # distance from right to bottom or top to left
            dist2down = dist2right * 1j

            # skip points not level with the top point
            if not include_rotations and dist2right.imag != 0:
                continue

            # check if left coord exists
            if top + dist2down not in trees:
                continue

            # check if bottom coord exists
            if right + dist2down not in trees:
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

    for y, line in enumerate(fileinput.input()):
        chars = line.strip()
        for x, c in enumerate(chars):
            if c == '#':
                trees.add(x + y * 1j)


    print('part_one', part_one(trees))
    print('part_two', part_two(trees))

if __name__ == '__main__':
    main()
