"""2026 Day 3: Foggy Forest"""
import fileinput

Coord = tuple[int, int]

def square_count(trees: set[Coord]) -> int:
    """ Count the number of squares formed by trees in the forest. """
    squares: int = 0
    for tl_x, tl_y in trees: # top left
        for tr_x, tr_y in [(x,y) for (x,y) in trees if y == tl_y and x > tl_x]: # top right
            for bl_x, bl_y in [(x,y) for (x,y) in trees if x == tl_x and y > tl_y]: # bottom left
                br_x, br_y = (tr_x, bl_y) # bottom right

                rectangle = [(tl_x, tl_y), (tr_x, tr_y), (bl_x, bl_y), (br_x, br_y)]

                if (br_x, br_y) not in trees:
                    continue

                # check if rectangle is a square
                if (br_x, br_y) in trees and (tr_x - tl_x) == (bl_y - tl_y):
                    squares += 1
                    # print('square: ', rectangle)

    return squares

def rotated_square_count(trees: set[Coord]) -> int:
    """ Count the number of rotated squares formed by trees in the forest. """
    squares: int = 0
    for tx, ty in trees: # top
        for rx, ry in [(x,y) for (x,y) in trees if x > tx and y > ty]: # right
            # distance from top to right
            dx,dy = rx - tx, ry - ty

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
    return square_count(trees)
        


def part_two(trees: set[Coord]):
    """Solution to part two."""
    return square_count(trees) + rotated_square_count(trees)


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


if __name__ == '__main__':
    main()

def test_part_one():
    """Test part one."""
    trees = {(0, 1), (3, 1), (0, 4), (0, 1)}
    assert part_one(trees) == 1

