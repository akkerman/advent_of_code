"""2026 Day 2: Fulminating Farmland"""
import fileinput

waypoints: str = 'roygbv'
num_waypoints: int = len(waypoints)

def step_to_waypoint(start:str, end:str) -> int:
    """Calculate the number of steps to get from start to end."""
    start_idx: int = waypoints.index(start)
    end_idx: int = waypoints.index(end)
    if start_idx < end_idx:
        return end_idx - start_idx
    if start_idx > end_idx:
        return num_waypoints - start_idx + end_idx
    return num_waypoints

def distance(program:str):
    """Calculate the distance of the program."""
    location: str = waypoints[0]
    steps: int = 0
    for i in program:
        steps += step_to_waypoint(location, i)
        location = i
    return steps

def furthest_waypoint(start:str, program:str) -> str:
    """Calculate the furthest waypoint from the start given the program."""
    return max((program), key=lambda x: step_to_waypoint(start, x))


def longest_distance(program:str):
    """Calculate the longest distance of the program."""
    rewritten_program: list[str] = []
    
    end: str = 'r'
    start: str = 'r'
    while program:
        start = end
        end = furthest_waypoint(start, program)
        rewritten_program.append(end)
        program = program.replace(end, '', 1)

    return distance(''.join(rewritten_program))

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

def test_step_to_waypoint_gt():
    assert(step_to_waypoint('o', 'b') == 3)
def test_step_to_waypoint_lt():
    assert(step_to_waypoint('b', 'o') == 3)
def test_step_to_waypoint_eq():
    assert(step_to_waypoint('b', 'b') == 6)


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
