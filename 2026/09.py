"""2026 Day 9: Peaceful Parlor"""
import fileinput

Coord = tuple[int,int]
Mainboard = dict[Coord,str]

base_printing_times = {
    '|':2,
    '-':3,
    'F':5,
    '7':7,
    'L':11,
    'J':13,
}

def printm(mainboard: Mainboard):
    max_x = max(x for x,y in mainboard.keys())
    max_y = max(y for x,y in mainboard.keys())
    for y in range(max_y+1):
        for x in range(max_x+1):
            c = mainboard.get((x,y), None)
            print(c, end='')
        print()

def score(mainboard: Mainboard) -> int:
    s = 0
    for (x,y), c in mainboard.items():
        if c not in base_printing_times:
            continue

        factor = 1 + x*1000 + y
        s = s + factor * base_printing_times[c]
        
    return s

def part_one(mainboard: Mainboard):
    """Solution to part one."""
    damaged: set[Coord] = { coord for coord, char in mainboard.items() if char == '.' }


    def left_obstructed(v: str|None) -> bool:
        return v is None or v in ('|', '7', 'J', '#')
    def right_obstructed(v: str|None) -> bool:
        return v is None or v in ('|', 'F', 'L', '#')
    def top_obstructed(v: str|None) -> bool:
        return v is None or v in ('-', 'J', 'L', '#')
    def bottom_obstructed(v: str|None) -> bool:
        return v is None or v in ('-', 'F', '7', '#')

    def left_trace(v: str|None) -> bool:
        return v in ('-', 'F', 'L')
    def right_trace(v: str|None) -> bool:
        return v in ('-', 'J', '7')
    def bottom_trace(v: str|None) -> bool:
        return v in ('|', 'L', 'J')
    def top_trace(v: str|None) -> bool:
        return v in ('|', '7', 'F')



    l = len(damaged)
    while True:
        for x,y in damaged.copy():
            top = mainboard.get((x,y-1), None)
            left = mainboard.get((x-1,y), None)
            right = mainboard.get((x+1,y), None)
            bottom = mainboard.get((x,y+1), None)

            if top_obstructed(top) and right_obstructed(right):
                mainboard[(x,y)] = '7'
                damaged.remove((x,y))
                continue
            if top_obstructed(top) and left_obstructed(left):
                mainboard[(x,y)] = 'F'
                damaged.remove((x,y))
                continue
            if bottom_obstructed(bottom) and left_obstructed(left):
                mainboard[(x,y)] = 'L'
                damaged.remove((x,y))
                continue
            if right_obstructed(right) and bottom_obstructed(bottom):
                mainboard[(x,y)] = 'J'
                damaged.remove((x,y))
                continue

            if left_trace(left) and right_trace(right):
                mainboard[(x,y)] = '-'
                damaged.remove((x,y))
                continue

            if top_trace(top) and bottom_trace(bottom):
                mainboard[(x,y)] = '|'
                damaged.remove((x,y))
                continue

            if top_trace(top) and right_trace(right):
                mainboard[(x,y)] = 'L'
                damaged.remove((x,y))
                continue

            if top_trace(top) and left_trace(left):
                mainboard[(x,y)] = 'J'
                damaged.remove((x,y))
                continue

            if bottom_trace(bottom) and right_trace(right):
                mainboard[(x,y)] = 'F'
                damaged.remove((x,y))
                continue

            if bottom_trace(bottom) and left_trace(left):
                mainboard[(x,y)] = '7'
                damaged.remove((x,y))
                continue

            if left_obstructed(left) and right_obstructed(right):
                mainboard[(x,y)] = '|'
                damaged.remove((x,y))
                continue

            if top_obstructed(top) and bottom_obstructed(bottom):
                mainboard[(x,y)] = '-'
                damaged.remove((x,y))
                continue


        if len(damaged) == l:
            break

        l = len(damaged)
  
    return score(mainboard)


def part_two(mainboard: Mainboard):
    """Solution to part two."""
    # printm(mainboard)
    return 'todo'


def main():
    """Parse input file, pass to puzzle solvers."""
    y=0
    mainboard: Mainboard = {}

    for line in fileinput.input():
        line = line.strip()
        for x,c in enumerate(line):
            mainboard[(x,y)] = c
        y += 1

    # too low: 7825549828
    print('part_one', part_one(mainboard))

    print('part_two', part_two(mainboard))


if __name__ == '__main__':
    main()
