"""2026 Day 4: Perilous Pier"""
import fileinput

def can_reproduce(barcode: str, instruction_length: int) -> bool:
    """Check if the barcode can be reproduced with the given instruction length."""
    groups: list[set[str]] = [set() for _ in range(instruction_length)]
    for i, c in enumerate(barcode):
        if c == '?':
            continue
        s = groups[i % instruction_length]
        s.add(c)
        if len(s) > 1:
            return False

    return True

def min_instructions(barcode: str) -> int:
    """Determine the minimum number of instructions to reproduce the given barcode"""
    for instruction_length in range(1, len(barcode) + 1):
        if can_reproduce(barcode, instruction_length):
            return instruction_length
    return len(barcode)

def part_one(barcodes: list[str]):
    """Solution to part one."""
    return sum(min_instructions(b) for b in barcodes)


def part_two(barcodes: list[str]):
    """Solution to part two."""
    massive_barcode = ''.join(barcodes)
    return min_instructions(massive_barcode)


def main():
    """Parse input file
pass to puzzle solvers."""
    barcodes: list[str] = []
    for line in fileinput.input():
        line = line.strip()
        
        barcodes.append(line)


    print('part_one', part_one(barcodes))

    print('part_two', part_two(barcodes))


if __name__ == '__main__':
    main()

def test_min_instructions_l1():
    assert min_instructions('rgbrgbrgbr') == 3
def test_min_instructions_l2():
    assert min_instructions('?rv') == 2
def test_min_instructions_l3():
    assert min_instructions('o??v???y') == 5
def test_min_instructions_l4():
    assert min_instructions('??bg?v??') == 4
def test_min_instructions_l5():
    assert min_instructions('??b?????') == 1
def test_min_instructions_l6():
    assert min_instructions('???') == 1

def test_min_instructions_part2():
    assert min_instructions('rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r') == 16
