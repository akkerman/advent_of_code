"""2026 Day 7: Lava Flows"""
import fileinput
import re
from collections import deque, defaultdict
from z3 import ArithRef, Real, Solver, sat

re_at = re.compile(r'^(\S+) is at (\d+),(\d+)$') 
re_from = re.compile(r'^(\S+) is ([+-]?\d+),([+-]?\d+) from (\S+)$')
re_between = re.compile(r'^(\S+) is between (\S+) and (\S+)$')

Instruction = tuple[str, list[str], tuple[int, int]]

def parse_instruction(instruction: str) -> Instruction:
    """returns (kind, names, data)."""
    if m := re_at.match(instruction):
        name, x, y = m.groups()
        return ('at', [name], (int(x), int(y)))
    if m := re_from.match(instruction):
        name, dx, dy, other = m.groups()
        return ('from', [name, other], (int(dx), int(dy)))
    if m := re_between.match(instruction):
        name, a, b = m.groups()
        return ('between', [name, a, b], (0,0))

    assert False, f"unrecognized instruction: {instruction}"


def part_one(instructions: list[str]) -> str:
    """Solution to part one."""
    found: dict[str, tuple[int, int]] = {}

    q: deque[Instruction] = deque([parse_instruction(i) for i in instructions])

    while q:
        if 'SHOVEL' in found:
            x, y = found['SHOVEL']
            return f"SHOVEL is at {x},{y}"

        kind, names, data = q.popleft()

        if kind == 'at':
            name = names[0]
            x, y = data
            found[name] = (x, y)
            continue

        if kind == 'from':
            name, other = names
            dx, dy = data
            if other in found:
                x, y = found[other]
                found[name] = (x + dx, y + dy)
            else:
                q.append((kind, names, data))
            continue

        if kind == 'between':
            name, a, b = names
            if a in found and b in found:
                x1, y1 = found[a]
                x2, y2 = found[b]
                found[name] = ((x1 + x2) // 2, (y1 + y2) // 2)
            else:
                q.append((kind, names, data))
            continue

    assert False, "SHOVEL not found"


def relevant_instructions(instructions: list[str]) -> list[Instruction]:
    """Return the instructions that are relevant to X."""
    parsed = [parse_instruction(i) for i in instructions]

    # save the index of each instruction for each name
    lookup: dict[str, list[int]] = defaultdict(list)
    for i, (_, names, _) in enumerate(parsed):
        for name in names:
            lookup[name].append(i)

    seen_instructions: set[str] = {'X'}
    seen_indices: set[int] = set()

    # search starting from X
    q = deque(['X'])

    while q: 
        name = q.popleft()
        for i in lookup[name]:
            if i in seen_indices:
                continue
            seen_indices.add(i)
            _, names, _ = parsed[i]
            for n in names:
                if n not in seen_instructions:
                    seen_instructions.add(n)
                    q.append(n)

    return [parsed[i] for i in seen_indices]

def solve(instructions: list[Instruction]) -> str:
    pos: dict[str, tuple[ArithRef, ArithRef]] = {}

    def var(name: str) -> tuple[ArithRef, ArithRef]:
        if name not in pos:
            pos[name] = (Real(f"{name}_x"), Real(f"{name}_y"))
        return pos[name]

    s = Solver()

    for kind, names, (a, b) in instructions:
       if kind == 'at':
           (n,) = names
           s.add(var(n)[0] == a, var(n)[1] == b)

       elif kind == 'from':
           n, other = names
           s.add(var(n)[0] == var(other)[0] + a,
                 var(n)[1] == var(other)[1] + b)

       elif kind == 'between':
           n, p, q = names
           s.add(2 * var(n)[0] == var(p)[0] + var(q)[0],
                 2 * var(n)[1] == var(p)[1] + var(q)[1])


    assert s.check() == sat
    m = s.model()
    a, b = pos['X']
    return f"X is at {int(m[a].as_fraction())},{int(m[b].as_fraction())}"



def part_two(instructions: list[str]):
    """Solution to part two."""
    relevant: list[Instruction] = relevant_instructions(instructions)
    return solve(relevant)

def main():
    """Parse input file, pass to puzzle solvers."""
    instructions: list[str] = []
    for line in fileinput.input():
        line = line.strip()
        instructions.append(line)

    print('part_one', part_one(instructions))

    print('part_two', part_two(instructions))


if __name__ == '__main__':
    main()
