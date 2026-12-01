from functools import cache

with open("inputs/day_21.txt", "r") as input_file:
    input = input_file.read().splitlines()

numeric_coords = {
    "7": (0, 0), "8": (0, 1), "9": (0, 2),
    "4": (1, 0), "5": (1, 1), "6": (1, 2),
    "1": (2, 0), "2": (2, 1), "3": (2, 2),
    "gap": (3, 0), "0": (3, 1), "A": (3, 2),
}
direction_coords = {
    "gap": (0, 0), "^": (0, 1), "A": (0, 2),
    "<": (1, 0), "v": (1, 1), ">": (1, 2),
}


def candidates(pad: dict, b1: str, b2: str) -> list[str]:
    b1r, b1c = pad[b1]
    b2r, b2c = pad[b2]
    dr, dc = abs(b2r - b1r), abs(b2c - b1c)

    row_moves = ("v" if b2r > b1r else "^") * dr
    column_moves = (">" if b2c > b1c else "<") * dc

    if dr == 0:
        return [column_moves + "A"]
    if dc == 0:
        return [row_moves + "A"]

    paths = []

    direction = 1 if b2r > b1r else -1
    if pad["gap"] not in [(r, b1c) for r in range(b1r, b2r + direction, direction)]:
        paths.append(row_moves + column_moves + "A")

    direction = 1 if b2c > b1c else -1
    if pad["gap"] not in [(b1r, c) for c in range(b1c, b2c + direction, direction)]:
        paths.append(column_moves + row_moves + "A")

    return paths


@cache
def cost(b1: str, b2: str, depth: int, numeric: bool = False) -> int:
    if depth == 0:
        return 1

    sequence_costs = []
    for sequence in candidates(numeric_coords if numeric else direction_coords, b1, b2):
        sequence_cost = 0
        for prev, step in zip("A" + sequence, sequence):
            sequence_cost += cost(prev, step, depth - 1, False)
        sequence_costs.append(sequence_cost)

    return min(sequence_costs)


def code_length(code: str, depth: int) -> int:
    return sum(cost(prev, step, depth, True) for prev, step in zip("A" + code, code))


def complexities(input, direction_robots=2):
    return [int(code[:-1]) * code_length(code, direction_robots + 1) for code in input]


# pt1:
assert sum(complexities(input)) == 203814
print(sum(complexities(input)))  # 203814

# pt2:
assert sum(complexities(input, 25)) == 248566068436630
print(sum(complexities(input, 25)))  # 248566068436630
