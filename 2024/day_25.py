with open("inputs/day_25.txt", "r") as input_file:
    input = input_file.read()


def pin_heights(schematic) -> list[int]:
    pin_heights = [0, 0, 0, 0, 0]
    for row in schematic[1:-1]:
        for i, cell in enumerate(row):
            if cell == "#":
                pin_heights[i] += 1

    return pin_heights


def compatible_locks_and_keys(input) -> int:
    keys = []
    locks = []
    for raw_schematic in input.split("\n\n"):
        schematic = raw_schematic.splitlines()
        (keys if schematic[0] == "....." else locks).append(schematic)

    compatible = 0
    for lock_heights in (pin_heights(lock) for lock in locks):
        for key_heights in (pin_heights(key) for key in keys):
            if all(kh + lh < 6 for kh, lh in zip(key_heights, lock_heights)):
                compatible += 1

    return compatible


example = """\
#####
.####
.####
.####
.#.#.
.#...
.....

#####
##.##
.#.##
...##
...#.
...#.
.....

.....
#....
#....
#...#
#.#.#
#.###
#####

.....
.....
#.#..
###..
###.#
###.#
#####

.....
.....
.....
#....
#.#..
#.#.#
#####
"""

assert compatible_locks_and_keys(example) == 3

print(compatible_locks_and_keys(input))  # 3090
assert compatible_locks_and_keys(input) == 3090
