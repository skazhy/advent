# Advent of Code 2026, day 4: Perilous Pier
# https://adventofcode.com/2026/day/4

from helpers import readlines

data = readlines(2026, 4)


def instruction_length(barcode):
    for i in range(1, len(barcode)):
        offset = 0
        ins = barcode[:i]
        slice_matching = False

        while True:
            slice = barcode[offset : offset + i]
            if not slice:
                break

            # Update `ins` and replace possible wildcards with actual color values
            ins = (
                "".join([b if a == "?" else a for (a, b) in zip(ins, slice)])
                + ins[len(slice) :]
            )

            if not all(s == "?" or s == i for (s, i) in zip(slice, ins)):
                slice_matching = False
                break
            slice_matching = True
            offset += i

        if slice_matching:
            return len(ins)
    return len(barcode)


print(sum(instruction_length(row) for row in data))
print(instruction_length("".join(data)))
