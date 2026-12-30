"""Independent finite qualification oracles, with no production imports."""
import csv
import math
import sys

M1, M2 = 4294967087, 4294944443
TRANSITIONS = (
    ((0, 1, 0), (0, 0, 1), (-810728, 1403580, 0)),
    ((0, 1, 0), (0, 0, 1), (-1370589, 0, 527612)),
)


def stream_jump(matrix, modulus):
    # Square 127 times using Python exact integers.
    for _ in range(127):
        matrix = tuple(tuple(
            sum(x * y for x, y in zip(row, column)) % modulus
            for column in zip(*matrix)
        ) for row in matrix)
    return matrix


def apply(matrix, words, modulus):
    return tuple(sum(x * y for x, y in zip(row, words)) % modulus for row in matrix)


def normal_rows(seed):
    def advance(word):
        return (69069 * word + 1) % 2**32

    for _ in range(50):
        seed = advance(seed)
    master = []
    for _ in range(6):
        seed = advance(seed)
        while seed >= M2:
            seed = advance(seed)
        master.append(seed)

    jumps = [stream_jump(matrix, modulus) for matrix, modulus in zip(TRANSITIONS, (M1, M2))]
    starts = [tuple(master[:3]), tuple(master[3:])]
    for slot in range(4):
        left, right = starts
        numerators = []
        for _ in range(16):
            left = apply(TRANSITIONS[0], left, M1)
            right = apply(TRANSITIONS[1], right, M2)
            delta = left[-1] - right[-1]
            numerators.append(delta if delta > 0 else delta + M1)
        u = [value / (M1 + 1) for value in numerators]
        values = [math.sqrt(-2 * math.log(x)) * math.cos(2 * math.pi * y)
                  for x, y in zip(u[::2], u[1::2])]
        yield [slot, *starts[0], *starts[1], *left, *right, *numerators, *values]
        starts = [apply(matrix, words, m) for matrix, words, m in zip(jumps, starts, (M1, M2))]


if __name__ == "__main__":
    csv.writer(sys.stdout, delimiter="\t", lineterminator="\n").writerows(normal_rows(2026))
