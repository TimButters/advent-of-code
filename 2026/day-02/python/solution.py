import sys

from itertools import cycle


def load_data(filename: str):
    with open(filename) as f:
        return f.read().strip()


def count_steps(program: str):
    s = 0
    num_steps = 0
    current_steps = 0
    for p in cycle("roygbv"):
        if s == len(program):
            break

        if program[s] == p:
            num_steps += current_steps
            current_steps = 0
            s += 1

        current_steps += 1
    return num_steps


def distances(position: str):
    pattern = ["r", "o", "y", "g", "b", "v"]
    distances = [6, 1, 2, 3, 4, 5]
    pattern_idxs = {v: i for i, v in enumerate(pattern)}
    i = pattern_idxs[position]
    return sorted(
        zip(distances, pattern[i:] + pattern), key=lambda x: x[0], reverse=True
    )


def distance_dict():
    return {p: distances(p) for p in "roygbv"}


def max_distance(program: str):
    d = distance_dict()

    p = "r"
    num_steps = 0
    while program:
        distances = d[p]
        for distance, position in distances:
            if position in program:
                num_steps += distance
                idx = program.find(position)
                p = position
                program = program[:idx] + program[idx + 1:]
                break
    return num_steps


if __name__ == "__main__":
    program = load_data(sys.argv[1])

    print("Part 1:", count_steps(program))

    print("Part 2:", max_distance(program))
