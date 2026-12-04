import sys


def load_data(filename: str):
    with open(filename) as f:
        lines = f.readlines()

    trees = []
    for y, line in enumerate(lines):
        for x, p in enumerate(line):
            if p == "#":
                trees.append((x, y))
    return trees


def count_squares(trees: list[tuple[int, int]]):
    num_trees = 0
    while trees:
        x, y = trees.pop()
        xs = [p for p in trees if p[0] == x]
        for (nx, ny) in xs:
            diff = abs(ny - y)
            if (((x - diff, y) in trees and (x - diff, ny) in trees)
            or ((x + diff, y) in trees and (x + diff, ny) in trees)):
                num_trees += 1
    return num_trees


if __name__ == "__main__":
    trees = load_data(sys.argv[1])
    print(count_squares(trees))
