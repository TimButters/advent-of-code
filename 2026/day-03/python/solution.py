import sys

from math import sqrt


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


def distance(p1: tuple[int, int], p2: tuple[int, int]):
    x1, y1 = p1
    x2, y2 = p2
    return sqrt((x1 - x2)**2 + (y1 - y2)**2)


def count_squares_rotated(trees: list[tuple[int, int]]):
    num_trees = 0
    while trees:
        x1, y1 = trees.pop()
        for tree in trees:
            x2, y2 = tree
            xdiff = x2 - x1
            ydiff = y2 - y1

            p1 = ((x1 - ydiff), (y1 + xdiff))
            p2 = ((x2 - ydiff), (y2 + xdiff))
            if p1 in trees and p2 in trees:
                num_trees += 1

            q1 = ((x1 + ydiff), (y1 - ydiff))
            q2 = ((x2 + ydiff), (y2 - ydiff))
            if q1 in trees and q2 in trees:
                num_trees += 1
    return num_trees


if __name__ == "__main__":
    trees = load_data(sys.argv[1])
    print("Part 1:", count_squares(trees.copy()))
    print("Part 1:", count_squares_rotated(trees))
