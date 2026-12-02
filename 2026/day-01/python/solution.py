import sys

from functools import reduce
from operator import mul


def load_data(filename: str) -> list[int]:
    with open(filename) as f:
        return [int(line) for line in f]


def top_n(data: list[int], n: int = 3, reverse: bool = True):
    d = {}
    for i in data:
        if i in d:
            d[i] += 1
        else:
            d[i] = 1

    return reduce(
        mul,
        ([x[0] for x in sorted(d.items(), key=lambda item: item[1], reverse=reverse)[:3]]),
    )


if __name__ == "__main__":
    data = load_data(sys.argv[1])
    print("Part 1:", top_n(data))
    print("Part 2:", top_n(data, reverse=False))
