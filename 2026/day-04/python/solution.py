import sys
from math import ceil


def load_input(filename: str):
    with open(filename) as f:
        return [list(line.strip()) for line in f]


def count_instructions(barcode: list[str]):
    subset = [barcode[0]]
    for bar in barcode[1:]:
        labelled_subset = []
        i = 0
        for s in subset:
            if s == "?":
                labelled_subset.append(i)
                i += 1
            else:
                labelled_subset.append(s)
        candidate = labelled_subset * ceil(len(barcode) / len(subset))

        qs = {}
        match = True
        for b, c in zip(barcode, candidate):
            if isinstance(c, int):
                if b != "?":
                    if c in qs:
                        if qs[c] != b:
                            match = False
                            break
                    else:
                        qs[c] = b
            elif b != c and b != "?":
                match = False
                break
        if match:
            return len(subset)

        subset.append(bar)
    return len(barcode)


def process_barcodes(barcodes):
    return sum([count_instructions(barcode) for barcode in barcodes])


if __name__ == "__main__":
    filename = sys.argv[1]
    barcodes = load_input(filename)

    print("Part 1:", process_barcodes(barcodes))

    long_barcode = [b for barcode in barcodes for b in barcode]
    print("Part 2:", process_barcodes([long_barcode]))
