import sys
from collections.abc import Sequence


def print_table(rows: Sequence[Sequence[str]]) -> None:
    widths = [max(map(len, column)) for column in zip(*rows)]
    for row in rows:
        cells = [value.ljust(width) for value, width in zip(row[:-1], widths)]
        print("  ".join([*cells, row[-1]]))


if __name__ == "__main__":
    print_table([line.rstrip("\n").split("\t") for line in sys.stdin])
