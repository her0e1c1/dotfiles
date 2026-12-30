from collections.abc import Sequence


def format_table(rows: Sequence[Sequence[str]]) -> str:
    widths = [max(map(len, column)) for column in zip(*rows)]
    lines = []
    for row in rows:
        cells = [value.ljust(width) for value, width in zip(row[:-1], widths)]
        lines.append("  ".join([*cells, row[-1]]))
    return "\n".join(lines)
