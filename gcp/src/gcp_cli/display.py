from rich.cells import cell_len, set_cell_size


def display(value):
    return "".join(c if c.isprintable() else " " for c in value)


def table(rows: list[tuple[str, ...]]) -> str:
    widths = [max(map(cell_len, column)) for column in zip(*rows, strict=True)]
    return "".join(
        "  ".join(
            set_cell_size(cell, width) for cell, width in zip(row, widths, strict=True)
        ).rstrip()
        + "\n"
        for row in rows
    )
