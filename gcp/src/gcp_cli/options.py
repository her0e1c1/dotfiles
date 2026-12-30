import typer


def single_value(ctx: typer.Context, values: list[str] | None) -> list[str] | None:
    if not values:
        return values
    if len(values) > 1 or not values[0]:
        raise typer.BadParameter("Provide one non-empty value.")
    if values[0].startswith("-") and any(
        values[0] in param.opts for param in ctx.command.get_params(ctx)
    ):
        raise typer.BadParameter(f"Missing value before {values[0]}.")
    return values


def non_option(value: str) -> str:
    if not value or value.startswith("-"):
        raise typer.BadParameter("Provide a value that does not start with '-'.")
    return value
