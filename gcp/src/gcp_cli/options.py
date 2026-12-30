from itertools import takewhile

from typer._click import Context
from typer.core import TyperCommand, TyperOption


class Command(TyperCommand):
    option_prefix = "-"

    def parse_args(self, ctx: Context, args: list[str]) -> list[str]:
        if not ctx.resilient_parsing:
            options = list(takewhile(lambda arg: arg != "--", args))
            if "-h" in options or "--help" in options:
                return super().parse_args(ctx, ["--help"])
            values = {
                flag
                for param in self.params
                if isinstance(param, TyperOption)
                and not param.is_flag
                and not param.count
                for flag in param.opts
            }
            for i, arg in enumerate(options):
                if arg in values and (
                    i + 1 == len(options)
                    or options[i + 1].startswith(self.option_prefix)
                ):
                    ctx.fail(f"{arg} requires a value.")
        return super().parse_args(ctx, args)
