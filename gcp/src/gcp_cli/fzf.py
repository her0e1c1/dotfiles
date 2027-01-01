import subprocess


def fzf(rows: str, *options: str, env: dict[str, str] | None = None) -> str:
    result = subprocess.run(
        ["fzf", "--no-multi", *options],
        input=rows,
        stdout=subprocess.PIPE,
        encoding="utf-8",
        env=env,
        check=True,
    )
    return result.stdout.rstrip("\n")


def pick[T](
    prompt: str,
    header: str,
    choices: list[tuple[T, str]],
    more: bool,
    keep_order: bool,
    *,
    ansi: bool = False,
) -> T | None:
    options = [
        "--wrap",
        r"--delimiter=\t",
        "--with-nth=2..",
        "--accept-nth=1",
        "--prompt",
        f"{prompt} > ",
        "--header",
        header,
    ]
    if more:
        options.extend(["--bind", "ctrl-l:become(echo more)"])
    if ansi:
        options.append("--ansi")
    if keep_order:
        options.append("--no-sort")
    rows = "".join(f"{index}\t{label}\n" for index, (_, label) in enumerate(choices))
    selected = fzf(rows, *options)
    if selected == "more":
        return None
    return choices[int(selected)][0]
