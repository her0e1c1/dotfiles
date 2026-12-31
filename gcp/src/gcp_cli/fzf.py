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
