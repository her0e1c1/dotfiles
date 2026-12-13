# /// script
# requires-python = ">=3.11"
# dependencies = ["tomlkit==0.14.0"]
# ///
# tomlkit keeps the comments and layout of the rest of the Codex config.
import os
import tomllib
from pathlib import Path

import tomlkit

defaults = tomllib.loads((Path(__file__).parent.parent / "config/codex/defaults.toml").read_text())
target = Path(os.environ.get("CODEX_HOME") or Path.home() / ".codex") / "config.toml"
config = tomlkit.parse(target.read_text()) if target.exists() else tomlkit.document()
config.update(defaults)
target.parent.mkdir(parents=True, exist_ok=True)
target.write_text(tomlkit.dumps(config))
print(f"Applied shared Codex defaults to {target}.")
