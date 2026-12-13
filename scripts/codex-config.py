# /// script
# requires-python = ">=3.11"
# dependencies = ["tomlkit==0.14.0"]
# ///
import os
import stat
import tomllib
from pathlib import Path
from tempfile import NamedTemporaryFile

import tomlkit

root = Path(__file__).resolve().parent.parent
defaults = tomllib.loads((root / "config/codex/defaults.toml").read_text())
allowed = {"model", "model_reasoning_effort", "model_reasoning_summary", "service_tier"}
if defaults.keys() != allowed or not all(isinstance(value, str) for value in defaults.values()):
    raise SystemExit("Expected exactly the four shared Codex defaults.")

home = Path(os.environ.get("CODEX_HOME") or Path.home() / ".codex").expanduser()
target = home / "config.toml"
if target.is_symlink() or (target.exists() and not target.is_file()):
    raise SystemExit("Codex config is not a regular file. Shared defaults were not applied.")

before = target.read_bytes() if target.exists() else None
try:
    original = before.decode() if before is not None else ""
    baseline = tomllib.loads(original)
    document = tomlkit.parse(original)
except (UnicodeDecodeError, tomllib.TOMLDecodeError, tomlkit.exceptions.ParseError):
    raise SystemExit("Existing Codex config is not valid TOML. Shared defaults were not applied.") from None
if before is not None and all(document.get(key) == value for key, value in defaults.items()):
    print("Shared Codex defaults already match.")
    raise SystemExit(0)

document.update(defaults)
after = tomlkit.dumps(document)
if tomllib.loads(after) != {**baseline, **defaults}:
    raise SystemExit("Applying the shared defaults would change other Codex settings.")

home.mkdir(mode=0o700, parents=True, exist_ok=True)
mode = stat.S_IMODE(target.stat().st_mode) if before is not None else 0o600
with NamedTemporaryFile(mode="w", encoding="utf-8", dir=home, delete=False) as handle:
    pending = Path(handle.name)
    try:
        os.fchmod(handle.fileno(), mode)
        handle.write(after)
        handle.close()
        if target.is_symlink() or (target.read_bytes() if target.exists() else None) != before:
            raise SystemExit("Codex config changed while applying defaults. Run the task again.")
        pending.replace(target)
    finally:
        pending.unlink(missing_ok=True)

print("Applied shared Codex defaults.")
