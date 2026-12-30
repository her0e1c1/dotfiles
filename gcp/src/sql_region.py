import sys
from pathlib import Path

from gcp_cli.target import read_target

print(read_target(Path(sys.argv[1])).region)
