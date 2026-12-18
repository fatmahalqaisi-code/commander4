"""Keep the original test entry point available for existing checkouts."""
from pathlib import Path
import subprocess

root = Path(__file__).resolve().parents[1]
raise SystemExit(subprocess.call(["lake", "test"], cwd=root))
