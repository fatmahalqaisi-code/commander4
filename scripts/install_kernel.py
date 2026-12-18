"""Install the local Lean 4 notebook kernel for this checkout."""
import json
import subprocess
import sys
import tempfile
from pathlib import Path
from jupyter_client.kernelspec import KernelSpecManager
from install_highlighting import install_highlighting

root = Path(__file__).resolve().parents[1]
subprocess.run(["lake", "build", "Commander4Notebook"], cwd=root, check=True)
spec = {
    "argv": [sys.executable, str(root / "support" / "kernel.py"), "-f", "{connection_file}"],
    "display_name": "Commander4 (Lean 4)",
    "language": "lean4",
}
with tempfile.TemporaryDirectory() as folder:
    Path(folder, "kernel.json").write_text(json.dumps(spec), encoding="utf-8")
    print(KernelSpecManager().install_kernel_spec(folder, "commander4-lean", user=True))
install_highlighting()
