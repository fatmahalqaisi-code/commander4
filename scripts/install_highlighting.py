"""Install the bundled Lean 4 language extension for the current Jupyter user."""
from pathlib import Path
import shutil
from jupyter_core.paths import jupyter_data_dir


def install_highlighting():
    source = Path(__file__).resolve().parents[1] / "support" / "lean4-language"
    target = Path(jupyter_data_dir()) / "labextensions" / "commander4-lean-language"
    shutil.copytree(source, target, dirs_exist_ok=True)
    print(target)


if __name__ == "__main__":
    install_highlighting()
