"""Jupyter transport for the persistent Lean command environment."""
import json
import subprocess
from pathlib import Path
from ipykernel.kernelbase import Kernel
from ipykernel.kernelapp import IPKernelApp


class CommanderKernel(Kernel):
    implementation = "Commander4"
    implementation_version = "1.0"
    language = "lean4"
    language_version = "4.36.0"
    language_info = {"name": "lean4", "file_extension": ".lean", "mimetype": "text/x-lean4"}
    banner = "Commander4 · Lean 4"

    def __init__(self, **kwargs):
        super().__init__(**kwargs)
        self.lean = subprocess.Popen(
            ["lake", "env", "lean", "--run", "support/Kernel.lean"],
            cwd=Path(__file__).resolve().parents[1],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, encoding="utf-8",
        )

    def do_execute(self, code, silent, store_history=True, user_expressions=None,
                   allow_stdin=False, **kwargs):
        try:
            self.lean.stdin.write(json.dumps(code, ensure_ascii=False) + "\n")
            self.lean.stdin.flush()
            line = self.lean.stdout.readline()
            if not line:
                raise RuntimeError("Lean exited. Restart the kernel and run setup again.")
            result = json.loads(line)
            if not result["ok"]:
                raise ValueError(result["output"])
        except (OSError, RuntimeError, ValueError) as exc:
            error = {"ename": "Lean", "evalue": str(exc), "traceback": [str(exc)]}
            if not silent:
                self.send_response(self.iopub_socket, "error", error)
            return dict(error, status="error", execution_count=self.execution_count)
        output = result["output"]
        if output and not silent:
            data = {"text/plain": output, "text/markdown": output}
            self.send_response(self.iopub_socket, "display_data", {"data": data, "metadata": {}})
        return {"status": "ok", "execution_count": self.execution_count,
                "payload": [], "user_expressions": {}}

    def do_shutdown(self, restart):
        self.lean.stdin.close()
        try:
            self.lean.wait(timeout=5)
        except subprocess.TimeoutExpired:
            self.lean.terminate()
        return {"status": "ok", "restart": restart}


if __name__ == "__main__":
    IPKernelApp.launch_instance(kernel_class=CommanderKernel)
