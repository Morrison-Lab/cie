"""Run a command and raise on failure."""

import subprocess


def run(*args, cwd=None):
    """Run `args`, capturing output, and raise CalledProcessError on failure."""
    subprocess.run(args, cwd=cwd, check=True, capture_output=True, text=True)
