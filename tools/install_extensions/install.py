"""Copy one extension out of its upstream repository at a pinned commit."""

import shutil
import tempfile
from pathlib import Path

from install_extensions.run import run


def install(target, repository, commit, source):
    """Fetch `repository` at `commit` and copy its `source` folder to `target`."""
    with tempfile.TemporaryDirectory() as scratch:
        run("git", "init", "--quiet", scratch)
        run("git", "fetch", "--quiet", "--depth", "1", repository, commit, cwd=scratch)
        run("git", "checkout", "--quiet", "FETCH_HEAD", cwd=scratch)
        shutil.copytree(Path(scratch) / source, target)
