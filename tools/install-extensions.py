#!/usr/bin/env python3
"""Install the third-party Quarto extensions that this repository does not vendor.

`coatless-quarto/custom-callout` had no license file at the commit pinned here,
so a copy of that commit carries no license to share it. Its author added the
GNU Affero General Public License 3.0 on 2026-11-05, and a repository that
committed a later copy would have to ship that license's text with it. So this
script fetches the pinned commit instead (Morrison-Lab/csci201#32).
Run as a Quarto `pre-render` script, before any other, so the extension is in
`_extensions/` by the time a page's filters are resolved.
An extension that is already installed is left alone.
To change a pin, edit `tools/install_extensions/config.py` and nothing else.

This file and `tools/install_extensions/` come from Morrison-Lab/qwt.
Sites made from qwt receive them through `sync-site-scaffolding.yml`,
so change them in qwt, not in a site.
"""

import shutil
import subprocess
import sys
from pathlib import Path

from install_extensions.config import EXTENSIONS
from install_extensions.fix_font_path import fix_font_path
from install_extensions.install import install


def main():
    root = Path(__file__).resolve().parent.parent / "_extensions"
    for path, repository, commit, source in EXTENSIONS:
        target = root / path
        if target.exists():
            continue
        target.parent.mkdir(parents=True, exist_ok=True)
        try:
            install(target, repository, commit, source)
            fix_font_path(target)
        except subprocess.CalledProcessError as err:
            shutil.rmtree(target, ignore_errors=True)
            print(
                f"install-extensions: could not fetch {repository} at {commit}: "
                f"{err.stderr.strip()}",
                file=sys.stderr,
            )
            sys.exit(1)
        except BaseException:
            # A half-finished install must not satisfy the `exists()` check
            # on the next run, so a failed patch removes the copy.
            shutil.rmtree(target, ignore_errors=True)
            raise
        print(f"install-extensions: installed {path} from {repository}@{commit[:8]}")


if __name__ == "__main__":
    main()
