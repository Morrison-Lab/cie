"""The extensions that tools/install-extensions.py fetches, and their pins."""

# Each entry: (installed path under `_extensions/`, upstream repository,
# commit, path of the extension inside that repository).
EXTENSIONS = [
    (
        "coatless-quarto/custom-callout",
        "https://github.com/coatless-quarto/custom-callout",
        "dca63b4f7178f7b544c10196202665029adca1a7",
        "_extensions/custom-callout",
    ),
]
