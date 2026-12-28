#!/usr/bin/env -S uv run --script
"""A script that removes all the xattrs from a file."""

# /// script
# requires-python = ">=3.14"
# dependencies = []
# ///

import argparse
from pathlib import Path
from subprocess import PIPE, Popen


def _xattr(*args, **kwargs):  # noqa: ANN002,ANN003,ANN202
    return Popen(["xattr", *args], **kwargs)  # noqa: S603,S607


def main(paths: list[Path]) -> None:
    """Remove xattrs from every provided Path."""
    for path in paths:
        print(f"Cleaning: {path}")
        output = ""
        with _xattr("-l", "-x", path, stdout=PIPE, text=True) as p:
            output, _ = p.communicate()
        keys = [
           line.rstrip(":")
           for line in output.split("\n")
           if line.endswith(":")
        ]
        for key in keys:
           print(f"  Removing: {key}")
           with _xattr("xattr", "-d", key, path) as p:
               p.wait()


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    _ = parser.add_argument("path", type=Path, nargs="+")
    opts = parser.parse_args()
    main(paths=opts.path)
