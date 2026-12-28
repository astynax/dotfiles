#!/usr/bin/env -S uv run

import os
import sys
from argparse import ArgumentParser
from pathlib import Path
from typing import Never

REPO_DIR = ".dotfiles.git"


def _die(message: str) -> Never:
    print(message, file=sys.stderr)
    sys.exit(1)


def main(  # noqa: C901
    source_raw: str,
    *,
    quiet: bool = False,
    dry_run: bool = False,
) -> None:
    source = Path(source_raw).absolute()
    if not source.exists():
        _die(f"Path doesn't exist: {source}")
    if source.is_symlink():
        _die(f"Path is already a symlink: {source}")
    home_env = os.getenv("HOME")
    if not isinstance(home_env, str):
        _die("Where is your HOME?")
    home = Path(home_env)
    repo = home / REPO_DIR
    if not repo.exists():
        _die(f"Dotfiles repo not found: {repo}")
    source = source.absolute()
    if not source.is_relative_to(home):
        _die("Only can add paths those are under your HOME")
    subpath = source.relative_to(home)
    move_to = repo / subpath
    if move_to.exists():
        _die("Cannot replace an existing file in repo: {move_to}")

    link_dest = Path("../" * (len(subpath.parents) - 1)) / REPO_DIR / subpath

    if not quiet:
        print(f"Moving {source} to {move_to}")
    if not dry_run:
        move_to.parent.mkdir(parents=True, exist_ok=True)
        source.move(move_to)

    if not quiet:
        print(f"Linking {link_dest} to {source}")
    if not dry_run:
        source.symlink_to(link_dest)


if __name__ == "__main__":
    ap = ArgumentParser(
        description="Moves a dotfile into the repo and symlinks it back",
    )
    ap.add_argument("source", type=str, metavar="EXISTING_PATH")
    ap.add_argument("-q", "--quiet", action="store_true", default=False)
    ap.add_argument("--dry-run", action="store_true", default=False)
    args = ap.parse_args()
    main(args.source, quiet=args.quiet, dry_run=args.dry_run)
