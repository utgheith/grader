"""same.py RUN_MAKER WORK MILESTONE STUDENT: whether a copy of a milestone's
prepared/STUDENT is what its runs are on. For each test of theirs that's
been run, the directory the run's maker (RUN_MAKER, its directory) makes,
by its own code, is compared with a copy (cp -a, then chmod -R u+w) of
prepared/STUDENT: the same names, contents, modes and links, and, but for
the tests' files and prepared_commit (written when they're made), times.
Left out of both: what's named like another of the milestone's tests.
WORK is a directory to make, for the copies. Prints the differences, and
how many tests were compared."""

import os
import shutil
import subprocess
import sys
from pathlib import Path


def tree(top: Path, tests: set[str], test: str, base_name) -> dict[str, object]:
    """what's in `top`, by path: what's compared of it"""
    found: dict[str, object] = {}
    for f in sorted(top.iterdir()):
        base = base_name(f.name)
        if base in tests and base != test:
            continue
        inside = f.is_dir() and not f.is_symlink()
        for g in [f, *(sorted(f.rglob("*")) if inside else [])]:
            if g.is_symlink():
                what: object = ("link", os.readlink(g))
            elif g.is_dir():
                what = "directory"
            else:
                st = g.stat()
                timed = base != test and f.name != "prepared_commit"
                # (whose group may write it: the mount shows nobody may)
                what = (g.read_bytes(), st.st_mode & 0o755, st.st_mtime_ns if timed else 0)
            found[str(g.relative_to(top))] = what
    return found


def main() -> None:
    maker, work, milestone, student = map(Path, sys.argv[1:])
    shutil.copytree(maker, work / "runmaker")
    (work / "runmaker/__init__.py").touch()
    sys.path.insert(0, str(work))
    from runmaker.maker import base_name, prepare
    tests = {line.split()[0] for line in (milestone / "test_ids").read_text().splitlines()}
    copied = work / "copy"
    subprocess.run(["cp", "-a", milestone / "prepared" / student, copied], check=True)
    subprocess.run(["chmod", "-R", "u+w", copied], check=True)
    n = 0
    for test in sorted(tests):
        of = Path(os.path.realpath(milestone / "runs" / student / "latest" / test))
        if not (of / "0").is_dir():
            continue
        n += 1
        ran = work / f"run-{test}"
        prepare(of.parent.parent / "code", of / "files", ran, test)
        a, b = tree(ran, tests, test, base_name), tree(copied, tests, test, base_name)
        for path in sorted(a.keys() | b.keys()):
            if a.get(path) != b.get(path):
                print(f"{student} {test}: {path}: run {a.get(path)!r}, copy {b.get(path)!r}")
    print(f"{n} tests")


main()
