# The scheduler's tree: the template's files, the settings, and all that
# makers make beside them.
#
#   grader tree [--work DIR] CMD [ARG...]
#
# runs CMD in it (DIR/tree; the checkout's work/tree), with what CMD reads made
# as it's read, as of the scheduler's last look at the world: ls courses, say.
# The scheduler waits till it's done.
import argparse
import fcntl
import json
import os
import shutil
import sys
from pathlib import Path
from typing import NoReturn

top = Path(__file__).resolve().parents[1]

# (the settings, beside the template's top maker)
SETTINGS = ("registry", "dropbox")


class Wrong(Exception):
    """what's wrong with the settings"""


def settings(config: Path) -> dict[str, str]:
    """the tree's, as the grader's config.json says: its gitolite (user,
    host, port), whose courses_config is the registry, and its dropbox_path.
    Nothing else of it is read: it holds secrets. (The tests' has, in place
    of gitolite, a registry: a URL.)"""
    try:
        c = json.loads(config.read_text())
    except (OSError, ValueError) as e:
        raise Wrong(f"{config}: {e}") from e
    if not isinstance(c, dict):
        raise Wrong(f"{config}: not a JSON object")
    g = c.get("gitolite")
    if isinstance(c.get("registry"), str) and c["registry"]:
        registry = c["registry"]
    elif isinstance(g, dict) and all(g.get(k) for k in ("user", "host", "port")):
        registry = f"ssh://{g['user']}@{g['host']}:{g['port']}/courses_config"
    else:
        raise Wrong(f"{config}: no gitolite user, host and port")
    box = c.get("dropbox_path")
    if not isinstance(box, str) or not box:
        raise Wrong(f"{config}: no dropbox_path")
    return {"registry": registry, "dropbox": box}


def remove(f: Path) -> None:
    if f.is_dir() and not f.is_symlink():
        shutil.rmtree(f)
    else:
        f.unlink()


def lay(src: Path, dst: Path, ours: bool = False) -> None:
    """the template's files, `src`'s, in `dst`: only those that differ are
    written, as what read them is made again. A maker or a template that's
    gone from `src` goes; what else is there was made, and stays, unless
    all of `dst` is the template's (`ours`)"""
    dst.mkdir(exist_ok=True)
    there = {s.name: s for s in src.iterdir() if s.name != "__pycache__"}
    for name, s in there.items():
        d = dst / name
        if s.is_dir():
            lay(s, d, ours or name in ("(maker)", "lib"))
        elif not d.exists() or (d.read_bytes(), d.stat().st_mode) != (s.read_bytes(), s.stat().st_mode):
            shutil.copy(s, d)
    for d in list(dst.iterdir()):
        if d.name not in there and (ours or d.name == "(maker)" or d.name.startswith("<")):
            remove(d)


def ready(template: Path, config: Path, tree: Path) -> None:
    """`tree` as the template and `config` are now, and its clocks touched:
    so the git server and the dropbox are looked at again"""
    values = settings(config)
    tree.mkdir(parents=True, exist_ok=True)
    for d in ("(maker)", "lib", "server", "courses"):
        lay(template / d, tree / d, d in ("(maker)", "lib"))
    for name in SETTINGS:
        f = tree / name
        if not f.exists() or f.read_text() != f"{values[name]}\n":
            f.write_text(f"{values[name]}\n")
    (tree / "clock").mkdir(exist_ok=True)
    for clock in ("git", "dropbox"):
        (tree / "clock" / clock).touch()


def lock(work: Path) -> None:
    """DIR's tree is this process's, and then what it execs, till the last of
    what that runs ends: one at a time"""
    work.mkdir(parents=True, exist_ok=True)
    fd = os.open(work / "lock", os.O_WRONLY | os.O_CREAT, 0o600)
    os.set_inheritable(fd, True)
    fcntl.flock(fd, fcntl.LOCK_EX)


def run(work: Path, command: list[str], verbose: bool = False) -> NoReturn:
    """`command` in this process's place, with DIR's tree made as it's read
    (`verbose`: and what's made, said)"""
    makerfs = os.environ.get("MAKERFS", str(top / "makerfs/target/release/makerfs"))
    # (the makers' Python is this one, and theirs is what they import)
    os.environ["PATH"] = f"{Path(sys.executable).parent}:{os.environ['PATH']}"
    os.environ.pop("PYTHONPATH", None)
    trace = ["--trace"] if verbose else []
    os.execv(makerfs, [makerfs, *trace, str(work / "tree"), "--", *command])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(prog="grader tree")
    parser.add_argument("--work", type=Path, default=top / "work")
    parser.add_argument("command", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    here = args.work.absolute()
    if not args.command:
        parser.error("no CMD")
    if not (here / "tree").is_dir():
        sys.exit(f"tree: no {here / 'tree'} (grader schedule makes it)")
    lock(here)
    os.chdir(here / "tree")
    run(here, args.command)
