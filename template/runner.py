"""Runs the tests of a milestone of each course, the first with a run to
make: the work, for ./runner. Each course's is done, and its milestone
picked, by
courses/<course>/runner.py, which this one loads, in turn.
"""

import json
import os
import time
from collections.abc import Iterator
from pathlib import Path
from types import ModuleType
from typing import Any


def load(path: Path) -> ModuleType:
    """the module at `path` (in the mount: a level's is its template's file)"""
    m = ModuleType(str(path))
    m.__file__ = str(path)
    exec(compile(path.read_text(), str(path), "exec"), m.__dict__)
    return m


course = load(Path(__file__).parent / "courses" / "<course>" / "runner.py")


def configure(here: Path, config: Path) -> list[str]:
    """the tree's settings, `here`'s registry and dropbox (see (maker)/), as
    the grader's config.json, `config`, says: its gitolite (user, host,
    port), whose courses_config is the registry, and its dropbox_path.
    Nothing else of it is read (it holds secrets). A setting already as it
    says isn't written, so nothing that read it is made again. (The tests'
    has, in place of gitolite, a registry: the stand-in's path in the
    mount.) What's wrong with it, if anything: nothing's written then"""
    try:
        c = json.loads(config.read_text())
    except (OSError, ValueError) as e:
        return [f"{config}: {e}"]
    if not isinstance(c, dict):
        return [f"{config}: not a JSON object"]
    g = c.get("gitolite") or {}
    if isinstance(c.get("registry"), str) and c["registry"]:
        registry = c["registry"]
    elif isinstance(g, dict) and all(g.get(k) for k in ("user", "host", "port")):
        registry = f"ssh://{g['user']}@{g['host']}:{g['port']}/courses_config"
    else:
        return [f"{config}: no gitolite user, host and port"]
    box = c.get("dropbox_path")
    if not isinstance(box, str) or not box:
        return [f"{config}: no dropbox_path"]
    wrong = []
    for name, value in (("registry", registry), ("dropbox", box)):
        f = here / name
        try:
            if f.read_text() != f"{value}\n":
                f.write_text(f"{value}\n")
        except OSError as e:
            wrong.append(f"{f}: {e.strerror}" + (" (setup makes it, an empty file: makerfs takes no new name there)"
                                                 if isinstance(e, FileNotFoundError) else ""))
    return wrong


def run(here: Path, least: int | None, most: int | None,
        until: float | None = None) -> Iterator[tuple[str, list[Any]]]:
    """runs each test up to `most` times, `least` before a live is last
    (None: as each project says), in a milestone of each course (see the
    course's runner.py): its name, from `here`, and its results, as they
    come. That's a round, a step for each course; with `until`
    (time.monotonic()'s), rounds till then (a round begun is finished), or
    till no course has anything to run: each course's milestones found with
    nothing to run, not looked at again"""
    names = sorted(s for s in os.listdir(here / "courses") if s[:1] not in "(<")
    done: dict[str, set[Path]] = {n: set() for n in names}
    while True:
        ran = False
        for name in names:
            d = here / "courses" / name
            if (d / "runner.py").exists():
                for below, results in course.run(d, least, most, done=done[name]):
                    ran = True
                    yield f"{name}/{below}", results
        if not ran or until is None or time.monotonic() >= until:
            return


# (a milestone's: its table, and its errors)
report, errors = course.report, course.errors
