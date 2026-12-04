"""Runs the tests of one milestone of one project of a course, the first
with a run to make: the work, for ./runner, and the grader's runner.py.
Each project's milestones are done by projects/<project>/runner.py, which
this one loads.

First are the live projects, those whose final deadline (their last
milestone's) is ahead, then the others; and in each, the oldest first,
by final deadline. Of a live project, live (what's pushed now) is first,
then its other milestones, the oldest first, by deadline; of the others,
live is last. So when nothing's due, what's left of past projects is
caught up on, a milestone a round.

With a time (-time SECS), rounds: one after another, the first's look at
which milestone has work remembered (one with none isn't looked at again),
till the time's up or there's nothing to run.

A project's "iterations" in courses.json ({"min": 10, "max": 100}) say how
many runs of each test: up to max (1 if there's none), and at least
min; -max and -min, given, are every project's instead. A live once every student has min
runs of every test is last of all, below every other milestone of the
course: it's had enough to go on with, until the rest has too.
"""

import json
import os
import time
from collections.abc import Iterator
from datetime import datetime
from pathlib import Path
from types import ModuleType
from typing import Any


def load(path: Path) -> ModuleType:
    """the module at `path` (in the mount: a level's is its template's file)"""
    m = ModuleType(str(path))
    m.__file__ = str(path)
    exec(compile(path.read_text(), str(path), "exec"), m.__dict__)
    return m


project = load(Path(__file__).parent / "projects" / "<project>" / "runner.py")

# (as courses.json has them)
DEADLINE = "%Y:%m:%d:%H:%M:%S"


def deadline(milestone: Path) -> float | None:
    """`milestone`'s deadline, as a time (live has none)"""
    try:
        return datetime.strptime((milestone / "deadline").read_text().strip(), DEADLINE).timestamp()
    except FileNotFoundError:
        return None


def order(here: Path, now: float) -> list[Path]:
    """the course's milestones, in the order they're looked at (see above).
    A project whose milestones can't be read is last, as if its deadlines
    were never"""
    projects = []
    for name in sorted(s for s in os.listdir(here / "projects") if s[:1] not in "(<"):
        d = here / "projects" / name
        if not (d / "runner.py").exists():
            continue
        try:
            ms = [d / "milestones" / s for s in os.listdir(d / "milestones") if s[:1] not in "(<"]
            dated = sorted((t, m.name, m) for m in ms if (t := deadline(m)) is not None)
        except (OSError, ValueError):
            ms, dated = [], []
        final = dated[-1][0] if dated else float("inf")
        live = [m for m in ms if m.name == "live"]
        others = [m for _, _, m in dated]
        ahead = final > now and final != float("inf")
        projects.append((not ahead, final, name, live + others if ahead else others + live))
    return [m for *_, ms in sorted(projects) for m in ms]


def iterations(project: Path) -> tuple[int | None, int | None]:
    """the project's (min, max) runs of each test, None if not said"""
    try:
        it = json.loads((project / "config.json").read_text()).get("iterations") or {}
    except (OSError, ValueError):
        return None, None
    return it.get("min"), it.get("max")


def run(here: Path, least: int | None, most: int | None, now: float | None = None,
        until: float | None = None, done: set[Path] | None = None) -> Iterator[tuple[str, list[Any]]]:
    """runs each test up to `most` times (None: its project's max, or 1),
    in the first milestone below `here` with a run to make (see above),
    a live with `least` runs (None: its project's min) last, as of `now`
    (by default, now): its name, from `here`, and its results; nothing, if
    there's none. That's a round; with `until` (time.monotonic()'s), rounds,
    one after another, till then (a round begun is finished), or till
    there's nothing to run. `done`: the milestones found with nothing to
    run (to begin with, none), not looked at again: what's pushed
    meanwhile is the next call's (and so, kept across calls, as the
    grader's runner keeps it, a round after the first costs what it runs,
    not a look at every milestone)"""
    done = set() if done is None else done
    while True:
        got = one_round(here, least, most, now, done)
        if got is None:
            return
        yield got
        if until is None or time.monotonic() >= until:
            return


def one_round(here: Path, least: int | None, most: int | None, now: float | None,
              done: set[Path]) -> tuple[str, list[Any]] | None:
    """a round (see run): the milestone run, its name, and its results;
    None if no milestone has a run to make"""
    last = []
    for m in order(here, time.time() if now is None else now):
        if m in done:
            continue
        said_least, said_most = iterations(m.parent.parent)
        enough = least if least is not None else said_least
        runs = (most if most is not None else said_most) or 1
        # (a live with its min of runs: last of all)
        if m.name == "live" and enough and not project.milestone.todo(m, enough):
            last.append((m, runs))
        elif project.milestone.todo(m, runs):
            return f"{m.parent.parent.name}/{m.name}", project.milestone.run(m, runs)
        else:
            done.add(m)
    for m, runs in last:
        if project.milestone.todo(m, runs):
            return f"{m.parent.parent.name}/{m.name}", project.milestone.run(m, runs)
        done.add(m)
    return None


# (a milestone's: its table, and its errors)
report, errors = project.report, project.errors
