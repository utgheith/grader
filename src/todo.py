# todo.py TREE HUB [--url URL] [--now T] [--dry-run]: the scheduler. Makes the
# list of the runs wanted now, the most important first, puts it in the
# database in place of the one there, and exits. schedule.py runs it, under makerfs, so
# all it reads in TREE is as the world is.
#
# With --dry-run, it only says how many runs of each milestone there would be.
# That works with no database too (none named, that is: one that can't be
# reached is an error), as if there were no results.
#
# It keeps nothing: the list is worked out from the world, the results
# there are, and the time. So it can be killed, or run twice at once (each
# with a TREE and a HUB of its own).
#
# HUB is where runners get the code: COURSE_PROJECT.git, with the commits
# that the list's runs need, each a ref, pin/COMMIT. Each job says where:
# under URL, what HUB is to the runners (by default, its path). If this
# scheduler's machine is gone, another's next list says its own.
#
# The order: each course's first milestone with a run to make,
# a run more of each of its tests; then each course's next, and so on. A
# course's live projects (their last deadline is ahead) are first, then the
# rest, each the oldest first; in a live project, its milestone live first,
# in the rest, last. A live that has its project's min of runs is last of
# all.
import argparse
import itertools
import json
import os
import shutil
import subprocess
import sys
import time
from collections.abc import Iterator
from pathlib import Path

here = Path(__file__).resolve().parent
sys.path[:0] = [str(here), str(here.parent / "template/lib")]
from common import alone  # noqa: E402
from db import Database, Entry, Unreachable, named, replace  # noqa: E402
from milestone import Job, Milestone  # noqa: E402

# (more than the runners can do before the next list)
LIMIT = 10_000


# (a run to make: its name, and whose, and of what test)
type Run = tuple[str, str, str]


class Here(Milestone):
    """a milestone in the tree, and the runs there are of it"""

    def __init__(self, path: Path, db: Database | None) -> None:
        place = f"{path.parts[-5]}/{path.parts[-3]}/{path.name}"
        super().__init__(place, json.loads((path / "wanted").read_text()))
        self.project = path.parents[1]
        self.have: set[str] = set()
        if db:
            with db() as c:
                c.execute("select name from results where code = any(%s)", (self.codes(),))
                self.have = {r["name"] for r in c}

    def missing(self, have: set[str], n: int) -> list[Run]:
        """the first run of each test on each student's code, of 0 to `n`-1,
        that there isn't"""
        out = []
        for student in self.wanted["students"]:
            for test in self.wanted["tests"]:
                run = next((r for i in range(n) if (r := self.run(student, test, i)) not in have), None)
                if run:
                    out.append((run, student, test))
        return out

    def entry(self, run: str, student: str, test: str, batch: int, url: str) -> Entry:
        w, t = self.wanted, self.wanted["tests"][test]
        job = Job(
            git=f"{url}/{self.repo}.git", repo=self.repo, student=student, code=self.code(student),
            commit=w["students"][student], override=w["override"], test=test, files=t["files"],
            test_commit=t["commit"], exts=w["exts"],
        )  # fmt: skip
        return Entry(name=run, place=self.place, batch=batch, image=w["image"], cores=w["cores"], job=job)


def below(d: Path) -> list[Path]:
    return [d / s for s in sorted(os.listdir(d)) if s[:1] not in "(<" and (d / s).is_dir()]


def order(projects: list[list[Here]], now: float) -> list[Here]:
    """a course's milestones, the first to look at first"""
    out = []
    for ms in projects:
        dated = sorted((m for m in ms if m.deadline), key=lambda m: (m.deadline or 0, m.name))
        live = [m for m in ms if not m.deadline]
        final = dated[-1].deadline or 0 if dated else float("inf")
        ahead = now < final < float("inf")
        out.append((not ahead, final, ms[0].repo, live + dated if ahead else dated + live))
    return [m for *_, ms in sorted(out, key=lambda p: p[:3]) for m in ms]


def rounds(ms: list[Here]) -> Iterator[tuple[Here, list[Run]]]:
    """a course's runs to make, a round at a time: a milestone, and a run
    more of each of its tests"""
    # (a run that two milestones want is made once)
    have = set[str]().union(*(m.have for m in ms))
    enough = [m for m in ms if m.name == "live" and m.least and not m.missing(have, m.least)]
    while True:
        for m in [m for m in ms if m not in enough] + enough:
            if m.name == "live" and m.least and m not in enough and not m.missing(have, m.least):
                # (now it has its min)
                enough.append(m)
                break
            if todo := m.missing(have, m.most):
                have.update(run for run, _, _ in todo)
                yield m, todo
                break
        else:
            return


def git(lock: int, g: Path, *args: str) -> str:
    command = ["git", f"--git-dir={g}", *args]
    return subprocess.run(command, check=True, text=True, stdout=subprocess.PIPE, pass_fds=[lock]).stdout


def pin(lock: int, hub: Path, repo: str, commits: dict[str, Path]) -> None:
    """`commits` (and the clones they're in) in the hub's `repo`"""
    g = hub / f"{repo}.git"
    if not g.exists():
        new = g.with_name(f"{g.name}.new")
        shutil.rmtree(new, ignore_errors=True)
        subprocess.run(["git", "init", "-q", "--bare", "--template=", new], check=True)
        new.rename(g)
    there = {r.rsplit("/", 1)[1] for r in git(lock, g, "for-each-ref", "--format=%(refname)", "refs/pin").split()}
    new_in: dict[Path, list[str]] = {}
    for c in commits.keys() - there:
        new_in.setdefault(commits[c], []).append(f"{c}:refs/pin/{c}")
    for clone, refs in sorted(new_in.items()):
        git(lock, clone, "push", "-q", str(g.absolute()), *refs)


def unpin(lock: int, hub: Path, wanted: dict[str, set[str]]) -> None:
    for g in hub.glob("*.git"):
        for ref in git(lock, g, "for-each-ref", "--format=%(refname)", "refs/pin").split():
            if ref.rsplit("/", 1)[1] not in wanted.get(g.name.removesuffix(".git"), ()):
                git(lock, g, "update-ref", "-d", ref)


def needed(jobs: list[Job]) -> dict[str, set[str]]:
    """the commits they need, by repository"""
    out: dict[str, set[str]] = {}
    for j in jobs:
        out.setdefault(j["repo"], set()).update({j["commit"], j["test_commit"], j["override"]} - {"none"})
    return out


def describe(entries: list[Entry], following: float | None) -> None:
    """what would be on the list, the first first (no one's named)"""
    places: dict[str, list[Job]] = {}
    for e in entries:
        places.setdefault(e["place"], []).append(e["job"])
    width = max(map(len, places), default=0)
    for place, jobs in places.items():
        students, tests = len({j["student"] for j in jobs}), len({j["test"] for j in jobs})
        print(f"{place:{width}} {len(jobs):6} runs: {students} students, {tests} tests")
    if following:
        print(f"the next deadline is {time.strftime('%F %T', time.localtime(following))}")
    if len(entries) >= LIMIT:
        print(f"a list stops at about {LIMIT}: there may be more, for the next ones")
    print(f"todo: {len(entries)} runs wanted (a dry run: the list is as it was)")


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("tree", type=Path)
    parser.add_argument("hub", type=Path)
    parser.add_argument("--url")
    parser.add_argument("--now", type=float)
    parser.add_argument("--dry-run", action="store_true")
    args = parser.parse_args()
    tree, hub = args.tree, args.hub.absolute()
    db = None if args.dry_run and not named() else Database("scheduler")
    # (before anything's looked at)
    at = time.time()
    if db:
        with db() as c:
            [found_at] = c.execute("select extract(epoch from now())::float8 as at").fetchall()
            at = found_at["at"]
    now = at if args.now is None else args.now
    wrong: list[str] = []
    courses: list[list[Here]] = []
    for course in below(tree / "courses"):
        projects = []
        for project in below(course / "projects"):
            found = []
            try:
                for d in below(project / "milestones"):
                    try:
                        found.append(Here(d, db))
                    except OSError as e:
                        wrong.append(f"{course.name}/{project.name}/{d.name}")
                        print(f"todo: {wrong[-1]}: {e}", file=sys.stderr)
            except OSError as e:
                wrong.append(f"{course.name}/{project.name}/")
                print(f"todo: {wrong[-1]}: {e}", file=sys.stderr)
            if found:
                projects.append(found)
        courses.append(order(projects, now))
    milestones = [m for ms in courses for m in ms]

    entries: list[Entry] = []
    each = [rounds(ms) for ms in courses]
    turns = (r for step in itertools.zip_longest(*each) for r in step if r)
    for batch, (m, todo) in enumerate(turns):
        entries += [m.entry(run, csid, test, batch, args.url or str(hub)) for run, csid, test in todo]
        if len(entries) >= LIMIT:
            break
    for course_name in sorted({m.place.split("/")[0] for m in milestones if not m.wanted["image"]}):
        print(f"todo: {course_name} has no image in courses.json: none of its tests can be run", file=sys.stderr)
    following = min((m.deadline for m in milestones if m.deadline and m.deadline > now), default=None)
    if args.dry_run or not db:
        describe(entries, following)
        if not db:
            print("todo: no database (grader database makes one): that's every run, whatever results there are")
        return 1 if wrong else 0
    hub.mkdir(parents=True, exist_ok=True)
    clones = {(m.repo, c): m.project / g for m in milestones for c, g in m.wanted["commits"].items()}

    wanted = needed([e["job"] for e in entries])
    with alone(hub / "lock", hub) as lock:
        for repo, commits in wanted.items():
            pin(lock, hub, repo, {c: clones[repo, c] for c in commits})
        before = replace(db, at, following, milestones, entries, wrong)
        if before is None:
            print("todo: there's a newer list already")
            return 0
        # (a runner may still be at one of the list before's; and what
        # couldn't be read is still on it)
        for repo, commits in needed(before).items():
            wanted.setdefault(repo, set()).update(commits)
        unpin(lock, hub, wanted)
    print(f"todo: {len(entries)} runs wanted")
    return 1 if wrong else 0


try:
    sys.exit(main())
except Unreachable as e:
    print(f"todo: the database: {e}", file=sys.stderr)
    sys.exit(75)
