# grader results [PLACE]: what came of the runs of what's graded now. PLACE is
# as much of COURSE/PROJECT/MILESTONE/STUDENT/TEST/N as you like:
#
#   up to a milestone   a table for each there: how many tests passed in each
#                       run, of those that have it (-: none has it yet)
#   with a student      each of their tests, and how each run of it went
#   with a test         its runs, each with where it ran, and the files it left
#                       (with N: run N alone)
#
# All of it is from the database: from any machine that reaches it.
import sys
from collections.abc import Iterator

from db import Database, Unreachable
from milestone import Milestone

type Outcomes = dict[str, tuple[str, float]]


def milestones(db: Database, place: str) -> list[Milestone]:
    """those at `place`, or below it"""
    with db() as c:
        c.execute(
            "select place, wanted from milestones where starts_with(place || '/', %s) order by position",
            (place and f"{place}/",),
        )
        return [Milestone(r["place"], r["wanted"]) for r in c]


def outcomes(db: Database, codes: list[str]) -> Outcomes:
    """of the runs of `codes`, by name"""
    with db() as c:
        c.execute("select name, outcome, seconds from results where code = any(%s)", (codes,))
        return {r["name"]: (r["outcome"], r["seconds"]) for r in c}


def there(m: Milestone, student: str, test: str, of: Outcomes) -> dict[int, tuple[str, float]]:
    """the runs there are of the test, up to the project's max"""
    return {i: of[name] for i in range(m.most) if (name := m.run(student, test, i)) in of}


def table(m: Milestone, of: Outcomes) -> Iterator[str]:
    """a line per student"""
    students, tests = sorted(m.wanted["students"]), sorted(m.wanted["tests"])
    runs = {(s, t): there(m, s, t, of) for s in students for t in tests}
    left = sum(m.most - len(r) for r in runs.values())
    due = f", due {m.wanted['deadline']}" if m.deadline else ""
    yield f"== {m.place} ({len(tests)} tests{due}{f', {left} runs to make' if left else ''})"
    if not students:
        yield "no students"
        return
    shown = max((i + 1 for r in runs.values() for i in r), default=1)
    width = max(12, *map(len, students))
    yield f"{'student':<{width}}  " + "  ".join(f"{f'run {i}':>7}" for i in range(shown))
    for s in students:
        cells = []
        for i in range(shown):
            got = [runs[s, t][i][0] for t in tests if i in runs[s, t]]
            cells.append(f"{got.count('pass')}/{len(got)}" if got else "-")
        yield f"{s:<{width}}  " + "  ".join(f"{cell:>7}" for cell in cells)


def student(m: Milestone, csid: str, of: Outcomes) -> Iterator[str]:
    """a line per test"""
    yield f"== {m.place}/{csid}: commit {m.wanted['students'][csid]}"
    for t in sorted(m.wanted["tests"]):
        runs = there(m, csid, t, of)
        yield f"{t:<12}  " + ("  ".join(f"{i}: {o} {s:.1f}s" for i, (o, s) in runs.items()) or "-")


def run(db: Database, name: str) -> Iterator[str]:
    """where a run was made, and what it left"""
    with db() as c:
        [r] = c.execute("select * from results where name = %s", (name,)).fetchall()
        files = c.execute("select file, data from files where name = %s order by file", (name,)).fetchall()
    ran = r["ran"]
    yield f"{r['outcome']} in {r['seconds']:.1f}s, {r['finished']:%F %T}, by {r['worker']}"
    yield f"  on {ran['machine']}, threads {ran['threads']}, in image {ran['image'][:12]}"
    for f in files:
        yield f"--- {f['file']}"
        yield bytes(f["data"]).decode(errors="replace").rstrip("\n")


def show(db: Database, place: str) -> Iterator[str]:
    parts = place.strip("/").split("/") if place.strip("/") else []
    if len(parts) > 6:
        sys.exit("usage: grader results [COURSE[/PROJECT[/MILESTONE[/STUDENT[/TEST[/N]]]]]]")
    found = milestones(db, "/".join(parts[:3]))
    if not found:
        sys.exit(f"results: no milestone {place}" if parts else "results: no milestones (grader schedule finds them)")
    for m in found:
        if len(parts) < 4:
            yield from table(m, outcomes(db, m.codes()))
            continue
        csid = parts[3]
        if csid not in m.wanted["students"]:
            sys.exit(f"results: {m.place} has nothing to grade of {csid}'s")
        of = outcomes(db, [m.code(csid)])
        if len(parts) == 4:
            yield from student(m, csid, of)
            continue
        test = parts[4]
        if test not in m.wanted["tests"]:
            sys.exit(f"results: {m.place} has no test {test}")
        runs = [i for i in there(m, csid, test, of) if parts[5:] in ([], [str(i)])]
        if not runs:
            sys.exit(f"results: {place} hasn't been run")
        for i in runs:
            yield f"== {m.place}/{csid}/{test}/{i}"
            yield from run(db, m.run(csid, test, i))


if __name__ == "__main__":
    if len(sys.argv) > 2 or sys.argv[1:2] in (["-h"], ["--help"]):
        sys.exit("usage: grader results [COURSE[/PROJECT[/MILESTONE[/STUDENT[/TEST[/N]]]]]]")
    try:
        for text in show(Database("results"), "".join(sys.argv[1:])):
            print(text)
    except Unreachable as e:
        sys.exit(f"results: the database: {e}")
