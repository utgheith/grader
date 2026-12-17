# grading.py [IMAGE]: the grader's commands, on the made-up world (world.py)
# and a database of its own: ./run, and what's said of what came of it. The
# tests run in IMAGE: without one, one with just make.
import subprocess
import sys
from pathlib import Path

from world import Server, World, check, done, edit, grader, podman, same


def image() -> str:
    if sys.argv[1:]:
        return sys.argv[1]
    name = "localhost/grader-test"
    if subprocess.run(["podman", "image", "exists", name]).returncode:
        podman("build", "-q", "-t", name, str(Path(__file__).parent))
    return name


w = World(image())
server = Server()
phase1 = "os101/p1/phase1"


def command(*args: object) -> subprocess.CompletedProcess[str]:
    return subprocess.run([grader / "grader", *map(str, args)], capture_output=True, text=True)


def graded() -> subprocess.CompletedProcess[str]:
    return command("run", "--runners", 4, "--time", 300, "--work", w.top / "work", "--config", w.config)


try:
    same("the database's made ready", command("database").returncode, 0)
    check("nothing's graded yet", "no milestones" in command("results").stderr)
    r = graded()
    same("./run", (r.returncode, r.stderr.count("couldn't be run")), (0, 0))
    want = w.expected()
    same(f"  all {len(want)} runs, as by hand", server.results(), want)
    tables = [line.split(" (")[0] for line in r.stdout.splitlines() if line.startswith("== ")]
    same("  a table for each milestone", tables, ["== os101/p1/phase1", "== os101/p1/phase2", "== os101/p1/live"])
    r = command("results", phase1)
    same("a milestone's results", [" ".join(line.split()) for line in r.stdout.splitlines()],
         ["== os101/p1/phase1 (3 tests, due 2026:09:08:23:59:59)", "student run 0 run 1", "alice 2/3 2/3",
          "bob 0/3 0/3"])  # fmt: skip
    r = command("results", f"{phase1}/alice")
    words = [line.split() for line in r.stdout.splitlines()[1:]]
    same("  a student's", [(x[0], x[2], x[5]) for x in words],
         [("007", "pass", "pass"), ("t0", "fail", "fail"), ("t1", "pass", "pass")])  # fmt: skip
    r = command("results", f"{phase1}/alice/t0/1")
    check("  a run's: what it left", "--- t0.result\nfail" in r.stdout and "/t0/0" not in r.stdout, r.stdout)
    check("  someone who isn't there", "nothing to grade" in command("results", f"{phase1}/dave").stderr)
    same("  a course's: each milestone's", command("results", "os101/p2").stdout.count("== "), 3)
    alice = "courses/os101/projects/p1/milestones/phase1/prepared/alice"
    r = command("tree", "--work", w.top / "work", "cp", "-a", alice, w.top / "taken")
    make = subprocess.run(["make", "-k", "-C", w.top / "taken", "t1.test"], capture_output=True)
    same("a copy of what's prepared, which builds", (r.returncode, make.returncode), (0, 0))
    same("  and tests as it did", (w.top / "taken/t1.result").read_text(), "pass\n")
    r = graded()
    same("./run again: nothing's run", (r.returncode, r.stdout.splitlines()[-1]), (0, "nothing was run"))

    edit(w.courses, '"max": 2', '"max": 3')
    (w.box / "os101/bob.pub").unlink()
    w.push()
    r = command("schedule", "--work", w.top / "work", "--config", w.config)
    want = w.expected()
    left = len(want.keys() - server.results().keys())
    same("a list alone", (r.returncode, r.stdout.splitlines()[-1]), (0, f"todo: {left} runs wanted"))
    check("  which the results know of", ", 3 runs to make)" in command("results", phase1).stdout)
    check("  and the status", f"{left} runs to make" in command("status").stdout, command("status").stdout)
    check("  who's gone isn't in the results", "bob" not in command("results").stdout)
    same("a runner, for a while", command("runner", "--work", w.top / "work", "--idle", 3).returncode, 0)
    got = server.results()
    check("  has done it all", all(got.get(k) == v for k, v in want.items()) and not server.rows("select from todo"))

    edit(w.courses, f'"image": "{w.image}"', '"image": ""')
    edit(w.courses, '"max": 3', '"max": 4')
    w.push()
    r = command("schedule", "--work", w.top / "work", "--config", w.config)
    check("a course with no image: it's said", "os101 has no image" in r.stderr, r.stderr)
    w.config.write_text("{}")
    r = command("schedule", "--work", w.top / "work", "--config", w.config)
    same("no server in config.json: it's said", (r.returncode, "no gitolite" in r.stderr), (1, True))
finally:
    server.remove()
w.remove()
done()
