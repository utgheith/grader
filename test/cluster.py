# cluster.py IMAGE [SEED]: schedulers and runners, on this machine, on the
# made-up world (world.py), its tests run in IMAGE. After each change (a push,
# a deadline crossed, ...) the list must be in the right order; then two
# schedulers and several runners, killed at random, and the database too, must
# come to the same results as each test run by hand.
import os
import random
import shutil
import signal
import subprocess
import sys
import threading
import time
from collections.abc import Callable
from datetime import datetime
from pathlib import Path

seed = int(sys.argv[2]) if sys.argv[2:] else random.randrange(1 << 30)
rnd = random.Random(seed)
IMAGE = sys.argv[1]
RUNNERS = 6
os.environ |= {"RUNNER_LEASE": "2", "RUNNER_AGAIN": "0.5"}
from db import Unreachable  # noqa: E402
from world import Server, World, check, done, edit, grader, podman, same  # noqa: E402

world = World(IMAGE)
server = Server()
top, data = world.top, world.data
# (two schedulers' machines, and one of runners)
works, cache = [top / "work0", top / "work1"], top / "work"
# (every run there's been a use for)
every: dict[str, dict[str, bytes]] = {}


def schedule(i: int, now: float) -> subprocess.Popen[str]:
    command: list[str | Path] = [grader / "grader", "schedule", "--work", works[i]]
    command += ["--config", world.config, "--now", str(now)]
    return subprocess.Popen(
        command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, start_new_session=True
    )


def scheduled(what: str, i: int, now: float) -> None:
    s = schedule(i, now)
    said, _ = s.communicate()
    check(what, s.returncode == 0, said)


def runner() -> subprocess.Popen[str]:
    with open(top / "runners.log", "a") as log:
        return subprocess.Popen(
            [sys.executable, grader / "src/runner.py", "--work", cache], stdout=log, stderr=log, text=True
        )


def todo() -> list[dict[str, object]]:
    return server.rows("select * from todo order by position")


def head() -> dict[str, float]:
    return server.rows("select at, next from list")[0]


class Cluster:
    """schedulers and runners, some killed every so often"""

    def __init__(self) -> None:
        self.runners: list[subprocess.Popen[str]] = []
        self.schedulers: list[subprocess.Popen[str] | None] = [None, None]
        self.killed = {"runners": 0, "runners stopped": 0, "runners paused": 0, "schedulers": 0, "the database": 0}
        self.back: threading.Timer | None = None

    def start(self) -> None:
        self.runners = [runner() for _ in range(RUNNERS)]

    def step(self, now: float, kill: bool) -> None:
        if kill and rnd.random() < 0.02 and not (self.back and self.back.is_alive()):
            podman("kill", server.name)
            self.back = threading.Timer(2, podman, ("start", server.name))
            self.back.start()
            self.killed["the database"] += 1
        for i, s in enumerate(self.schedulers):
            if s is None or s.poll() is not None:
                # (75: the database wasn't there)
                if s and s.returncode not in (0, -9, 75):
                    check("a scheduler", False, s.stdout and s.stdout.read())
                self.schedulers[i] = schedule(i, now)
            elif kill and rnd.random() < 0.15:
                os.killpg(s.pid, signal.SIGKILL)
                s.wait()
                self.killed["schedulers"] += 1
        for i, r in enumerate(self.runners):
            if r.poll() is not None:
                # (-15: told to stop before it had begun)
                if r.returncode not in (0, -9, -15):
                    check("a runner", False, r.returncode)
                self.runners[i] = runner()
            elif kill and rnd.random() < 0.04:
                how = rnd.choice(("runners", "runners stopped", "runners paused"))
                if how == "runners paused":
                    # (longer than a run's its own for: another takes it)
                    r.send_signal(signal.SIGSTOP)
                    threading.Timer(4, r.send_signal, (signal.SIGCONT,)).start()
                else:
                    r.send_signal(signal.SIGKILL if how == "runners" else signal.SIGTERM)
                self.killed[how] += 1

    def settle(self, now: float, kill: bool = True) -> bool:
        """till there's nothing to run"""
        begun = time.time()
        while time.time() < begun + 180:
            self.step(now, kill and time.time() < begun + 25)
            time.sleep(0.2)
            try:
                at, entries = head()["at"], todo()
            except Unreachable:
                continue
            if at > begun and not entries:
                return True
        return False

    def stop(self) -> None:
        for r in self.runners:
            r.terminate()
        for r in self.runners:
            r.wait()
        for s in self.schedulers:
            if s:
                s.wait()


def compare(what: str, now: float, cluster: Cluster, order: list[str]) -> None:
    """`order`: p1's milestones, as the list is to have them"""
    scheduled(f"{what}: scheduled", 0, now)
    entries = todo()
    batches = {e["batch"]: e["place"] for e in entries}
    same(f"  in order, {len(entries)} runs", list(batches.values()), [f"os101/p1/{m}" for m in order])
    want = world.expected()
    every.update(want)
    wanted = want.keys() - server.results().keys()
    same("  what's wanted, and hasn't been run", {e["name"] for e in entries}, wanted)
    cluster.start()
    check("  all run", cluster.settle(now))
    cluster.stop()
    got = server.results()
    wrong = [k for k in every.keys() | got.keys() if every.get(k) != got.get(k)]
    check(f"  as they are by hand, all {len(got)}", not wrong, wrong[:5])


def within(secs: float, what: Callable[[], object]) -> bool:
    for _ in range(int(secs * 10)):
        if what():
            return True
        time.sleep(0.1)
    return False


def log() -> str:
    return (top / "runners.log").read_text()


def stopped() -> bool:
    """a run that's no longer wanted, while it's being made, is stopped: or
    it was done already, as one may be"""
    for _ in range(10):
        working = "select name, worker from todo where worker is not null"
        busy = {f"run-{r['worker']}": r["name"] for r in server.rows(working)}
        on = [c for c in podman("ps", "--format", "{{.Names}}").split() if c in busy]
        if not on:
            time.sleep(0.2)
            continue
        name = busy[rnd.choice(on)]
        server.rows(f"delete from todo where name = '{name}' returning name")
        if not within(5, lambda: f"{name}: stopped: " in log() or name in server.results()):
            return False
        if f"{name}: stopped: " in log():
            return True
    return False


def main(cluster: Cluster) -> None:
    before = datetime(2026, 9, 10).timestamp()
    after = datetime(2026, 12, 1).timestamp()
    # (p1 has at most 2 runs of each test, and its live is last once it has
    # its min, 1)
    compare("p1's last deadline ahead", before, cluster, ["live", "phase1", "phase1", "phase2", "phase2", "live"])
    same("  the next deadline's said", head()["next"], datetime(2026, 9, 15, 23, 59, 59).timestamp())

    d = data / "os101_p1_alice"
    shutil.copytree(d / "@2026-09-20T12:00:00Z", d / "@2026-09-21T12:00:00Z")
    (d / "@2026-09-21T12:00:00Z/code.c").write_text("alice v4\n")
    world.push()
    compare("p1's last deadline crossed, and alice pushed", after, cluster, ["live", "live"])

    world.enroll("carol")
    (data / "os101_p1__override/t9.t").write_text("t9's\n")
    edit(world.courses, '"alice": 2', '"alice": 2, "bob": 3')
    world.push()
    compare("carol enrolled, an extension for bob, the override changed", after, cluster,
            ["phase1", "phase1", "phase2", "phase2", "live", "live"])  # fmt: skip

    # (a push while what was there before it is being run)
    edit(data / "os101_p1__override/Makefile", "sleep 0.3", "sleep 0.4")
    world.push()
    every.update(world.expected())
    scheduled("the override changed again: scheduled", 0, after)
    old = server.results().keys()
    git = ["git", f"--git-dir={world.remotes}/os101_p1_alice", "rev-parse", "master"]
    mine = subprocess.run(git, capture_output=True, text=True, check=True).stdout.strip()
    cluster.start()
    while not [k for k in server.results().keys() - old if k.startswith(f"os101_p1/alice/{mine}-")]:
        cluster.step(after, False)
        time.sleep(0.1)
    shutil.copytree(d / "@2026-09-21T12:00:00Z", d / "@2026-09-22T12:00:00Z")
    (d / "@2026-09-22T12:00:00Z/code.c").write_text("alice v5\n")
    world.push()
    check("alice pushed while runs were made: all run", cluster.settle(after))
    cluster.stop()
    want, got = world.expected(), server.results()
    every.update(want)
    check("  nothing that's wanted is missing", want.keys() <= got.keys(), want.keys() - got.keys())
    wrong = [k for k in got if got[k] != every.get(k)]
    check("  all as they are by hand", not wrong, wrong[:5])
    for i in (0, 1, 0, 1):
        schedule(i, after).communicate()
    refs = [["git", f"--git-dir={x}/hub/os101_p1.git", "for-each-ref"] for x in works]
    pins = [subprocess.run(r, capture_output=True, text=True, check=True).stdout for r in refs]
    check("no commit's kept that nothing wants", not any(pins), pins)
    print(f"     (killed: {cluster.killed})")

    # (runs that can't be made for now: their commits aren't there)
    edit(data / "os101_p1__override/Makefile", "sleep 0.4", "sleep 1.5")
    world.push()
    # (a lock of git's, left by a scheduler that was killed)
    hub = works[0] / "hub/os101_p1.git"
    git = ["git", f"--git-dir={world.remotes}/os101_p1__override", "rev-parse", "master"]
    new = subprocess.run(git, capture_output=True, text=True, check=True).stdout.strip()
    (hub / "refs/pin").mkdir(parents=True, exist_ok=True)
    (hub / f"refs/pin/{new}.lock").touch()
    (hub / "packed-refs.lock").touch()
    scheduled("a lock left by a scheduler that was killed isn't in the way", 0, after)
    (works[0] / "hub").rename(top / "away")
    cluster.runners = [runner()]

    def said() -> bool:
        status = subprocess.run([grader / "grader", "status"], capture_output=True, text=True, check=True).stdout
        return "tried " in status and "repository" in status

    check("what can't be run is said", within(20, said))
    scheduled("another scheduler, which has the commits", 1, after)

    # (what a runner that was killed leaves: a container, and its file)
    left = f"{server.name}-left"
    podman("run", "-d", "--rm", "--name", left, "--label", f"runner={left}", IMAGE, "sleep", "300")
    (cache / "runners" / left).touch()
    cluster.start()
    gone = within(20, lambda: not podman("ps", "-q", "--filter", f"name={left}"))
    check("a container whose runner was killed is removed", gone)
    check("a run that's no longer wanted is stopped", stopped())
    schedule(1, after).communicate()
    check("all run, once it has made its list", within(120, lambda: not todo()))
    cluster.stop()
    check("  with a result for each", world.expected().keys() <= server.results().keys())
    say = {"stopped, as they were another's by then": "stopped: another's", "tries failed": "couldn't be run",
           "run twice": "there was a result already"}  # fmt: skip
    print(f"     ({len(server.results())} runs; {', '.join(f'{log().count(v)} {k}' for k, v in say.items())})")


signal.signal(signal.SIGTERM, lambda *_: sys.exit(1))
print(f"seed {seed}")
# (tests that take a while, to be killed in)
edit(data / "os101_p1__override/Makefile", "%.test:\n", "%.test:\n\t@sleep 0.3\n")
world.push()
cluster = Cluster()
try:
    # (twice: the second finds it done)
    for _ in range(2):
        subprocess.run([grader / "grader", "database"], check=True, stdout=subprocess.DEVNULL)
    main(cluster)
finally:
    for r in cluster.runners:
        if r.poll() is None:
            r.kill()
            r.wait()
    if cluster.back:
        cluster.back.join()
    server.remove()
    for line in podman("ps", "-a", "--filter", "label=runner", "--format", '{{.ID}} {{.Label "runner"}}').splitlines():
        container, whose = line.split()
        if (cache / "runners" / whose).exists():
            podman("rm", "-f", "-t", "0", container)
world.remove()
done()
