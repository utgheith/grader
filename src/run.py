# ./run [--time SECS] [--runners N]: grading, all on this machine: the
# database's started, if it's this machine's; the list is made, and again
# every minute; and runners run what's on it, till there's nothing to run, or
# for SECS (900), after which what's begun is finished. Then, a table for each
# milestone that had runs made.
#
#   --runners N   how many runs at once, at most: by default, one for each
#                 thread there is for tests (see cpus.py)
#   --work, --config  as grader schedule's
#
# Other schedulers and runners may be at it too, here or elsewhere. What the
# runners say is in work/log/.
import argparse
import signal
import subprocess
import sys
import time
from pathlib import Path

import cpus
import database
from db import Database, Unreachable
from results import milestones, outcomes, table

here = Path(__file__).resolve().parent
EVERY = 60


def rows(db: Database, sql: str, *args: object) -> list[dict[str, object]]:
    with db() as c:
        return list(c.execute(sql.encode(), args))


def stop(*_: object) -> None:
    raise KeyboardInterrupt


def main() -> int:
    parser = argparse.ArgumentParser(prog="run")
    parser.add_argument("--time", type=float, default=900)
    parser.add_argument("--runners", type=int, default=len(cpus.Layout().pool))
    parser.add_argument("--work", type=Path, default=here.parent / "work")
    parser.add_argument("--config", type=Path, default=here.parent / "config.json")
    args = parser.parse_args()
    signal.signal(signal.SIGTERM, stop)
    database.ready()
    db = Database("run")
    [[began]] = [r.values() for r in rows(db, "select now()")]
    until = time.monotonic() + args.time
    logs = args.work / "log"
    logs.mkdir(parents=True, exist_ok=True)

    def schedule() -> int:
        command = [sys.executable, here / "schedule.py", "--work", args.work, "--config", args.config]
        return subprocess.run(command).returncode

    wrong = schedule()
    runners = []
    try:
        looked = time.monotonic()
        for i in range(args.runners):
            command = [sys.executable, here / "runner.py", "--work", args.work]
            with open(logs / f"runner-{i}", "w") as log:
                left = str(max(0, until - time.monotonic()))
                runners.append(subprocess.Popen([*command, "--time", left], stdout=log, stderr=log))
        while time.monotonic() < until and any(r.poll() is None for r in runners):
            time.sleep(0.5)
            try:
                empty = not rows(db, "select from todo limit 1")
            except Unreachable:
                continue
            # (nothing to run: but has anything been pushed since?)
            if empty or time.monotonic() > looked + EVERY:
                wrong, looked = schedule(), time.monotonic()
                if empty and not rows(db, "select from todo limit 1"):
                    break
        else:
            for r in runners:
                r.wait()
    finally:
        # (idle, or it's all to stop: what's not done is free for others)
        for r in runners:
            r.terminate()
        for r in runners:
            r.wait()
    ran = {r["code"] for r in rows(db, "select distinct code from results where finished > %s", began)}
    if not ran:
        print("nothing was run")
    for m in milestones(db, ""):
        if ran & set(m.codes()):
            print("\n".join(table(m, outcomes(db, m.codes()))))
    failed = rows(db, "select name, why from todo where why is not null order by batch, position")
    for f in failed:
        print(f"run: couldn't be run: {f['name']}: {f['why']}", file=sys.stderr)
    return 1 if wrong or failed else 0


try:
    sys.exit(main())
except KeyboardInterrupt:
    sys.exit(130)
