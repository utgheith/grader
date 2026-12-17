# grader schedule [--work DIR] [--config CONFIG] [--url URL] [--now T]: puts
# the list of what's to be run, as the world is now, in the database, and
# exits. It asks the git server and the dropbox, makes what's out of date in
# its tree, and runs todo.py on that.
#
#   --work DIR       where its things are (the checkout's work/): DIR/tree, and
#                    DIR/hub, where runners get the code. No other machine's
#   --config CONFIG  the grader's config.json (the checkout's)
#   --url URL        what DIR/hub is to the runners, if they're on other
#                    machines: ssh://HOST/DIR/hub
#   --now T          as if it were T (seconds since the epoch): deadlines
#
# To be run after a push, at the next deadline (grader status says when),
# and every minute or so.
import argparse
import sys
from pathlib import Path

import tree
from tree import top


def main() -> None:
    parser = argparse.ArgumentParser(prog="grader schedule")
    parser.add_argument("--work", type=Path, default=top / "work")
    parser.add_argument("--config", type=Path, default=top / "config.json")
    parser.add_argument("--url")
    parser.add_argument("--now")
    args = parser.parse_args()
    work = args.work.absolute()
    tree.lock(work)
    try:
        tree.ready(top / "template", args.config, work / "tree")
    except tree.Wrong as e:
        sys.exit(f"schedule: {e}")
    command = [sys.executable, "-P", str(top / "src/todo.py"), str(work / "tree"), str(work / "hub")]
    for name in ("url", "now"):
        if value := getattr(args, name):
            command += [f"--{name}", value]
    tree.run(work, command)


main()
