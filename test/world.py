# What the tests share: a world made up (a git server, from server/data; a
# dropbox; a config.json), what's to come of it, and a database. (PYTHONPATH is
# to have src/: see run.sh.)
import os
import pickle
import shutil
import socket
import subprocess
import sys
import tempfile
import time
from pathlib import Path
from typing import Any

here = Path(__file__).resolve().parent
grader = here.parent
import tree
from db import Database, Unreachable

MAKERFS = os.environ.get("MAKERFS", str(grader / "makerfs/target/release/makerfs"))
POSTGRES = "docker.io/library/postgres:18"
failed = 0


def check(what: str, ok: object, why: object = "") -> None:
    global failed
    failed += not ok
    print(f"{'ok  ' if ok else 'FAIL'} {what}{'' if ok else f': {why}'}", flush=True)


def same(what: str, got: object, wanted: object) -> None:
    check(what, got == wanted, f"{got!r}, not {wanted!r}")


def podman(*args: str) -> str:
    return subprocess.run(["podman", *args], check=True, capture_output=True, text=True).stdout


def edit(f: Path, a: str, b: str) -> None:
    text = f.read_text()
    assert a in text, (f, a)
    f.write_text(text.replace(a, b, 1))


class World:
    """os101 has two students, alice and bob, and web201 none"""

    def __init__(self, image: str = "") -> None:
        self.top = Path(tempfile.mkdtemp(prefix="grader-test-"))
        self.data, self.remotes, self.box = self.top / "server/data", self.top / "remotes", self.top / "box"
        self.config, self.image = self.top / "config.json", image
        self.courses = self.data / "courses_config/courses.json"
        shutil.copytree(here / "server", self.top / "server", symlinks=True)
        edit(self.courses, '"os101": {', f'"os101": {{\n    "image": "{image}",')
        for c in ("os101", "web201"):
            (self.box / c).mkdir(parents=True)
        self.enroll("alice")
        self.enroll("bob")
        self.config.write_text(
            f'{{"registry": "file://{self.remotes}/courses_config", "dropbox_path": "{self.box}", "secret": "not-kept"}}'
        )
        self.push()

    def push(self) -> None:
        """what's in `data`, pushed"""
        subprocess.run([sys.executable, here / "push.py", self.data, self.remotes], check=True)

    def enroll(self, csid: str) -> None:
        (self.box / f"os101/{csid}.pub").write_text(f"ssh-ed25519 AAAA{csid} {csid}@laptop\n")

    def ready(self, t: Path) -> None:
        tree.ready(grader / "template", self.config, t)

    def under(self, t: Path, *command: object) -> subprocess.CompletedProcess[str]:
        """`command`, in the tree `t`, under makerfs"""
        env = {**os.environ, "PATH": f"{Path(sys.executable).parent}:{os.environ['PATH']}"}
        return subprocess.run(
            [MAKERFS, "--trace", str(t), "--", *map(str, command)], cwd=t, env=env, capture_output=True, text=True
        )

    def expected(self) -> dict[str, dict[str, bytes]]:
        """what's to come of every run wanted now, by its name: its tests run
        on copies of prepared/, as anyone who takes one would"""
        t, out = self.top / "reference", self.top / "expected"
        self.ready(t)
        r = self.under(t, sys.executable, here / "expected.py", t, out)
        assert r.returncode == 0, r.stderr
        with open(out, "rb") as f:
            made: dict[str, dict[str, bytes]] = pickle.load(f)
        return made

    def remove(self) -> None:
        if failed:
            print(f"(kept: {self.top})")
        else:
            shutil.rmtree(self.top)


class Server:
    """a database, in a container of its own, in the environment"""

    def __init__(self) -> None:
        self.name = f"grader-test-{os.getpid()}"
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            port = str(sock.getsockname()[1])
        os.environ |= {
            "PGHOST": "127.0.0.1", "PGPORT": port, "PGUSER": "postgres", "PGDATABASE": "postgres",
            "PGPASSWORD": os.urandom(8).hex(),
        }  # fmt: skip
        self.db = Database("test")
        podman("run", "-d", "--name", self.name, "-e", f"POSTGRES_PASSWORD={os.environ['PGPASSWORD']}",
               "-p", f"127.0.0.1:{port}:5432", POSTGRES)  # fmt: skip
        for _ in range(100):
            try:
                self.rows("select 1")
                break
            except Unreachable:
                time.sleep(0.2)

    def rows(self, sql: str) -> list[dict[str, Any]]:
        with self.db() as c:
            return c.execute(sql.encode()).fetchall()

    def results(self) -> dict[str, dict[str, bytes]]:
        """what there is, as World.expected says it"""
        out: dict[str, dict[str, bytes]] = {}
        for r in self.rows("select name, outcome, file, data from results left join files using (name)"):
            run = out.setdefault(r["name"], {"outcome": r["outcome"].encode()})
            # (.err: the threads it ran on, different each time)
            if r["file"] and not r["file"].endswith(".err"):
                run[r["file"]] = bytes(r["data"])
        return out

    def remove(self) -> None:
        self.db.close()
        subprocess.run(["podman", "rm", "-f", "-v", "-t", "0", self.name], stdout=subprocess.DEVNULL)


def done() -> None:
    print("all passed" if not failed else f"{failed} FAILED")
    sys.exit(bool(failed))
