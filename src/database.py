# grader database: makes the database ready: there, and with its tables. It
# can be run again.
#
# Which one: what PGHOST and the rest say, or local.env. With neither, one is
# made on this machine: PostgreSQL in a container, grader-db, what it holds in
# the volume grader-db; and local.env, saying how to reach it (from this
# machine only). One made so is started again if it has stopped.
import os
import secrets
import socket
import subprocess
import sys
import time
from pathlib import Path

from db import LOCAL, Database, Unreachable, local

IMAGE = "docker.io/library/postgres:18"
NAME = "grader-db"


def podman(*args: str, wait: float = 0) -> None:
    """(tried again for `wait` seconds, if it fails)"""
    until = time.monotonic() + wait
    while True:
        r = subprocess.run(["podman", *args], stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, text=True)
        if r.returncode == 0:
            return
        if time.monotonic() >= until:
            sys.exit(f"database: podman {args[0]}: {r.stderr.strip()}")
        time.sleep(0.5)


def free() -> int:
    """a port no one has, for good: not of those the kernel gives out to
    whoever asks (from 32768 on), one of which may be taken when the
    container's next started"""
    for port in range(5433, 5533):
        with socket.socket() as s:
            try:
                s.bind(("127.0.0.1", port))
                return port
            except OSError:
                continue
    sys.exit("database: no port free, of 5433 to 5532")


def new() -> None:
    """local.env, and the container it's about"""
    there = [["container", "exists"], ["volume", "exists"]]
    if any(subprocess.run(["podman", *what, NAME]).returncode == 0 for what in there):
        sys.exit(f"database: there's a container or volume {NAME} already, but no local.env here to say its password")
    port = free()
    says = {
        "PGHOST": "127.0.0.1", "PGPORT": str(port), "PGUSER": "postgres", "PGDATABASE": "postgres",
        "PGPASSWORD": secrets.token_hex(16), "CONTAINER": NAME,
    }  # fmt: skip
    fd = os.open(LOCAL, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with open(fd, "w") as f:
        f.write("# the database: libpq's settings (made by grader database, with the container\n")
        f.write("# CONTAINER). For another, change these, and take CONTAINER out\n")
        f.writelines(f"{k}={v}\n" for k, v in says.items())
    # (the password isn't on the command line, which anyone can see)
    os.environ["POSTGRES_PASSWORD"] = says["PGPASSWORD"]
    podman("create", "--name", NAME, "-e", "POSTGRES_PASSWORD", "-v", f"{NAME}:/var/lib/postgresql",
           "-p", f"127.0.0.1:{port}:5432", IMAGE)  # fmt: skip


def ready() -> None:
    if "PGHOST" not in os.environ:
        if not LOCAL.exists():
            new()
        if container := local().get("CONTAINER"):
            # (just stopped, its port may be taken for a moment yet)
            podman("start", container, wait=10)
    db = Database("setup")
    until = time.monotonic() + 30
    while True:
        try:
            with db() as c:
                c.execute((Path(__file__).parent / "schema.sql").read_bytes())
            return db.close()
        except Unreachable as e:
            if time.monotonic() > until:
                sys.exit(f"database: {e}")
            time.sleep(0.5)


if __name__ == "__main__":
    ready()
    print(f"database: ready ({os.environ['PGHOST']})")
