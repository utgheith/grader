# The grader's top, laid out as the grader's git server is (gitolite): a
# repository courses_config, whose courses.json says what the courses and
# their projects are, and a repository per project, <course>_<project>,
# holding its starting code. Everything is read from branch master.
#
# Its settings are two files beside (maker)/, which ./runner writes from
# the grader's config.json (runner CONFIG: only these two of it, as it
# holds secrets), or the tests do. Not in git, as they name the server:
#
#   registry  first line: courses_config's URL (ssh://…), or a path in
#             the mount (remotes/courses_config, the stand-in the tests
#             use). Every other repository is next to it.
#   dropbox   first line: the directory on this machine with the students'
#             ssh keys, absolute or relative to $HOME
#
# What's below has its makers where it is:
#
#   server/         what the git server has, as of the last refresh of
#                   .clock/git; server/repos/<repo>/ is each repository
#   courses/        courses/<course>/ is each active course, and below it
#                   its students, its projects, and each project's
#                   submissions and milestones
#
# And this computes:
#
#   base           the server's URL: every repository's is base/NAME
#   dropbox_path   the dropbox: the directory with a directory per course
#                  holding the students' keys, <csid>.pub
#   registry.head  courses_config's commit (server/repos/courses_config/head)
#   courses.json   its courses.json, at that commit
#   toolchain      probe: the tests' tools, as PATH finds them, as of the
#                  last refresh of .clock/toolchain: a line each, its name,
#                  where it is and its version's line (or none). What a
#                  test's run on this machine (not in a docker image)
#                  reads: a new compiler, or emulator, runs the tests again,
#                  and only those it ran (mpod refreshes the clock when what
#                  PATH finds may have changed). And mpod's fingerprint of
#                  the image and PATH ($MAKERFS_TOOLCHAIN), if it's set:
#                  another image is other tools, though its compilers are
#                  the same (a disk tool a test's Makefile runs, say)
import os
import shutil
from pathlib import Path

import makerfs
from makerfs import entry, fail

# (git never prompts, and gives up on a server that doesn't answer)
GIT_ENV = {"GIT_SSH_COMMAND": "ssh -o BatchMode=yes -o ConnectTimeout=20", "GIT_TERMINAL_PROMPT": "0"}

# what the tests are built and run with, as far as the toolchain probe says
TOOLS = ["cc", "gcc", "c++", "g++", "as", "ld", "make", "gdb", "python3",
         "qemu-system-x86_64", "qemu-system-i386", "qemu-system-aarch64", "sgdisk", "mformat", "mcopy"]


async def tool(req: makerfs.Request, name: str) -> str:
    """tool `name`'s line: where it is, and the first line of its --version"""
    where = shutil.which(name)
    if where is None:
        return f"{name}: none"
    r = await req.run([where, "--version"], cwd=req.scratch(), check=False, text=True)
    first = (r.stdout or r.stderr).strip().splitlines()[:1]
    return f"{name}: {where}: {first[0] if first else f'exit {r.returncode}'}"


async def first_line(req: makerfs.Request, path: str) -> str:
    lines = (await req.read_text(path)).splitlines()
    return lines[0].strip() if lines else ""


async def registry(req: makerfs.Request) -> str:
    """courses_config's URL"""
    u = await first_line(req, "registry")
    if "://" in u:
        return u
    if u:
        return f"file://{req.mount}/{u}"
    fail("no registry URL in grader/registry (runner CONFIG writes it)")


async def dropbox(req: makerfs.Request) -> str:
    """the dropbox's absolute path"""
    box = await first_line(req, "dropbox")
    if not box:
        fail("no dropbox path in grader/dropbox (runner CONFIG writes it)")
    return str(Path.home() / box)


class Grader(makerfs.Directory):
    def label(self) -> str:
        return "grader"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 2

    @entry
    async def base(self) -> str:
        return (await registry(self.req)).rsplit("/", 1)[0] + "\n"

    @entry
    async def dropbox_path(self) -> str:
        return await dropbox(self.req) + "\n"

    @entry("registry.head")
    async def registry_head(self) -> str:
        repo = (await registry(self.req)).rsplit("/", 1)[1]
        f = f"server/repos/{repo}/head"
        if not await self.req.exists(f):
            fail(f"the server has no {repo}")
        head = await self.req.read_text(f)
        if not head.strip():
            fail(f"{repo} has no master")
        return head

    @entry("courses.json")
    async def courses_json(self) -> bytes:
        # exactly the probed commit: a push since doesn't change what this
        # reads
        h = (await self.req.read_text("registry.head")).strip()
        work = self.req.scratch() / "work"
        async with self.req.turn(makerfs.limit("ssh", 8)):
            await self.req.run(["git", "clone", "-q", "--bare", "--single-branch", "--branch", "master",
                               await registry(self.req), work], cwd=self.req.scratch(), env=GIT_ENV, say=True)
        shown = await self.req.run(["git", "--git-dir=.", "show", f"{h}:courses.json"], cwd=work)
        return shown.stdout

    @entry
    async def toolchain(self) -> str:
        await self.req.clock("toolchain")
        lines = [f"{await tool(self.req, t)}\n" for t in TOOLS]
        if fingerprint := os.environ.get("MAKERFS_TOOLCHAIN"):
            lines.append(f"fingerprint: {fingerprint}\n")
        return "".join(lines)
