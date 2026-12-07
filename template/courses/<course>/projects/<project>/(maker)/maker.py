# grader/courses/<course>/projects/<project>/: one project, $project, from
# its repository, <course>_<project>, branch master, and its override
# repository (<course>_<project>__override: the staff's tests and
# Makefiles).
#
#   names          (in projects/) the course's active projects, in its
#                  ../config.json
#
#   head           the repository's commit, as of the last refresh of
#                  .clock/git (from grader/server)
#   git/           a bare clone with that commit
#   checkout/      its files at that commit, dated when it was committed
#                  (no .git: a clone's own bookkeeping differs every time,
#                  which would defeat early cutoff)
#   override.head  the override repository's commit, empty if there's
#                  none
#   override.git/  a bare clone with that commit (empty if none)
#   config.json    its entry in the course's config.json
#   test_extensions  its test_extensions, one per line; docker_file, the
#                  name of the file in grader/docker/ its tests run in (a
#                  line, empty if none); cores, how many each test is
#                  given (a line, empty if it doesn't say). Each its own
#                  product, read instead of config.json by what needs only
#                  it: config.json changes with any of the project's
#                  settings (a milestone's, a student's extension), and
#                  what reads it is made again when it does. A test's run
#                  reads docker_file and cores, so an extension leaves
#                  every run as it is.
#   aliases.json   {csid: alias}: the names students' tests go by, which the
#                  chosen tests in config.json are given by. The alias the
#                  old grader gave, if its aliases repository (<course>_
#                  <project>__aliases) is there and has the student; and, for
#                  each other student with a submission (milestones/live/
#                  prepared/commits), a new one, numbered on from the highest
#
# Below, in their own directories: submissions/<student>/ and
# milestones/<milestone>/.
import json
import os
import uuid
from pathlib import Path
from typing import TypedDict

import makerfs
from makerfs import MountPath, entry, fail

GIT_ENV = {"GIT_SSH_COMMAND": "ssh -o BatchMode=yes -o ConnectTimeout=20", "GIT_TERMINAL_PROMPT": "0"}
SERVER = "../../../../server/repos"
BASE = "../../../../base"


async def git(req: makerfs.Request, *args: str | os.PathLike[str], cwd: str | os.PathLike[str] | None = None,
              say: bool = False) -> bytes:
    """git's output (in the production's scratch space unless `cwd`; with
    `say`, its command line said, as it starts)"""
    return (await req.run(["git", "-c", "safe.directory=*", *args], cwd=cwd or req.scratch(),
                              env=GIT_ENV, say=say)).stdout


def dated(into: Path, listed: bytes, when: int) -> None:
    """the files `listed` (ls-tree -r -z) in `into` given time `when`"""
    for entry in listed.split(b"\0"):
        if not entry:
            continue
        what, name = entry.split(b"\t", 1)
        mode, kind, _ = what.split()
        # (as tar dated them: not links; nor a submodule, which isn't there)
        if kind == b"blob" and mode != b"120000":
            os.utime(into / os.fsdecode(name), (when, when))


async def checkout(req: makerfs.Request, g: str, commit: str, into: Path) -> None:
    """`commit`'s files (of repository `g`) written into `into`, as git
    checks them out, in a scratch index (the repository's own untouched):
    nothing passes through this process (an archive would, all of it).
    They're dated when it was committed, as git archive dated them."""
    env = {**GIT_ENV, "GIT_INDEX_FILE": str(req.scratch() / f"index-{uuid.uuid4().hex}")}
    cmd = ["git", "-c", "safe.directory=*", "--git-dir=."]
    await req.run([*cmd, "read-tree", commit], cwd=g, env=env)
    await req.run([*cmd, f"--work-tree={into.absolute()}", "checkout-index", "-a", "-f"], cwd=g, env=env)
    when = int((await req.run([*cmd, "show", "-s", "--format=%ct", commit], cwd=g, env=env, text=True)).stdout)
    listed = (await req.run([*cmd, "ls-tree", "-r", "-z", commit], cwd=g, env=env)).stdout
    await makerfs.blocking(dated, into, listed, when)


async def head_of(req: makerfs.Request, name: str, optional: bool = False) -> str:
    """repository `name`'s master's commit, from what the server has (see
    grader/server); if `optional`, no repository is an empty head, not a
    failure"""
    f = f"{SERVER}/{name}/head"
    if await req.exists(f):
        return await req.read_text(f)
    if optional:
        return ""
    fail(f"the server has no {name}")


async def clone(req: makerfs.Request, name: str, into: Path, head: str) -> Path:
    """a bare clone of repository `name` into `into`, with commit `head` (an
    empty directory if there's none)"""
    if not head:
        into.mkdir()
        return into
    url = (await req.read_text(BASE)).strip() + "/" + name
    async with req.turn(makerfs.limit("ssh", 8)):
        await git(req, "clone", "-q", "--bare", "--single-branch", "--branch", "master", url, into, say=True)
    await git(req, f"--git-dir={into}", "cat-file", "-e", f"{head}^{{commit}}")
    return into


async def read_head(req: makerfs.Request, path: str) -> str:
    return (await req.read_text(path)).strip()


def published_aliases(text: str) -> dict[str, int]:
    """what's in the aliases repository's aliases.json, as the old grader
    writes it: a list of [csid, alias] pairs. Anything else is a failure:
    read as no aliases, the chosen tests would be other students'."""
    try:
        pairs = json.loads(text)
    except ValueError as e:
        fail(f"the aliases repository's aliases.json isn't JSON: {e}")
    if not isinstance(pairs, list) or not all(
            isinstance(x, list) and [type(y) for y in x] == [str, int] for x in pairs):
        fail("the aliases repository's aliases.json isn't a list of [csid, alias] pairs")
    aliases: dict[str, int] = dict(pairs)
    if len(aliases) != len(pairs) or len(set(aliases.values())) != len(pairs):
        fail("the aliases repository's aliases.json has a student, or an alias, twice")
    return aliases


class CourseConfig(TypedDict):
    """what a course's config.json has that's read here: its projects"""
    projects: dict[str, dict[str, makerfs.Json]]


class Project(makerfs.Directory):
    course: MountPath
    # (not given when names() is asked, of projects/)
    project: MountPath | None = None

    def label(self) -> str:
        return f"project {self.course.name}_{self.project.name if self.project else '*'}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 2

    async def names(self) -> makerfs.Names:
        projects = (await self.req.read_json(self.course / "config.json", CourseConfig))["projects"]
        return [p for p, c in projects.items() if c.get("active") not in (None, False)]

    def repo(self) -> str:
        """its repository's name"""
        # (an entry is asked of an instance: its project is set)
        assert self.project is not None
        return f"{self.course.name}_{self.project.name}"

    @entry
    async def head(self) -> str:
        h = await head_of(self.req, self.repo())
        if not h.strip():
            fail(f"{self.repo()} has no master")
        return h

    @entry
    async def git(self) -> Path:
        return await clone(self.req, self.repo(), self.at("git"), await read_head(self.req, "head"))

    @entry
    async def checkout(self) -> Path:
        # exactly the probed commit
        h = await read_head(self.req, "head")
        self.req.say(f"checking out {self.repo()} at {h[:10]}")
        out = self.at("checkout")
        out.mkdir()
        await checkout(self.req, "git", h, out)
        return out

    @entry("override.head")
    async def override_head(self) -> str:
        return await head_of(self.req, f"{self.repo()}__override", optional=True)

    @entry("override.git")
    async def override_git(self) -> Path:
        return await clone(self.req, f"{self.repo()}__override", self.at("override.git"),
                           await read_head(self.req, "override.head"))

    @entry("config.json")
    async def config_json(self) -> str:
        assert self.project is not None
        config = (await self.req.read_json(self.course / "config.json", CourseConfig))["projects"].get(self.project.name)
        return json.dumps(config, indent=2, sort_keys=True, ensure_ascii=False) + "\n"

    @entry("aliases.json")
    async def aliases_json(self) -> str:
        repo = self.repo()
        published: dict[str, int] = {}
        f = f"{SERVER}/{repo}__aliases/head"
        h = (await self.req.read_text(f)).strip() if await self.req.exists(f) else ""
        if h:
            work = self.req.scratch() / "aliases.git"
            url = (await self.req.read_text(BASE)).strip() + f"/{repo}__aliases"
            async with self.req.turn(makerfs.limit("ssh", 8)):
                await git(self.req, "clone", "-q", "--bare", "--single-branch", "--branch", "master", url, work,
                          say=True)
            # (a repository with no aliases.json yet has no aliases)
            if await git(self.req, f"--git-dir={work}", "ls-tree", h, "--", "aliases.json"):
                text = await git(self.req, f"--git-dir={work}", "cat-file", "blob", f"{h}:aliases.json")
                published = published_aliases(text.decode())
        aliases = dict(published)
        following = max(published.values(), default=0) + 1
        commits = await self.req.read_text("milestones/live/prepared/commits")
        for csid in sorted(line.split()[0] for line in commits.splitlines()):
            if csid not in aliases:
                aliases[csid] = following
                following += 1
        return json.dumps(aliases, indent=2, sort_keys=True) + "\n"

    async def setting(self, name: str) -> makerfs.Json:
        """its config.json's `name` (None if it hasn't one)"""
        return (await self.req.read_json("config.json", dict[str, makerfs.Json])).get(name)

    @entry
    async def test_extensions(self) -> str:
        exts = await self.setting("test_extensions") or []
        if not isinstance(exts, list):
            fail(f"test_extensions is {exts!r}, not a list")
        return "".join(f"{e}\n" for e in exts)

    @entry
    async def docker_file(self) -> str:
        v = await self.setting("docker_file")
        return f"{v}\n" if v not in (None, "") else ""

    @entry
    async def cores(self) -> str:
        v = await self.setting("cores")
        return f"{v}\n" if v not in (None, "") else ""
