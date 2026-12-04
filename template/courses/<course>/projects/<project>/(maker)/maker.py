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

import makerfs
from makerfs import MountPath, fail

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


async def head_of(req: makerfs.Request, name: str, out: str, optional: bool = False) -> None:
    """repository `name`'s master's commit, from what the server has (see
    grader/server), into `out`; if `optional`, no repository is an empty
    head, not a failure"""
    f = f"{SERVER}/{name}/head"
    if await req.exists(f):
        req.out(out).write_text(await req.read_text(f))
    elif optional:
        req.out(out).write_text("")
    else:
        fail(f"the server has no {name}")


async def clone(req: makerfs.Request, name: str, out: str, head: str) -> None:
    """a bare clone of repository `name` into `out`, with commit `head` (an
    empty directory if there's none)"""
    if not head:
        req.out(out).mkdir()
        return
    url = (await req.read_text(BASE)).strip() + "/" + name
    async with req.turn(makerfs.limit("ssh", 8)):
        await git(req, "clone", "-q", "--bare", "--single-branch", "--branch", "master", url, req.out(out), say=True)
    await git(req, f"--git-dir={req.out(out)}", "cat-file", "-e", f"{head}^{{commit}}")


async def head(req: makerfs.Request, path: str) -> str:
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


class Project(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, project: MountPath | None = None,
                 **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.project = course, project

    def label(self) -> str:
        return f"project {self.course.name}_{self.project.name if self.project else '*'}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 2

    async def names(self) -> makerfs.Names:
        projects = (await self.req.read_json(self.course / "config.json"))["projects"]
        return [p for p, c in projects.items() if c.get("active") not in (None, False)]

    async def list(self) -> makerfs.Names:
        return ["head", "git/", "checkout/", "override.head", "override.git/", "config.json", "aliases.json",
                "test_extensions", "docker_file", "cores"]

    async def produce(self, name: str) -> None:
        # (produce is asked of an instance: its project is set)
        assert self.project is not None
        # (its repository's name)
        repo = f"{self.course.name}_{self.project.name}"
        match name:
            case "head":
                await head_of(self.req, repo, "head")
                if not self.req.out("head").read_text().strip():
                    fail(f"{repo} has no master")
            case "git":
                await clone(self.req, repo, "git", await head(self.req, "head"))
            case "checkout":
                # exactly the probed commit
                h = await head(self.req, "head")
                self.req.say(f"checking out {repo} at {h[:10]}")
                self.req.out("checkout").mkdir()
                await checkout(self.req, "git", h, self.req.out("checkout"))
            case "override.head":
                await head_of(self.req, f"{repo}__override", "override.head", optional=True)
            case "override.git":
                await clone(self.req, f"{repo}__override", "override.git", await head(self.req, "override.head"))
            case "aliases.json":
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
                self.req.out("aliases.json").write_text(json.dumps(aliases, indent=2, sort_keys=True) + "\n")
            case "config.json":
                config = (await self.req.read_json(self.course / "config.json"))["projects"].get(self.project.name)
                self.req.out("config.json").write_text(
                    json.dumps(config, indent=2, sort_keys=True, ensure_ascii=False) + "\n")
            case "test_extensions":
                exts = (await self.req.read_json("config.json")).get("test_extensions") or []
                self.req.out(name).write_text("".join(f"{e}\n" for e in exts))
            case "docker_file" | "cores":
                v = (await self.req.read_json("config.json")).get(name)
                self.req.out(name).write_text(f"{v}\n" if v not in (None, "") else "")
