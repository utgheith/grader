# grader/courses/<course>/projects/<project>/milestones/<milestone>/prepared/:
# a directory per student with something to grade for the milestone,
# holding all it takes to build and test their work for it, so the staff
# can take a copy anywhere and run the code that gave the student's
# results: their code, less its tests; the project's overrides; and the
# milestone's tests. `make TEST.test` in a copy is on the files TEST's run
# was on (see the project's runs/), but for the other tests', which are
# there too.
#
# - The commit graded: the one the first line of commit_id_MILESTONE at
#   the head of their master names, if it names one; else the last commit
#   on master, along first parents, committed by their deadline
#   (../deadlines/<student>: the milestone's, plus their extension); live's
#   is master itself.
# - Only a submission counts: their master's files must differ from the
#   project's.
# - The project's override repository's files go on top, and then the
#   files at the top whose extension is one of the project's
#   test_extensions are removed: the student's tests (they aren't theirs
#   to change), and the override's, which are every milestone's.
# - What's at the top named like one of the milestone's tests, whatever
#   its extension (a student's own TEST.result, say), is removed, as the
#   test's run does.
# - The milestone's tests (../tests/) are copied in, TEST.EXT.
# - prepared_commit says which commit it is: its id, and when it was
#   committed.
#
# And commits: a line per student with something to grade, their CSID and
# the commit graded (what runs/<student>/latest points at, and who's in
# runs/).
#
# What one student's directory reads is only theirs, and the project's: not
# the milestone's settings (../milestone.json), which an extension for
# anyone changes, nor who's enrolled. So an extension, or a student
# enrolled, makes again only that student's.
import asyncio
import os
import shutil
import uuid
from pathlib import Path

import makerfs
from makerfs import MountPath


async def git(req: makerfs.Request, g: MountPath, *args: str) -> str:
    """git's output, stripped (its failure fails the production)"""
    r = await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g, text=True,
                      limit=makerfs.limit("git", 16))
    return r.stdout.strip()


async def try_git(req: makerfs.Request, g: MountPath, *args: str) -> str | None:
    """git's output, stripped; None if it fails"""
    r = await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g, check=False, text=True,
                      limit=makerfs.limit("git", 16))
    return r.stdout.strip() if r.returncode == 0 else None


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


async def checkout(req: makerfs.Request, g: MountPath, commit: str, into: Path) -> None:
    """`commit`'s files written into `into`, over what's there, as git
    checks them out: what's at a file's path (a link, a directory) is
    replaced, and nothing is written through a link (tarfile wrote the
    override's file through the student's link of the same name, to
    wherever it pointed, or refused it). In a scratch index, the
    repository's own untouched; and nothing passes through this process (an
    archive would, all of it). Its files are dated when it was committed,
    as git archive dated them: a copy of what's made is what a run of
    another copy was on, times too, which make goes by."""
    env = {"GIT_INDEX_FILE": str(req.scratch() / f"index-{uuid.uuid4().hex}")}
    cmd = ["git", "-c", "safe.directory=*", "--git-dir=."]
    await req.run([*cmd, "read-tree", commit], cwd=g, env=env, limit=makerfs.limit("git", 16))
    await req.run([*cmd, f"--work-tree={into.absolute()}", "checkout-index", "-a", "-f"], cwd=g, env=env,
                  limit=makerfs.limit("git", 16))
    when = int((await req.run([*cmd, "show", "-s", "--format=%ct", commit], cwd=g, text=True,
                              limit=makerfs.limit("git", 16))).stdout)
    listed = (await req.run([*cmd, "ls-tree", "-r", "-z", commit], cwd=g, limit=makerfs.limit("git", 16))).stdout
    await makerfs.blocking(dated, into, listed, when)


class Prepared(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, project: MountPath, milestone: MountPath,
                 **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.project, self.milestone = course, project, milestone

    def label(self) -> str:
        return f"prepared {self.course.name}_{self.project.name}/{self.milestone.name}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    @makerfs.once
    async def base(self) -> str:
        """the project's tree, at its head (what isn't a submission)"""
        head = (await self.req.read_text(self.project / "head")).strip()
        return await git(self.req, self.project / "git", "rev-parse", f"{head}^{{tree}}")

    async def enrolled(self) -> list[str]:
        return sorted(await self.req.read_json(self.course / "enrollment.json", dict[str, str]))

    async def graded(self, csid: str) -> str | None:
        """the student's commit to grade, if any"""
        name = self.milestone.name
        s = self.project / "submissions" / csid
        head = (await self.req.read_text(s / "head")).strip()
        if not head:
            return None
        g = s / "git"
        if await git(self.req, g, "rev-parse", f"{head}^{{tree}}") == await self.base():
            return None
        if name == "live":
            return head
        text = await try_git(self.req, g, "cat-file", "blob", f"{head}:commit_id_{name}")
        named = text.splitlines()[0].strip() if text else ""
        if named:
            sha = await try_git(self.req, g, "rev-parse", "-q", "--verify", f"{named}^{{commit}}")
            if sha:
                return sha
            self.req.say(f"{csid}: commit_id_{name} names no commit ('{named}'): ignored")
        by = int((await self.req.read_text(self.milestone / "deadlines" / csid)).strip())
        for line in (await git(self.req, g, "log", "--first-parent", "--format=%H %ct", head)).splitlines():
            sha, at = line.split()
            if int(at) <= by:
                return sha
        return None

    async def all_graded(self) -> dict[str, str | None]:
        """every enrolled student's commit to grade, if any: all at once, as
        finding one may mean fetching their repository from the server (a
        clone, the first time: seconds each; see the submission's maker
        for how many at once)"""
        enrolled = await self.enrolled()
        got = await asyncio.gather(*(self.graded(c) for c in enrolled))
        return dict(zip(enrolled, got))

    async def list(self) -> makerfs.Names:
        self.req.say(f"looking for the commits to grade of {len(await self.enrolled())} students")
        graded = await self.all_graded()
        return [f"{csid}/" for csid, commit in graded.items() if commit] + ["commits"]

    async def produce(self, name: str) -> None:
        if name == "commits":
            graded = await self.all_graded()
            self.req.out("commits").write_text("".join(f"{csid} {c}\n" for csid, c in graded.items() if c))
        # (only a listed name is asked: an enrolled student's, with something
        # to grade, as their own reads say)
        elif commit := await self.graded(name):
            await prepare(self.req, self.project, self.milestone, name, commit)


def base_name(name: str) -> str:
    """a file's name less its extension (after the last dot)"""
    return name.rsplit(".", 1)[0] if "." in name else name


def remove(f: Path) -> None:
    if f.is_dir() and not f.is_symlink():
        shutil.rmtree(f)
    else:
        f.unlink()


def add_tests(of: Path, into: Path) -> None:
    """the tests' files in `of`, copied into `into` (modes, times and links
    kept), where what's named like one of the tests is removed first"""
    tests = {base_name(f.name) for f in of.iterdir()}
    for f in into.iterdir():
        if base_name(f.name) in tests:
            remove(f)
    for f in of.iterdir():
        if f.is_dir() and not f.is_symlink():
            shutil.copytree(f, into / f.name, symlinks=True)
        else:
            shutil.copy2(f, into / f.name, follow_symlinks=False)


async def prepare(req: makerfs.Request, project: MountPath, milestone: MountPath, csid: str, commit: str) -> None:
    req.say(f"preparing {csid} at {commit[:10]}")
    out = req.out(csid)
    out.mkdir(parents=True)
    g = project / "submissions" / csid / "git"
    await checkout(req, g, commit, out)
    override = (await req.read_text(project / "override.head")).strip()
    if override:
        await checkout(req, project / "override.git", override, out)
    # (an extension: after the last dot)
    tests = set((await req.read_text(project / "test_extensions")).split())
    for f in out.iterdir():
        if "." in f.name and f.name.rsplit(".", 1)[1] in tests:
            remove(f)
    await makerfs.blocking(add_tests, await req.path(milestone / "tests"), out)
    when = await git(req, g, "log", "-1", "--format=%cI", commit)
    # (as the grader writes it: an offset, never Z)
    if when.endswith("Z"):
        when = when[:-1] + "+00:00"
    (out / "prepared_commit").write_text(f"{commit}\n{when}\n")
