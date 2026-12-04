# .../<test>/<hash>/: test $test's files, at $hash: for each of the
# project's test_extensions, in order, the git object id of TEST.EXT (its
# first 12 digits; a blob's followed by x if it's executable), joined by
# -. A milestone's test_ids gives each test's (see the milestone's maker).
# The files come back from git by those ids, so a test's old version can
# be run again as long as its repository has it. The repositories (and
# aliases.json, to say which) are read from outside, unrecorded: the ids
# fix the files, so once made, they stay.
#
#   files/  TEST.EXT for each extension, as the Makefile runs them: from
#           the override repository, or, for a student's test (named by
#           their alias), from theirs
import uuid
from pathlib import Path

import makerfs
from makerfs import MountPath, fail


async def git(req: makerfs.Request, g: MountPath, *args: str) -> bytes:
    """git's output, in repository `g` (from outside: unrecorded)"""
    return (await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g, outside=True)).stdout


async def git_text(req: makerfs.Request, g: MountPath, *args: str) -> str:
    """the same, as text"""
    return (await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g, outside=True,
                          text=True)).stdout


async def checkout(req: makerfs.Request, g: MountPath, rev: str, into: Path) -> None:
    """`rev`'s files (a tree's), written into `into` as git checks them
    out, in a scratch index (the repository's own untouched): nothing
    passes through this process (an archive would, all of it). They're
    dated when they're written, as git archive dated a tree's"""
    env = {"GIT_INDEX_FILE": str(req.scratch() / f"index-{uuid.uuid4().hex}")}
    cmd = ["git", "-c", "safe.directory=*", "--git-dir=."]
    await req.run([*cmd, "read-tree", rev], cwd=g, env=env, outside=True)
    await req.run([*cmd, f"--work-tree={into.absolute()}", "checkout-index", "-a", "-f"], cwd=g, env=env,
                  outside=True)


async def repository(req: makerfs.Request, project: MountPath, test: str) -> MountPath:
    """where test `test`'s files are, in `project`: its student's
    repository, if it's named by an alias, else the override repository"""
    aliases: dict[str, int] = await req.read_json(project / "aliases.json", outside=True)
    for csid, alias in aliases.items():
        if test == f"{alias:03d}":
            return project / "submissions" / csid / "git"
    return project / "override.git"


class Files(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, project: MountPath, test: MountPath,
                 hash: MountPath | None = None, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.project, self.test, self.hash = course, project, test, hash

    def label(self) -> str:
        hash_ = self.hash.name if self.hash else ""
        return f"test {self.course.name}_{self.project.name}/{self.test.name}/{hash_}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def list(self) -> makerfs.Names:
        return ["files/"]

    async def produce(self, name: str) -> None:
        if name != "files":
            return
        # (produce is asked of an instance: its hash is set)
        assert self.hash is not None
        test, hash_ = self.test.name, self.hash.name
        exts = (await self.req.read_text(self.project / "test_extensions")).split()
        ids = hash_.split("-")
        if len(ids) != len(exts):
            fail(f"{hash_}: {len(ids)} ids, for {len(exts)} test extensions")
        g = await repository(self.req, self.project, test)
        out = self.req.out("files")
        out.mkdir()
        for ext, id_ in zip(exts, ids):
            oid, executable = id_.removesuffix("x"), id_.endswith("x")
            dest = out / f"{test}.{ext}"
            if (await git_text(self.req, g, "cat-file", "-t", oid)).strip() == "tree":
                dest.mkdir()
                await checkout(self.req, g, oid, dest)
            else:
                dest.write_bytes(await git(self.req, g, "cat-file", "blob", oid))
                dest.chmod(0o755 if executable else 0o644)
