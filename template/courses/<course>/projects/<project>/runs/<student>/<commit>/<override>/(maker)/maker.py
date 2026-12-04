# .../runs/<student>/<commit>/<override>/: the student's code at $commit,
# with the override repository's $override on top ("none": no override
# repository), as the grader prepares it:
#
#   code/  the commit's files, the override's over them, and then the
#          files at the top whose extension is one of the project's
#          test_extensions removed (the tests aren't the student's to
#          change); prepared_commit says which commit, and when it was
#          committed
#
# The repositories are read from outside (unrecorded): a commit's files
# are the same whatever the repository gets later, so code, once made,
# stays, even if the commit is pushed away.
import os
import shutil
import uuid
from pathlib import Path

import makerfs
from makerfs import MountPath


async def git(req: makerfs.Request, g: MountPath, *args: str) -> bytes:
    """git's output, in repository `g` (from outside: unrecorded)"""
    return (await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g, outside=True)).stdout


async def git_text(req: makerfs.Request, g: MountPath, *args: str) -> str:
    """the same, as text"""
    return (await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g, outside=True,
                          text=True)).stdout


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
    await req.run([*cmd, "read-tree", commit], cwd=g, env=env, outside=True)
    await req.run([*cmd, f"--work-tree={into.absolute()}", "checkout-index", "-a", "-f"], cwd=g, env=env,
                  outside=True)
    when = int((await req.run([*cmd, "show", "-s", "--format=%ct", commit], cwd=g, text=True,
                              outside=True)).stdout)
    listed = (await req.run([*cmd, "ls-tree", "-r", "-z", commit], cwd=g, outside=True)).stdout
    await makerfs.blocking(dated, into, listed, when)


class Code(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, project: MountPath, student: MountPath,
                 commit: MountPath, override: MountPath | None = None, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.project = course, project
        self.student, self.commit, self.override = student, commit, override

    def label(self) -> str:
        override = self.override.name[:7] if self.override else ""
        return f"code {self.course.name}_{self.project.name}/{self.student.name}/{self.commit.name[:7]}/{override}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def list(self) -> makerfs.Names:
        return ["code/"]

    async def produce(self, name: str) -> None:
        if name != "code":
            return
        # (produce is asked of an instance: its override is set)
        assert self.override is not None
        student, commit, override = self.student.name, self.commit.name, self.override.name
        self.req.say(f"preparing {student} at {commit[:10]}")
        out = self.req.out("code")
        out.mkdir()
        g = self.project / "submissions" / student / "git"
        await checkout(self.req, g, commit, out)
        if override != "none":
            await checkout(self.req, self.project / "override.git", override, out)
        tests = set((await self.req.read_text(self.project / "test_extensions")).split())
        for f in out.iterdir():
            if "." in f.name and f.name.rsplit(".", 1)[1] in tests:
                if f.is_dir() and not f.is_symlink():
                    shutil.rmtree(f)
                else:
                    f.unlink()
        when = (await git_text(self.req, g, "log", "-1", "--format=%cI", commit)).strip()
        # (as the grader writes it: an offset, never Z)
        if when.endswith("Z"):
            when = when[:-1] + "+00:00"
        (out / "prepared_commit").write_text(f"{commit}\n{when}\n")
