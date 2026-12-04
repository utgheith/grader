# grader/courses/<course>/projects/<project>/submissions/<student>/: a
# student's repository for the project, <course>_<project>_<student>,
# branch master.
#
#   names  (in submissions/) every student enrolled in the course
#          (its enrollment.json)
#
#   head   its commit, as of the last refresh of .clock/git (from
#          grader/server); empty if they have no repository, or no master
#   git/   a bare clone with that commit (empty if there's none), which
#          the milestones' prepared/ read: a clone is only made again
#          when the head moves
import makerfs
from makerfs import MountPath

GIT_ENV = {"GIT_SSH_COMMAND": "ssh -o BatchMode=yes -o ConnectTimeout=20", "GIT_TERMINAL_PROMPT": "0"}


class Submission(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, project: MountPath, student: MountPath | None = None,
                 **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.project, self.student = course, project, student

    def label(self) -> str:
        return f"submission {self.student.name if self.student else self.course.name + '_' + self.project.name}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def names(self) -> makerfs.Names:
        return sorted(await self.req.read_json(self.course / "enrollment.json"))

    async def list(self) -> makerfs.Names:
        return ["head", "git/"]

    async def produce(self, name: str) -> None:
        # (produce is asked of an instance: its student is set)
        assert self.student is not None
        # (their repository's name)
        repo = f"{self.course.name}_{self.project.name}_{self.student.name}"
        match name:
            case "head":
                # (from what the server has: see grader/server. No
                # repository is no submission, and isn't asked for: asking
                # would make it.)
                f = f"../../../../../../server/repos/{repo}/head"
                self.req.out("head").write_text(await self.req.read_text(f) if await self.req.exists(f) else "")
            case "git":
                h = (await self.req.read_text("head")).strip()
                if not h:
                    self.req.out("git").mkdir()
                    return
                url = (await self.req.read_text("../../../../../../base")).strip() + "/" + repo
                # (sshd refuses some past 10 connections starting at once:
                # MaxStartups)
                async with self.req.turn(makerfs.limit("ssh", 8)):
                    await self.req.run(["git", "clone", "-q", "--bare", "--single-branch", "--branch", "master", url,
                                       self.req.out("git")], cwd=self.req.scratch(), env=GIT_ENV, say=True)
                await self.req.run(["git", f"--git-dir={self.req.out('git')}", "cat-file", "-e", f"{h}^{{commit}}"],
                                  cwd=self.req.scratch())
