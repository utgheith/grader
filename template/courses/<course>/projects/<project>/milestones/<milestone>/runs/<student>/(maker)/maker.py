# .../milestones/<milestone>/runs/<student>/: what the milestone grades of
# the student's, $student.
#
#   names    (in runs/) every student with something to grade for the
#            milestone: those in ../prepared/commits
#
#   latest/  what the milestone grades now: a link per test, TEST, to its
#            runs among the project's, on the code graded, at the test's
#            files' version: ../../../../../runs/<student>/<commit>/
#            <override>/TEST/<hash>. The commit is the one ../prepared/
#            commits says, the override the override repository's head
#            (none if there's none), the hash the milestone's test_ids's.
#            The one thing here that moves: when the student pushes, every
#            link points at other code; when a test's files change, its
#            link points at their new version; and the runs of what they
#            pointed at stay where they are. Run N of a test is
#            latest/TEST/N/, made with mkdir -p by its real path, as a link
#            may point at what isn't made yet (see runner).
from pathlib import Path

import makerfs
from makerfs import MountPath, entry, fail


async def commits(req: makerfs.Request, path: MountPath) -> dict[str, str]:
    return dict(line.split() for line in (await req.read_text(path)).splitlines())


class Runs(makerfs.Directory):
    course: MountPath
    project: MountPath
    milestone: MountPath
    # (not given when names() is asked, of runs/)
    student: MountPath | None = None

    def label(self) -> str:
        student = self.student.name if self.student else "*"
        return f"runs {self.course.name}_{self.project.name}/{self.milestone.name}/{student}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 2

    async def names(self) -> makerfs.Names:
        return sorted(await commits(self.req, self.milestone / "prepared/commits"))

    @entry
    async def latest(self) -> Path:
        # (an entry is asked of an instance: its student is set, and, as
        # names() says, in prepared/commits)
        assert self.student is not None
        student = self.student.name
        commit = (await commits(self.req, self.milestone / "prepared/commits")).get(student)
        if not commit:
            fail(f"{student} isn't in prepared/commits")
        override = (await self.req.read_text(self.project / "override.head")).strip() or "none"
        out = self.at("latest")
        out.mkdir()
        for line in (await self.req.read_text(self.milestone / "test_ids")).splitlines():
            test, hash_ = line.split()
            (out / test).symlink_to(f"../../../../../runs/{student}/{commit}/{override}/{test}/{hash_}")
        return out
