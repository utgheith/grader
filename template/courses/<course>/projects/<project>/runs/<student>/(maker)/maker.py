# .../projects/<project>/runs/<student>/: every run of the project's tests
# on the student's code, $student, kept until someone removes it. Below it,
# each level is named by what it is, so a run, once made, is of fixed
# inputs, and never out of date:
#
#   <commit>/<override>/        the code: the student's commit, with the
#                               override repository's commit on top (none
#                               if there's no override repository)
#     <test>/<hash>/            a test, at the git object ids of its files
#       <n>/                    a run of it on that code: run 0, 1, ...
#
# Every level is a directory people (or a tool) make, with mkdir. A
# milestone's runs/<student>/latest/TEST links to the test's runs on the
# code it grades, at the test's version (<commit>/<override>/TEST/<hash>):
# mkdir -p "$(realpath -m milestones/M/runs/S/latest/TEST)/0" makes what's
# missing. Milestones that grade the same code and tests share their runs.
#
#   names  (in runs/) every student enrolled
import makerfs
from makerfs import MountPath


class Runs(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course = course

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def names(self) -> makerfs.Names:
        return sorted(await self.req.read_json(self.course / "enrollment.json", dict[str, str]))
