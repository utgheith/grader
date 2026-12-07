# grader/courses/<course>/projects/<project>/milestones/<milestone>/deadlines/:
# a file per enrolled student, named by their CSID, holding their deadline
# for the milestone, as a time (seconds since the epoch): the milestone's
# (as the grader writes it, yyyy:MM:dd:HH:mm:ss, in this machine's time
# zone), plus their extension, in whole days. live has none (it grades
# master itself).
#
# Each is its own product, read instead of ../milestone.json by what needs
# only one student's (prepared/<student>): an extension for one student, or
# one more enrolled, changes milestone.json, or enrollment.json, but only
# that student's deadline, so the others' prepared/ are left as they are.
from datetime import datetime, timedelta

import makerfs
from makerfs import Json, MountPath, checked, fail


class Deadlines(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, milestone: MountPath, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.milestone = course, milestone

    def label(self) -> str:
        return f"deadlines {self.milestone.parent.parent.name}/{self.milestone.name}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def list(self) -> makerfs.Names:
        if self.milestone.name == "live":
            return []
        return sorted(await self.req.read_json(self.course / "enrollment.json", dict[str, str]))

    async def produce(self, csid: str) -> None:
        milestone = await self.req.read_json(self.milestone / "milestone.json", dict[str, Json])
        d = milestone["deadline"]
        try:
            at = datetime.strptime(checked(d, str), "%Y:%m:%d:%H:%M:%S")
        except (makerfs.Failed, ValueError):
            fail(f"a deadline isn't yyyy:MM:dd:HH:mm:ss: {d}")
        extensions = checked(milestone.get("extensions") or {}, dict[str, Json], "its extensions")
        days = checked(extensions.get(csid, 0), float, f"{csid}'s extension")
        # (days on the calendar: the same time of day, across a change of
        # daylight saving time too)
        self.req.out(csid).write_text(f"{int((at + timedelta(days=days)).timestamp())}\n")
