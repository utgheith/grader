# grader/courses/<course>/students/: a file per enrolled student in the
# course's ../enrollment.json, named by their CSID, holding their ssh key.
# Each is its own product: enrolling or dropping one student, or a new key
# for one, leaves the others' as they are, and what reads them.
import makerfs
from makerfs import MountPath


class Students(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course = course

    def label(self) -> str:
        return f"students {self.course.name}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def list(self) -> makerfs.Names:
        return sorted(await self.req.read_json(self.course / "enrollment.json", dict[str, str]))

    async def produce(self, csid: str) -> None:
        enrollment = await self.req.read_json(self.course / "enrollment.json", dict[str, str])
        if csid in enrollment:
            self.req.out(csid).write_text(enrollment[csid] + "\n")
