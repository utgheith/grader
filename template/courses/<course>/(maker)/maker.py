# grader/courses/<course>/: one course, $course.
#
#   names            (in courses/) the active courses in ../courses.json
#
#   config.json      its entry in courses.json
#   enrollment.json  its students, from the dropbox (grader/dropbox_path):
#                    each <csid>.pub in the course's directory there, as
#                    {csid: key}, as of the last refresh of .clock/dropbox.
#                    A key must be owned by its student, or by whoever runs
#                    this (who copied it in).
#
# Below, in their own directories: students/, and projects/<project>/.
import json
import os
import pwd
import stat
from pathlib import Path

import makerfs
from makerfs import MountPath, fail


def write_json(req: makerfs.Request, name: str, value: object) -> None:
    """`value` as JSON, its keys sorted: the same value, the same bytes"""
    req.out(name).write_text(json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False) + "\n")


def user(uid: int) -> str:
    try:
        return pwd.getpwuid(uid).pw_name
    except KeyError:
        return str(uid)


class Course(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath | None = None, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course = course

    def label(self) -> str:
        return f"course {self.course.name if self.course else '*'}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def names(self) -> makerfs.Names:
        courses = await self.req.read_json("../courses.json")
        return [name for name, c in courses.items() if c.get("active") not in (None, False)]

    async def list(self) -> makerfs.Names:
        return ["config.json", "enrollment.json"]

    async def produce(self, name: str) -> None:
        # (produce is asked of an instance: its course is set)
        assert self.course is not None
        course = self.course.name
        match name:
            case "config.json":
                write_json(self.req, "config.json", (await self.req.read_json("../../courses.json")).get(course))
            case "enrollment.json":
                await self.req.clock("dropbox")
                # (the dropbox is on this machine, outside the mount)
                d = Path((await self.req.read_text("../../dropbox_path")).strip(), course)
                if not d.is_dir():
                    fail(f"no dropbox directory for {course} ({d})")
                keeper = user(os.geteuid())
                keys = {}
                for f in sorted(d.glob("*.pub")):
                    st = f.lstat()
                    if not stat.S_ISREG(st.st_mode):
                        continue
                    owner = user(st.st_uid)
                    if owner not in (f.stem, keeper):
                        fail(f"{f}: owned by {owner}, not {f.stem} (or {keeper})")
                    keys[f.stem] = f.read_text().strip()
                write_json(self.req, "enrollment.json", keys)
