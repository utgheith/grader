# What's wanted of a milestone, as its `wanted` in the tree says (see
# template/.../<milestone>/(maker)/maker.py): what both the list of what's to be
# run and the table of what came of it are worked out from.
from datetime import datetime
from typing import TypedDict


class File(TypedDict):
    ext: str
    mode: str
    oid: str


class Test(TypedDict):
    ids: str
    commit: str
    files: list[File]


class Wanted(TypedDict):
    deadline: str | None
    iterations: dict[str, int]
    image: str
    image_version: int
    cores: int
    exts: list[str]
    override: str
    # (each one's commit)
    students: dict[str, str]
    tests: dict[str, Test]
    # (where in the project each commit is)
    commits: dict[str, str]


class Job(TypedDict):
    """what a runner needs to know to make a run"""

    git: str
    repo: str
    student: str
    code: str
    commit: str
    override: str
    test: str
    files: list[File]
    test_commit: str
    exts: list[str]


class Milestone:
    """`place` is COURSE/PROJECT/MILESTONE"""

    def __init__(self, place: str, wanted: Wanted) -> None:
        self.place, self.wanted = place, wanted
        course, project, self.name = place.split("/")
        self.repo = f"{course}_{project}"
        due = wanted["deadline"]
        self.deadline = datetime.strptime(due, "%Y:%m:%d:%H:%M:%S").timestamp() if due else None
        self.least = wanted["iterations"].get("min")
        self.most = wanted["iterations"].get("max") or 1

    def code(self, student: str) -> str:
        """what's graded of theirs, which milestones may share"""
        return f"{self.repo}/{student}/{self.wanted['students'][student]}-{self.wanted['override']}"

    def codes(self) -> list[str]:
        return [self.code(student) for student in self.wanted["students"]]

    def run(self, student: str, test: str, i: int) -> str:
        """the name of a run: all that decides what comes of it"""
        ids = self.wanted["tests"][test]["ids"]
        return f"{self.code(student)}/{test}-{ids}-{self.wanted['image_version']}-{i}"
