# grader/courses/<course>/projects/<project>/milestones/<milestone>/: one
# milestone, $milestone.
#
#   names           (in milestones/) the project's milestones, in its
#                   config.json, and live
#
#   milestone.json  its settings, as the grader reads them
#   deadline        when it's due: a submission is graded at its last
#                   commit on master by then (plus the student's extension)
#   weight          what its tests count for
#   test_names      its tests, one per line (live's: every milestone's)
#   tests/          their files, as the Makefile runs them: TEST.EXT for
#                   each of the project's test_extensions (links followed).
#                   The override repository's tests, and the students'
#                   own, each as its alias (see all_tests). Each student's
#                   prepared/ has a copy.
#   extensions      a line per student with one: their CSID, and the days
#   test_ids        a line per test in tests/: its name, and its files' git
#                   object ids (12 digits each, x after an executable's,
#                   joined by -, in test_extensions order): its version,
#                   where its runs are among the project's (see its runs/),
#                   which each runs/<student>/latest/TEST links to
#
# Below, in their own directories: prepared/, a directory per student with
# something to grade for it, and runs/<student>/latest/, a link per test to
# its runs among the project's, on the code it grades.
#
# The settings are a project's "milestones" (in deadline order, the last
# the final deliverable), or, in the format before milestones, its two
# phases as two of them: phase1, due at test_cutoff, and phase2, at
# code_cutoff. Each milestone.json is its own product, so a change to one
# milestone leaves what reads the others' as it is.
#
# And live, the milestone for the work pushed after the final one, which
# has no settings of its own (its tests and weight are every milestone's,
# its deadline the final one's): its milestone.json is just its name, and
# its tests every milestone's. No milestone in courses.json may be called
# live: that's a failure.
import asyncio
import json
import uuid
from datetime import datetime
from pathlib import Path

import makerfs
from makerfs import Json, MountPath, checked, entry, fail

# a milestone's settings, as config.json has them
type Settings = dict[str, Json]
# a test: the name its files have, the repository they're in, the commit
type Where = tuple[str, MountPath, str]


async def milestones(req: makerfs.Request, project: MountPath) -> list[Settings]:
    """the milestones in `project`'s config.json"""
    c = await req.read_json(project / "config.json", dict[str, Json])
    ms: list[Settings]
    if "milestones" in c:
        ms = checked(c["milestones"], list[dict[str, Json]], "config.json's milestones")
    else:
        ext = checked(c.get("extensions") or {}, dict[str, Json], "config.json's extensions")
        ms = [{"name": f"phase{i}", "deadline": c.get(cutoff), "tests": c.get(f"phase{i}_tests"),
               "weight": c.get(f"phase{i}_weight"), "extensions": ext.get(f"phase{i}")}
              for i, cutoff in ((1, "test_cutoff"), (2, "code_cutoff"))]
    for m in ms:
        if m.get("extensions") in (None, False):
            m["extensions"] = {}
    if any(m.get("name") == "live" for m in ms):
        fail("a milestone is called live")
    return ms


def text(v: object) -> str:
    """`v` as a line, as jq -r writes it: a string as itself, else JSON"""
    return (v if isinstance(v, str) else json.dumps(v)) + "\n"


async def settings(req: makerfs.Request) -> Settings:
    return await req.read_json("milestone.json", dict[str, Json])


async def git(req: makerfs.Request, g: MountPath, *args: str) -> bytes:
    """git's output, in repository `g` (in the store: a product, read once)"""
    # (at most 16 at once, across every maker: a gather over every student
    # would start hundreds)
    r = await req.run(["git", "-c", "safe.directory=*", "--git-dir=.", *args], cwd=g,
                      limit=makerfs.limit("git", 16))
    return r.stdout


async def lookup(req: makerfs.Request, g: MountPath, commit: str, path: str, hops: int = 40) -> tuple[str, str, str, str] | None:
    """`path` at `commit`, links in the tree followed: (its mode, its kind,
    its path, its object id); None if it's not there"""
    out = (await git(req, g, "ls-tree", commit, "--", path)).decode().split()
    if not out or hops == 0:
        return None
    mode, kind, sha = out[0], out[1], out[2]
    if mode != "120000":
        return mode, kind, path, sha
    target = (await git(req, g, "cat-file", "blob", sha)).decode()
    if target.startswith("/"):
        return None
    parts = path.split("/")[:-1]
    for s in target.split("/"):
        if s in ("", "."):
            continue
        if s == "..":
            if not parts:
                return None
            parts.pop()
        else:
            parts.append(s)
    return await lookup(req, g, commit, "/".join(parts), hops - 1)


async def checkout(req: makerfs.Request, g: MountPath, rev: str, into: Path) -> None:
    """`rev`'s files (a tree's), written into `into` as git checks them
    out, in a scratch index (the repository's own untouched): nothing
    passes through this process (an archive would, all of it). They're
    dated when they're written, as git archive dated a tree's"""
    env = {"GIT_INDEX_FILE": str(req.scratch() / f"index-{uuid.uuid4().hex}")}
    cmd = ["git", "-c", "safe.directory=*", "--git-dir=."]
    await req.run([*cmd, "read-tree", rev], cwd=g, env=env, limit=makerfs.limit("git", 16))
    await req.run([*cmd, f"--work-tree={into.absolute()}", "checkout-index", "-a", "-f"], cwd=g, env=env,
                  limit=makerfs.limit("git", 16))


async def put(req: makerfs.Request, g: MountPath, commit: str, path: str, dest: Path) -> None:
    """`path` at `commit` (a file, or a directory: a "dir" extension), as
    `dest`"""
    found = await lookup(req, g, commit, path)
    if not found:
        fail(f"{path} isn't at {commit}")
    mode, kind, at, _ = found
    if kind == "blob":
        dest.write_bytes(await git(req, g, "cat-file", "blob", f"{commit}:{at}"))
        dest.chmod(0o755 if mode == "100755" else 0o644)
    else:
        dest.mkdir()
        await checkout(req, g, f"{commit}:{at}", dest)


async def deadline(req: makerfs.Request, project: MountPath, milestone: str) -> float:
    """the milestone's deadline, as a time (live's: the final one's), with no
    extension: those are for code, not tests"""
    if milestone == "live":
        d = (await milestones(req, project))[-1]["deadline"]
    else:
        d = (await settings(req))["deadline"]
    return datetime.strptime(checked(d, str, "a deadline"), "%Y:%m:%d:%H:%M:%S").timestamp()


async def all_tests(req: makerfs.Request, project: MountPath, milestone: str, exts: list[str]) -> dict[str, Where]:
    """every test, by the name it runs as: (the name its files have, the
    repository they're in, the commit). The override repository's, named
    by their files (one for every test extension), and each student's with
    a submission: their CSID.EXT files, at the last commit on master, along
    first parents, made by the deadline, if they're all there, run as
    their alias. An override test wins over a student's."""
    found: dict[str, Where] = {}
    aliases = await req.read_json(project / "aliases.json", dict[str, int])
    by = await deadline(req, project, milestone)

    async def student(csid: str) -> tuple[str, Where] | None:
        g = project / "submissions" / csid / "git"
        head = (await req.read_text(project / "submissions" / csid / "head")).strip()
        if csid not in aliases or not head:
            return None
        for line in (await git(req, g, "log", "--first-parent", "--format=%H %ct", head)).decode().splitlines():
            sha, at = line.split()
            if int(at) <= by:
                if all([await lookup(req, g, sha, f"{csid}.{e}") for e in exts]):
                    return f"{aliases[csid]:03d}", (csid, g, sha)
                return None
        return None

    commits = await req.read_text(project / "milestones/live/prepared/commits")
    csids = sorted(line.split()[0] for line in commits.splitlines())
    for got in await asyncio.gather(*map(student, csids)):
        if got:
            found[got[0]] = got[1]
    head = (await req.read_text(project / "override.head")).strip()
    if head:
        ov = project / "override.git"
        names: dict[str, set[str]] = {}
        for n in (await git(req, ov, "ls-tree", "--name-only", head)).decode().splitlines():
            if not n.startswith(".") and "." in n:
                base, ext = n.rsplit(".", 1)
                names.setdefault(base, set()).add(ext)
        for base, have in names.items():
            if set(exts) <= have:
                found[base] = (base, ov, head)
    return found


class Milestone(makerfs.Directory):
    course: MountPath
    project: MountPath
    # (not given when names() is asked, of milestones/)
    milestone: MountPath | None = None

    def label(self) -> str:
        return f"milestone {self.course.name}_{self.project.name}" + (f"/{self.milestone.name}" if self.milestone else "")

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def names(self) -> makerfs.Names:
        return [str(m["name"]) for m in await milestones(self.req, self.project)] + ["live"]

    async def list(self) -> makerfs.Names:
        # (live has no settings of its own)
        names = await super().list()
        if self.milestone is not None and self.milestone.name == "live":
            names = [n for n in names if n not in ("deadline", "weight", "extensions")]
        return names

    def name(self) -> str:
        # (an entry is asked of an instance: its milestone is set)
        assert self.milestone is not None
        return self.milestone.name

    @entry("milestone.json")
    async def milestone_json(self) -> str:
        ms = await milestones(self.req, self.project)
        m = {"name": "live"} if self.name() == "live" else next(m for m in ms if m["name"] == self.name())
        return json.dumps(m, indent=2, sort_keys=True, ensure_ascii=False) + "\n"

    @entry
    async def test_names(self) -> str:
        if self.name() == "live":
            ms = await milestones(self.req, self.project)
            tests = list(dict.fromkeys(t for m in ms for t in checked(m["tests"] or [], list[Json], "a milestone's tests")))
        else:
            tests = checked((await settings(self.req))["tests"], list[Json], "its tests")
        return "".join(map(text, tests))

    @entry
    async def tests(self) -> Path:
        out = self.at("tests")
        out.mkdir()
        exts = (await self.req.read_text(self.project / "test_extensions")).split()
        wanted = set((await self.req.read_text("test_names")).splitlines())
        for test, (inside, g, commit) in sorted((await all_tests(self.req, self.project, self.name(), exts)).items()):
            # (named in test_names by either name, as the grader's)
            if test in wanted or inside in wanted:
                for ext in exts:
                    await put(self.req, g, commit, f"{inside}.{ext}", out / f"{test}.{ext}")
        return out

    @entry
    async def test_ids(self) -> str:
        exts = (await self.req.read_text(self.project / "test_extensions")).split()
        wanted = set((await self.req.read_text("test_names")).splitlines())

        async def ids(test: str, inside: str, g: MountPath, commit: str) -> str | None:
            if test not in wanted and inside not in wanted:
                return None
            got = []
            for ext in exts:
                found = await lookup(self.req, g, commit, f"{inside}.{ext}")
                if found is None:
                    fail(f"{inside}.{ext} isn't at {commit}")
                mode, kind, at, oid = found
                got.append(oid[:12] + ("x" if mode == "100755" else ""))
            return f"{test} {'-'.join(got)}\n"

        tests = sorted((await all_tests(self.req, self.project, self.name(), exts)).items())
        lines = await asyncio.gather(*(ids(t, *where) for t, where in tests))
        return "".join(line for line in lines if line)

    @entry
    async def deadline(self) -> str:
        return text((await settings(self.req))["deadline"])

    @entry
    async def weight(self) -> str:
        return text((await settings(self.req))["weight"])

    @entry
    async def extensions(self) -> str:
        extensions = checked((await settings(self.req))["extensions"], dict[str, Json], "its extensions")
        return "".join(f"{k} {text(v)}" for k, v in extensions.items())
