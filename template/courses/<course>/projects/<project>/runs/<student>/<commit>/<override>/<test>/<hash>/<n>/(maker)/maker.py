# .../<test>/<hash>/<n>/: run $n of test $test (at $hash) on the code in
# <override>/code/. Its inputs are fixed by the directories above, so once
# made it stays: running a test again is another <n>.
#
#   result/   what the test left: TEST.ok, .out, .err, .result, .time, and
#             make's own output, TEST.stdout (if it didn't pass) and
#             TEST.stderr, the first 10K of each; and outcome
#   outcome   pass, fail, timeout or unknown, and how long it took (s)
#
# A test runs as the grader runs it: in a copy of the code, less what's
# named like the test (a student's own TEST.result, say), with the test's
# files (../files/) added; then `make -k TEST.test`, in the project's
# docker image if it names a docker_file (the project's docker_file, looked for in
# grader/docker/, and named, like the grader's images, grader:<its md5>, so
# the two share them). The outcome is TEST.result's first line (pass,
# fail), unless TEST.time's is timeout. (The copy is the test's own, made
# fresh: there's nothing for a `make clean` to remove.)
#
# Every test builds the code, in its own copy, so ccache is what makes
# that cheap: its compilers (/usr/lib/ccache, if it's there) come first on
# the PATH make runs with, so a Makefile's gcc and g++ are ccache's; and,
# told the copy is where paths start (CCACHE_BASEDIR), and not
# to tell copies apart by their directory (CCACHE_NOHASHDIR), every test's
# compiles of the same code are the same to it, found without running the
# preprocessor, as they were when the grader ran every test in one
# directory.
#
# A test runs on as many hardware threads as the project's `cores` (default
# 1), held for it and pinned (see cpus.py): every test on this machine
# shares them. Its containers go in the cgroup named in grader/cgroup_parent,
# if there is one (where the grader's threads are its partition's: see
# DESIGN.md).
#
# It describes itself, for mtop: run COURSE::PROJECT::MILESTONE::CSID::TEST,
# and, if the test is a student's, whose, and then #N, the run's number:
# run os101::p1::phase1&phase2::alice::007(bob)#0. The milestones are those this run is for: their
# test_ids have the test, at this hash, and they grade this commit of the student's (their
# prepared/CSID/prepared_commit), joined by &; live only if no other is. So if bob's phase1 and phase2
# grade different commits, each run names its own one. All of that is read from outside (unrecorded):
# it's only for whoever watches, and a run, once made, stays.
import hashlib
import os
import shutil
import tempfile
import time
from pathlib import Path

import makerfs
from makerfs import MountPath

from . import cpus

KEPT = ("ok", "out", "err", "result", "time")
# ccache's compilers: gcc, g++, cc, ... (see above)
CCACHE = "/usr/lib/ccache"
MAX_STD = 10 * 1024


def base_name(name: str) -> str:
    """a file's name less its extension (after the last dot)"""
    return name.rsplit(".", 1)[0] if "." in name else name


async def image(req: makerfs.Request, grader: MountPath, docker_file: str) -> str:
    """the image built from grader/docker/`docker_file`, built if need be"""
    text = await req.read_bytes(grader / "docker" / docker_file)
    name = f"grader:{hashlib.md5(text).hexdigest()}"
    have = await req.run(["docker", "images", "-q", name], cwd=req.scratch(), text=True)
    if not have.stdout.strip():
        req.say(f"building docker image {name} from {docker_file}")
        # (from a copy: the docker daemon can't read the mount)
        with tempfile.TemporaryDirectory(dir=req.scratch()) as d:
            (Path(d) / "Dockerfile").write_bytes(text)
            built = await req.run(["docker", "build", "-t", name, "-f", "Dockerfile", "."], cwd=d, text=True,
                                  say=True)
            for line in built.stdout.splitlines():
                req.say(line)
    return name


def writable(top: Path) -> None:
    """`top`, and all below it, the owner's to write: the copy is the test's
    to write in, as the grader's is (products are read-only, and copying
    keeps that)"""
    for f in [top, *(Path(d, n) for d, dirs, files in os.walk(top) for n in dirs + files)]:
        if not f.is_symlink():
            f.chmod(f.stat().st_mode | 0o200)


def copy(f: Path, to: Path) -> None:
    if f.is_dir() and not f.is_symlink():
        shutil.copytree(f, to, symlinks=True)
    else:
        shutil.copy2(f, to, follow_symlinks=False)


def prepare(code: Path, files: Path, work: Path, test: str) -> None:
    """the test's copy of the code: less what's named like the test, with its
    files added, all the test's to write"""
    work.mkdir()
    for f in code.iterdir():
        if base_name(f.name) != test:
            copy(f, work / f.name)
    for f in files.iterdir():
        copy(f, work / f.name)
    writable(work)


async def description(req: makerfs.Request, project: MountPath, csid: str, commit: str, test: str,
                      hash: str, n: str) -> str:
    """run os101::p1::phase1&phase2::alice::007(bob)#0 (see above): a
    milestone not found is ?"""
    try:
        aliases: dict[str, int] = await req.read_json(project / "aliases.json", outside=True)
    except (OSError, ValueError, makerfs.Failed):
        aliases = {}
    whose = next((c for c, alias in aliases.items() if test == f"{alias:03d}"), None)
    graded = []
    try:
        ms = await req.listdir(project / "milestones", outside=True)
    except (OSError, makerfs.Failed):
        ms = []
    # (not the template, nor the maker)
    for m in (m for m in ms if not m.startswith(("<", "("))):
        try:
            ids = (await req.read_text(project / "milestones" / m / "test_ids", outside=True)).splitlines()
        except (OSError, makerfs.Failed):
            continue
        if f"{test} {hash}" not in ids:
            continue
        # (and grades this commit of the student's: another milestone's
        # deadline may pick another, whose runs are others)
        try:
            at = (await req.read_text(project / "milestones" / m / "prepared" / csid / "prepared_commit",
                                      outside=True)).split()
        except (OSError, makerfs.Failed):
            continue
        if at and at[0] == commit:
            graded.append(m)
    # (live has every milestone's tests: only if none other has it)
    named = "&".join([m for m in graded if m != "live"] or graded) or "?"
    owner = f"({whose})" if whose else ""
    return f"run {project.parent.parent.name}::{project.name}::{named}::{csid}::{test}{owner}#{n}"


class Run(makerfs.Maker):
    def __init__(self, req: makerfs.Request, course: MountPath, project: MountPath, student: MountPath,
                 commit: MountPath, override: MountPath, test: MountPath, hash: MountPath,
                 n: MountPath | None = None, **_: MountPath | None) -> None:
        super().__init__(req)
        self.course, self.project, self.student, self.commit = course, project, student, commit
        # (where the code is, and the test's files)
        self.override, self.hash = override, hash
        self.test, self.n = test, n

    def label(self) -> str:
        n = self.n.name if self.n else ""
        v = f"{self.course.name}_{self.project.name}/{self.student.name}/{self.commit.name[:7]}/{self.test.name}"
        return f"run {v}/{n}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version.
        # 2: runs read the toolchain probe; those before, made without g++,
        # say, run again)
        return 2

    async def list(self) -> makerfs.Names:
        return ["result/", "outcome"]

    async def produce(self, name: str) -> None:
        match name:
            case "result":
                await self.run_test()
            case "outcome":
                self.req.out("outcome").write_bytes(await self.req.read_bytes("result/outcome"))

    async def run_test(self) -> None:
        req = self.req
        student, commit, test = self.student.name, self.commit.name, self.test.name
        # (the grader's directory: above courses/, which the course is in)
        grader = self.course.parent.parent
        # (the project's two settings it uses, not its config.json: that changes
        # with any of them, a milestone's or an extension, and every run
        # would be made again)
        df = (await req.read_text(self.project / "docker_file")).strip() or None
        cores = int((await req.read_text(self.project / "cores")).strip() or 1)
        # (the code and the test's files, from the store: products, each read
        # once, and copied from there)
        work = req.scratch() / "work"
        code, files = await req.path(self.override / "code"), await req.path(self.hash / "files")
        req.describe(await description(req, self.project, student, commit, test, self.hash.name,
                                       self.n.name if self.n else "?"))
        await makerfs.blocking(prepare, code, files, work, test)
        named = await image(req, grader, df) if df else None
        if named is None:
            # (built and run with this machine's tools: what it ran on)
            await req.read_text(grader / "toolchain")
        async with cpus.held(max(1, cores), req.say, req.waiting) as mine:
            pin = cpus.show(mine)
            docker = []
            ccache = {"CCACHE_BASEDIR": str(work), "CCACHE_NOHASHDIR": "1"}
            if os.path.isdir(CCACHE):
                ccache["PATH"] = f"{CCACHE}:{os.environ.get('PATH', '')}"
            if named:
                cgroup = grader / "cgroup_parent"
                parent = (await req.read_text(cgroup)).strip() if await req.exists(cgroup) else ""
                docker = ["docker", "run", "--rm", "-v", f"{work}:/work", "-w", "/work",
                          "-u", f"{os.getuid()}:{os.getgid()}", f"--cpuset-cpus={pin}",
                          "-e", "CCACHE_BASEDIR=/work", "-e", "CCACHE_NOHASHDIR=1",
                          *([f"--cgroup-parent={parent}"] if parent else []), "-t", named]
            req.say(f"running {test} on {student}'s {commit[:10]}, on threads {pin}" + (f", in {named}" if named else ""))
            # (pinned to its threads, as are what it runs)
            pinned = ["taskset", "-c", pin]
            start = time.monotonic()
            # (only the first of what it says kept: a test can write without
            # end, until its timeout, and all of it would be held in the one
            # process that answers every request)
            made = await req.run([*pinned, *docker, "make", "-k", f"{test}.test"], cwd=work, check=False, env=ccache,
                                 keep=MAX_STD, say=True)
            took = time.monotonic() - start

        def first_line(ext: str) -> str | None:
            f = work / f"{test}.{ext}"
            lines = f.read_text(errors="replace").splitlines() if f.is_file() else []
            return lines[0].strip().lower() if lines else None

        result, timing = first_line("result"), first_line("time")
        status = ("timeout" if timing == "timeout" else
                  result if result in ("pass", "fail") else "unknown")
        # (for whoever watches: mtop counts the passes and the rest)
        if status == "pass":
            req.happy()
        else:
            req.sad(f"{test}: {status}")
        out = req.out("result")
        out.mkdir()
        for data, ext in ((None if status == "pass" else made.stdout, "stdout"), (made.stderr, "stderr")):
            if data:
                (out / f"{test}.{ext}").write_bytes(data[:MAX_STD])
        for ext in KEPT:
            f = work / f"{test}.{ext}"
            if f.is_file() and not f.is_symlink():
                shutil.copyfile(f, out / f.name)
        (out / "outcome").write_text(f"{status} {took:.2f}\n")
        req.say(f"{test}: {status} ({took:.2f}s)")
