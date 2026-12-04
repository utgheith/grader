# Stands in for the grader's git server: a git repository per directory
# in (maker)/data, laid out as the server's are (courses_config, and
# <course>_<project>, <course>_<project>_<csid> for a student's work,
# <course>_<project>__override), with one commit on master holding its
# files. Or, if it holds directories named @<date> (as git takes dates),
# one commit per such directory, in their order, each holding its files
# and made at its date: a history, for what reads commits' dates.
# Commits are reproducible (fixed author and dates): the same files always
# make the same commit.
#
# Beside them, what the grader asks the server (see grader/server): info,
# its repositories, as gitolite lists them, and history, `repo sha` per
# repository but those named in (maker)/unlisted (as the server's, which
# leaves out those not pushed to since it started keeping it).
#
# Pushing, here, is editing (maker)/data through the mount. Whoever reads
# these repositories with git reads them from outside any view, so the
# read isn't recorded: as with a real remote, only a clock tells the
# grader. grader/registry points here (remotes/courses_config); point it
# at a real server's courses_config instead to use that.
#
# ((maker)/data is the maker's own: its every file is read by every
# production, so it's read here from where it is, in the tree.)
import os
import shutil
from pathlib import Path

import makerfs

ID = {"GIT_AUTHOR_NAME": "remotes", "GIT_AUTHOR_EMAIL": "remotes@example.invalid",
      "GIT_COMMITTER_NAME": "remotes", "GIT_COMMITTER_EMAIL": "remotes@example.invalid"}


async def git(req: makerfs.Request, *args: str | os.PathLike[str], env: dict[str, str] | None = None) -> str:
    s = req.scratch()
    r = await req.run(["git", *args], cwd=s, text=True, env={**ID, "GIT_INDEX_FILE": str(s / "index"), **(env or {})})
    return r.stdout.strip()


async def data(req: makerfs.Request) -> Path:
    return await req.path("(maker)/data")


async def build(req: makerfs.Request, name: str, repo: Path) -> None:
    """repository `name`, made into `repo`"""
    req.say(f"building {name}")
    src = await data(req) / name
    s = req.scratch()
    await git(req, "-c", "init.defaultBranch=master", "init", "-q", "--bare", "--template=", repo)
    files = s / "files"
    snaps = sorted(d for d in os.listdir(src) if d.startswith("@"))
    for d, date in [(src / n, n[1:]) for n in snaps] or [(src, "2026-01-01T00:00:00Z")]:
        # a commit of directory `d`'s files, at `date`
        shutil.rmtree(files, ignore_errors=True)
        shutil.copytree(d, files, symlinks=True)
        # (an index of its own, each: one kept from the last snapshot can
        # have a file the same size, time and inode as this one's (copytree
        # keeps times, and an inode rmtree freed is used again), which git
        # then takes as unchanged, and commits as it was, on a fast enough
        # machine: a commit that isn't the same every time)
        (s / "index").unlink(missing_ok=True)
        at = {"GIT_AUTHOR_DATE": date, "GIT_COMMITTER_DATE": date}
        where = (f"--git-dir={repo}", f"--work-tree={files}")
        await git(req, *where, "add", "-A", env=at)
        await git(req, "-c", "commit.gpgsign=false", *where, "commit", "-q", "-m", f"{date} {name}", env=at)


class Remotes(makerfs.Maker):
    def label(self) -> str:
        return "remotes"

    async def list(self) -> makerfs.Names:
        return [f"{r}/" for r in sorted(os.listdir(await data(self.req)))] + ["info", "history"]

    async def produce(self, name: str) -> None:
        repos = sorted(os.listdir(await data(self.req)))
        match name:
            case "info":
                lines = ["hello you, this is the stand-in", "", " R W C\t[a-z]*[0-9].*"]
                lines += [f" R W  \t{r}" for r in repos]
                self.req.out("info").write_text("".join(f"{line}\n" for line in lines))
            case "history":
                unlisted = "(maker)/unlisted"
                skip = set((await self.req.read_text(unlisted)).split()) if await self.req.exists(unlisted) else set()
                out = []
                for r in repos:
                    if r in skip:
                        continue
                    h = self.req.scratch() / "h"
                    shutil.rmtree(h, ignore_errors=True)
                    await build(self.req, r, h)
                    out.append(f"{r} {await git(self.req, f'--git-dir={h}', 'rev-parse', 'HEAD')}\n")
                self.req.out("history").write_text("".join(out))
            case _ if name in repos:
                await build(self.req, name, self.req.out(name))
