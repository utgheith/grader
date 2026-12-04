# grader/server/: what the git server has, asked as little as can be: two
# ssh calls per refresh of .clock/git, and no read of a repository that
# isn't there (gitolite makes a missing repo that its reader may create,
# and the grader's user may create every course's: so nothing here reads a
# repository info doesn't list).
#
#   info      the repositories you can access, a name per line (gitolite's
#             `info`, less its greeting and its wild repos' patterns)
#   history   `repo sha` per line, each repository's default branch as of
#             its last push (the server's `history`); empty if it fails or
#             lists nothing (it lists nothing to those who can't read the
#             grader repo)
#
# (repos/, beside, has a directory per repository in info.)
#
# ../base is the server's URL. If it's ssh://, the server is asked;
# otherwise (the stand-in), its info and history are files in it.
import re

import makerfs
from makerfs import fail

# what gitolite takes as a repo's name
REPO_NAME = re.compile(r"^@?[0-9a-zA-Z][-0-9a-zA-Z._@/+]*$")


async def url(req: makerfs.Request) -> str:
    """the server's URL: the first line of ../base"""
    return (await req.read_text("../base")).split("\n", 1)[0].strip()


async def ask(req: makerfs.Request, cmd: str) -> tuple[bytes | None, str]:
    """the server's command `cmd`: its output, or None if it didn't run;
    and if it didn't, why, in a line (ssh's last: "Host key verification
    failed", say), for the failure to say what to see to"""
    u = await url(req)
    if u.startswith("ssh://"):
        addr = u.removeprefix("ssh://").split("/", 1)[0]
        port = "22"
        if ":" in addr:
            addr, port = addr.rsplit(":", 1)
        async with req.turn(makerfs.limit("ssh", 8)):
            r = await req.run(["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=20", "-o", "LogLevel=ERROR",
                                   "-p", port, addr, cmd], cwd=req.scratch(), check=False, say=True)
        lines = r.stderr.decode(errors="replace").splitlines()
        for line in lines:
            req.say(line)
        if r.returncode == 0:
            return r.stdout, ""
        last = next((x.strip() for x in reversed(lines) if x.strip()), f"exit {r.returncode}")
        return None, f"ssh -p {port} {addr} {cmd}: {last}"
    if u.startswith("file://"):
        req.say(f"asking the server (a stand-in, in the mount): {cmd}")
        # (the stand-in, in the mount: read from outside, as a remote is)
        try:
            return await req.read_bytes(f"{u.removeprefix('file://')}/{cmd}", outside=True), ""
        except OSError as e:
            return None, f"the stand-in's {cmd}: {e.strerror or e}"
    fail(f"a URL I can't ask: {u}")


def fields(out: bytes) -> list[list[str]]:
    """the lines of `out`, each as its whitespace-separated fields (blank
    lines left out)"""
    return [f for f in (line.split() for line in out.decode(errors="replace").splitlines()) if f]


def sorted_lines(lines: list[str]) -> str:
    """`lines`, sorted (bytewise, as LC_ALL=C sort), one per line"""
    return "".join(f"{line}\n" for line in sorted(lines, key=lambda s: s.encode()))


class Server(makerfs.Maker):
    def label(self) -> str:
        return "server"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def list(self) -> makerfs.Names:
        return ["info", "history"]

    async def produce(self, name: str) -> None:
        match name:
            case "info":
                await self.req.clock("git")
                out, why = await ask(self.req, "info")
                if out is None:
                    fail(f"the server's info failed: {why}")
                # (a line's last field, if it's a repo's name; info also
                # lists wild repos' patterns, e.g. cs[0-9].*, which aren't)
                names = []
                for f in fields(out):
                    if f[0] != "hello" and REPO_NAME.match(f[-1]) and f[-1] not in names:
                        names.append(f[-1])
                # (a server that answers lists courses_config at least)
                if not names:
                    fail("the server's info lists no repositories")
                self.req.out("info").write_text(sorted_lines(names))
            case "history":
                await self.req.clock("git")
                out, why = await ask(self.req, "history")
                if out is None:
                    self.req.say(f"the server's history failed ({why}): asking every repository")
                    self.req.out("history").write_text("")
                    return
                self.req.out("history").write_text(sorted_lines([f"{f[0]} {f[1]}" for f in fields(out) if len(f) == 2]))
