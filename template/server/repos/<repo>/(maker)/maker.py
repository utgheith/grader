# grader/server/repos/<repo>/: one repository on the server, $repo.
#
#   names  (in repos/) every repository the server's info lists (but not
#          those with a / in their name). One info doesn't list has no
#          directory here: whatever looks for one finds none, and never
#          reads the server for it (reading it would make it).
#
#   state  what the server's history says of it: its default branch's
#          commit; or `unlisted`, if the history doesn't list it (it hasn't
#          been pushed to since the server started keeping history, so it
#          hasn't changed); or `unknown`, if there's no history
#   head   its master's commit (empty if it has none): the history's, with
#          no call to the server. Only if it's not there, `git ls-remote`:
#          once for an unlisted repository (it hasn't changed since), and
#          on every refresh of .clock/git if there's no history.
import makerfs
from makerfs import MountPath

GIT_ENV = {"GIT_SSH_COMMAND": "ssh -o BatchMode=yes -o ConnectTimeout=20 -o LogLevel=ERROR",
           "GIT_TERMINAL_PROMPT": "0"}


class Repo(makerfs.Maker):
    def __init__(self, req: makerfs.Request, repo: MountPath | None = None, **_: MountPath | None) -> None:
        super().__init__(req)
        self.repo = repo

    def label(self) -> str:
        return f"repo {self.repo.name if self.repo else '*'}"

    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1

    async def names(self) -> makerfs.Names:
        return [n for n in (await self.req.read_text("../info")).splitlines() if n and "/" not in n]

    async def list(self) -> makerfs.Names:
        return ["state", "head"]

    async def produce(self, name: str) -> None:
        # (produce is asked of an instance: its repo is set)
        assert self.repo is not None
        repo = self.repo.name
        match name:
            case "state":
                history = await self.req.read_text("../../history")
                state = "unknown"
                if history:
                    state = next((f[1] for f in map(str.split, history.splitlines()) if len(f) > 1 and f[0] == repo),
                                 "unlisted")
                self.req.out("state").write_text(state + "\n")
            case "head":
                state = (await self.req.read_text("state")).strip()
                if state in ("unlisted", "unknown"):
                    if state == "unknown":
                        await self.req.clock("git")
                    makerfs.note(f"repo {repo} ls-remote")
                    url = (await self.req.read_text("../../../base")).strip() + "/" + repo
                    async with self.req.turn(makerfs.limit("ssh", 8)):
                        r = await self.req.run(["git", "ls-remote", url, "refs/heads/master"], cwd=self.req.scratch(),
                                              env=GIT_ENV, text=True, say=True)
                    self.req.out("head").write_text("".join(line.split("\t")[0] + "\n" for line in r.stdout.splitlines()))
                else:
                    self.req.out("head").write_text(state + "\n")
