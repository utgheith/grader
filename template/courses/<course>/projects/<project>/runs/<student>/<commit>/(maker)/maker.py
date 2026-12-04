# .../runs/<student>/<commit>/: the student's code at commit $commit (a
# full commit id), with each override commit's on top, in <override>/.
# Made with mkdir: nothing's made here.
import makerfs


class Commit(makerfs.Maker):
    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1
