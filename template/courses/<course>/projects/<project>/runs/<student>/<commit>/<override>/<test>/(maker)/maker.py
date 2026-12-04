# .../<override>/<test>/: one test, $test (a student's by their alias),
# at each version of its files there's been a run of, in <hash>/. Made
# with mkdir: nothing's made here.
import makerfs


class Test(makerfs.Maker):
    @classmethod
    def version(cls) -> int:
        # (raised when what it makes changes: see makerfs.Maker.version)
        return 1
