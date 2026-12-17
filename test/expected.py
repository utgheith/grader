# expected.py TREE OUT: what's to come of every run wanted in TREE, by its
# name, pickled in OUT (see world.py): under makerfs. Each test is run by
# hand, as anyone would with a copy of prepared/STUDENT.
import json
import pickle
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

from milestone import Milestone

tree = Path(sys.argv[1])
made: dict[str, dict[str, bytes]] = {}
for project in sorted((tree / "courses").glob("[!<]*/projects/[!<]*")):
    # (listed first: a glob alone might not find what isn't made yet)
    for name in sorted(n.name for n in (project / "milestones").iterdir() if n.name[0] not in "(<"):
        d = project / "milestones" / name
        m = Milestone(f"{project.parts[-3]}/{project.name}/{name}", json.loads((d / "wanted").read_text()))
        for student in m.wanted["students"]:
            for test in m.wanted["tests"]:
                if m.run(student, test, 0) in made:
                    continue
                with tempfile.TemporaryDirectory() as tmp:
                    work = Path(tmp, "work")
                    shutil.copytree(d / "prepared" / student, work, symlinks=True)
                    subprocess.run(["make", "-k", "-s", f"{test}.test"], cwd=work, check=True, capture_output=True)
                    left = {
                        f: (work / f).read_bytes() for e in ("out", "result") if (work / (f := f"{test}.{e}")).exists()
                    }
                    run = {**left, "outcome": left[f"{test}.result"].split()[0]}
                for i in range(m.most):
                    made[m.run(student, test, i)] = run
with open(sys.argv[2], "wb") as out:
    pickle.dump(made, out)
