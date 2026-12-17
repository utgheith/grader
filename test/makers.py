# makers.py: what the template's makers make, and when they make it again, on
# the made-up server and dropbox (see world.py). No test is run here.
import json
import os
import shutil
import subprocess
from datetime import datetime
from pathlib import Path

import tree
from world import World, check, done, edit, same

w = World("an-image")
t = w.top / "tree"
P1, P2 = "courses/os101/projects/p1", "courses/os101/projects/p2"
P0 = "courses/web201/projects/p0"
# (what the last command had made)
made: list[str] = []


def cat(*paths: str) -> str:
    """what's in them"""
    global made
    r = w.under(t, "cat", *paths)
    made = [line.removeprefix("makerfs: make ") for line in r.stderr.splitlines() if line.startswith("makerfs: make ")]
    return r.stdout if r.returncode == 0 else "failed"


def ls(path: str) -> list[str]:
    """what's there, but for makers and templates"""
    global made
    r = w.under(t, "ls", path)
    made = [line for line in r.stderr.splitlines() if line.startswith("makerfs: make ")]
    return [n for n in r.stdout.split("\n") if n and n[0] not in "(<"] if r.returncode == 0 else ["failed"]


def look() -> None:
    """what a scheduler does first"""
    w.ready(t)


def everything() -> list[str]:
    """all that's a run's, read: what was made again"""
    cat(*(f"{p}/milestones/{m}/wanted" for p, ms in MILESTONES.items() for m in ms))
    return made


MILESTONES = {P1: ["live", "phase1", "phase2"], P2: ["live", "checkpoint", "final"], P0: ["live", "final"]}
look()

print("# courses and projects, from git")
same("active courses, from courses.json", ls("courses"), ["os101", "web201"])
same("a course's active projects", ls("courses/os101/projects"), ["p1", "p2"])
same("a project, from its repository", cat(f"{P1}/checkout/spec"), "p1: threads\n")
git = ["git", f"--git-dir={t / P1}/git", "show", "-s", "--format=%ct"]
at = subprocess.run(git, capture_output=True, text=True, check=True).stdout.strip()
same("  dated when it was committed", str(int((t / P1 / "checkout/spec").stat().st_mtime)), at)
cat(f"{P2}/checkout/spec", f"{P0}/checkout/spec")
same("a repository the history doesn't list is asked", (t / f"{P0}/head").read_text()[40:], "\n")
(w.data / "os101_p2/spec").write_text("p2: paging\n")
w.push()
same("a push isn't seen before a look", cat(f"{P2}/checkout/spec"), "p2: virtual memory\n")
look()
same("  and is after one", cat(f"{P2}/checkout/spec"), "p2: paging\n")
same("  the server asked once", [made.count("server/info"), made.count("server/history")], [1, 1])
cat(f"{P1}/checkout/spec", f"{P0}/checkout/spec")
check("  nothing's made again of another project", not [m for m in made if m.startswith("courses/")], made)

print("# enrollment, from the dropbox")
(w.box / "os101/README").write_text("not a key\n")
same("a course's students: the .pub files", ls("courses/os101/students"), ["alice", "bob"])
same("a student's key", cat("courses/os101/students/bob"), "ssh-ed25519 AAAAbob bob@laptop\n")
same("a course with no keys", ls("courses/web201/students"), [])
(w.box / "web201").rename(w.box / "away")
look()
same("no dropbox directory: a failure, not an empty course", cat("courses/web201/enrollment.json"), "failed")
(w.box / "away").rename(w.box / "web201")
look()
same("  until it's back", cat("courses/web201/enrollment.json"), "{}\n")

print("# milestones, from courses.json")
same("a project's milestones", ls(f"{P2}/milestones"), ["checkpoint", "final", "live"])
f = f"{P2}/milestones/final"
same("  one's settings", cat(f"{f}/deadline", f"{f}/weight", f"{f}/test_names", f"{f}/extensions"),
     "2026:10:15:23:59:59\n80\nt1\nt2\nbob 1\n")  # fmt: skip
same("the format before milestones: two phases", ls(f"{P1}/milestones"), ["live", "phase1", "phase2"])
same("  phase1 due at the test cutoff, phase2 at the code cutoff",
     cat(f"{P1}/milestones/phase1/deadline", f"{P1}/milestones/phase2/deadline"),
     "2026:09:08:23:59:59\n2026:09:15:23:59:59\n")  # fmt: skip
same("a milestone's list makes no tests", [ls(f"{P1}/milestones/phase1") != [], [m for m in made if "/tests" in m]],
     [True, []])  # fmt: skip
cat(*(f"{p}/milestones/{m}/weight" for p, ms in MILESTONES.items() for m in ms if m != "live"))
edit(w.courses, '"weight": 80', '"weight": 85')
w.push()
look()
same("one changed in courses.json", cat(f"{f}/weight"), "85\n")
cat(*(f"{p}/milestones/{m}/weight" for p, ms in MILESTONES.items() for m in ms if m != "live"))
check("  no other's settings are made again", not [m for m in made if m.endswith("/weight")], made)

print("# prepared submissions")
prepared = f"{P1}/milestones/{{}}/prepared".format
same("the last commit by the deadline", cat(f"{prepared('phase1')}/alice/code.c"), "alice v1\n")
same("  plus the student's extension", cat(f"{prepared('phase2')}/alice/code.c"), "alice v2x\n")
same("  live: master", cat(f"{prepared('live')}/alice/code.c"), "alice v3\n")
same("the commit the commit id file names", cat(f"{prepared('phase2')}/bob/code.c"), "bob 1\n")
same("  only for its milestone", cat(f"{prepared('live')}/bob/code.c"), "bob 2\n")
w.enroll("carol")
look()
same("who has nothing but the starting code has no submission", ls(prepared("phase1")), ["alice", "bob", "commits"])
same("the override's on top, and the tests just the milestone's", ls(f"{prepared('phase1')}/alice"),
     ["007.t", "Makefile", "build", "code.c", "prepared_commit", "spec", "t0.t", "t1.t"])  # fmt: skip
same("which commit it is, and when", cat(f"{prepared('phase2')}/alice/prepared_commit").split("\n")[1:],
     ["2026-09-16T12:00:00+00:00", ""])  # fmt: skip

# (links in a student's code where the override has files of the same names,
# and to a directory outside where it writes a file; and what's named like a
# test's, but isn't its)
outside = w.top / "outside"
outside.mkdir()
for snapshot in ("@2026-09-16T12:00:00Z", "@2026-09-20T12:00:00Z"):
    d = w.data / "os101_p1_alice" / snapshot
    (d / "abs_link").symlink_to("/nowhere")
    (d / "linked").symlink_to("code.c")
    (d / "esc").symlink_to(outside)
    (d / "t3.result").write_text("mine\n")
override = w.data / "os101_p1__override"
(override / "abs_link").symlink_to("/nowhere")
(override / "linked").write_text("the override's\n")
(override / "esc").mkdir()
(override / "esc/in").write_text("the override's\n")
(override / "t3.note").write_text("a note\n")
w.push()
look()
p2 = f"{prepared('phase2')}/alice"
same("a link of the student's where the override has a file: the file", cat(f"{p2}/linked"), "the override's\n")
same("  where it has a directory: the directory", cat(f"{p2}/esc/in"), "the override's\n")
same("    nothing's written where the link went", os.listdir(outside), [])
same("  where it has the same link: that", os.readlink(t / p2 / "abs_link"), "/nowhere")
same("what's named like a test isn't there", sorted(n for n in ls(p2) if n.startswith("t3")), ["t3.t"])
same("  but what's another milestone's test's is", sorted(n for n in ls(f"{prepared('phase1')}/alice") if n[:2] == "t3"),
     ["t3.note"])  # fmt: skip
same("no repositories, no submissions", ls(f"{P2}/milestones/live/prepared"), ["commits"])
server = (t / "server/repos").iterdir()
check("  and one the server doesn't list isn't asked", "os101_p2_alice" not in [r.name for r in server])

print("# a milestone's tests")
tests = f"{P1}/milestones/{{}}/tests".format
same("their files, as the Makefile runs them", ls(tests("phase2")), ["007.t", "008.t", "t2.t", "t3.t", "t4.t"])
same("  the override repository's", cat(f"{tests('phase2')}/t3.t"), "v4\n")
same("  a student's, named by their alias, as of the deadline", cat(f"{tests('phase1')}/007.t"), "v1\n")
same("  not as of the student's extension", cat(f"{tests('phase2')}/007.t"), "alice\n")
same("  live's: every milestone's", ls(tests("live")), ["007.t", "008.t", "t0.t", "t1.t", "t2.t", "t3.t", "t4.t"])


def aliases(text: str) -> object:
    (w.data / "os101_p1__aliases/aliases.json").write_text(text)
    w.push()
    look()
    said = cat(f"{P1}/aliases.json")
    return said if said == "failed" else json.loads(said)


same("the aliases: those published, then one each for the rest", json.loads(cat(f"{P1}/aliases.json")),
     {"alice": 7, "bob": 8})  # fmt: skip
same("  numbered on", aliases('[["alice", 41]]'), {"alice": 41, "bob": 42})
aliases('[["bob", 7], ["alice", 8]]')
same("  a chosen test moves with its alias", cat(f"{tests('phase2')}/008.t"), "alice\n")
for wrong in ("not JSON", '[["alice", "007"]]', '[["alice", 7], ["bob", 7]]', '{"alice": 7}'):
    same(f"  {wrong} fails, rather than being no aliases", aliases(wrong), "failed")
same("  till it's put right", aliases('[["alice", 7]]'), {"alice": 7, "bob": 8})

print("# what's made again")
everything()
same("nothing, if nothing has changed", [everything(), everything()], [[], []])
look()
same("nothing but what the server and the dropbox say, if that's the same", sorted(everything()),
     ["courses/os101/enrollment.json", "courses/web201/enrollment.json", "server/history", "server/info"])  # fmt: skip
cat(f"{prepared('phase1')}/alice/code.c", f"{prepared('phase1')}/bob/code.c")
deadline = f"{P1}/milestones/phase1/deadlines/{{}}".format
due = int(datetime(2026, 9, 8, 23, 59, 59).timestamp())
same("a student's deadline: the milestone's", cat(deadline("bob")), f"{due}\n")
cat(deadline("alice"))
edit(w.courses, '"phase1": {}', '"phase1": {"bob": 1}')
w.push()
look()
same("  an extension: a day more", cat(deadline("bob"), deadline("alice")), f"{due + 86400}\n{due}\n")
cat(f"{prepared('phase1')}/alice/code.c", f"{prepared('phase1')}/bob/code.c")
again = [m.rsplit("/", 1)[1] for m in made if "/prepared/" in m and not m.endswith("/commits")]
same("    only their work is prepared again", again, ["bob"])
(w.data / "os101_p1_alice/@2026-09-20T12:00:00Z/code.c").write_text("alice v4\n")
w.push()
look()
same("a push after the deadline: live moves", cat(f"{prepared('live')}/alice/code.c"), "alice v4\n")
same("  a milestone past doesn't", cat(f"{prepared('phase1')}/alice/code.c"), "alice v1\n")
everything()
check("  no one else's repository is cloned again", f"{P1}/submissions/bob/git" not in made, made)

print("# the settings, and the template")
same(
    "nothing else of config.json is kept",
    subprocess.run(["grep", "-rls", "not-kept", t], capture_output=True).stdout,
    b"",
)
config = w.top / "other.json"


def settings(text: str) -> object:
    config.write_text(text)
    try:
        return tree.settings(config)
    except tree.Wrong as e:
        return str(e).removeprefix(f"{config}: ")


same("a config.json's server and dropbox", settings(
    '{"gitolite": {"user": "git", "host": "git.example.invalid", "port": 2222}, "dropbox_path": "box"}'
), {"registry": "ssh://git@git.example.invalid:2222/courses_config", "dropbox": "box"})  # fmt: skip
same("  one without a server", settings('{"dropbox_path": "x"}'), "no gitolite user, host and port")
same("  one without a dropbox", settings('{"registry": "x"}'), "no dropbox_path")
template = w.top / "template"
shutil.copytree(Path(tree.__file__).parents[1] / "template", template)
maker = t / "courses/<course>/(maker)"
before = maker.joinpath("maker.py").stat()
tree.ready(template, w.config, t)
same("a template that's the same isn't written again", maker.joinpath("maker.py").stat(), before)
everything()
(template / "courses/<course>/(maker)/maker.py").open("a").write("# edited\n")
(template / "courses/<course>/(maker)/more").write_text("more\n")
tree.ready(template, w.config, t)
check("one that's edited is seen", "courses/os101/config.json" in everything())
(template / "courses/<course>/(maker)/more").unlink()
shutil.rmtree(template / "courses/<course>/students")
tree.ready(template, w.config, t)
check("what's gone from it goes", not (maker / "more").exists() and (t / P1 / "head").exists())

w.remove()
done()
