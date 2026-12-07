#!/bin/bash
# End-to-end: mounts a copy of the template (as grader/), beside the
# stand-in server (test/remotes, as remotes/), and checks what's produced,
# when, within a run and across runs.
# Usage: test/run.sh, with makerfs built (make -C makerfs build); $MAKERFS:
# another makerfs checkout to test with (by default, the submodule)
set -u
for t in git python3 make; do
  command -v $t > /dev/null || { echo "test/run.sh needs $t (the grader's makers use it)"; exit 1; }
done
top=$(cd "$(dirname "$0")/.." && pwd)
mf=$(cd "${MAKERFS:-$top/makerfs}" && pwd)
[ -x "$mf/target/debug/makerfs" ] || { echo "test/run.sh: no $mf/target/debug/makerfs (make -C $mf build)"; exit 1; }
# (the workspace, and so its mount, is outside the repository: an editor
# open on it would list every directory in it, which runs makers and
# throws the counts off)
ws="${TMPDIR:-/tmp}/grader-test-$(id -u)"
work="$ws-work"
mnt="$ws/mount"
st="$ws/store"
fusermount3 -u -q "$mnt" 2>/dev/null
rm -rf "$work" "$ws"
mkdir -p "$work/tree" "$ws"
cp -r "$top/template" "$work/tree/grader"
cp -r "$top/test/remotes" "$work/tree/remotes"
# (its tree: a link to it)
ln -s "$work/tree" "$ws/tree"
# (never your own settings, which runner CONFIG wrote: the tests' grader
# reads the stand-in server)
echo remotes/courses_config > "$work/tree/grader/registry"
# (and files named like a test that aren't a test's: a run of t3 hasn't
# them)
data="$work/tree/remotes/(maker)/data"
echo mine > "$data/os101_p1_alice/@2026-09-16T12:00:00Z/t3.result"
echo mine > "$data/os101_p1_alice/@2026-09-20T12:00:00Z/t3.result"
echo a note > "$data/os101_p1__override/t3.note"
# (and links in a student's code where the override has files of the
# same names: an absolute one it has too, and one where it has a file;
# and one to a directory outside, where it writes a file in it)
mkdir -p "$work/outside"
for d in "$data/os101_p1_alice/@2026-09-16T12:00:00Z" "$data/os101_p1_alice/@2026-09-20T12:00:00Z"; do
  ln -s /nowhere "$d/abs_link"
  ln -s code.c "$d/linked"
  ln -s "$work/outside" "$d/esc"
done
ln -s /nowhere "$data/os101_p1__override/abs_link"
echo the override\'s > "$data/os101_p1__override/linked"
mkdir "$data/os101_p1__override/esc"
echo the override\'s > "$data/os101_p1__override/esc/in"
# (and a dropbox of its own: os101 has two keys, web201 none)
box="$work/dropbox"
mkdir -p "$box/os101" "$box/web201"
echo "ssh-ed25519 AAAAalice alice@laptop" > "$box/os101/alice.pub"
printf '  ssh-ed25519 AAAAbob bob@laptop\n\n' > "$box/os101/bob.pub"
echo "not a key" > "$box/os101/README"
echo "$box" > "$work/tree/grader/dropbox"
# (and the config.json the grader's runner takes: the tests', which names
# the stand-in, and that dropbox)
tcfg="$work/test-config.json"
echo '{"registry": "remotes/courses_config", "dropbox_path": "'"$box"'"}' > "$tcfg"
export MAKERFS_LOG="$work/log"
: > "$MAKERFS_LOG"
# (makerfs's log, the workspace's: what it says goes there)
: > "$ws/log"
ln -s "$ws/log" "$work/fs.err"
failed=0
# (the makers' Python: setup's venv, .venv/, if it's made; else makerfs's
# default, python3)
pyflag=()
[ -x "$top/.venv/bin/python" ] && pyflag=(--python "$top/.venv/bin/python")
mounted() { # makerfs's flags
  "$mf/target/debug/makerfs" "${pyflag[@]}" "$@" "$ws" 2>> "$work/fs.err" &
  fs=$!
  for _ in $(seq 50); do mountpoint -q "$mnt" && break; sleep 0.1; done
  cd "$mnt" || exit 1
}
unmounted() {
  cd "$top"
  kill -TERM $fs; wait $fs
  mountpoint -q "$mnt" && { echo "FAIL still mounted"; fusermount3 -u "$mnt"; failed=1; }
}
mounted

check() { # name, expected, actual
  if [ "$2" == "$3" ]; then echo "ok   $1"
  else echo "FAIL $1"; echo "     expected: $(printf %q "$2")"; echo "     actual:   $(printf %q "$3")"; failed=1; fi
}
runs() { grep -cx "$1" "$MAKERFS_LOG"; }
# (a maker's version() made to say $2, through the mount: written in place)
versioned() { python3 -c '
import re, sys
p, v = sys.argv[1], sys.argv[2]
t = open(p).read()
open(p, "w").write(re.sub(r"(def version\(cls\)[^\n]*\n(?:[ ]*#[^\n]*\n)*[ ]*return ).*", r"\g<1>" + v, t, count=1))
' "$1" "$2"; }
words() { tr '\n' ' ' | sed 's/ $//'; }
gone() { cat "$1" 2>&1 | sed 's/.*: //'; }

echo "# clocks, and the grader's courses and projects, from git"
c=grader/courses
check "active courses, from courses.json" "<course> os101 web201" "$(ls $c | tr '\n' ' ' | sed 's/ $//')"
check "a course's active projects" "<project> p1 p2" "$(ls $c/os101/projects | tr '\n' ' ' | sed 's/ $//')"
check "a project, from its repository" "p1: threads" "$(cat $c/os101/projects/p1/checkout/spec)"
check "  dated when it was committed" "$(git --git-dir=$c/os101/projects/p1/git show -s --format=%ct "$(cat $c/os101/projects/p1/head)")" \
  "$(stat -c %Y $c/os101/projects/p1/checkout/spec)"
check "  the server asked once: info and history" "1 1" "$(runs 'server produce info') $(runs 'server produce history')"
check "  a repository the history lists isn't asked" 0 "$(runs 'repo os101_p1 ls-remote')"
check "naming a clock makes it" "git" "$(ls .clock | grep -x git)"
cat $c/os101/projects/p2/checkout/spec $c/web201/projects/p0/checkout/spec > /dev/null
# (a push: the stand-in repositories are made from their maker's data)
echo "p2: paging" > "remotes/(maker)/data/os101_p2/spec"
check "a push isn't seen before a refresh" "p2: virtual memory" "$(cat $c/os101/projects/p2/checkout/spec)"
touch .clock/git
check "  and is after one" "p2: paging" "$(cat $c/os101/projects/p2/checkout/spec)"
check "  the server asked again, once" "2 2" "$(runs 'server produce info') $(runs 'server produce history')"
check "  the head moved" 2 "$(runs 'project os101_p2 produce head')"
check "  and so did the checkout" 2 "$(runs 'project os101_p2 produce checkout')"
cat $c/os101/projects/p1/checkout/spec $c/web201/projects/p0/checkout/spec > /dev/null
check "a project with no push: its head isn't made again ..." 1 "$(runs 'project os101_p1 produce head')"
check "  but its checkout didn't (early cutoff)" 1 "$(runs 'project os101_p1 produce checkout')"
check "  nor did another course's" 1 "$(runs 'project web201_p0 produce checkout')"
check "  nor the registry's readers" 1 "$(runs 'course os101 produce config.json')"

echo "# enrollment, from the dropbox"
check "a course's students: the .pub files" "(maker) alice bob" "$(ls $c/os101/students | tr '\n' ' ' | sed 's/ $//')"
check "a student's key, trimmed" "ssh-ed25519 AAAAbob bob@laptop" "$(cat $c/os101/students/bob)"
check "a course with no keys" "(maker)" "$(ls $c/web201/students 2>&1)"
cat $c/os101/students/alice > /dev/null
echo "ssh-ed25519 AAAAcarol carol@laptop" > "$box/os101/carol.pub"
check "a dropped key isn't seen before a refresh" "(maker) alice bob" "$(ls $c/os101/students | tr '\n' ' ' | sed 's/ $//')"
touch .clock/dropbox
check "  and is after one" "(maker) alice bob carol" "$(ls $c/os101/students | tr '\n' ' ' | sed 's/ $//')"
cat $c/os101/students/alice > /dev/null
check "  another student's file is made again, the same" 1 \
  "$(grep -c 'produced Child("grader/courses/os101/students", "alice"): unchanged' "$work/fs.err")"
check "  and the git server wasn't asked" 2 "$(runs 'server produce history')"
mv "$box/web201" "$box/web201.away"; touch .clock/dropbox
check "no dropbox directory: a failure, not an empty course" "Input/output error" "$(ls $c/web201/students 2>&1 | grep -o 'Input/output error')"
mv "$box/web201.away" "$box/web201"; touch .clock/dropbox
check "  until it's back" "(maker)" "$(ls $c/web201/students 2>&1)"
echo "# milestones, from courses.json"
m=$c/os101/projects
check "a project's milestones" "<milestone> checkpoint final live" "$(ls $m/p2/milestones | tr '\n' ' ' | sed 's/ $//')"
check "  one's settings" "2026:10:15:23:59:59 80 t1,t2 bob 1" \
  "$(echo $(cat $m/p2/milestones/final/deadline $m/p2/milestones/final/weight) $(paste -sd, $m/p2/milestones/final/test_names) $(cat $m/p2/milestones/final/extensions))"
check "  no extensions" "" "$(cat $m/p2/milestones/checkpoint/extensions)"
check "live: a milestone with no settings but its tests" "(maker) deadlines milestone.json prepared runner runner.py runs test_ids test_names tests" "$(ls $m/p2/milestones/live | tr '\n' ' ' | sed 's/ $//')"
before=$(wc -l < "$MAKERFS_LOG")
ls -l --color=always $m/p1/milestones/phase1 > /dev/null
check "ls -l --color in a milestone: its list, no tests, no repositories" "1 0 0" \
  "$(tail -n +$((before + 1)) "$MAKERFS_LOG" | grep -c '/phase1 list') $(tail -n +$((before + 1)) "$MAKERFS_LOG" | grep -c 'produce tests') $(tail -n +$((before + 1)) "$MAKERFS_LOG" | grep -c '^repo ')"
check "  tests/ is a directory, not made yet" "directory 0" "$(stat -c '%F %Y' $m/p1/milestones/phase1/tests)"
check "the format before milestones: two phases" "<milestone> live phase1 phase2" "$(ls $m/p1/milestones | tr '\n' ' ' | sed 's/ $//')"
check "  phase1 at the test cutoff, phase2 at the code cutoff" "2026:09:08:23:59:59 2026:09:15:23:59:59" \
  "$(cat $m/p1/milestones/phase1/deadline) $(cat $m/p1/milestones/phase2/deadline)"
check "  each with its tests, weight and extensions" "t2,t3,t4,008,alice 70 alice 2" \
  "$(echo $(paste -sd, $m/p1/milestones/phase2/test_names) $(cat $m/p1/milestones/phase2/weight $m/p1/milestones/phase2/extensions))"
cat $c/web201/projects/p0/milestones/final/weight > /dev/null
# (a push to courses_config: p2's final milestone is reweighted)
cfg="remotes/(maker)/data/courses_config/courses.json"
python3 -c 'import json, sys; c = json.load(open(sys.argv[1])); c["os101"]["projects"]["p2"]["milestones"][1]["weight"] = 85; print(json.dumps(c, indent=2))' "$cfg" > "$work/cfg" && cat "$work/cfg" > "$cfg"
touch .clock/git
check "a milestone changed in courses.json" 85 "$(cat $m/p2/milestones/final/weight)"
# (and every project read after, so the next run has no refresh left to do)
cat $m/p2/milestones/checkpoint/weight $m/p1/milestones/phase2/weight $m/p1/checkout/spec $m/p2/checkout/spec \
  $c/web201/projects/p0/milestones/final/weight > /dev/null
check "  another milestone's settings aren't made again" 1 "$(runs 'milestone os101_p2/checkpoint produce weight')"
check "  nor another project's milestones" 1 "$(runs 'milestone os101_p1 names')"
check "  nor another course's" 1 "$(runs 'milestone web201_p0/final produce weight')"
echo "# prepared submissions"
pp=$m/p1/milestones
check "a student per submission: carol's is the starting code" "(maker) alice bob commits" "$(ls $pp/phase1/prepared | tr '\n' ' ' | sed 's/ $//')"
check "the last commit by the deadline" "alice v1" "$(cat $pp/phase1/prepared/alice/code.c)"
check "  plus the student's extension" "alice v2x" "$(cat $pp/phase2/prepared/alice/code.c)"
check "  live: master" "alice v3" "$(cat $pp/live/prepared/alice/code.c)"
check "the commit the commit id file names" "bob 1" "$(cat $pp/phase2/prepared/bob/code.c)"
check "  only for its milestone" "bob 2" "$(cat $pp/live/prepared/bob/code.c)"
check "the override on top, the tests just the milestone's" "007.t 008.t Makefile abs_link build code.c esc linked prepared_commit spec t2.t t3.t t4.t" "$(ls $pp/phase2/prepared/alice | words)"
check "  another milestone's, its own" "007.t Makefile abs_link build code.c esc linked prepared_commit spec t0.t t1.t t3.note" "$(ls $pp/phase1/prepared/alice | words)"
check "  the files in tests/" "" "$(for t in $pp/phase2/tests/*; do cmp "$t" $pp/phase2/prepared/alice/${t##*/}; done 2>&1)"
check "  a milestone's student test, as of its deadline" "v1 alice" "$(cat $pp/phase1/prepared/bob/007.t $pp/phase2/prepared/bob/007.t | words)"
check "  a link of the student's where the override has one too" "/nowhere" "$(readlink $pp/phase2/prepared/alice/abs_link)"
check "  where it has a file: the file" "the override's" "$(cat $pp/phase2/prepared/alice/linked)"
check "  where it has a directory: the directory, nothing written where the link went" "the override's|" \
  "$(cat $pp/phase2/prepared/alice/esc/in)|$(ls -A "$work/outside")"
cp -a $pp/phase2/prepared/alice "$work/taken"
chmod -R u+w "$work/taken"
check "  a copy builds and tests, away from the mount" "pass fail" "$(for t in t2 t3; do make -k -s -C "$work/taken" $t.test; cat "$work/taken/$t.result"; done | words)"
check "a milestone's tests: their files, as the Makefile runs them" "007.t 008.t t2.t t3.t t4.t" "$(ls $pp/phase2/tests | tr '\n' ' ' | sed 's/ $//')"
check "  the override repository's" "v4" "$(cat $pp/phase2/tests/t3.t)"
check "  and a student's, named by their alias" "bob" "$(cat $pp/phase2/tests/008.t)"
check "  the aliases: the published, then one each for the rest" '{"alice":7,"bob":8}' "$(python3 -c 'import json, sys; print(json.dumps(json.load(open(sys.argv[1])), separators=(",", ":")))' $m/p1/aliases.json)"
check "  a student's test named by their CSID" "007.t t0.t t1.t" "$(ls $pp/phase1/tests | tr '\n' ' ' | sed 's/ $//')"
check "  as of the milestone's deadline" "v1" "$(cat $pp/phase1/tests/007.t)"
check "  live's: every milestone's" "007.t 008.t t0.t t1.t t2.t t3.t t4.t" "$(ls $pp/live/tests | tr '\n' ' ' | sed 's/ $//')"
check "  as of the final deadline (no extensions)" "alice" "$(cat $pp/live/tests/007.t)"
check "  but a student's test isn't: the commit by the deadline, not the one in the extension" "alice" "$(cat $pp/phase2/tests/007.t)"
check "prepared_commit: when it was committed" "2026-09-16T12:00:00+00:00" "$(sed -n 2p $pp/phase2/prepared/alice/prepared_commit)"
check "no repositories, no submissions" "(maker) commits" "$(ls $m/p2/milestones/live/prepared | words)"
echo "# runs"
pr=$m/p1/runs
lr=$pp/live/runs/alice
# (runs of alice's tests, by run number)
ran() { grep -cE "^run os101_p1/alice/[0-9a-f]{7}/[^ /]+/$1 produce result" "$MAKERFS_LOG"; }
check "a milestone's runs: a student per submission" "<student> alice bob" "$(ls $pp/live/runs | words)"
check "  each a link per test: its runs on the code graded, at its version" "../../../../../runs/alice/C/C/t2/H" \
  "$(readlink $lr/latest/t2 | sed 's/[0-9a-f]\{40\}/C/g; s/[0-9a-fx-]*$/H/')"
check "  for every test" "007 008 t0 t1 t2 t3 t4" "$(ls $lr/latest | words)"
check "  its tests, at their files' ids" "007 008 t0 t1 t2 t3 t4" "$(cut -d' ' -f1 $pp/live/test_ids | words)"
check "no runs yet" "" "$(ls $pr/alice | grep -v '[(<]')"
$lr/runner > "$work/runner.out"
check "the runner runs each test once" 7 "$(ran 0)"
check "  and says how many passed" "alice 3/7" "$(sed -n 2p "$work/runner.out" | awk '{print $1, $2}')"
check "  each run happy or sad, as its maker says: counted for mtop" "3 4" \
  "$(sed -n 1p .status | python3 -c 'import json, sys; t = json.load(sys.stdin); print(t["happy"], t["sad"])')"
check "    shown by mtop, with the latest sad ones" "happy 3, sad 4 4" \
  "$("$mf/tools/mtop" --once .. | awk 'NR == 3 {print $1, $2, $3, $4} / sad: / {n++} END {print n}' | words | sed 's/,$//; s/ (as.*//')"
check "  each run where latest points" "pass" "$(cut -d' ' -f1 $lr/latest/t2/0/outcome)"
check "  what a test left (and no stderr: it could write its build tree)" "outcome t2.err t2.out t2.result" \
  "$(ls $lr/latest/t2/0/result | words)"
check "  each on one thread (the project's cores), pinned to it" 7 "$(cat $lr/latest/*/0/result/*.err | grep -cxE '[0-9]+')"
$lr/runner > /dev/null
check "run again: nothing runs" 7 "$(ran 0)"
$lr/runner -n 3 > "$work/runner.out"
check "  with -n 3, a run more of each: run 1, not 2" "7 7 0" "$(ran 0) $(ran 1) $(ran 2)"
check "    and the runs not made yet are -" "alice 3/7 3/7 -" "$(sed -n 2p "$work/runner.out" | awk '{print $1, $2, $3, $4}')"
cat $lr/latest/t2/1/outcome > /dev/null
# (what's described, as it's being made)
while :; do grep -o '"about":"[^"]*"' .status; sleep 0.02; done > "$work/about" & poll=$!
mkdir -p "$(realpath $lr/latest/007)/2"
cat $lr/latest/007/2/outcome > /dev/null
kill $poll; wait $poll 2> /dev/null
# (live's: alice's latest commit, which phase2, though its test_ids have
# 007 too, doesn't grade: its deadline picks an earlier one)
check "a run describes itself (mtop shows it): for the milestones grading its commit" \
  '"about":"run os101::p1::live::alice::007(alice)#2"' "$(grep -v '"about":""' "$work/about" | sort -u)"
rmdir $lr/latest/007/2
rmdir $lr/latest/t2/1
check "rmdir removes a run" "0" "$(ls -d $lr/latest/t2/1 2>/dev/null | wc -l)"
check "  what's in it too" "No such file or directory" "$(gone $lr/latest/t2/1/outcome)"
$pp/phase1/runs/bob/runner > /dev/null
$pp/phase2/runs/bob/runner > /dev/null
check "milestones grading the same code share it" 1 "$(grep -c '^code os101_p1/bob/.* produce code' "$MAKERFS_LOG")"
same() { # milestone, student: is a copy of prepared/ what its runs were on?
  PYTHONPATH="$mf/py" python3 -B "$top/test/same.py" "$top/template/courses/<course>/projects/<project>/runs/<student>/<commit>/<override>/<test>/<hash>/<n>/(maker)" \
    "$work/same-$1-$2" "$pp/$1" "$2" 2>&1
}
check "a copy of prepared/ is what the runs were on" "7 tests" "$(same live alice)"
check "  each milestone's" "3 tests 5 tests" "$(for x in phase1 phase2; do same $x bob; done | words)"
check "runs are only made where a template takes mkdir" "Permission denied" "$(mkdir $pp/live/prepared/alice/x 2>&1 | sed 's/.*: //')"
check "  nor student directories" "Permission denied" "$(mkdir $pr/dave 2>&1 | sed 's/.*: //')"
cat $pp/phase1/prepared/bob/code.c > /dev/null
was=$(readlink $lr/latest/t2)
# (alice pushes after the deadline)
echo "alice v4" > "remotes/(maker)/data/os101_p1_alice/@2026-09-20T12:00:00Z/code.c"
touch .clock/git
check "a push: live moves" "alice v4" "$(cat $pp/live/prepared/alice/code.c)"
check "  a milestone past doesn't" "alice v1" "$(cat $pp/phase1/prepared/alice/code.c)"
check "  latest points at the new code" "moved" "$([ "$(readlink $lr/latest/t2)" != "$was" ] && echo moved)"
check "  the old code's runs stay" "pass" "$(cut -d' ' -f1 $lr/latest/$was/0/outcome)"
$lr/runner > /dev/null
check "  the runner runs the new code" "t3 pass" "t3 $(cut -d' ' -f1 $lr/latest/t3/0/outcome)"
check "  every test of it" 14 "$(ran 0)"
cat $pp/phase1/prepared/bob/code.c $m/p1/checkout/spec $m/p2/checkout/spec > /dev/null
check "  nor is another student's made again" 1 "$(runs 'prepared os101_p1/phase1 produce bob')"
check "  their clone isn't either" 1 "$(runs 'submission bob produce git')"
check "  its log says how it was cloned: the command line, how it ended" "yes yes" \
  "$(l="$st/production_logs/grader/courses/os101/projects/p1/submissions/bob/git.log"
    grep -qE '^[0-9:.]+ \$ git clone -q --bare .*/os101_p1_bob ' "$l" && echo -n 'yes '; grep -qE '^[0-9:.]+   exit 0 \([0-9.]+s\)$' "$l" && echo yes)"
# (an extension for bob, in phase1: a change to p1's settings, which
# only bob's deadline, and bob's prepared/, read)
pb=$(runs 'prepared os101_p1/phase1 produce bob'); pa=$(runs 'prepared os101_p1/phase1 produce alice')
results=$(grep -c ' produce result$' "$MAKERFS_LOG"); codes=$(grep -c '^code .* produce code$' "$MAKERFS_LOG")
check "a student's deadline: the milestone's" "$(date -d '2026-09-08 23:59:59' +%s)" "$(cat $pp/phase1/deadlines/bob)"
python3 -c 'import json, sys; c = json.load(open(sys.argv[1])); c["os101"]["projects"]["p1"]["extensions"]["phase1"] = {"bob": 1}; print(json.dumps(c, indent=2))' "$cfg" > "$work/cfg" && cat "$work/cfg" > "$cfg"
touch .clock/git
cat $pp/phase1/prepared/alice/code.c $pp/phase1/prepared/bob/code.c $pp/phase2/prepared/bob/code.c > /dev/null
$lr/runner > /dev/null
check "  an extension: one day more" "$(date -d '2026-09-09 23:59:59' +%s) $(date -d '2026-09-08 23:59:59' +%s)" \
  "$(cat $pp/phase1/deadlines/bob $pp/phase1/deadlines/alice | words)"
check "    the student's prepared/ is made again" $((pb + 1)) "$(runs 'prepared os101_p1/phase1 produce bob')"
check "    no one else's" "$pa" "$(runs 'prepared os101_p1/phase1 produce alice')"
check "    nor is a test run again, nor code checked out" "$results $codes" \
  "$(grep -c ' produce result$' "$MAKERFS_LOG") $(grep -c '^code .* produce code$' "$MAKERFS_LOG")"
# (the toolchain: what the tests ran with, as PATH finds it)
check "the toolchain probe: each tool, where it is, its version" "make: $(command -v make): $(make --version | head -1)" \
  "$(grep '^make: ' grader/toolchain)"
check "  none, if it isn't there" "1" "$(grep -c '^qemu-system-aarch64: \(none\|/\)' grader/toolchain)"
results=$(grep -c ' produce result$' "$MAKERFS_LOG")
touch .clock/toolchain
$lr/runner > /dev/null
check "  refreshed, the same tools: no test runs again" "$results 2" \
  "$(grep -c ' produce result$' "$MAKERFS_LOG") $(runs 'grader produce toolchain')"
# (more tests than a process may have open: plain directories, as the
# runner sees them, with every outcome there. It works on a student per
# thread, and 4 reads: on 4 threads, as how many it has open is by those)
many="$work/many"
tm="$top/template/courses/<course>/projects/<project>/milestones/<milestone>"
mkdir -p "$many/runs/<student>"
cp "$tm/runner" "$tm/runner.py" "$many/"
cp "$tm/runs/<student>/runner.py" "$many/runs/<student>/"
for s in s1 s2 s3; do
  mkdir -p "$many/runs/$s/latest"
  for t in $(seq 100 199); do
    mkdir -p "$many/kept/$s/$t/0"
    echo "pass 0.1" > "$many/kept/$s/$t/0/outcome"
    ln -s "../../../kept/$s/$t" "$many/runs/$s/latest/$t"
  done
done
check "a runner, with more tests than it may have files open" "s1 100/100 s2 100/100 s3 100/100" \
  "$(ulimit -n 80; taskset -c "$(python3 -c 'import os; print(*sorted(os.sched_getaffinity(0))[:4], sep=",")')" "$many/runner" 2>&1 | awk '$1 ~ /^s[0-9]/ {print $1, $2}' | words)"
echo "# runners above"
ran_all() { grep -c ' produce result$' "$MAKERFS_LOG"; }
$m/p1/runner > "$work/prunner.out"
check "a project's runner runs each milestone's" "== live == phase1 == phase2" "$(grep '^== ' "$work/prunner.out" | words)"
check "  which runs each student's" "alice bob" "$(sed -n '/^== phase2/,/^==/p' "$work/prunner.out" | awk '$1 == "alice" || $1 == "bob" {print $1}' | words)"
# (as the course's runner.py puts them, as of a time: by default now, when
# every project here is past)
order() { python3 -P -c '
import sys, types
from datetime import datetime
from pathlib import Path
here = Path(sys.argv[1])
m = types.ModuleType("runner"); m.__file__ = str(here / "runner.py")
exec(compile((here / "runner.py").read_text(), m.__file__, "exec"), m.__dict__)
now = datetime.strptime(sys.argv[2], "%Y:%m:%d").timestamp() if len(sys.argv) > 2 else None
print(*(f"{p.parent.parent.name}/{p.name}" for p in m.order(here, now or __import__("time").time())))
' "$c/os101" "$@"; }
check "a course's runner looks at past projects, the oldest first, live last" \
  "p1/phase1 p1/phase2 p1/live p2/checkpoint p2/final p2/live" "$(order)"
check "  and first at a live one (its final deadline ahead), its live first" \
  "p2/live p2/checkpoint p2/final p1/phase1 p1/phase2 p1/live" "$(order 2026:10:10)"
picked() { $c/os101/runner "$@" | grep -E '^== |^nothing' | words; }
# (what it runs, as of a time)
picked_at() { python3 -P -c '
import sys, types
from datetime import datetime
from pathlib import Path
here = Path(sys.argv[1])
m = types.ModuleType("runner"); m.__file__ = str(here / "runner.py")
exec(compile((here / "runner.py").read_text(), m.__file__, "exec"), m.__dict__)
least = int(sys.argv[3]) if len(sys.argv) > 3 else None
print(*(name for name, _ in m.run(here, least, None, datetime.strptime(sys.argv[2], "%Y:%m:%d").timestamp())))
' "$c/os101" "$@"; }
check "  and runs the first with work: at -n 1, none (each has run 0)" "nothing to run" "$(picked -max 1)"
check "    by default, to p1's max (2), and with p1 live, not its live, which has p1's min (1)" "p1/phase1" "$(picked_at 2026:09:10)"
check "    but with -min 0, p1 live, its live first" "p1/live" "$(picked_at 2026:09:10 0)"
check "    and the next, one a round" "== p1/phase2" "$(picked)"
check "    then nothing (p2 has no one's tests to run)" "nothing to run" "$(picked)"
check "  -n is no longer one of its flags: what's wrong, and how it's used" "runner: '-n' isn't one of its flags usage: runner [-min M] [-max N] [-time SECS]" \
  "$($c/os101/runner -n 2 2>&1 | words)"
check "    a flag with two dashes, it says" "runner: --time isn't one of its flags (-time, with one dash?)" "$($c/os101/runner --time 200 2>&1 | head -1)"
check "  with -time, rounds: one at least, even with no time" "== p1/phase1" "$(picked -max 3 -time 0)"
check "    then one after another, till there's nothing to run" "== p1/phase2 == p1/live" "$(picked -max 3 -time 600)"
before=$(ran_all)
check "the grader's runner, with no config.json: refused, and said why" "runner: CONFIG, the grader's config.json, is required usage: runner CONFIG [-min M] [-max N] [-time SECS]" \
  "$(grader/runner -time 10 2>&1 | words)"
grader/runner "$tcfg" > "$work/grunner.out"
check "the grader's runs a milestone of each course's, if it has one" "" "$(grep '^== ' "$work/grunner.out" | words)"
check "  and what's run already isn't run again" "$before" "$(ran_all)"
echo "# warming"
check "warm lists every milestone" "warm: 8 of 8 milestones listed" "$(grader/warm 2> "$work/warm.err" | sed 's/ (.*//')"
check "  and none failed" "" "$(cat "$work/warm.err")"
before=$(wc -l < "$MAKERFS_LOG")
ls --color=always $m/p2/milestones/final/tests $m/p2/milestones/final/prepared $m/p2/milestones/final/runs > /dev/null
check "  after it, a first ls in one runs nothing" "" "$(tail -n +$((before + 1)) "$MAKERFS_LOG")"
before=$(wc -l < "$MAKERFS_LOG")
grader/warm --no-refresh > /dev/null 2>&1
check "  run again, nothing changed: nothing runs" "" "$(tail -n +$((before + 1)) "$MAKERFS_LOG")"
echo "# the old grader's aliases"
aliases="remotes/(maker)/data/os101_p1__aliases/aliases.json"
shown() { python3 -c 'import json, sys; print(json.dumps(json.load(open(sys.argv[1])), separators=(",", ":")))' $m/p1/aliases.json 2>&1 | tail -1 | grep -o '{.*}\|Input/output error'; }
said() { echo "$1" > "$aliases"; touch .clock/git; shown; }
check "a student it doesn't have: a new one, numbered on" '{"alice":41,"bob":42}' "$(said '[["alice", 41]]')"
check "  a chosen test is the student's whose alias it was" "bob" "$(said '[["bob", 8], ["alice", 7]]' > /dev/null; cat $pp/phase2/tests/008.t)"
check "    so it moves with the alias" "alice" "$(said '[["bob", 7], ["alice", 8]]' > /dev/null; cat $pp/phase2/tests/008.t)"
check "no aliases: all new" '{"alice":1,"bob":2}' "$(said '[]')"
check "any other format fails, rather than being no aliases" "Input/output error Input/output error Input/output error Input/output error" \
  "$({ said 'not JSON'; said '[["alice", "007"]]'; said '[["alice", 7], ["bob", 7]]'; said '{"alice": 7}'; } | words)"
check "  and says why" 1 "$(grep -rl 'isn.t a list of \[csid, alias\] pairs' "$st/production_logs" | wc -l)"
check "  till it's put right" '{"alice":7,"bob":8}' "$(said '[["alice", 7]]')"
echo "# the server, asked as the grader asks it"
check "a repository the history doesn't list: asked once" 1 "$(runs 'repo web201_p0 ls-remote')"
check "  and its head is right" "p0" "$(cat $c/web201/projects/p0/checkout/spec | cut -c1-2)"
check "a repository the server doesn't have is never read" 0 "$(grep -c '^repo os101_p2_alice ' "$work/log")"
check "  so it isn't a submission" "(maker) commits" "$(ls $m/p2/milestones/live/prepared | words)"
echo "# templates"
check "a template, seen as itself: just its files" "(maker) projects runner runner.py students" "$(ls "$c/<course>" | tr '\n' ' ' | sed 's/ $//')"
check "an instance's files are read-only" "Permission denied" "$(echo x 2>&1 >> "$c/os101/(maker)/maker.py" | sed 's/.*: //')"
check "  and so are a template's within an instance" "Permission denied" "$(echo x 2>&1 >> "$c/os101/projects/<project>/(maker)/maker.py" | sed 's/.*: //')"
check "a new name in a computed directory is refused" "Read-only file system" "$(touch $c/new 2>&1 | sed 's/.*: //')"
was="$(runs 'course os101 produce config.json') $(runs 'course web201 produce config.json')"
before="$(( $(runs 'course os101 produce config.json') + 1 )) $(( $(runs 'course web201 produce config.json') + 1 ))"
p0=$(runs 'project web201_p0 produce config.json')
echo "# edited" >> "$c/<course>/(maker)/maker.py"
cat $c/os101/config.json $c/web201/config.json > /dev/null
check "editing a template's maker at its own path, its version kept: its instances' products aren't made again" "$was" \
  "$(runs 'course os101 produce config.json') $(runs 'course web201 produce config.json')"
versioned "$c/<course>/(maker)/maker.py" 2
cat $c/os101/config.json $c/web201/config.json > /dev/null
check "  a new version: every instance's are" "$before" \
  "$(runs 'course os101 produce config.json') $(runs 'course web201 produce config.json')"
cat $c/web201/projects/p0/config.json > /dev/null
check "  the same, so what reads them isn't" "$p0" "$(runs 'project web201_p0 produce config.json')"
cat $c/web201/projects/p0/config.json $m/p1/config.json $m/p2/config.json > /dev/null
check "no transactions left open" "" "$(ls .tx)"
unmounted

echo "# a second run, reusing the store"
hist=$(runs 'server produce history')
mounted
cat $c/os101/projects/p2/checkout/spec > /dev/null
check "nothing is produced again, not even the server" "$hist" "$(runs 'server produce history')"
check "  runs made before are still there (1 and 2 by the course's runner)" "0 1 2" "$(cd $lr/latest/t2 && ls -d [0-9]* | words)"
was=$(ran 0)
$lr/runner > /dev/null
check "    and aren't run again" "$was" "$(ran 0)"
unmounted

echo "p1: processes" > "$work/tree/remotes/(maker)/data/os101_p1/spec"
mounted
check "no refresh at mount: the old commit" "p1: threads" "$(cat $c/os101/projects/p1/checkout/spec)"
unmounted
mounted --refresh git
check "--refresh git: the new one" "p1: processes" "$(cat $c/os101/projects/p1/checkout/spec)"
unmounted

echo "# the grader's own config.json, as its runner takes it"
cfg="$work/grader-config.json"
echo '{"gitolite": {"user": "git", "host": "git.example.invalid", "port": 2222}, "dropbox_path": "'"$box"'", "site_base": "not-to-be-kept-41"}' > "$cfg"
# (what the runner does with it first: runner.py's configure, alone)
configure() { python3 -P -c '
import sys, types
from pathlib import Path
here = Path(sys.argv[1])
m = types.ModuleType("runner"); m.__file__ = str(here / "runner.py")
exec(compile((here / "runner.py").read_text(), m.__file__, "exec"), m.__dict__)
print(*m.configure(here, Path(sys.argv[2])), sep="\n")
' grader "$1"; }
mounted
check "it names the server" "|ssh://git@git.example.invalid:2222" "$(configure "$cfg")|$(cat grader/base)"
check "  and the dropbox" "$box" "$(cat grader/dropbox_path)"
check "  and nothing else of it is kept, in the store or the tree" "0 0" "$(grep -rl not-to-be-kept-41 "$st" | wc -l) $(grep -rl not-to-be-kept-41 "$work/tree" | wc -l)"
was=$(runs 'grader produce base')
configure "$cfg" > /dev/null
check "  the same again: nothing's made again" "$was" "$(cat grader/base > /dev/null; runs 'grader produce base')"
sed -i 's/2222/2223/' "$cfg"
check "  edited, it's seen" "ssh://git@git.example.invalid:2223" "$(configure "$cfg" > /dev/null; cat grader/base)"
check "  one without a server: said, and nothing written" "runner: $cfg: no gitolite user, host and port|git.example.invalid:2223" \
  "$(echo '{"dropbox_path": "x"}' > "$cfg"; grader/runner "$cfg" 2>&1)|$(sed 's|.*@||; s|/.*||' grader/registry)"
unmounted

[ $failed = 0 ] && echo "all passed" || { echo "(the file system's log: $work/fs.err)"; exit 1; }
