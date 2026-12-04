# The grader

`template/` is a [makerfs](makerfs/README.md) tree (makerfs is a
submodule, `makerfs/`; its [DESIGN.md](makerfs/DESIGN.md) says what a
tree, a maker, a template and a clock are). It builds a course grader's
courses and projects from its git server, a gitolite server, laid out
like this:

- **The registry** is the repository `courses_config`. Its `courses.json`
  maps each course to `{active, projects: {NAME: {active, …}}, …}`.
- **Each project has a repository**, `<course>_<project>`, holding its
  starting code. These repositories sit next to `courses_config` on the
  server.
- **Enrollment comes from the dropbox**, a directory on this machine
  where students drop their ssh keys, `<dropbox>/<course>/<csid>.pub`.
- **Only active courses and active projects** are considered.
- **Everything is read from branch `master`.**

Below, `grader/` is the template where it's mounted: the mount's top
when it's the whole tree (`workspace/tree` a link to `template`), or
`grader/` in it (as the tests mount it, beside the stand-in server).

The settings are two files in `grader/`. The first line of
`grader/registry` is `courses_config`'s URL, such as
`ssh://git@git.example.com:22/courses_config`, or a path in the mount
(the tests' stand-in server, `remotes/courses_config`: see below), and
the first line of `grader/dropbox` is the dropbox, absolute or relative
to your home directory.

The grader's runner writes them, from the grader's own config file:
`grader/runner CONFIG ...`, CONFIG required (`./run` passes
`config.json`, as `local.toml` says). Only two things are read from it:
`gitolite` (`user`, `host`, `port`), the server, whose `courses_config`
is the registry, and `dropbox_path`, the dropbox. Nothing else in it is
read, and only those two values reach the tree and the store (as
`base` and `dropbox_path`), since the file holds secrets; it stays where
it is, outside the tree. A setting already as CONFIG says isn't written,
so nothing that read it is made again; one that changed is a source
changed, and what read it is made again. The two files aren't in git
(`template/.gitignore`): they name the server. `setup` makes them,
empty, as the runner writes them through the mount, and makerfs takes
no new name beside a maker. Until a runner has written them, the
grader's makers fail, and say so. Makers run git with ssh in batch
mode, so they use your ssh agent or keys and never prompt. A server that
can't be reached is a failed production: you get EIO, and the reason is in
its production log, under the store's `production_logs/`.

Each level's maker is in its place in the tree. Where a level has one
directory per thing (course, project, student, milestone, repository),
it's a template, and the maker knows which thing it's making from its
variable. The source tree:

```
grader/
  registry, dropbox        settings (runner CONFIG writes them)
  (maker)/                 base, registry.head, courses.json
  server/(maker)/          info, history
  server/repos/<repo>/     $repo
  courses/<course>/        $course
    students/(maker)/
    projects/<project>/    $project
      submissions/<student>/      $student
      runs/<student>/             $student
        <commit>/<override>/      $commit, $override: take mkdir
          <test>/<hash>/<n>/      $test, $hash, $n: take mkdir
      milestones/<milestone>/     $milestone
        deadlines/(maker)/
        prepared/(maker)/
        runs/<student>/           $student, and runner: runs the tests on their code
        runner, runner.py         runs every student's (as each level's, above, runs those below)
```

(each with its `(maker)/maker.py`), and what the mount shows:

```
grader/
  registry, dropbox
  base                     the server's URL
  dropbox_path             the dropbox
  registry.head            courses_config's commit (from server/)
  courses.json             its courses.json, at that commit
  server/                  what the git server has, asked as the grader asks
    info                   probe: its repositories (`ssh info`, reads .clock/git)
    history                probe: `repo sha` per repository (`ssh history`)
    repos/                 a directory per repository info lists
      os101_p1/
        state              its commit in history, `unlisted`, or `unknown`
        head               its master's commit
  courses/                 a directory per active course
    os101/
      config.json          the course's own entry in courses.json
      enrollment.json      from the dropbox (reads .clock/dropbox): {csid: key}
      students/            a file per enrolled student: their ssh key
      projects/            a directory per active project
        p1/
          head             os101_p1's commit (from server/)
          git/             a bare clone with that commit
          checkout/        its files at that commit (no .git)
          override.head    os101_p1__override's commit (empty: none)
          override.git/    a bare clone with that commit
          config.json      the project's own entry in the course's config.json
          test_extensions  its test_extensions, a line each
          docker_file      the image its tests run in (empty: none)
          cores            the threads each test is given (empty: 1)
          aliases.json     {csid: alias}: the names students' tests run as
          submissions/     a directory per enrolled student
            CSID/
              head         os101_p1_CSID's commit (empty: none)
              git/         a bare clone with that commit
          runs/            every run of a test, kept until removed: a directory per enrolled student
            CSID/
              COMMIT/      a commit of theirs (a directory made with mkdir, as below)
                OVERRIDE/  the override's commit on top (none: no override)
                  code/    the code, as the grader prepares it, and prepared_commit
                  TEST/
                    HASH/  its files' git object ids
                      files/   the test's files, TEST.EXT
                      0/       a run of it on that code
                        result/    what it left: TEST.out, .err, .result, ... and outcome
                        outcome    pass, fail, timeout or unknown, and seconds
          milestones/      a directory per milestone
            phase1/
              milestone.json  its settings
              deadline     when it's due
              weight       what its tests count for
              test_names   its tests, one per line
              tests/       their files, TEST.EXT: the override's, and students' (by alias)
              extensions   a line per student with one: CSID, days
              deadlines/   a file per enrolled student: their deadline, extension added, as a time
              test_ids     a line per test: its name, and its files' ids (HASH above)
              prepared/    a directory per student with something to grade
                CSID/      their code, the overrides and the tests, and prepared_commit
                commits    a line per student: CSID, and the commit graded
              runs/        a directory per student in prepared/
                CSID/
                  latest/  what it grades now, a link per test:
                    TEST   -> ../../../../../runs/CSID/COMMIT/OVERRIDE/TEST/HASH
                      0/   (through the link) run 0: outcome, result/
                  runner   runs the tests, and reports
              runner       runs each student's
            live/
              milestone.json  just its name
              test_names   every milestone's tests
              tests/       their files
              prepared/
```

Each template directory also shows in the mount, as itself
(`courses/<course>/`): that's where to edit it.

The server is asked only in `server/`, and as little as it can be:

- **A refresh is two ssh calls**, `info` (gitolite's) and `history` (a
  command the server adds: each repository's head as of its last push),
  whatever is read below. Each repository's `head` is its commit in `history`, with no call
  of its own.
- **A repository `history` doesn't list** (not pushed to since the server
  started keeping it, so unchanged) is asked with `git ls-remote` once.
  If `history` fails or lists nothing, every repository is asked on every
  refresh.
- **A repository `info` doesn't list is never read.** gitolite makes a
  missing repository when someone who may create it reads it, and the
  grader's user may create every course's. So a student with no
  repository has no `server/repos/` directory, an empty `head`, and no
  submission.

What a refresh of `.clock/git` does:

- **`info` and `history` are asked again.** Every repository's `state` is
  extracted again, but only the ones pushed to come out different. A
  project with no push keeps its head and its checkout, across runs too.
- **A push to one project's repository** makes only that project's
  checkout again. Anything hung below the other projects (their
  submissions, their grades) stays fresh.
- **A change to `courses.json`** makes `courses.json` again. Every
  course's `config.json` is extracted again, but only the changed
  course's comes out different. So adding a project, or making one
  active, reaches only that course's `projects/` listing. Likewise each
  project's `config.json` is extracted from its course's, and each
  milestone's settings from that, so changing one milestone makes only
  that milestone's files again.

Milestones are a project's `milestones`, or, in the older format, its
two phases as two milestones: `phase1` due at `test_cutoff` and `phase2`
at `code_cutoff`. The `live` milestone (work
pushed after the final deadline) is listed last, with only `prepared/`
and a `milestone.json` holding its name: it has no settings of its own (its tests and weight are every milestone's,
its deadline the final one's). A milestone in `courses.json` called `live`
fails. Deadlines are written `yyyy:MM:dd:HH:mm:ss`, in this machine's
time zone.

A milestone's `prepared/` has a directory for each enrolled student with
a submission (their master's files differ from the project's). It's
self-contained: their code without its tests, the project's overrides and
the milestone's tests. So the staff can copy it anywhere and run the code
that gave the student's results:

```
cp -a MILESTONE/prepared/CSID work     # (-a: make goes by files' times)
chmod -R u+w work                      # products are read-only
make -C work -k TEST.test              # as a run does
```

That's on the files TEST's run was on, but for the other tests' files,
which are there too. What it doesn't have is the machine: the programs
the Makefile runs, the project's docker image if it names a `docker_file`,
and the hardware threads a run is pinned to. How it's made:

- **The commit graded** is the one the first line of
  `commit_id_MILESTONE`, at the head of their master, names, if it names
  one. Otherwise it's the last commit along first parents committed by
  their deadline (the milestone's plus their extension, in whole days).
  For `live` it's their master.
- **The override repository's files go on top**, then the files at the
  top whose extension is one of the project's `test_extensions` are
  removed: the student's tests, and the override's, which are every
  milestone's.
- **What's at the top named like one of the milestone's tests**, whatever
  its extension (a student's own `TEST.result`, say), is removed, as the
  test's run does.
- **The milestone's tests**, its `tests/` (below), are copied in.
- **`prepared_commit`** holds the commit's id and when it was committed.

A milestone's `tests/` holds the files of the tests it runs, named as
the Makefile runs them (`TEST.EXT`, one for each `test_extensions`,
links followed), the ones `test_names` names by either of their names:

- **The override repository's tests**, the names it has a file of for
  every extension.
- **Each student's own**, if they have a submission: their `CSID.EXT`
  files at the last commit on their master, along first parents, made by
  the milestone's deadline (live's: the final one's; extensions are for
  code, not tests), if they're all there. It runs as their alias, three
  digits (`007.EXT`), from the project's `aliases.json`: the one the old
  grader gave them, if its aliases repository
  (`<course>_<project>__aliases`) is there and has them, and otherwise a
  new one, numbered on from the highest (nothing's written back there).
  The chosen tests in `config.json` are given by the old grader's aliases,
  so one read wrongly is another student's test: a file that isn't as the
  old grader writes it (a list of `[csid, alias]` pairs) is a failure.

An override test wins over a student's of the same name.

Runs are kept by what they ran on, so a run, once made, is never out
of date: `projects/P/runs/CSID/COMMIT/OVERRIDE/TEST/HASH/N/` is run N of
test TEST, with its files at HASH (their git object ids, as the
milestone's `test_ids` gives them), on the student's COMMIT with the
override repository's OVERRIDE on top. Every level is a directory made
with `mkdir`, and stays until someone removes it (`rmdir`, `rm -r`).
Milestones that grade the same code share its runs, test by test:
phase2 and live usually grade the same commit, and then the tests they
have in common run once. What moves is a milestone's
`runs/CSID/latest/`, a link per test to its runs on the code the
milestone grades, at the test's version: so `latest/t0/0/outcome` is
the latest result of t0's run 0. When the student pushes, every link
points at other code; when a test's files change, its link points at
their new version; and the runs of what they pointed at stay where they
are: `latest` is a `let`, the runs are values.

The code and test files are read from git through the mount from
outside, so the read isn't recorded. A commit id, or an object id, fixes
the files, whatever else the repository gets later, so code once
prepared stays, even if its commit is pushed away.

A `runner` runs the tests, at every level from `grader/` down, and
reports: `grader/runner` each course's, a course's one milestone, a
project's every milestone's, and a milestone's every student's, several
at once, in one table. A course's is its first milestone with a run to
make: live projects first (their final deadline, their last
milestone's, is ahead), then the others, each the oldest first by final
deadline; in a live project, `live` (what's pushed now) first, then the
other milestones, the oldest first by deadline; in a past one, `live`
last. A project's `"iterations": {"min": 10, "max": 100}` in
courses.json say how many runs of each test it has: up to max (1
without a max), and a `live` whose
every student has min runs of every test is last of all, below every
other milestone of the course. The grader's runner takes CONFIG first
(above). A course's runner, and the grader's, take `-min M` and `-max N` for every project's instead, and `-time
SECS`: rounds, one after another, till SECS are up (a round begun is
finished) or there's nothing to run, a course's milestones found with
nothing to run not looked at again (what's pushed meanwhile, the next
call's). At the grader's, a round is a step of each course's. A call's
start costs what a round doesn't (the container, the mount, the look at
every milestone: a grader's, 35s to advance one assignment a run, 22s of
it the runner's look): rounds share it. A round makes a milestone's next runs, so what's due now goes
first, and when nothing is, past projects are caught up on, a milestone
a round. With nothing to make, it says `nothing to run`. Each is two files: `runner.py`, a module that does
the level's work (`run(here, n)`, its directory and how many runs: it
gives the results, and prints nothing), and `runner`, a program that takes
the arguments, prints and exits. A level's module loads the one below it,
from its template, so a round is one process, whichever level it's started
at (a process per student, most of them with nothing to run, was most of
what a round with nothing to run cost). The work is the student's: `milestones/M/runs/CSID/runner
[-n N]` advances each test by at most a run: of its runs 0 to N-1, it
makes the first that isn't there (so `-n 3` makes run 0, then run 1 when
run again, then run 2), and reads those that are. A run is made by
making its directory below where the test's link points (`mkdir -p "$(realpath -m latest/TEST)/N"`: by its
real path, as the link may point at directories not made yet), reads
`latest/TEST/N/outcome`, and prints how many passed. For one student, or one
milestone, run the runner there. A run already made isn't run again, so
running everything again runs only what's new. Each test runs as the
grader runs it: in a scratch copy of the code, less whatever is
named like the test, with the test's files,
`make -k TEST.test`. That runs in the project's docker image if its
`docker_file` is set: the file is looked for in `grader/docker/` (copy
the grader's in; git ignores it), and the image is named
`grader:<md5 of the file>`, like the grader's, so they share images.
The outcome is `TEST.result`'s first line, or `timeout` if `TEST.time`
says so. A run keeps what the test left (`.ok`, `.out`, `.err`,
`.result`, `.time`) and the first 10K of make's own output. What a run
depends on beyond its directory's names, the project's config.json and
the run maker itself, makes it run again when it changes.

The runner runs several tests at once, on hardware threads held for
them (`runs/…/<n>/(maker)/cpus.py`, which also shows the layout when run by
hand; see Reserving the grader's threads, below). A test needs the project's `cores` threads (default 1; more than
there are is an error, as in the grader). It takes a lock on each, in a
directory that every run on the machine shares
(`$XDG_RUNTIME_DIR/grader-cpus-UID`), so the limit holds across all runs
the way the grader's single semaphore does. The locks are flocks, so a
test that dies lets go. The test is pinned to its threads:
`sched_setaffinity`, or `docker run --cpuset-cpus`. That makes `cores` a
cap, not a promise. The runner reads every outcome at once, each read a
production of its own; a test waits for its threads.

Which threads a test gets follows the hardware, read from `/sys`:

- whole cores (sibling threads) first;
- a lone thread gets a core to itself while one is free;
- all in one L3 group if they fit, the group where they share cores with
  other tests least.

How many threads there are for tests is the grader's formula,
(threads − 1) / `cores`, with the 1 depending on what makerfs was given.
The threads are its affinity:

- **Some of the machine's threads (a partition):** it keeps one core of
  them for itself (makerfs, git, preparing code), and tests share the
  rest.
- **All of them:** it shares them with whatever else runs, so tests leave
  as many threads as are busy (measured from `/proc/stat` between a
  waiting test's looks, a quarter second at least; rounded up, at least
  1, not counting the tests already running). Not the load average: it
  counts processes waiting on a file system as running, and a run's
  hundreds of tests waiting on makerfs (for their code, say) made an idle
  machine look full, so tests went one at a time.

Every student's repository is probed on a refresh, but cloned again only
if it moved. Then every milestone's `prepared/` for that student is made
again, and only those whose commit changed come out different: a push
after a deadline changes `live`, not the milestones already past. Push
times aren't consulted: a commit's own date decides.

Enrollment has a clock of its own, `.clock/dropbox`, since the dropbox is
outside the tree too. Its reader is cheap (a directory of small files),
so `enrollment.json` is its own probe. Its rules:

- only regular `.pub` files count;
- each must be owned by its student, or by the user running makerfs (who
  can drop a key for a student), or the course fails;
- a course with no dropbox directory fails, rather than having no
  students. An empty enrollment would unenroll everyone.

It's looked at when `.clock/dropbox` is refreshed (`touch MOUNT/.clock/dropbox`, or
`--refresh dropbox`).

What a refresh of `.clock/dropbox` does:

- **A dropped, removed or replaced key** makes the course's
  `enrollment.json` again, and lists `students/` again. Every student's
  file is made again, but only the students who were added, dropped, or
  given a new key come out different. No git probe runs.

A setting is read through a unit as narrow as what reads it. A project's
`config.json` holds all its settings, every milestone's and every
extension too, so what reads it is made again when any of them changes.
So its slices are units of their own:

- **A test's run** reads `docker_file` and `cores`, not `config.json`.
  An extension, a new deadline or a reweighted milestone runs no test
  again.
- **What checks code out** (a milestone's `tests/`, `test_ids`, a
  `prepared/CSID/`, a run's `code/` and `files/`) reads
  `test_extensions`.
- **A student's `prepared/CSID/`** reads their own deadline,
  `deadlines/CSID`, not `milestone.json` or `enrollment.json`. An
  extension for one student, or one more enrolled, makes again only
  theirs.

Each slice is cheap to make again, and comes out the same unless what it
holds changed, so early cutoff stops there. What lists every student
(`prepared/`'s list, `commits`) still reads them all, as it must.

## Reserving the grader's threads

On a machine of its own, the grader can have its threads to itself
without running as root: root divides the machine once (systemd, cgroups
v2), and the grader runs as an ordinary user in its part. On a
12-core, 24-thread machine whose sibling threads are N and N+12
(`lscpu -e`), keeping two cores, 4 threads, for everyone else:

```
# everyone else: cores 0-1
systemctl set-property system.slice AllowedCPUs=0-1,12-13
systemctl set-property user.slice   AllowedCPUs=0-1,12-13
systemctl set-property init.scope   AllowedCPUs=0-1,12-13

# /etc/systemd/system/grader.slice: the grader, cores 2-11
[Slice]
AllowedCPUs=2-11,14-23

# /etc/systemd/system/grader.service: makerfs, as its user
[Service]
User=...
Slice=grader.slice
ExecStart=.../makerfs ... WORKSPACE
```

Divide on whole cores, or the two parts share some. makerfs then keeps
core 2 (threads 2 and 14: the first core of the smallest L3 group) for itself, and runs tests on
the other 18 threads. Starting and stopping the service without root
takes a sudoers line or a polkit rule.

Docker's containers are started by its daemon, in its cgroup (in
`system.slice`, cores 0-1 above), not the grader's. Write `grader.slice`
into `grader/cgroup_parent` (git ignores it) and they're started in the
grader's part (`docker run --cgroup-parent`), or set `cgroup-parent` in
`/etc/docker/daemon.json`. Note that being in the `docker` group is as
good as root.

## The stand-in server

The tests don't use a real server. `test/remotes`, mounted as
`remotes/` beside the template, stands in for one: its maker makes a bare git repository per directory
in `remotes/(maker)/data`, laid out like a real one (`courses_config`,
`os101_p1`, `os101_p1_alice`, `os101_p1__override`, …), with one commit
on master holding that directory's files, and the `info` and `history`
the grader asks for (leaving out the repositories named in
`remotes/(maker)/unlisted`). A directory holding `@<date>/`
directories gets a history instead: one commit per snapshot, in order,
made at its date, for what reads commit dates (`prepared/`).
`grader/registry` points at it, as `remotes/courses_config`. Some
details:

- **Pushing** is editing `remotes/(maker)/data` through the mount. Edit
  files that are already there: a new directory isn't seen, since
  listings of source directories aren't tracked (see makerfs's
  [limits](makerfs/DESIGN.md#prototype-limits-v0)).
- **The URLs go through the mount** (`file://$MAKERFS_MOUNT/remotes/…`).
  A product's directory in the store is renamed whenever the product
  changes, so a URL into the store would break.
- **Git's reads aren't recorded.** Git reads the stand-in from outside any
  view, so the grader isn't stale when it changes. As with the real
  server, only a refresh of `.clock/git` makes it look.
- **The commits are reproducible**, with a fixed author and dates. The
  same files always make the same commit, so rebuilding an unchanged
  repository doesn't look like a push.

## Practical points

The template's makers show two:

- **They run git in a repository (`--git-dir=.`, in a clone, which is a
  product: the store's copy) or in their scratch space in the store,**
  never elsewhere in the mount. Otherwise git would look for a
  repository in every directory above, asking each maker for a `.git`.
- **A product should be the same bytes when nothing changed,** or early
  cutoff can't work. A clone's `.git` differs every time, so checkouts
  have none: `checkout-index` from a scratch index
  (which, laying an override on a student's code, replaces their link
  with its file, and writes nothing through a link). JSON is written with its keys sorted
  (`json.dumps(…, sort_keys=True)`), so they come out in a stable order.

A first `ls` is quick wherever a directory's names are cheap to find
(a stat makes nothing: see [Reading](makerfs/DESIGN.md#reading)). In three it can't be:
a milestone's `tests/` (students' tests are named by alias, and the
aliases depend on who submitted), its `prepared/` (each student's commit
to grade), and a run, whose list reads `tests/`. Their names come from
the students' repositories, so listing them fetches. `grader/warm`, run
in the mount (by cron, say), makes them ahead of time: it refreshes the
clocks and lists every milestone's `tests/`, `prepared/` and `runs/`,
which prepares nothing and runs no test, and makes again only what
changed.
