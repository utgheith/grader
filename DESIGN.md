# The grader

Two halves, which share only a database:

- **Schedulers** work out what's to be run: from the git server, the dropbox,
  the time, and the results there are. A scheduler makes the list, puts it in the database in
  place of the one there, and exits.
- **Runners** take runs off the list, make them, and put what came of them in
  the database. A runner stays up for as long as there's work for it.

Neither needs the other to be there. Runners come and go with the load;
one scheduler is enough, and a second is for when the first is gone.

```
git server ─┐                                  ┌─ runner ─ a container per run
dropbox ────┼─ scheduler ─ list ─┐   ┌─ claims ─┼─ runner
the time ───┘      │             database       └─ runner
                   │             │     └─ results ─ grader results
                   └─ results ───┘
```

## The world

The courses come from a gitolite server, laid out like this:

- **The registry** is the repository `courses_config`. Its `courses.json`
  maps each course to `{active, image, image_version, projects: {NAME: {active, …}}, …}`.
- **Each project has a repository**, `<course>_<project>`, holding its
  starting code. Students' are `<course>_<project>_<csid>`, the staff's tests and
  Makefiles `<course>_<project>__override`.
- **Enrollment comes from the dropbox**, a directory on the scheduler's machine
  where students drop their ssh keys, `<dropbox>/<course>/<csid>.pub`.
- **Only active courses and active projects** are considered.
- **Everything is read from branch `master`.**

Which server and which dropbox is in the grader's `config.json`. Two things are read from it:
`gitolite` (`user`, `host`, `port`) and `dropbox_path`. Nothing else of it
is read or kept, since the file holds secrets.

## The scheduler

`grader schedule` takes these steps, and exits:

1. **Its tree is brought up to date** ([tree.py](src/tree.py)). `work/tree` has a
   copy of `template/`, of which only files that differ are written, and the two settings
   (`registry`, `dropbox`). Its clocks (`clock/git`, `clock/dropbox`) are
   touched, so the server and the dropbox are looked at again.
2. **[todo.py](src/todo.py) is run in it, under [makerfs](makerfs/README.md).** It reads each
   milestone's `wanted`, and makerfs makes again what that depends on and
   has changed.
3. **The list is worked out:** what's wanted, less what has a result, in order.
4. **The commits it needs are pinned** in `work/hub`.
5. **The list replaces the one in the database.**

With `--dry-run` it stops after the third, and says how many runs of each milestone there are.

It keeps nothing it can't make again. So it can be killed at any point, or run twice at
once in two places. In one place, the second waits for the first (`work/lock`).

### The tree

Each level's maker is in its place in the template. Where a level has one
directory per thing (course, project, student, milestone, repository),
it's a template, and the maker knows which thing it's making from its
variable (`$course`). What the tree has, once made:

```
registry, dropbox          settings
base                       the server's URL
dropbox_path               the dropbox
registry.head              courses_config's commit (from server/)
courses.json               its courses.json, at that commit
server/
  info                     its repositories (ssh info; reads clock/git)
  history                  `repo sha` per repository (ssh history)
  repos/os101_p1/          one per repository info lists
    state                  its commit in history, `unlisted`, or `unknown`
    head                   its master's commit
courses/os101/             one per active course
  config.json              the course's own entry in courses.json
  image, image_version     the image its tests run in; raised, all of them run again
  enrollment.json          from the dropbox (reads clock/dropbox): {csid: key}
  students/CSID            their ssh key
  projects/p1/             one per active project
    head, git/             os101_p1's commit, and a bare clone with it
    checkout/              its files at that commit
    override.head, override.git/  os101_p1__override's (empty: none)
    config.json            the project's own entry in the course's config.json
    test_extensions, cores settings in that: the threads a test is given (empty: 1)
    aliases.json           {csid: alias}: the names students' tests run as
    submissions/CSID/      one per enrolled student
      head, git/           os101_p1_CSID's commit (empty: none), and a bare clone with it
    milestones/phase1/     one per milestone, and live
      milestone.json       its settings
      deadline, weight, extensions, test_names  each from that
      tests/               the files of its tests, TEST.EXT
      deadlines/CSID       each student's, extension added, as a time
      prepared/CSID/       their code, the overrides and the tests
      prepared/commits     a line per student: CSID, and the commit graded
      wanted               all there is to know to run its tests
```

**The server is asked as little as it can be:**

- **A look is two ssh calls**, `info` (gitolite's) and `history` (a
  command the server adds: each repository's head as of its last push).
- **A repository `history` doesn't list** (not pushed to since the server
  started keeping it, so unchanged) is asked with `git ls-remote` once.
  If `history` fails or lists nothing, every repository is asked at every look.
- **A repository `info` doesn't list is never read.** gitolite makes a
  missing repository when someone who may create it reads it, and the
  grader's user may create every course's.

**A push makes again only what it reaches.** Every repository's `state` is
extracted again, but only the ones pushed to come out different, and only what read
those is made again. A repository is cloned again only if it moved. For the
same reason a setting is read through a unit as narrow as what reads it: `cores`
is a product of its own, so what reads it isn't made again when a deadline
moves; a student's `prepared/` reads their own deadline, so an extension makes
only that student's again.

**Enrollment has a clock of its own.** Only regular `.pub` files count. Each
must be owned by its student, or by the user running the scheduler (who can drop
a key for a student), or the course fails. A course with no dropbox directory
fails too, rather than having no students.

### Milestones

Milestones are a project's `milestones`, or, in the older format, its
two phases as two milestones: `phase1` due at `test_cutoff` and `phase2`
at `code_cutoff`. There's one more, `live`: the work as it is now, with every
milestone's tests. Deadlines are written `yyyy:MM:dd:HH:mm:ss`, in the
scheduler's time zone.

**The commit graded** is the one the first line of `commit_id_MILESTONE`, at
the head of the student's master, names, if it names one. Otherwise it's the last
commit along first parents committed by their deadline (the milestone's plus
their extension, in whole days). For `live` it's their master. Push times
aren't consulted: a commit's own date decides. Someone whose master's files
are the project's has no submission.

**A milestone's tests** are those `test_names` names, by either of their names:

- **The override repository's**, the names it has a file of for every
  extension in `test_extensions`.
- **Each student's own**, if they have a submission: their `CSID.EXT`
  files at the last commit on their master, along first parents, made by
  the milestone's deadline (live's: the final one's; extensions are for
  code, not tests), if they're all there. It runs as their alias, three
  digits (`007.EXT`), from the project's `aliases.json`: the one the old
  grader gave them, if its aliases repository
  (`<course>_<project>__aliases`) has them, and otherwise a new one, numbered
  on from the highest. An aliases file that isn't as the old grader writes it is
  a failure: read wrongly, a chosen test would be another student's.

An override test wins over a student's of the same name.

**`prepared/CSID/`** is all it takes to build and test their work, so a copy can be
taken anywhere (`grader tree cp -a …`). It's their commit; the override's files on top; less what's
a test's, the student's or the override's; and the milestone's tests.
`prepared_commit` says which commit it is, and when it was committed. Runners don't
use it: they make the same from git, as the tests check.

### The order

Each course's first milestone with a run to make gets a run more of each of
its tests; then the next course's does; and so on, round after round.

- **Live projects are first** (their last deadline is ahead), then the rest,
  each the oldest first by final deadline.
- **In a live project, `live` is first,** then its other milestones, the oldest first.
  In a past one, `live` is last.
- **A project's `"iterations": {"min": 10, "max": 100}`** say how many runs of
  each test there are to be: up to max (1 without one). A `live` whose every
  student has min runs of every test is last of all.

So what's due now is run first, and when nothing is, past projects are
caught up on. A round is a *batch*: within one, the order is the runners' to choose.

### The hub

Runners get code from git, not from the tree. `work/hub` has a repository per project,
with each commit the list needs as a ref, `refs/pin/COMMIT`. Each job says
where to fetch it from. A pin goes once neither this list nor the one before
needs it. A scheduler on another machine has a hub of its own, and its list says so.

## A run

A run's name is all that decides what comes of it:

```
os101_p1/alice/COMMIT-OVERRIDE/TEST-IDS-IMAGEVERSION-N
```

COMMIT is the student's, OVERRIDE the override repository's (`none`), IDS the object ids of the test's
files, N which of its runs it is. So a result is never out of date. What moves is which names a
milestone wants: a push, a changed test, or an extension makes it want others,
and those it already has are used. Milestones that grade the same code share
its runs, as do the same commit before and after a change that's undone.

The image itself isn't in the name, only `image_version`: an image built again, with a tool
fixed, doesn't by itself have a semester's tests run again.

## The database

[schema.sql](src/schema.sql) has the tables, and [db.py](src/db.py) nearly all the SQL.

| Table | A row is |
|---|---|
| `list` | (one row) when the world was looked at for the list there is, and the next deadline |
| `todo` | a run that's wanted: what it needs, where it's in line, and who's on it |
| `milestones` | a milestone, and what's wanted of it: so results can be shown without a tree |
| `results` | a run that was made: how it went, where, and how long it took |
| `files` | a file a run left |

- **The list is replaced, not added to,** in one transaction: rows are added, reordered and removed, and
  who's on what isn't touched. An older look at the world doesn't replace a
  newer one's. A place that couldn't be read keeps its rows.
- **`available_at` is all there is to a claim.** A runner takes the first row
  whose time has passed (`for update skip locked`, so no two get the same), sets it a
  minute ahead, and renews it during the run. If the runner dies, the time
  passes, and the row is anyone's.
- **A run that couldn't be made** (not one that failed its test: that's a
  result) has it set further ahead each time, up to 10 minutes, with why. It's
  never given up on, as what's wrong may be a machine.
- **A result and its row's removal are one transaction.** A slow runner can have its run made
  twice: the first result is kept.
- **Only the database's clock counts** for all of this.

## A runner

[runner.py](src/runner.py) makes a run at a time:

1. It finds the first run that it has the image and the threads for; of a batch, one of the code it
   has just prepared, if there's one.
2. It waits for that many threads, then takes the first such run.
3. It fetches the commits it doesn't have into this machine's mirror, prepares
   the code (once per machine), and fills a directory: the code, less what's
   named like the test, and the test's files.
4. It runs `make -k TEST.test` there, in a container of the class's image.
5. It puts in the database the outcome (`TEST.result`'s first line, or `timeout` if
   `TEST.time` says so), what the test left (`.ok`, `.out`, `.err`, `.result`,
   `.time`), and the first 10K of what make said.

**The container** has no network and no capabilities, and sees its own directory. The
git work and the database are outside it. A container outlives a runner that's killed,
so each runner removes those of this machine's runners that are gone.

**A commit is compiled about once on each machine,** if the image has `ccache`: it's
put in front of `gcc` and `g++`. Only runs of the same code in the same image share a
cache, as a test can write what it likes in it. One that hasn't been used for a day is removed.

**A runner can want fewer runs than the list does.** The scheduler wants up to
`iterations.max` of each test on a student's code; `--runs N` has a runner take only
runs 0 to N-1 (a run's number ends its name), and leave the rest to other runners.
Nor does it end the scheduler's goal: the next list still has them. Run both
periodically: the scheduler sets the goals from what there is, and each runner does what it can of them.

**A runner that finds its row gone, or another's, stops.** TERM has it give its
run back at once.

### Threads

Runs go at once on hardware threads held for them ([cpus.py](src/cpus.py); run
by hand, it shows the layout). A test needs its project's `cores` threads, and is pinned to
them. Each has a lock, in a directory every runner of the user's on the machine shares
(`$XDG_RUNTIME_DIR/grader-cpus-UID`), so the limit holds however many runners
there are. They're flocks, so a runner that dies lets go. Which threads a test gets
follows the hardware:

- whole cores (sibling threads) first;
- a lone thread gets a core to itself while one is free;
- all in one L3 group if they fit, the group where they share cores with
  other tests least.

How many there are for tests depends on what the runner was given:

- **Some of the machine's threads (a partition):** one core of them is kept
  for the runners' own work (git, preparing code), and tests share the rest.
- **All of them:** tests leave as many as are busy with something else, at least one.
  Busy is measured, from `/proc/stat`: the load average counts processes
  waiting on a file system as running.

To give runners a partition without running them as root, root divides the machine once. On a
12-core, 24-thread machine whose sibling threads are N and N+12 (`lscpu -e`),
keeping two cores for everyone else:

```
systemctl set-property system.slice AllowedCPUs=0-1,12-13
systemctl set-property user.slice   AllowedCPUs=0-1,12-13
systemctl set-property init.scope   AllowedCPUs=0-1,12-13

# /etc/systemd/system/grader.slice, the runners' services' Slice=
[Slice]
AllowedCPUs=2-11,14-23
```

Divide on whole cores, or the two parts share some.

## The tests

There's no real server in them. [test/server/data](test/server/data) has a directory per
repository, and [push.py](test/push.py) makes each a bare one, with one commit of its files; or, if it has
`@<date>/` directories, a commit for each, made at its date. It writes the `info` and `history` the
grader asks for too. The same files make the same commits, so pushing again
moves only what was changed.

- **[makers.py](test/makers.py)** checks what the tree has, and what's made again after a change.
- **[grading.py](test/grading.py)** checks the commands, `./run` first.
- **[cluster.py](test/cluster.py)** kills, stops and pauses two schedulers, six runners and the
  database at random, while there are pushes, deadlines and changes.

The last two compare every result with [the same test run by hand](test/expected.py), on a copy of `prepared/`.

## Lessons

- **makerfs can't run rootless podman,** as its filter needs `no_new_privs`, with
  which `newuidmap` fails. So tests run in runners, not in makers.
- **Git run where there's no repository looks in every directory above,** and
  asks each maker for a `.git`. So every git here is given its `--git-dir`.
- **A product should be the same bytes when nothing changed,** or what
  reads it is made again for nothing. So checkouts have no `.git`, and JSON is
  written with its keys sorted.
- **What makers import is theirs.** A `PYTHONPATH` of the caller's, if it's
  relative, is looked up in the tree, and asks for a product. The scheduler
  drops it.

## Not done

- **More than one machine** hasn't been tried: the database has been reached over TCP, the hubs by
  their paths.
- **Rights.** Schedulers and runners are the same database user, who can do anything.
- **Starting and stopping runners with the load.** `grader status` says how many
  threads the free work needs, by image; nothing acts on it.
- **Removing what's old.** A runner's mirrors and prepared code, and results no milestone
  wants, stay. The first two can be removed when no runner's there.
