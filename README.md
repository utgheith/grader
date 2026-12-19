# grader

A course grader. What's to be graded, and from what, is worked out by a tree
of files that makes itself ([makerfs](makerfs/README.md)); the tests are run by
as many runners as there's work for, on any number of machines. All they share
is a PostgreSQL database.

```
./setup        # once, and again after a pull: makes this checkout ready
./run          # grading, all on this machine, for up to 15 minutes
```

## For students

### How your work is graded

Every so often, and at each deadline, the grader looks at what has been
pushed, and lists the tests that are to be run and haven't been. What
happens after you push, simplified:

1. **The grader notices the push.** It asks the git server what changed
   (two cheap calls, however many repositories there are).
2. **Your commit is picked** for each milestone: the last by your
   deadline, or the one you named.
3. **What's missing is listed:** each test on your code that has no
   result yet.
4. **Each test runs on it,** in a container with no network: your commit,
   the course's overrides on top, and the test. Results are kept by your
   commit and the test's version, so the same code and the same test reuse
   them rather than run again.

Things that follow from this:

- A result is reused while both your commit and the test's version are the
  same. Pushing the same commit again runs nothing.
- Your code runs again when a test it's graded by changes, or is added
  (another student's, say): that test runs, on everyone's code, and only
  that test. It also runs again when the project asks for more runs of
  each test.
- Your tests (if the course has you write some) run under an alias, so
  other students' code is tested by them without seeing your name.

The details are in [DESIGN.md](DESIGN.md), and the ideas the tree is
built on in [makerfs's README](makerfs/README.md).

## For TAs

What came of the runs, from any machine that reaches the database:

```
./grader results                                 # a table for each milestone
./grader results os101/p1                        # a project's
./grader results os101/p1/phase1/alice           # a student's: each test, and each run of it
./grader results os101/p1/phase1/alice/t0        # a test's runs: where each ran, and the files it left
```

A table says how many tests passed in each run, of those that have it:

```
== os101/p1/phase1 (3 tests, due 2026:09:08:23:59:59)
student         run 0    run 1
alice             2/3      2/3
bob               0/3      0/3
```

To grade:

| Command | What it does |
|---|---|
| `./run` | all of it, here: the list, then as many runners as this machine has threads for, for up to 15 minutes (`--time SECS`), then the tables |
| `./grader schedule` | just the list: asks the git server and the dropbox, and puts what's to be run now in the database. `--dry-run` only says how many runs of each milestone that would be; with `--now $(date +%s -d 'next saturday')`, how many then, as things are now. With no database yet, it counts every run. `-v` says what's being made, by path: those name students |
| `./grader runner` | runs what's on the list, for ever. Start as many as you like, on any machine; stop any at any time. `--runs N`: of the runs the list wants of each test on a student's code, only the first N. `--idle SECS`: stop once there's been nothing to run for that long, so cron can start it again |
| `./grader status` | how old the list is, what's on it, what's being run, and what couldn't be, and why |

A student's code, as it's graded, with the tests, to take anywhere (on the
machine that has the scheduler's `work/`):

```
./grader tree cp -a courses/os101/projects/p1/milestones/phase1/prepared/alice /tmp/alice
make -C /tmp/alice -k t0.test
```

`./grader tree` runs any command in the tree the list is worked out from, and
makes what it reads: `./grader tree ls courses/os101/projects`, say. Seen
without it, what hasn't been made yet is an empty file that can't be read.

When something's wrong:

- **A run that can't be made** (no such image, no such commit) is tried
  again, later each time, and `./grader status` says why.
- **A course, or a project, that can't be read** (a `courses.json` that's
  wrong, say) is said by `schedule`, with what failed first. What was on its
  list stays there, and the others aren't held up.
- **What a runner says** is in `work/log/`, if `./run` started it.
- [`makerfs/tools/mdeps`](makerfs/README.md) says what something in the tree was
  made from.

## What's here

| Path | What it is |
|---|---|
| `template/` | the tree's makers: the courses, projects, submissions and milestones, from the git server and the dropbox ([DESIGN.md](DESIGN.md)) |
| `src/` | the scheduler, the runner, the results, and the database's tables (`schema.sql`) |
| `grader` | the commands, each `src/COMMAND.py` |
| `run` | `grader run`: all of it on this machine |
| `test/` | the tests, on a made-up git server (`test/server/`) with made-up students |
| `makerfs/` | makerfs, a submodule |
| `tools/` | a submodule: the images the tests run in, one per class |
| `setup` | makes a machine and this checkout ready (below) |
| `bump` | moves `makerfs/` to its branch's head, checks the grader with it, and stages it, to commit (`setup` keeps the pinned commit) |

and, not in git:

| Path | What it is |
|---|---|
| `config.json` | the grader's settings: yours to copy here. It holds secrets: only the git server's address and the dropbox are read from it |
| `local.env` | the database: libpq's settings, a line each |
| `.venv/` | Python 3.15, and what `requirements.txt` says |
| `work/` | this machine's: the scheduler's tree and hub, the runners' mirrors, code and caches, and logs. It can be removed when nothing's running: all of it is made again |

## setup

`./setup [--quick]` shows a line for each step, with the details in
`setup-out/NAME.out`. It can be run again: what's there is checked, not made
again.

1. **Packages:** Homebrew's (git, rustup, uv, podman), and apt's for what
   needs root (uidmap).
2. **Submodules:** `makerfs/` and `tools/`, at the commits this
   repository pins.
3. **`config.json`, the dropbox and the git server:** all three must be
   there, and the server must answer over ssh.
4. **Python:** `.venv/`.
5. **makerfs:** built, and tested (`--quick`: only built).
6. **The database:** the one `local.env` says. Without one, PostgreSQL in a
   container here, `grader-db`, that only this machine can reach.
7. **The grader's tests** (not with `--quick`).

Two things it doesn't do:

- **The classes' images.** Each course's entry in `courses.json` names its
  image, `"image": "NAME"`; `tools/SEMESTER/CLASS/docker NAME` builds it. A runner
  takes only the runs whose image its machine has. Raising the entry's
  `"image_version"` has every test run again; a new image alone doesn't.
- **Scheduling.** `./run` does its own. With runners that stay up, have
  cron run `./grader schedule` every minute or so.

## More machines

- **The database,** on a machine of its own, that only trusted people have
  accounts on: `sudo ./setup-db-server OWNER [USER...]` there. It has PostgreSQL
  listen only on its socket, not even on 127.0.0.1, and take each Unix user as
  the role of that name (`peer`), with no password. OWNER owns the database
  (`grader`); each USER acts as OWNER. For Debian's and Ubuntu's packages.
- **On each other machine,** `./setup-db-client OWNER@HOST` (or USER@HOST). It
  forwards the database's socket over ssh to one only you can reach here
  (`$XDG_RUNTIME_DIR/grader-db/`), as a systemd user service, `grader-db`,
  and writes a `local.env` with no password in it. The ssh key is the
  secret: whoever has it can read and change every result, so give each
  machine its own, and take a machine's out of `authorized_keys` to shut it
  out. It has to work without a prompt. Without `sudo loginctl enable-linger
  $USER`, the tunnel stops when you log out.
- **Runners:** on each, `./setup --runner`, `./setup-db-client`, and the
  classes' images. They fetch the code over ssh from the scheduler's
  machine, so it's told its address:
  `./grader schedule --url ssh://HOST/home/me/grader/work/hub`.
- **Schedulers:** there can be more than one, each with its own `work/`. An older
  look at the world doesn't replace a newer one's list.

This hasn't been tried yet with more than one machine.

## Backups

The results are only in the database; all else can be made again, though
every test would have to be run. With the one `setup` makes:

```
podman exec grader-db pg_dump -U postgres -Fc postgres > grader.dump
podman exec -i grader-db pg_restore -U postgres -d postgres --clean --if-exists < grader.dump
```

With `setup-db-server`'s, on its machine, as OWNER:

```
pg_dump -Fc grader > grader.dump
pg_restore -d grader --clean --if-exists grader.dump
```

## Testing

```
make test                      # the makers, then the commands: test/run.sh
make cluster IMAGE=NAME        # schedulers, runners and the database killed at random (minutes)
make lint                      # ruff, and the types
MAKERFS=~/src/makerfs/target/release/makerfs test/run.sh     # with another makerfs
```

They never use `config.json` or `local.env`: each has a database of its own.
GitHub runs all three on every push and pull request
(`.github/workflows/test.yml`).

Never commit `config.json`, `local.env`, ssh keys, or anything about real
students: this repository is public. The tests use made-up students for this
reason.

## License

The grader is licensed under either of

- the Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE)), or
- the MIT license ([LICENSE-MIT](LICENSE-MIT)),

at your option.

Unless you explicitly state otherwise, any contribution you intentionally
submit for inclusion in the grader, as defined in the Apache-2.0 license,
shall be dual licensed as above, without any additional terms or
conditions.
