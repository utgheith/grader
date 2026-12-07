# grader

A course grader built on [makerfs](makerfs/README.md): a tree of files
that makes itself. A test's result is made when it's read, and kept until
something it depends on (the student's commit, the test) changes.

```
./setup        # once, and again after a pull: makes this checkout ready
./run          # a round of grading, in a container, for up to 15 minutes
```

## For students

### How your work is graded

The grader is a tree of files that makes itself. Nothing is graded
ahead of time: a result is made when someone (the grader's runner, or a
TA) reads it, and kept until something it depends on changes.

What happens after you push, simplified:

1. **The grader notices the push.** It asks the git server what changed
   (two cheap calls, however many repositories there are).
2. **Your submission's `head` changes**, and only yours: other students'
   files aren't touched.
3. **Your code is prepared** for each milestone: your commit, the
   course's overrides on top, and the tests.
4. **Each test runs on it** (in a container, if the project names an
   image). Runs are kept by your commit and the test's version, so the
   same code and the same test reuse them rather than run again.
5. **The milestone points at your latest runs.** Each test's result
   (`pass`, `fail`, `timeout`) is a small file the grader reads.

Things that follow from this:

- A run is reused while both your commit and the test's version are the
  same. Pushing the same commit again runs nothing.
- Your code runs again when a test it's graded by changes, or is added
  (another student's, say): that test runs, on everyone's code, and only
  that test. It also runs again when the project asks for more runs of
  each test.
- Your tests (if the course has you write some) run under an alias, so
  other students' code is tested by them without seeing your name.

The details are in [DESIGN.md](DESIGN.md), and the ideas the system is
built on (lazy evaluation, incremental computation, FUSE, transactions,
model checking, ...) in
[makerfs's README](makerfs/README.md#the-ideas-its-built-on).

## For TAs

The grader's tree, `template/`, is mounted at `workspace/mount` (call
it `G`; in the tests, it's `grader/` there, beside the stand-in server).

Find a student's results:

```
G/courses/COURSE/projects/PROJECT/milestones/MILESTONE/runs/CSID/latest/TEST/0/outcome
cat G/courses/os101/projects/p1/milestones/phase1/runs/alice/latest/t0/0/outcome
```

- `latest/TEST` links to the runs on the code the milestone grades.
- `0/`, `1/`, ...: a test's runs, each with its `outcome` and a `result/`
  directory (its `.out`, `.err`, ...).
- `G/courses/COURSE/projects/PROJECT/submissions/CSID/head`: the commit
  graded.
- Reading a result that isn't made yet makes it (and may run tests): it
  can take a while.

Run the grader, and report:

```
G/courses/os101/projects/p1/milestones/phase1/runner     # every student's, in one table
G/runner CONFIG -time 3600                               # each course's, for an hour (CONFIG: the grader's config.json)
```

- Or `./run`: the grader's runner, in a container, mounted and taken
  down for you (makerfs's
  [mpod](makerfs/README.md#mpod-run-a-script-on-the-mount-in-a-container)).

Pick up new pushes and enrollments:

```
touch G/.clock/git G/.clock/dropbox
```

- `G/warm` does this and lists every milestone, so a first `ls` is quick
  (for cron).

See what's going on:

| Question | Tool |
|---|---|
| What's being made right now? | [`makerfs/tools/mtop`](makerfs/README.md#mtop-whats-being-made) |
| How busy is it? | [`makerfs/tools/mstat`](makerfs/README.md#mstat-rates-like-iostat) |
| Why did this run? What was it made from? | [`makerfs/tools/mdeps`](makerfs/README.md#mdeps-what-a-product-was-made-from) |
| What's in the store, and how big? | [`makerfs/tools/mtree`](makerfs/README.md#mtree-whats-in-the-store) |
| Stop it cleanly | [`makerfs/tools/mstop`](makerfs/README.md#mstop-stop-once-whats-being-made-is-made) |

A failed result reads as an I/O error. Why it failed is in its
production log, under `workspace/store/production_logs/`, and in
`workspace/log`.

Most failures are another's: what reads a failed file fails too, and so
on up. makerfs follows them back to what failed first, and that's the one
to fix:

- `workspace/log` says it: `failed to produce ... , as server/info failed: ...`
- `.status` lists it (`failed_first`), with how many failures came of it.
- When the script mpod runs fails, mpod prints that list:
  ```
  mpod:   what failed first, what caused the most failures first (runner's own output, tracebacks too: workspace/runner.log):
  mpod:     server/info (3 more failed because of it):
  mpod:       the server's info failed: ssh -p 22 git@git.example.com info: Host key verification failed
  mpod:       its log: workspace/store/production_logs/server/info.log
  ```

## What's here

| Path | What it is |
|---|---|
| `template/` | the grader's tree, what makerfs mounts: its makers build the courses, projects, submissions and runs from the git server and the dropbox ([DESIGN.md](DESIGN.md)) |
| `test/` | its end-to-end tests (`test/run.sh`), on a stand-in git server with made-up students (`test/remotes/`) |
| `makerfs/` | makerfs, a submodule: the file system and its tools (mpod, mtop, mdeps, ...) |
| `tools/` | a submodule: the image the tests run in (`docker.io/library/tools:latest`) |
| `setup` | makes a machine and this checkout ready (below) |
| `run` | made by `setup`: makerfs's mpod, as `local.toml` says |
| `bump` | moves `makerfs/` to its branch's head (`main`), checks the grader with it, and stages it, to commit (`setup` keeps the pinned commit) |
| `config.json` | the grader's settings: yours to copy here. It holds secrets, so git ignores it, and it stays out of the tree: `template/runner CONFIG` writes just the server and the dropbox from it into the tree |
| `dropbox` | where its `dropbox_path` points, if it's here: the students' ssh keys |
| `.python/`, `.venv/` | made by `setup`: the makers' Python, and its venv |
| `workspace/` | made by `setup`: a ZFS file system with makerfs's store, logs and mount |

## setup

`./setup [--pool POOL] [--quick]` takes these steps. It shows a line for
each, with the details in `setup-out/NAME.out`. It can be run again: what's
there is checked, not made again.

1. **Packages:** Homebrew's (git, python, rustup, mypy, scala-cli, Quint,
   podman, uv), and apt's for what needs root (ZFS, fuse3, uidmap).
2. **Submodules:** `makerfs/` and `tools/`, at the commits this
   repository pins.
3. **`config.json`, the dropbox and the git server:** all three must be
   there, and the server must answer over ssh. `template/registry` and
   `template/dropbox`, the tree's settings, are made empty: the runner
   writes them from `config.json`.
4. **The workspace:** a ZFS file system at `workspace/`, made with
   makerfs's `mzfs` (with sudo). Its tree is `workspace/tree ->
   ../template`.
5. **makerfs:** first the makers' Python: a CPython of uv's in `.python/`,
   and a venv on it, `.venv/`. It's the grader's own, not the image's (the
   image's `python3` is the students', fixed for the semester); both are in
   this checkout, which the container sees at the same path. Then makerfs,
   built and checked (its tests, lint, proofs and models),
   then the grader's own tests and types. `--quick` only builds it.
6. **The image:** `tools/publish --no-push`. The first build takes hours;
   after that, only what changed is built again.
7. **`local.toml`:** mpod's settings: the image, `template/runner
   config.json -time 900`, and the dropbox and `config.json` shared; and
   makerfs's: the makers' Python, `.venv/bin/python`.
8. **`./run`.**

## Testing

```
make -C makerfs e2e          # makerfs's own (it builds the debug makerfs this uses)
test/run.sh                  # the grader's: mounts a copy of template/ beside test/remotes/ (on .venv/'s Python, if it's made)
MAKERFS=~/src/makerfs test/run.sh                                       # with another makerfs checkout
makerfs/tools/typecheck.sh "$PWD/template" "$PWD/test/remotes"          # the makers' types
```

GitHub runs the type checks and `test/run.sh` on every push and pull
request (`.github/workflows/test.yml`), on the makerfs this repository
pins. While makerfs is private, they need the `MAKERFS_TOKEN` secret: a
token that can read it.

Never commit `config.json`, ssh keys, or anything about real students:
this repository is public. The tests use made-up students for this reason.

## License

The grader is licensed under either of

- the Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE)), or
- the MIT license ([LICENSE-MIT](LICENSE-MIT)),

at your option.

Unless you explicitly state otherwise, any contribution you intentionally
submit for inclusion in the grader, as defined in the Apache-2.0 license,
shall be dual licensed as above, without any additional terms or
conditions.
