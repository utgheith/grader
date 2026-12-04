# grader

A course grader built on [makerfs](makerfs/README.md): a tree of files
that makes itself. A test's result is made when it's read, and kept until
something it depends on (the student's commit, the test) changes.

```
./setup        # once, and again after a pull: makes this checkout ready
./run          # a round of grading, in a container, for up to 15 minutes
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
| `config.json` | the grader's settings: yours to copy here. It holds secrets, so git ignores it, and it stays out of the tree: `template/runner CONFIG` writes just the server and the dropbox from it into the tree |
| `dropbox` | where its `dropbox_path` points, if it's here: the students' ssh keys |
| `workspace/` | made by `setup`: a ZFS file system with makerfs's store, logs and mount |

## setup

`./setup [--pool POOL] [--quick]` takes these steps. It shows a line for
each, with the details in `setup-out/NAME.out`. It can be run again: what's
there is checked, not made again.

1. **Packages:** Homebrew's (git, python, rustup, mypy, scala-cli, Quint,
   podman), and apt's for what needs root (ZFS, fuse3, uidmap).
2. **Submodules:** `makerfs/` and `tools/`, at the commits this
   repository pins.
3. **`config.json`, the dropbox and the git server:** all three must be
   there, and the server must answer over ssh. `template/registry` and
   `template/dropbox`, the tree's settings, are made empty: the runner
   writes them from `config.json`.
4. **The workspace:** a ZFS file system at `workspace/`, made with
   makerfs's `mzfs` (with sudo). Its tree is `workspace/tree ->
   ../template`.
5. **makerfs:** built and checked (its tests, lint, proofs and models),
   then the grader's own tests and types. `--quick` only builds it.
6. **The image:** `tools/publish --no-push`. The first build takes hours;
   after that, only what changed is built again.
7. **`local.toml`:** mpod's settings: the image, `template/runner
   config.json -time 900`, and the dropbox and `config.json` shared.
8. **`./run`.**

## Testing

```
make -C makerfs e2e          # makerfs's own (it builds the debug makerfs this uses)
test/run.sh                  # the grader's: mounts a copy of template/ beside test/remotes/
MAKERFS=~/src/makerfs test/run.sh                                       # with another makerfs checkout
makerfs/tools/typecheck.sh "$PWD/template" "$PWD/test/remotes"          # the makers' types
```

Never commit `config.json`, ssh keys, or anything about real students:
this repository is public. The tests use made-up students for this reason.
