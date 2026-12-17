#!/bin/sh
# test/run.sh: the grader's end-to-end tests, on made-up students. $MAKERFS:
# another makerfs to test with (by default, the submodule's, built)
#
#   makers.py    what the template's makers make, and when
#   grading.py   ./run and the rest of the commands: needs podman
#   (cluster.py  schedulers, runners and the database killed at random: make
#                cluster. It takes minutes)
set -eu
top=$(cd "$(dirname "$0")/.." && pwd)
python=$top/.venv/bin/python
[ -x "$python" ] || { echo "test/run.sh: no .venv/ (./setup)" >&2; exit 1; }
export PYTHONPATH="$top/src"
"$python" "$top/test/makers.py"
"$python" "$top/test/grading.py"
