# The grader's top. Two files beside (maker)/ are its settings: registry,
# courses_config's URL, and dropbox, the directory with the students' keys
# (absolute, or relative to $HOME).
#
#   base           the server's URL: every repository's is base/NAME
#   dropbox_path   the dropbox's absolute path
#   registry.head  courses_config's commit
#   courses.json   its courses.json, at that commit
import tempfile
from pathlib import Path

from common import clone, git, read


def names() -> list[str]:
    return ["base", "dropbox_path", "registry.head", "courses.json"]


def make(name: str) -> str | bytes:
    match name:
        case "base":
            return read("registry").strip().rsplit("/", 1)[0] + "\n"
        case "dropbox_path":
            return f"{Path.home() / read('dropbox').strip()}\n"
        case "registry.head":
            return read("server/repos/courses_config/head").strip() + "\n"
        case "courses.json":
            # (exactly that commit: not a push since)
            head = read("registry.head").strip()
            with tempfile.TemporaryDirectory() as tmp:
                clone(read("registry").strip(), f"{tmp}/git", head)
                return git(f"{tmp}/git", "show", f"{head}:courses.json")
        case _:
            raise SystemExit(2)


def produce(name: str, out: str) -> None:
    made = make(name)
    Path(out).write_bytes(made if isinstance(made, bytes) else made.encode())
