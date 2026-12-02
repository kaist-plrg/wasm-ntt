"""Which upstream commit a Wasm test corpus is extracted from.

The extraction scripts read the official test suite of WebAssembly/spec. It
has to be the suite of the commit that the reference interpreter under
p4spec/lib/interface-wasm/interpreter/ was taken from, so that the tests and
the interpreter that replays them agree.

A source root is one of:
- a directory inside a git checkout of WebAssembly/spec (its HEAD is the
  source commit), or
- a directory inside a copy of the upstream test/ directory that carries
  UPSTREAM.json: the commit, the sha256 of every upstream file, and the
  sha256 of every file the project added to the copy.
"""

from __future__ import annotations

import hashlib
import json
import pathlib
import subprocess

BASELINE_COMMIT = "04931610158e1ae1c69a3abf49e73984c0d4ddaf"
RECORD_NAME = "UPSTREAM.json"


class SourceError(Exception):
    pass


def _sha256(path: pathlib.Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _find_record(source_root: pathlib.Path) -> pathlib.Path | None:
    for directory in (source_root, *source_root.parents):
        candidate = directory / RECORD_NAME
        if candidate.is_file():
            return candidate
    return None


def _from_record(source_root: pathlib.Path, record_path: pathlib.Path) -> dict[str, object]:
    record = json.loads(record_path.read_text(encoding="utf-8"))
    record_root = record_path.parent
    inside = source_root.relative_to(record_root).as_posix()
    prefix = "" if inside == "." else inside + "/"

    def under_source(files: dict[str, str]) -> dict[str, str]:
        return {name: digest for name, digest in files.items() if name.startswith(prefix)}

    upstream = under_source(record["upstream_files"])
    project = under_source(record["project_files"])
    changed = sorted(
        name
        for name, digest in {**upstream, **project}.items()
        if not (record_root / name).is_file() or _sha256(record_root / name) != digest
    )
    unrecorded = sorted(
        path.relative_to(record_root).as_posix()
        for path in source_root.rglob("*.wast")
        if path.relative_to(record_root).as_posix() not in upstream
        and path.relative_to(record_root).as_posix() not in project
    )
    return {
        "source_kind": "copy with " + RECORD_NAME,
        "source_commit": record["commit"],
        "source_dirty": bool(changed or unrecorded),
        "source_changed_files": changed + unrecorded,
        "project_files": sorted(name[len(prefix):] for name in project),
    }


def _from_git(source_root: pathlib.Path) -> dict[str, object] | None:
    def git(*args: str) -> subprocess.CompletedProcess:
        return subprocess.run(
            ["git", "-C", str(source_root), *args],
            check=False,
            capture_output=True,
            text=True,
        )

    head = git("rev-parse", "HEAD")
    if head.returncode != 0:
        return None
    # A directory that git does not track (an untracked copy inside some other
    # repository) says nothing about where its files came from.
    if not git("ls-files", "--", ".").stdout.strip():
        return None
    status = git("status", "--porcelain", "--", ".").stdout
    return {
        "source_kind": "git checkout",
        "source_commit": head.stdout.strip(),
        "source_dirty": bool(status.strip()),
        "source_changed_files": [line[3:] for line in status.splitlines()],
        "project_files": [],
    }


def describe(source_root: pathlib.Path) -> dict[str, object]:
    """Provenance of `source_root` for a manifest. The commit is None when the
    directory is neither a recorded copy nor a tracked git directory."""
    source_root = source_root.resolve()
    record_path = _find_record(source_root)
    if record_path is not None:
        return _from_record(source_root, record_path)
    from_git = _from_git(source_root)
    if from_git is not None:
        return from_git
    return {
        "source_kind": "unknown",
        "source_commit": None,
        "source_dirty": None,
        "source_changed_files": [],
        "project_files": [],
    }


def require_baseline(source_root: pathlib.Path) -> dict[str, object]:
    """`describe`, but raise SourceError unless the source is the unchanged
    test suite of BASELINE_COMMIT."""
    provenance = describe(source_root)
    commit = provenance["source_commit"]
    if commit is None:
        raise SourceError(
            f"{source_root}: cannot tell which upstream commit this is "
            f"(no {RECORD_NAME}, not a tracked git directory)"
        )
    if commit != BASELINE_COMMIT:
        raise SourceError(
            f"{source_root}: source commit is {commit}, expected {BASELINE_COMMIT}"
        )
    if provenance["source_dirty"]:
        changed = ", ".join(provenance["source_changed_files"][:5])
        raise SourceError(f"{source_root}: source differs from {commit}: {changed}")
    return provenance


def manifest_fields(
    source_root: pathlib.Path,
    sources: list[pathlib.Path],
    provenance: dict[str, object] | None,
) -> dict[str, object]:
    """Manifest entries that say where a corpus came from. `sources` are the
    .wast files the script read."""
    if provenance is None:
        provenance = describe(source_root)
    project = set(provenance["project_files"])
    names = [path.relative_to(source_root).as_posix() for path in sources]
    project_count = sum(1 for name in names if name in project)
    return {
        "source_root": str(source_root),
        "source_kind": provenance["source_kind"],
        "source_commit": provenance["source_commit"],
        "source_dirty": provenance["source_dirty"],
        "source_file_count": len(names),
        "upstream_source_file_count": len(names) - project_count,
        "project_source_file_count": project_count,
        "project_source_files": sorted(name for name in names if name in project),
    }


def add_source_check_argument(parser) -> None:
    parser.add_argument(
        "--no-source-check",
        action="store_true",
        help=f"do not require the source to be the unchanged upstream commit {BASELINE_COMMIT}",
    )


def checked(source_root: pathlib.Path, no_source_check: bool) -> dict[str, object]:
    return describe(source_root) if no_source_check else require_baseline(source_root)
