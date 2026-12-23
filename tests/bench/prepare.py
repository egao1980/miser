"""Resolve a benchmark's source pins and prepare its private checkouts."""

from functools import lru_cache
from pathlib import Path
import re
import subprocess


HERE = Path(__file__).resolve().parent
WORK = HERE.parents[1] / "build" / "bench"


def workspace(implementation):
    return WORK if implementation == "miser" else WORK / implementation


def git(directory, *args, **options):
    return subprocess.run(["git", *args], cwd=directory, check=True, **options)


def checkout(name, url, commit, root):
    if not re.fullmatch("[0-9a-f]{40}", commit):
        raise ValueError(f"{name}: expected a full Git commit, got {commit}")
    spec = HERE / "deps" / name
    source = WORK / "deps" / name
    source.mkdir(parents=True, exist_ok=True)
    sparse = spec / "sparse.txt"

    def populate(directory, revision):
        if sparse.exists():
            git(directory, "sparse-checkout", "set", "--no-cone", "--stdin", input=sparse.read_bytes())
        git(directory, "checkout", "-q", "--detach", revision)

    if not (source / ".git").is_dir():
        git(source, "init", "-q")
    head = subprocess.run(["git", "rev-parse", "--verify", "--quiet", "HEAD"],
                          cwd=source, capture_output=True)
    if head.returncode:
        print(f"  Fetching {name} at {commit[:10]}", flush=True)
        options = ["--filter=blob:none"] if sparse.exists() else []
        remotes = git(source, "remote", capture_output=True).stdout.split()
        git(source, "remote", "set-url" if b"origin" in remotes else "add", "origin", url)
        git(source, "fetch", "-q", "--depth=1", *options, "origin", commit)
        populate(source, "FETCH_HEAD")
    elif head.stdout.decode().strip() != commit:
        raise ValueError(f"{source} is at the wrong commit; refetch the dependency")

    # Share Git objects, not ports, generated sources or ASDF installations.
    target = root / "deps" / name
    if not target.exists():
        git(source, "worktree", "add", "-q", "--detach", "--no-checkout", target, commit)
    if git(target, "rev-parse", "HEAD", capture_output=True).stdout.decode().strip() != commit:
        raise ValueError(f"{target} is at the wrong commit; refetch the dependency")
    # An interrupted --no-checkout worktree can have the right HEAD but no
    # index. Restore missing files without overwriting existing ports.
    if not git(target, "ls-files", capture_output=True).stdout:
        populate(target, commit)
    git(target, "diff", "--cached", "--exit-code", "--quiet", commit)
    missing = git(target, "ls-files", "--deleted", "-z", capture_output=True).stdout
    if missing:
        git(target, "checkout-index", "-z", "--stdin", input=missing)
    return target


@lru_cache(maxsize=None)
def port(name, directory, implementation):
    # ASDF's port applies to the concatenated release, not individual modules.
    options = []
    if name == "asdf":
        subprocess.run(["make", "-Bs", "build/asdf.lisp"], cwd=directory, check=True)
        release, expected = (HERE / "deps/asdf/release.txt").read_text().split()
        blob = git(directory, "hash-object", "--no-filters", "build/asdf.lisp",
                   capture_output=True, text=True).stdout.strip()
        if blob != expected:
            raise ValueError(f"ASDF checkout does not reproduce {release}")
        options = ["--directory=build"]
    for patch in sorted((HERE / "deps" / name).glob("*.patch")):
        if implementation not in patch.stem.split("+"):
            continue
        if subprocess.run(["git", "apply", *options, "--reverse", "--check", patch],
                          cwd=directory, stderr=subprocess.DEVNULL).returncode:
            git(directory, "apply", *options, patch)


def prepare(benchmark, implementation):
    if benchmark == "idle":
        return []
    requires = (HERE / "benchmarks" / benchmark / "requires.txt").read_text().split()
    return prepare_dependencies(requires, implementation)


def prepare_dependencies(requires, implementation):
    names = []

    def visit(name):
        if name not in names:
            names.append(name)
            url, commit, *dependencies = (HERE / "deps" / name / "source.txt").read_text().split()
            directory = checkout(name, url, commit, workspace(implementation))
            port(name, directory, implementation)
            for dependency in dependencies:
                visit(dependency)

    visit("asdf")
    for name in requires:
        visit(name)
    return names[1:]
