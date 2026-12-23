#!/usr/bin/env python3
"""Compare the sizes of Common Lisp executables on Linux."""

import argparse
import csv
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

from prepare import HERE, WORK, prepare_dependencies, workspace
from run import LISPS, build_miser, platform_name


PROGRAMS = HERE / "programs"
VARIANTS = {"miser": ("default", "stripped"), "sbcl": ("default", "compressed")}
SHARED_LIBRARIES = {"ecl": "libecl", "sbcl": "libzstd"}
SHA256_ABC = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
STARTUP_RUNS = 7


# MISER_OPTIONS are the :KEEP- options each program needs at stripping level 3.
# ARGS, STDIN and EXPECT make the smoke test that checks the program works.
# STARTUP_ARGS and STARTUP_EXPECT make the timed invocation: it reaches the
# program's own entry point, prints a line and exits without doing real work.
class Program:
    def __init__(self, entry, *, source=None, requires=(), systems=(), setup=None,
                 miser_options=None, args=(), stdin="", expect="",
                 startup_args=(), startup_expect="Usage:"):
        self.entry = entry
        self.source = source and PROGRAMS / source
        self.requires = list(requires)
        self.systems = list(systems)
        self.setup = setup and PROGRAMS / setup
        self.miser_options = miser_options
        self.args = list(args)
        self.stdin = stdin
        self.expect = expect
        self.startup_args = list(startup_args)
        self.startup_expect = startup_expect


SUITE = {
    "hello": Program("miser-bench/hello:main", source="hello/main.lisp",
                     expect="Hello, world!\n", startup_expect="Hello, world!\n"),
    "grep": Program("miser-bench/grep:main", source="grep/main.lisp",
                    requires=["cl-ppcre"], systems=["cl-ppcre"],
                    miser_options="(:keep-all-methods t)",
                    args=["^b+c"], stdin="abc\nbbc\nbc\nxyz\n", expect="bbc\nbc\n"),
    "sha256sum": Program("miser-bench/sha256sum:main", source="sha256sum/main.lisp",
                         requires=["ironclad"], systems=["ironclad/digest/sha256"],
                         miser_options='(:keep-packages ("IRONCLAD"))',
                         args=["{abc}"], expect=f"{SHA256_ABC}  {{abc}}\n"),
    "maxima": Program("cl-user::run", requires=["maxima"], systems=["maxima"],
                      setup="maxima/setup.lisp", args=["--very-quiet"],
                      miser_options="(:keep-compiler t :keep-packages t :keep-all-methods t)",
                      stdin="display2d: false$\nintegrate(x^2, x);\n", expect="x^3/3",
                      startup_args=["--version"], startup_expect="Maxima "),
    "mallet": Program("mallet:main", requires=["mallet"], systems=["mallet"],
                      miser_options="(:keep-compiler t :keep-all-methods t)",
                      args=["{bad}"], expect="missing-else",
                      startup_args=["--version"], startup_expect="Mallet version "),
    "coalton": Program("miser-bench/coalton:main", source="coalton/main.lisp",
                       requires=["coalton"], systems=["coalton"],
                       miser_options="(:keep-compiler t :keep-coalton-compiler t"
                                     " :keep-packages t :keep-all-methods t)",
                       args=["deps/coalton/examples/small-coalton-programs/src/fact-fib.coal"],
                       expect="small-coalton-programs/fact-fib:fib"),
}


class SmokeTestError(RuntimeError):
    """The binary was built, but its example invocation did not pass."""


def size(path):
    return Path(path).stat().st_size


def saved_versions():
    versions = {}
    for path in (HERE / "sizes.tsv", WORK / "sizes.tsv"):
        if path.exists():
            with path.open(encoding="utf-8", newline="") as stream:
                for row in csv.DictReader(stream, delimiter="\t"):
                    if row["status"] in ("ok", "size-only") and row["version"]:
                        versions[(row["implementation"], row["program"], row["variant"])] = row["version"]
    return versions


def shared_library_size(implementation, variant, executable):
    """Measure the implementation-specific library if dynamically linked."""
    library = SHARED_LIBRARIES.get(implementation)
    if library is None or (implementation == "sbcl" and variant != "compressed"):
        return ""
    result = subprocess.run(["ldd", executable], stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, text=True,
                            env=dict(os.environ, LC_ALL="C"))
    if implementation == "sbcl" and result.stdout.strip() in (
            "not a dynamic executable", "statically linked"):
        return ""
    if result.returncode:
        raise RuntimeError(f"Cannot inspect shared libraries for {executable}:\n{result.stdout}")
    for line in result.stdout.splitlines():
        name, arrow, target = line.strip().partition(" => ")
        if arrow and name.startswith(f"{library}.so"):
            if target == "not found":
                raise RuntimeError(f"{executable} requires {name}, but it was not found")
            return size(target.rsplit(" (", 1)[0])
    if implementation == "ecl":
        raise RuntimeError(f"{executable} does not load {library}")
    return ""


def lisp_command(implementation, caches, file):
    command, load = LISPS[implementation]
    if implementation == "miser":
        executable = caches / "build/miser"
        if not executable.exists():
            executable = HERE.parents[1] / "build/miser"
        command = [executable, *command[1:]]
    return [*command, load, file]


def run_lisp(command, root, env, log, timeout):
    with log.open("ab") as output:
        subprocess.run(command, cwd=root, env=env, stdin=subprocess.DEVNULL, stdout=output,
                       stderr=subprocess.STDOUT, timeout=timeout, check=True)
    version = ""
    for line in log.read_text(errors="replace").splitlines():
        if line.startswith("BENCH-VERSION "):
            version = line.split(" ", 1)[1].partition(" (built on ")[0]
    return version


def c_compiler_size(name, timeout):
    driver = shutil.which(name)
    if driver is None:
        raise RuntimeError(f"Cannot find ECL's configured C compiler: {name}")
    files = {Path(driver).resolve()}
    # GCC reports a separate cc1 executable; Clang has an integrated frontend.
    backend = subprocess.check_output(
        [driver, "-print-prog-name=cc1"], text=True, timeout=timeout
    ).strip()
    if backend == "cc1":
        version = subprocess.check_output([driver, "--version"], text=True, timeout=timeout)
        if "clang" in version.lower():
            return size(driver)
    if not backend or not (backend_path := shutil.which(backend)):
        raise RuntimeError(f"Cannot locate the compiler backend reported by {driver}")
    files.add(Path(backend_path).resolve())
    return sum(size(file) for file in files)


def self_size(implementation, caches, log, timeout):
    """Measure the Lisp executable and ECL's external C compiler separately."""
    command = lisp_command(implementation, caches, PROGRAMS / "self.lisp")
    with log.open("ab") as output:
        result = subprocess.run(command, stdin=subprocess.DEVNULL, capture_output=True,
                                text=True, timeout=timeout, check=True)
        output.write(result.stdout.encode())
    lines = result.stdout.splitlines()
    files = {line.split(" ", 1)[1] for line in lines
             if line.startswith("BENCH-FILE ")}
    if not files:
        raise RuntimeError("The Lisp reported no files")
    dependency = ""
    if implementation == "ecl":
        compiler = next((line.removeprefix("BENCH-CC ") for line in lines
                         if line.startswith("BENCH-CC ")), "")
        if not compiler:
            raise RuntimeError("ECL did not report its C compiler")
        dependency = c_compiler_size(compiler, timeout)
    return sum(size(file) for file in files), dependency


def check(program, executable, root, scratch):
    """Run the smoke test once, then return the median startup time in ms."""
    (scratch / "abc").write_text("abc")
    (scratch / "bad.lisp").write_text("(defun f (x)\n  (if x (progn 1 2)))\n")
    names = {"{abc}": str(scratch / "abc"), "{bad}": str(scratch / "bad.lisp")}
    args = [names.get(arg, arg) for arg in program.args]
    expect = program.expect
    for name, value in names.items():
        expect = expect.replace(name, value)
    result = subprocess.run([executable, *args], cwd=root, input=program.stdin,
                            capture_output=True, text=True, timeout=120)
    if expect.lower() not in result.stdout.lower():
        raise SmokeTestError(f"Unexpected output from {executable} (status {result.returncode}):\n"
                             f"{result.stdout}{result.stderr}")
    samples = []
    for sample in range(STARTUP_RUNS + 1):
        start = time.perf_counter()
        result = subprocess.run([executable, *program.startup_args], cwd=root,
                                stdin=subprocess.DEVNULL, capture_output=True, text=True,
                                timeout=120)
        elapsed = (time.perf_counter() - start) * 1000
        if program.startup_expect not in result.stdout + result.stderr:
            raise SmokeTestError(f"Unexpected startup output from {executable} "
                                 f"(status {result.returncode}):\n{result.stdout}{result.stderr}")
        if sample:
            samples.append(elapsed)
    return round(statistics.median(samples), 2)


def measure_launch(program, executable, root, log):
    with tempfile.TemporaryDirectory(prefix="miser-sizes-") as scratch:
        try:
            return check(program, executable, root, Path(scratch)), "ok"
        except (SmokeTestError, subprocess.TimeoutExpired) as error:
            with log.open("a", encoding="utf-8") as output:
                output.write(f"Smoke check failed: {error}\n")
            return "", "size-only"


def build(implementation, name, variant, caches, out, timeout, log, *,
          reuse=False, versions=None):
    program = SUITE[name]
    root = workspace(implementation)
    root.mkdir(parents=True, exist_ok=True)
    deps = prepare_dependencies(program.requires, implementation)
    executable = out / (name if variant == "default" else f"{name}-{variant}")
    prior_version = (versions or {}).get((implementation, name, variant))
    if not prior_version and versions:
        prior_version = next((version for (host, _, _), version in versions.items()
                              if host == implementation), "")
    if reuse and executable.is_file() and prior_version:
        shared = shared_library_size(implementation, variant, executable)
        launch_ms, status = measure_launch(program, executable, root, log)
        return prior_version, size(executable), shared, launch_ms, status
    executable.unlink(missing_ok=True)
    cache = caches / f"{implementation}-fasl"
    cache.mkdir(exist_ok=True)
    env = os.environ.copy()
    env.update(BENCH_OUTPUT=str(executable), BENCH_VARIANT=variant, BENCH_ENTRY=program.entry,
               BENCH_SOURCE=str(program.source or ""), BENCH_SYSTEMS=" ".join(program.systems),
               BENCH_SETUP=str(program.setup or ""), BENCH_DEPS=" ".join(deps),
               BENCH_TOOLS=f"{caches}/", BENCH_CACHE=f"{cache}/",
               BENCH_MISER_OPTIONS=program.miser_options or "")
    command = lisp_command(implementation, caches, PROGRAMS / "build.lisp")
    version = run_lisp(command, root, env, log, timeout)
    if not executable.exists():
        raise RuntimeError(f"No executable at {executable}")
    # ECL's executable is copied from ASDF's output directory.
    executable.chmod(0o755)
    shared = shared_library_size(implementation, variant, executable)
    launch_ms, status = measure_launch(program, executable, root, log)
    return version, size(executable), shared, launch_ms, status


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lisp", action="append", choices=[*LISPS, "all"],
                        help="repeat to compare implementations (default: miser)")
    parser.add_argument("--timeout", type=int, default=3600, help="seconds per build")
    parser.add_argument("--reuse", action="store_true",
                        help="reuse existing binaries, building only missing or unrecorded ones")
    parser.add_argument("names", nargs="*", metavar="NAME", help=", ".join(["lisp", *SUITE]))
    args = parser.parse_args()
    for name in args.names:
        if name not in ["lisp", *SUITE] or args.names.count(name) > 1:
            parser.error(f"Unknown or repeated program: {name}")
    selected = args.lisp or ["miser"]
    implementations = LISPS if "all" in selected else dict.fromkeys(selected)
    system = platform_name()
    os.environ.pop("MISER_PRELOAD", None)
    versions = saved_versions()
    out_root = WORK / "sizes"
    out_root.mkdir(parents=True, exist_ok=True)
    failed = False
    results = WORK / "sizes.tsv"
    with results.open("w") as output:
        table = csv.writer(output, delimiter="\t", lineterminator="\n")
        table.writerow(["implementation", "program", "variant", "status", "version",
                        "bytes", "dependency_bytes", "launch_ms", "miser_commit", "platform"])
        for impl in implementations:
            executable = LISPS[impl][0][0]
            if impl != "miser" and not shutil.which(executable):
                print(f"{impl}: not executable: {executable}", flush=True)
                failed = True
                continue
            out = out_root / impl
            if not args.reuse:
                shutil.rmtree(out, ignore_errors=True)
            out.mkdir(exist_ok=True)
            with tempfile.TemporaryDirectory(prefix="miser-sizes-") as directory:
                caches = Path(directory)
                try:
                    revision = ""
                    if impl == "miser":
                        current = HERE.parents[1] / "build/miser"
                        if args.reuse and current.is_file():
                            reported = subprocess.check_output([current, "--version"], text=True).strip()
                            expected = subprocess.check_output(
                                ["git", "rev-parse", "HEAD"], cwd=HERE.parents[1], text=True
                            ).strip()
                            if reported == f"miser {expected}":
                                revision = expected
                        if not revision:
                            revision = build_miser(caches)
                except (OSError, RuntimeError, subprocess.CalledProcessError) as error:
                    parser.error(f"Cannot build the selected Miser revision: {error}")
                for name in args.names or ["lisp", *SUITE]:
                    for variant in ("default",) if name == "lisp" else VARIANTS.get(impl, ("default",)):
                        print(f"{impl} / {name} / {variant}:", flush=True)
                        log = WORK / f"sizes-{impl}-{name}-{variant}.log"
                        log.write_bytes(b"")
                        try:
                            if name == "lisp":
                                bytes_, dependency = self_size(impl, caches, log, args.timeout)
                                version, launch_ms, status = "", "", "ok"
                            else:
                                version, bytes_, dependency, launch_ms, status = build(
                                    impl, name, variant, caches, out, args.timeout, log,
                                    reuse=args.reuse, versions=versions
                                )
                            print(f"  {bytes_ / 1e6:.1f} MB" +
                                  (f" (launch unavailable; see {log})" if status == "size-only"
                                   else ""),
                                  flush=True)
                        except (OSError, ValueError, RuntimeError,
                                subprocess.SubprocessError) as error:
                            print(f"  FAILED: {error}; see {log}", flush=True)
                            status, version, bytes_, dependency, launch_ms = "failed", "", "", "", ""
                            failed = True
                        if status in ("ok", "size-only") and version:
                            versions[(impl, name, variant)] = version
                        failed |= status != "ok"
                        table.writerow([impl, name, variant, status, version, bytes_, dependency,
                                        launch_ms, revision, system])
                        output.flush()
    print(f"\nSizes: {results}")
    print(results.read_text(), end="")
    return int(failed)


if __name__ == "__main__":
    sys.exit(main())
