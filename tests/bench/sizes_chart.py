#!/usr/bin/env python3
"""Draw the standalone executable sizes and launch times from a size TSV."""

import argparse
import csv
from pathlib import Path
import re
from xml.sax.saxutils import escape

from prepare import HERE, WORK


HOSTS = {
    "miser": ("Miser", "#d34e39"),
    "sbcl": ("SBCL", "#3077bc"),
    "ccl": ("CCL", "#128570"),
    "clisp": ("CLISP", "#ca8312"),
    "ecl": ("ECL", "#8259ae"),
}
PROGRAMS = (
    ("lisp", "Compiler executable"),
    ("hello", "Hello, world"),
    ("grep", "grep  ·  CL-PPCRE"),
    ("sha256sum", "sha256sum  ·  Ironclad"),
    ("maxima", "Maxima"),
    ("mallet", "Mallet"),
    ("coalton", "Coalton compiler"),
)
VARIANTS = {"miser": ("default", "stripped"), "sbcl": ("default", "compressed")}
INK, SLATE, GRID, FAILED, SLOW = "#14283d", "#496074", "#dbe3ea", "#cfd6dd", "#d97706"
SLOW_LAUNCH_MS = 100
MB = 1_000_000


def read_results(path):
    with path.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream, delimiter="\t"))
    expected = {(host, program, variant)
                for host in HOSTS
                for program, _ in PROGRAMS
                for variant in (("default",) if program == "lisp"
                                else VARIANTS.get(host, ("default",)))}
    records = {}
    versions, systems, revisions = {}, set(), set()
    for row in rows:
        key = row["implementation"], row["program"], row["variant"]
        if key not in expected or key in records:
            raise ValueError(f"Unknown or duplicate result: {key}")
        if row["status"] not in ("ok", "size-only", "failed"):
            raise ValueError(f"Unknown status for {key}: {row['status']}")
        systems.add(row["platform"])
        if key[0] == "miser":
            revisions.add(row["miser_commit"])
        if row["status"] in ("ok", "size-only"):
            size = int(row["bytes"])
            dependency = int(row["dependency_bytes"] or 0)
            launch = float(row["launch_ms"]) if row["launch_ms"] else None
            if size <= 0 or dependency < 0:
                raise ValueError(f"Invalid executable or dependency size for {key}")
            if row["status"] == "ok" and key[1] != "lisp" and (launch is None or launch <= 0):
                raise ValueError(f"Missing launch time for {key}")
            if row["status"] == "size-only" and launch is not None:
                raise ValueError(f"Unexpected launch time for size-only result {key}")
            records[key] = (size, dependency, launch)
            if row["version"]:
                prior = versions.setdefault(key[0], row["version"])
                if prior != row["version"]:
                    raise ValueError(f"Conflicting versions for {key[0]}")
        else:
            records[key] = None
    if records.keys() != expected:
        raise ValueError("Results do not include every expected implementation and program")
    if len(systems) != 1 or not next(iter(systems)) or len(revisions) != 1:
        raise ValueError("Expected one platform and Miser revision")
    revision = revisions.pop()
    if not re.fullmatch("[0-9a-f]{40}", revision):
        raise ValueError("Expected the full Miser commit")
    return records, next(iter(systems)), revision, versions


def pale(color):
    return "#" + "".join(f"{round(255 * .69 + int(color[i:i + 2], 16) * .31):02x}"
                         for i in (1, 3, 5))


def duration(milliseconds):
    return f"{milliseconds:.1f}"


def chart(records, system, revision, versions):
    successful = [value for value in records.values() if value]
    maximum = max(size + dependency for size, dependency, _ in successful)
    scale = max(10, ((int(maximum // MB) + 9) // 10) * 10)
    width, left, bar_width = 1140, 300, 620
    size_column, launch_column = 288, 1090
    top = 146
    row_height, bar_height, title_height, group_gap = 23, 15, 25, 10
    groups = []
    for program, title in PROGRAMS:
        values, failed = [], []
        for host in HOSTS:
            variants = ("default",) if program == "lisp" else VARIANTS.get(host, ("default",))
            for variant in variants:
                record = records[(host, program, variant)]
                if record:
                    size, dependency, launch = record
                    values.append((size + dependency, host, variant, size, dependency, launch))
                else:
                    failed.append((None, host, variant, None, None, None))
        values.sort()
        groups.append((title, program, values + failed))
    size_only = sorted({f"{HOSTS[host][0]} {program}"
                        for (host, program, variant), value in records.items()
                        if value is not None and value[2] is None and program != "lisp"})
    footer = 50 + (20 if size_only else 0)
    height = top + sum(title_height + len(values) * row_height + group_gap
                       for _, _, values in groups) + footer
    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" font-family="DejaVu Sans, Arial, sans-serif" '
        'role="img" aria-labelledby="title desc">',
        '<title id="title">Common Lisp executable size and launch time</title>',
        '<desc id="desc">Horizontal bars compare deployable file sizes, sorted smallest to largest '
        'within each program. Striped bars mark Miser stripped and SBCL compressed builds. '
        'Pale bar ends show shared libraries or the C compiler needed by ECL itself. '
        'Gray bars mark failed builds. Labels give '
        'median launch time, with the shortest per program in bold and times of at least '
        f'{SLOW_LAUNCH_MS} ms marked with a caution sign. {escape(system)}; '
        f'Miser {revision}.</desc>',
    ]

    def rect(x, y, width, height_, fill, radius=0):
        out.append(f'<rect x="{x:.2f}" y="{y:.2f}" width="{width:.2f}" height="{height_}" '
                   f'rx="{radius}" fill="{fill}"/>')

    def text(x, y, value, size=16, color=INK, weight=400, anchor="start"):
        out.append(f'<text x="{x:.2f}" y="{y:.2f}" text-anchor="{anchor}" font-size="{size}" '
                   f'fill="{color}" font-weight="{weight}">{escape(str(value))}</text>')

    def caution(x, y):
        out.append(f'<path d="M{x + 7:.2f} {y:.2f} L{x + 14:.2f} {y + 12:.2f} '
                   f'L{x:.2f} {y + 12:.2f} Z" fill="{SLOW}"/>')
        text(x + 7, y + 11, "!", 10, "white", 700, "middle")

    out.append("<defs>")
    for host in VARIANTS:
        color = HOSTS[host][1]
        out.append(f'<pattern id="{host}-striped" width="7" height="7" '
                   'patternUnits="userSpaceOnUse" patternTransform="rotate(45)">')
        rect(0, 0, 7, 7, color)
        rect(0, 0, 3, 7, pale(color))
        out.append("</pattern>")
    out.append("</defs>")

    rect(0, 0, width, height, "white")
    text(40, 44, "Standalone binary size and launch time", 30, INK, 700)
    def version_label(host):
        if host == "miser":
            return f"Miser {revision[:7]}"
        version = versions.get(host, "").removeprefix("Version ").split()[0]
        if host == "sbcl":
            version = version.split(".HEAD")[0]
        return f"{HOSTS[host][0]} {version}"

    text(42, 72, f"{system}  ·  " + "  ·  ".join(version_label(host) for host in HOSTS),
         15, SLATE)
    text(left, 104, "Executable size (MB)", 14, SLATE, 700)
    text(launch_column, 104, "Launch time (ms)", 14, SLATE, 700, "end")
    caution(launch_column - 103, 112)
    text(launch_column, 125, f"means ≥ {SLOW_LAUNCH_MS} ms", 12, SLATE, 400, "end")

    grid_bottom = height - footer
    for tick in range(0, scale + 1, 10):
        x = left + bar_width * tick / scale
        rect(x - .5, top + 22, 1, grid_bottom - top - 22, GRID)
        text(x, top - 8, f"{tick}", 13, SLATE, 400, "middle")

    y = top
    for title, program, values in groups:
        shortest_launch = min((launch for *_, launch in values if launch is not None),
                              default=None)
        text(40, y + 17, title, 17, INK, 700)
        rect(40, y + 22, width - 80, 1, GRID)
        y += title_height
        for total, host, variant, size, dependency, launch in values:
            display, color = HOSTS[host]
            label = display
            fill = color
            if variant != "default":
                label += f" · {variant}"
                fill = f"url(#{host}-striped)"
            text(42, y + 16, label, 14, SLATE)
            if size is None:
                rect(left, y + 4, bar_width, bar_height, FAILED, 3)
                text(size_column, y + 16, "failed", 14, SLATE, 400, "end")
                y += row_height
                continue
            ordinary = bar_width * size / (scale * MB)
            rect(left, y + 4, ordinary, bar_height, fill, 3)
            if dependency:
                extra = bar_width * dependency / (scale * MB)
                rect(left + ordinary, y + 4, extra, bar_height, pale(color), 3)
            text(size_column, y + 16, f"{size / MB:.2f}" +
                 (f"+{dependency / MB:.2f}" if dependency else ""),
                 14, SLATE, 400, "end")
            if launch is None:
                text(launch_column, y + 16, "—" if program == "lisp" else "not measured",
                     14, SLATE, 400, "end")
            else:
                slow = launch >= SLOW_LAUNCH_MS
                weight = 700 if launch == shortest_launch else 400
                text(launch_column, y + 16, duration(launch), 14, SLOW if slow else SLATE,
                     weight, "end")
                if slow:
                    caution(launch_column + 8, y + 5)
            y += row_height
        y += group_gap

    text(42, y + 16, "Launch time: median of seven warm runs that print one line "
         "(greeting, version or usage) and exit.", 13, SLATE)
    text(42, y + 36, "Pale segments show added dependencies: shared libraries for applications, "
         "or the C compiler for ECL itself.", 13, SLATE)
    if size_only:
        text(42, y + 56, "Size only (smoke test failed): " +
             ", ".join(size_only) + ".", 13, SLATE)
    out.append("</svg>")
    return "\n".join(out) + "\n"


def main():
    latest = WORK / "sizes.tsv"
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("results", type=Path, nargs="?",
                        default=latest if latest.exists() else HERE / "sizes.tsv",
                        help="size runner TSV (default: latest results, otherwise saved results)")
    args = parser.parse_args()
    if args.results.suffix != ".tsv":
        parser.error("Expected a .tsv input file")
    try:
        output = args.results.with_suffix(".svg")
        output.write_text(chart(*read_results(args.results)), encoding="utf-8")
    except (OSError, ValueError, KeyError, csv.Error) as error:
        parser.error(f"{args.results}: {error}")
    print(f"{args.results} -> {output}")


if __name__ == "__main__":
    main()
