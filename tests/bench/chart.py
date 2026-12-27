#!/usr/bin/env python3
"""Draw the 4 x 3 application comparison from a benchmark TSV."""

import argparse
import csv
import math
from pathlib import Path
import re
from typing import NamedTuple
from xml.sax.saxutils import escape

from prepare import HERE, WORK


HOSTS = {
    "miser": ("Miser", "#d34e39"),
    "sbcl": ("SBCL", "#3077bc"),
    "ccl": ("CCL", "#128570"),
    "clisp": ("CLISP", "#ca8312"),
    "ecl": ("ECL", "#8259ae"),
}
PANELS = {
    "idle": "Start REPL and Idle",
    "log": "Access log  /  CL-PPCRE",
    "compression": "Compression  /  Gzip",
    "imago": "Image filters  /  Imago",
    "fft": "Audio  /  Bordeaux-FFT",
    "reals": "Computable Reals",
    "sudoku": "Sudoku  /  Screamer",
    "mallet": "Lint Miser  /  Mallet",
    "maxima": "Relativity  /  Maxima",
    "load-coalton": "Load precompiled Coalton",
    "compile-coalton": "Build Coalton from source",
}
STATUS = {
    "unavailable": "Unavailable",
    "failed": "Failed",
    "unsupported": "Unsupported",
    "blocked": "Blocked",
}
TIMEOUTS = {
    "setup-timeout": "Setup",
    "execution-timeout": "Run",
    "idle-timeout": "Idle",
}
INK, SLATE, GRID = "#14283d", "#496074", "#dbe3ea"


class Measurement(NamedTuple):
    idle: float
    peak: float
    seconds: float


def read_results(path):
    with path.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream, delimiter="\t"))
    limits = {int(row["timeout_seconds"]) for row in rows}
    if len(limits) != 1 or min(limits) <= 0:
        raise ValueError("All results must use the same positive timeout")
    data = {name: {} for name in PANELS}
    versions = {}
    for row in rows:
        name, host, status = row["benchmark"], row["implementation"], row["status"]
        if name not in PANELS or host not in HOSTS or host in data[name]:
            raise ValueError(f"Unknown or duplicate result: {host}/{name}")
        if status == "ok":
            sample = Measurement(float(row["idle_kib"]) / 1024, float(row["peak_kib"]) / 1024,
                                 float(row["seconds"]))
            if (not all(math.isfinite(x) and x > 0 for x in sample)
                    or sample.idle > sample.peak or int(row["runs"]) < 1):
                raise ValueError(f"Invalid measurement: {host}/{name}")
            version = row["version"]
            if not version or versions.setdefault(host, version) != version:
                raise ValueError(f"Missing or conflicting versions for {host}")
            data[name][host] = sample
        elif status in TIMEOUTS:
            data[name][host] = f"{TIMEOUTS[status]} timeout: {row['timeout_seconds']} s"
        else:
            data[name][host] = STATUS[status]

    if any(group.keys() != HOSTS.keys() for group in data.values()):
        raise ValueError("Expected all workloads and implementations. Run run.py --lisp all.")
    if not versions:
        raise ValueError("No successful measurements")
    systems = {row["platform"] for row in rows}
    revisions = {row["miser_commit"] for row in rows if row["implementation"] == "miser"}
    if len(systems) != 1 or not all(systems) or len(revisions) != 1:
        raise ValueError("Expected one platform and Miser revision")
    revision = revisions.pop()
    if not re.fullmatch(r"[0-9a-f]{40}", revision):
        raise ValueError("Expected the full Miser commit")
    runs = {int(row["runs"]) for row in rows if row["status"] == "ok"}
    if len(runs) != 1:
        raise ValueError("All measurements must use the same sample count")
    return data, versions, systems.pop(), revision, runs.pop()


def memory_group(name):
    # Both Coalton workloads must stay on the same scale.
    if name == "idle":
        return "idle"
    return "coalton" if name.endswith("-coalton") else "application"


def memory_step(peak):
    # Three equally spaced intervals, rounded up to readable MiB ticks.
    step = peak / 3
    unit = 10 ** math.floor(math.log10(step))
    return next(n * unit for n in (1, 1.2, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10)
                if n * unit >= step)


def duration(seconds):
    if seconds < 0.001:
        return f"{seconds * 1e6:.0f} µs"
    if seconds < 1:
        return f"{seconds * 1000:.0f} ms"
    digits = 2 if seconds < 10 else 1 if seconds < 100 else 0
    return f"{seconds:.{digits}f} s"


def pale(color):
    return "#" + "".join(f"{round(255 * .69 + int(color[i:i+2], 16) * .31):02x}"
                         for i in (1, 3, 5))


def chart(data, versions, system, revision, runs):
    peaks = {}
    times = []
    for name, group in data.items():
        key = memory_group(name)
        for sample in group.values():
            if isinstance(sample, Measurement):
                peaks[key] = max(peaks.get(key, 0), sample.peak)
                times.append(sample.seconds)
    first = math.floor(math.log10(min(times)))
    stride = max(1, math.ceil((math.log10(max(times)) - first) / 3))

    def host_label(host):
        label = HOSTS[host][0]
        if host == "miser":
            return f"{label} {revision[:7]}"
        if host not in versions:
            return label
        # CCL prefixes "Version"; SBCL and CLISP may append build details.
        version = versions[host].removeprefix("Version ").split()[0].removesuffix(".debian")
        if host == "sbcl":
            version = version.split(".HEAD")[0]
        return f"{label} {version}"

    sampling = "One sample per available pair" if runs == 1 else f"Medians of {runs} samples"
    out = [
        '<svg xmlns="http://www.w3.org/2000/svg" width="2080" height="1124" viewBox="0 0 2080 1124" '
        'font-family="DejaVu Sans, Arial, sans-serif" role="img" aria-labelledby="title desc">',
        '<title id="title">Time and resident memory across five Common Lisps</title>',
        '<desc id="desc">Four columns and three rows. Solid bars show idle RSS, pale bars peak RSS, '
        'and dots elapsed time on a shared logarithmic axis. Bold numbers mark each minimum. '
        'Startup is measured through the first REPL response. '
        f'{sampling}, {escape(system)}. Miser {revision}.</desc>',
    ]

    def rect(x, y, width, height, fill, radius=0):
        out.append(f'<rect x="{x:.2f}" y="{y:.2f}" width="{width:.2f}" height="{height}" '
                   f'rx="{radius}" fill="{fill}"/>')

    def text(x, y, value, size=16, color=INK, weight=400, anchor="start"):
        out.append(f'<text x="{x:.2f}" y="{y:.2f}" text-anchor="{anchor}" font-size="{size}" '
                   f'fill="{color}" font-weight="{weight}">{escape(value)}</text>')

    def dot(x, y):
        out.append(f'<circle cx="{x:.2f}" cy="{y}" r="6.8" fill="#0c1b29" '
                   'stroke="white" stroke-width="2.6"/>')

    def legend():
        rect(0, 0, 496, 320, INK, 13)
        text(25, 38, "Legend", 24, "white", 700)
        rect(25, 61, 443, 22, "#ffcbc1")
        rect(25, 61, 185, 22, "#ed6750")
        dot(321, 72)
        dot(40, 119)
        text(71, 125, "Elapsed time", 19, "white", 700)
        text(71, 150, "Top axis · logarithmic", 17, "#d9e4ef")
        rect(25, 201, 30, 15, "#ed6750")
        text(71, 215, "Idle memory after two full GCs", 19, "white", 700)
        rect(25, 236, 30, 15, "#ffcbc1")
        text(71, 250, "Peak memory including load", 19, "white", 700)
        text(71, 278, "Bottom axis · linear", 17, "#d9e4ef")

    def panel(name, title):
        group = data[name]
        samples = [s for s in group.values() if isinstance(s, Measurement)]
        best = [min(column) for column in zip(*samples)]
        step = memory_step(peaks.get(memory_group(name), max(peaks.values())))
        left, length = 82, 212
        rect(0, 0, 496, 320, "white", 13)
        text(18, 35, title, 22, INK, 700)
        rect(18, 51, 460, 1, GRID)
        text(404, 79, "Idle / peak", 15, SLATE, 700, "end")
        text(478, 79, "Time", 15, SLATE, 700, "end")
        for i in range(4):
            x = left + length * i / 3
            rect(x - .75, 92, 1.5, 185, GRID)
            seconds = 10 ** (first + i * stride)
            label = duration(seconds) if seconds < 1 else f"{seconds} s"
            text(x, 79, label, 13.5, SLATE, 400, "end" if i == 3 else "middle")
            text(x, 300, f"{step * i:g}", 14, SLATE, 400, "middle")
        text(left + length + 26, 300, "MiB", 14, SLATE, 700)

        for j, (host, (display, color)) in enumerate(HOSTS.items()):
            y = 109 + j * 38
            text(17, y + 6, display)
            sample = group[host]
            if isinstance(sample, str):
                rect(left, y - 11, length, 22, "#f0f3f6", 3)
                text(left + length / 2, y + 5, sample, 14.5, SLATE, 400, "middle")
                continue
            idle, peak, seconds = sample
            out.append(f'<g id="{name}-{host}"><title>{display}: {idle:.2f} MiB idle, '
                       f'{peak:.2f} MiB peak, {seconds:.6g} seconds</title>')
            rect(left, y - 10, length * peak / (3 * step), 20, pale(color))
            rect(left, y - 10, length * idle / (3 * step), 20, color)
            dot(left + length * (math.log10(seconds) - first) / (3 * stride), y)
            # Compare before display rounding. Each metric can have a different winner.
            idle_weight, peak_weight, time_weight = (
                700 if value == low else 400 for value, low in zip(sample, best)
            )
            out.append(f'<text x="404" y="{y + 5.5}" text-anchor="end" font-size="15" fill="{INK}">'
                       f'<tspan font-weight="{idle_weight}">{idle:.1f}</tspan> / '
                       f'<tspan font-weight="{peak_weight}">{peak:.1f}</tspan></text>')
            text(478, y + 5.5, duration(seconds), 15, INK, time_weight, "end")
            out.append("</g>")

    rect(0, 0, 2080, 1124, "#eaf0f5")
    text(29, 51, "Common Lisp: time and resident memory", 35, INK, 700)
    text(30, 85, system + "    ·    " + "    /    ".join(map(host_label, HOSTS)), 19, SLATE)
    for i, name in enumerate([None, *PANELS]):
        out.append(f'<g transform="translate({27 + i % 4 * 510} {109 + i // 4 * 334})">')
        if name is None:
            legend()
        else:
            panel(name, PANELS[name])
        out.append("</g>")
    out.append("</svg>")
    return "\n".join(out) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    latest = WORK / "results.tsv"
    parser.add_argument("results", type=Path, nargs="?",
                        default=latest if latest.exists() else HERE / "comparison.tsv",
                        help="runner TSV (default: latest results, otherwise the saved comparison)")
    args = parser.parse_args()
    output = args.results.with_suffix(".svg")
    if args.results.suffix != ".tsv":
        parser.error("Expected a .tsv input file")
    try:
        svg = chart(*read_results(args.results))
        output.write_bytes(svg.encode("utf-8"))
    except (OSError, ValueError, KeyError, csv.Error) as error:
        parser.error(f"{args.results}: {error}")
    print(f"{args.results} -> {output}")


if __name__ == "__main__":
    main()
