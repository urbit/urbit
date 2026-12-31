#!/usr/bin/env python3
"""Replay a stopped fakezod's event log on two builds, using disposable piers."""
import argparse
import csv
import hashlib
import os
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time


def digest(pier):
    return hashlib.sha256((pier / ".urb/log/0i0/data.mdb").read_bytes()).hexdigest()


def play(binary, pier, *args, measure=False):
    start = time.monotonic_ns()
    result = subprocess.run(
        [binary, "play", "-y", "--no-migrate", *args, pier],
        env=dict(os.environ, U3_MEASURE="1" if measure else "0"),
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
    )
    elapsed = (time.monotonic_ns() - start) // 1000
    if result.returncode or "playback complete" not in result.stdout or "mug mismatch" in result.stdout:
        raise RuntimeError(result.stdout)
    return elapsed, result.stdout


def measure(binary, base, root, start, events, checksum):
    with tempfile.TemporaryDirectory(dir=root) as tmp:
        pier = Path(tmp)
        shutil.copytree(base, pier, dirs_exist_ok=True)
        if digest(pier) != checksum:
            raise ValueError("checkpoint log differs from the recording")
        wall, log = play(binary, pier, "-n", str(start + events), measure=True)
        if f"play: events {start + 1}-{start + events}" not in log:
            raise RuntimeError(log)
        report, = (pier / ".urb/measure").glob("measure-*.log")
        text = report.read_text()
        (count, total, failed), = re.findall(r"^J (\d+) (\d+) (\d+) ", text, re.M)
        if int(count) != events or int(failed):
            raise RuntimeError(log)
        if events == 1:
            # Boot has no recorded mug. Continue to the first checked event.
            play(binary, pier, "-n", str(start + 2))
            return (int(total),)
        # Vere's Q lines sample cumulative poke time at powers of two.
        # J gives final totals before the checkpoint write.
        first, = re.findall(r"^Q 64 64 (\d+) ", text, re.M)
        return wall, int(total), int(first), int(total) - int(first)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("stock", "wild", "pier"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--start", type=int, default=21, help="last event in the adult checkpoint")
    parser.add_argument("--events", type=int, default=4160)
    parser.add_argument("--pairs", type=int, default=6)
    parser.add_argument("--boot", action="store_true",
                        help="measure fake boot at event 8 instead of adult requests")
    args = parser.parse_args()
    if args.boot:
        args.start, args.events = 7, 1
    if (not args.boot and args.events <= 64) or args.pairs < 1:
        parser.error("need more than 64 events and at least one pair")
    checksum = digest(args.pier)
    print("epoch 0 SHA-256", checksum, file=sys.stderr)
    binaries = {"stock": args.stock.resolve(), "wild": args.wild.resolve()}
    times = {tag: [] for tag in binaries}
    out = csv.writer(sys.stdout, lineterminator="\n")
    fields = ["measured_us"] if args.boot else ["wall_us", "poke_us", "first64_us", "warm_us"]
    out.writerow(["pair", "build", *fields])
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        for tag, binary in binaries.items():
            base = root / tag
            shutil.copytree(args.pier / ".urb/log", base / ".urb/log")
            _, log = play(binary, base, "-f", "-n", str(args.start))
            if "arvo: metamorphosis" not in log:
                raise RuntimeError(log)
        for i in range(args.pairs):
            for tag in (reversed(binaries) if i % 2 else binaries):
                row = measure(binaries[tag], root / tag, root, args.start, args.events, checksum)
                times[tag].append(row[-1] if args.boot else row[-1] / (args.events - 64))
                out.writerow([i + 1, tag, *row])
                sys.stdout.flush()
    unit = "us/boot" if args.boot else "us/warm event"
    for tag, samples in times.items():
        print(f"{tag} median {statistics.median(samples):.2f} {unit}", file=sys.stderr)


if __name__ == "__main__":
    main()
