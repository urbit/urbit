#!/usr/bin/env python3
"""Compare builds of bench.c on the same precompiled larval pill."""
import argparse
import csv
import itertools
import statistics
import subprocess
import sys
from pathlib import Path


def measure(binary, pill):
    result = subprocess.run([binary, pill], check=True, text=True,
                            stdout=subprocess.PIPE)
    ns = {key: float(val) for key, val in
          (line.split() for line in result.stdout.splitlines())}
    ns["hint_delta"] = round(ns["hint"] - ns["constant"], 2)
    return ns


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("stock", type=Path)
    parser.add_argument("wild", type=Path)
    parser.add_argument("pill", type=Path)
    parser.add_argument("--cached", type=Path, help="also measure a third build with site caching")
    parser.add_argument("--pairs", "--rounds", type=int, default=10)
    args = parser.parse_args()
    rows = {"stock": [], "wild": []}
    if args.cached:
        rows["cached"] = []
    out = csv.writer(sys.stdout, lineterminator="\n")
    # Cycle through all orders to balance process startup and clock drift.
    orders = itertools.cycle(itertools.permutations(rows))
    for i in range(args.pairs):
        for mode in next(orders):
            ns = measure(getattr(args, mode).resolve(), args.pill.resolve())
            if i == 0 and mode == "stock":
                out.writerow(["pair", "mode", *ns])
            out.writerow([i + 1, mode, *ns.values()])
            rows[mode].append(ns)
    print("median ns/op", *(f"{mode:>12}" for mode in rows), file=sys.stderr)
    for key in rows["stock"][0]:
        medians = [statistics.median(row[key] for row in batch) for batch in rows.values()]
        print(f"{key:12}", *(f"{value:12.2f}" for value in medians), file=sys.stderr)


if __name__ == "__main__":
    main()
