# Cached %wild in Vere

For adult Arvo and the cost of fake boot, see the separate
[same-log replay benchmark](REPLAY.md).

**A warm native add inside an open scope took 15.7 ns** with a scoped
call-site cache, down from 82.1 ns and close to stock's 13.7 ns. The Hoon
loop and larval kernel calls also recovered the earlier slowdown. These
small workloads do not establish a general speedup over stock.

The fixed cost of entering and leaving a warm scope stayed near 43 ns in
both wild-only builds. One hint around every add still took 3.7 times
as long as stock executing the same formula. The intended use is one
scope around an outer gate.

## Measurements

Median process CPU time per operation over 12 rounds on Apple silicon
macOS, Zig 0.15.2, ReleaseFast, default loom word size. Each round ran all
three executables on the same pill. Each of the six possible orders ran
twice. The [three-way results](sites.csv) give nanoseconds per operation
for each batch. The [original two-way results](bench.csv) are from a
separate run.

| Operation | Iterations per run | Stock | Wild without site cache | Wild with site cache |
| --- | ---: | ---: | ---: | ---: |
| Constant, bare | 2,000,000 | 3.39 ns | 3.50 ns | 3.49 ns |
| Constant, wrapped | 2,000,000 | 5.38 ns | 46.47 ns | 46.70 ns |
| Native add, scope held open on wild | 400,000 | 13.73 ns | 82.11 ns | 15.67 ns |
| Native add, hint on every call | 400,000 | 16.29 ns | 129.58 ns | 60.38 ns |
| Constant, bare, fresh road | 20,000 | 1.90 µs | 1.90 µs | 1.92 µs |
| Constant, wrapped, fresh road | 20,000 | 1.91 µs | 1.96 µs | 1.97 µs |
| Hoon loop, one hint and 42 native adds | 5,000 | 6.62 µs | 14.93 µs | 6.09 µs |
| Larval `+poke` with `%wack` | 1,000 | 3.78 µs | 4.22 µs | 3.77 µs |
| Larval `+wish` of `(add 20 22)` | 30 | 2.75 ms | 5.67 ms | 2.34 ms |

The entry estimate is the median of each run's wrapped minus bare
constant times (1.97, 42.98 and 43.25 ns respectively). It includes
hint instructions, cache lookup, scope installation and restoration.
The first four rows run precompiled
bytecode on one child road with a warm parent. The remaining rows
include a new road for each operation. The cost of a road varied by
more than the hint delta. The loop also kicks its recursive arm.
The poke discards the new state so each trial gets identical input.
Wish runs the parser and compiler each time and avoids caching the
result on the home road.

[The harness](bench.c) boots the same precompiled kernel on stock
`b1a3215` and wild-only builds `5f68d5a` (before) and `9bbf69a` (after).
All use Vere's hashless mode. Boot evaluates the compiler formula so
stock gets its normal registrations.
The resulting kernel mugs matched (`3ee4b34f`), as did the clue mugs
(`0439bbc7`). Stock had 115 cold entries. Wild had no cold table.
All executables count calls through the actual native add driver and
check their results. Each wild run recorded 2,426,037 scope operations
including warmups and the held binding, with zero index builds after
setup. Pill loading, initial compilation and warmup are outside the
timed batches.

These are hot, repeated uses of the same clue. They do not measure
equal clues with different storage, eviction, initial index construction,
adult ship throughput, or replay.

## Reproduce

From the Urbit checkout, use the host `vere` and runtime checkout from
[the build instructions](README.md#reproduce). The runtime repository
must contain all three commits. The shell commands export temporary trees and
reuse Zig's noun test target for the benchmark. All runtime libraries
are built from their respective commits.

```sh
work=$(mktemp -d)
python3 extras/vere-wild/boot.py "$vere" "$work/larva.pill" --direct
build_bench() {
  tree="$work/$1"
  revision=$2
  shift 2
  mkdir "$tree"
  git -C "$runtime" archive "$revision" build.zig build.zig.zon pkg ext |
    tar -xf - -C "$tree"
  cp extras/vere-wild/bench.c "$tree/pkg/noun/bench.c"
  sed -e 's/"jets-test"/"bench"/' -e 's|pkg/noun/jets_tests.c|pkg/noun/bench.c|' \
    "$tree/build.zig" > "$tree/bench.zig"
  mv "$tree/bench.zig" "$tree/build.zig"
  (cd "$tree" && zig build bench -Doptimize=ReleaseFast "$@")
}
build_bench stock b1a3215
build_bench wild 5f68d5a -Dwild-only=true
build_bench cached 9bbf69a -Dwild-only=true
python3 extras/vere-wild/bench.py "$work/stock/zig-out/bin/bench" \
  "$work/wild/zig-out/bin/bench" "$work/larva.pill" \
  --cached "$work/cached/zig-out/bin/bench" --rounds 12 > "$work/results.csv"
```
