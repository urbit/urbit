# Adult Arvo replay on a fake ~zod

**Scoping every vane repaired the fake boot regression.** With Urbit
`9ecf83fc50`, wild-only processed event 8 in 43.54 ms, down from
8.965 s before the fix. Stock took 43.72 ms on the new recording.
The small difference between builds is within run-to-run variation.

Each vane enters `~.  ..zuse` in its ship and event gates and the
five public arms. Gall agents run under Gall's scope. I rebuilt Solid,
recorded a new fakezod and used the same log on stock `b1a3215` and
wild-only `9bbf69a`. Each row is a median over six pairs with alternating
run order. See the [boot samples](full-boot.csv) and
[adult samples](full-replay.csv).

| Measurement | Stock | Wild-only | Change |
| --- | ---: | ---: | ---: |
| Fake boot, event 8 | 43.72 ms | 43.54 ms | −0.4% |
| Warm poke, events 86–4,181 | 350.99 µs/event | 332.76 µs/event | −5.2% |
| All 4,160 HTTP pokes | 1.480 s | 1.405 s | −5.0% |
| Adult replay wall time | 1.664 s | 1.607 s | −3.4% |

`replay.py --boot` restores an event-7 checkpoint, times the single
poke using Vere's `J` counter and continues through event 9 for the
first stored mug check. The adult run starts at event 22. Both builds
passed all recorded mug checks, ending at `38742db8`. The epoch 0
database SHA-256 was
`6717e3ffff013590ed3a360ffeb9b24c9257aedae6d1a94610b9fbb46eca7849`.

In a separate fresh-process trace with measurement off, event 8
entered `..part` once and `..zuse` 24 times. Each index built once.
All six `+luck` calls and the one `+slar` call ran natively.
Replaying the adult section from a fresh process counted 12,482
entries and just two builds, with no cold table. These results cover
the deskless fakezod workload only.

## Before adding vane scopes

The original warm run took 3.0% less time with wild-only. Booting from
event 1 was much slower. The bootstrap difference came almost entirely from
event 8, the fake ship's `%boot`. Both runtimes reproduced the recorded
kernel mugs, including the final `15cd8d4e` at event 4,181.

### Same log, separate checkpoints

I built a development Solid with the local `~.` compiler, Lull, Zuse
and all ten vanes. It has no desks or user apps. [boot.py](boot.py)
follows `+solid` in [lib/pill](../../pkg/base-dev/lib/pill.hoon).
It retains an evaluation of the direct formula to give stock its
`%fast` registrations. Both builds run the same lifecycle formulas.

[record.py](record.py) boots a fake `~zod` and sends 4,160 successful
HTTP GETs to Eyre on 127.0.0.1. It cycles through `/~/name`, `/~/host`,
`/~/ip` and `/~/login`, varying a request header and reconnecting every
32 requests. The recorder was a separate stock build with fake-ship
mDNS disabled. An initial stock recording crashed in the event loop
and was discarded. The cause of that crash is unknown.

[replay.py](replay.py) copies just the stopped pier's log. Each runtime
replays through event 21 from scratch. Each trial starts a process on
a fresh copy of that runtime's adult checkpoint and verifies the SHA-256
of the event database before running `urbit play -y --no-migrate`.
Vere checks the nonzero post-event mugs during playback. I verified
that every request in this recording had a stored mug. The first eight
boot events have zero mugs by design.

* Stock Vere `b1a3215` with its bundled Ivory
* Wild-only `9bbf69a` with the scoped call-site cache and locally rebuilt
  Ivory embedded because `play` loads it directly
* Urbit `3c64c2b177`, Zig 0.15.2, ReleaseFast, 32-bit loom words, arm64 macOS
* Epoch 0 `data.mdb` SHA-256 `91a546d081bb3fad79762c02ec2ec70c4656d224d1fc00b7409daff22f9d729a`

### Results

Medians of [six pairs](replay.csv), reversing order each pair.
`U3_MEASURE=1` reports elapsed microseconds in `_mars_poke_play`, including
state replacement and mug comparison. Subtracting the cumulative `Q 64`
sample from the final `J` total excludes the first 64 requests. Wall
time covers the whole command, including process startup, log reads and
the final checkpoint. No HTTP client runs during replay.

| Measurement | Stock | Wild-only | Change |
| --- | ---: | ---: | ---: |
| Warm poke, events 86–4,181 | 363.20 µs/event | 352.34 µs/event | −3.0% |
| All 4,160 pokes | 1.533 s | 1.488 s | −3.0% |
| Adult replay wall time | 1.728 s | 1.695 s | −1.9% |

Warm time was 1.8–4.2% lower across the pairs. This is a small,
repetitive Eyre workload. It says little about app activity, networking,
upgrades or frequent changes of scope.

A separate [counter build](replay-counters.patch) read `u3D.wil_d`,
`u3D.bld_d` and the cold root before and after playback. With measurement
disabled the fresh process went from 0 entries and 0 builds to **4,160
entries and 1 build**. With measurement enabled, setup had already
entered twice and built once. Playback ended at 4,162 entries and the
same one build. The cold root was null in both runs.

### Startup matters

Two additional passes per build timed the prefix and then ran the
adult section with measurement disabled. Times are seconds per command.

| Build | Events 1–21, measured | Events 22–4,181, unmetered |
| --- | ---: | ---: |
| Stock | 1.639, 1.663 | 1.817, 1.824 |
| Wild-only | 10.592, 10.548 | 1.735, 1.745 |

To isolate the difference I replayed to event 7 and ran a new process
through event 8 alone. Vere measured **48.8 ms stock and 8.965 s
wild-only** for that poke.

### Why event 8 was slow

The adult [`+poke`](../../pkg/arvo/sys/arvo.hoon#L1893) entered
`~.  ..part` as expected. Its clue (mug `0439bbc7`) supplied 299
registrations. Vere resolved 240 paths against the compiled dashboard.
The event ran with a warm index when measurement was enabled. Without
measurement the event itself built the index once.

Arvo compiles before Zuse. The `..part` clue has no registrations for
[`+luck` or `+slar`](../../pkg/arvo/sys/zuse.hoon#L1199) under
`/ed/coed/hex/pen/qua/tri/two/one/k.135`. Fake boot routes through
[Jael](../../pkg/arvo/sys/vane/jael.hoon#L338) and calls Zuse's key
setup code. Comparing driver calls in `_cj_kick_z` with bytecode
fallbacks in `_cj_site_lock` identified six calls to `+luck` (battery
mug `74a27b81`) and one to `+slar` (`7c4f2496`). Stock dispatched
all seven natively. Wild-only interpreted all seven **inside the
active scope**. The two registrations were absent from the clue, so
rebuilding the same index would not have helped.

I extracted the compiler's literal registrations from
`!.  !=  ~.  ..zuse  0` using the local scoped Ivory. For each trial a
diagnostic wild-only build started from a copy of the original event-7
checkpoint. I changed only the registration list passed to
`_cj_wild_index`, keeping the full compiler-provided battery and payload
checks. Each variant replayed event 8 and passed the first recorded
mug check at event 9 (`3b5ac3e0`).

| Registrations in the test | Event 8 | Native luck / slar |
| --- | ---: | ---: |
| Original `..part` | 9,295 ms | 0 / 0 |
| Add slar | 9,188 ms | 0 / 1 |
| Add luck | 55.9 ms | 6 / 0 |
| Add both | 44.2 ms | 6 / 1 |
| Full `..zuse` | 44.5 ms | 6 / 1 |

These [single runs](boot-jets.csv) include dispatch instrumentation.
The six interpreted `+luck` calls accounted for almost all the excess
work. The small timing differences between the fastest variants are
within the precision of this experiment.

### Initial three-arm experiment

[This experimental patch](boot-vanes.patch) enters `~.  ..zuse` in
Jael's `+call` and Ames's `+call` and `+take`. These gates compile
against Zuse and can supply its registrations for the duration of the
call. In a separate trace, the resulting nested scope (mug `7798cbbe`)
was entered six times during event 8. Vere built its index on the
first entry and reused it on the next five. All seven calls dispatched
natively.

Changing the vane source changes the pill. I recorded a fresh fakezod
boot and used **that same new log for both original timing binaries**.
Median event-8 time over [six pairs](boot-vanes.csv) was **46.75 ms
stock and 47.23 ms wild-only**. The first pair continued to event 21,
the remaining pairs through event 9. All passed the recorded mug
checks. This tests the boot path only. The patch applies to the pre-fix tree at
`d751297f08`. The current tree includes all vane entry points.

## Reproduce

Start in Urbit with the sibling Vere checkout containing both commits.
Use the [boot instructions](README.md#boot-without-cold-state) to set
`runtime`, `vere`, `work` and `strict` and build the scoped `ivory.pill`.
These commands use temporary source trees, Zig 0.15.2 and xxd.

```sh
scripts="$PWD/extras/vere-wild"
python3 "$scripts/boot.py" "$vere" "$work/larva.pill" --direct
python3 "$scripts/boot.py" "$strict" "$work/dev.pill" --solid-from "$work/larva.pill"

export_vere() {
  mkdir "$work/$1"
  git -C "$runtime" archive "$2" build.zig build.zig.zon pkg ext |
    tar -xf - -C "$work/$1"
}
export_vere stock b1a3215
export_vere recorder b1a3215
export_vere wild 9bbf69a
(echo '#include "ivory.h"'; xxd -i -n u3_Ivory_pill "$work/ivory.pill") \
  > "$work/wild/pkg/vere/ivory/ivory.c"
python3 - "$work/recorder/pkg/vere/io/ames.c" <<'PY'
from pathlib import Path
import sys
path = Path(sys.argv[1])
text = path.read_text()
assert text.count("    mdns_init(") == 1
path.write_text(text.replace("    mdns_init(", "    if ( c3n == sam_u->pir_u->fak_o ) mdns_init("))
PY
(cd "$work/stock" && zig build -Doptimize=ReleaseFast)
(cd "$work/recorder" && zig build -Doptimize=ReleaseFast)
(cd "$work/wild" && zig build -Doptimize=ReleaseFast -Dwild-only=true)
stock=$(find "$work/stock/zig-out" -type f -name urbit -print -quit)
recorder=$(find "$work/recorder/zig-out" -type f -name urbit -print -quit)
wild=$(find "$work/wild/zig-out" -type f -name urbit -print -quit)
python3 "$scripts/record.py" "$recorder" "$work/dev.pill" "$work/sample"
python3 "$scripts/replay.py" "$stock" "$wild" "$work/sample" --boot > "$work/boot.csv"
python3 "$scripts/replay.py" "$stock" "$wild" "$work/sample" > "$work/replay.csv"
```

Each recording has fresh timestamps and entropy. Reuse the stopped
sample for both builds. If the runtime schedules extra startup events,
pass the last event before the requests as `--start`. To check counts
after timing, apply `replay-counters.patch` in the temporary wild tree
and rebuild it. Use a fresh directory for each diagnostic run.

```sh
(cd "$work/wild" && git apply "$scripts/replay-counters.patch" &&
 zig build -Doptimize=ReleaseFast -Dwild-only=true)
for metered in 0 1; do
  pier=$(mktemp -d)
  mkdir "$pier/.urb"
  cp -R "$work/sample/.urb/log" "$pier/.urb/"
  "$wild" play -f -y --no-migrate -n 21 "$pier"
  U3_MEASURE="$metered" "$wild" play -y --no-migrate -n 4181 "$pier"
done
```

For the historical measurements, export `pkg/arvo/sys` and
`extras/vere-wild/boot.py` from `d751297f08` to a fresh temporary
directory. Use that directory's `boot.py` for the original Solid.
For the three-arm experiment, apply `boot-vanes.patch` there before
building Solid. Each variant needs its own recording.
