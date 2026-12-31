# Reusing %wild registrations in Vere

This branch puts [UIP-0122](https://github.com/urbit/UIPs/blob/main/UIPS/UIP-0122.md)
scopes on the outer Arvo gates and the vane interfaces. With
`-Dwild-only=true`, Vere boots from
source, processes events and calls kernel gates without allocating a cold
registry. Native drivers still come from the compiled dashboard. The only
registration data needed to rebuild warm indexes comes from the kernel.

[Stock comparison and raw timings](BENCHMARK.md) cover cached scope
entry and exit, repeated kicks, a Hoon loop and two larval kernel calls.
[Adult replay](REPLAY.md) compares the same fakezod event log on both
builds and separates the cost of fake boot from warm HTTP requests.

## Kernel experiment

A fresh wild-only Vere process ran the five Brass boot ovums through
`u3v_boot`. It compiled Hoon and Arvo, processed two `%what` events with
the kernel sources and all ten vanes, and completed metamorphosis. The test
checked the adult kernel version, called `+peek`, sent Dill a fakezod
`%boot`, evaluated `(add 20 22)` on three separate event roads and
slammed a gate returned by `+wish`.

| Through the final slam | Observed |
| --- | ---: |
| Scope entries | 92 |
| Warm index builds | 3 |
| Native add calls including compilation | 100,121 |
| Native luck / slar calls during fake boot | 6 / 1 |
| Cold table allocated | No |

The indexes correspond to `..ride` during bootstrap, `..part` for the
outer gates and `..zuse` shared by the vanes. The test requires both
Zuse drivers to run natively during fake boot without rebuilding an
index. It also checks both
`+vi` hook axes against the compiler, and checks the native call count
around the final slam separately.

After that measurement, the test wrote an adult kernel rock and restored
it into a fresh loom. The kernel mug matched. Two more wishes returned 42
and reached native add. The first rebuilt the index and the second reused
it.

### Entry points

* **Arvo** puts `~.  ..part` inside the bodies of adult `+load`, `+peek`,
  `+poke` and `+wish`, the corresponding larval gates, and the formal
  lifecycle gate. Larval `+peek` is a constant. A hint on a gate factory
  alone would expire before Vere slams the gate.
* **Vanes** enter `~.  ..zuse` when initialized with a ship, activated
  with the event sample, and at `+call`, `+take`, `+scry`, `+load` and
  `+stay`. Arvo compiles before Zuse and loads the vanes dynamically.
  These scopes supply the Zuse drivers and the earlier Hoon drivers
  together. Agents run inside Gall's scope without a separate hint.
* **Brass** needs jets before Arvo exists. `+boot:eden:part` takes the
  literal hint from `~.  ..ride  0` and wraps the emitted event-2 formula.
  The formula receives the event log as its entire subject. The event-1
  loop just runs event 2 and the scoped lifecycle gate.
* **Solid and Ivory** return installed gates directly. Solid drops the
  discarded evaluation that used to register jets. Ivory forces the build
  when making the pill. Its own `+wish` enters the kernel scope.
* **Host calls** that slam a wished gate later use `u3v_wish_gate`. Its
  Nock adapter copies the leading literal scope from the kernel's wish
  battery and calls the original gate with the supplied sample. Plain
  `u3v_wish` still returns the exact noun, including for non-gate results.
* **Wild-only Vere** ignores registration from `%fast`, skips battery
  hash registration, ignores cold imports and leaves the cold root null.
  The rock format retains an empty hashboard for compatibility. The
  versioned k135 dashboard supplies the `+mure` and `+mute` hook axes
  formerly obtained from `%fast`.

## Isolated calls

On Apple silicon, the Hoon compiler at `469abe55b2` emitted these clues for
`~.  .  (add 20 22)`. Each row starts a fresh patched Vere test process.

| Hoon library | Registrations | Top-level calls | Index builds | Native add calls | Cold entries |
| --- | ---: | ---: | ---: | ---: | ---: |
| Layer 1 | 18 | 100 | 1 | 100 | 0 |
| Layers 1 and 2 | 123 | 100 | 1 | 100 | 0 |

Every call returned 42. The test counted calls by wrapping Vere's actual
`u3wa_add` driver. Replacing the clue with an empty list left the product
unchanged and dispatched no additional native add calls. Clearing warm state
and then reclaiming caches each caused a single rebuild on the next call.

These counts demonstrate reuse between event roads in one process.

## Architecture

```mermaid
flowchart TD
  A["Enter a literal %wild hint"] --> B["Find the warm slot and compare the full clue"]
  B --> C["Reuse the index or build it on a miss"]
  C --> D["Save the previous scope and install this index"]
  D --> E["Run the body with scoped jet dispatch"]
  E --> F["Restore the previous scope"]
```

* **At boot**, `_cj_install` indexes the dashboard by Hoon path and by
  location alongside the existing battery hashes. For instance,
  `/add/one/k.135` names the driver below Vere's `k135` root. An activation
  contains the driver number and arm-axis map. No native pointers go into
  the clue cache.
* **On entry**, the compiler uses Vere's existing dynamic hint instructions
  only for `[11 [%wild 1 clue] body]`. Other clue formulas still execute
  and can bail. The bytecode version changes so old programs that ignored
  the hint are discarded. The before-hint handler searches this road and
  its ancestors for a warm entry under `[%wild (mod (mug clue) 64)]`.
  A hit requires full noun equality. On a miss, `u3j_wild` builds a noun
  map from batteries to ordered lists of payload masks, data and locations.
  Each new index gets a unique generation number for this process.
* **At a kick**, a Nock 9 site or prepared gate checks its last scope
  generation and the entire battery. The axis is fixed by the site. On a
  miss, the site resolves the driver and arm once. It can also remember
  that no jet exists for this battery and axis. A positive entry stores
  the payload mask and data with the dashboard offsets. The matcher
  checks the current payload on every kick, including each new sample.
  Known leaves compare by noun equality, unknown leaves accept any noun,
  and a cell mask requires cell data and a cell subject.
* **Fallbacks** preserve clue order for batteries with multiple candidates.
  Those calls and calls with profiling or tracing enabled use the full
  lookup. A mismatched payload or a jet punt runs bytecode. A scoped
  `%fast` cannot write cold state.
* **On exit**, the hint token restores the previous scope. A nested
  scope replaces the entire outer set, even when empty. The active binding
  owns a reference independent of its cache slot. A child road borrows the
  parent's binding, so an unwinding child cannot change the parent's scope.
  The active field uses one reserved road word and is zero outside a scope.
* **Between executions**, ordinary warm-state promotion carries the index
  back to the parent. The 64 slots bound the number of clues per road,
  with no byte limit. Slot collisions cause replacement. Warm-state reaming
  and cache reclamation discard the indexes. Cold export never includes them.
  After a restart, the first use rebuilds from the clue in Nock.
* **Site lifetime** follows bytecode promotion. The existing `bas` field
  holds either a legacy battery hash (atom) or a scoped record (cell).
  This keeps the site layout unchanged. A site can retain its last
  battery and socket until replacement or bytecode reclamation. It
  stores no pointer to the index. A rebuilt index gets a new generation
  even if it occupies the same slot. Reaming bytecode discards the
  records before generation numbers can be reused after restart.

## Reproduce

The runtime is a separate repository. The local Vere branch already includes
[the patch](vere.patch). For a clean reproduction, run these commands from
this Urbit checkout with Zig 0.15.2 and Python 3. The temporary clone skips
the large historical pier fixtures.

```sh
runtime=$(mktemp -d)
GIT_LFS_SKIP_SMUDGE=1 git clone https://github.com/urbit/vere.git "$runtime"
GIT_LFS_SKIP_SMUDGE=1 git -C "$runtime" switch --detach b1a32152f3b718c5e1d4c5d50304fc2e132e83fd
git -C "$runtime" apply "$PWD/extras/vere-wild/vere.patch"
(cd "$runtime" && zig build -Doptimize=ReleaseFast && zig build wild-test nock-test jets-test)
vere=$(find "$runtime/zig-out" -type f -name urbit -print -quit)
python3 extras/vere-wild/check.py "$vere" "$runtime/zig-out/bin/wild-test"
python3 extras/vere-wild/check.py "$vere" "$runtime/zig-out/bin/wild-test" --layers 2
```

With an already patched sibling checkout, use
`runtime=$(cd ../vere && pwd)` and start with the build line.
Use `zig build wild-test -Dvere64=true` to check the
64-bit loom. The local build used the macOS 15.4 SDK because Zig's build
runner failed to link against the installed 26.5 SDK.

### Boot without cold state

Build the host above first. Its bundled Ivory can compile the initial
compiler. Build the experimental runtime into a separate prefix. Run these
commands from the same Urbit checkout, with `runtime` and `vere` as above.

```sh
work=$(mktemp -d)
(cd "$runtime" && zig build -Dwild-only=true -Doptimize=ReleaseFast --prefix "$work" &&
 zig build wild-test jets-test nock-test -Dwild-only=true -Doptimize=ReleaseFast --prefix "$work")
strict=$(find "$work" -type f -name urbit -print -quit)
python3 extras/vere-wild/boot.py "$vere" "$work/brass.pill"
mkdir -p "$work/test/.urb"
"$work/bin/wild-test" --arvo pkg/arvo/sys "$work/test" < "$work/brass.pill"
python3 extras/vere-wild/boot.py "$strict" "$work/ivory.pill" --ivory-from "$work/brass.pill"
echo '(add 20 22)' | "$strict" eval -J "$work/ivory.pill"
```

[boot.py](boot.py) wraps the five Brass ovums in an Ivory envelope so
`eval -J` can run the fixture. It contains no ship identity or userspace.
The test passes the ovums to the regular lifecycle and drives the kernel
events itself. The last argument names a scratch pier for the rock test.
Omit it to skip the round-trip, or omit both directory arguments to stop
at the larval kernel.
The second invocation builds the runtime support gate from Lull, Zuse and
the local libraries without a running Clay desk. Supply that Ivory with
`-J` since the one embedded in Vere predates the scoped entry points.

### Isolated tests

[check.py](check.py) loads this checkout's Hoon compiler through `vere eval`,
mints the library and call, and pipes the jammed subject and formula to
`wild-test --jam`. The test also runs without arguments using synthetic
cores to distinguish native dispatch from interpretation. It tests equal
clues at different sites, changed samples and contexts, malformed masks,
computed clues, nested scopes, cache collisions, bails, gate slams and
an already warmed legacy call site. It counts resolutions across roads,
checks negative caching, forces a jet punt and tests priority between
overlapping sockets.

## Scope and limits

This is a trusted-code experiment. A label is a claim about what a battery
does. The prototype trusts those claims like name-based `%fast`. An incorrect
label can invoke the wrong native implementation. Use isolated test inputs.
Only fully specified batteries qualify for jetting, as emitted by this Hoon
branch. Unknown dashboard paths are skipped, including for profiling.

The default build retains legacy behavior outside scopes to bootstrap from
old Ivory. Wild-only mode interprets unscoped calls. The experiment covers
one compiler generation and its self-build. A kernel upgrade with different
compiler batteries may require another scope. The host adapter expects a
literal hint in the leading hint chain of the wish gate. The tests do not
cover desk-based pill generation, public ship networking or live upgrades.
The patch does not change `+mink` trace semantics. A hint exit holds a
continuation until the body returns, so the scopes belong at outer entry
points.
