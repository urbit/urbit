# Statically linked Arvo

This is an opt-in kernel for testing on disposable ships. The normal desk
continues to run the existing kernel. No changes to Vere are required.

## How it works

Arvo currently keeps each vane in a map with its Hoon type and compiler
caches. To route a move, it looks up a vane, constructs a typed argument,
calls the gate and inspects the type of the result.

Here the linker does that type work when the code changes. It reads the
names under `/sys/vane`, sorts them with +aor, and builds a tuple of the
actual stateful gates. Each field has its own inferred type. In this
checkout the shape of `van.sol` is

```hoon
[a=ames b=behn c=clay d=dill e=eyre g=gall i=iris j=jael k=khan l=lick]
```

[link.hoon](link.hoon) generates direct calls for +call, +take and +scry.
Hoon checks those arms together with [kernel.hoon](kernel.hoon). A Behn
call, after checking the request tag, looks like this.

```hoon
=+  [mov nex]=(call:(b.van.sol env) hen err +.msg)
[mov van.sol(b nex(+< *frame))]
```

Clearing the sample prevents the namespace closure from retaining the
previous state. Ducts are runtime data. For a reply, the linker derives
the allowed sender and gift tags from the receiving vane's +take type.
Hoon must prove that the narrowed sign fits. An invalid route can still
fail at runtime.

## Vane initialization

The vane interface stays the same. Every `+call` returns a pair of moves
and a gate. Before linking, Arvo's `+initialize` asks Hoon for the type
of that second field without running the call.

- **Same type.** Keep the gate and its caches. Clay's `%vega` wakes
  desks, so repeating it could duplicate work.
- **Narrower saved type.** Gall saves agents with empty code slots.
  Hoon can prove this state fits the type returned by `+call`, which
  also permits live agents. Arvo widens the type and keeps the noun.
- **A transition is required.** If the installed type does not fit,
  send the existing `%vega` notification. For example, Ames can return a
  larval or adult gate from `+load`. Its first call migrates cached state,
  drains queued events and returns an adult gate in either case.

All startup calls see the same clock, entropy and namespace. Arvo
installs the gates and clears their samples before processing startup
moves in vane-name order. Each worklist retains the source vane. Earlier
effects keep their order. If a startup move installs new code, Arvo
initializes that code before linking.

## Activation and upgrades

Place **both** `link.hoon` and `kernel.hoon` under `sys/static` in a copy of
the base desk. The installer in [arvo.hoon](../../pkg/arvo/sys/arvo.hoon)
runs once the existing kernel has initialized the vanes and drained the
event. An incomplete source pair fails the update. The static core keeps
Vere's four public axes.

When Clay sends %what, the kernel builds a temporary versioned soul from
the live tuple. It carries over the pending move lists, their source and
duct stacks, and the effects already produced. The existing updater runs
+stay and +load for changed vanes. It can also hand off to a new Arvo or
Hoon. The updater finishes the event before the linker fixes the next
tuple's type. This matters when Clay has queued %pork after %what.

The temporary map and compiler caches are absent from normal dispatch.
Explicit vase payloads in %meta, %drip and scry results are still part of
the protocols. External input still goes through %soft. The linker and
+wish still invoke the compiler.

## Run the tests

From the checkout, with Python 3 and a compatible Vere binary on PATH,
run the following command. Set `URBIT` to use a particular executable.

```sh
extras/static-arvo/test.sh
```

[eval.py](eval.py) packs the source files into an expression for
`urbit eval --loom 32`. [boot.hoon](boot.hoon) compiles Lull, Zuse, the
vanes and the kernel. No pier is needed. Look for `%static-arvo-ok`.

[test.hoon](test.hoon) compares effects, time, entropy, configuration, all
ten gate nouns and a Behn scry with the original event loop. It reloads
each vane through +stay, +load and +initialize, then checks the adult
Ames type. A test gate that crashes on any call verifies that stable
vanes are skipped. A temporary Behn initializer schedules a timer and
emits two effects to check startup ordering. Other checks cover the four entry
axes, pending work across +load and %what, a timer surviving a Behn
source change, the memory report and invalid inputs.

To boot a fresh fake ship, set `BRASS` to an absolute path to a compatible
brass pill and use an absolute path for `URBIT`. The desk copy follows
symlinks to shared files under `pkg`.

```sh
dir=$(mktemp -d)
cp -RL pkg/arvo "$dir/base"
mkdir "$dir/base/sys/static"
cp extras/static-arvo/{link,kernel}.hoon "$dir/base/sys/static/"
(cd "$dir" && "$URBIT" -F zod -l -t --no-dock --no-conn -b 127.0.0.1 \
  -A "$dir/base" -B "$BRASS" -c "$dir/zod")
```

## Scope

Routing uses the keys in +grow and the protocols in Lull. Adding a vane
requires a compatible key and protocol. A transitional gate must accept
%vega and return its runtime gate in one call. This experiment changes the
persistent core layout and the memory report. Keep the test pier separate
from any real ship. Performance, historical replay across kelvins and
rollback to an older kernel need further testing.
