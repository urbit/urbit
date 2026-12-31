#!/usr/bin/env python3
"""Compile a %wild call with this checkout's Hoon and run it in Vere."""
import argparse
import re
import subprocess
from pathlib import Path

root = Path(__file__).resolve().parents[2]
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("vere", type=Path, help="Vere executable with eval")
parser.add_argument("test", type=Path, help="patched wild-test executable")
parser.add_argument("--layers", type=int, choices=[1, 2], default=1)
args = parser.parse_args()

hoon = (root / "pkg/arvo/sys/hoon.hoon").read_text().split("=<  ride", 1)[1]
# Compile the actual library, including the version stub. Only the
# library noun and call formula cross into the fresh test process.
end = "~%  %two  +" if args.layers == 1 else "~%  %tri  +"
layer = hoon.split(end, 1)[0].rsplit("--  =>", 1)[0] + "--\n.\n"
atom = layer.encode()[::-1].hex().lstrip("0")
literal = ".".join(re.findall(".{1,4}", atom[::-1]))[::-1]
program = f"""=<
=/  lib  (~(mint ut %noun) %noun (ream 0x{literal}))
=/  fol  q:(~(mint ut p.lib) %noun (ream '~.  .  (add 20 22)'))
?>  ?=([%11 [%wild %1 ^] *] fol)
~&  [%registrations (lent ;;((list *) p.q.p.fol))]
`@ux`(jam [.*(~ q.lib) fol])
""" + hoon
run = subprocess.run([args.vere.resolve(), "eval"], input=program.encode(),
                     stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=True)
out = re.sub(r"\x1b\[[0-9;]*m", "", run.stdout.decode())
match = re.findall(r"0x[0-9a-f.]+", out)
if not match or "eval: bail" in out:
    raise SystemExit(out[-1500:])
jam = int(match[-1].replace(".", ""), 16)
data = jam.to_bytes((jam.bit_length() + 7) // 8, "little")
print(out[:out.rindex(match[-1])].strip(), flush=True)
subprocess.run([args.test.resolve(), "--jam"], input=data, check=True)
