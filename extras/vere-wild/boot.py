#!/usr/bin/env python3
"""Build Brass, a scoped Ivory, or a deskless Solid without a running ship."""
import argparse
import re
import subprocess
from pathlib import Path

ARVO = Path(__file__).resolve().parents[2] / "pkg/arvo"


def atom(name):
    digits = (ARVO / name).read_bytes()[::-1].hex().lstrip("0")
    return "0x" + ".".join(re.findall(".{1,4}", digits[::-1]))[::-1]


def kernel(direct):
    # The embedded compiler predates ~. so use it only to seed +ride.
    # Ask the new kernel for the actual lifecycle and startup formulas.
    program = f"""=/  hun=@  {atom('sys/hoon.hoon')}
=/  arv=@  {atom('sys/arvo.hoon')}
=/  seed  (ride %noun hun)
=/  first  .*(0 q.seed)
=/  raw  (slum first [%noun hun])
=/  cop  .*(0 +.raw)
=/  hyp  -:(slum cop [-.raw '+>'])
=/  rav  (slum cop [hyp arv])
"""
    if direct:
        # Evaluate the compiler formula on boot so stock %fast runs.
        return program + "[%ivory [7 [7 +.raw 0 7] +.rav] ~]\n"
    return program + """=/  larva  .*(+>.cop +.rav)
=/  wish  .*(larva [7 [0 7] 9 10 0 1])
=/  aeon  (slum wish 'aeon:eden:part')
=/  boot  (slum wish 'boot:eden:part')
?>  ?=([%11 [%wild %1 ^] *] boot)
[%ivory aeon boot +.raw hun arv ~]
"""


def source(name):
    # Strip the leading comments and Ford imports. Supply imports below
    # in the same order as +ivory in lib/pill.
    text = (ARVO / (name + ".hoon")).read_text()
    return re.sub(r"^(?:(?:::|/[+-]).*\n|\n)*", "", text)


def ivory():
    return f"""=>  ..part
=>  {source('sys/lull')}
=>  {source('sys/zuse')}
=/  ethereum  {source('lib/ethereum')}
=/  azimuth  {source('lib/azimuth')}
:-  %ivory
:_  ~
:-  %1
{source('lib/vere')}
"""


def solid(larva):
    # Follow +solid in lib/pill, installing just the kernel files via %what.
    # Evaluate the direct formula at boot for stock's %fast registrations.
    # The installed gate itself carries the scopes needed by wild-only.
    # Axis 15871 selects the grub's vane map (30 followed by 1023).
    files = [ARVO / "sys" / f"{name}.hoon" for name in ("hoon", "arvo", "lull", "zuse")]
    files.extend(sorted((ARVO / "sys/vane").glob("*.hoon")))
    items = "\n".join(
        f'    [/{f.relative_to(ARVO).with_suffix("")} %hoon {atom(f)}]' for f in files
    )
    return f"""=/  pil  (cue {atom(larva)})
?>  ?=([%ivory * ~] pil)
=/  formula  +<.pil
=/  ken  .*(0 formula)
=/  files
  :~
{items}
  ==
~&  %install
=/  installed  (slum ken [0 //arvo %what files])
?>  =(10 ~(wyt by ;;((map term *) .*(installed [0 15.871]))))
=/  boot-two
  =>  *[kernel-formula=^ tale=*]
  !=  [.*(0 kernel-formula) tale]
=/  boot  [aeon:eden:part boot-two [%7 formula %1 installed] ~]
[%pill %solid boot ~ ~]
"""


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("vere", type=Path, help="Vere executable with eval -j")
    parser.add_argument("output", type=Path)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--direct", action="store_true",
                      help="precompile the larval kernel for benchmarking")
    mode.add_argument("--ivory-from", type=Path, metavar="BRASS",
                        help="boot the Brass fixture and compile lib/vere")
    mode.add_argument("--solid-from", type=Path, metavar="DIRECT",
                      help="install all ten vanes on the --direct kernel")
    args = parser.parse_args()
    command = [args.vere.resolve(), "eval", "-j"]
    if args.solid_from:
        larva = args.solid_from.resolve()
        command.extend(["-J", larva])
        program = solid(larva)
    elif args.ivory_from:
        command.extend(["-J", args.ivory_from.resolve()])
        program = ivory()
    else:
        program = kernel(args.direct)
    result = subprocess.run(command, input=program.encode(),
                            stdout=subprocess.PIPE, check=True)
    # eval can report a Hoon bail with a zero process exit status.
    if not result.stdout.startswith(b"\\x"):
        raise SystemExit("eval did not produce a jammed pill")
    args.output.write_bytes(bytes.fromhex(result.stdout.replace(b"\\x", b"").decode()))


if __name__ == "__main__":
    main()
