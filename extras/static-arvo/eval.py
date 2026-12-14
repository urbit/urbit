"""Emit a self-contained Hoon program for Vere's eval command."""
from pathlib import Path

HERE = Path(__file__).resolve().parent
SYS = HERE.parents[1] / 'pkg/arvo/sys'


def hex_atom(chunk):
    # Hoon atoms are little-endian. Use grouped hex so the source can contain
    # any rune, comments, line endings or quoted string.
    h = chunk[::-1].hex().lstrip('0')
    n = len(h) % 4 or 4
    return '0x' + '.'.join([h[:n]] + [h[i:i+4] for i in range(n, len(h), 4)])


def literal(path):
    data = path.read_bytes()
    chunks = [hex_atom(data[i:i+2048]) for i in range(0, len(data), 2048)]
    return '(rap 3 ~[' + ' '.join(chunks) + '])'


print('=>')
print((SYS / 'hoon.hoon').read_text())
print("=/  compiler  .")
for name in ('hoon', 'arvo', 'lull', 'zuse'):
    print('=/  ' + name + '-src  ' + literal(SYS / (name + '.hoon')))
for name in ('link', 'kernel', 'test', 'boot'):
    print('=/  ' + name + '-src  ' + literal(HERE / (name + '.hoon')))
print('=/  files  :~')
for path in sorted((SYS / 'vane').glob('*.hoon')):
    print('  [/sys/vane/' + path.stem + ' %hoon ' + literal(path) + ']')
print('==')
print("""=/  hot  (slum compiler [%noun hoon-src])
=/  cop  .*(0 +.hot)
=/  hyp  -:(slum cop [-.hot '+>'])
=/  rav  (slum cop [hyp arvo-src])
=/  voc  .*(+>.cop [%7 +.rav %0 7])
=/  typ  -:(slum cop [-.rav '+>'])
=/  mat  -:(slum cop [typ '+15'])
=/  fol  +:(slum cop [mat boot-src])
=/  res  (slum .*(+15:voc fol) [lull-src zuse-src files link-src kernel-src test-src])
?>  =(%static-arvo-ok res)
%static-arvo-ok""")
