!:
|=  [l=cord z=cord files=(list (pair path (cask))) linker=cord src=cord tests=cord]
=/  lul  (slap pit (rain /sys/lull/hoon l))
=/  zus  (slap lul (rain /sys/zuse/hoon z))
=/  old  *soul
=.  lul.mod.old  lul
=.  zus.mod.old  zus
=.  lac.fad.old  &
=.  kel.ver.zen.old  ~[zuse/408 lull/320 arvo/234 hoon/135]
=.  fat.mod.old
  %-  ~(gas of fat.mod.old)
  [[/sys/static/link %hoon linker] [/sys/static/kernel %hoon src] files]
=/  link  (slap zus (rain /sys/static/link/hoon linker))
::  Cold start with the same initialization phase as a live update.
=.  van.mod.old
  %-  ~(gas by van.mod.old)
  %+  turn  files
  |=  [pax=path fil=(cask)]
  ?>  ?=([%sys %vane @ ~] pax)
  ?>  ?=([%hoon @] fil)
  =/  nam  `@tas`i.t.t.pax
  =/  gat  (create:va:part our.old zus nam /sys/vane/[nam]/hoon q.fil)
  [nam gat *worm]
=^  run  old  (initialize old)
?>  =(~ run)
=/  ker  (slym link [old src])
=/  check  (slap zus (rain /static/tests tests))
(slum q.check [old q.ker])
