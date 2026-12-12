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
=/  ker  (slym link [old src &])
=/  check  (slap zus (rain /static/tests tests))
(slum q.check [old q.ker])
