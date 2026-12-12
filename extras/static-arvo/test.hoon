!:
::  Reconstruct the old representation once for differential testing.
::  The linked kernel itself has no use for a vane map.
::
|=  [old=soul ker=vase]
=/  nav  (slap ker !,(*hoon van.sol))
=/  names  (sort ~(tap in ~(key by dir:(~(dip of fat.mod.old) /sys/vane))) aor)
=.  van.mod.old
  %-  ~(gas by *(map term vane))
  %+  turn  names
  |=  nam=@ta
  =/  key  `@tas`(end 3 nam)
  [`term`nam (settle:va:part (slap nav [%limb key]))]
=/  pit  !>(..part)
=/  vil  (viol p.pit)
=/  events=(list ovum)
  :~  [/b/behn %born ~]
      [/b/behn %wait (add now.old ~s2)]
      [/b/behn %rest (add now.old ~s2)]
      [/b/behn %drip !>([%wake ~])]
      [/b/behn %wake ~]
      [//arvo %trim 1]
      [//arvo %whiz ~]
      [//arvo %wyrd ver.zen.old]
      [//arvo %verb ~]
      [//arvo %crud [%exit [leaf/"wyrd" ~]] /b/behn %wake ~]
      [//arvo %verb ~]
      [//arvo %wack 123]
  ==
::  Enter through Vere's public axes, including for the reloaded kernel.
::
=/  pro  .*(q.ker [%9 4 %0 1])
=/  lod  (slum pro [%234 *debt old])
~|  %snapshot-import
?>  =(q.ker +.lod)
::  A legacy snapshot can adopt the current pair. A partial pair is
::  invalid in either direction and must never be silently overwritten.
=/  legacy  old(fat.mod (~(lop of fat.mod.old) /sys/static))
?>  =(lod (slum pro [%234 *debt legacy]))
?>  %+  levy  `(list path)`~[/sys/static/link /sys/static/kernel]
    |=  src=path
    =/  partial  old(fat.mod (~(lop of fat.mod.old) src))
    =(| -:(mule |.((slum pro [%234 *debt partial]))))
?>  =(42 (slum .*(q.ker [%9 10 %0 1]) '(add 20 22)'))
::  A special event still needs a wire. An unknown name must not route
::  to Behn just because it starts with b.
=/  poke-gate  .*(q.ker [%9 23 %0 1])
?>  =(| -:(mule |.((slum poke-gate [now.old ~ %wack 123]))))
?>  =(| -:(mule |.((slum poke-gate [now.old /bogus %wake ~]))))
::  A vane-only Ames update gives +load a union of larval and adult
::  gates. The linked state must recover the original adult type so the
::  next kernel migration sees the right +stay product.
::
=/  raw  q:(need (~(get of fat.mod.old) /sys/vane/ames))
?>  ?=(@ raw)
=/  fresh  (create:va:part our.old zus.mod.old %ames /sys/vane/ames/hoon raw)
=/  both  (update:va:part vase:(~(got by van.mod.old) %ames) fresh)
=/  mod  (~(put by van.mod.old) %ames [both *worm])
=/  lin  q:(need (~(get of fat.mod.old) /sys/static/link))
=/  src  q:(need (~(get of fat.mod.old) /sys/static/kernel))
?>  &(?=(@ lin) ?=(@ src))
=/  link  (slap zus.mod.old (rain /sys/static/link/hoon lin))
=/  linked  !<(vase (slam link !>([old(van.mod mod) `@t`src |])))
~|  %ames-reload
=/  tag  (slap linked !,(*hoon `%adult`+<:stay:(a.van.sol *frame)))
?>  =(%adult q.tag)
::  Outstanding moves and already accumulated effects must survive
::  +load in the same order as +jump:le.
::
=/  pending  *debt
=.  out.pending  [[/second %bar ~] [/first %foo ~] ~]
=/  mov=move  [[//last ~] %give %& !>([%wake ~])]
=.  run.pending  [[[%behn ~] [mov ~]] ~]
=/  ref  loop:(~(jump le:part [pit vil] old) pending)
?>  ?=(%& -.ref)
=/  resumed  (slum pro [%234 pending old])
?>  =(p.p.ref -.resumed)
?>  =(42 (slum .*(+.resumed [%9 10 %0 1]) '(add 20 22)'))
?>  =(~ (slum .*(q.ker [%9 22 %0 1]) [[~ ~] %| %once %zx %$ ~]))
::  Hand off a partial worklist, like Clay passing %what before %pork.
::  A pending %slip and a subsequent %give must both run exactly once.
::
=/  turn-over
  %-  tail  %+  slap  ker  !,  *hoon
  =/  mov=(list action)
    :~  [[//behn ~] %slip %b %wait ~2026.12.22]
        [[//last ~] %give %wake ~]
    ==
  (upgrade [[[%clay ~] mov] ~] [[/first %done ~] ~] ~)
?>  =([[/first %done ~] [/last %wake ~] ~] -.turn-over)
=/  qry  [[~ ~] %| %once %bx %$ /timers]
=/  early  (slum .*(+.turn-over [%9 22 %0 1]) qry)
?>  ?=([~ %omen * %noun ^] early)
::  Recompile Behn with a live timer and verify its state survives.
::
=/  txt  q:(need (~(get of fat.mod.old) /sys/vane/behn))
?>  ?=(@ txt)
=/  upd  [/sys/vane/behn %hoon (cat 3 txt 10)]
=/  eve=ovum  [//arvo %what [upd ~]]
=/  after  (slum .*(+.turn-over [%9 23 %0 1]) [+(now.old) eve])
=/  late  (slum .*(+.after [%9 22 %0 1]) qry)
?>  ?=([~ %omen * %noun ^] late)
?>  =(+>+>.early +>+>.late)
=/  mem  (slum .*(+.after [%9 23 %0 1]) [+(+(now.old)) //arvo %whey ~])
?>  ?=([[[%$ %arvo ~] %mass %arvo %| *] ~] -.mem)
::  Compare ordinary events with the reference interpreter.
::
|-  ^-  @tas
?~  events  %static-arvo-ok
=/  wen  +(now.old)
=.  old  old(now wen, eny (shaz (cat 3 eny.old wen)))
~|  event=i.events
=/  dyn  loop:(~(poke le:part [pit vil] old) i.events)
?>  ?=(%& -.dyn)
=/  nxt  (slum .*(q.ker [%9 23 %0 1]) [wen i.events])
?>  =(p.p.dyn -.nxt)
=.  ker  ker(q +.nxt)
=.  old  q.p.dyn
=/  hdr  (slap ker !,(*hoon [now eny lac zen]:sol))
?>  =([now.old eny.old lac.fad.old zen.old] q.hdr)
=/  new-van  (slap ker !,(*hoon van.sol))
=/  exp
  %+  turn  names
  |=  nam=@ta
  q.vase:(~(got by van.mod.old) nam)
=/  tup
  |-  ^-  *
  ?~  exp  !!
  ?~  t.exp  i.exp
  [i.exp $(exp t.exp)]
?>  =(tup q.new-van)
=/  bem=beam  [[our.old %$ %da wen] /timers]
=/  res  (slum .*(q.ker [%9 22 %0 1]) [[~ ~] %| %beam %bx bem])
=/  ref  (~(peek le:part [pit vil] old) [~ ~] / %bx bem)
?>  ?=([~ ~ *] ref)
?>  =(`[p q.q]:u.u.ref res)
$(events t.events)
