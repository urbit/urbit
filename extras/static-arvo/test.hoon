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
::  A second pass must leave every running gate and its caches untouched.
?>  =([~ old] (initialize old))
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
::  Round-trip every vane through its own +stay and a freshly compiled
::  +load. In particular, exercise Gall's spore and Clay's raft migrations.
::
=/  mod
  %-  ~(gas by *(map term vane))
  %+  turn  names
  |=  nam=@ta
  =/  way  `term`nam
  ~|  reload+way
  =/  raw  q:(need (~(get of fat.mod.old) /sys/vane/[way]))
  ?>  ?=(@ raw)
  =/  fresh  (create:va:part our.old zus.mod.old way /sys/vane/[way]/hoon raw)
  =/  live  vase:(~(got by van.mod.old) way)
  [way (update:va:part live fresh) *worm]
=/  lin  q:(need (~(get of fat.mod.old) /sys/static/link))
=/  src  q:(need (~(get of fat.mod.old) /sys/static/kernel))
?>  &(?=(@ lin) ?=(@ src))
=/  link  (slap zus.mod.old (rain /sys/static/link/hoon lin))
=+  [run init]=(initialize old(van.mod mod))
?>  =(~ run)
?>  %+  levy  names
    |=  nam=@ta
    ~|  initialize+nam
    =/  live  q.vase:(~(got by van.mod.old) nam)
    =(live q.vase:(~(got by van.mod.init) nam))
=/  linked  !<(vase (slam link !>([init `@t`src])))
::  +load can return a union. The tuple must have the adult +stay type.
~|  %ames-reload
=/  tag  (slap linked !,(*hoon `%adult`+<:stay:(a.van.sol *frame)))
?>  =(%adult q.tag)
::  Inferring the product of a stable vane must never execute its +call.
::  A second %vega could wake desks or repeat other upgrade work.
::
=/  steady
  %+  slap  zus.mod.old  !,  *hoon
  |=  [now=@da eny=@uvJ rof=roof]
  =*  gate  .
  |%
  ++  call
    |=  [=duct err=(unit goof) task=[%vega ~]]
    ^+  [~ gate]
    !!
  --
=/  quiet  old(van.mod (~(put by van.mod.old) %clay [steady *worm]))
=+  [plans same]=(initialize quiet)
?>  =(~ plans)
?>  =(steady vase:(~(got by van.mod.same) %clay))
::  Exercise startup work independently of Ames. A temporary Behn
::  initializer hands back the real gate, schedules a timer on it, and
::  emits two effects after the one already produced by the old event.
::
=/  beh  vase:(~(got by van.mod.old) %behn)
=/  sub  (slop beh(p [%face %live p.beh]) zus.mod.old)
=/  stub
  %+  slap  sub  !,  *hoon
  |=  [now=@da eny=@uvJ rof=roof]
  |%
  ++  call
    |=  [=duct err=(unit goof) task=[%vega ~]]
    ?>  =(duct [//arvo ~])
    :_  live
    :~  [[//behn ~] %slip %b %wait ~2026.12.22]
        [[//second ~] %give %wake ~]
        [[//third ~] %give %wake ~]
    ==
  --
=/  tmp  old(van.mod (~(put by van.mod.old) %behn [stub *worm]))
=/  start  (need (link-static [[/first %done ~] ~] tmp))
~|  %startup-moves
?>  =([[/first %done ~] [/second %wake ~] [/third %wake ~] ~] -.start)
=/  timers  (slum .*(+.start [%9 22 %0 1]) [[~ ~] %| %once %bx %$ /timers])
?>  ?=([~ %omen * %noun ^] timers)
::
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
