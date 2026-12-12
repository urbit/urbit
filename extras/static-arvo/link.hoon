!:
::  Link-time helpers. The compiler still has to prove every generated call.
::
=>  |%
    ::  Only probe imported Ames gates whose inferred type is a union.
    ::  Preserve an already precise gate and its original type verbatim.
    ++  forked
      |=  typ=type
      ^-  ?
      ?+  typ  |
        [%fork *]  &
        [%face *]  $(typ q.typ)
        [%hint *]  $(typ q.typ)
        [%hold *]  $(typ ~(repo ut typ))
      ==
    ++  guard
      |=  req=type
      ^-  tape
      ::  Ordinary notes already discriminate the target via +note-arvo.
      ::  Only the two target-polymorphic cases need additional checks.
      =/  ini  (~(nest ut req) | -:!>([%init ~]))
      =/  ple  (~(nest ut req) | -:!>([%plea *ship *plea:ames]))
      %+  weld
        ?:(ini "" "?>  !?=(%init +<.msg)  ")
      ?:(ple "" "?>  !?=(%plea +<.msg)  ")
    ::  Duct routing determines which +take will see a gift. Extract
    ::  the allowed source and gift tags from its private sign type.
    ++  mask
      |=  [dep=@ud typ=type]
      ^-  tape
      ?:  =(0 dep)  "*"
      ?+    typ  ~|(%unsupported-tag !!)
        %noun        "*"
        [%atom *]
          ?~  q.typ  "*"
          ?>  ((sane %tas) u.q.typ)
          "%{(trip u.q.typ)}"
        [%cell *]    "[{(mask 1 p.typ)} {(mask (dec dep) q.typ)}]"
        [%fork *]
          =/  pats  (turn ~(tap in p.typ) |=(t=type (mask dep t)))
          "?({(zing (join " " pats))})"
        [%face *]    $(typ q.typ)
        [%hint *]    $(typ q.typ)
        [%hold *]    $(typ ~(repo ut typ))
      ==
    --
::  Build a named tuple from the installed sources in deterministic order.
::
|=  [prev=soul kernel=cord rebuild=?]
^-  vase
=+  zus=zus.mod.prev
=+  fat=fat.mod.prev
=/  names  (sort ~(tap in ~(key by dir:(~(dip of fat) /sys/vane))) aor)
::  A cold build must never discard live gates. On import, every installed
::  gate must match a source name and every name must have a gate.
::
?>  ?:(rebuild =(~ van.mod.prev) =(~(wyt by van.mod.prev) (lent names)))
=/  mods
  %+  turn  names
  |=  nam=@ta
  ?>  ((sane %tas) nam)
  =/  way  `@tas`nam
  =/  key  (end 3 way)
  ?>  =(way (grow key))
  =/  fresh
    ?.  rebuild  vase:(~(got by van.mod.prev) way)
    =/  fil  (need (~(get of fat) /sys/vane/[way]))
    ?>  ?=([%hoon @] fil)
    (create:va:part our.prev zus way /sys/vane/[way]/hoon q.fil)
  =/  gat
    ?.  &(=(%ames way) |(rebuild (forked p.fresh)))  fresh
    ::  Ames starts with a larval gate. +load also returns a union of
    ::  larval and adult gates. A tuple fixed at that union would keep
    ::  the obsolete larval +stay type across later kernel upgrades.
    ::  +call returns the precise adult gate. On import verify that this
    ::  probe has no effects and changes no state.
    =/  rig  (slym fresh [now.prev eny.prev *roof])
    =/  sam  !>([`duct`[//arvo ~] *(unit goof) %vega ~])
    =/  pro  (slam (slap rig [%limb %call]) sam)
    ?>  =(~ -.q.pro)
    =/  adult  (slot 3 pro)
    =.  +<.q.adult  [*@da *@uvJ *roof]
    ?>  |(rebuild =(q.fresh q.adult))
    adult
  [way `@tas`key gat]
=/  van
  |-  ^-  vase
  ?~  mods  !!
  =+  [way key gat]=i.mods
  =/  one=vase  [[%face key p.gat] q.gat]
  ?~  t.mods  one
  (slop one $(mods t.mods))
=/  cfg
  !>  :*  our=our.prev
          now=now.prev
          eny=eny.prev
          lac=lac.fad.prev
          zen=zen.prev
          fat=fat.mod.prev
      ==
=/  sol  (slop cfg van(p [%face %van p.van]))
::  The kernel retains no copy of the previous state or linker sample.
::
=/  keys  (turn mods |=([term key=term *] key))
=/  sub  (slop sol(p [%face %sol p.sol]) (slop !>(keys=keys) zus))
=/  cases=(list [tape tape tape])
  %+  turn  mods
  |=  [way=term key=term gat=vase]
  =/  rig  (slym gat [*@da *@uvJ *roof])
  ::  +27 is the task in [duct dud task] at +6 of +call.
  ::  +55 is the sign in [wire duct dud sign] at +6 of +take.
  =/  req  p:(slot 27 (slap rig [%limb %call]))
  =/  sig  p:(slot 55 (slap rig [%limb %take]))
  =/  tag  (trip key)
  =/  sel  "{tag}.van.sol"
  =/  skip  (~(nest ut -:!>(~)) | sig)
  ::  Never retain a roof (and the whole pre-event state) in the tuple.
  =/  save  "  [mov van.sol({tag} nex(+< *frame))]"
  =/  call  "=+  [mov nex]=(call:({sel} env) hen err +.msg)"
  =/  take  "=+  [mov nex]=(take:({sel} env) wir hen err syn)"
  :*  "%{tag}  (scry:({sel} clock *@uvJ sky) query)"
      "%{tag}  {(guard req)}{call}{save}"
      ?:  skip  "%{tag}  !!"
      "%{tag}  ?>  ?=({(mask 2 sig)} syn)  {take}{save}"
  ==
::  The kernel template ends with =< and the public and routing cores.
::  Finish the subject with three typed dispatch arms and the list
::  of actual gate nouns used by the memory report.
::
=/  lf=tape  [`@tD`10 ~]
=/  lines
  ^-  (list tape)
  :~  (trip kernel)
      "|%"
      "++  installed"
      "  ^-  (list [term *])"
      "  :~"
      %-  zing
      %+  turn  keys
      |=  k=term
      "[%{(trip (grow k))} {(trip k)}.van.sol]  "
      "  =="
      "++  read-at"
      "  |=  [key=term clock=@da sky=roof query=[gang path term beam]]"
      "  ^-  (unit (unit cage))"
      "  ?+  key  ~"
      (zing (join lf (turn cases |=([a=tape *] a))))
      "  =="
      "++  send-to"
      "  |=  [env=frame hen=duct err=(unit goof) msg=request]"
      "  ^-  [(list action) _van.sol]"
      "  ?>  !?=(%meta +<.msg)"
      "  ?+  -.msg  !!"
      (zing (join lf (turn cases |=([* b=tape *] b))))
      "  =="
      "++  give-to"
      "  |=  [key=term env=frame wir=wire hen=duct err=(unit goof) syn=[term gift-arvo]]"
      "  ^-  [(list action) _van.sol]"
      "  ?+  key  !!"
      (zing (join lf (turn cases |=([* * c=tape] c))))
      "  =="
      "--"
  ==
(slap sub (rain /static/kernel (crip (zing (join lf lines)))))
