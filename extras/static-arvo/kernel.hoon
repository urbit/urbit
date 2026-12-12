!:
::  The linker supplies sol, keys and Zuse. It appends
::  installed, read-at, send-to and give-to as the subject of the final =< below.
::
=>  |%
    +$  frame  [now=@da eny=@uvJ rof=roof]
    ::  Jael and Ames can address %init and %plea by arbitrary term.
    ::  Reject an incompatible tag before calling the selected vane.
    +$  request
      $~  [%b %wake ~]
      $%  note-arvo
          [@tas %soft *]
          [@tas $>(?(%init %plea %trim) vane-task)]
      ==
    ::  Lick has a null note type. A null forward move is never valid.
    +$  mail  $@(~ $%(request [%$ waif]))
    +$  action  [=duct (wite mail gift-arvo)]
    +$  pending  (list [from=germ todo=(list action)])
    +$  result  (each (pair (list ovum) _sol) (trap ^))
    --
=<  |%
    ++  load
      |=  hir=$<(%grub heir)
      ^-  ^
      ~>  %spin.['load/arvo']
      =/  old  (restore-state hir)
      ::  A legacy snapshot may predate the opt-in sources.
      =/  has-link  (~(has of fat.mod.old) /sys/static/link)
      ~|  %invalid-static-kernel
      ?>  =(has-link (~(has of fat.mod.old) /sys/static/kernel))
      =?  fat.mod.old  !has-link
        =.  fat.mod.old
          (~(put of fat.mod.old) /sys/static/link (need (~(get of fat.sol) /sys/static/link)))
        (~(put of fat.mod.old) /sys/static/kernel (need (~(get of fat.sol) /sys/static/kernel)))
      ?:  =(*debt debt.hir)
        [~ (need (link-static old))]
      =/  pit  !>(..part)
      =/  vil  (viol p.pit)
      (finish loop:(~(jump le:part [pit vil] old) debt.hir))
    ++  peek
      |=  [lyc=gang nom=(each path $%([%once vis=view syd=desk tyl=spur] [%beam omen]))]
      ^-  (unit (cask))
      ~>  %spin.['peek/arvo']
      =/  hap=(unit [pat=? omen])
        ?-  nom
          [%& *]        ?~(mon=(de-omen p.nom) ~ `[| u.mon])
          [%| %beam *]  `[| vis bem]:p.nom
          [%| %once *]  `[& vis.p.nom [our.sol syd.p.nom da/now.sol] tyl.p.nom]
        ==
      ?~  hap  ~
      =/  pro  (inspect lyc / [vis bem]:u.hap)
      ?:  |(?=(~ pro) ?=(~ u.pro))  ~
      =/  dat=(cask)  [p q.q]:u.u.pro
      ?.  pat.u.hap  `dat
      `[%omen (en-omen [vis bem]:u.hap) dat]
    ++  poke
      |=  [wen=@da ovo=ovum]
      ^-  ^
      ~>  %spin.['poke/arvo']
      ~|  poke/p.card.ovo
      =:  eny.sol  (shaz (cat 3 eny.sol wen))
          now.sol  wen
        ==
      =/  pro  (work ovo)
      ?-  -.pro
        %&  [p.p.pro ..poke(sol q.p.pro)]
        %|  $:p.pro
      ==
    ++  wish
      |=  txt=@
      ~>  %spin.['wish/arvo']
      q:(slap !>(..zuse) (ream txt))
    --
=<  |%
    ::  Reconstruct the versioned migration format only at a handoff.
    ::  The original updater owns +stay/+load, version checks, and
    ::  upgrades of Arvo and Hoon themselves.
    ++  snapshot
      ^-  soul
      =/  nav  !>(van.sol)
      :*  [our now eny]:sol
          lac.sol
          zen.sol
          fat.sol
          !>(..lull)
          !>(..zuse)
          %-  ~(gas by *(map term vane))
          %+  turn  keys
          |=  key=term
          [(grow key) (slap nav [%limb key]) *worm]
      ==
    ++  finish
      |=  pro=(each (pair (list ovum) soul) (trap ^))
      ^-  ^
      ?-  -.pro
        %&  [p.p.pro (need (link-static q.p.pro))]
        %|  $:p.pro
      ==
    ++  upgrade
      |=  [run=pending out=(list ovum) fil=(list (pair path (cask)))]
      ^-  ^
      =/  pit  !>(..part)
      =/  vil  (viol p.pit)
      =/  eng  le:part
      =.  +<.eng  [[pit vil] snapshot]
      =.  out.eng  out
      =.  run.eng
        %+  turn  run
        |=  [from=germ todo=(list action)]
        ^-  plan
        [from -:(~(refine-moves me:part *worm vil) !>(todo))]
      ::  +poke:le enqueues %what without advancing the clock again.
      ::  Drain the suspended event before specializing the new state.
      (finish loop:(poke:eng //arvo %what fil))
    ++  inspect
      ^-  roof
      |=  [lyc=gang pov=path omen]
      ^-  (unit (unit cage))
      =/  [way=term car=term]
        ?^  vis  vis
        ?.  =(2 (met 3 vis))  [vis %$]
        [(end 3 vis) (rsh 3 vis)]
      ?.  =(%$ way)
        =/  key  (end 3 way)
        ?.  |(=(way key) =(way (grow key)))  ~
        (read-at key now.sol inspect [lyc pov car bem])
      ?.  &(=(our.sol p.bem) =(%$ q.bem) =([%da now.sol] r.bem))  ~
      ?+  s.bem  ~
        [%whey ~]  ``mass/!>(report)
        [%fad %lac ~]  ``noun/!>(lac.sol)
        [%zen %lag ~]  ``noun/!>(lag.zen.sol)
        [%zen %ver ~]  ``noun/!>(ver.zen.sol)
        [%mod %fat *]  ``noun/!>((~(dip of fat.sol) t.t.s.bem))
      ==
    ++  report
      ^-  mass
      ::  Measure the stored gates directly. The migration vases and
      ::  their caches do not exist during normal operation.
      :+  %arvo  %|
      :~  hoon+&+..ride
          hex+&+..part
          lull+&+..lull
          zuse+&+..zuse
          fat+&+fat.sol
          :-  %vane
          :-  %|
          %+  turn  installed
          |=  [nam=term gat=*]
          ^-  mass
          =;  mas=(list mass)
            nam^|+(welp mas [dot+&+gat ~])
          =/  bem=beam  [[our.sol %$ da+now.sol] //whey]
          ?~  met=(inspect [~ ~] / [nam %x] bem)  ~
          ?~  u.met  ~
          ~|  mass+nam
          ;;((list mass) q.q.u.u.met)
      ==
    ::  Run a depth-first stack of move lists. Each list has a source
    ::  vane for %pass and %give. %slip keeps the original duct.
    ++  work
      |=  ovo=ovum
      ^-  result
      =|  out=(list ovum)
      =|  run=pending
      =|  err=(unit goof)
      ~?  !lac.sol  ["" %unix p.card.ovo wire.ovo now.sol]
      ::  Reject malformed input even when the event bypasses dispatch.
      ?>  !=(~ wire.ovo)
      ?:  ?=(%wyrd p.card.ovo)
        =/  ver  ;;(vere q.card.ovo)
        ?>  (sane:wyrd kel.ver)
        %-  %+  need:wyrd  kel.ver
            ^-  wynn
            ~[hoon/hoon-version arvo/arvo lull/lull zuse/zuse]
        =?  lag.zen.sol  !=(rev.ver.zen.sol rev.ver)  |
        &/[~ sol(ver.zen ver)]
      ?:  ?=(%wack p.card.ovo)
        ?>  ?=(@ q.card.ovo)
        &/[~ sol(eny (shaz (cat 3 eny.sol q.card.ovo)))]
      =^  err=(unit goof)  ovo
        ?.  ?=(%crud p.card.ovo)  [err ovo]
        =/  bad  ;;($>(%crud wasp) card.ovo)
        [`goof.bad ovum.bad]
      =?  lag.zen.sol  ?&  ?=(^ err)
                          ?=(%exit mote.u.err)
                          ?=([[%leaf *] *] tang.u.err)
                          =(%wyrd (crip p.i.tang.u.err))
                      ==
        &
      ?>  ?=(^ wire.ovo)
      =/  way  i.wire.ovo
      =/  req=mail
        ?:  =(%$ way)  [%$ ;;(waif card.ovo)]
        ?>  |(=(way (end 3 way)) =(way (grow (end 3 way))))
        [(end 3 way) %soft card.ovo]
      =.  run  [[[%$ ~] [[~ %pass t.wire.ovo req] ~]] ~]
      |-  ^-  result
      ?~  run  &/[(flop out) sol]
      ?:  =(~ todo.i.run)  $(run t.run)
      =/  who  vane.from.i.run
      =/  bars  bars.from.i.run
      =^  act  todo.i.run  ?>(?=(^ todo.i.run) todo.i.run)
      =^  bal  err
        ?.  ?=(%hurl +<.act)  [+.act err]
        [wite.+.act `goof.+.act]
      =/  env=frame  [now.sol eny.sol inspect]
      ?:  ?=(%give -.bal)
        ?>  ?=([[@ *] *] -.act)
        =+  [[back wir] hen]=-.act
        ::  %drip explicitly conveys a vase. Recover its declared gift
        ::  before dispatching the reply into the receiving vane.
        =/  gif=gift-arvo
          ?.  ?=(%meta -.gift.bal)  gift.bal
          !<(gift-arvo p.gift.bal)
        ~?  !lac.sol  [%give who back -.gif wir]
        ?:  =(%$ back)
          ?>  =(~ hen)
          $(out [[wir gif] out], err ~)
        ?>  =(back (grow (end 3 back)))
        ~|  wire=wir
        ~|  bar-stack=[hen bars]
        =^  mov  van.sol  (give-to (end 3 back) env wir hen err who gif)
        $(run [[[back hen bars] mov] run], err ~)
      =/  hen=duct
        ?:(?=(%pass -.bal) [[who wire.bal] -.act] -.act)
      =/  msg=mail  ?:(?=(%pass -.bal) +>.bal +.bal)
      ?>  ?=(^ msg)
      ~?  !lac.sol  [-.bal who -.msg +<.msg hen]
      ?:  ?=(%$ -.msg)
        ?>  ?=(~ err)
        =/  w  ;;(waif +.msg)
        ?-  -.w
          %what  |/|.((upgrade run out p.w))
          %whey  $(out [[//arvo %mass report] out])
          %verb  $(lac.sol ?~(p.w !lac.sol u.p.w))
          %whiz  $
          %trim
            =/  all
              %+  turn  keys
              |=(k=term `action`[~ %pass /arvo k w])
            $(run [[[%$ ~] all] run])
        ==
      ::  Explicit meta notes use the target's existing +harden path.
      =/  task=request
        ?:  ?=(%meta +<.msg)  [-.msg %soft q.+>.msg]
        msg
      ~|  bar-stack=[hen bars]
      =^  mov  van.sol  (send-to env hen err task)
      $(run [[[(grow -.task) hen bars] mov] run], err ~)
    --
