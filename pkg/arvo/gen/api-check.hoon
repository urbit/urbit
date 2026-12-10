::  /gen/api-check: compare gall's agent API between kelvins
::
::    builds /lib/api-types/hoon on %base (the live kelvin) and on .des (a
::    desk of the previous kelvin, whose build products clay converts to
::    live vases), and checks each type against its counterpart with
::    +nest:ut in both directions.  where types differ, it descends
::    through tagged unions and cells and prints the innermost types that
::    differ.  a vase matches a vase, and a shed a shed: gall converts those
::    between kelvins.
::
::    /lib/api-types/hoon is in base-dev, so a desk of either kelvin that
::    includes base-dev has it.  run this after a kelvin bump, against a
::    desk of the previous kelvin: every type should be ok.
::
::    usage: +api-check %landscape
::
:-  %say
|=  [[now=@da * bec=beak] [des=desk ~] ~]
:-  %tang
=/  build
  |=  =desk
  ^-  vase
  .^(vase %ca /(scot %p p.bec)/[desk]/(scot %da now)/lib/api-types/hoon)
=/  liv  (build %base)
=/  pre  (build des)
=/  liv-vase=type  -:!>(*vase)
=/  pre-vase=type  vase:(need zuse-prev)
=/  liv-shed=type  p:(slap liv [%wing ~[%shed]])
=/  pre-shed=type  p:(slap pre [%wing ~[%shed]])
=/  names=(list term)
  :~  %task  %gift  %bowl
      %agent-card  %agent-note  %agent-task  %agent-gift  %agent-sign
      %agent-call  %rand-input  %rand-card  %rand-bowl
  ==
|^  ^-  tang
    %-  zing
    %+  turn  names
    |=  nam=term
    =/  out
      (check nam ~ p:(slap liv [%wing ~[nam]]) p:(slap pre [%wing ~[nam]]) ~)
    ?~(out [leaf+"ok {(trip nam)}"]~ out)
::  +check: lines for live type .l against previous type .p, at .tag
::
++  check
  |=  [nam=term tag=(list @tas) l=type p=type seen=(set [type type])]
  ^-  tang
  =/  where=tape  "{(trip nam)} {<(flop tag)>}"
  ?:  (~(has in seen) [l p])  ~
  =.  seen  (~(put in seen) [l p])
  ?:  (same l p)  ~
  ?:  &((same l liv-vase) (same p pre-vase))  ~
  ?:  &((same l liv-shed) (same p pre-shed))  ~
  ?:  (gth (lent tag) 16)  [leaf+"DIFF {where} (too deep)"]~
  =/  lt  (tags l)
  =/  pt  (tags p)
  ?:  &(?=(^ lt) ?=(^ pt))
    %-  zing
    %+  turn  ~(tap in (~(uni in ~(key by u.lt)) ~(key by u.pt)))
    |=  k=[? @tas]
    ^-  tang
    =/  a  (~(get by u.lt) k)
    =/  b  (~(get by u.pt) k)
    =/  kt=@tas  ?:(-.k +.k ?:(=('*' +.k) '*' (cat 3 '@' +.k)))
    ?~  a  [leaf+"ONLY PREVIOUS {where} {<kt>}"]~
    ?~  b  [leaf+"ONLY LIVE {where} {<kt>}"]~
    (check nam [kt tag] u.a u.b seen)
  =/  lb  (base l)
  =/  pb  (base p)
  ?:  &(?=([%cell *] lb) ?=([%cell *] pb))
    %+  weld
      (check nam ['-' tag] p.lb p.pb seen)
    (check nam ['+' tag] q.lb q.pb seen)
  :~  leaf+"DIFF {where}"
      leaf+"  live:     {(show l)}"
      leaf+"  previous: {(show p)}"
  ==
::
++  show
  |=  t=type
  ^-  tape
  =/  s  ~(ram re (~(dunk ut t) %$))
  ?:  (lte (lent s) 300)  s
  (weld (scag 300 s) "...")
::  +same: whether each type nests in the other
::
++  same
  |=  [a=type b=type]
  ^-  ?
  =/  x  (mule |.((~(nest ut a) | b)))
  =/  y  (mule |.((~(nest ut b) | a)))
  &(?=(%& -.x) p.x ?=(%& -.y) p.y)
::  +tags: a union of constants and tagged cells, by constant
::
::    a key is [| atom] for a constant and [& tag] for a cell with
::    constant head .tag, which maps to the union of those cells' tails.
::    one cell whose head is not constant (as in a unit, list or map) is
::    allowed, under [| '*'].
::
++  tags
  |=  t=type
  ^-  (unit (map [? @tas] type))
  =|  m=(map [? @tas] type)
  =/  l  (cells t)
  |-  ^-  (unit (map [? @tas] type))
  ?~  l  ?:(=(~[[| '*']] ~(tap in ~(key by m))) ~ `m)
  ?:  ?=([%atom @ ^] i.l)
    $(l t.l, m (~(put by m) [| u.q.i.l] i.l))
  ?.  ?=([%cell *] i.l)  ~
  =/  h  (base p.i.l)
  =/  k=[? @tas]
    ?:  ?=([%atom @ ^] h)  [& u.q.h]
    ?:  (~(has by m) [| '*'])  [| '**']
    [| '*']
  ?:  =([| '**'] k)  ~
  =/  old  (~(get by m) k)
  $(l t.l, m (~(put by m) k ?.(-.k i.l ?~(old q.i.l (fork u.old q.i.l ~)))))
::  +cells: the branches of a union, flattened
::
++  cells
  |=  t=type
  ^-  (list type)
  =/  b  (base t)
  ?.  ?=([%fork *] b)  ~[b]
  (zing (turn ~(tap in p.b) cells))
::  +base: .t without holds, faces and hints
::
++  base
  |=  t=type
  ^-  type
  ?+  t  t
    [%hold *]  $(t ~(repo ut t))
    [%face *]  $(t q.t)
    [%hint *]  $(t q.t)
  ==
--
