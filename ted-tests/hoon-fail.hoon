::  programs whose compile must fail the event, with a named cause
::
::    %loop ends a cycle with a non-deterministic failure, which +mule does
::    not catch: a program here would take -test down with it. Each is
::    compiled in the event of a timer of its own. When that event fails it
::    is undone, and behn gives the wake again, with the trace.
::
::    Only such programs belong here: one that fails deterministically goes
::    in /tests. This is a thread, so it runs from a desk's /ted.
::
/-  spider
/+  strandio
=,  strand=strand:spider
=>
|%
::  $case: source text, compiled against the standard library, and the
::  line its trace must hold
::
+$  case  [name=@ta want=tape txt=@t]
::
++  cases
  ^-  (list case)
  :~  ::  an arm's constant is another's, and that one's the first's
      ::
      :+  ~.fold-mutual  "fold-loop"
      '''
      =>  |%  ++  a  ^-(@ ^~(b))  ++  b  ^-(@ ^~(a))  --
      1
      '''
      ::  or its own
      ::
      :+  ~.fold-self  "fold-loop"
      '''
      =>  |%  ++  a  ^-(@ ^~(a))  ++  b  1  --
      b
      '''
      ::  a mold's default is a constant, for $% that of the last case
      ::
      :+  ~.fold-default  "fold-loop"
      '''
      =>  |%  +$  t  $%([%a m=@] [%b m=@ t])  ++  x  1  --
      x
      '''
  ==
::  +take-late: wait for a timer, for the trace if its event failed
::
++  take-late
  |=  until=@da
  =/  m  (strand ,(unit tang))
  ^-  form:m
  |=  tin=strand-input:strand
  ?+  in.tin  `[%skip ~]
      ~  `[%wait ~]
      [~ %sign [%wait @ ~] %behn %wake *]
    ?.  =(`until (slaw %da i.t.wire.u.in.tin))
      `[%skip ~]
    `[%done error.sign-arvo.u.in.tin]
  ==
::
++  run-case
  |=  =case
  =/  m  (strand ,[ok=? =tang])
  ^-  form:m
  =/  name  (trip name.case)
  ;<  now=@da           bind:m  get-time:strandio
  =/  until=@da  (add now ~s1)
  ;<  ~                 bind:m  (send-wait:strandio until)
  ;<  err=(unit tang)   bind:m  (take-late until)
  ?^  err
    ?:  (lien u.err |=(=tank =(want.case ~(ram re tank))))
      (pure:m & leaf+"OK      {name}" ~)
    %+  pure:m  |
    (snoc u.err leaf+"FAILED  {name} (the event failed, not by {want.case})")
  ::  the timer's own event, which the compile is to fail
  ::
  =/  pro
    %-  mule  |.
    (~(mint ut -:!>(..zuse)) %noun (ream txt.case))
  ?-  -.pro
    %&  (pure:m | leaf+"FAILED  {name} (it compiled)" ~)
    %|  (pure:m | (snoc p.pro leaf+"FAILED  {name} (a deterministic error)"))
  ==
--
^-  thread:spider
|=  arg=vase
=/  m  (strand ,vase)
^-  form:m
=/  caz=(list case)  cases
=/  ok=?  &
|-  ^-  form:m
=*  loop  $
?~  caz  (pure:m !>(ok))
;<  res=[ok=? =tang]  bind:m  (run-case i.caz)
%-  (slog (flop tang.res))
loop(caz t.caz, ok &(ok ok.res))
