/+  to-agent-v1
/+  default-agent
!:
|%
+$  card  card:agent:gall
+$  command  $@(=test [=desk =test])
+$  test  ?(%agents %marks %generators %threads)
+$  state
  $:  app=(set path)
      app-ok=?
      mar=(set path)
      mar-ok=?
      gen=(set path)
      gen-ok=?
      ted=(set path)
      ted-ok=?
  ==
--
%-  to-agent-v1
^-  form:agent:gall
=|  =state
|_  =bowl:gall
+*  this  .
    def   ~(. (default-agent this %|) bowl)
::
++  on-init   on-init:def
++  on-save   on-save:def
++  on-load   on-load:def
++  on-poke
  |=  [=mark =vase]
  ^-  [(list card) _this]
  ?>  (team:title [our src]:bowl)
  =+  !<(cmd=command vase)
  =?  cmd  ?=(@ cmd)
    [q.byk.bowl test.cmd]
  ?>  ?=(^ cmd)
  |^
  ?-  test.cmd
    %marks       test-marks
    %agents      test-agents
    %generators  test-generators
    %threads     test-threads
  ==
  ::
  ++  test-marks
    =|  fex=(list card)
    ^+  [fex this]
    ?>  =(~ mar.state)
    =.  mar-ok.state  %.y
    =+  .^(paz=(list path) ct+(en-beam now-beak /mar))
    |-  ^+  [fex this]
    ?~  paz  [(flop fex) this]
    =/  xap=path  (flop i.paz)
    ?.  ?=([%hoon *] xap)
      $(paz t.paz)
    =/  mak=^mark
      %-  crip
      %+  turn  (tail (spud (tail (flop (tail xap)))))
      |=(c=@tD `@tD`?:(=('/' c) '-' c))
    =/  sing=card
      :+  %pass  /build/mar/[mak]
      [%arvo %clay %read ~ our.bowl desk.cmd %sing %b da+now.bowl /[mak]]
    %_  $
      paz        t.paz
      fex        [sing fex]
      mar.state  (~(put in mar.state) /mar/[mak])
    ==
  ::
  ++  test-agents
    =|  fex=(list card)
    ^+  [fex this]
    ?>  =(~ app.state)
    =.  app-ok.state  %.y
    =+  .^(app-arch=arch cy+(en-beam now-beak /app))
    =/  daz  (sort ~(tap in ~(key by dir.app-arch)) |=((pair) !(aor p q)))
    |-  ^+  [fex this]
    ?~  daz  [fex this]
    =/  dap-pax=path  /app/[i.daz]/hoon
    =/  dap-arch  .^(arch cy+(en-beam now-beak dap-pax))
    ?~  fil.dap-arch
      $(daz t.daz)
    =/  sing=card
      :+  %pass  /build/app/[i.daz]
      [%arvo %clay %read ~ our.bowl desk.cmd %sing %a da+now.bowl dap-pax]
    %_  $
      daz        t.daz
      fex        [sing fex]
      app.state  (~(put in app.state) /app/[i.daz])
    ==
  ::
  ++  test-generators
    =|  fex=(list card)
    ^+  [fex this]
    ?>  =(~ gen.state)
    =.  gen-ok.state  %.y
    =+  .^(paz=(list path) ct+(en-beam now-beak /gen))
    |-  ^+  [fex this]
    ?~  paz  [(flop fex) this]
    =/  xap=path  (flop i.paz)
    ?.  ?=([%hoon *] xap)
      $(paz t.paz)
    =/  sing=card
      :+  %pass  build+i.paz
      [%arvo %clay %read ~ our.bowl desk.cmd %sing %a da+now.bowl i.paz]
    %_  $
      paz        t.paz
      fex        [sing fex]
      gen.state  (~(put in gen.state) i.paz)
    ==
  ::
  ++  test-threads
    =|  fex=(list card)
    ^+  [fex this]
    ?>  =(~ ted.state)
    =.  ted-ok.state  %.y
    =+  .^(paz=(list path) ct+(en-beam now-beak /ted))
    |-  ^+  [fex this]
    ?~  paz  [(flop fex) this]
    =/  xap=path  (flop i.paz)
    ?.  ?=([%hoon *] xap)
      $(paz t.paz)
    =/  sing=card
      :+  %pass  build+i.paz
      [%arvo %clay %read ~ our.bowl desk.cmd %sing %a da+now.bowl i.paz]
    %_  $
      paz        t.paz
      fex        [sing fex]
      ted.state  (~(put in ted.state) i.paz)
    ==
  ++  now-beak  [our.bowl desk.cmd da+now.bowl]
  --
++  on-watch  on-watch:def
++  on-leave  on-leave:def
++  on-peek   on-peek:def
++  on-agent  on-agent:def
++  on-arvo
  =>  |%
      ++  report
        |*  [=path ok=?]
        =/  =tank  leaf+"{?:(ok "built " "FAILED")}  {(spud path)}"
        ~>(%slog.[0 tank] same)
      --
  ::
  |=  [=wire gift=gift-user-v1:gall]
  ^-  [(list card) _this]
  ?.  ?&  ?=([%build *] wire)
          ?=([%clay %read *] gift)
      ==
    (on-arvo:def wire gift)
  =/  =path  t.wire
  ?+    path  ~|(path+path !!)
      [%app *]
    =/  ok
      ?~  riot.gift  |
      (~(nest ut -:!>(*agent:gall)) | -:!<(vase q.r.u.riot.gift))
    %-  (report path ok)
    =?  app-ok.state  !ok  %.n
    =.  app.state  (~(del in app.state) path)
    ~?  =(~ app.state)
      ?:(app-ok.state %all-agents-built %some-agents-failed)
    [~ this]
  ::
      [%mar *]
    =/  ok  ?=(^ riot.gift)
    %-  (report path ok)
    =?  mar-ok.state  !ok  %.n
    =.  mar.state  (~(del in mar.state) path)
    ~?  =(~ mar.state)
      ?:(mar-ok.state %all-marks-built %some-marks-failed)
    [~ this]
  ::
      [%gen *]
    =/  ok  ?=(^ riot.gift)
    %-  (report path ok)
    =?  gen-ok.state  !ok  %.n
    =.  gen.state  (~(del in gen.state) path)
    ~?  =(~ gen.state)
      ?:(gen-ok.state %all-generators-built %some-generators-failed)
    [~ this]
  ::
      [%ted *]
    =/  ok  ?=(^ riot.gift)
    %-  (report path ok)
    =?  ted-ok.state  !ok  %.n
    =.  ted.state  (~(del in ted.state) path)
    ~?  =(~ ted.state)
      ?:(ted-ok.state %all-threads-built %some-threads-failed)
    [~ this]
  ==
++  on-fail   on-fail:def
--
