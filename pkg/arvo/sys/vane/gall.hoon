!:
::  ::  %gall, agent execution
!?  163
::
::::
|=  our=ship
::  veb: verbosity flags
::
=/  veb-all-off
  ::  TODO: add more flags?
  ::
  :*  odd=`?`%.n  ::  unusual events
  ==
=,  gall
=>
|%
+|  %helpers
::  +vez: the vases an agent trades with the kernel, converted
::
::    agents, gall, $deal and $unto all use version 1's vases, hoon 136's
::    (+v1 in lull): what one agent sends another is never converted.  the
::    rest of the kernel uses this kelvin's vases, so what an agent trades
::    with it is converted: +bowl, +gift and +call are what the agent is
::    given, +peek and +cards what it produces (see +agent-v1 in zuse).
::
::    .zuv is the kelvin of the agent's compiler: a desk that ships its own
::    kernel (see +has-own-kernel in clay) may be of the previous one.  a
::    %syscall is of this kelvin, so an agent compiled by another is given
::    [%unsupported ~] in its place, and fails if it sends one.  a .zuv of
::    0 is a yoke from before .zuv was recorded, compiled here.
::
++  vez
  |=  zuv=@ud
  |%
  ++  w  (agent-v1 v1-live v1 vase-down vase-up)
  ::  +here: whether the agent was compiled by this kelvin
  ::
  ++  here  |(=(0 zuv) =(zuse zuv))
  ::  +sim: the previous kelvin's conversions, for an agent compiled by it
  ::
  ++  sim
    ?:  here  ~
    =/  pre  zuse-prev
    ?.  &(?=(^ pre) =(zuse.u.pre zuv))
      ~|([%gall-unsupported-kelvin zuv] !!)
    pre
  ::  what the agent is given
  ::
  ++  bowl  |=(b=bowl:gall (bowl:w b))
  ++  gift
    |=  g=gift-user-v1
    ?:  &(?=([%syscall *] g) !here)  [%unsupported ~]
    (gift:w g)
  ++  call
    |=  c=call-in
    ^-  call:agent:gall:v1
    ?.  ?=(%on-arvo -.c)  c
    c(gift (gift gift.c))
  ::  what the agent produces
  ::
  ++  peek  |=(o=(unit (unit cage:v1)) (peek:w o))
  ::  +check: fail if an agent compiled by another kelvin sends a %syscall
  ::
  ++  check
    |=  caz=(list card:agent:gall:v1)
    ^+  caz
    ?:  here  caz
    %+  turn  caz
    |=  car=card:agent:gall:v1
    ?<  ?|  ?=([%pass * %arvo %syscall *] car)
            ?=([%pass * %dole * %arvo %syscall *] car)
            ?=([%slip %arvo %syscall *] car)
            ?=([%slip %dole * %arvo %syscall *] car)
        ==
    car
  ++  cards
    |=  caz=(list card:agent:gall:v1)
    ^-  (list card-in)
    %+  turn  caz
    |=  car=card:agent:gall:v1
    ^-  card-in
    ?-  -.car
      %give  car
      %pass  car(q (note q.car))
      %slip  car(p (note p.car))
    ==
  ++  note
    |=  n=note:agent:gall:v1
    ^-  note-in
    ?-  -.n
      %dole            n(rote (rote rote.n))
      ?(%agent %arvo)  (rote n)
    ==
  ++  rote
    |=  r=rote:agent:gall:v1
    ^-  rote-in
    ?-  -.r
      %agent  r
      %arvo   [%arvo (task-user:w +.r)]
    ==
  --
::  +deal-down, +unto-down: the kernel's $deal and $unto, as gall's own
::  +unto-gift: the gift that tells .duct an $unto: gall's own to gall,
::  the kernel's to any other vane
::
++  deal-down
  |=  d=deal
  ^-  deal-v1
  ?:  ?=(%raw-poke -.d)  d
  (task:agent-v1-live d)
::
++  unto-down
  |=  u=unto
  ^-  unto-v1
  ?:  ?=(%raw-fact -.u)  u
  (sign:(agent-v1 v1-live v1 vase-down vase-up) u)
::
++  unto-gift
  |=  [=duct u=unto-v1]
  ^-  gift:gall
  ?:  ?=([[%gall *] *] duct)  [%unto-v1 u]
  :-  %unto
  ?:  ?=(%raw-fact -.u)  u
  (sign:agent-v1-live u)
::  +save-agent: an agent's state, from its +on-save
::
::    agents of other versions are refused at install (see +mo-receive-core).
::
++  save-agent
  |=  =agent-any
  ^-  vase:h136
  ?>  ?=(%agent-v1 -.agent-any)
  on-save:fom.agent-any
::  +trace: print if .verb is set and we're tracking .dude
::
++  trace
  |=  [verb=? =dude dudes=(set dude) print=(each tape tang)]
  ^+  same
  ?.  verb
    same
  ?.  =>  [dude=dude dudes=dudes in=in]
      ~+  |(=(~ dudes) (~(has in dudes) dude))
    same
  ?:  ?=(%.n -.print)
    %+  slog
      :-  %leaf  %+  weld  "gall: "
      ?:  =(%$ dude)  ""
      "{<dude>}: "
    +.print
  %-  slog
  ^-  tang
  :-  :-  %leaf
      ^-  tape
      ;:    weld
          "gall: "
        ::
          ?:  =(%$ dude)  ""
          "{<dude>}: "
        ::
          `tape`+.print
      ==
  ~
::
++  frag-to-tang
    |=  =frag:agent
    ^-  tang
    :_  tang.frag
    ?-  from.frag
      %crash  'agent crashed'
      %perms  'permission denied'
    ==
::
::  $bug: debug printing configuration
::
::    veb: verbosity toggles
::    dudes: app filter; if ~, print for all
::
+$  bug
  $:  veb=_veb-all-off
      dudes=(set dude)
  ==
::
+|  %main
::
::  $move: Arvo-level move
::
+$  move  [=duct move=(wind note-arvo gift-arvo)]
::  $state-21: overall gall state, versioned
::
+$  state-21  [%21 state]
::  $state: overall gall state
::
::    system-duct: TODO document
::    outstanding: outstanding request queue
::    contacts: other ships we're in communication with
::    yokes: running agents
::    blocked: moves to agents that haven't been started yet
::    bug: debug printing configuration
::    leaves: retry nacked %leaves timer, if set
::    flubs: list of flubed apps, per ship
::    halts: list of missing/suspended apps, per ship
::
+$  state
  $+  state
  $:  system-duct=duct
      outstanding=(map [wire duct] (qeu remote-request))
      contacts=(set ship)
      yokes=(map term yoke)
      blocked=(map term (qeu blocked-move))
      =bug
      leaves=(unit [=duct =wire date=@da])
      flub-ducts=(map ship duct)
      flubs=(jug ship app=term)
      halts=(jug app=term [ship =duct])
      perms=(map desk [peg=(set perm) peq=(set perm)])
  ==
::  $routes: new cuff; TODO: document
::
+$  routes
  $:  disclosing=(unit (set ship))
      attributing=[=ship =path]
  ==
+$  brood  [=coop =hutch]
::
+$  gall-resource
  $:  =wire
  $%  [%poke =gill]
  ==  ==
::
::  $yoke: agent runner state
::
::    control-duct: TODO document
::    run-nonce: unique for each rebuild (really: nuke & restart)
::    sub-nonce: app-wide global %watch nonce
::    stats: TODO document
::    bitt: incoming subscriptions
::    boat: outgoing subscriptions
::    boar: and their nonces
::    code: most recently loaded code
::    agent: agent core
::    beak: compilation source
::    marks: mark conversion requests
::    sky: scry bindings
::    ken: open keen requests
::
+$  yoke
  $%  [%nuke sky=(map spur @ud) cop=(map coop hutch)]
      $:  %live
          control-duct=duct
          run-nonce=@t
          sub-nonce=_1
          =stats
          =bitt
          =boat
          =boar
          resources=(set arvo-resource)
          resource-deets=(map arvo-resource resource-deet)  ::TODO  rename???
          code=*
          agent=(each agent-any [clean=? state=vase:h136])
          =beak
          zuv=@ud  ::  agent's zuse kelvin (=zuse for native agents)
          marks=(map duct mark)
          sky=farm
          gem=(jug coop [path page])
  ==  ==
::  $blocked-move: enqueued move to an agent
::
+$  blocked-move  [=duct =routes move=(each deal-v1 unto-v1)]
::  $card-in: an agent's card as gall handles it: version 1's, but with a
::  kernel task's vases converted to this kelvin's (see +cards in +vez)
::
+$  card-in  (wind note-in gift:agent:gall:v1)
+$  note-in
  $%  rote-in
      [%dole from=desk rote=rote-in]
  ==
+$  rote-in
  $%  [%agent [=ship name=term] task=task:agent:gall:v1]
      [%arvo task-user-v1]
  ==
::  $call-in: what failed, for an agent's +on-fail; a kernel gift's vases
::  are this kelvin's until it is handed over (see +call in +vez)
::
+$  call-in
  $%  [%on-agent =wire sign=sign:agent:gall:v1]
      [%on-leave =path]
      [%on-arvo =wire gift=gift-user-v1]
  ==
::
::  $fine-request: key exchange request for $coop
::
+$  fine-request
  [%0 =path]
::
::  $fine-response: key exchange response for $coop
::
+$  fine-response
  [%0 bod=(unit brood)]
::
+$  ames-response
  $%  [%d =mark noun=*]
      [%x ~]
  ==
::
+$  flub-request  [%0 ~]
::
+$  flub-response
  $:  %0
      ::  we could remove bone, and halt every outstanding flow but this could
      ::  mean that a flow that was acked right before the agent got suspended
      ::  but for which the ack packet arrived after the %boon %flub, won't be
      ::  handled and dropped in %ames
      ::
      $%  [%flub foreign-agent=term =bone:ames]
          [%spur foreign-agent=term]
  ==  ==
::  $ames-request: network request (%plea)
::
::    %m: poke
::    %l: watch-as
::    %s: watch
::    %u: leave
::
+$  ames-request-all
  $%  [%0 ames-request]
  ==
+$  ames-request
  $%  [%m =mark noun=*]
      [%l =mark =path]
      [%s =path]
      [%u ~]
  ==
::  $remote-request: kinds of agent actions that can cross the network
::
::    Used in wires to identify the kind of remote request we made.
::    Bijective with the tags of $ames-request.
::
+$  remote-request
  $?  %watch
      %watch-as
      %poke
      %leave
      %missing
  ==
::  |migrate: data structures for upgrades
::
+|  %migrate
::
::  $spore: structures for update, produced by +stay
::
::  remember to duplicate version tag changes here to $egg-any:gall in lull
::
+$  spore
  $:  system-duct=duct
      outstanding=(map [wire duct] (qeu remote-request))
      contacts=(set ship)
      eggs=(map term egg)
      blocked=(map term (qeu blocked-move))
      =bug
      leaves=(unit [=duct =wire date=@da])
      flub-ducts=(map ship duct)
      flubs=(jug ship app=term)
      halts=(jug app=term [ship duct])
      perms=(map desk [peg=(set perm) peq=(set perm)])
  ==
+$  spore-21  [%21 spore]
--
::  adult gall vane interface, for type compatibility with pupa
::
=|  state=state-21
|=  [now=@da eny=@uvJ rof=roof]
=*  gall-payload  .
~%  %gall-top  ..part  ~
|%
::  +mo: Arvo-level move handling
::
::    An outer core responsible for routing moves to and from Arvo; it calls
::    an inner core, +ap, to route internal moves to and from agents.
::
++  mo
  ~%  %gall-mo  +>  ~
  |_  [hen=duct moves=(list move)]
  ::
  ++  trace
    |=  [verb=? =dude print=(each tape tang)]
    ^+  same
    (^trace verb dude dudes.bug.state print)
  ::
  ::  +mo-abed: initialise state with the provided duct
  ::  +mo-abet: finalize, reversing moves
  ::  +mo-pass: prepend a standard %pass to the current list of moves
  ::  +mo-give: prepend a standard %give to the current list of moves
  ::  +mo-talk: build task to print config report or failure trace
  ::
  ++  mo-core  .
  ++  mo-abed  |=(hun=duct mo-core(hen hun))
  ++  mo-abet  [(flop moves) gall-payload]
  ++  mo-emit  |=(=move mo-core(moves [move moves]))
  ++  mo-give  |=(=gift (mo-emit hen give+gift))
  ++  mo-talk
    |=  rup=(each suss tang)
    ^-  [wire note-arvo]
    :+  /sys/say  %d
    ^-  task:dill
    ?-  -.rup
      %&  [%text "gall: {(t q)}ed %{(t p)}":[t=trip p.rup]]
      %|  [%talk leaf+"gall: failed" (flop p.rup)]
    ==
  ++  mo-pass  |=(p=[wire note-arvo] (mo-emit hen pass+p))
  ++  mo-slip  |=(p=note-arvo (mo-emit hen slip+p))
  ++  mo-past
    |=  =(list [wire note-arvo])
    ?~  list
      mo-core
    =.  mo-core  (mo-pass i.list)
    $(list t.list)
  ::  +mo-jolt: (re)start agent
  ::
  ++  mo-jolt
    |=  [dap=term =ship =desk]
    ^+  mo-core
    =/  =wire  /sys/cor/[dap]/(scot %p ship)/[desk]
    ..mo-core
    ::  XX  (mo-pass wire %c %jolt dap ship desk)
  ::  +mo-doff: kill all outgoing subscriptions
  ::
  ++  mo-doff
    |=  [prov=path dude=(unit dude) ship=(unit ship)]
    ^+  mo-core
    =/  apps=(list (pair term yoke))
      ?~  dude  ~(tap by yokes.state)
      (drop (bind (~(get by yokes.state) u.dude) (lead u.dude)))
    |-  ^+  mo-core
    ?~  apps  mo-core
    ?:  ?=(%nuke -.q.i.apps)  $(apps t.apps)
    =/  ap-core  (ap-yoke:ap p.i.apps [~ our prov] q.i.apps)
    $(apps t.apps, mo-core ap-abet:(ap-doff:ap-core ship))
  ::  +mo-rake: send %cork's for old subscriptions if needed
  ::
  ++  mo-rake
    |=  [prov=path dude=(unit dude) all=?]
    ^+  mo-core
    =/  apps=(list (pair term yoke))
      ?~  dude  ~(tap by yokes.state)
      (drop (bind (~(get by yokes.state) u.dude) (lead u.dude)))
    |-  ^+  mo-core
    ?~  apps  mo-core
    ?:  ?=(%nuke -.q.i.apps)  $(apps t.apps)
    =/  ap-core  (ap-yoke:ap p.i.apps [~ our prov] q.i.apps)
    $(apps t.apps, mo-core ap-abet:(ap-rake:ap-core all))
  ::  +mo-lave: delete all incoming stale subscriptions
  ::
  ++  mo-lave
    |=  [prov=path subs=(list [v=?(%g %a) =ship =dude =duct])]
    ^+  mo-core
    |-  ^+  mo-core
    ?~  subs  mo-core
    ?~  yoke=(~(get by yokes.state) dude.i.subs)
      $(subs t.subs)
    =?  mo-core  ?=(%live -.u.yoke)
      =/  ap-core  (ap-yoke:ap dude.i.subs [~ ship.i.subs prov] u.yoke)
      ap-abet:(ap-lave:ap-core [v duct]:i.subs)
    $(subs t.subs)
  ::  +mo-halt: give remote %flub to $plea sender
  ::
  ++  mo-halt
    |=  [prov=path =ship agent=term =bone:ames]
    ^+  mo-core
    ?~  duct=(~(get by flub-ducts.state) ship)
      mo-core  :: XX log
    ::  XX don't give bone? receiver can ignore it and halt all flows to agent
    ::
    (mo-emit u.duct %give %boon %0 %flub agent bone)
  ::  +mo-receive-core: receives an app core built by %ford.
  ::
  ::    Presuming we receive a good core, we first check to see if the agent
  ::    is already running.  If so, we update its beak in %gall's state,
  ::    initialise an +ap core for the agent, install the core we got from
  ::    %ford, and then resolve any moves associated with it.
  ::
  ::    If we're dealing with a new agent, we create one using the result we
  ::    got from %ford, add it to the collection of agents %gall is keeping
  ::    track of, and then do more or less the same procedure as we did for the
  ::    running agent case.
  ::
  ++  mo-receive-core
    ~/  %mo-receive-core
    |=  [prov=path dap=term bek=beak per=[peg=(set perm) peq=(set perm)] zuv=@ud =vase]
    ^+  mo-core
    ::  the agent's tag is the version of the agent API it's written
    ::  against; this gall supports only version 1 (see +v1 in lull)
    ::
    =/  tag=@tas  ?^(-.q.vase %$ -.q.vase)
    ?.  =(%agent-v1 tag)
      %.  mo-core
      %-  slog
      :_  ~
      leaf+"gall: {<dap>} is tagged {<tag>}, not a supported version (%agent-v1)"
    ::  an agent compiled here is written against +v1-live, and is made one
    ::  of version 1 by /lib/to-agent-v1
    ::
    ?:  ?&  here:(vez zuv)
            !(~(nest ut -:!>(*agent-any)) | p.vase)
        ==
      %.  mo-core
      %-  slog
      :_  ~
      leaf+"gall: {<dap>} is not of version 1; wrap it in /lib/to-agent-v1"
    ::  an agent compiled by the previous kelvin is written against that
    ::  kelvin's lull, so its type doesn't nest in our $agent-any, which
    ::  it is.  we label it with ours.
    ::
    =/  =agent-any
      ?:  here:(vez zuv)
        !<(agent-any vase)
      !<(agent-any [-:!>(*agent-any) q.vase])
    =/  yak  (~(get by yokes.state) dap)
    =/  tex=(unit tape)
      ?~  yak  `"installing"
      ?:  ?=(%nuke -.u.yak)  `"unnuking"  ::TODO good message here?
      ?-    -.agent.u.yak
          %|  `"reviving"
          %&
        ?:  =(code.u.yak agent-any)
          ~
        `"reloading"
      ==
    =+  ?~  tex  ~
        ~>  %slog.[0 leaf+"gall: {u.tex} {<dap>}"]  ~
    ::  check if old granted permissions nest within new granted perms
    ::
    =/  mis
      ?:  ?=(%base q.bek)  ~
      %+  skip
        %~  tap  in
        peg:(~(gut by perms.state) q.bek [peg=~ peq=~])
      (cury have:guard:gall peg.per)
    =.  perms.state  (~(gas by perms.state) [q.bek per]~)
    ::
    ?:  ?=([~ %live *] yak)
      ?:  &(=(q.beak.u.yak q.bek) =(code.u.yak agent-any) =(-.agent.u.yak &) =(~ mis))
        mo-core
      ::
      =.  yokes.state
        (~(put by yokes.state) dap u.yak(beak bek, code agent-any, zuv zuv))
      =/  ap-core  (ap-abed:ap dap [~ our prov])
      =.  ap-core  (ap-reinstall:ap-core agent-any)
      =.  mo-core  ap-abet:ap-core
      =.  mo-core  (mo-give-halts dap)
      (mo-clear-queue dap)
    ::
    =.  yokes.state
      %+  ~(put by yokes.state)  dap
      %*    .  *$>(%live yoke)
          control-duct  hen
          beak          bek
          zuv           zuv
          code          agent-any
          agent         &+agent-any
          run-nonce     (scot %uw (end 5 (shas %yoke-nonce eny)))
      ::
          sky
        ?~  yak  *farm
        =|  =farm
        =.  farm  (need (~(gas-hutch of-farm farm) ~(tap by cop.u.yak)))
        =/  sky=(list [=spur bob=@ud])  ~(tap by sky.u.yak)
        |-
        ?~  sky  farm
        =.  farm  (~(put of-farm farm) spur.i.sky [`bob.i.sky ~])
        $(sky t.sky)
      ==
    ::
    =/  old  mo-core
    =/  wag
      =/  ap-core  (ap-abed:ap dap [~ our prov])
      (ap-upgrade-state:ap-core ~)
    ::
    =/  maybe-tang  (bind -.wag frag-to-tang)
    =/  ap-core  +.wag
    ?^  maybe-tang
      =.  mo-core  old
      (mo-pass (mo-talk %.n u.maybe-tang))
    ::
    =.  mo-core  ap-abet:ap-core
    =.  mo-core  (mo-clear-queue dap)
    =.  mo-core  (mo-give-halts dap)
    =/  =suss  [dap %boot now]
    (mo-pass (mo-talk %.y suss))
  ::  +mo-send-foreign-request: handle local request to .ship
  ::
  ++  mo-send-foreign-request
    ~/  %mo-send-foreign-request
    |=  [=ship foreign-agent=term deal=deal-v1]
    ^+  mo-core
    ::
    =.  mo-core  (mo-track-ship ship)
    =.  mo-core  (mo-track-flubs ship)
    ?<  ?=(?(%raw-poke %poke-as) -.deal)
    =/  =ames-request-all
      :-  %0
      ?-  -.deal
        %poke      [%m p.cage.deal q.q.cage.deal]
        %leave     [%u ~]
        %watch-as  [%l [mark path]:deal]
        %watch     [%s path.deal]
      ==
    ::
    =/  wire
      /sys/way/(scot %p ship)/[foreign-agent]
    ::
    =/  =note-arvo
      =/  =path  /ge/[foreign-agent]
      [%a %plea ship %g path ames-request-all]
    ::
    =.  outstanding.state
      =/  stand
        (~(gut by outstanding.state) [wire hen] *(qeu remote-request))
      (~(put by outstanding.state) [wire hen] (~(put to stand) -.deal))
    (mo-pass wire note-arvo)
  ::  +mo-track-ship: subscribe to ames and jael for notices about .ship
  ::
  ++  mo-track-ship
    |=  =ship
    ^+  mo-core
    ::  if already contacted, no-op
    ::
    ?:  (~(has in contacts.state) ship)
      mo-core
    ::  first contact; update state and subscribe to notifications
    ::
    =.  contacts.state  (~(put in contacts.state) ship)
    ::  ask jael to track .ship's breaches
    ::
    =/  =note-arvo  [%j %public-keys (silt ship ~)]
    mo-core(moves [[system-duct.state %pass /sys/era note-arvo] moves])
  ::  +mo-untrack-ship: cancel subscriptions to ames and jael for .ship
  ::
  ++  mo-untrack-ship
    |=  =ship
    ^+  mo-core
    ::  if already canceled, no-op
    ::
    ?.  (~(has in contacts.state) ship)
      mo-core
    ::  delete .ship from state and kill subscriptions
    ::
    =.  contacts.state  (~(del in contacts.state) ship)
    ::
    =/  =note-arvo  [%j %nuke (silt ship ~)]
    mo-core(moves [[system-duct.state %pass /sys/era note-arvo] moves])
  ::  +mo-breach: ship breached, so forget about them
  ::
  ++  mo-breach
    |=  [prov=path =ship]
    ^+  mo-core
    =.  mo-core  (mo-untrack-ship ship)
    =.  mo-core  (mo-untrack-flub ship)
    =.  mo-core  (mo-filter-queue ship)
    =/  agents=(list [name=term =yoke])  ~(tap by yokes.state)
    =.  outstanding.state
      %-  malt
      %+  skip  ~(tap by outstanding.state)
      |=  [[=wire duct] (qeu remote-request)]
      =(/sys/way/(scot %p ship) (scag 3 wire))
    ::
    |-  ^+  mo-core
    ?~  agents
      mo-core
    =?  mo-core  ?=(%live -.yoke.i.agents)
      =/  =routes  [disclosing=~ attributing=[ship prov]]
      =/  app  (ap-abed:ap name.i.agents routes)
      ap-abet:(ap-breach:app ship)
    $(agents t.agents)
  ::  +mo-track-flubs: open system flow to handle %boon %flubs
  ::
  ++  mo-track-flubs
    |=  =ship
    ^+  mo-core
    ::  if already sent, no-op
    ::
    ?:  (~(has by flubs.state) ship)
      mo-core
    ::  first contact; update state and subscribe to /flub notifications
    ::
    =.  flubs.state  (~(put by flubs.state) ship ~)
    ::  ask foreign %gall to notify us about %flubs
    ::
    =/  =note-arvo  [%a %plea ship %g /gf %0 ~]  :: XX add info to payload?
    =.  moves
      [[system-duct.state %pass /sys/flu/(scot %p ship) note-arvo] moves]
    mo-core
  ::
  ++  mo-untrack-flub
    |=  =ship
    ^+  mo-core
    ::  if already canceled, no-op
    ::
    ?.  (~(has by flubs.state) ship)
      mo-core
    ::  delete .ship from state
    ::
    mo-core(flubs.state (~(del by flubs.state) ship))
  ::  +mo-handle-sys: handle a +sign incoming over /sys.
  ::
  ::    (Note that /sys implies the +sign should be routed to a vane.)
  ::
  ++  mo-handle-sys
    ~/  %mo-handle-sys
    |=  [=wire =sign-arvo]
    ^+  mo-core
    ::
    ?+  -.wire  !!
      %lyv  ..mo-core  ::  vestigial
      %cor  ..mo-core  ::  vestigial
      %era  (mo-handle-sys-era wire sign-arvo)
      %req  (mo-handle-sys-req wire sign-arvo)
      %way  (mo-handle-sys-way wire sign-arvo)
      %flu  (mo-handle-sys-flu wire sign-arvo)
    ==
  ::  +mo-handle-sys-era: receive update about contact
  ::
  ++  mo-handle-sys-era
    |=  [=wire =sign-arvo]
    ^+  mo-core
    ?>  ?=([%jael %public-keys *] sign-arvo)
    ?>  ?=([%era ~] wire)
    ?.  ?=(%breach -.public-keys-result.sign-arvo)
      mo-core
    (mo-breach /jael who.public-keys-result.sign-arvo)
  ::  +mo-handle-sys-clog: handle an ames %clog notification
  ::
  ++  mo-handle-sys-clog
    |=  [=duct agent-name=term]
    ^+  mo-core
    =/  yoke  (~(get by yokes.state) agent-name)
    ?~  yoke
      mo-core
    =?  mo-core  ?=(%live -.u.yoke)
      =/  app  (ap-abed:ap agent-name [~ our /ames])
      ap-abet:(ap-clog:app duct)
    ::
    mo-core
  ::
  ::  +mo-handle-sys-req: TODO description
  ::
  ::    TODO: what should we do if the remote nacks our %pull?
  ++  mo-handle-sys-req
    |=  [=wire =sign-arvo]
    ^+  mo-core
    ::
    ?>  ?=([%req @ @ ~] wire)
    =/  him  (slav %p i.t.wire)
    =/  dap  i.t.t.wire
    ?>  ?=([?(%gall %behn) ?(%unto %unto-v1) *] sign-arvo)
    =/  unto=unto-v1
      ?:  ?=(%unto-v1 +<.sign-arvo)  +>.sign-arvo
      (unto-down +>.sign-arvo)
    ::
    ?-    -.unto
        %raw-fact  ~|([%gall-raw-req wire] !!)
        %poke-ack
      =/  err=(unit error:ames)
        ?~  p.unto  ~
        `[%poke-ack u.p.unto]
      (mo-give %done err)
    ::
        %fact
      =+  [mark noun]=[p q.q]:cage.unto
      (mo-give %noon [dap [/gall/sys/req/[i.t.wire]/[dap] hen]] %d mark noun)
    ::
        %kick
      (mo-give %boon %x ~)
    ::
        %watch-ack
      =/  err=(unit error:ames)
        ?~  p.unto  ~
        `[%watch-ack u.p.unto]
      (mo-give %done err)
    ==
  ::  +mo-handle-sys-way: handle response to outgoing remote request
  ::
  ++  mo-handle-sys-way
    |=  [=wire =sign-arvo]
    ^+  mo-core
    ?>  ?=([%way @ @ $@(~ [@ ~])] wire)
    =/  =ship           (slav %p i.t.wire)
    =/  foreign-agent   i.t.t.wire
    ::
    ?+    sign-arvo  !!
      ::
        [%ames %done *]
      =/  err=(unit tang)
        ?~  error=error.sign-arvo
          ~
        `[[%leaf (trip tag.u.error)] tang.u.error]
      =^  remote-request  outstanding.state
        ?~  t.t.t.wire
          =/  full-wire  sys+wire
          =/  stand
            (~(gut by outstanding.state) [full-wire hen] ~)
          ::
          ::  default is to send both ack types; should only hit if
          ::  cleared queue in +load 3-to-4 or +load-4-to-5
          ::
          =?  stand  ?=(~ stand)
            ~&  [%gall-missing wire hen]
            (~(put to *(qeu remote-request)) %missing)
          ~|  [full-wire=full-wire hen=hen stand=stand]
          =^  rr  stand  ~(get to stand)
          :-  rr
          ?.  =(~ stand)
            (~(put by outstanding.state) [full-wire hen] stand)
          ::  outstanding leaves are only deleted when acked;
          ::  a nacked %leave is flagged with a %missing request
          ::  we add to the outstanding queue that is only checked
          ::  in the nacked-leaves timer to skip dead-flow %leave(s)
          ::
          ?.  &(?=(^ err) ?=(%leave rr))
            (~(del by outstanding.state) [full-wire hen])
          %-  ~(put by outstanding.state)
          [[full-wire hen] (~(gas to stand) ~[%leave %missing])]
        ::  non-null case of wire is old, remove on next breach after
        ::  2019/12
        ::
        [;;(remote-request i.t.t.t.wire) outstanding.state]
      ::  send a %cork if we get a %nack upon initial subscription
      ::
      =?  mo-core
          &(?=(^ err) |(?=(%watch-as remote-request) ?=(%watch remote-request)))
          ::  XX TODO maybe also send a %cork if we get a %nack for a %poke?
          ::  &(?=(^ err) ?+(remote-request %.y %leave %.n, %missing %.n))
          ::
        (mo-pass sys+wire %a %cork ship)
      ::
      ?-    remote-request
          %poke                (mo-give %unto %poke-ack err)
          %missing             ~>(%slog.[3 'gall: missing'] mo-core)
          ?(%watch %watch-as)  (mo-give %unto %watch-ack err)
      ::
          %leave
        ::  if we get an %ack for a %leave, send %cork. otherwise,
        ::  the /nacked-leaves timer will re-send the %leave eventually.
        ::
        ?~  err
          (mo-pass sys+wire %a %cork ship)
        %-  %:  ^trace  odd.veb.bug.state  *dude  ~
              &+"{<ship>} got %nacked %leave {<(spud wire)>}"
            ==
        ::  if first time hearing a %nack for a %leave, after upgrade
        ::  or if all outstanding %leaves have been handled, set up timer
        ::
        =?  mo-core  ?=(~ leaves.state)
          (mo-emit [/gall]~ %pass /nacked-leaves %b %wait `@da`(add now ~m2))
        =?  leaves.state  ?=(~ leaves.state)
          `[[/gall]~ /nacked-leaves `@da`(add now ~m2)]
        mo-core
      ==
    ::
        [%ames %boon *]
      ?^  t.t.t.wire
        ::  kill subscriptions which use the old wire format
        ::
        !!
      =/  key  [[%sys wire] hen]
      =+  outs=(~(gut by outstanding.state) key ~)
      =/  =ames-response  ;;(ames-response payload.sign-arvo)
      ::  if there are outstanding $pleas and we get a %fact, assume that the %ack
      ::  will be resend later on, and give the %watch-ack now.
      ::
      ::  when the actual ack for the $plea arrives, we won't deliver this second
      ::  %ack to the agent and just no-op.
      ::
      ::  if the outstanding $plea is a %leave, the subcription should have been
      ::  deleted from boat.yoke, and we would also no-op
      ::
      ::    (see +run-sign:ap-specific-take)
      ::
      =?  mo-core  ?=(^ outs)  (mo-give %unto %watch-ack ~)
      ::  %d: diff; ask clay to validate .noun as .mark
      ::  %x: kick; tell agent the publisher canceled the subscription and
      ::      cork; tell ames to close the associated flow.
      ::
      ?-  -.ames-response
          %d  (mo-give %unto %raw-fact mark.ames-response noun.ames-response)
          %x
        =.  mo-core  (mo-give %unto %kick ~)
        ::  delete any outstanding $plea. when it gets acked we will
        ::  see a beningn %gall-missing print for both acked and nacked
        ::  (most likely) %leaves. leaving here a %leave that could be nacked
        ::  would cause a gall/ames desync since the flow is corked way before
        ::  the /nacked-leave timer resends the %leave
        ::
        =.  outstanding.state  (~(del by outstanding.state) key)
        (mo-pass sys+wire a/cork+ship)
      ==
    ::
        [%ames %lost *]
      ::  note this should only happen on reverse bones, so only facts
      ::  and kicks
      ::
      ::  TODO: %drip %kick so app crash can't kill the remote %pull
      ::
      =.  mo-core  (mo-send-foreign-request ship foreign-agent %leave ~)
      =.  mo-core  (mo-give %unto %kick ~)
      mo-core
    ==
  ::  +mo-handle-sys-flu
  ::
  ++  mo-handle-sys-flu
    |=  [=wire =sign-arvo]
    ^+  mo-core
    ?>  ?=([%flu @ ~] wire)
    ?~  ship=(slaw %p +<.wire)
      mo-core
    ?+    sign-arvo  !!
        [%ames %done *]
      ?~  error.sign-arvo
        mo-core
      ::  if error, delete the ship from .flubs; on next contact we will retry
      ::
      =.  flubs.state  (~(del by flubs.state) u.ship)
      mo-core
      ::
        [%ames %boon *]
      ~|  payload.sign-arvo
      =+  ;;  response=flub-response  payload.sign-arvo
      ?>  ?=(%0 -.response)
      ?-    +<.response
          %flub
        ::  XX ignore bone? find all outstanding request to .foreign-agent?
        ::
        ::  add agent to list of suspended/not running agents
        ::
        %-  %^  trace  odd.veb.bug.state  foreign-agent.response
            &+"add remote agent to flubs; will be revived on %spur"
        =.  flubs.state  (~(put ju flubs.state) u.ship foreign-agent.response)
        (mo-pass /remote-flub %a %halt u.ship [foreign-agent bone]:response)
      ::
          %spur
        =.  flubs.state
          =-  ::  if we have deleted all flubbed apps, re-add the ship
              ::  with an empty list of apps to not resend the /flub $plea
              ::
              (~(put by -) u.ship (~(gut by -) u.ship ~))
          (~(del ju flubs.state) u.ship foreign-agent.response)
        ::  XX check that flubs.state has this agent
        ::
        %-  ~(rep by outstanding.state)
        |=  [[[=^wire =duct] queue=*] m=_mo-core]
        ?.  =(/sys/way/(scot %p u.ship)/[foreign-agent.response] wire)
          m
        %-  %^  trace:m  odd.veb.bug.state  foreign-agent.response
            &+"remove remote agent from %flubs; revive flow"
        (mo-pass:m(hen duct) wire %a %goad u.ship)
      ==
    ==
  ::
  ++  mo-handle-key
    ~/  %mo-handle-stub
    |=  [=(pole knot) syn=sign-arvo]
    ?.  ?=([agent=@ nonce=@ rest=*] pole)
      ~&  [%mo-handle-key-bad-wire wire]
      !!
    =*  dap   agent.pole
    =/  yoke  (~(get by yokes.state) agent.pole)
    ?.  ?=([~ %live *] yoke)
      %-  (slog leaf+"gall: {<`@t`dap>} dead, got %stub" ~)
      mo-core
    ?.  =(run-nonce.u.yoke nonce.pole)
      %-  (slog leaf+"gall: got old stub for {<dap>}" ~)
      mo-core
    ::TODO  maybe need to check for agent.yoke being running?
    ::      otherwise +ap-agent-core may end up crashing on the assert...
    =/  =routes  [disclosing=~ attributing=[our /]]
    =/  ap-core  (ap-abed:ap agent.pole routes)
    ?+    rest.pole  ~|(mo-handle-key-bad-wire/wire !!)
        [%pug rest=*]
      ?>  ?=([%ames %stub *] syn)
      ap-abet:(ap-stub:ap-core rest.rest.pole [num key]:syn)
    ::
        [%bod rest=*]
      ap-abet:(ap-take-brood:ap-core rest.rest.pole syn)
    ==
  ::  +mo-handle-use: handle a typed +sign incoming on /use.
  ::
  ::    (Note that /use implies the +sign should be routed to an agent.)
  ::
  ::    Initialises the specified agent and then performs an agent-level
  ::    +take on the supplied +sign.
  ::
  ++  mo-handle-use
    ~/  %mo-handle-use
    |=  [=wire =sign-arvo]
    ^+  mo-core
    ::
    ?.  ?=([@ @ @ *] wire)
      ~&  [%mo-handle-use-bad-wire wire]
      !!
    ::
    =/  dap=term  i.wire
    =/  yoke  (~(get by yokes.state) dap)
    ?.  ?=([~ %live *] yoke)
      ::NOTE  seeing this indicates gall didn't clean up the nuked agent's
      ::      resource properly
      %-  (slog leaf+"gall: {<dap>} dead, got {<+<.sign-arvo>}" ~)
      mo-core
    ?.  =(run-nonce.u.yoke i.t.wire)
      ::NOTE  seeing this indicates gall didn't clean up the previous agent's
      ::      resource properly
      %-  (slog leaf+"gall: got old {<+<.sign-arvo>} for {<dap>}" ~)
      mo-core
    ::
    ?.  ?=([%out @ @ *] t.t.wire)
      =^  syscall=?  t.t.wire
        ?.  ?=([%hug @ *] t.t.wire)  [& t.t.wire]
        [| t.t.t.wire]
      ?>  ?=([@ *] t.t.t.wire)
      =/  app
        ::  .ship: ship.attributing.agent-routes from call-time
        =/  =ship  (slav %p i.t.t.wire)
        =/  =routes  [disclosing=~ attributing=[ship /[-.sign-arvo]]]
        (ap-abed:ap dap routes)
      =/  deets=*
        ?:  =('' i.t.t.t.wire)  ~
        =+  c=(need (slay i.t.t.t.wire))
        ::TODO  unsafe with old wires! crashes during/after migration
        ?>(?=(%blob -.c) p.c)
      ::
      =<  ap-abet
      %.  [syscall deets t.t.t.t.wire sign-arvo]
      ?-  -.agent.u.yoke
        %&  ap-generic-take:app
        %|  ap-dozing-take:app
      ==
    ?>  ?=([?(%gall %behn) ?(%unto %unto-v1) *] sign-arvo)
    =/  =ship  (slav %p i.t.t.t.wire)
    =/  other-agent  i.t.t.t.t.wire
    =/  prov=path  ?.(=(ship our) *path /gall/[other-agent])
    =/  =routes  [disclosing=~ attributing=[ship prov]]
    =/  unto=unto-v1
      ?:  ?=(%unto-v1 +<.sign-arvo)  +>.sign-arvo
      (unto-down +>.sign-arvo)
    ?:  ?=(%| -.agent.u.yoke)
      =/  blocked=(qeu blocked-move)
        =/  waiting  (~(get by blocked.state) dap)
        =/  deals  (fall waiting *(qeu blocked-move))
        =/  deal  [[[%gall %use wire] hen] routes |+unto]
        (~(put to deals) deal)
      ::
      %-  (slog leaf+"gall: {<dap>} dozing, got {<-.unto>}" ~)
      %_  mo-core
        blocked.state  (~(put by blocked.state) dap blocked)
      ==
    =/  app  (ap-abed:ap dap routes)
    =.  app
      (ap-specific-take:app t.t.wire unto)
    ap-abet:app
  ::  +mo-clear-queue: clear blocked tasks from the specified running agent.
  ::
  ++  mo-clear-queue
    |=  dap=term
    ^+  mo-core
    ?.  (~(has by yokes.state) dap)
      mo-core
    ?~  maybe-blocked=(~(get by blocked.state) dap)
      mo-core
    =/  blocked=(qeu blocked-move)  u.maybe-blocked
    |-  ^+  mo-core
    ?:  =(~ blocked)
      =.  blocked.state  (~(del by blocked.state) dap)
      mo-core
    =^  [=duct =routes blocker=(each deal-v1 unto-v1)]  blocked
      ~(get to blocked)
    ::
    =/  =move
      =/  =sack  [ship.attributing.routes our path.attributing.routes]
      :-  duct
      ?:  ?=(%| -.blocker)
        ::  agents signs
        ::
        [%give (unto-gift duct p.blocker)]
      ::  agent tasks
      ::
      [%slip %g %deal-v1 sack dap p.blocker]
    $(moves [move moves])
  ::
  ++  mo-give-halts
    |=  dap=term
    ^+  mo-core
    ?~  yok=(~(get by yokes.state) dap)
      mo-core
    ?>  ?=([~ %live *] yok)
    ?~  halts=(~(get by halts.state) dap)
      mo-core
    %-  ~(rep in u.halts)
    |=  [[=ship =duct] m=_mo-core]
    =.  halts.state.m  (~(del ju halts.state.m) dap ship duct)
    =.  m  (mo-give:m(hen duct) %spur ~)  ::  un-halt flow
    ~|  mo-give-halts/ship^dap
    (mo-emit:m (~(got by flub-ducts.state) ship) %give %boon %0 %spur dap)
  ::  +mo-filter-queue: remove all blocked tasks from ship.
  ::
  ++  mo-filter-queue
    |=  =ship
    =/  agents=(list [name=term blocked=(qeu blocked-move)])
      ~(tap by blocked.state)
    =|  new-agents=(map term (qeu blocked-move))
    |-  ^+  mo-core
    ?~  agents
      mo-core(blocked.state new-agents)
    =|  new-blocked=(qeu blocked-move)
    |-  ^+  mo-core
    ?:  =(~ blocked.i.agents)
      ?~  new-blocked
        ^$(agents t.agents)
      %=  ^$
        agents      t.agents
        new-agents  (~(put by new-agents) name.i.agents new-blocked)
      ==
    =^  mov=blocked-move  blocked.i.agents  ~(get to blocked.i.agents)
    =?  new-blocked  !=(ship ship.attributing.routes.mov)
      (~(put to new-blocked) mov)
    $
  ::  +mo-idle: put agent to sleep
  ::
  ++  mo-idle
    |=  [prov=path dap=dude]
    ^+  mo-core
    =/  yoke=(unit yoke)  (~(get by yokes.state) dap)
    ?:  |(?=(~ yoke) ?=(%nuke -.u.yoke))
      ~>  %slog.0^leaf/"gall: ignoring %idle for {<dap>}, not running"
      mo-core
    ap-abet:ap-idle:(ap-abed:ap dap [~ our prov])
  ::  +mo-nuke: delete agent completely
  ::
  ++  mo-nuke
    |=  [prov=path dap=dude]
    ^+  mo-core
    =?  mo-core  (~(has by blocked.state) dap)
      =/  num-movs=@  ~(wyt by (~(got by blocked.state) dap))
      ~>  %slog.0^leaf/"gall: deleted {<num-movs>} blocked moves for {<dap>}"
      mo-core(blocked.state (~(del by blocked.state) dap))
    =/  yoke=(unit yoke)  (~(get by yokes.state) dap)
    ?:  |(?=(~ yoke) ?=(%nuke -.u.yoke))
      ~>  %slog.0^leaf/"gall: ignoring %nuke for {<dap>}, not running"
      mo-core
    ~>  %slog.0^leaf/"gall: nuking {<dap>}"
    =.  mo-core  ap-abet:ap-nuke:(ap-abed:ap dap [~ our prov])
    =-  mo-core(yokes.state -)
    %+  ~(jab by yokes.state)  dap
    |=  =^yoke
    ?:  ?=(%nuke -.yoke)  yoke
    :+  %nuke
      ::  retain sequence nrs to guarantee referential transparency,
      ::  but drop the data
      ::
      %-  ~(run-plot of-farm sky.yoke)
      |=  plot
      (fall (clap bob (bind (ram:on-path fan) head) max) 0)
    ::  retain paths' encryption keys
    ::NOTE  if we drop them here, may also need to tell ames to drop them
    ::
    ~(tap-hutch of-farm sky.yoke)
  ::  +mo-name: agent scry namespace management
  ::
  ++  mo-name
    |=  [prov=path =dude task=task-namespace-v1]
    ^+  mo-core
    ?~  yok=(~(get by yokes.state) dude)
      ~>  %slog.0^leaf/"gall: ignoring %name for {<dude>}, not started"
      mo-core
    ?.  ?=(%live -.u.yok)
      ~>  %slog.0^leaf/"gall: ignoring %name for {<dude>}, not running"
      mo-core
    =/  ap-core  (ap-yoke:ap dude [~ our prov] u.yok)
    =<  ap-abet
    ?-  -.task
        %grow  (ap-grow:ap-core +.task)
        %tomb  (ap-tomb:ap-core +.task)
        %cull  (ap-cull:ap-core +.task)
        %tend  (ap-tend:ap-core +.task)
        %germ  (ap-germ:ap-core +.task)
        %snip  (ap-snip:ap-core +.task)
    ==
  ::  +mo-load: install agents
  ::
  ++  mo-load
    |=  [prov=path =load:gall]
    =/  dez  ~(tap by load)
    |-
    ?~  dez  mo-core
    =.  mo-core  (mo-bump prov i.dez)
    $(dez t.dez)
  ::  +mo-bump: install agents for desk
  ::
  ++  mo-bump
    |=  [prov=path =desk pack]
    ?>  =(desk q.byk)
    =/  agents  ~(tap by duz)
    =.  mo-core
      |-  ^+  mo-core
      ?~  agents  mo-core
      =*  rc  mo-receive-core
      $(agents t.agents, mo-core (rc prov p.i.agents byk per zus q.i.agents))
    ::  suspend agents that are running off this desk but not included
    ::  in this latest $pack
    ::
    =/  kil=(list [=dude yoke])
      %+  skim  ~(tap by yokes.state)
      |=  [=dude y=yoke]
      &(?=(%live -.y) -.agent.y =(q.beak.y desk) !(~(has by duz) dude))
    ::
    |-  ^+  mo-core
    ?~  kil  mo-core
    ~>  %slog.0^leaf/"gall: stopping {<dude.i.kil>}"
    $(kil t.kil, mo-core (mo-idle prov dude.i.kil))
  ::
  ++  mo-authorized-coop
    |=  [lyc=(set ship) =farm dap=term =path =coop]
    %-  ~(all in lyc)
    |=  =ship
    =/  cag  (mo-peek | dap [~ ship path] %c (snoc coop (scot %p ship)))
    ?.  ?=([~ ~ ^] cag)
      %.n
    ?~  res=((soft ,?) q.q.u.u.cag)
      %.n
    u.res
  ::
  ++  mo-authorized
    |=  [lyc=gang =farm dap=term =path]
    ^-  ?
    ?:  =([~ ~] lyc)
      %.y
    ?~  (~(get-hutch of-farm farm) path)
      %.y
    ?:  ?=(~ lyc)
      %.n
    ?~  coop=(~(match-coop of-farm farm) path)
      %.n
    (mo-authorized-coop u.lyc farm dap path u.coop)
  ::  +mo-peek:  call to +ap-peek (which is not accessible outside of +mo).
  ::
  ++  mo-peek
    ~/  %mo-peek
    |=  [veb=? dap=term =routes care=term =path]
    ^-  (unit (unit cage))
    ::
    ?.  ?=([~ %live *] (~(get by yokes.state) dap))  [~ ~]
    =/  app  (ap-abed:ap dap routes)
    (ap-peek:app veb care path)
  ::
  ++  mo-apply
    |=  [dap=term =routes deal=deal-v1]
    ^+  mo-core
    ?-    -.deal
        ?(%watch %watch-as %leave %poke)
      (mo-apply-sure dap routes deal)
    ::
        %raw-poke
      ::  don't validate %noun pokes, for performance
      ::
      ?:  =(%noun mark.deal)
        (mo-apply-sure dap routes [%poke %noun %noun noun.deal])
      ::  we do not defer noun validation if the poked agent is %spider,
      ::  unlike with apps, because %spider may only be poked by us.
      ::
      =/  =case  da+now
      =/  yok  (~(got by yokes.state) dap)
      =/  =desk  q.beak:?>(?=(%live -.yok) yok)  ::TODO acceptable assertion?
      =/  sky  (rof [~ ~] /gall %cb [our desk case] /[mark.deal])
      ?-    sky
          ?(~ [~ ~])
        =/  ror  "gall: raw-poke fail :{(trip dap)} {<mark.deal>}"
        (mo-give %unto %poke-ack `[leaf+ror]~)
      ::
          [~ ~ *]
        =+  !<(=dais:clay q.u.u.sky)
        =/  res  (mule |.((vale:dais noun.deal)))
        ?:  ?=(%| -.res)
          =/  ror  "gall: raw-poke vale fail :{(trip dap)} {<mark.deal>}"
          (mo-give %unto %poke-ack `[leaf+ror p.res])
        (mo-apply-sure dap routes [%poke mark.deal (vase-down p.res)])
      ==
    ::
        %poke-as
      (mo-cast dap routes mark.deal p.cage.deal (vase-up q.cage.deal))
    ==
  ::  +mo-cast: poke .dap with .vase, of mark .have, converted to .want
  ::
  ::    .vase is this kelvin's, as clay's conversions take.
  ::
  ++  mo-cast
    |=  [dap=term =routes want=mark have=mark =vase]
    ^+  mo-core
    =/  =case       da+now
    =/  =mars:clay  [have want]
    =/  mars-path   /[a.mars]/[b.mars]
    =/  yok  (~(got by yokes.state) dap)
    =/  =desk  q.beak:?>(?=(%live -.yok) yok)  ::TODO acceptable assertion?
    =/  sky  (rof [~ ~] /gall %cc [our desk case] mars-path)
    ?-    sky
        ?(~ [~ ~])
      =/  ror  "gall: poke cast fail :{(trip dap)} {<mars>}"
      (mo-give %unto %poke-ack `[leaf+ror]~)
    ::
        [~ ~ *]
      =+  !<(=tube:clay q.u.u.sky)
      =/  res  (mule |.((tube vase)))
      ?:  ?=(%| -.res)
        =/  ror  "gall: poke-as cast fail :{(trip dap)} {<mars>}"
        (mo-give %unto %poke-ack `[leaf+ror p.res])
      (mo-apply-sure dap routes [%poke want (vase-down p.res)])
    ==
  ::  +mo-handle-local-cast: a %poke-as from another vane, whose cage is
  ::  this kelvin's: converted to the mark before it is made version 1's
  ::
  ++  mo-handle-local-cast
    |=  [prov=path =ship agent=term want=mark =cage]
    ^+  mo-core
    =/  running  (~(get by yokes.state) agent)
    ?.  ?&  ?=([~ %live *] running)
            ?=(%& -.agent.u.running)
            !(~(has by blocked.state) agent)
        ==
      (mo-handle-local prov ship agent (deal-down %poke-as want cage))
    (mo-cast agent [disclosing=~ attributing=[ship prov]] want cage)
  ::
  ++  mo-apply-sure
    |=  [dap=term =routes deal=deal-v1]
    ^+  mo-core
    =/  app  (ap-abed:ap dap routes)
    =.  app  (ap-apply:app deal)
    ap-abet:app
  ::  +mo-handle-local: handle locally.
  ::
  ::    If the agent is not running or blocked, assign it the supplied
  ::    +deal.  Otherwise simply apply the action to the agent.
  ::
  ::    (remote %deals coming from %ames are not added to the blocked queue
  ::     for non-running agents; see +mo-do-flub)
  ::
  ++  mo-handle-local
    |=  [prov=path =ship agent=term deal=deal-v1]
    ^+  mo-core
    ::
    =/  =routes  [disclosing=~ attributing=[ship prov]]
    =/  running  (~(get by yokes.state) agent)
    =/  is-running  &(?=([~ %live *] running) ?=(%& -.agent.u.running))
    =/  is-blocked  (~(has by blocked.state) agent)
    ::  agent is running; deliver move normally
    ::
    ?.  |(!is-running is-blocked)
      (mo-apply agent routes deal)
    ::
    =/  blocked=(qeu blocked-move)
      =/  waiting  (~(get by blocked.state) agent)
      =/  deals  (fall waiting *(qeu blocked-move))
      =/  deal  [hen routes &+deal]
      (~(put to deals) deal)
    ::
    %-  (slog leaf+"gall: not running {<agent>} yet, got {<-.deal>}" ~)
    %_  mo-core
      blocked.state  (~(put by blocked.state) agent blocked)
    ==
  ::  +mo-handle-key-request: handle request for keys
  ::
  ++  mo-handle-key-request
    |=  [=ship agent-name=term =path]
    ^+  mo-core
    =/  yok=(unit yoke)  (~(get by yokes.state) agent-name)
    ?.  ?=([~ %live *] yok)
      (mo-give %done ~)
    =/  ap-core  (ap-abed:ap agent-name [~ our /gall])
    =^  bod=(each (unit brood) tang)  mo-core
      (ap-serve-brood:ap-core ship path)
    ?:  ?=(%| -.bod)
      (mo-give %done `keys/p.bod)
    =/  =fine-response  [%0 p.bod]
    =.  mo-core  (mo-give %boon fine-response)
    (mo-give %done ~)
  ::  +mo-handle-ames-request: handle %ames request message.
  ::
  ++  mo-handle-ames-request
    |=  [=ship agent-name=term =ames-request]
    ^+  mo-core
    ::
    =.  mo-core  (mo-track-ship ship)
    ::  %u/%leave gets automatically acked
    ::
    =?  mo-core  ?=(%u -.ames-request)
      (mo-give %done ~)
    =/  =wire  /sys/req/(scot %p ship)/[agent-name]
    ::
    =/  deal=deal-v1
      ?-  -.ames-request
        %m  [%raw-poke [mark noun]:ames-request]
        %l  [%watch-as [mark path]:ames-request]
        %s  [%watch path.ames-request]
        %u  [%leave ~]
      ==
    (mo-pass wire %g %deal-v1 [ship our /] agent-name deal)
  ::  +mo-do-flub: drop incoming pleas in %ames
  ::
  ::    (if the /gf system flow has been established, notify the other ship
  ::     to halt the flow)
  ::
  ++  mo-do-flub
    |=  [=ship agent-name=term]
    =?  halts.state  (~(has by flub-ducts.state) ship)
      ::  only add the app if we have received the /gf $plea
      ::
      (~(put ju halts.state) agent-name ship hen)
    ::  before flubbing, check if system flow is established
    ::
    =.  mo-core  (mo-track-flubs ship)
    ::
    ::  after handling the %flub $gift, %ames wil pass a $deep task
    ::  to itself to halt the flow. at the same time, on the /flub
    ::  flow, we send a %boon with the bone that the sender needs to
    ::  halt as well to stop sending any outstanding $pleas
    ::
    ::  XX if %leave, cork the flow; otherwise, halt it?
    ::  currently we always halt it
    ::
    %^  mo-give  %flub
    ::  if we have blocked moves, skip the %flub handling logic in %ames
    ::  if /gf system flow is not established, skip sending the %flub $boon
    ::
      maybe-blocked=?=(^ (~(get by blocked.state) agent-name))
    ?.((~(has by flub-ducts.state) ship) ~ `agent-name)
  ::
  ++  mo-handle-flub-plea
    |=  =ship
    %-   %^  trace:mo-core  odd.veb.bug.state  %$  :: XX add system flags to .veb
         &+"/gf system flow established with {<ship>}"
    =.  flub-ducts.state  (~(put by flub-ducts.state) ship hen)
    ::  before acking the %flub $plea, check if the system flow is established
    ::
    =.  mo-core  (mo-track-flubs ship)
    (mo-give %done error=~)
  ::  +mo-spew: handle request to set verbosity toggles on debug output
  ::
  ++  mo-spew
    |=  verbs=(list verb)
    ^+  mo-core
    ::  start from all %.n's, then flip requested toggles
    ::
    =.  veb.bug.state
      %+  roll  verbs
      |=  [=verb acc=_veb-all-off]
      ^+  veb.bug.state
      ?-  verb
        %odd  acc(odd %.y)
      ==
    mo-core
  ::  +mo-sift: handle request to filter debug output by agent
  ::
  ++  mo-sift
    |=  dudes=(list dude)
    ^+  mo-core
    =.  dudes.bug.state  (sy dudes)
    mo-core
  ::
  ++  mo-handle-nacked-leaves
    |=  =wire
    ^+  mo-core
    ?>  ?=([%sys %way @ @ ~] wire)
    (mo-pass wire %a %plea (slav %p &3.wire) %g /ge/[&4.wire] %0 %u ~)
  ::
  ::  +ap: agent engine
  ::
  ::    An inner, agent-level core.  The sample refers to the agent we're
  ::    currently focused on.
  ::
  ++  ap
    ~%  %gall-ap  +>  ~
    |_  $:  agent-name=term
            agent-routes=routes
            agent-duct=duct
            agent-moves=(list move)
            agent-config=(list (each suss tang))
            inflating=(set (each arvo-resource [=wire =dock]))  ::TODO  consider shared type
            =$>(%live yoke)
        ==
    ::
    ++  trace
      |=  [verb=? print=(each tape tang)]
      ^+  same
      (^trace verb agent-name print)
    ::
    ++  ap-nonce-wire
      |=  [=wire =dock]
      ^+  wire
      =/  nonce=@  (~(got by boar.yoke) wire dock)
      ?:  =(0 nonce)  wire
      [(scot %ud nonce) wire]
    ::
    ++  ap-core  .
    ::  +ap-abed: initialise state for an agent, with the supplied routes.
    ::
    ::    The agent must already be running in +gall -- here we simply update
    ::    +ap's state to focus on it.
    ::
    ++  ap-abed
      ~/  %ap-abed
      |=  [dap=term =routes]
      ^+  ap-core
      %^  ap-yoke  dap  routes
      =<  ?>(?=(%live -) .)
      (~(got by yokes.state) dap)
    ::  +ap-yoke: initialize agent state, starting from a $yoke
    ::
    ++  ap-yoke
      |=  [dap=term =routes yak=$>(%live ^yoke)]
      ^+  ap-core
      =.  stats.yak
        :+  +(change.stats.yak)
          (shaz (mix (add dap change.stats.yak) eny))  ::  TODO: so bad, use +og
        now
      =.  agent-name  dap
      =.  agent-routes  routes
      =.  yoke  yak
      =.  agent-duct  hen
      ap-core
    ::  +ap-abet: resolve moves.
    ::
    ++  ap-abet
      ^+  mo-core
      ::
      =/  running  (~(put by yokes.state) agent-name yoke)
      =/  moves
        =/  talker  |=(report=(each suss tang) [hen %pass (mo-talk report)])
        =/  from-suss  (turn agent-config talker)
        :(weld agent-moves from-suss moves)
      ::
      %_  mo-core
        yokes.state  running
        moves        moves
      ==
    ++  ap-request-brood
      |=  [=wire =ship =(pole knot)]
      ^+  ap-core
      ?.  ?=([%g %x cas=@ app=@ rest=*] pole)
        ::  TODO: call bad %sage result?
        ::  api could be changed so this would not happened
        %.  ap-core
        %+  trace  odd.veb.bug.state
        &+"brood request {<pole>} invalid, dropping"
      ::NOTE  requests the key even if a request is already in-flight, ames de-dupes
      =/  =fine-request  [%0 rest.pole]
      =/  =plea:ames     [%g /gk/[app.pole] fine-request]
      ::REVIEW  keen now are per-wire resources, should brood plea be keyed
      ::  by wire instead of spar?
      =/  out=^wire
        (welp /key/[agent-name]/[run-nonce.yoke]/bod/(scot %p ship) pole)
      (ap-move [hen %pass out %a %plea ship plea]~)
    ::
    ++  ap-take-brood
      |=  [=wire syn=sign-arvo]
      ^+  ap-core
      ~|  ap-take-brood/wire
      ?>  ?=([@ *] wire)  :: TODO: strip crash semantics
      =/  =ship  (slav %p i.wire)
      =/  res=(list arvo-resource)
        %+  skim  ~(tap in resources.yoke)
        |=(res=arvo-resource =([%ames %keen [ship t.wire]] +.res))
      ?+    syn  ~|(weird-sign-ap-take-brood/-.syn !!)
          [%ames %boon *]
        =/  bud  (fall ((soft fine-response) payload.syn) *fine-response)
        |-
        ?~  res  ap-core
        ::  if we are not given a key, tell the agent "no result" immediately
        ::  if agent is suspended, record missing key in details
        ::
        ?~  bod.bud
          =?  ap-core  ?=(%& -.agent.yoke)
            (ap-generic-take | ~ -.i.res %ames %sage [ship t.wire] ~)
          =?  resource-deets.yoke  ?=(%| -.agent.yoke)
            (~(put by resource-deets.yoke) i.res %ames %keen ``~)
          $(res t.res)
        ::  now that we have the key, request the data
        ::NOTE  we don't store the key, accounting for rekeys etc
        ::NOTE  no de/multiplexing, one %keen per interested wire, ames de-dupes
        ::
        =.  resource-deets.yoke
          ?>  (~(has by resource-deets.yoke) i.res)
          (~(put by resource-deets.yoke) i.res [%ames %keen ```[idx key]:hutch.u.bod.bud])
        =?  ap-core   ?=(%& -.agent.yoke)
          (ap-pass -.i.res %arvo %ames %keen & ship t.wire)
        $(res t.res)
      ::
          [%ames %done *]
        ?~  error.syn
          ap-core
        |-
        ?~  res  ap-core
        =?  resource-deets.yoke  ?=(%| -.agent.yoke)
          (~(put by resource-deets.yoke) i.res %ames %keen ``~)
        =?  ap-core  ?=(%& -.agent.yoke)  ::REVIEW  produce trace when agent is supended?
          %.  (ap-generic-take | ~ -.i.res %ames %sage [ship t.wire] ~)
          %+  trace  odd.veb.bug.state
          &+"bad brood res {<ship>} {<t.wire>}"
        $(res t.res)
      ==
    ::
    ++  ap-serve-brood
      |=  [=ship =(pole knot)]
      ^-  [(each (unit brood) tang) _mo-core]
      ?.  ?=([%$ ver=@ rest=*] pole)
        :_  ap-abet
        |+[leaf/"gall: {<agent-name>} bad brood req {<ship>} {<pole>}"]~
      =/  ver  (slav %ud ver.pole)
      ?.  =(1 ver)
        :_  ap-abet
        |+[leaf/"gall: {<agent-name>} bad brood ver {<ver>} {<ship>} {<rest.pole>}"]~
      ?~  cop=(ap-match-coop rest.pole)
        %.  [&+~ ap-abet]
        %+  trace  odd.veb.bug.state
        &+"gall: {<agent-name>} no coop match {<ship>} {<rest.pole>}"
      =/  cag=(unit (unit cage))
        (ap-peek %| %c (snoc u.cop (scot %p ship)))
      =/  has-perms=?
        ?.  ?=([~ ~ ^] cag)
          |
        ?~  res=((soft ,?) q.q.u.u.cag)
          |
        u.res
      =/  =hutch  (need (~(get-hutch of-farm sky.yoke) u.cop))
      ?.  has-perms
        %.  [[%.y ~] ap-abet]
        %+  trace  odd.veb.bug.state
        &+"no perms for {<coop>} {<ship>} {<rest.pole>}"
      =/  =brood  [u.cop hutch]
      [[%.y `brood] ap-abet]
    ::
    ::
    ++  ap-idle
      ^+  ap-core
      ?:  ?=(%| -.agent.yoke)  ap-core
      ~>  %spin.[(crip "on-save/{<agent-name>}")]
      ::  arvo-resources -> generate appropriate cleanup card
      ::
      %-  ap-move(agent.yoke |+[clean=& on-save:ap-agent-core])
      ;:  weld
        ::  close outgoing subscriptions
        ::
        ^-  (list move)
        %-  zing
        %+  turn  ~(tap by boat.yoke)
        |=  [[=wire =dock] ? =path]
        %-  ap-from-internal
        [%pass (ap-nonce-wire wire dock) %agent dock %leave ~]
      ::
        ::  suspend kernel resources
        ::
        ^-  (list move)
        %-  zing
        %+  turn  ~(tap in resources.yoke)
        |=  res=arvo-resource
        ?~  tac=(drop-resource:track res resource-deets.yoke)  ~
        ?:  ?=([%ames %yawn *] u.tac)
          (ap-from-internal %pass wire.res %arvo %ames +.u.tac)
        ?<  ?=(%ames -.u.tac)  ::  see +drop-resource
        (ap-from-internal %pass wire.res %arvo u.tac)
      ==
    ::
    ++  ap-nuke
      ^+  ap-core
      =/  inbound-paths=(set path)
        %-  silt
        %+  turn  ~(tap by bitt.yoke)
        |=  [=duct =ship =path]
        path
      ::TODO  different factoring might be possible,
      ::      see also the TODO in +ap-from-internal
      =/  will=(list card:agent)
        ;:  welp
          ?:  =(~ inbound-paths)
            ~
          [%give %kick ~(tap in inbound-paths) ~]~
        ::
          %+  turn  ~(tap by boat.yoke)
          |=  [[=wire =dock] ? =path]
          [%pass wire %agent dock %leave ~]
        ::
          %+  murn  ~(tap in resources.yoke)
          |=  res=arvo-resource
          ^-  (unit card:agent)
          ?~  tac=(drop-resource:track res resource-deets.yoke)  ~
          `[%pass wire.res %arvo u.tac]
        ==
      =/  w  agent-v1-live
      =^  maybe-frag  ap-core
        (ap-ingest ~ |.([(turn will card:w) fom:*agent-any]))
      ?~  maybe-frag  ap-core
      ::REVIEW  crash instead?
      %.  ap-core
      (slog 'gall: nuke cleanup failed for {<agent-name>}' u.maybe-frag)
    ::
    ++  ap-match-coop
      |=  =path
      ^-  (unit coop)
      (~(match-coop of-farm sky.yoke) path)
    ::
    ++  ap-keen
      |=  [=wire secret=? =spar:ames]
      ^+  ap-core
      ?:  secret
        (ap-request-brood wire spar)
      (ap-pass wire %arvo %ames %keen | spar)
    ::
    ++  ap-yawn
      |=  [=wire =spar:ames]
      ^+  ap-core
      (ap-pass wire %arvo %ames %yawn spar)
    ::  +ap-tend: bind path in namespace, encrypted
    ::
    ++  ap-tend
      |=  [=coop =path =page]
      ?~  cop=(~(get-hutch of-farm sky.yoke) coop)
        ?.  (~(has by gem.yoke) coop)
          %.  ap-core
          %+  trace  &
          &+"no such coop {<coop>}, dropping %tend at {<path>}"
        =.  gem.yoke  (~(put ju gem.yoke) coop path page)
        ap-core
      =.  sky.yoke  (~(grow of-farm sky.yoke) (welp coop path) now page)
      ap-core
    ::
    ++  ap-germ
      |=  =coop
      =/  pen  (~(get by gem.yoke) coop)
      ::  TODO: change gate on the node being a %coop, not just existing;
      ::    else a non %coop namespace at this path makes +ap-stub (put-hutch:of-farm)
      ::    drop the reserved keys.
      =/  exists  !=(~ (~(get of-farm sky.yoke) coop))
      =?  gem.yoke  &(!exists ?=(~ pen))
        (~(put by gem.yoke) coop ~)
      =/  =wire  (welp /key/[agent-name]/[run-nonce.yoke]/pug coop)
      ::  XX %plug reserves keys in %ames using (shaz eny) of length 64
      :: use %gulp that reserves keys of length 32?
      ::
      (ap-move [hen %pass wire %a %plug [%g %x agent-name %$ '1' coop]]~)
    ::
    ++  ap-stub
      |=  [=coop num=@ud key=@]
      ^+  ap-core
      =/  =hutch
        ?^  h=(~(get-hutch of-farm sky.yoke) coop)
          u.h
        *hutch
      =.  hutch  [.+(rev.hutch) num key]
      =.  sky.yoke
        ?^  new-sky=(~(put-hutch of-farm sky.yoke) coop hutch)
          u.new-sky
        sky.yoke
      =/  gem  ~(tap in (~(get ju gem.yoke) coop))
      |-  ^+  ap-core
      ?~  gem  ap-core
      $(gem t.gem, ap-core (ap-tend coop i.gem))
    ::
    ++  ap-snip
      |=  =coop
      ap-core
      :: ap-core(cop.yoke (~(del by cop.yoke) coop)) :: TODO: fix
    ::  +ap-grow: bind a path in the agent's scry namespace
    ::
    ++  ap-grow
      |=  [=spur =page]
      ^+  ap-core
      :: check here, and no-op, so that +need below does not crash
      ?:  ?=(^ (ap-match-coop spur))
        %.  ap-core
        %+  trace  &
        &+"grow {<spur>} has coop, dropping"
      =-  ap-core(sky.yoke -)
      (~(grow of-farm sky.yoke) spur now page)
    ::  +ap-tomb: tombstone -- replace bound value with hash
    ::
    ++  ap-tomb
      |=  [=case =spur]
      ^+  ap-core
      =-  ap-core(sky.yoke -)
      =/  yon  ?>(?=(%ud -.case) p.case)
      =/  old  (~(get of-farm sky.yoke) spur)
      ?~  old  ::  no-op if nonexistent
        %.  sky.yoke
        %+  trace  odd.veb.bug.state
        &+"tomb {<[case spur]>} no sky"
      =/  val  (get:on-path fan.u.old yon)
      ?~  val  ::  no-op if nonexistent
        %.  sky.yoke
        %+  trace  odd.veb.bug.state
        &+"tomb {<[case spur]>} no val"
      ?-    -.q.u.val
          %|  ::  already tombstoned, no-op
        %.  sky.yoke
        %+  trace  odd.veb.bug.state
        &+"tomb {<[case spur]>} no-op"
      ::
          %&  ::  replace with hash
        %+  ~(put of-farm sky.yoke)  spur
        u.old(fan (put:on-path fan.u.old yon u.val(q |/(shax (jam p.q.u.val)))))
      ==
    ::  +ap-cull: delete all bindings up to and including .case
    ::
    ::    Also store .case as the high water mark for .spur
    ::    to prevent any deleted cases from being re-bound later.
    ::
    ++  ap-cull
      |=  [=case =spur]
      ^+  ap-core
      =-  ap-core(sky.yoke -)
      =/  yon  ?>(?=(%ud -.case) p.case)
      =/  old  (~(get of-farm sky.yoke) spur)
      ?~  old  ::  no-op if nonexistent
        %.  sky.yoke
        %+  trace  odd.veb.bug.state
        &+"cull {<[case spur]>} no-op"
      ?~  las=(ram:on-path fan.u.old)
        %.  sky.yoke
        %+  trace  &
        &+"cull {<[case spur]>} no paths"
      =/  fis  (need (pry:on-path fan.u.old))
      ?.  &((gte yon key.fis) (lte yon key.u.las))
        %.  sky.yoke
        %+  trace  &
        :-  %.y
        %+  weld
          "cull {<[case spur]>} out of range, "
        "min: {<key.fis>}, max: {<key.u.las>}"
      %+  ~(put of-farm sky.yoke)  spur  ::  delete all older paths
      [`yon (lot:on-path fan.u.old `yon ~)]
    ::  +ap-from-internal: internal move to move.
    ::
    ::    We convert from cards to duct-indexed moves when resolving
    ::    them in Arvo.
    ::
    ::    We accept %huck to "fake" being a message to a ship but
    ::    actually send it to a vane.
    ::
    ::    "after the remote scry req handling, but before other card transforms"
    ::
    +$  carp  $+  carp  (wind neet gift:agent:gall:v1)
    +$  real-neet  $+  real-neet
      $%  [%agent [=ship name=term] task=$%(task:agent:gall:v1 [%raw-poke =mark =noun])]
          [%arvo task-user-v1]
          [%huck [=ship name=term] note-arvo=[%b %huck sign-arvo=[%gall %unto %kick ~]]]
      ==
    +$  neet  $+  neet
      $%  real-neet
          [%dole from=desk neet=real-neet]
      ==
    ::
    ++  ap-from-internal
      ~/  %ap-from-internal
      |=  card=carp
      ^-  (list move)
      :: =-  ~&  [%ap-from-internal card=card out=-]  -
      ::
      ?-    -.card
          %slip  !!
      ::
          %give
        =/  gift=gift:agent:gall:v1  p.card
        ?:  ?=(%kick -.gift)
          =/  ducts=(list duct)  (ap-ducts-from-paths paths.gift ship.gift)
          %+  turn  ducts
          |=  =duct
          ~?  &(=(duct system-duct.state) !=(agent-name %hood))
            [%agent-giving-on-system-duct agent-name -.gift]
          [duct %give %unto %kick ~]
        ::
        ?.  ?=(%fact -.gift)
          [agent-duct %give %unto gift]~
        ::
        =/  ducts=(list duct)  (ap-ducts-from-paths paths.gift ~)
        =/  cage=cage:v1  cage.gift
        %-  zing
        %+  turn  ducts
        |=  =duct
        ^-  (list move)
        ~?  &(=(duct system-duct.state) !=(agent-name %hood))
          [%agent-giving-on-system-duct agent-name -.gift]
        =/  =mark  (~(gut by marks.yoke) duct p.cage)
        ?:  =(mark p.cage)
          [duct %give (unto-gift duct %fact cage)]~
        =/  =mars:clay  [p.cage mark]
        =/  =case       da+now
        =/  bek=beak    [our q.beak.yoke case]
        =/  mars-path  /[a.mars]/[b.mars]
        =/  sky  (rof [~ ~] /gall %cc bek mars-path)
        ?-    sky
            ?(~ [~ ~])
          %-  (slog leaf+"watch-as fact conversion find-fail" >sky< ~)
          (ap-kill-up-slip duct)
        ::
            [~ ~ *]
          =+  !<(=tube:clay q.u.u.sky)
          =/  vax  (vase-up q.cage)
          =/  res  (mule |.((tube vax)))
          ?:  ?=(%| -.res)
            %-  (slog leaf+"watch-as fact conversion failure" p.res)
            (ap-kill-up-slip duct)
          [duct %give (unto-gift duct %fact b.mars (vase-down p.res))]~
        ==
      ::
          %pass
        ::TODO  consider factoring out the wire and note-arvo transformations
        ::      into standalone, functional arms. +ap-nuke and perhaps others
        ::      might like to use that instead of depending on the whole
        ::      pipeline leading up to +ap-from-internal
        =/  =duct  system-duct.state
        =/  =wire  p.card
        =/  neet=real-neet
          ?.  ?=([%pass * %dole *] card)  q.card
          neet.q.card
        :: ?:  ?=(%pyre -.neet)
        ::   %:  mean
        ::     leaf/"gall: %pyre from {<agent-name>}, killing event"
        ::     leaf/"wire: {<wire>}"
        ::     tang.neet
        ::   ==
        =.  wire
          :^  %use  agent-name  run-nonce.yoke
          ?-  -.neet
            %agent  [%out (scot %p ship.neet) name.neet wire]
            %huck   [%out (scot %p ship.neet) name.neet wire]
            %arvo   =-  ?:  ?=(%syscall +<.neet)  -
                        [%hug -]
                    :+  (scot %p ship.attributing.agent-routes)  ::REVIEW  mb change?
                      ::  pack identifying resource id details into the wire
                      ::
                      =;  deet=(unit *)
                        ?~(deet '' (crip ~(rend co %blob u.deet)))
                      ?+  +.neet  ~
                        [@ %trim *]              ~
                        [%behn *]                `time.neet
                        [%clay %read *]          `id.neet
                        [%clay %rest *]          `id.neet
                        [%dill %shot @ %view *]  `ses.neet
                        [%dill %shot @ %flee *]  `ses.neet
                        [%eyre %connect *]       `wat.neet
                        [%khan %fard *]          `[bear `name]:p.neet
                        [%khan %lard *]          `[bear.neet ~]
                      ::
                          [%eyre %disconnect *]
                        =;  det  ?>(?=([%eyre %binding *] det) `wat.det)
                        %-  ~(got by resource-deets.yoke)
                        [wire %eyre %binding binding.neet]
                      ==
                    wire
          ==
        ::
        =/  =note-arvo
          =/  from=desk
            ?:  ?=([%dole *] q.card)  from.q.card
            q.beak:?>(?=(%live -.yoke) yoke)  ::  REVIEW: is it possible to call +ap-from-internal from non %live states
          =/  prov=path  /gall/[from]
          ?-  -.neet
            %huck   note-arvo.neet
              %agent
            [%g %deal-v1 [our ship.neet prov] name.neet task.neet]
          ::
              %arvo
            ?-  +.neet
              [%ames *]
            ?+  +>-.neet  [%a +>.neet]
                ?(%grow %tomb %cull %tend %germ %snip)
              [%g %name agent-name +>.neet]  ::NOTE  yes, %g
            ::
                %keen
              =/  det  (~(got by resource-deets.yoke) p.card %ames %keen spar.neet)
              ?>  ?=([%ames %keen *] det)
              ?~  sec.det   [%a %keen ~ spar.neet]
              ?~  resolved.u.sec.det  ~|([%bad-gall-bookkeeping %expect-brood-resolved] !!)
              ?~  key.u.resolved.u.sec.det  ~|([%bad-gall-bookkeeping %missing-keen-key] !!)
              [%a %keen key.u.resolved.u.sec.det spar.neet]
            ==
              [%behn *]        [%b +>.neet]
            ::
                [%clay *]
              ?+  +>-.neet     [%c +>.neet]
                %read  [%c %warp ship desk `rave]:neet
                %rest  =-  [%c %warp ship desk ~]
                       =;  req  ?>(?=([%clay %warp *] req) +>.req)
                       (~(got by resource-deets.yoke) p.card %clay %warp id.neet)
              ::
                %rite  [%c %info des %& sob]:neet
                %name  [%c %info des %| lab yon]:neet
                %ward  ?^  p.neet  [%c %ward ~]
                       [%c %wink ~]
              ==
            ::
              [%dill *]        [%d +>.neet]
            ::
                [%eyre *]
              ?+  +>-.neet  [%e +>.neet]
                %disconnect  [%e %disconnect binding.neet]
              ::
                  %connect
                ?^  wat.neet  [%e %serve binding.neet wat.neet]
                [%e %connect binding.neet wat.neet]
              ::
                  %set-response
                [%e %set-response from +>+.neet]
              ==
            ::
              [%gall *]        [%g +>.neet]
            ::
              [%iris *]        [%i +>.neet]
            ::
                [%jael *]
              ?+  +>-.neet  [%j +>.neet]
                  %public-keys
                ?^  sub.neet  [%j %public-keys u.sub.neet]
                ::REVIEW  this _crashes_ when closing non-existing sub
                =+  sub=(~(got by resource-deets.yoke) p.card %jael %keys)
                ?>  ?=([%jael %keys *] sub)
                ?-  wat.sub
                  %private  ~|(%bad-gall-bookkeeping !!)
                  %public   [%j %nuke ~]
                  *         [%j %nuke wat.sub]
                ==
              ::
                  %private-keys
                ?~  sub.neet  [%j %nuke ~]
                [%j %private-keys u.sub.neet]
              ==
            ::
              [%khan %fard *]  [%k %fard from p.neet]
              [%khan %lard *]  [%k %lard from bear.neet shed.neet]
            ::
              [%khan *]        [%k +>.neet]
            ::
              [%lick %spin *]  [%l +>.neet(name [agent-name name.neet])]
              [%lick %shut *]  [%l +>.neet(name [agent-name name.neet])]
              [%lick %spit *]  [%l +>.neet(name [agent-name name.neet])]
              [%lick *]        [%l +>.neet]
            ::
                [%syscall *]
              ::NOTE  fake vase because ;; too slow for these kinds of types
              ::NOTE  crash on malformed notes, syscall means no guard rails
              ::REVIEW  consider making %syscall contain a vase instead??
              !<(note-arvo [-:!>(*note-arvo) note-arvo.neet])
            ==
          ==
        [duct %pass wire note-arvo]~
      ==
    ::  +ap-breach: ship breached, so forget about them
    ::
    ++  ap-breach
      |=  =ship
      ^+  ap-core
      =/  in=(list [=duct =^ship =path])  ~(tap by bitt.yoke)
      |-  ^+  ap-core
      ?^  in
        =?  ap-core  =(ship ship.i.in)
          =/  core  ap-load-delete(agent-duct duct.i.in)
          core(agent-duct agent-duct)
        $(in t.in)
      ::
      =/  out=(list [=wire =^ship =term])
        ~(tap ^in ~(key by boat.yoke))
      |-  ^+  ap-core
      ?~  out
        ap-core
      =?  ap-core  =(ship ship.i.out)
        =/  core
          =.  agent-duct  system-duct.state
          =.  wire.i.out  (ap-nonce-wire i.out)
          =/  way         [%out (scot %p ship) term.i.out wire.i.out]
          (ap-specific-take way %kick ~)
        core(agent-duct agent-duct)
      $(out t.out)
    ::  +ap-clog: handle %clog notification from ames
    ::
    ::    Kills subscriptions from .ship in both directions:
    ::      - notifies local app that subscription is dead
    ::      - gives remote %quit to notify subscriber ship
    ::    TODO: %drip local app notification for error isolation
    ::
    ++  ap-clog
      |=  =duct
      ^+  ap-core
      ::
      =/  core  ap-kill-up(agent-duct duct)
      core(agent-duct agent-duct)
    ::  +ap-agent-core: agent core with current bowl and state
    ::
    ++  ap-agent-core
      ?>  ?=(%& -.agent.yoke)
      ?>  ?=(%agent-v1 -.p.agent.yoke)
      ~(. fom.p.agent.yoke (bowl:(vez zuv.yoke) ap-construct-bowl))
    ::  +ap-ducts-from-paths: get ducts subscribed to paths
    ::
    ++  ap-ducts-from-paths
      |=  [target-paths=(list path) target-ship=(unit ship)]
      ^-  (list duct)
      ?~  target-paths
        ?~  target-ship
          ~[agent-duct]
        %+  murn  ~(tap by bitt.yoke)
        |=  [=duct =ship =path]
        ^-  (unit ^duct)
        ?:  =(target-ship `ship)
          `duct
        ~
      %-  zing
      %+  turn  target-paths
      |=  =path
      (ap-ducts-from-path path target-ship)
    ::  +ap-ducts-from-path: get ducts subscribed to path
    ::
    ++  ap-ducts-from-path
      |=  [target-path=path target-ship=(unit ship)]
      ^-  (list duct)
      %+  murn  ~(tap by bitt.yoke)
      |=  [=duct =ship =path]
      ^-  (unit ^duct)
      ?:  ?&  =(target-path path)
              |(=(target-ship ~) =(target-ship `ship))
          ==
        `duct
      ~
    ::  +ap-apply: apply effect.
    ::
    ++  ap-apply
      |=  deal=deal-v1
      ^+  ap-core
      ?-  -.deal
        %watch-as  (ap-subscribe-as +.deal)
        %poke      (ap-poke +.deal)
        %watch     (ap-subscribe +.deal)
        %raw-poke  !!
        %poke-as   !!
        %leave     ap-load-delete
      ==
    ::  +ap-peek: peek.
    ::
    ++  ap-peek
      ~/  %ap-peek
      |=  [veb=? care=term tyl=path]
      ^-  (unit (unit cage))
      ~>  %spin.[(crip "on-peek/{<agent-name>}")]
      ::  take trailing mark off path for %x scrys
      ::
      =^  want=mark  tyl
        ?.  ?=(%x care)  [%$ tyl]
        =.  tyl  (flop tyl)
        [(head tyl) (flop (tail tyl))]
      ::  call the app's +on-peek, producing [~ ~] if it crashes
      ::
      =/  peek-result=(each (unit (unit cage)) tang)
        (ap-mule-peek |.((on-peek:ap-agent-core [care tyl])))
      ?:  ?=(%| -.peek-result)
        ?.  veb  [~ ~]
        ((slog leaf+"peek bad result" p.peek-result) [~ ~])
      ::  for non-%x scries or failed %x scries, produce the result as-is
      ::
      ?.  ?&  ?=(%x care)
              ?=([~ ~ *] p.peek-result)
          ==
        p.peek-result
      =*  have  p.u.u.p.peek-result
      ::  +ap-mule-peek has already converted the result's vase to the live
      ::  kelvin.  if the requested mark already matches, produce it as-is.
      ::
      ?:  =(want have)
        p.peek-result
      ::  otherwise convert .have -> .want with clay's tube, which takes and
      ::  produces live vases.
      ::
      =/  tuc=(unit (unit cage))
        (rof [~ ~] /gall %cc [our q.beak.yoke da+now] /[have]/[want])
      ?.  ?=([~ ~ *] tuc)
        =/  msg  "%{(trip agent-name)}: ".
                 "peek no tube from {(trip have)} to {(trip want)}"
        ((slog leaf+msg ~) ~)
      =/  =tube:clay  !<(tube:clay q.u.u.tuc)
      =/  res  (mule |.((tube q.u.u.p.peek-result)))
      ?:  ?=(%& -.res)
        ``want^p.res
      =/  msg  "%{(trip agent-name)}: ".
               "peek failed tube from {(trip have)} to {(trip want)}"
      ((slog leaf+msg p.res) ~)
    ::  +ap-move: send move directly
    ::
    ++  ap-move
      |=  =(list move)
      ap-core(agent-moves (weld (flop list) agent-moves))
    ::  +ap-give: return result.
    ::
    ++  ap-give
      |=  gift=gift:agent:gall:v1  ::TODO  make like +ap-pass if ever called with other than %kick
      (ap-move (ap-from-internal %give gift))
    ::  +ap-pass: request action as if the agent did it
    ::
    ::NOTE  because this is only called inside of gall, with in-line defined
    ::      neets, we want that to be type-checked even though the agent api
    ::      isn't. replace that %syscall with a typed version.
    ::
    ++  ap-pass
      |=  $:  =path
              $=  neet
              $%  $<([%arvo %syscall *] neet)
                  [%arvo %syscall note-arvo]
          ==  ==
      (ap-move (ap-from-internal %pass path neet))
    ::  +ap-construct-bowl: set up bowl.
    ::
    ++  ap-construct-bowl
      ^-  bowl
      :*  :*  our                                     ::  host
              ship.attributing.agent-routes           ::  guest
              agent-name                              ::  agent
              path.attributing.agent-routes           ::  provenance
          ==                                          ::
          :*  wex=boat.yoke                           ::  outgoing
              sup=bitt.yoke                           ::  incoming
              ^=  sky                                 ::  bindings
              %-  ~(run-plot of-farm sky.yoke)
              (bake tail ,plot)
              ras=resources.yoke                      ::  resources
              rad=resource-deets.yoke                 ::  resource details
          ==                                          ::
          :*  act=change.stats.yoke                   ::  tick
              eny=eny.stats.yoke                      ::  nonce
              now=time.stats.yoke                     ::  time
              byk=beak.yoke                           ::  source
              ^=  peg                                 ::  granted permissions
              ?~  perms=(~(get by perms.state) q.beak.yoke)
                *(set perm)
              peg.u.perms
      ==  ==
    ::  +ap-reinstall: reinstall.
    ::
    ++  ap-reinstall
      ~/  %ap-reinstall
      |=  =agent-any
      ^+  ap-core
      ::  sanity check, .inflating should only contain entries for the
      ::  duration of this arm
      ::
      ?>  =(~ inflating)
      =<  ~|  inflating=inflating
          ?>(=(~ inflating) .)
      ^+  ap-core
      ~>  %spin.[(crip "on-save/{<agent-name>}")]
      =/  old-state=vase:h136
        ?:  ?=(%& -.agent.yoke)
          on-save:ap-agent-core
        state.p.agent.yoke
      ::  allowed resources by granted permissions
      ::
      =/  perms  peg:(~(gut by perms.state) q.beak.yoke [peg=~ peq=~])
      =/  allow-res=(set arvo-resource)
        ?:  ?=(%base q.beak.yoke)  resources.yoke
        %~  key  by
        (deps:prune our perms ~(tap in resources.yoke) resource-deets.yoke)
      =/  kick-res=(list arvo-resource)
        ~(tap in (~(dif in resources.yoke) allow-res))
      ::
      ::NOTE  tmi...
      ?:  ?|  =(%& -.agent.yoke)        ::  running, or
              ?=([%| %| *] agent.yoke)  ::  dirty suspend
          ==
        ::  agent was already running, reload with the new core
        ::
        =^  error  ap-core
          (ap-install(agent.yoke &+agent-any) `old-state)
        ?^  error
          (mean >%load-failed< (frag-to-tang u.error))
        ?:  ?=(%base q.beak.yoke)  ap-core
        ::  suspending agent resources if permission been revoked
        ::
        |-  ^+  ap-core
        ?~  kick-res  ap-core
        ?~  tac=(drop-resource:track i.kick-res resource-deets.yoke)
          $(kick-res t.kick-res)
        ::  +reqs:prune will always allow %ames resources.
        ::  we never want to produce any here due to +ap-from-internal api
        ::
        ?<  ?=(%ames -.u.tac)  ::  see +drop-resource
        ::NOTE  we bypass +ap-handle-result, do (essentially) the
        ::      +ap-handle-resource bookkeeping directly here
        =.  ap-core  (ap-move (ap-from-internal [%pass wire.i.kick-res %arvo u.tac]))
        =.  ap-core  (ap-signal-drop-resource i.kick-res)
        $(kick-res t.kick-res)
      ::
      ::  we take a copy here because we want to only operate on resources
      ::  that existed during +ap-idle, not ones created during +ap-install
      =/  og-boat       boat.yoke
      =/  og-resources  (~(int in resources.yoke) allow-res)
      ::  agent was suspended, we need to inflate its resources.
      ::  mark all the resources as to-be-inflated.
      ::
      =.  inflating
        %-  %~  uni  in
            ^+  inflating
            (~(run in og-resources) (lead %&))
        ^+  inflating
        (~(run in ~(key by og-boat)) (lead %|))
      ::  load the agent back up
      ::
      =^  error  ap-core
        (ap-install(agent.yoke &+agent-any) `old-state)
      ?^  error
        (mean >%load-failed< (frag-to-tang u.error))
      ::  on the agent's behalf, drop resources revoked due to perms,
      ::  and notify the agent
      ::
      =.  ap-core
        |-  ^+  ap-core
        ?~  kick-res  ap-core
        $(kick-res t.kick-res, ap-core (ap-signal-drop-resource i.kick-res))
      ::  simulate kicks on the subscriptions that we closed for them
      ::
      =.  ap-core
        %-  ~(rep by og-boat)
        |=  [[key=[=wire =dock] ? =path] acc=_ap-core]
        =.  ap-core  acc
        =.  inflating  (~(del in inflating) |+key)
        ::  if the sub was left by previous invocation, don't reinflate
        ::
        ?.  (~(has by boat.yoke) key)  ap-core
        ::NOTE  could be simulating a kick for un-acked subscription
        =:  boar.yoke  (~(del by boar.yoke) key)
            boat.yoke  (~(del by boat.yoke) key)
          ==
        =^  fag  ap-core  (ap-ingest ~ |.((on-agent:ap-agent-core wire.key %kick ~)))
        ?~  fag  ap-core
        %+  ap-error
          [from.u.fag leaf/"take %kick failed (b)" tang.u.fag]
        [%on-agent wire.key %kick ~]
      ::  reinflate arvo-resources
      ::
      %-  ~(rep in og-resources)
      |=  [res=arvo-resource acc=_ap-core]
      ::REVIEW  cards produced here don't go through +ap-ingest, so can happen
      ::        regardless of permission state
      =.  ap-core  acc
      ?-    +.res
        ::  re-establish trivially
        ::
          [%ames %keen *]
        ::  re-start all of the agent's namespace read requests
        ::  (+ap-idle stopped them)
        ::
        =.  inflating  (~(del in inflating) &+res)
        ?.  (~(has in resources.yoke) res)  ap-core
        =+  det=(~(got by resource-deets.yoke) res)
        ?>  ?=([%ames %keen *] det)
        ?~  sec.det
          (ap-pass wire.res %arvo %ames %keen | spar.res)
        ?~  resolved.u.sec.det  ap-core  ::  encrypted keen awaiting key
        ?~  key.u.resolved.u.sec.det
          ::  brood resolved with no key while suspended
          (ap-generic-take | ~ wire.res %ames %sage spar.res ~)
        ::  got key while suspended, reset to pending and re-request brood
        =.  resource-deets.yoke
          (~(put by resource-deets.yoke) res det(sec `~))
        (ap-request-brood wire.res spar.res)
        ::
          ?([%behn %wait *] [%clay ?(%tire %ward)] [%dill *])
        =.  inflating  (~(del in inflating) &+res)
        ?.  (~(has in resources.yoke) res)  ap-core
        %-  ap-move
        %-  ap-from-internal
        :^  %pass  wire.res  %arvo
        ?-  +.res
          [%behn %wait *]  [%behn %wait time.res]
          [%clay %tire]    [%clay %tire `~]
          [%clay %ward]    [%clay %ward `~]
          [%dill %logs]    [%dill %logs `~]
          [%dill %mass]    [%dill %mass ~]
          [%dill %view *]  [%dill %shot ses.res %view ~]
        ==
      ::
        ::  re-establish from deets
        ::
          ?([%clay %warp *] [%eyre ?(%binding %cache) *] [%jael %keys])
        =.  inflating  (~(del in inflating) &+res)
        ?.  (~(has in resources.yoke) res)  ap-core
        %-  ap-move
        %-  ap-from-internal
        :^  %pass  wire.res  %arvo
        =+  det=(~(got by resource-deets.yoke) res)
        ?-  +.res
            [%clay %warp *]  ?>  ?=([%clay %warp *] det)
          [%clay %read id.res [ship desk rave]:det]
        ::
            [%eyre %binding *]  ?>  ?=([%eyre %binding *] det)
          [%eyre %connect binding.res wat.det]
        ::
            [%eyre %cache *]  ?>  ?=([%eyre %cache *] det)
          [%eyre %set-response url.res `entry.det]
        ::
            [%jael %keys]  ?>  ?=([%jael %keys *] det)
          ?-  wat.det
            %private  [%jael %private-keys `~]
            %public   [%jael %public-keys `~]
            *         [%jael %public-keys `wat.det]
          ==
        ==
      ::
      ::
        ::  signal only
        ::
          [%iris %request]
        =.  inflating  (~(del in inflating) &+res)
        ?.  (~(has in resources.yoke) res)  ap-core
        ::  we depend on +ap-generic-take to untrack the resource
        ::
        (ap-generic-take | ~ wire.res [%iris %http-response %cancel ~])
      ::
        ::  signal from deets (queued)
        ::
          [%khan %thread *]
        =.  inflating  (~(del in inflating) &+res)
        ?.  (~(has in resources.yoke) res)
          ~&  %gall-strange-inflate-culled-thread
          ap-core
        ?~  det=(~(get by resource-deets.yoke) res)
          ap-core
        ?>  ?=([%khan %thread *] u.det)
        ::  we depend on +ap-generic-take to untrack the resource
        ::
        ::NOTE  careful with the deets!
        (ap-generic-take | [bear name]:res wire.res %khan %arow result.u.det)
      ::
        ::  signal + re-establish
        ::
          [%lick %spin *]
        ?.  (~(has in resources.yoke) res)
          ap-core(inflating (~(del in inflating) &+res))
        =.  ap-core
          (ap-generic-take | ~ wire.res [%lick %soak [agent-name name.res] %disconnect ~])
        =.  inflating  (~(del in inflating) &+res)
        ?.  (~(has in resources.yoke) res)  ap-core
        %-  ap-move
        %-  ap-from-internal
        [%pass wire.res %arvo [%lick %spin name.res]]
      ==
    ::  +ap-signal-drop-resource: construct gift notifying agent
    ::  about resource being revoked due to perms and drop resource.
    ::
    ++  ap-signal-drop-resource
    |=  res=arvo-resource
    ^+  ap-core
    (ap-handle-gift wire.res [%revoked res])
    ::  +ap-subscribe-as: apply %watch-as.
    ::
    ++  ap-subscribe-as
      |=  [=mark =path]
      ^+  ap-core
      =.  marks.yoke  (~(put by marks.yoke) agent-duct mark)
      (ap-subscribe path)
    ::  +ap-subscribe: apply %watch.
    ::
    ++  ap-subscribe
      ~/  %ap-subscribe
      |=  pax=path
      ^+  ap-core
      ~>  %spin.[(crip "on-watch/{<agent-name>}")]
      =/  incoming   [ship.attributing.agent-routes pax]
      =.  bitt.yoke  (~(put by bitt.yoke) agent-duct incoming)
      =^  maybe-frag  ap-core
        %+  ap-ingest  %watch-ack  |.
        (on-watch:ap-agent-core pax)
      ?^  maybe-frag
        ap-silent-delete
      ap-core
    ::  +ap-poke: apply %poke.
    ::
    ++  ap-poke
      ~/  %ap-poke
      |=  cage=cage:v1
      ^+  ap-core
      ~>  %spin.[(crip "on-poke/{<agent-name>}")]
      =^  maybe-frag  ap-core
        %+  ap-ingest  %poke-ack  |.
        (on-poke:ap-agent-core cage)
      ap-core
    ::  +ap-error: pour error.
    ::
    ++  ap-error
      |=  [=frag:agent call=call-in]
      ^+  ap-core
      ~>  %spin.[(crip "on-fail/{<agent-name>}")]
      =/  form  |=(=tank [%rose [~ "! " ~] tank ~])
      =^  maybe-frag  ap-core
        %+  ap-ingest  ~  |.
        %+  on-fail:ap-agent-core
          frag(tang (turn tang.frag form))
        (call:(vez zuv.yoke) call)
      ::TODO  maybe print about +on-fail failure?
      ap-core
    ::  +ap-dozing-take: handle sign for suspended agent
    ::
    ++  ap-dozing-take
      |=  [syscall=? deets=* =wire =sign-arvo]
      ^+  ap-core
      ?:  syscall
        %-  (slog leaf+"gall: {<agent-name>} dozing, dropping %syscall {<+<.sign-arvo>}" ~)
        ap-core
      ?+  sign-arvo
        ::NOTE  seeing this indicates gall didn't clean up the suspend agent's
        ::      resource properly
        %-  (slog leaf+"gall: {<agent-name>} dozing, dropping {<+<.sign-arvo>}" ~)
        ap-core
      ::
          [%khan %arow *]
        ::  because we can't deflate khan threads (no api), and we don't want
        ::  to inflate anyway (no idempotency guarantee), we instead queue up
        ::  a response if we get one
        ::
        =-  ap-core(resource-deets.yoke -)
        =/  res=arvo-resource
          [wire %khan %thread ;;([bear:khan (unit term)] deets)]
        ?<  (~(has by resource-deets.yoke) res)
        (~(put by resource-deets.yoke) res %khan %thread p.sign-arvo)
      ==
    ::  +ap-generic-take: call agent with gift-user from sign-arvo
    ::
    ++  ap-generic-take
      ~/  %ap-generic-take
      |=  [syscall=? deets=* =wire =sign-arvo]
      ^+  ap-core
      ~>  %spin.[(crip "on-arvo/{<agent-name>}")]
      %+  ap-handle-gift  wire
      ^-  gift-user-v1
      ?:  syscall  [%syscall kelvin=zuse sign-arvo]
      ?+  sign-arvo
          ~&  [%gall-unexpected-sign [- +<]:sign-arvo]
          ~&  %gall-will-inject-syscall  ::REVIEW
          [%syscall kelvin=zuse sign-arvo]
      ::
        [%ames %sage *]           sign-arvo
        [%behn %wake *]           [%behn %wake ;;(time deets)]
        [%clay %writ *]           [%clay %read deets p.sign-arvo]
        [%clay %wris *]           [%clay %reds deets p.sign-arvo q.sign-arvo]
        [%clay %tire *]           [%clay %tire p.sign-arvo]
        [%clay %mere *]           sign-arvo
        [%clay %ward *]           sign-arvo
        [%dill %blit *]           [%dill %blit ;;(@tas deets) p.sign-arvo]
        [%dill %logs *]           sign-arvo
        [%dill %meme *]           sign-arvo
        [%eyre %bound *]          :*  %eyre  %bound
                                      accepted.sign-arvo  binding.sign-arvo
                                      ;;($@(term generator:eyre) deets)
                                  ==
        [%jael %private-keys *]   sign-arvo
        [%jael %public-keys *]    sign-arvo
        [%jael %turf *]           sign-arvo
        [%iris %http-response *]  sign-arvo
        [%khan %arow *]           =+  ;;([=bear:khan name=(unit term)] deets)
                                  [%khan %arow bear name p.sign-arvo]
        [%lick %soak *]           ~|  [%gall-lick-bad-name name.sign-arvo]
                                  ?>  &(?=(^ name.sign-arvo) =(agent-name i.name.sign-arvo))
                                  sign-arvo(name (tail name.sign-arvo))
      ==
  ::
    ++  ap-handle-gift
      |=  [=wire gift=gift-user-v1]
      ^+  ap-core
      =.  yoke  (ap-handle-resource-gift wire gift)
      =^  maybe-frag  ap-core
        %+  ap-ingest  ~  |.
        (on-arvo:ap-agent-core wire (gift:(vez zuv.yoke) gift))
      ?^  maybe-frag
        (ap-error u.maybe-frag %on-arvo wire gift)
      ap-core
    ::  +ap-specific-take: specific take.
    ::
    ++  ap-specific-take
      |=  [=wire unto=unto-v1]
      ^+  ap-core
      ~|  wire=wire
      ?>  ?=([%out @ @ *] wire)
      =/  other-ship  (slav %p i.t.wire)
      =/  other-agent  i.t.t.wire
      =/  =dock  [other-ship other-agent]
      =/  agent-wire  t.t.t.wire
      =/  nonce=@  0
      ::
      =^  sign=sign:agent:gall:v1  ap-core
        ?.  ?=(%raw-fact -.unto)
          [unto ap-core]
        =/  =case  da+now
        ?:  ?=(%spider agent-name)
          :-  [%fact mark.unto `vase:h136`[%noun noun.unto]]
          ap-core
        =/  sky  (rof [~ ~] /gall %cb [our q.beak.yoke case] /[mark.unto])
        ?.  ?=([~ ~ *] sky)
          (mean leaf+"gall: ames mark fail {<mark.unto>}" ~)
        ::
        =+  !<(=dais:clay q.u.u.sky)
        =/  res  (mule |.((vale:dais noun.unto)))
        ?:  ?=(%| -.res)
          (mean leaf+"gall: ames vale fail {<mark.unto>}" p.res)
        :-  [%fact mark.unto (vase-down p.res)]
        ap-core
      |^  ^+  ap-core
          ::  %poke-ack has no nonce; ingest directly
          ::
          ?:  ?=(%poke-ack -.sign)
            ingest-and-check-error
          ::  if .agent-wire matches, it's an old pre-nonce subscription
          ::
          ?:  (~(has by boat.yoke) sub-key)
            run-sign
          ::  if an app happened to use a null wire, no-op
          ::
          ?:  =(~ agent-wire)
            on-missing
          =/  has-nonce=(unit @ud)  (slaw %ud (head agent-wire))
          ?:  &(?=(~ has-nonce) ?=(%kick -.sign))
            on-weird-kick
          ::  pop nonce off .agent-wire and match against stored subscription
          ::
          ?>  ?=(^ has-nonce)
          =:  nonce       u.has-nonce
              agent-wire  (tail agent-wire)
            ==
          ?~  got=(~(get by boar.yoke) sub-key)
            on-missing
          ?:  =(nonce.u.got nonce)
            run-sign
          (on-bad-nonce nonce.u.got)
      ::
      ++  sub-key  [agent-wire dock]
      ++  ingest
        ~>  %spin.[(crip "on-agent/{<agent-name>}")]
        (ap-ingest ~ |.((on-agent:ap-agent-core agent-wire sign)))
      ++  error
        |=  [=frag:agent =tank]
        %+  ap-error
          [from.frag tank tang.frag]
        [%on-agent agent-wire sign]
      ++  run-sign
        ?-    -.sign
            %poke-ack  !!
            %fact
          =^  fag  ap-core  ingest
          ?~  fag  ap-core
          =.  ap-core  (ap-kill-down sub-key)
          (error u.fag leaf/"take %fact failed, closing subscription")
        ::
            %kick
          =:  boar.yoke  (~(del by boar.yoke) sub-key)
              boat.yoke  (~(del by boat.yoke) sub-key)
            ==
          ingest-and-check-error
        ::
            %watch-ack
          ?.  (~(has by boat.yoke) sub-key)
            %.  ap-core
            %+  trace  odd.veb.bug.state  :-  %|  :~
              leaf+"got ack for nonexistent subscription"
              leaf+"{<dock>}: {<agent-wire>}"
              >wire=wire<
            ==
          =?  boar.yoke  ?=(^ p.sign)  (~(del by boar.yoke) sub-key)
          ::
          =/  [acked=? =path]  (~(got by boat.yoke) sub-key)
          ?:  &(?=(~ p.sign) acked)
            ::  if there's no error and the subscription has been acked, no-op
            ::
            %.  ap-core
            %+  trace  odd.veb.bug.state
            &+"2nd watch-ack on {<path>}"
          =.  boat.yoke
            ?^  p.sign  (~(del by boat.yoke) sub-key)
            ::
            %+  ~(jab by boat.yoke)  sub-key
            |=  val=[acked=? =^path]
            val(acked &)
          ::
          ingest-and-check-error
        ==
      ::
      ++  on-missing
        %.  ap-core
        %+  trace  odd.veb.bug.state  :-  %.n  :~
          leaf+"got {<-.sign>} for nonexistent subscription"
          leaf+"{<dock>}: {<[nonce=nonce agent-wire]>}"
          >wire=wire<
        ==
      ::
      ++  on-weird-kick
        %.  run-sign
        %+  trace  odd.veb.bug.state  :-  %.n  :~
          leaf+"got %kick for nonexistent subscription"
          leaf+"{<dock>}: {<agent-wire>}"
          >wire=wire<
        ==
      ::
      ++  on-bad-nonce
        |=  stored-nonce=@
        %.  ap-core
        %+  trace  odd.veb.bug.state  :-  %.n  :~
          =/  nonces  [expected=stored-nonce got=nonce]
          =/  ok  |(?=(?(%fact %kick) -.sign) =(~ p.sign))
          leaf+"stale {<-.sign>} {<nonces>} ok={<ok>}"
        ::
          leaf+"{<dock>}: {<agent-wire>}"
          >wire=wire<
        ==
      ::
      ++  ingest-and-check-error
        ^+  ap-core
        =^  fag  ap-core  ingest
        ?~(fag ap-core (error u.fag leaf/"take {<-.sign>} failed"))
      --
    ::  +ap-install: install wrapper.
    ::
    ++  ap-install
      |=  old-agent-state=(unit vase:h136)
      ^-  [(unit frag:agent) _ap-core]
      ::
      =^  maybe-frag  ap-core  (ap-upgrade-state old-agent-state)
      ::
      =.  agent-config
        :_  agent-config
        ^-  (each suss tang)
        ?^  maybe-frag
          |/(frag-to-tang u.maybe-frag)
        &/[agent-name ?~(old-agent-state %boot %bump) now]
      ::
      [maybe-frag ap-core]
    ::  +ap-upgrade-state: low-level install.
    ::
    ++  ap-upgrade-state
      ~/  %ap-upgrade-state
      |=  maybe-vase=(unit vase:h136)
      ^-  [(unit frag:agent) _ap-core]
      ~>  %spin.[(crip "on-init/{<agent-name>}")]
      ::
      =^  maybe-frag  ap-core
        %+  ap-ingest  ~
        ?~  maybe-vase
          |.  on-init:ap-agent-core
        |.  (on-load:ap-agent-core u.maybe-vase)
      [maybe-frag ap-core]
    ::  +ap-silent-delete: silent delete.
    ::
    ++  ap-silent-delete
      ^+  ap-core
      ap-core(bitt.yoke (~(del by bitt.yoke) agent-duct))
    ::  +ap-load-delete: load delete.
    ::
    ++  ap-load-delete
      ^+  ap-core
      ~>  %spin.[(crip "on-leave/{<agent-name>}")]
      ::
      =/  maybe-incoming  (~(get by bitt.yoke) agent-duct)
      ?~  maybe-incoming
        ap-core
      ::
      =/  incoming   u.maybe-incoming
      =.  bitt.yoke  (~(del by bitt.yoke) agent-duct)
      ::
      =^  maybe-frag  ap-core
        %+  ap-ingest  ~  |.
        (on-leave:ap-agent-core q.incoming)
      ?^  maybe-frag
        (ap-error u.maybe-frag %on-leave q.incoming)
      ap-core
    ::  +ap-kill-up: 2-sided kill from publisher side
    ::
    ++  ap-kill-up
      ^+  ap-core
      ::
      =>  ap-load-delete
      (ap-give %kick ~ ~)
    ::  +ap-kill-up-slip: 2-sided kill from publisher side by slip
    ::
    ::  +ap-kill-up is reentrant if you call it in the
    ::  middle of processing another deal
    ::
    ::  Should probably call +ap-error with error message
    ::
    ++  ap-kill-up-slip
      |=  =duct
      ^-  (list move)
      ::
      =/  =sack  [our our /gall/[agent-name]]
      :~  [duct %slip %g %deal-v1 sack agent-name %leave ~]
          [duct %give %unto %kick ~]
      ==
    ::  +ap-kill-down: 2-sided kill from subscriber side
    ::
    ::    Must process leave first in case kick handler rewatches.
    ::
    ++  ap-kill-down
      |=  [sub-wire=wire =dock]
      ^+  ap-core
      =.  ap-core
        ::  we take care to include the nonce in the "kernel-facing" wire
        ::
        (ap-pass (ap-nonce-wire sub-wire dock) %agent dock %leave ~)
      (ap-pass sub-wire %huck dock %b %huck [%gall %unto %kick ~])
    ::  +ap-doff: kill old-style outgoing subscriptions
    ::
    ++  ap-doff
      |=  ship=(unit ship)
      ^+  ap-core
      =/  subs  ~(tap in ~(key by boat.yoke))
      |-  ^+  ap-core
      ?~  subs  ap-core
      =+  [wyr dok]=i.subs
      ?:  &(?=(^ ship) !=(u.ship ship.dok))
        $(subs t.subs)
      ::  if we haven't created new-style (nonced) subscriptions yet,
      ::  kick the old-style (nonceless) one that's in use right now.
      ::
      ::NOTE  yes, still safe for pre-release ships with nonce=1,
      ::      this makes a new flow but cleans it up right away.
      ::
      =?  ap-core  (gte 1 (~(got by boar.yoke) wyr dok))
        (ap-pass wyr %agent dok %leave ~)
      $(subs t.subs)
    ::  +ap-rake: clean up the dead %leave's
    ::
    ++  ap-rake
      |=  all=?
      =/  subs  ~(tap in ~(key by boat.yoke))
      |^  ^+  ap-core
      ?~  subs  ap-core
      =/  [=wire =dock]  i.subs
      =/  non  (~(got by boar.yoke) wire dock)
      ?:  &(!all =(0 non))
        $(subs t.subs)
      ?~  per=(scry-peer-state p.dock)
        $(subs t.subs)
      ::
      =/  dud=(set duct)
        =/  mod=^wire
          :*  %gall  %use  agent-name  run-nonce.yoke
              %out  (scot %p p.dock)  q.dock
              '0'  wire
          ==
        %-  ~(rep by by-duct.ossuary.u.per)
        |=  [[=duct =bone] out=(set duct)]
        ^+  out
        ?.  ?&  ?=([* [%gall %use @ @ %out @ @ @ *] *] duct)
                =(mod i.t.duct(i.t.t.t.t.t.t.t '0'))
            ==
          out
        ?:  (~(has in closing.u.per) bone)  out
        ~>  %slog.0^leaf+"gall: rake {<i.t.duct>}"
        (~(put in out) duct)
      ::
      %-  ap-move
      (turn ~(tap in dud) |=(d=duct [+.d %pass -.d %a %cork p.dock]))
      ::
      ++  scry-peer-state
        |=  her=ship
        ~+  ^-  (unit peer-state:ames)
        =/  sky  (rof [~ ~] /gall %ax [our %$ da+now] /peers/(scot %p her))
        ?:  |(?=(~ sky) ?=(~ u.sky))
          ~
        =/  sat  !<(ship-state:ames q.u.u.sky)
        ?>(?=(%known -.sat) (some +.sat))
      --
    ::  +ap-lave: delete stale incoming subscriptions in %gall
    ::
    ++  ap-lave
      |=  [v=?(%a %g) =duct]
      ^+  ap-core
      =;  core=_ap-core
        core(agent-duct agent-duct)
      ?:  ?=(%a v)
        ap-kill-up(agent-duct duct)
      ap-load-delete(agent-duct duct)
    ::  +ap-mule: run virtualized with intercepted scry, preserving type
    ::
    ::    Compare +mute and +mule.  Those pass through scry, which
    ::    doesn't allow us to catch crashes due to blocking scry.  If
    ::    you intercept scry, you can't preserve the type
    ::    polymorphically.  By monomorphizing, we are able to do so
    ::    safely.
    ::
    ++  ap-mule
      |=  run=_^?(|.(*step:agent:gall:v1))
      ^-  (each step:agent:gall:v1 tang)
      =/  res  (mock [run %9 2 %0 1] (ap-look rof [~ ~] /gall/[agent-name]))
      ?-  -.res
        %0  [%& !<(step:agent:gall:v1 [-:!>(*step:agent:gall:v1) p.res])]
        %1  =+  p=((soft path) p.res)
            [%| ?~(p >p.res< (smyt u.p)) ~]
        %2  [%| p.res]
      ==
    ::  +ap-mule-peek: same as +ap-mule but for (unit (unit cage))
    ::
    ++  ap-mule-peek
      |=  run=_^?(|.(*(unit (unit cage:v1))))
      ^-  (each (unit (unit cage)) tang)
      =/  res  (mock [run %9 2 %0 1] (ap-look rof [~ ~] /gall/[agent-name]))
      ?-    -.res
          %0
        =/  out  !<((unit (unit cage:v1)) [-:!>(*(unit (unit cage:v1))) p.res])
        [%& (peek:(vez zuv.yoke) out)]
      ::
        %1  =+  p=((soft path) p.res)
            [%| ?~(p >p.res< (smyt u.p)) ~]
        %2  [%| p.res]
      ==
    ::  +ap-look: namespase permission check
    ::
    ++  ap-look
      |=  [rof=roof lyc=gang pov=path]
      =;  ruf=roof  (look ruf lyc pov)
      |=  [lyc=gang pov=path =omen]
      ^-  (unit (unit (cask vase)))
      ?.  ?|  =(%base q.beak.yoke)
              (rite:guard our peg:(~(gut by perms.state) q.beak.yoke [peg=~ peq=~]) [vis.omen bem.omen])
          ==
        =/  sef=tape  "%{(trip q.beak.yoke)}/{(trip agent-name)}"
        =/  tar=tape  "{<vis.omen>} {(spud (en-beam bem.omen))}"
        %.  ~
        %+  trace  odd.veb.bug.state
        |+[leaf+"insufficient permission: {sef} scrying for {tar}" ~]
      =/  dat  (rof lyc pov omen)
      =/  sim  sim:(vez zuv.yoke)
      ?~  sim                dat
      ?.  ?=([~ ~ *] dat)    dat
      ::  an agent of the previous kelvin: convert results that carry vases
      ::
      ::    +look checks that a result's type nests in the type the agent
      ::    asked for, after +look converts that type with +next-type.  for
      ::    plain data it does.
      ::    the live $vase doesn't nest the previous kelvin's, so the
      ::    results that carry vases are converted to the agent's kelvin:
      ::
      ::    - %ca (a built file), %cr (a file), ames' /snd-bones: a vase of a
      ::      vase.  convert the inner vase.
      ::    - %cs /cage: a cage.  convert its vase.
      ::    - %cb (dais), %cc (tube), %cs /open: code that takes or produces
      ::      live vases.  wrap it in code that converts the agent's vases
      ::      to the live kelvin and the results back (see +zuse-prev).
      ::
      =*  vax  q.u.u.dat
      =/  vase-in-vase
        |=(v=vase `vase`[vase.u.sim (slum prev.u.sim v)])
      :^  ~  ~  p.u.u.dat
      ?+    vis.omen  vax
        ?(%ca [%c %a] %cr [%c %r])  (vase-in-vase !<(vase vax))
        ?(%cb [%c %b])              (dais.u.sim !<(dais:clay vax))
        ?(%cc [%c %c])              (tube.u.sim !<(tube:clay vax))
      ::
          ?(%cs [%c %s])
        ?+  s.bem.omen  vax
          [%open *]  (open.u.sim !<(open:clay vax))
        ::
            [%cage *]
          =+  !<(=cage vax)
          `vase`[cage.u.sim [p.cage (slum prev.u.sim q.cage)]]
        ==
      ::
          ?(%ax [%a %x])
        ?.  ?=([%snd-bones *] s.bem.omen)  vax
        (vase-in-vase !<(vase vax))
      ==
    ::  +ap-ingest: call agent arm
    ::
    ::    Handle acks here because they need to be emitted before the
    ::    rest of the moves.
    ::
    ++  ap-ingest
      |=  [ack=?(%poke-ack %watch-ack ~) run=_^?(|.(*step:agent:gall:v1))]
      ^-  [(unit frag:agent) _ap-core]
      ::  if agent tried doing something without permission,
      ::  we must never persist the .run result
      ::
      =/  result=(each [(list card:agent:gall:v1) form:agent:gall:v1] frag:agent)
        =/  ran  (ap-mule run)
        ::  the agent's cards, converted (see +vez).  a card that can't be
        ::  converted fails the agent, as a crash would.
        ::
        =/  res=(each [(list card:agent:gall:v1) form:agent:gall:v1] tang)
          ?:  ?=(%| -.ran)  ran
          =/  caz  (mule |.((check:(vez zuv.yoke) -.p.ran)))
          ?:  ?=(%| -.caz)  caz
          [%& p.caz +.p.ran]
        ?-  -.res
          %|  |+[%crash p.res]
        ::
            %&
          =;  allowed=(each ~ tang)
            ?:  -.allowed  res
            |+[%perms p.allowed]
          ?:  =(%base q.beak.yoke)  [%& ~]
          %^  (cres-tang-of:guard v1)  our
            peg:(~(gut by perms.state) q.beak.yoke [peg=~ peq=~])
          -.p.res
        ==
      ::
      =^  new-moves  ap-core
        ?:  ?=(%| -.result)  [~ ap-core]
        (ap-handle-result p.result)
      =/  maybe-frag=(unit frag:agent)
        ?:  ?=(%& -.result)  ~
        `p.result
      =/  ack-moves=(list move)
        %-  zing
        %-  turn  :_  ap-from-internal
        ^-  (list carp)
        ?-  ack
          ~      ~
          %poke-ack   [%give %poke-ack (bind maybe-frag tail)]~
          %watch-ack  [%give %watch-ack (bind maybe-frag tail)]~
        ==
      ::
      =.  agent-moves
        :(weld (flop new-moves) ack-moves agent-moves)
      [maybe-frag ap-core]
    ::  +ap-handle-result: handle result.
    ::
    ++  ap-handle-result
      ~/  %ap-handle-result
      |=  result=[(list card:agent:gall:v1) form:agent:gall:v1]
      ^-  [(list move) _ap-core]
      =.  agent.yoke      &+[%agent-v1 +.result]
      ::TODO  if we filter out "duplicate resource creation" cards here,
      ::      then we don't have to account for them in +ap-handle-peers and co
      ::      (and if we don't, we have to update handle-peers and co)
      =/  og-deets        resource-deets.yoke
      =^  caz       yoke  (ap-handle-resources -.result)
      =^  caz  boat.yoke  (ap-handle-peers-tracking caz)
      =.  caz             (skip caz ap-redundant)
      =^  caz  ap-core    (ap-handle-peers-transforms caz)
      =^  fex  ap-core    (ap-handle-sky (cards:(vez zuv.yoke) caz))
      ::NOTE  hacky, mb do +uni:by with og-deets
      =/  moves           (zing (turn fex ap-from-internal(resource-deets.yoke og-deets)))
      ::TODO  why +ap-handle-kicks here, on .moves? those only result from
      ::      formal %kick already present in the caz cards
      ::      same for +ap-handle-peers, none of the transforms above add/remove watches or leaves
      =.  bitt.yoke       (ap-handle-kicks moves)
      [moves ap-core]
    ::  +ap-redundant: true for side-effects redundant with deflation
    ::
    ::NOTE  we assume that a +ap-handle-resources call will delete the
    ::      resource's tracking, which will prevent it from being reinflated
    ::
    ++  ap-redundant
      |=  card=card:agent:gall:v1
      ^-  ?  ::  drop y/n
      ?:  =(~ inflating)  |
      =;  res=$@(~ (each arvo-resource [=wire =dock]))
        ?~  res  |
        (~(has in inflating) res)  ::  deletion already happened but inflation hasn't
      |-
      ?+  card  ~
          [%pass * %arvo *]
        =+  res=((card-resource-of:track v1) card)
        ?.  ?=([%| *] res)  ~
        &+[p.card res.res]
      ::
          [%pass * %agent *]
        ?+  -.task.q.card  ~
          %leave  |+[p.card [ship name]:q.card]
        ==
      ::
        [%pass * %dole *]   $(q.card rote.q.card)
      ==
    ::  +ap-handle-resources: track resources created/used by the agent
    ::
    ++  ap-handle-resources
      =|  out=(list card:agent:gall:v1)
      =|  dol=(unit desk)
      |=  caz=(list card:agent:gall:v1)
      ^+  [out yoke]  ::NOTE  just .resources and .resource-deets, should unify those
      ?~  caz  [(flop out) yoke]
      ?.  ?=([%pass *] i.caz)
        $(caz t.caz, out [i.caz out])
      ::  if the card is a dole, unpack it and process the inner task
      ::
      ?:  ?=([%dole *] q.i.caz)
        $(q.i.caz rote.q.i.caz, dol `from.q.i.caz)
      ::  cad: re-packaged i.caz
      ::
      =/  cad  ?~(dol i.caz [%pass p.i.caz %dole u.dol q.i.caz])
      =.  dol  ~
      ::  if the card is not a task-user-v1, nothing to track here
      ::
      ?.  ?=([%arvo *] q.i.caz)
        $(caz t.caz, out [cad out])
      ::
      =/  $@(~ [add=$@(? resource-deet) res=_+:*arvo-resource])
        ((card-resource-of:track v1) i.caz)
      ?~  -  $(caz t.caz, out [cad out])
      ?:  |(?=(^ add) add)
        ::  drop cards that would create duplicate resources
        ::
        ?:  (~(has in resources.yoke) p.i.caz res)
          %.  $(caz t.caz)
          %-  slog
          :~  leaf+"gall: {<agent-name>}: duplicate resource creation:"
              leaf+"      {<p.i.caz>}"
              leaf+"      {<res>}"
          ==
        %_  $
          caz                  t.caz
          out                  [cad out]
          resources.yoke       (~(put in resources.yoke) p.i.caz res)
          resource-deets.yoke  ?@  add  resource-deets.yoke
                               (~(put by resource-deets.yoke) [p.i.caz res] add)
        ==
      ::  drop cards that would delete a non-existent resource
      ::
      ?.  (~(has in resources.yoke) p.i.caz res)
        %.  $(caz t.caz)
        %-  slog
        :~  leaf+"gall: {<agent-name>}: non-existent resource deletion:"
            leaf+"      {<p.i.caz>}"
            leaf+"      {<res>}"
        ==
      %_  $
        caz                  t.caz
        out                  [cad out]
        resources.yoke       (~(del in resources.yoke) p.i.caz res)
        resource-deets.yoke  (~(del by resource-deets.yoke) p.i.caz res)
      ==
    ::  +ap-handle-resource-gift: update tracked resource based on gift
    ::
    ++  ap-handle-resource-gift
      ::REVIEW  updating tracked _kernel_ resource based on _userspace_ gift
      |=  [=wire gift=gift-user-v1]
      ^+  yoke
      =/  [res=(set arvo-resource) dets=(map arvo-resource resource-deet)]
        (apply-gift:track wire gift resources.yoke resource-deets.yoke)
      %_  yoke
        resources       res
        resource-deets  dets
      ==
    ::  +ap-handle-sky: apply effects to the agent's scry namespace
    ::
    ++  ap-handle-sky
      =|  fex=(list carp)
      |=  caz=(list card-in)
      ^+  [fex ap-core]
      ?~  caz  [(flop fex) ap-core]
      ?-  i.caz
        ::  state changes _and_ +ap-pass of the corresponding tasks
        [%pass * %arvo %ames %keen *]  $(caz t.caz, ap-core (ap-keen p.i.caz +>+.q.i.caz))
        [%pass * %arvo %ames %yawn *]  $(caz t.caz, ap-core (ap-yawn p.i.caz +>+.q.i.caz))
        :: [%pass * ?(%agent %arvo %pyre) *]  $(caz t.caz, fex [i.caz fex])
        [%pass * ?(%agent %arvo) *]  $(caz t.caz, fex [i.caz fex])
      ::
        ::  unwrap %dole for namespace management
          [%pass * %dole *]
        ^+  [fex ap-core]
        ?:  ?=([%arvo %ames ?(%grow %tomb %cull %tend %germ %snip %keen %yawn) *] rote.q.i.caz)
          $(caz [i.caz(q rote.q.i.caz) t.caz])
        $(caz t.caz, fex [i.caz fex])
      ::
        [%give *]  $(caz t.caz, fex [i.caz fex])
        [%slip *]  !!
      ==
    ::  +ap-handle-kicks: handle cancels of bitt.watches
    ::
    ++  ap-handle-kicks
      ~/  %ap-handle-kicks
      |=  moves=(list move)
      ^-  bitt
      =/  quits=(list duct)
        %+  murn  moves
        |=  =move
        ^-  (unit duct)
        ?.  ?=([* %give %unto %kick *] move)
          ~
        `duct.move
      ::
      =/  quit-map=bitt
        (malt (turn quits |=(=duct [duct *[ship path]])))
      (~(dif by bitt.yoke) quit-map)
    ::  +ap-handle-peers-tracking: update resource tracking .boat for subs
    ::
    ::  VERY IMPORTANT that you call +ap-handle-peers-transform with
    ::  the same cards after having called this (so that wires get
    ::  transformed, and nonces incremented)
    ::
    ++  ap-handle-peers-tracking
      |=  cards=(list card:agent:gall:v1)
      ^+  [cards boat.yoke]
      =-  [(flop out) boat]
      %+  roll  cards
      =|  dol=(unit desk)
      |=  [card=card:agent:gall:v1 out=(list card:agent:gall:v1) boat=_boat.yoke]
      ^+  [out boat]
      ?.  ?=([%pass *] card)  [[card out] boat]
      ?:  ?=([%dole *] q.card)
        $(card card(q rote.q.card), dol `from.q.card)
      =/  cad  ?~(dol card [%pass p.card %dole u.dol q.card])
      ?+  q.card  [[cad out] boat]
          [%agent * %leave *]
        :-  [cad out]
        =/  =wire  p.card
        =/  =dock  [ship name]:q.card
        ?:  (~(has by boat) wire dock)
          (~(del by boat) [wire dock])
        %.  boat
        %+  trace  odd.veb.bug.state
        |+['missing subscription, got leave']~
      ::
          [%agent * ?(%watch %watch-as) *]
        =/  =wire  p.card
        =/  [=dock task=task:agent:gall:v1]  [[ship name] task]:q.card
        ?:  (~(has by boat) wire dock)
          %.  [out boat]
          %-  slog
          :~  leaf+"gall: {<agent-name>}: subscribe wire not unique"
              leaf+"      {<wire>} -> {<dock>}"
          ==
        :-  [cad out]
        %+  ~(put by boat)  [wire dock]
        :-  acked=|
        path=?+(-.task !! %watch path.task, %watch-as path.task)
      ==
    ::  +ap-handle-peers-transforms: add nonces to subs' wire and .boar
    ::
    ++  ap-handle-peers-transforms
      |=  cards=(list card:agent:gall:v1)
      ^-  [(list card:agent:gall:v1) _ap-core]
      =|  new-cards=(list card:agent:gall:v1)
      |-  ^-  [(list card:agent:gall:v1) _ap-core]
      ?~  cards
        [(flop new-cards) ap-core]
      =/  card=card:agent:gall:v1
        ?.  ?=([%pass * %dole *] i.cards)  i.cards
        i.cards(q rote.q.i.cards)
      ?+  card  $(cards t.cards, new-cards [card new-cards])
          [%pass * %agent * %leave *]
        =/  =wire  p.card
        =/  =dock  [ship name]:q.card
        ?.  (~(has by boar.yoke) wire dock)
          %.  $(cards t.cards)
          %+  trace  odd.veb.bug.state
          &+"missing subscription, got %leave"
        =.  p.card     (ap-nonce-wire wire dock)
        =/  nonce=@    (~(got by boar.yoke) wire dock)
        =.  boar.yoke  (~(del by boar.yoke) [wire dock])
        ::  if nonce = 0, this was a pre-nonce subscription so later
        ::  subscriptions need to start subscribing on the next nonce
        ::
        =?  sub-nonce.yoke  =(nonce 0)  +(sub-nonce.yoke)
        $(cards t.cards, new-cards [card new-cards])
      ::
          [%pass * %agent * ?(%watch %watch-as) *]
        =/  =wire  p.card
        =/  [=dock task=task:agent:gall:v1]  [[ship name] task]:q.card
        ::TODO  should catch duplicate subs earlier
        ?<  (~(has by boar.yoke) wire dock)
        ::NOTE  0-check guards against pre-release bug
        =?  p.card  !=(0 sub-nonce.yoke)
          [(scot %ud sub-nonce.yoke) wire]
        %_    $
          cards           t.cards
          new-cards       [card new-cards]
          sub-nonce.yoke  +(sub-nonce.yoke)
          boar.yoke       (~(put by boar.yoke) [wire dock] sub-nonce.yoke)
        ==
      ==
    --
  --
::  +call: request
::
++  call
  ~%  %gall-call  +>   ~
  |=  [=duct dud=(unit goof) hic=(hobo task)]
  ^-  [(list move) _gall-payload]
  ~>  %spin.['call/gall']
  ?^  dud
    ~|(%gall-call-dud (mean tang.u.dud))
  ::
  ~|  [%gall-call-failed duct hic]
  =/  =task  ((harden task) hic)
  =/  prov=path
    ?:  ?=(?(%deal %deal-v1) -.task)
      ?.(=(p.p.task our) *path r.p.task)
    ?.  ?&  ?=([^ *] duct)
            ?=  $?  %ames  %behn  %clay
                    %dill  %eyre  %gall
                    %iris  %jael  %khan
                ==
            i.i.duct
        ==
      *path
    /[i.i.duct]
  ::
  =/  mo-core  (mo-abed:mo duct)
  ?-    -.task
      %clog
    =+  ;;([dap=@tas =^duct] id.task)
    mo-abet:(mo-handle-sys-clog:mo-core duct dap)
      ::
      ?(%deal %deal-v1)
    =/  [=sack =term]  [p q]:task
    ?:  &(?=([%deal * * %poke-as *] task) =(q.sack our))
      =<  mo-abet
      (mo-handle-local-cast:mo-core prov p.sack term [mark cage]:r.task)
    =/  deal=deal-v1  ?:(?=(%deal-v1 -.task) r.task (deal-down r.task))
    ?.  =(q.sack our)
      ?>  =(p.sack our)
      mo-abet:(mo-send-foreign-request:mo-core q.sack term deal)
    mo-abet:(mo-handle-local:mo-core prov p.sack term deal)
  ::
  ::
      %init  [~ gall-payload(system-duct.state duct)]
      %plea
    =/  =ship  ship.task
    =/  =path  path.plea.task
    =/  =noun  payload.plea.task
    ::
    ?:  ?=([%gf *] path)
      ?>  ?=(flub-request noun)
      mo-abet:(mo-handle-flub-plea:mo-core ship)
    ?:  ?=([%gk @ ~] path)
      =/  agent-name  i.t.path
      ::  XX check mo-do-flub?
      ::
      =+  ;;(=fine-request noun)
      =<  mo-abet
      (mo-handle-key-request:mo-core ship agent-name path.fine-request)
    ?.  ?|  ?=([%gp @ ~] path)
            ?=([%ge @ ~] path)
        ==
      !!
    =/  agent-name  ?>(?=([@ @ ~] path) i.t.path)  :: XX find-fork
    ::
    =+  ;;(=ames-request-all noun)
    ?>  ?=(%0 -.ames-request-all)
    ::
    =/  yok=(unit yoke)  (~(get by yokes.state) agent-name)
    =<  mo-abet
    ?:  ?|  ?=(~ yok)
            ?=(%nuke -.u.yok)
            ?=(%.n -.agent.u.yok)
        ==
      %-  %^  trace:mo-core  &(?=([%gp @ ~] path) odd.veb.bug.state)  agent-name
          &+"on {<ship>} flubbing in-progress flow"
      (mo-do-flub:mo-core ship agent-name)
    ?:  ?=([%gp @ ~] path)
      %-  %^  trace:mo-core  odd.veb.bug.state  agent-name
          &+"on {<ship>} weird in-progress flow; running agent; skip %flub"
      mo-core
    (mo-handle-ames-request:mo-core ship agent-name +.ames-request-all)
  ::
      %sear  mo-abet:(mo-filter-queue:mo-core ship.task)
      %jolt  mo-abet:(mo-jolt:mo-core dude.task our desk.task)
      %idle  mo-abet:(mo-idle:mo-core prov dude.task)
      %load  mo-abet:(mo-load:mo-core prov +.task)
      %nuke  mo-abet:(mo-nuke:mo-core prov dude.task)
      %name  mo-abet:(mo-name:mo-core prov +.task)
      %doff  mo-abet:(mo-doff:mo-core prov +.task)
      %rake  mo-abet:(mo-rake:mo-core prov +.task)
      %lave  mo-abet:(mo-lave:mo-core prov +.task)
      %halt  mo-abet:(mo-halt:mo-core prov +.task)
      %spew  mo-abet:(mo-spew:mo-core veb.task)
      %sift  mo-abet:(mo-sift:mo-core dudes.task)
      %trim  [~ gall-payload]
      %vega  [~ gall-payload]
  ==
::  +load: recreate vane; note, only valid if called from pupa
::
++  load
  |^  |=  old=$^([[%check type=type:h136] spore-any] spore-any)
      ~>  %spin.['load/gall']
      ?^  -.old
        =/  t  -:!>(*agent:gall:v1)
        ~|  %gall-api-change-protection
        =/  o=type  (next-type:h136 type.old)
        ?>  (~(nest ut t) & o)
        ?>  (~(nest ut o) & t)
        $(old +.old)
      =?  old  ?=(%7 -.old)   (spore-7-to-8 +.old)
      =?  old  ?=(%8 -.old)   (spore-8-to-9 +.old)
      =?  old  ?=(%9 -.old)   (spore-9-to-10 +.old)
      =?  old  ?=(%10 -.old)  (spore-10-to-11 +.old)
      =?  old  ?=(%11 -.old)  (spore-11-to-12 +.old)
      =?  old  ?=(%12 -.old)  (spore-12-to-13 +.old)
      =?  old  ?=(%13 -.old)  (spore-13-to-14 +.old)
      =?  old  ?=(%14 -.old)  (spore-14-to-15 +.old)
      =?  old  ?=(%15 -.old)  (spore-15-to-16 +.old)
      =?  old  ?=(%16 -.old)  (spore-16-to-17 +.old)
      =?  old  ?=(%17 -.old)  (spore-17-to-18 +.old)
      =?  old  ?=(%18 -.old)  (spore-18-to-19 +.old)
      =?  old  ?=(%19 -.old)  (spore-19-to-20 +.old)
      =?  old  ?=(%20 -.old)  (spore-20-to-21 +.old)
      ?>  ?=(%21 -.old)
      gall-payload(state old)
  ::
  +$  spore-any
    $~  [%21 *spore]
    $%  [%21 spore]
        [%7 spore-7]
        [%8 spore-8]
        [%9 spore-9]
        [%10 spore-10]
        [%11 spore-11]
        [%12 spore-12]
        [%13 spore-13]
        [%14 spore-14]
        [%15 spore-15]
        [%16 spore-16]
        [%17 spore-17]
        [%18 spore-18]
        [%19 spore-19]
        [%20 spore-20]
    ==
  ::
  +$  spore-20
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-20)
        blocked=(map term (qeu blocked-move))
        =bug
        leaves=(unit [=duct =wire date=@da])
        flub-ducts=(map ship duct)
        flubs=(jug ship app=term)
        halts=(jug app=term [ship duct])
    ==
  ::
  +$  spore-19  spore-18
  ::
  +$  spore-18
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-16)
        blocked=(map term (qeu blocked-move-18))
        =bug
        leaves=(unit [=duct =wire date=@da])
        flub-ducts=(map ship duct)
        flubs=(jug ship app=term)
        halts=(jug app=term [ship duct])
    ==
  +$  blocked-move-18  [=duct =routes move=(each deal-18 unto-18)]
  +$  deal-18
    $%  [%raw-poke =mark =noun]
        [%watch =path]
        [%watch-as =mark =path]
        [%leave ~]
        [%poke cage=cage-18]
        [%poke-as =mark cage=cage-18]
    ==
  +$  unto-18
    $%  [%raw-fact =mark =noun]
        [%poke-ack p=(unit tang)]
        [%watch-ack p=(unit tang)]
        [%fact cage=cage-18]
        [%kick ~]
    ==
  +$  cage-18  cage:a235
  +$  vase-18  vase:h136
  ::

  +$  spore-17  spore-16
  +$  spore-16
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-16)
        blocked=(map term (qeu blocked-move-18))
        =bug
        leaves=(unit [=duct =wire date=@da])
    ==
  +$  spore-15
    $+  spore-15
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-15)
        blocked=(map term (qeu blocked-move-18))
        =bug
        leaves=(unit [=duct =wire date=@da])
    ==
  +$  spore-14
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-15)
        blocked=(map term (qeu blocked-move-18))
        =bug
    ==
  ::
  +$  spore-13
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-15)
        blocked=(map term (qeu blocked-move-13))
        =bug
    ==
  ::
  +$  blocked-move-13  [=duct routes=routes-13 move=(each deal-18 unto-18)]
  +$  routes-13
    $:  disclosing=(unit (set ship))
        attributing=ship
    ==
  +$  spore-12
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-12)
        blocked=(map term (qeu blocked-move-13))
        =bug
    ==
  +$  egg-12
    $%  [%nuke sky=(map spur @ud)]
        $:  %live
            control-duct=duct
            run-nonce=@t
            sub-nonce=@
            =stats
            =bitt
            =boat
            =boar
            code=~
            old-state=[%| vase-18]
            =beak
            marks=(map duct mark)
            sky=(map spur plot)
    ==  ==
  +$  spore-11
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-11)
        blocked=(map term (qeu blocked-move-13))
        =bug
    ==
  +$  egg-11
    $:  control-duct=duct
        run-nonce=@t
        sub-nonce=@
        =stats
        =bitt
        =boat
        =boar
        code=~
        old-state=[%| vase-18]
        =beak
        marks=(map duct mark)
    ==
  +$  spore-10
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request))
        contacts=(set ship)
        eggs=(map term egg-10)
        blocked=(map term (qeu blocked-move-13))
        =bug
    ==
  +$  egg-10
    $:  control-duct=duct
        run-nonce=@t
        sub-nonce=@
        live=?
        =stats
        =bitt
        =boat
        =boar
        old-state=(each vase-18 vase-18)
        =beak
        marks=(map duct mark)
    ==
  +$  spore-9
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request-9))
        contacts=(set ship)
        eggs=(map term egg-10)
        blocked=(map term (qeu blocked-move-13))
        =bug
    ==
  ::
  +$  remote-request-9  ?(remote-request %cork)
  ::
  +$  spore-8
    $:  system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request-9))
        contacts=(set ship)
        eggs=(map term egg-8)
        blocked=(map term (qeu blocked-move-13))
    ==
  +$  egg-8
    $:  control-duct=duct
        run-nonce=@t
        live=?
        =stats
        watches=watches-8
        old-state=(each vase-18 vase-18)
        =beak
        marks=(map duct mark)
    ==
  +$  watches-8  [inbound=bitt outbound=boat-8]
  +$  boat-8  (map [wire ship term] [acked=? =path])
  +$  spore-7
    $:  wipe-eyre-subs=_|  ::NOTE  band-aid for #3196
        system-duct=duct
        outstanding=(map [wire duct] (qeu remote-request-9))
        contacts=(set ship)
        eggs=(map term egg-8)
        blocked=(map term (qeu blocked-move-13))
    ==
  ::
  ++  spore-7-to-8
    |=  old=spore-7
    ^-  spore-any
    :-  %8
    ^-  spore-8
    =.  eggs.old
      %-  ~(urn by eggs.old)
      |=  [a=term e=egg-8]
      ::  kiln will kick off appropriate app revival
      ::
      e(old-state [%| p.old-state.e])
    +.old
  ::
  ++  spore-8-to-9
    |=  old=spore-8
    :-  %9
    ^-  spore-9
    =-  old(eggs -, blocked [blocked.old *bug])
    %-  ~(run by eggs.old)
    |=  =egg-8
    ^-  egg-10
    =/  [=bitt =boat =boar]  (watches-8-to-9 watches.egg-8)
    :*  control-duct.egg-8
        run-nonce.egg-8
        sub-nonce=1
        live.egg-8
        stats.egg-8
        bitt  boat  boar
        [old-state beak marks]:egg-8
    ==
  ::
  ++  watches-8-to-9
    |=  watches-8
    ^-  [bitt boat boar]
    [inbound outbound (~(run by outbound) |=([acked=? =path] nonce=0))]
  ::
  ::  remove %cork
  ::
  ++  spore-9-to-10
    |=  old=spore-9
    :-  %10
    ^-  spore-10
    =-  old(outstanding -)
    %-  ~(run by outstanding.old)
    |=  q=(qeu remote-request-9)
    %-  ~(gas to *(qeu remote-request))
    %+  murn  ~(tap to q)
    |=(r=remote-request-9 ?:(?=(%cork r) ~ `r))
  ::
  ::  removed live
  ::  changed old-state from (each vase vase) to [%| vase]
  ::  added code
  ::
  ++  spore-10-to-11
    |=  old=spore-10
    :-  %11
    ^-  spore-11
    %=    old
        eggs
      %-  ~(urn by eggs.old)
      |=  [a=term e=egg-10]
      ^-  egg-11
      e(|3 |4.e(|4 `|8.e(old-state [%| p.old-state.e])))
    ==
  ::
  ::  added sky
  ::
  ++  spore-11-to-12
    |=  old=spore-11
    :-  %12
    ^-  spore-12
    %=    old
        eggs
      %-  ~(urn by eggs.old)
      |=  [a=term e=egg-11]
      ^-  egg-12
      live/e(marks [marks.e sky:*$>(%live egg-12)])
    ==
  ::
  ::  added ken
  ::
  ++  spore-12-to-13
    |=  old=spore-12
    :-  %13
    ^-  spore-13
    %=    old
        eggs
      %-  ~(urn by eggs.old)
      |=  [a=term e=egg-12]
      ^-  egg-15
      ?:  ?=(%nuke -.e)  e
      ::!!
      e(sky [sky.e ken:*$>(%live egg-15)])
    ==
  ::
  ++  spore-13-to-14
    |=  old=spore-13
    :-  %14
    ^-  spore-14
    %=    old
        blocked
      ^-  (map term (qeu blocked-move-18))
      %-  ~(run by blocked.old)
      |=  q=(qeu blocked-move-13)
      %-  ~(gas to *(qeu blocked-move-18))
      %+  turn  ~(tap to q)
      |=  blocked=blocked-move-13
      ^-  blocked-move-18
      %=  blocked
        attributing.routes  [ship=attributing.routes.blocked path=/]
      ==
    ==
  ::  added nacked-leaves timer
  ::
  ++  spore-14-to-15
    |=  old=spore-14
    :-  %15
    ^-  spore-15
    old(bug [bug.old ~])
  ::  convert to versioned sky
  ::
  ++  spore-15-to-16
    |=  old=spore-15
    :-  %16
    ^-  spore-16
    old(eggs (~(run by eggs.old) egg-15-to-16:egg-aid))
  ::  drop unto blocked moves
  ::
  ++  spore-16-to-17
    |=  old=spore-16
    :-  %17
    ^-  spore-17
    %=    old
        blocked
      %-  ~(urn by blocked.old)
      |=  [=term q=(qeu blocked-move-18)]
      ^+  q
      %-  ~(rep by q)
      |=  [b=blocked-move-18 r=(qeu blocked-move-18)]
      ?:  ?=(%| -.move.b)
        r
      ::  /gall-use-wire will be dropped in mo-clear-queu
      ::
      (~(put to r) b(duct [/gall-use-wire duct.b]))
    ==
  ::  +spore-17-to-18: add flubbed/halted agents
  ::
  ++  spore-17-to-18
    |=  old=spore-17
    :-  %18
    ^-  spore-18
    %=    old
        leaves
      [leaves.old flub-ducts=~ flubs=~ halts=~]
    ==
  ::
  ::  +spore-18-to-19: drop /gall-use-wire from blocked moves
  ::
  ++  spore-18-to-19
    |=  old=spore-18
    :-  %19
    ^-  spore-19
    %_    old
        blocked
      %-  ~(run by blocked.old)
      |=  q=(qeu blocked-move-18)
      ^+  q
      %-  ~(run to `(qeu blocked-move-18)`q)
      |=  blocked-move=blocked-move-18
      =?  duct.blocked-move  ?=([[%gall-use-wire *] *] duct.blocked-move)
        t.duct.blocked-move
      blocked-move
    ==
  ::
  ::  +spore-19-to-20: the state of 409's gall, whose agents and queued
  ::  moves are in version 1's vases
  ::
  ++  spore-19-to-20
    |=  old=spore-19
    :-  %20
    ^-  spore-20
    %=  old
      eggs  (~(run by eggs.old) egg-16-to-20:egg-aid)
    ::
        blocked
      %-  ~(run by blocked.old)
      |=  q=(qeu blocked-move-18)
      ^-  (qeu blocked-move)
      %-  ~(gas to *(qeu blocked-move))
      %+  turn  ~(tap to q)
      |=  b=blocked-move-18
      ^-  blocked-move
      [duct.b routes.b move.b]
    ==
  ::  +spore-20-to-21: gall 2026 (resource tracking & userperms)
  ::
  ++  spore-20-to-21
    |=  old=spore-20
    :-  %21
    ^-  spore
    %=  old
      eggs   (~(run by eggs.old) egg-20-to-21:egg-aid)
      halts  [halts.old perms=~]
    ==
  --
::  +scry: standard scry
::
++  scry
  ~/  %gall-scry
  ^-  roon
  |=  [lyc=gang pov=path care=term bem=beam]
  ^-  (unit (unit cage))
  ~>  %spin.['scry/gall']
  =*  ship  p.bem
  =*  dap  q.bem
  =/  =coin  $/r.bem
  =*  path  s.bem
  ::
  ?:  ?&  ?=(%da -.r.bem)
          (gth p.r.bem now)
      ==
    ~
  ::
  ?.  ?=([%$ *] path)  ::  [%$ *] is for the vane, all else is for the agent
    ?.  ?&  =(our ship)
            =([%$ %da now] coin)
            =([~ ~] lyc)
        ==                           ~
    ?.  (~(has by yokes.state) dap)  [~ ~]
    ?.  ?=(^ path)                   ~
    =/  =routes  [~ ship pov]
    (mo-peek:mo & dap routes care path)
  ::
  =>  .(path t.path)
  ::
  ?:  ?&  =(%u care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    =;  hav=?
      [~ ~ noun+!>(hav)]
    =/  yok=(unit yoke)  (~(get by yokes.state) dap)
    &(?=([~ %live *] yok) -.agent.u.yok)
  ::
  ?:  ?&  =(%b care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    [~ ~ noun+!>(blocked.state)]
  ::
  ?:  ?&  =(%d care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    =/  yok=(unit yoke)  (~(get by yokes.state) dap)
    ?.  ?=([~ %live *] yok)
      [~ ~]
    [~ ~ desk+!>(q.beak.u.yok)]
  ::
  ?:  ?&  =(%e care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    :+  ~  ~
    :-  %apps  !>  ^-  (set [=dude live=?])
    =*  syd=desk  dap
    %+  roll  ~(tap by yokes.state)
    |=  [[=dude =yoke] acc=(set [=dude live=?])]
    ?.  ?&  ?=(%live -.yoke)
            =(syd q.beak.yoke)
        ==
      acc
    (~(put in acc) [dude -.agent.yoke])
  ::
  ?:  ?&  =(%f care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    :+  ~  ~
    :-  %nonces  !>  ^-  (map dude @)
    %-  malt  %+  murn  ~(tap by yokes.state)
    |=  [=dude =yoke]
    ?:  ?=(%nuke -.yoke)  ~  `[dude sub-nonce.yoke]
  ::
  ?:  ?&  =(%g care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    ::  XX support per ship
    ``flubs+!>(flubs.state)
  ::
  ?:  ?&  =(%h care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    ``halts+!>(halts.state)
  ::
  ?:  ?&  =(%i care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    ::  XX support per ship
    ``flub-ducts+!>(flub-ducts.state)
  ::
  ?:  ?&  =(%n care)
          ?=([@ @ ^] path)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    =/  yok  (~(get by yokes.state) dap)
    ?.  ?=([~ %live *] yok)
      [~ ~]
    =/  [=^ship =term =wire]
      [(slav %p i.path) i.t.path t.t.path]
    ?~  nonce=(~(get by boar.u.yok) [wire ship term])
      [~ ~]
    [~ ~ atom+!>(u.nonce)]
  ::
  ?:  ?&  =(%v care)
          =([%$ %da now] coin)
          =(our ship)
          =([~ ~] lyc)
      ==
    =/  yok  (~(get by yokes.state) dap)
    ?.  ?=([~ %live *] yok)
      [~ ~]
    =/  =egg
      %=    u.yok
          code   ~
          agent
        :-  %|
        ?:  ?=(%| -.agent.u.yok)
          p.agent.u.yok
        [clean=| (save-agent p.agent.u.yok)]
      ==
    ``noun+!>(`egg-any`[%21 egg])
  ::
  ?:  ?&  =(%w care)
          =([%$ %da now] coin)
          =(our ship)
          ?=([%'1' *] path)
      ==
    =>  .(path t.path)
    =/  yok  (~(get by yokes.state) q.bem)
    ?.  ?=([~ %live *] yok)             [~ ~]
    ?~  ski=(~(get of-farm sky.u.yok) path)  [~ ~]
    ?~  las=(ram:on-path fan.u.ski)     [~ ~]
    ?.  (mo-authorized:mo lyc sky.u.yok q.bem path)
      ~
    ``case/!>(ud/key.u.las)
  ::
  =?  path  =(/whey path)  /1/whey
  ?:  &(?=(%x care) ?=([%'1' *] path))
    =>  .(path t.path)
    ?.  =(p.bem our)  ~
    ::
    ?:  ?=(%$ q.bem)  :: app %$ reserved
      ?+    path  ~
          [%whey ~]
        ?.  ?=([~ ~] lyc)  ~
        =/  blocked
          =/  queued  (~(run by blocked.state) |=((qeu blocked-move) [%.y +<]))
          (sort ~(tap by queued) aor)
        ::
        =/  running
          %+  turn  (sort ~(tap by yokes.state) aor)
          |=  [dap=term =yoke]
          ^-  mass
          =/  met=(list mass)
            =/  dat  (mo-peek:mo | dap [~ ship pov] %x /whey/mass)
            ?:  ?=(?(~ [~ ~]) dat)  ~
            (fall ((soft (list mass)) q.q.u.u.dat) ~)
          ?~  met
            dap^&+yoke
          dap^|+(welp met dot+&+yoke ~)
        ::
        =/  maz=(list mass)
          :~  [%foreign %.y contacts.state]
              [%blocked %.n blocked]
              [%active %.n running]
          ==
        ``mass+!>(maz)
      ==
    ::
    ?~  yok=(~(get by yokes.state) q.bem)  ~
    ?:  ?=(%nuke -.u.yok)  ~
    ?~  ski=(~(get of-farm sky.u.yok) path)
      ~
    ?.  (mo-authorized:mo lyc sky.u.yok q.bem path)
      ~
    =/  res=(unit (each page @uvI))
      ?+    -.r.bem  ~
          %ud  (bind (get:on-path fan.u.ski p.r.bem) tail)
          %da
        %-  head
        %^    (dip:on-path (unit (each page @uvI)))
            fan.u.ski
          ~
        |=  [res=(unit (each page @uvI)) @ud =@da val=(each page @uvI)]
        ^-  [new=(unit [@da _val]) stop=? res=(unit _val)]
        :-  `[da val]
        ?:((lte da p.r.bem) |/`val &/res)
      ==
    ?.  ?=([~ %& *] res)  ~
    ``p.u.res(q !>(q.p.u.res))
  ::
  ?:  ?&  =(%t care)
          =([%$ %da now] coin)
          =(our ship)
          ?=([%'1' *] path)
      ==
    =>  .(path t.path)
    =/  yok  (~(get by yokes.state) q.bem)
    ?.  ?=([~ %live *] yok)  ~
    =/  keys=(list coop)  (~(key-coops of-farm sky.u.yok) path)
    =/  authorized=?
      ?:  =([~ ~] lyc)  %.y
      |-
      ?~  keys  %.y
      ?<  ?=(~ lyc)
      ?.  (mo-authorized-coop:mo u.lyc sky.u.yok q.bem path i.keys)
        %.n
      $(keys t.keys)
    ?.  authorized  ~
    :^  ~  ~  %file-list  !>  ^-  (list ^path)
    %+  skim  (turn ~(tap-plot of-farm sky.u.yok) head)
    |=  =spur
    ?&  =(path (scag (lent path) spur))
        !=(path spur)
    ==
  ::
  ?:  ?&  =(%y care)
          =(~ path)
          =([%$ %da now] coin)
          =(our ship)
      ==
    :+  ~  ~
    :-  %yokes  !>  ^+  yokes.state
    %-  ~(rep by yokes.state)
    |=  [[=dude =yoke] acc=_yokes.state]
    ?:(?=(%live -.yoke) acc (~(del by acc) dude))
  ::
  ?:  ?&  =(%z care)
          =(our ship)
          ?=([%'1' *] path)
      ==
    =>  .(path t.path)
    =/  yok  (~(get by yokes.state) q.bem)
    ?.  ?=([~ %live *] yok)             ~
    ?~  ski=(~(get of-farm sky.u.yok) path)  ~
    ?.  (mo-authorized:mo lyc sky.u.yok q.bem path)
      ~
    =/  res=(unit (pair @da (each noun @uvI)))
      ?+  -.r.bem  ~
        %ud  (get:on-path fan.u.ski p.r.bem)
        %da  ?.(=(p.r.bem now) ~ (bind (ram:on-path fan.u.ski) tail))
      ==
    ?+  res  ~
      [~ @ %| *]  ``noun/!>(p.q.u.res)
      [~ @ %& *]  ``noun/!>(`@uvI`(shax (jam p.q.u.res)))
    ==
  ~
::  +stay: save without cache; temporarily suspend agents w/o resource cleanup
::
++  stay
  ^-  [[%check type:h136] spore-21]
  :-  [%check (prev-type:h135 -:!>(*agent:gall:v1))]
  =;  eggs=(map term egg)
    state(yokes eggs)
  %-  ~(run by yokes.state)
  |=  =yoke
  ^-  egg
  ?:  ?=(%nuke -.yoke)  yoke
  %=    yoke
      code   ~
      agent
    :-  %|
    ?:  ?=(%| -.agent.yoke)
      p.agent.yoke
    [clean=| (save-agent p.agent.yoke)]
  ==
::  +take: response
::
++  take
  ~/  %gall-take
  |=  [=wire =duct dud=(unit goof) syn=sign-arvo]
  ^-  [(list move) _gall-payload]
  ~>  %spin.['take/gall']
  ?^  dud
    ~&(%gall-take-dud ((slog tang.u.dud) [~ gall-payload]))
  ?:  =(/clear-huck wire)
    =/  =gift  ?>(?=([%behn %heck %gall *] syn) +>+.syn)
    [[duct %give gift]~ gall-payload]
  =/  mo-core  (mo-abed:mo duct)
  ?:  ?=([%key *] wire)
    ~|  [%gall-take-key-failed wire]
    mo-abet:(mo-handle-key:mo-core t.wire syn)
  ::
  ?:  ?=([%nacked-leaves ~] wire)
    =;  core=_mo-core:mo
      ::  next time a %leave gets nacked, the state and timer will be set again.
      ::
      mo-abet:core(leaves.state ~)
    %-  ~(rep by outstanding.state)
    |=  [[[=^wire =^duct] stand=(qeu remote-request)] core=_mo-core:mo]
    ?:  =(~ stand)  core
    =^  rr  stand  ~(get to stand)
    ::  sanity check in the outstanding queue:
    ::  if there's a %leave that was nacked, there should be a %missing request
    ::  otherwise %leave is the only request in the queue, and we haven't heard
    ::  anc %ack or a %nack, so %ames is still trying to send it.
    ::
    ~?  >>>  ?&  ?=(%leave rr)
                 !=(~ stand)
                 =^(rr stand ~(get to stand) !=(%missing rr))
              ==
      "extraneous request outstanding [{<wire>} {<duct>} {<stand>} {<rr>}]"
    =?  core  ?&  ?=(%leave rr)
                  !=(~ stand)
                  =^(rr stand ~(get to stand) &(=(%missing rr) =(~ stand)))
              ==
      =+  core=(mo-handle-nacked-leaves:(mo-abed:core duct) wire)
      ::  make sure that only the %leave remains in the queue
      ::
      %-  %:  trace  odd.veb.bug.state  *dude  ~
            &+"resending %nacked %leave {<(spud wire)>}"
          ==
      %_    core
          outstanding.state
        %+  ~(put by outstanding.state)  [wire duct]
        (~(put to *(qeu remote-request)) %leave)
      ==
    core
  ::
  ~|  [%gall-take-failed wire]
  ?>  ?=([?(%sys %use) *] wire)
  =<  mo-abet
  %.  [t.wire ?:(?=([%behn %heck *] syn) syn.syn syn)]
  ?-  i.wire
    %sys  mo-handle-sys:mo-core
    %use  mo-handle-use:mo-core
  ==
--
