/+  *test
/=  eyre-raw  /sys/vane/eyre
::
::NOTE  some points about the testing style/structure here
::
::  the tests are written in monadic continuation-passing style with the help
::  of the ;< rune. this tests file is the first place to use that pattern for
::  tests, and it has grown/evolved organically since then. please forgive the
::  rough edges.
::
::  in addition to tracking the time and full state of the eyre core, we also
::  track the active cookie strings per desk (sesh.state).
::  +call and +take put their resulting moves through +read-moves in order
::  to figure out if/how to update the sesh. we try to roughly mimick
::  the browser behavior, where a cookie either gets set, or is made to expire.
:: (we don't pro-actively expire the sesh value based on +wait calls.)
::
::  both simulated requests, and tests for responses are augmented based on the
::  sesh. if we have it, we'll inject it as a 'cookie' header into simulated
::  requests, and expect it to be re-set in a 'set-cookie' header for the
::  responses that we test. (if you manually provide 'cookie' or 'set-cookie'
::  headers, the utilities will respect those instead.)
::  (for response testers, this architecture unfortunately means we need to
::  construct them inside ;< blocks, because we need to grab the sesh value
::  from the continuation. less ergonomic than desired, to be improved...)
::
::  note that we only ever track one active cookie per subdomain at a time, because we assume
::  the tests only ever interact with the one eyre as its one client. for
::  complicated multi-party tests, you would have to manually juggle the
::  cookies, or further complicate the mechanism here.
::
::  when invoking +make-ex- arms, we do so _before_ running the call that will
::  produce the moves you want to test. otherwise, the +make-ex- arm may
::  construct the test based on the information it learned from the moves
::  emitted by the call, leading to always-passing tests.
::
::  because we have a fair amount of things about test details that change only
::  very rarely, we use the "optional args in the gate context" pattern in a
::  number of places. (see, for example, +ex-start-response.)
::  unfortunately, for indirect calls/constructors, this means we have to take
::  care to thread even the optional args all the way through.
::
!:
=/  eyre-gate  (eyre-raw ~nul)
=/  eyre-id  '~.eyre_0v4.elsnk.20412.0h04v.50lom.5lq0o'
=/  verify-headers  |  ::  response headers not verified by default
=/  secure  &          ::  request sent as https by default
=/  req-id  0
=/  perms=bond:ward:clay  [~ ~ ~ ~]
::
::  mare: a monad for testing eyre
::
|%
::
++  form-raw
  |$  [a]
  $-(state (output-raw a))
::
++  state
  $:  gate=_eyre-gate
      now=@da
      guest=(each ?(%tmp %guest) ~)  ::  false if we intentionally authed on root as a real ship
      sesh=(map (unit desk) @t)  ::  desk and its last-heard cookie string, as 'urbauth-~xxx=0vyyy'
      desks=(map dude:gall desk)
      dek=(unit desk)            ::  current subdomain
  ==
::
++  output-raw
  |$  [a]
  (each [out=a =state] tang)
::
++  mare
  |*  a=mold
  |%
  ++  ouptut  (output-raw a)
  ++  form  (form-raw a)
  ++  easy
    |=  g=$-(state a)
    ^-  form
    |=  =state
    [%& (g state) state]
  ++  pure
    |=  arg=a
    ^-  form
    |=  =state
    [%& arg state]
  ::
  ++  bind
    |*  b=mold
    |=  [m-b=(form-raw b) fun=$-(b form)]
    ^-  form
    |=  =state
    =/  b-res=(output-raw b)  (m-b state)
    ?-  -.b-res
      %&  ((fun out.p.b-res) state.p.b-res)
      %|  [%| p.b-res]
    ==
  --
::
::  mario: helpers for mare
::
++  move  move:eyre-gate
::  advance time
::
++  wait
  |=  =@dr
  =/  m  (mare ,~)
  ^-  form:m
  |=  =state
  [%& ~ state(now (add now.state dr))]
::
++  get-now
  =/  m  (mare ,@da)
  ^-  form:m
  |=  =state
  [%& now.state state]
::  raise failure
::
++  fail
  |=  =tang
  |=  =state
  [%| tang]
::  fail if tang is non-null
::
++  try
  |=  =tang
  =/  m  (mare ,~)
  ^-  form:m
  ?~  tang
    (pure:m ~)
  (fail tang)
::
::  stupid way to normalize header order while maintaining ordering for
::  headers whose field-name occurs multiple times
++  header-sort
  |=  heads=header-list:http
  %+  roll  heads
  |=  [head=[k=@t v=@t] heads=header-list:http]
  ?~  heads  [head]~
  ?:  =(k.head key.i.heads)     [i.heads $(heads t.heads)]
  ?.  (aor k.head key.i.heads)  [i.heads $(heads t.heads)]
  [head heads]
::
++  set-guest
  |=  guest=(each ?(%tmp %guest) ~)
  =/  m  (mare ,~)
  ^-  form:m
  |=  =state
  [%& ~ state(guest guest)]
::
++  set-desk
  |=  [app=dude:gall =desk]
  =/  m  (mare ,~)
  ^-  form:m
  |=  =state
  [%& ~ state(desks (~(put by desks.state) app desk))]
::
::  set desk which requests (and their cookies) operate on
::
++  set-subdomain
  |=  dek=(unit desk)
  =/  m  (mare ,~)
  ^-  form:m
  |=  =state
  [%& ~ state(dek dek)]
::
++  get-desk
  |=  app=dude:gall
  %-  easy:(mare ,(unit desk))
  |=  =state
  (~(get by desks.state) app)
::
++  get-token
  %-  easy:(mare ,@t)
  |=  =state
  =/  sesh  (need (~(get by sesh.state) dek.state))
  ::  token is everything after the first '=', cookie may have '__Host-' prefix
  ::
  (rsh 3^+((need (find "=" (trip sesh)))) sesh)
::
++  get-cookie
  %-  easy:(mare ,(unit @t))
  |=  =state
  (~(get by sesh.state) dek.state)
::
++  get-session
  |=  token=@uv
  %-  easy:(mare ,(unit session:eyre))
  |=  =state
  (~(get by sessions.auth.server-state.ax.gate.state) token)
::
::
++  tmp-guest-time  '300'
++  guest-time      '604800'
++  auth-time       '2592000'
::
++  expected-cookie
  =/  next=@t  g-cook
  |=  live=?
  %-  easy:(mare ,@t)
  |=  =state
  =/  sesh  (fall (~(get by sesh.state) dek.state) next)
  =/  time
    ?.  live  '0'
    ?-  guest.state
      [%.n ~]       auth-time
      [%.y %guest]  guest-time
      [%.y %tmp]    tmp-guest-time
    ==
  =?  time  &(live ?=(~ dek.state))
    (crip (a-co:co (add (div ~d9999 ~s1) (rash time dem))))
  ::
  =?  sesh  &(secure !=('__Host-' (end 3^7 sesh)))
    (cat 3 '__Host-' sesh)
  %-  crip
  ;:  weld
    (trip sesh)
    "; Path=/; "
    ?:(secure "Secure; " "")
    "HttpOnly; SameSite=Lax; "
    "Max-Age="
    (trip time)
    "; "
  ==
::
++  read-moves
  |=  [moves=(list move) =state]
  ^+  state
  =-  state(sesh -)
  %+  roll  moves
  |=  [=move =_sesh.state]
  ?.  ?=([* %give %response %start *] move)  sesh
  =/  soot=(unit @t)
    %+  get-header:http  'set-cookie'
    headers.response-header.http-event.p.card.move
  ?~  soot  sesh
  ::
  ?^  (find "Max-Age=0;" (trip u.soot))
    (~(del by sesh) dek.state)
  ::
  ::
  ::
  =/  [pre=(unit @t) who=@p ses=@uv]
    %+  rash  u.soot
    ;~  sfix
      ;~  plug
        (punt (jest '__Host-'))
        ;~(pfix (jest 'urbauth-~') fed:ag)
        ;~(pfix (jest '=0v') viz:ag)
      ==
      ;~(plug mic (star next))
    ==
  %+  ~(put by sesh)  dek.state
  (rap 3 (fall pre '') 'urbauth-' (scot %p who) '=' (scot %uv ses) ~)
::
++  call
  |=  [=duct wrapped-task=(hobo task:eyre-gate)]
  =/  m  (mare ,(list move))
  ^-  form:m
  |=  =state
  =/  eyre-core
    %:  gate.state
        now=now.state
        eny=`@uvJ`0xdead.beef
        scry=(scry-mock desks.state)
    ==
  =^  moves  gate.state
    (call:eyre-core duct ~ wrapped-task)
  [%& moves (read-moves moves state)]
::
++  take
  |=  [=wire =duct =sign:eyre-gate]
  =/  m  (mare ,(list move))
  ^-  form:m
  |=  =state
  =/  eyre-core
    %:  gate.state
        now=now.state
        eny=`@uvJ`0xdead.beef
        scry=(scry-mock desks.state)
    ==
  =^  moves  gate.state
    (take:eyre-core wire duct ~ sign)
  [%& moves (read-moves moves state)]
::
++  call-request
  |=  [=duct =method:http url=@t =header-list:http body=(unit @t)]
  =/  m  (mare ,(list move))
  ^-  form:m
  |=  =state
  %.  state
  ::  if there is no cookie in the request, but we have one in state,
  ::  inject it.
  ::
  =?  header-list
      ?&  (~(has by sesh.state) dek.state)
          ?=(~ (get-header:http 'cookie' header-list))
      ==
    =/  sesh  (~(got by sesh.state) dek.state)
    [['cookie' sesh] header-list]
  =?  header-list  ?=(~ (get-header:http 'host' header-list))
    ?~  dek.state  [['host' 'localhost'] header-list]
    [['host' (cat 3 u.dek.state '.localhost')] header-list]
  =/  body  (bind body as-octs:mimes:html)
  =?  duct  !=(0 req-id)
            [(snoc (head duct) (scot %ud req-id)) ~]
  %+  call  duct
  [%request secure [%ipv4 .192.168.1.1] [method url header-list body]]
::
++  get
  |=  [url=@t =header-list:http]
  =/  m  (mare ,(list move))
  =?  header-list
    &(secure ?=(~ (get-header:http 'sec-fetch-site' header-list)))
    :-  'sec-fetch-site'^'same-origin'
    header-list
  ^-  form:m
  %+  call-request  ~[/http-blah]
  [%'GET' url header-list ~]
::
++  append-headers
  |=  =header-list:http
  ?.  secure  header-list
  =?  header-list
      ?=(~ (get-header:http 'sec-fetch-site' header-list))
    ['sec-fetch-site'^'same-origin' header-list]
  ?.  ?=(~ (get-header:http 'origin' header-list))  header-list
  ['origin'^'https://localhost' header-list]
::
++  post
  |=  [url=@t =header-list:http body=@t]
  =/  m  (mare ,(list move))
  ^-  form:m
  %+  call-request  ~[/http-blah]
  [%'POST' url (append-headers header-list) `body]
::
++  put
  |=  [url=@t =header-list:http body=@t]
  =/  m  (mare ,(list move))
  ^-  form:m
  %+  call-request  ~[/http-blah]
  [%'PUT' url (append-headers header-list) `body]
::  use different wire
::
++  put-2
  |=  [url=@t =header-list:http body=@t]
  =/  m  (mare ,(list move))
  ^-  form:m
  %+  call-request  ~[/http-put-request]
  [%'PUT' url (append-headers header-list) `body]
::
++  connect
  |=  [app=@t =desk pax=path overwrite=(unit [app=@t pax=path])]
  =/  m  (mare ,~)
  ^-  form:m
  ;<  mos=(list move)  bind:m  (call ~[/[app]] [%connect pax app])
  ;<  ~  bind:m  (set-desk app desk)
  ?~  overwrite
    (expect-moves mos (ex ~[/[app]] %give %bound %.y pax) ~)
  %+  expect-moves  mos
  :~  (ex ~[/[app]] %give %bound %.y pax)
      (ex ~[/[app.u.overwrite]] %give %bound %.n pax.u.overwrite)
  ==
::
++  request
  |=  [app=@t pax=path]
  =/  m  (mare ,~)
  =/  target  (crip (spud pax))
  ::  TODO: holm flow ?
  ;<  desk=(unit desk)  bind:m  (get-desk app)
  =/  headers=header-list:http
    :~  'sec-fetch-site'^'same-origin'
        ?~  desk  'host'^'localhost'
        'host'^(cat 3 u.desk '.localhost')
    ==
  ;<  mos=(list move)      bind:m  (get target headers)
  ;<  mov-1=$-(move tang)  bind:m
    %^  ex-gall-deal  /watch-response/[eyre-id]  g-name
    [app %watch /http-response/[eyre-id]]
  ;<  guest=(each ?(%guest %tmp) ~)  bind:m
    %-  easy:(mare ,(each ?(%tmp %guest) ~))
    |=(=state guest.state)
  ;<  mov-2=$-(move tang)  bind:m
    =/  response  !>([eyre-id !-.guest %.y [%ipv4 .192.168.1.1] [%'GET' target headers ~]])
    %^  ex-gall-deal  /run-app-request/[eyre-id]  g-name
    [app %poke %handle-http-request response]
  (expect-moves mos mov-1 mov-2 ~)
::
++  expect-moves
  |=  [mos=(list move) exes=(list $-(move tang))]
  =/  m  (mare ,~)
  ^-  form:m
  |=  =state
  =/  =tang
    |-  ^-  tang
    ?~  exes
      ?~  mos
        ~
      ['got more moves than expected' ~]
    ?~  mos
      ['expected more moves than got' ~]
    %+  weld
      (i.exes i.mos)
    $(exes t.exes, mos t.mos)
  ?~  tang
    [%& ~ state]
  [%| tang]
::
++  ex-set-config
  |=  =vere-config:eyre
  |=  mov=move
  ^-  tang
  (expect-eq !>([duct=~[/unix] %give %set-config vere-config]) !>(mov))
::
++  ex
  |=  mow=move
  |=  mov=move
  (expect-eq !>(mow) !>(mov))
::
++  ex-rest
  |=  [=wire =@da]
  =/  =duct
    ?:  =(0 req-id)  [/http-blah ~]
    [/http-blah/[(scot %ud req-id)] ~]
  (ex duct %pass wire %b %rest da)
::
++  ex-wait
  |=  [=wire =@da]
  =/  =duct
    ?:  =(0 req-id)  [/http-blah ~]
    [/http-blah/[(scot %ud req-id)] ~]
  (ex duct %pass wire %b %wait da)
::
++  ex-sessions
  %-  easy:(mare ,$-(move tang))
  |=  =state
  =/  ses=(map @uv [=identity:eyre expiry-time=@da])
    %-  malt
    %+  murn  ~(tap by sessions.auth.server-state.ax.gate.state)
    |=  [tok=@uv sesh=session:eyre]
    ?:  (lte expiry-time.sesh now.state)  ~
    `[tok [identity expiry-time]:sesh]
  |=  mov=move
  ^-  tang
  (expect-eq !>([duct=~[/unix] %give %sessions ses]) !>(mov))
::
++  make-ex-resp  ::  auto-fill 'set-cookie' header from observed value
  =/  =duct  [/http-blah ~]
  |=  [[status=@ud headers=header-list:http] body=(unit octs)]
  %-  easy:(mare ,$-(move tang))
  |=  =state
  =?  headers  ?=(~ (get-header:http 'set-cookie' headers))
    :-  'cache-control'^'no-store'
    =-  [['set-cookie' -] headers]
    %^  bake-cookie  guest.state
      (fall (~(get by sesh.state) dek.state) g-cook)
    dek.state
  (%*(. ex-response duct duct) [status headers] body)
::
++  ex-headers
  |=  [headers=header-list:http body=(unit octs)]
  |=  ex=header-list:http
  ::  'content-length' and 'eyre-auth-info' only checked when expected
  =?  ex  ?=(~ (get-header:http 'content-length' headers))
    (skip ex |=([k=@t *] =(k 'content-length')))
  =?  ex  ?=(~ (get-header:http 'eyre-auth-info' headers))
    (skip ex |=([k=@t *] =(k 'eyre-auth-info')))
  =/  eyre-html=?
    ?~  url=(get-header:http 'location' headers)  |
    =-   ?=([~ %'~' *] -)
      ^-  (unit (list @t))
      =,  de-purl:html
      %+  rush  u.url
      ;~  pfix
        (punt ;~(plug htts thor))
        ;~  sfix
          ;~(pose ;~(pfix fas (more fas smeg)) (easy ~))
          yque
        ==
      ==
  =?  headers  &(eyre-html ?=(^ body))
    %+  welp  headers
    :~  'content-type'^'text/html; charset=utf-8'
        'x-content-type-options'^'nosniff'
        'content-security-policy'^'frame-ancestors \'none\''
        'cache-control'^'no-store'
    ==
  =?  headers  &(secure ?=(~ (get-header:http 'eyre-no-uir' headers)))
    :-  'content-security-policy'^'upgrade-insecure-requests'
    headers
  =?  headers  ?=(^ (get-header:http 'eyre-no-uir' headers))
    (delete-header:http 'eyre-no-uir' headers)
  =.  headers
    ::  removing repeating headers
    %~  tap  in
    %-  silt
    %+  welp  headers
    :~  'cross-origin-resource-policy'^'same-origin'
        'origin-agent-cluster'^'?1'
    ==
  %+  expect-eq  !>((header-sort headers))
  !>((header-sort ex))
::
++  ex-response
  =/  =duct
    ?:  =(0 req-id)  [/http-blah ~]
    [/http-blah/[(scot %ud req-id)] ~]
  |=  [[status=@ud headers=header-list:http] body=(unit octs)]
  =/  redirect  |(=(303 status) =(307 status))
  |=  mov=move
  ^-  tang
  ?.  ?=([* %give %response %start * * %.y] mov)
    [leaf+"expected %response, got: {<mov>}" ~]
  ;:  weld
    (expect-eq !>(duct) !>(duct.mov))
    (expect-eq !>(status) !>(status-code.response-header.http-event.p.card.mov))
    (expect-eq !>(body) !>(data.http-event.p.card.mov))
  ::
    ?.  |(verify-headers redirect)  ~
    %-  (ex-headers headers body)
    headers.response-header.http-event.p.card.mov
  ==
::
++  make-ex-start-resp  ::  auto-fill 'set-cookie' header from observed value
  =/  next=@t  g-cook
  =/  auto-cl=?  &
  |=  [status=@ud headers=header-list:http body=(unit octs)]
  %-  easy:(mare ,$-(move tang))
  |=  =state
  =.  headers
    :-  'cache-control'^'no-store'
    =-  [['set-cookie' -] headers]
    %^  bake-cookie  guest.state
      (fall (~(get by sesh.state) dek.state) g-cook)
    dek.state
  (%*(. ex-start-response auto-cl auto-cl) status headers body)
::
++  ex-start-response
  =/  =duct
    ?:  =(0 req-id)  [/http-blah ~]
    [/http-blah/[(scot %ud req-id)] ~]
  =/  auto-cl=?  &
  |=  [status=@ud headers=header-list:http body=(unit octs)]
  |=  mov=move
  ^-  tang
  ?.  ?=([* %give %response %start * * %.n] mov)
    [leaf+"expected start %response, got: {<mov>}" ~]
  ;:  weld
    (expect-eq !>(duct) !>(duct.mov))
    (expect-eq !>(status) !>(status-code.response-header.http-event.p.card.mov))
    (expect-eq !>(body) !>(data.http-event.p.card.mov))
  ::
    ?.  verify-headers  ~
    ::  REVIEW: body is set to null, request started,
    ::  'content-length' header not attached request is not complete
    ((ex-headers headers ~) headers.response-header.http-event.p.card.mov)
  ==
::
++  ex-continue-response
  =/  =duct
    ?:  =(0 req-id)  [/http-blah ~]
    [/http-blah/[(scot %ud req-id)] ~]
  |=  [body=(unit octs) complete=?]
  |=  mov=move
  ^-  tang
  ?.  ?=([* %give %response %continue * *] mov)
    [leaf+"expected continue %response, got: {<mov>}" ~]
  ;:  weld
    (expect-eq !>(duct) !>(duct.mov))
    (expect-eq !>(body) !>(data.http-event.p.card.mov))
    (expect-eq !>(complete) !>(complete.http-event.p.card.mov))
  ==
::
++  make-ex-channel-resp
  |=  body=(unit @t)
  =/  m  (mare ,$-(move tang))
  ^-  form:m
  =/  headers
    :~  ['content-type' 'text/event-stream']
        ['cache-control' 'no-cache']
        ['connection' 'keep-alive']
    ==
  (%*(. make-ex-start-resp auto-cl |) 200 headers (bind body as-octs:mimes:html))
::
++  ex-gall-deal
  |=  [=wire our=@p app=dude:gall =deal:gall]
  %-  easy:(mare ,$-(move tang))
  |=  =state
  |=  mov=move
  ^-  tang
  =/  =path
    :-  %eyre
    ?.  (~(has by desks.state) app)  ~
    [(~(got by desks.state) app) ~]
  =/  duct  ?:  =(0 req-id)  ~[/http-blah]
            ~[/http-blah/[(scot %ud req-id)]]
  %+  weld  (expect-eq !>(duct) !>(duct.mov))
  (expect-gall-deal [wire [our ~nul path] app deal] card.mov)
::
++  expect-gall-deal
  |=  $:  expected=[wire=path id=sack app=dude:gall =deal:gall]
          actual=(wind note:eyre-gate gift:eyre-gate)
      ==
  ^-  tang
  ::
  ?.  ?=(%pass -.actual)
    [%leaf "bad move, not a %pass: {<actual>}"]~
  ::
  %+  weld
    (expect-eq !>(wire.expected) !>(p.actual))
  ::
  =/  note=note:eyre-gate  q.actual
  ?.  ?=([%g %deal *] note)
    [%leaf "bad move, not a %deal: {<actual>}"]~
  ::
  %+  weld
    (expect-eq !>(id.expected) !>(p.note))
  ::
  %+  weld
    (expect-eq !>(app.expected) !>(q.note))
  ::
  ?:  ?=([%poke *] deal.expected)
    ?.  ?=([%poke *] r.note)
      [%leaf "expected %poke, actual {<r.note>}"]~
    ::
    %+  weld
      (expect-eq !>(p.cage.deal.expected) !>(p.cage.r.note))
    ::  compare the payload vases
    ::
    (expect-eq q.cage.deal.expected q.cage.r.note)
  ::
  ?:  ?=([%poke-as *] deal.expected)
    ?.  ?=([%poke-as *] r.note)
      [%leaf "expected %poke-as, actual {<r.note>}"]~
    ::  compare the mark type
    ::
    %+  weld
      (expect-eq !>(mark.deal.expected) !>(mark.r.note))
    ::  compare the cage mark
    ::
    %+  weld
      (expect-eq !>(p.cage.deal.expected) !>(p.cage.r.note))
    ::  compare the payload vases
    ::
    (expect-eq q.cage.deal.expected q.cage.r.note)
  ::
  ?:  ?=([%watch *] deal.expected)
    ?.  ?=([%watch *] r.note)
      [%leaf "expected %watch, actual {<r.note>}"]~
    ::  compare the path
    ::
    (expect-eq !>(path.deal.expected) !>(path.r.note))
  ::
  ?:  ?=([%watch-as *] deal.expected)
    ?.  ?=([%watch-as *] r.note)
      [%leaf "expected %watch-as, actual {<r.note>}"]~
    ::  compare the result mark
    ::
    %+  weld
      (expect-eq !>(mark.deal.expected) !>(mark.r.note))
    ::  compare the path
    ::
    (expect-eq !>(path.deal.expected) !>(path.r.note))
  ::
  ?:  ?=([%leave *] deal.expected)
    ?.  ?=([%leave *] r.note)
      [%leaf "expected %leave, actual {<r.note>}"]~
    ::
    ~
  ::  todo: handle other deals
  ::
  [%leaf "unexpected %deal type"]~
::
++  eval-mare
  =/  m  (mare ,~)
  |=  computation=form:m
  ^-  tang
  =/  res  (computation eyre-gate ~1111.1.1 guest=[%.y %tmp] sesh=~ desks=~ dek=~)
  ?-  -.res
    %&  ~
    %|  p.res
  ==
::
++  scry-mock
  |=  desks=(map dude:gall desk)
  ^-  roof
  |=  [gang pov=path =view =beam]
  ^-  (unit (unit cage))
  ?:  =(%gd view)  ``desk+!>((~(gut by desks) q.beam %base))
  ?:  =(%gu view)  ``noun+!>(=(%app1 q.beam))
  ?:  &(=(%ca view) =(/gen/handler/hoon s.beam))
    :+  ~  ~
    vase+!>(!>(|=(* |=(* [[%404 ~] ~]))))
  ?:  &(=(%cb view) =(/json s.beam))
    :^  ~  ~  %dais
    !>  ^-  dais:clay
    |_  sam=vase
    ++  diff  !!
    ++  form  !!
    ++  join  !!
    ++  mash  !!
    ++  pact  !!
    ++  vale  |=(=noun !>(;;(json noun)))
    --
  ?:  &(=(%cc view) =(/noun/mime s.beam))
    :^  ~  ~  %tube
    !>  ^-  tube:clay
    |=  v=vase
    !>  ^-  mime
    [/application/x-urb-jam (as-octs:mimes:html (jam q.v))]
  ?:  &(=(%cx view) ?=([%bond @ ~] s.beam))
    ``bond+!>(perms)
  ::
  ?>  =(%j view)
  ?>  =(~nul p.beam)
  ?>  =(%code q.beam)
  ?>  =(%da -.r.beam)
  ?>  =(/~nul s.beam)
  ::  This is the default code for a fakeship.
  ::
  [~ ~ %noun !>(.~lidlut-tabwed-savheb-loslux)]
::
++  bake-cookie
  |=  [guest=(each ?(%guest %tmp) ~) sesh=@t subdomain=(unit desk)]
  =/  time
    ?-  guest
      [%.n ~]       auth-time
      [%.y %guest]  guest-time
      [%.y %tmp]    tmp-guest-time
    ==
  =?  time  ?=(~ subdomain)
    (crip (a-co:co (add (div ~d9999 ~s1) (rash time dem))))
  =?  sesh  &(secure !=('__Host-' (end 3^7 sesh)))
    (cat 3 '__Host-' sesh)
  %-  crip
  ;:  weld
    (trip sesh)
    "; Path=/; "
    ?:(secure "Secure; " "")
    "HttpOnly; SameSite=Lax; Max-Age="
    (trip time)
    "; "
  ==
::
++  g-name  ~fitbur-togtep-ladnup-ronbus--tanmer-sibsyn-lavryg-ramnul
++  g-cook  'urbauth-~nul=0v5.gbhev.sbeh0.3rov1.o6ibh.a3t9r'
--
::  Tests
::
|%
::
::  +perform-init: %init a new eyre-gate
::
++  perform-init
  =/  m  (mare ,~)
  ;<  mos=(list move)  bind:m  (call ~[/init] [%init ~])
  ;<  now=@da    bind:m  get-now
  =/  ex-wait
    %+  ex  [/eyre/session-expiry/synthetic ~]
    [%pass /sessions/expire %b %wait (add now ~d1)]
  =/  ex-ward
    %+  ex  [/eyre/permissions/synthetic ~]
    [%pass /permissions %c %ward ~]
  (expect-moves mos ex-wait ex-ward ~)
::  +perform-init-wo-timer: init, then add a guest session
::
::    so that we don't have to include the session expiry timer move
::    in every single request handling test
::
++  perform-init-wo-timer
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init
  |=  =state
  :+  %&  ~
  =-  state(sessions.auth.server-state.ax.gate -)
  %+  ~(put by sessions.auth.server-state.ax.gate.state)
    0vguest
  [[fake+~sampel-sampel-sampel-sampel--sampel-sampel-sampel-sampel ~] &+~ ~2222.2.2 ~]
::
::  +perform-born: %born an eyre-gate
::
++  perform-born
  =/  m  (mare ,~)
  ^-  form:m
  ;<  mos=(list move)  bind:m  (call ~[/unix] [%born ~])
  =/  =vere-config:eyre
    :*  %1
        domains=[['localhost' ~] ~ ~]
        secure=~
        risk=|
        log=&
        redirect=&
    ==
  =/  ex-embed
    |=  mov=move
    (expect-eq !>([duct=~[/unix] %give %embedders ~]) !>(mov))
  ;<  ex-ses=$-(move tang)  bind:m  ex-sessions
  (expect-moves mos (ex-set-config vere-config) ex-ses ex-embed ~)
::
::  +perform-authentication: goes through the authentication flow
::
++  perform-authentication
  =/  m  (mare ,~)
  ^-  form:m
  ;<  c=(unit @t)  bind:m  get-cookie
  =/  payload=simple-payload:http
    (login-page:eyre-gate 200 [~ ~] [~nul `[[%fake g-name] ~] ~ %.n])
  =.  headers.response-header.payload
    %+  welp  headers.response-header.payload
    [['content-type' 'text/html; charset=utf-8'] ~]
  =/  ex-rs  (ex-response payload)
  ;<  mos=(list move)  bind:m
    (get '/~/login' ~)
  ;<  ~  bind:m
    (expect-moves mos ex-rs ~)
  ::
  ;<  mos=(list move)  bind:m
    =/  body     'password=lidlut-tabwed-pillex-ridrup'
    (post '/~/login' ~ body)
  ;<  ~  bind:m  (set-guest [%.n ~])  ::  authed as self, no longer guest
  ;<  ~  bind:m
    ::NOTE  post-hoc token rationalization, but this tests the mechanism used
    ::      in these tests for capturing it from moves coming out of eyre.
    ;<  t=@t                bind:m  get-token
    ;<  subdomain=(unit desk)  bind:m
      (easy:(mare ,(unit desk)) |=(=state dek.state))
    =/  c=@t  (bake-cookie [%.n ~] (cat 3 'urbauth-~nul=' t) subdomain)
    =/  headers
      :~  'set-cookie'^c
          'cache-control'^'no-store'
      ==
    ;<  ex-ses=$-(move tang)  bind:m  ex-sessions
    (expect-moves mos ex-ses (ex-response [200 headers] `(as-octs:mimes:html t)) ~)
  (pure:m ~)
::
++  test-init
  (eval-mare perform-init)
::
++  test-born
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  perform-born
::
++  test-perform-authentication
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  name=@p  bind:m  request-name
  ;<  ~  bind:m  (try (expect-eq !>(g-name) !>(name)))
  ::
  ;<  ~  bind:m  perform-authentication
  ;<  name=@p  bind:m  request-name
  (try (expect-eq !>(~nul) !>(name)))
::
++  test-born-sends-pending-cancels
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk / ~)
  ::  outside requests a path that app1 has bound to
  ::
  ;<  ~  bind:m  (do-holm %desk '/' |)
  ;<  ~  bind:m  (request %app1 /)
  ::  but app1 doesn't respond before our urbit gets shut down. ensure we send
  ::  cancels on open connections.
  ::
  ;<  mos=(list move)      bind:m  (call ~[/born] [%born ~])
  =/  mov-any  _*tang
  ;<  mov-3=$-(move tang)  bind:m
    (ex-gall-deal /watch-response/[eyre-id] g-name %app1 [%leave ~])
  (expect-moves mos mov-any mov-any mov-any mov-3 ~)
::
++  test-overwrite-bindings
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init
  ;<  ~  bind:m  (wait ~d1)
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk / ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  app2 tries to bind to the same path and succeeds
  ::
  (connect %app2 %foo / `[%app1 /])
::
++  test-remove-binding
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init
  ;<  ~  bind:m  (wait ~d1)
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk / ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  app1 unbinds
  ::
  ;<  mos=(list move)  bind:m  (call ~[/app1] [%disconnect /])
  ;<  ~  bind:m  (expect-moves mos ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  app2 binds successfully
  ::
  (connect %app2 %foo / ~)
::
++  test-builtin-four-oh-four
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ::  expect 403 not authenticated
  =/  ex-rs
    (ex-response (error-page:eyre-gate 403 %.n '/' ~))
  ;<  mos=(list move)  bind:m  (get '/' ~)
  ;<  ~  bind:m  (expect-moves mos ex-rs ~)
  ;<  ~  bind:m  perform-authentication
  =/  ex-rs
    (ex-response (error-page:eyre-gate 404 %.y '/' ~))
  ;<  mos=(list move)  bind:m  (get '/' ~)
  (expect-moves mos ex-rs ~)
::
++  test-http-scry-response
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app1 %foo / ~)
  =.  verify-headers  &
  =/  url  '/_~_/gu/=/app1/=/$'
  ::  unauthenticated http scry
  ::
  ;<  mos=(list move)    bind:m  (get url ~)
  ;<  ~                  bind:m
    (expect-moves mos (ex-response (error-page:eyre-gate 403 | url ~)) ~)
  ::  authenticated, unpermissioned http scry
  ::
  ;<  ~                  bind:m  perform-authentication
  ;<  ~                  bind:m  (do-holm %foo '/' &)
  ;<  mos-2=(list move)  bind:m  (get url ~)
  ;<  ~                  bind:m
    %+  expect-moves  mos-2
    :~  %-  ex-response
            (error-page:eyre-gate 500 & url "no permission for scry")
    ==
  ::  authenticated and permissioned http scry
  ::
  =.  perms  [~ [[%reads %g `%u ~ /] ~ ~] ~ ~]
  ;<  mos-3=(list move)  bind:m  (get url ~)
  =/  ex-headers
    :~  'content-disposition'^'attachment'
        'x-content-type-options'^'nosniff'
        'content-security-policy'^'sandbox'
        'content-type'^'application/x-urb-jam'
        'cache-control'^'no-cache'
    ==
  %+  expect-moves  mos-3
  :~((ex-response [200 ex-headers] `(as-octs:mimes:html (jam %.y))))
::
::  holm authentication flow
::
++  holm-jump
  |=  [target=desk url=@t]
  =/  m  (mare ,~)
  ^-  form:m
  =/  host=@t  (cat 3 target '.localhost')
  ;<  ~  bind:m  (set-subdomain `target)
  ;<  mos=(list move)  bind:m
    (get url ['host' host] ~)
  =/  location
    :((cury cat 3) '//localhost/~/holm/sink/' target url)
  =/  headers
    :~  'cache-control'^'no-store'
        'location'^location
    ==
  (expect-moves mos (ex-response [303 headers] ~) ~)
::
++  request-name
  =/  m  (mare ,@p)
  ^-  form:m
  ;<  mos=(list move)  bind:m  (get '/~/name' ~)
  ?>  ?=([[* %give %response %start * * %.y] ~] mos)
  (pure:m (slav %p q:(need data.http-event.p.card.i.mos)))
::
++  tmp-token  '0v4.ht6if.4n0mi.45goo.a0p19.cjog9'
::
++  holm-sink
  |=  [target=desk url=@t root-auth=?]
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  (set-subdomain ~)
  ;<  root-c=(unit @t)  bind:m  get-cookie
  ;<  mos=(list move)  bind:m
    (get :((cury cat 3) '/~/holm/sink/' target url) ~)
  ;<  now=@da          bind:m  get-now
  ;<  ~                bind:m
    ?:  root-auth  (pure:m ~)
    (set-guest ?~(root-c [%.y %tmp] [%.y %guest]))
  ::;<  ~  bind:m  (set-subdomain ~)
  ;<  cookie=@t  bind:m  (expected-cookie &)
  =/  ex-headers=header-list:http
    :-  'location'^(rap 3 '//' target '.localhost/~/holm/gain/' tmp-token ~)
    ?:  root-auth  ~
    :~  'set-cookie'^cookie
        'cache-control'^'no-store'
    ==
  %+  expect-moves  mos
  :~  (ex-wait /holm/[tmp-token] (add now ~s30))  ::  expire token
      (ex-response [303 ex-headers] ~)
  ==
::
++  holm-gain
  |=  [target=desk url=@t root-auth=?]
  =/  m  (mare ,~)
  ^-  form:m
  =/  host=@t  (cat 3 target '.localhost')
  ::  root session, desk session will be scoped under it
  ::
  ;<  ~  bind:m  (set-subdomain `target)
  ;<  mos=(list move)  bind:m
    %+  get  :((cury cat 3) '/~/holm/gain/' tmp-token)
    ['host' host]~
  ;<  ~  bind:m
    ?:(root-auth (pure:m ~) (set-guest [%.y %tmp]))
  ;<  cookie=@t  bind:m  (expected-cookie &)
  =/  ex-headers
    :~  ['location' :((cury cat 3) '//' host url)]
        'cache-control'^'no-store'
        'set-cookie'^cookie
    ==
  ;<  ~  bind:m  (set-subdomain `target)
  ;<  ex-ses=$-(move tang)  bind:m  ex-sessions
  (expect-moves mos ex-ses (ex-response [303 ex-headers] ~) ~)
::
++  do-holm
  |=  [target=desk url=@t auth=?]
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  (holm-jump target url)
  ;<  ~  bind:m  (holm-sink target url auth)
  (holm-gain target url auth)
::
::  tests: holm flow, subdomain authentication
::
::  +test-holm-no-auth: full holm flow w/o root auth
::
++  test-holm-no-auth
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app1 %desk /app1 ~)
  ;<  ~  bind:m  (wait ~d1)
  ;<  ~  bind:m  (holm-jump 'desk' '/app1')
  ;<  ~  bind:m  (holm-sink 'desk' '/app1' |)
  (holm-gain 'desk' '/app1' |)
::  +test-holm-jump: full holm flow w/o cookie starting
::  from /~/holm/jump, authenticated on root
::
++  test-holm-jump
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app1 %desk /app1 ~)
  ;<  ~  bind:m  perform-authentication
  ;<  name=@p  bind:m  request-name
  ?^  fail=(expect-eq !>(~nul) !>(name))  (fail:m fail)
  ::
  ;<  ~  bind:m  (set-subdomain `%desk)
  ;<  mos=(list move)  bind:m
    (get '/~/holm/jump/app1' 'host'^'desk.localhost' ~)
  ;<  ~  bind:m
    =/  location  '//localhost/~/holm/sink/desk/app1'
    =/  headers   ~['location'^location 'cache-control'^'no-store']
    (expect-moves mos (ex-response [303 headers] ~) ~)
  ;<  ~  bind:m  (holm-sink 'desk' '/app1' &)
  (holm-gain 'desk' '/app1' &)
::  +test-sink-on-subdomain: fail when request /holm/sink
::  on subdomain
::
++  test-sink-on-subdomain
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (set-subdomain `%foo)
  =/  url  '/~/holm/sink/foo/foobar'
  ;<  mos=(list move)  bind:m
    (get url ~['host'^'foo.localhost'])
  =/  ex-res
    (ex-response (error-page:eyre-gate 400 & url "holm: can't sink from subdomain"))
  (expect-moves mos ex-res ~)
::  +test-gain-invalid-tmp-token: fail when request /holm/gain
::  with incorrect/invalid/unknown tmp-token
::
++  test-gain-invalid-tmp-token
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  mos=(list move)  bind:m
    (get '/~/holm/gain/0v0' ~['host'^'foo.localhost'])
  %+  expect-moves  mos
  :~  %-  ex-response
      (error-page:eyre-gate 400 & '/~/holm/gain/0v0' "holm: invalid gain token")
  ==
::  +test-holm-update-parent-session:  newly-created scoped session
::  has parent session, inherits identity
::
++  test-holm-update-parent-session
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app1 %desk / ~)
  ;<  ~  bind:m  (wait ~d1)
  ::
  ;<  ~  bind:m  perform-authentication
  ;<  tok=@t  bind:m  get-token
  =/  token   (slav %uv tok)
  ;<  sesh=(unit session:eyre)  bind:m  (get-session token)
  ?~  sesh       (fail:m 'missing session' ~)
  ;<  ~  bind:m  (try (expect-eq !>([%& ~]) !>(scopes.u.sesh)))
  ::
  ;<  ~  bind:m  (do-holm %desk '/' &)
  ;<  desk-tok=@t  bind:m  get-token
  ?:  =(tok desk-tok)  (fail:m 'missing desk token' ~)
  ;<  sesh=(unit session:eyre)  bind:m  (get-session token)
  ?~  sesh        (fail:m 'missing session' ~)
  =/  desk-token  (slav %uv desk-tok)
  ;<  ~  bind:m
    (try (expect-eq !>([%& desk-token ~ ~]) !>(scopes.u.sesh)))
  ;<  sesh-child=(unit session:eyre)  bind:m
    (get-session desk-token)
  ?~  sesh-child  (fail:m 'missing session' ~)
  ;<  ~  bind:m
    (try (expect-eq !>([%| token]) !>(scopes.u.sesh-child)))
  (try (expect-eq !>(who.identity.u.sesh) !>(who.identity.u.sesh-child)))
::  +test-holm-jump-on-root: starting holm flow from /jump
::  on root domain, w/o root auth
::
++  test-holm-jump-on-root
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  mos=(list move)  bind:m
    (get '/~/holm/jump/foobar' ~)
  =/  location
    '/~/login?redirect=/foobar'
  (expect-moves mos (ex-response [303 ['location'^location]~] ~) ~)
::  +test-refresh-session: refreshed 'set-cookie' header should come
::  with 'no-store'
::
++  test-refresh-session
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =.  verify-headers  &
  ;<  ~                     bind:m  perform-init-wo-timer
  ;<  ~                     bind:m  perform-born
  ;<  ~                     bind:m  (connect %app-foo %foo /foo ~)
  ;<  ~                     bind:m  perform-authentication
  ;<  ~                     bind:m  (do-holm %foo '/foo' &)
  ;<  ~                     bind:m  (wait ~d29)
  ;<  mos=(list move)       bind:m  (get '/~/name' ~)
  ;<  c=(unit @t)           bind:m  get-cookie
  ?~  c  (fail:m 'missing cookie' ~)
  =/  cookie=@t  (bake-cookie [%| ~] u.c `%foo)
  =/  headers
    :~  'content-type'^'text/plain'
        'cache-control'^'no-store'
        'set-cookie'^cookie
    ==
  %+  expect-moves  mos
  :~((ex-response [200 headers] `(as-octs:mimes:html (scot %p ~nul))))
::
::  eauth authentication flow
::
++  eauth
  |%
  ++  nonce  0vcn5.qlgj3.hpopf
  ++  server
    |%
    ++  wire  `^wire`/eauth/keen/(scot %p ~sampel)/(scot %uv nonce)
    ::
    ++  start
      =/  body  'eauth&name=~sampel&redirect=/final'
      =/  headers
        :~  'host'^'hoster.com'
            'sec-fetch-site'^'same-origin'
            'origin'^'https://hoster.com'
        ==
      (post '/~/login' headers body)
    ::
    ++  sage
      %^  take  /eauth/keen/(scot %p ~sampel)/(scot %uv nonce)
        ~[/http-blah]
      ::NOTE  path and signature don't matter here, eyre doesn't look at them
      [%ames %sage [~sampel *path] %noun `'https://sampel.com/~/eauth']
    ::
    ++  grant
      %+  call  ~[/http-blah]
      [%plea ~sampel %e /eauth/0 `eauth-plea:eyre`[%0 %open nonce `0vtoken]]
    ::
    ++  final
      %+  get
        (cat 3 '/~/eauth?token=0vtoken&nonce=' (scot %uv nonce))
      :~  'host'^'hoster.com'
          'sec-fetch-site'^'cross-site'
          'sec-fetch-mode'^'navigate'
          'sec-fetch-dest'^'document'
      ==
    ::
    ++  ex-keen
      |=  =time
      %+  ex  ~[/http-blah]
      ::TODO  want to access eauth-cache-rounding:eyre-gate here but can't..?
      =.  time  (sub time (mod time ~m5))
      [%pass wire %a %keen ~ ~sampel /e/x/(scot:h136 %da time)//eauth/url]
    ::
    ++  ex-yawn
      |=  =time
      %+  ex  ~[/http-blah]
      =.  time  (sub time (mod time ~h1))
      [%pass wire %a %yawn ~sampel /e/x/(scot:h136 %da time)//eauth/url]
    ::
    ++  ex-done
      (ex ~[/http-blah] %give %done ~)
    ::
    ++  ex-boon
      |=  boon=eauth-boon:eyre
      (ex ~[/http-blah] %give %boon boon)
    ::
    ++  has-visitor
      %-  easy:(mare ,?)
      |=  =state
      (~(has by visitors.auth.server-state.ax.gate.state) nonce)
    --
  ::
  ++  client
    |%
    ++  wire   /eauth/plea/(scot %p ~hoster)
    ++  duct   [/eyre/eauth/synthetic]~
    ::
    ++  grant
      %^  post  '/~/eauth'
        :~  'host'^'client.com'
            'sec-fetch-site'^'same-origin'
            'origin'^'https://client.com'
        ==
      'server=~hoster&nonce=0vnonce&grant=grant'
    ::
    ++  okay
      ::NOTE  eyre doesn't do anything with the %done ack,
      ::      so we dont simulate it
      %^  take  wire
        duct
      [%ames %boon %0 %okay 0vnonce 'https://hoster.com/~/eauth']
    ::
    ::NOTE  expects a version %0 plea for :ship
    ++  ex-plea
      |=  [=ship plea=eauth-plea:eyre]
      (ex duct %pass wire %a %plea ship %e /eauth/(scot %ud %0) plea)
    ::
    ++  has-book
      %-  easy:(mare ,?)
      |=  =state
      =/  host  ~hoster
      ?~  logbook=(~(get by visiting.auth.server-state.ax.gate.state) host)  |
      (~(has by map.u.logbook) 0vnonce)
    --
  --
++  setup-for-eauth
  |=  base=@t
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  perform-authentication
  =/  =turf
    =/  =purl:eyre  (rash base auri:de-purl:html)
    ?>  ?=(%& -.r.p.purl)
    p.r.p.purl
  ;<  *  bind:m
    (call ~[/set-turf] [%rule %turf %put turf])
  ;<  ~  bind:m
    ::  make sure there is an eauth endpoint set
    ::
    |=  =state
    &+`state(user.endpoint.auth.server-state.ax.gate `base)
  (pure:m ~)
::
::  test: eauth
::
::TODO  would be good to test with different ducts so we know they get
::      stored & re-used correctly
++  test-eauth-incoming
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ::  eauth login attempt starts the flow: send a scry, set timeout timer
  ::
  ;<  mos=(list move)  bind:m  start
  ;<  now=@da  bind:m  get-now
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  (ex-keen now)
        (ex-wait /eauth/expire/visitors/(scot %uv nonce) (add now eauth-timeout:eyre-gate))
    ==
  ::  ~sampel gets back to us with a url, we redirect the requester
  ::
  =/  ex-rs
    =/  loc=@t
      %^  cat  3
        'https://sampel.com/~/eauth?server=~nul&nonce='
      (scot %uv nonce)
    (ex-response [303 ['location' loc]~] ~)
  ;<  mos=(list move)  bind:m  sage
  ;<  ~  bind:m
    (expect-moves mos ex-rs ~)
  ::  requester approves, we get an %open plea, must give an %okay boon
  ::
  ;<  mos=(list move)  bind:m  grant
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  ex-done
        (ex-boon %0 %okay nonce 'https://hoster.com/~/eauth')
    ==
  ::  requester returns for the final request
  ::
  ;<  mos=(list move)  bind:m  final
  ;<  ~  bind:m
    =/  nook
      ::  a new cookie gets generated with the proper expiry time.
      ::  the fact that the token here matches the +g-cook one is a side-effect
      ::  of eyre killing the old session first, and the tests passing a static
      ::  entropy value.
      ::
      '__Host-urbauth-~nul=0v5.gbhev.sbeh0.3rov1.o6ibh.a3t9r; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=866505600; '
    =/  headers
      :~  'location'^'/final'
          'cache-control'^'no-store'
          'set-cookie'^nook
      ==
    %+  expect-moves  mos
    :~  (ex-response [303 headers] ~)
    ==
  (pure:m ~)
::
++  test-eauth-incoming-bad-token
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ;<  *  bind:m  start
  ;<  *  bind:m  sage
  ;<  *  bind:m  grant
  ::  requester GETs a url with a non-matching token
  ::
  =/  ex-rs
    %-  ex-response
    (eauth-error-page:eyre-gate 400 %server '/final')
  ;<  mos=(list move)  bind:m
    =;  url=@t  (get url ~)
    (cat 3 '/~/eauth?token=0vbad&nonce=' (scot %uv nonce))
  ;<  ~  bind:m
    (expect-moves mos ex-rs ~)
  (pure:m ~)
::
++  test-eauth-incoming-expired
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ;<  *  bind:m  start
  ;<  =time  bind:m  get-now
  ::  expiry timer fires, we serve a response and delete the attempt
  ::
  ;<  ~  bind:m  (wait eauth-timeout:eyre-gate)
  =/  ex-rs
    %-  ex-response
    (eauth-error-page:eyre-gate 503 %server '/final')
  ;<  mos=(list move)  bind:m
    =/  =^wire  /eauth/expire/visitors/(scot %uv nonce)
    (take wire ~[/http-blah] %behn %wake ~)
  ;<  ~  bind:m
    (expect-moves mos (ex-yawn time) ex-rs ~)
  (pure:m ~)
::  +test-eauth-incoming-canceled-got-sage: incoming eauth request
::  got canceled bookkeeping on expire proceeds as intended
::  without response
::
++  test-eauth-incoming-canceled-got-sage
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ;<  *  bind:m  start
  ::  cancel eauth request
  ::
  ;<  mos=(list move)  bind:m  (call ~[/http-blah] %cancel-request ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  received client-url remote scry result, connection removed
  ::  expect no response
  ::
  ;<  mos=(list move)  bind:m  sage
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  got eauth timer, doing cleanup
  ::
  ;<  ~  bind:m  (wait eauth-timeout:eyre-gate)
  ;<  mos=(list move)  bind:m
    =/  =^wire  /eauth/expire/visitors/(scot %uv nonce)
    (take wire ~[/http-blah] %behn %wake ~)
  ;<  ~              bind:m  (expect-moves mos ~)
  ;<  in-visitors=?  bind:m  has-visitor
  (try (expect-eq !>(%.n) !>(in-visitors)))
::
++  test-eauth-incoming-aborted
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ;<  *  bind:m  start
  ;<  *  bind:m  sage
  ::  visitor returns, saying the attempt was aborted. we delete it
  ::
  =/  ex-rs
    (ex-response [303 ['location' '/~/login?eauth&redirect=%2Ffinal']~] ~)
  ;<  mos=(list move)  bind:m
    =;  url=@t  (get url ~)
    (cat 3 '/~/eauth?abort&nonce=' (scot %uv nonce))
  ;<  ~  bind:m
    (expect-moves mos ex-rs ~)
  (pure:m ~)
::
++  test-eauth-incoming-aborted-with-duct
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ;<  *  bind:m  start
  ;<  *  bind:m  sage
  ;<  *  bind:m  grant
  ::  visitor returns, saying the attempt was aborted. we delete it
  ::
  =/  ex-rs
    (ex-response [303 ['location' '/~/login?eauth&redirect=%2Ffinal']~] ~)
  ;<  mos=(list move)  bind:m
    =;  url=@t  (get url ~)
    (cat 3 '/~/eauth?abort&nonce=' (scot %uv nonce))
  ;<  ~  bind:m
    (expect-moves mos ex-rs (ex-boon %0 %shut nonce) ~)
  (pure:m ~)
::
++  test-eauth-incoming-delete
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  server:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://hoster.com')
  ;<  *  bind:m  start
  ;<  *  bind:m  sage
  ;<  *  bind:m  grant
  ;<  *  bind:m  final
  ::  visitor tells us they want the session deleted
  ::
  ;<  mos=(list move)  bind:m
    %+  call  ~[/http-blah]
    [%plea ~sampel %e /eauth/0 %0 %shut nonce]
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  ex-done
        (ex-boon %0 %shut nonce)
    ==
  (pure:m ~)
::
++  test-eauth-outgoing
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  client:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://client.com')
  ::  visitor uses eauth page to approve a login attempt,
  ::  we send ~hoster the token and await its url
  ::
  ;<  mos=(list move)  bind:m  grant
  ;<  now=@da  bind:m  get-now
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  (ex-plea ~hoster %0 %open 0vnonce `0v4.qkgot.d07e3.pi1qd.m1bhj.ti8bo)
        (ex-wait /eauth/expire/visiting/~hoster/0vnonce (add now eauth-timeout:eyre-gate))
    ==
  ::  upon receiving an %okay from ~hoster, redirect the user
  ::
  =/  ex-rs
    =/  loc=@t
      'https://hoster.com/~/eauth?nonce=0vnonce&token=0v4.qkgot.d07e3.pi1qd.m1bhj.ti8bo'
    (ex-response [303 ['location' loc]~] ~)
  ;<  mos=(list move)  bind:m  okay
  ;<  ~  bind:m
    (expect-moves mos ex-rs ~)
  (pure:m ~)
::  +test-eauth-outgoing-canceled: request to eauth got canceled,
::  expire timer bookkeeping proceeds as intended without response
::
++  test-eauth-outgoing-canceled
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  client:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://client.com')
  ;<  mos=(list move)  bind:m  grant
  ;<  now=@da          bind:m  get-now
  =/  wir  /eauth/expire/visiting/~hoster/0vnonce
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  (ex-plea ~hoster %0 %open 0vnonce `0v4.qkgot.d07e3.pi1qd.m1bhj.ti8bo)
        (ex-wait wir (add now eauth-timeout:eyre-gate))
    ==
  ;<  in-book=?        bind:m  has-book
  ;<  ~  bind:m  (try (expect-eq !>(%.y) !>(in-book)))
  ::  cancel eauth request, connection removed
  ::
  ;<  mos=(list move)  bind:m  (call ~[/http-blah] %cancel-request ~)
  ;<  ~                bind:m  (expect-moves mos ~)
  ::  got eauth timer, entry removed from visiting logbook
  ::  expecting no moves
  ::
  ;<  ~  bind:m  (wait eauth-timeout:eyre-gate)
  ;<  mos=(list move)  bind:m
    (take wir ~[/http-blah] %behn %wake ~)
  ;<  ~          bind:m  (expect-moves mos ~)
  ;<  in-book=?  bind:m  has-book
  (try (expect-eq !>(%.n) !>(in-book)))
::
++  test-eauth-unauthenticated-approval
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  client:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://client.com')
  ::  visitor attempts to approve an eauth attempt without being authenticated
  ::
  ;<  ~  bind:m  |=(=state [%& ~ state(guest [%.y %guest], sesh ~)])
  ;<  mos=(list move)  bind:m
    =/  body  'server=~hoster&nonce=0vnonce'
    (post '/~/eauth' ~ body)
  ::  eyre must not comply, instead redirect to login page
  ::
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  (ex-response [303 ~['location'^'/~/login?redirect=%2F~%2Feauth']] ~)
    ==
  (pure:m ~)
::  expire session on client side if didn't get boon %okay from server
::
++  test-eauth-outgoing-expired
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  =,  client:eauth
  ;<  ~  bind:m  (setup-for-eauth 'https://client.com')
  ;<  mos=(list move)  bind:m  grant
  ;<  now=@da          bind:m  get-now
  =/  wir  /eauth/expire/visiting/~hoster/0vnonce
  ;<  ~  bind:m
    %+  expect-moves  mos
    :~  (ex-plea ~hoster %0 %open 0vnonce `0v4.qkgot.d07e3.pi1qd.m1bhj.ti8bo)
        (ex-wait wir (add now eauth-timeout:eyre-gate))
    ==
  ;<  in-book=?        bind:m  has-book
  ;<  ~  bind:m  (try (expect-eq !>(%.y) !>(in-book)))
  ::  expire outgoing session
  ::
  ;<  ~  bind:m  (wait eauth-timeout:eyre-gate)
  ;<  mos=(list move)  bind:m  (take wir ~[/http-blah] %behn %wake ~)
  ;<  ~  bind:m
    (expect-moves mos (ex-response (eauth-error-page:eyre-gate 503 ~)) ~)
  ;<  in-book=?        bind:m  has-book
  (try (expect-eq !>(%.n) !>(in-book)))
::
::
::  test: %app requests
::
++  test-basic-app-request
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (wait ~d1)
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk /app ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  outside requests a path that app1 has bound to
  ::
  ;<  ~  bind:m  (do-holm %desk '/app' |)
  ;<  ~  bind:m  (request %app1 /app)
  ::  theoretical outside response
  ::
  =/  headers  ['content-type' 'text/html']~
  ;<  ex-sr=$-(move tang)  bind:m
    (make-ex-start-resp 200 headers ~)
  ;<  mos=(list move)  bind:m
    =/  response  !>([200 headers])
    =/  sign=sign:eyre-gate
      [%gall %unto %fact %http-response-header response]
    (take /watch-response/[eyre-id] ~[/http-blah] sign)
  (expect-moves mos ex-sr ~)
::
++  test-app-error
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (wait ~d1)
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk /app ~)
  ::  outside requests a path that app1 has bound to
  ::
  ;<  ~  bind:m  (do-holm %desk '/app' |)
  ;<  ~  bind:m  (request %app1 /app)
  ::  the poke fails. we should relay this to the client
  ::
  ;<  mos=(list move)  bind:m
    =/  sign=sign:eyre-gate
      [%gall %unto %poke-ack ~ [%leaf "/~zod/...../app1:<[1 1].[1 20]>"]~]
    (take /run-app-request/[eyre-id] ~[/http-blah] sign)
  ;<  mov-1=$-(move tang)  bind:m
    (ex-gall-deal /watch-response/[eyre-id] g-name %app1 [%leave ~])
  =/  mov-2
    (ex-response (internal-server-error:eyre-gate %.n '/app' ~))
  (expect-moves mos mov-1 mov-2 ~)
::
++  test-multipart-app-request
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (wait ~d1)
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk / ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  outside requests a path that app1 has bound to
  ::
  ;<  ~  bind:m  (do-holm %desk '/' |)
  ;<  ~  bind:m  (request %app1 /)
  ;<  ~  bind:m  (wait ~d1)
  ::  theoretical outside response
  ::
  ;<  ex-sr=$-(move tang)  bind:m
    =/  headers  ['content-type' 'text/html']~
    (make-ex-start-resp 200 headers ~)
  ;<  mos=(list move)  bind:m
    =/  response  !>([200 ['content-type' 'text/html']~])
    =/  sign=sign:eyre-gate
      [%gall %unto %fact %http-response-header response]
    (take /watch-response/[eyre-id] ~[/http-blah] sign)
  ;<  ~  bind:m
    (expect-moves mos ex-sr ~)
  ;<  ~  bind:m  (wait ~s1)
  ::  2nd response
  ::
  ;<  mos=(list move)  bind:m
    =/  response  !>(`(as-octs:mimes:html 'ya!'))
    =/  sign=sign:eyre-gate
      [%gall %unto %fact %http-response-data response]
    (take /watch-response/[eyre-id] ~[/http-blah] sign)
  (expect-moves mos (ex-continue-response `[3 'ya!'] %.n) ~)
::
++  test-dead-app-request
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  (wait ~d1)
  ::  dead-app binds successfully
  ::
  ;<  *  bind:m  (call ~[/dead-app] [%connect / %dead-app])
  ;<  ~  bind:m  (wait ~d1)
  ::  outside requests a path that dead-app has bound to
  ::
  =/  ex-rs  (ex-response (error-page:eyre-gate 503 %.n '/' "%dead-app not running"))
  ;<  mos=(list move)  bind:m  (get '/' ~)
  (expect-moves mos ex-rs ~)
::  +test-app-response-no-uir: app opt out of default eyre behaviour for
::  appending 'content-security-policy': 'upgrade-insecure-requests'
::
++  test-app-response-no-uir
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app1 %foo /foo ~)
  ;<  ~  bind:m  (do-holm %foo '/foo' |)
  ;<  ~  bind:m  (set-guest [%& %guest])
  ::
  ;<  ~  bind:m  (request %app1 /foo)
  =.  verify-headers  &
  =/  headers  :~('content-type'^'text/html' 'eyre-no-uir'^'')
  ;<  ex-sr=$-(move tang)  bind:m  (make-ex-start-resp 200 headers ~)
  ;<  mos=(list move)      bind:m
    =/  sign=sign:eyre-gate
      [%gall %unto %fact %http-response-header !>([200 headers])]
    (take /watch-response/[eyre-id] ~[/http-blah] sign)
  (expect-moves mos ex-sr ~)
::  tests an app redirecting to the login handler, which then receives a post,
::  redirects to holm auth for a desks subdomain, completes holm flow
::  and redirects back to an app
::
++  test-login-handler-full-path
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ::  app1 binds successfully
  ::
  ;<  ~  bind:m  (connect %app1 %desk /'~landscape' ~)
  ::  obtain guest cookie on desk.localhost
  ;<  ~  bind:m  (do-holm %desk '/~landscape/inner-path' |)
  ::  outside requests a path that app1 has bound to
  ::
  =.  req-id   1
  =.  eyre-id  '~.eyre_0v3.eiphp.ji5g8.jrmhc.bn7ol.be166'
  ;<  ~  bind:m  (request %app1 /'~landscape/inner-path')
  ::  app then gives a redirect to Eyre, which then includes a tmp guest cookie
  ::
  =/  headers
    ['location' '/~/login?desk=desk&redirect=/~landscape/inner-path']~
  ;<  ex-sr=$-(move tang)  bind:m
    (make-ex-start-resp 303 headers ~)
  ;<  mos=(list move)  bind:m
    =/  sign=sign:eyre-gate
      [%gall %unto %fact %http-response-header !>([303 headers])]
    (take /watch-response/[eyre-id] ~[/http-blah/[(scot %ud req-id)]] sign)
  ;<  ~  bind:m  (expect-moves mos ex-sr ~)
  ::  the browser then fetches the login page
  ::
  =.  req-id   0
  =.  eyre-id  '~.eyre_0v4.elsnk.20412.0h04v.50lom.5lq0o'
  ::  set desk-origin to root, request to /~/login
  ::
  ;<  ~  bind:m  (set-subdomain ~)
  ;<  mos=(list move)  bind:m
    (get '/~/login?desk=desk&redirect=/~landscape/inner-path' ~)
  ::  eyre expiring tmp-cookie acquired during holm
  =/  payload
    %^  login-page:eyre-gate  200
      [`%desk `'/~landscape/inner-path']
    [~nul `[[%fake g-name] ~] ~ %.n]
  ;<  ~  bind:m  (expect-moves mos (ex-response payload) ~)
  ::  send post with password, authenticate as %self
  ::
  ;<  mos=(list move)  bind:m
    %^  post  '/~/login'  ~
    'password=lidlut-tabwed-pillex-ridrup&desk=desk&redirect=/~landscape/inner-path'
  ::  authed as self, no longer guest
  ::
  ;<  ~                      bind:m  (set-guest [%.n ~])
  ;<  t=@t                   bind:m  get-token
  ;<  subdomain=(unit desk)  bind:m
    (easy:(mare ,(unit desk)) |=(=state dek.state))
  =/  c=@t  (bake-cookie [%.n ~] (cat 3 'urbauth-~nul=' t) subdomain)
  =/  headers
    :~  ['location' '//localhost/~/holm/sink/desk/~landscape/inner-path']
        ['cache-control' 'no-store']
        ['set-cookie' c]
    ==
  ;<  ex-ses=$-(move tang)  bind:m  ex-sessions
  ;<  ~                     bind:m
    %+  expect-moves  mos
    :~  ex-ses
        (ex-response [303 headers] `(as-octs:mimes:html t))
    ==
  ::  do holm authentication for a desk subdomain
  ::
  ;<  ~  bind:m  (holm-sink %desk '/~landscape/inner-path' &)
  ;<  ~  bind:m  (holm-gain %desk '/~landscape/inner-path' &)
  ::  going back to the original url will acknowledge the authentication cookie
  ::
  ;<  mos=(list move)  bind:m
    (get '/~landscape/inner-path' ~['host'^'desk.localhost'])
  ;<  mov-1=$-(move tang)  bind:m
    %^  ex-gall-deal  /watch-response/[eyre-id]  ~nul
    [%app1 %watch /http-response/[eyre-id]]
  ;<  mov-2=$-(move tang)  bind:m
    =/  headers   :~  'sec-fetch-site'^'same-origin'
                      'host'^'desk.localhost'
                  ==
    =/  request   [%'GET' '/~landscape/inner-path' headers ~]
    =/  response  !>([eyre-id %.y secure [%ipv4 .192.168.1.1] request])
    %^  ex-gall-deal  /run-app-request/[eyre-id]  ~nul
    [%app1 %poke %handle-http-request response]
  (expect-moves mos mov-1 mov-2 ~)
::
++  test-bad-auth-401
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ::  request made with unrecognized session should 401 & redirect
  ::
  ;<  ~  bind:m  |=(=state [%& ~ state(sesh (~(put by sesh.state) ~ 'urbauth-~nul=0v0'))])
  ;<  mos=(list move)      bind:m  (get '/' ~)
  ;<  ex-rs=$-(move tang)  bind:m
    (make-ex-resp (error-page:eyre-gate 403 | '/' ~))
  (expect-moves mos ex-rs ~)
::  +test-reject-auth: rejects origin mismatches
::
++  test-reject-auth
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ::  authenticate on root
  ;<  ~  bind:m  perform-authentication
  ;<  ~  bind:m  (connect %app-foo %foo /foo ~)
  ;<  ~  bind:m  (do-holm %foo '/' &)
  ::  secure, safe method, unsafe origin
  ::
  =/  url      '/~/name'
  =/  headers  ~['origin'^'https://bar.localhost']
  ;<  mos-1=(list move)  bind:m  (get url headers)
  ;<  ~                  bind:m
    %+  expect-moves  mos-1
    :~  (ex-response [403 ~] `(as-octs:mimes:html 'safe origin mismatch'))
    ==
  ::  secure, unsafe method, unsafe origin
  ::
  ;<  mos-2=(list move)  bind:m  (post url headers 'body')
  ;<  ~                  bind:m
    %+  expect-moves  mos-2
    :~  (ex-response [403 ~] `(as-octs:mimes:html 'unsafe origin mismatch'))
    ==
  ::  secure, unsafe method, cross-origin
  ::
  ;<  mos-3=(list move)  bind:m
    (post url ~['sec-fetch-site'^'same-site'] 'body')
  ;<  ~                  bind:m
    %+  expect-moves  mos-3
    :~  (ex-response [403 ~] `(as-octs:mimes:html 'unsafe cross-origin'))
    ==
  ::  insecure, unsafe method and unsafe origin
  ::
  =.  secure  |
  ;<  mos-4=(list move)  bind:m
    (post 'http://foo.localhost/~/name' headers 'body')
  %+  expect-moves  mos-4
  :~  (ex-response [403 ~] `(as-octs:mimes:html 'insecure unsafe origin mismatch'))
  ==
::  +test-logout: logout session and clear child sessions
::
++  test-logout
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  perform-authentication
  ;<  t=@t  bind:m  get-token
  =/  token  (slav %uv t)
  =/  our-sessions
    %-  easy:(mare ,(list [@uv session:eyre]))
    |=  =state
    %+  skim  ~(tap by sessions.auth.server-state.ax.gate.state)
    |=([sc=@uv =session:eyre] ?|(=(token sc) =([%| token] scopes.session)))
  ::
  ;<  ~  bind:m  (connect %app %desk /app ~)
  ;<  ~  bind:m  (do-holm %desk '/app' &)
  ::
  ;<  ses=(list [@uv session:eyre])  bind:m  our-sessions
  ;<  ~  bind:m  (try (expect-eq !>(2) !>((lent ses))))
  ;<  ~  bind:m  (set-subdomain ~)
  ;<  cookie=@t        bind:m  (expected-cookie |)
  ;<  mos=(list move)  bind:m  (post '/~/logout' ~ 'all=')
  =/  headers
    :~  'location'^'/~/login'
        'cache-control'^'no-store'
        'set-cookie'^cookie
    ==
  ;<  ex-rs=$-(move tang)   bind:m
    (make-ex-resp [[303 headers] ~])
  ;<  ex-ses=$-(move tang)  bind:m  ex-sessions
  ;<  ~  bind:m  (expect-moves mos ex-ses ex-rs ~)
  ;<  ses=(list [@uv session:eyre])  bind:m  our-sessions
  (try (expect-eq !>(~) !>(ses)))
::
++  test-generator
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  (wait ~d1)
  ::  gen1 binds successfully
  ::
  ;<  mos=(list move)  bind:m
    (call ~[/gen1] [%serve / %base /gen/handler/hoon ~])
  ;<  ~  bind:m  (expect-moves mos (ex ~[/gen1] %give %bound %.y /) ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  outside requests a path that app1 has bound to
  ::
  ;<  mos=(list move)  bind:m  (get '/' ~)
  (expect-moves mos (ex-response [404 ~] ~) ~)
::
::  tests: eyre parsers
::
++  test-simplified-url-parser
  ;:  weld
    %+  expect-eq
      !>  `[[%site 'localhost'] [~ 8.000]]
      !>  (rush 'localhost:8000' simplified-url-parser:eyre-gate)
  ::
    %+  expect-eq
      !>  `[[%ip .192.168.1.1] ~]
      !>  (rush '192.168.1.1' simplified-url-parser:eyre-gate)
  ==
::
++  test-parse-channel-request-jam
  ;:  weld
    %+  expect-eq
      !>  &+[%ack 5]~
      !>  %+  parse-channel-request:eyre-gate  %jam
          (as-octs:mimes:html (scot %uw (jam [%ack 5]~)))
  ::
    %+  expect-eq
      !>  |+'invalid request data'
      !>  %+  parse-channel-request:eyre-gate  %jam
          (as-octs:mimes:html (scot %uw (jam [%not %a %chanreq %list])))
  ==
::
++  test-parse-channel-request-json
  ;:  weld
    %+  expect-eq
      !>  &+[%ack 5]~
      !>  %+  parse-channel-request:eyre-gate  %json
          (as-octs:mimes:html '[{"action": "ack", "event-id": 5}]')
  ::
    %+  expect-eq
      !>  &+[%poke-json 0 ~nec %app1 %app-type [%n '5']]~
      !>  %+  parse-channel-request:eyre-gate  %json
          %-  as-octs:mimes:html
          '''
          [{"action": "poke",
            "id": 0,
            "ship": "nec",
            "app": "app1",
            "mark": "app-type",
            "json": 5}]
          '''
  ::
    %+  expect-eq
      !>  &+[%subscribe 1 ~sampyl-sipnym %hall /this/path]~
      !>  %+  parse-channel-request:eyre-gate  %json
          %-  as-octs:mimes:html
          '''
          [{"action": "subscribe",
            "id": 1,
            "ship": "sampyl-sipnym",
            "app": "hall",
            "path": "/this/path"}]
          '''
  ::
    %+  expect-eq
      !>  &+[%unsubscribe 2 1]~
      !>  %+  parse-channel-request:eyre-gate  %json
          %-  as-octs:mimes:html
          '''
          [{"action": "unsubscribe",
            "id": 2,
            "subscription": 1}]
          '''
  ::
      %+  expect-eq
        !>  |+'invalid channel json'
        !>  %+  parse-channel-request:eyre-gate  %json
            %-  as-octs:mimes:html
            '[{"noaction": "noaction"}]'
  ::
      %+  expect-eq
        !>  |+'invalid channel json'
        !>  %+  parse-channel-request:eyre-gate  %json
            %-  as-octs:mimes:html
            '[{"action": "bad-action"}]'
  ::
      %+  expect-eq
        !>  |+'invalid channel json'
        !>  %+  parse-channel-request:eyre-gate  %json
            %-  as-octs:mimes:html
            '[{"action": "ack", "event-id": 5}, {"action": "bad-action"}]'
  ::
      %+  expect-eq
        !>  :-  %&
            :~  [%ack 9]
                [%poke-json 3 ~bud %wut %wut-type [%a [%n '2'] [%n '1'] ~]]
            ==
        !>  %+  parse-channel-request:eyre-gate  %json
            %-  as-octs:mimes:html
            '''
            [{"action": "ack", "event-id": 9},
             {"action": "poke",
              "id": 3,
              "ship": "bud",
              "app": "wut",
              "mark": "wut-type",
              "json": [2, 1]}]
            '''
  ==
::
::  tests: channels
::
++  perform-init-start-channel
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (wait ~d1)
  ;<  ~  bind:m  perform-authentication
  ::  send the channel a poke and a subscription request
  ::
  ;<  mos=(list move)  bind:m
    %^  put  '/~/channel/0123456789abcdef'  ~
    '''
    [{"action": "poke",
      "id": 0,
      "ship": "nul",
      "app": "one",
      "mark": "a",
      "json": 5},
     {"action": "subscribe",
      "id": 1,
      "ship": "nul",
      "app": "two",
      "path": "/one/two/three"}
    ]
    '''
  ;<  now=@da  bind:m  get-now
  ;<  mov-1=$-(move tang)  bind:m
    %^  ex-gall-deal  /channel/poke/'0123456789abcdef'/'0'  ~nul
    [%one %poke-as %a %json !>([%n '5'])]
  ;<  mov-2=$-(move tang)  bind:m
    %^  ex-gall-deal  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
      ~nul
    [%two %watch /one/two/three]
  ;<  mov-3=$-(move tang)  bind:m  (make-ex-resp [204 ~] ~)
  =/  mov-4
    %+  ex  ~[/http-blah]
    [%pass /channel/timeout/'0123456789abcdef' %b %wait (add now ~h12)]
  (expect-moves mos mov-1 mov-2 mov-3 mov-4 ~)
::
++  test-perform-init-start-channel
  %-  eval-mare
  perform-init-start-channel
::
++  test-channel-open-never-used-expire
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ::  the behn timer wakes us up; we cancel our subscription
  ::
  ;<  ~  bind:m  (wait ~h12)
  =/  wire  /channel/timeout/'0123456789abcdef'
  ;<  mos=(list move)  bind:m  (take wire ~[/http-blah] %behn %wake ~)
  =/  wire  /channel/subscription/'0123456789abcdef'/1/~nul/two/~nul
  ;<  mov-1=$-(move tang)  bind:m  (ex-gall-deal wire ~nul %two %leave ~)
  (expect-moves mos mov-1 ~)
::
  ++  test-channel-open-with-get
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (wait ~d1)
  =/  ex-rs
    (ex-response (error-page:eyre-gate 404 %.n '/~/channel/0123456789abcdef' ~))
  ;<  mos=(list move)  bind:m
    (get '/~/channel/0123456789abcdef' ~)
  (expect-moves mos ex-rs ~)
::
++  test-channel-put-zero-requests
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ;<  ~  bind:m  (wait ~m1)
  ;<  mos=(list move)  bind:m
    (put '/~/channel/0123456789abcdef' ~ '[]')
  ;<  mov-1=$-(move tang)  bind:m  (make-ex-resp [204 ~] ~)
  =/  mov-2  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.00.00)
  =/  mov-3  (ex-wait /channel/timeout/'0123456789abcdef' ~1111.1.2..12.01.00)
  (expect-moves mos mov-1 mov-2 mov-3 ~)
::
++  test-channel-results-before-open
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ;<  ~  bind:m  (wait ~m1)
  ::  poke gets a success message
  ::
  =/  wire  /channel/poke/'0123456789abcdef'/'0'
  ;<  mos=(list move)  bind:m  (take wire ~[/http-blah] %gall %unto %poke-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  subscription gets a success message
  ::
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mos=(list move)  bind:m
    (take wire ~[/http-blah] %gall %unto %watch-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  subscription gets a result
  ::
  ;<  ~  bind:m  (wait ~m1)
  ;<  mos=(list move)  bind:m
    =/  =cage  [%json !>(`json`[%a [%n '1'] [%n '2'] ~])]
    (take wire ~[/http-blah] %gall %unto %fact cage)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  open up the channel
  ::
  ::  send the channel a poke and a subscription request
  ::
  ;<  ~  bind:m  (wait ~m1)
  ;<  now=@da  bind:m  get-now
  =/  mov-1  (ex-wait /channel/heartbeat/'0123456789abcdef' (add now ~s20))
  ;<  mov-2=$-(move tang)  bind:m
    %+  make-ex-channel-resp  ~
    '''
    id: 0
    data: {"ok":"ok","id":0,"response":"poke"}

    id: 1
    data: {"ok":"ok","id":1,"response":"subscribe"}

    id: 2
    data: {"json":[1,2],"id":1,"response":"diff"}


    '''
  ::  opening the channel cancels the timeout timer
  ::
  =/  mov-3  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.00.00)
  ;<  mos=(list move)  bind:m
    (get '/~/channel/0123456789abcdef' ~)
  ;<  ~  bind:m  (expect-moves mos mov-1 mov-2 mov-3 ~)
  ::  we get a cancel when we notice the client has disconnected
  ::
  ;<  ~  bind:m  (wait ~m1)
  ;<  mos=(list move)  bind:m  (call ~[/http-blah] %cancel-request ~)
  =/  mov-1
    (ex-rest /channel/heartbeat/'0123456789abcdef' :(add ~1111.1.2 ~m3 ~s20))
  =/  mov-2
    (ex-wait /channel/timeout/'0123456789abcdef' :(add ~1111.1.2 ~m4 ~h12))
  (expect-moves mos mov-1 mov-2 ~)
::
++  test-channel-second-get-updates-timer
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ;<  ~  bind:m  (wait ~m1)
  ::  perform another poke to a different app
  ::
  ::    Since we haven't connected with a GET, the old timer should be canceled
  ::    and a new one should be set.
  ::
  ;<  mos=(list move)  bind:m
    %^  put  '/~/channel/0123456789abcdef'  ~
    '''
    [{"action": "poke",
      "id": 2,
      "ship": "nul",
      "app": "eight",
      "mark": "a",
      "json": 9}]
    '''
  =/  wire  /channel/poke/'0123456789abcdef'/'2'
  ;<  mov-1=$-(move tang)  bind:m
    (ex-gall-deal wire ~nul %eight %poke-as %a %json !>([%n '9']))
  ;<  mov-2=$-(move tang)  bind:m
    (make-ex-resp [204 ~] ~)
  =/  mov-3  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.00.00)
  =/  mov-4  (ex-wait /channel/timeout/'0123456789abcdef' ~1111.1.2..12.01.00)
  (expect-moves mos mov-1 mov-2 mov-3 mov-4 ~)
::
++  test-channel-unsubscribe-stops-events
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ;<  ~  bind:m  (wait ~m1)
  ::  poke gets a success message
  ::
  =/  wire  /channel/poke/'0123456789abcdef'/'0'
  ;<  mos=(list move)  bind:m  (take wire ~[/http-blah] %gall %unto %poke-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  subscription gets a success message
  ::
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mos=(list move)  bind:m
    (take wire ~[/http-blah] %gall %unto %watch-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  sending an unsubscribe sends an unsubscribe to gall
  ::
  ;<  mos=(list move)  bind:m
    %^  put  '/~/channel/0123456789abcdef'  ~
    '''
    [{"action": "unsubscribe",
      "id": 2,
      "subscription": 1}
    ]
    '''
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mov-1=$-(move tang)  bind:m
    (ex-gall-deal wire ~nul %two %leave ~)
  ;<  mov-2=$-(move tang)  bind:m  (make-ex-resp [204 ~] ~)
  =/  mov-3  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.00.00)
  =/  mov-4  (ex-wait /channel/timeout/'0123456789abcdef' ~1111.1.2..12.03.00)
  (expect-moves mos mov-1 mov-2 mov-3 mov-4 ~)
::
++  test-channel-double-subscription-works
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ;<  ~  bind:m  (wait ~m1)
  ::  poke gets a success message
  ::
  =/  wire  /channel/poke/'0123456789abcdef'/'0'
  ;<  mos=(list move)  bind:m  (take wire ~[/http-blah] %gall %unto %poke-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  subscription gets a success message
  ::
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mos=(list move)  bind:m
    (take wire ~[/http-blah] %gall %unto %watch-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  now make a second subscription from the client on the same path
  ::
  =.  req-id  1  ::  maintain duct for sub-2
  ;<  mos=(list move)  bind:m
    %^  put  '/~/channel/0123456789abcdef'  ~
    '''
    [{"action": "subscribe",
      "id": 2,
      "ship": "nul",
      "app": "two",
      "path": "/one/two/three"}
    ]
    '''
  =/  wire  /channel/subscription/'0123456789abcdef'/'2'/~nul/two/~nul
  ;<  mov-1=$-(move tang)  bind:m
    (ex-gall-deal wire ~nul %two %watch /one/two/three)
  ;<  mov-2=$-(move tang)  bind:m  (make-ex-resp [204 ~] ~)
  =/  mov-3  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.00.00)
  =/  mov-4  (ex-wait /channel/timeout/'0123456789abcdef' ~1111.1.2..12.03.00)
  ::  subscription gets 2 results
  ::
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '1'] [%n '2'] ~])]
    (take wire ~[/http-blah] %gall %unto %fact cage)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'2'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '1'] [%n '2'] ~])]
    (take wire ~[/http-blah/[(scot %ud req-id)]] %gall %unto %fact cage)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  open up the channel
  ::
  ;<  now=@da  bind:m  get-now
  =/  mov-1  (ex-wait /channel/heartbeat/'0123456789abcdef' (add now ~s20))
  ;<  mov-2=$-(move tang)  bind:m
    %+  make-ex-channel-resp  ~
    '''
    id: 0
    data: {"ok":"ok","id":0,"response":"poke"}

    id: 1
    data: {"ok":"ok","id":1,"response":"subscribe"}

    id: 2
    data: {"json":[1,2],"id":1,"response":"diff"}

    id: 3
    data: {"json":[1,2],"id":2,"response":"diff"}


    '''
  ::  opening the channel cancels the timeout timer
  ::
  =/  mov-3  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.03.00)
  ;<  mos=(list move)  bind:m
    (get '/~/channel/0123456789abcdef' ~)
  ;<  ~  bind:m  (expect-moves mos mov-1 mov-2 mov-3 ~)
  ::  we can close the first channel without closing the second
  ::
  =.  req-id  0  ::  maintain duct for sub-1
  ;<  mos=(list move)  bind:m
    %^  put  '/~/channel/0123456789abcdef'  ~
    '''
    [{"action": "unsubscribe",
      "id": 3,
      "subscription": 1}
    ]
    '''
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mov-1=$-(move tang)  bind:m  (ex-gall-deal wire ~nul %two %leave ~)
  ;<  mov-2=$-(move tang)  bind:m  (make-ex-resp [204 ~] ~)
  ;<  ~  bind:m  (expect-moves mos mov-1 mov-2 ~)
  ::  gall responds on the second subscription.
  ::
  ::    This just tests that closing one of the two subscriptions doesn't
  ::    unsubscribe to the other.
  ::
  =.  req-id  1  ::  maintain duct for sub-2
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'2'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '1'] [%n '2'] ~])]
    (take wire ~[/http-blah/[(scot %ud req-id)]] %gall %unto %fact cage)
  =/  mov-1
    %-  ex-continue-response  :_  %.n  :-  ~
    %-  as-octs:mimes:html
    '''
    id: 4
    data: {"json":[1,2],"id":2,"response":"diff"}


    '''
  (expect-moves mos mov-1 ~)
::
++  test-prune-events
  =/  q=(qeu [id=@ud @ud channel-event:eyre])  ~
  =.  q  (~(put to q) [0 0 *channel-event:eyre])
  =.  q  (~(put to q) [1 0 *channel-event:eyre])
  =.  q  (~(put to q) [2 0 *channel-event:eyre])
  =.  q  (~(put to q) [3 1 *channel-event:eyre])
  =.  q  (~(put to q) [4 1 *channel-event:eyre])
  ::
  =^  a  q  (prune-events:eyre-gate q 3)
  ::
  %+  expect-eq
    !>
    :-  (~(gas by *(map @ud @ud)) ~[0^3 1^1])
    [~ [4 1 *channel-event:eyre]]
  !>([a ~(top to q)])
::
++  test-subtract-acked-events
  =/  a  (~(gas by *(map @ud @ud)) ~[0^3 1^1])
  =/  u  (~(gas by *(map @ud @ud)) ~[0^4 2^1])
  =/  e  (~(gas by *(map @ud @ud)) ~[0^1 2^1])
  =/  r  (subtract-acked-events:eyre-gate a u)
  (expect-eq !>(e) !>(r))
::
++  test-channel-sends-unacknowledged-events-on-reconnection
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ;<  ~  bind:m  (wait ~m1)
  ::  poke gets a success message
  ::
  =/  wire  /channel/poke/'0123456789abcdef'/'0'
  ;<  mos=(list move)  bind:m  (take wire ~[/http-blah] %gall %unto %poke-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  subscription gets a success message
  ::
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mos=(list move)  bind:m
    (take wire ~[/http-blah] %gall %unto %watch-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  open the http channel
  ::
  ;<  ~  bind:m  (wait ~m2)
  ;<  now=@da  bind:m  get-now
  =/  heartbeat  (add now ~s20)
  =/  mov-1  (ex-wait /channel/heartbeat/'0123456789abcdef' heartbeat)
  ;<  mov-2=$-(move tang)  bind:m
    %+  make-ex-channel-resp  ~
    '''
    id: 0
    data: {"ok":"ok","id":0,"response":"poke"}

    id: 1
    data: {"ok":"ok","id":1,"response":"subscribe"}


    '''
  ::  opening the channel cancels the timeout timer
  ::
  =/  mov-3  (ex-rest /channel/timeout/'0123456789abcdef' ~1111.1.2..12.00.00)
  ;<  mos=(list move)  bind:m
    (get '/~/channel/0123456789abcdef' ~)
  ;<  ~  bind:m  (expect-moves mos mov-1 mov-2 mov-3 ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  first subscription result gets sent to the user
  ::
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '1'] ~])]
    (take wire ~[/http-blah] %gall %unto %fact cage)
  =/  mov-1
    %-  ex-continue-response  :_  %.n  :-  ~
    %-  as-octs:mimes:html
    '''
    id: 2
    data: {"json":[1],"id":1,"response":"diff"}


    '''
  ;<  ~  bind:m  (expect-moves mos mov-1 ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  the client now acknowledges up to event 1
  ::
  ;<  mos=(list move)  bind:m
    %^  put-2  '/~/channel/0123456789abcdef'  ~
    '''
    [{"action": "ack",
      "event-id": 1}
    ]
    '''
  ;<  ex-rs=$-(move tang)  bind:m
    (%*(. make-ex-resp duct [/http-put-request]~) [204 ~] ~)
  ;<  ~  bind:m  (expect-moves mos ex-rs ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  the client connection is detected to be broken
  ::
  ;<  mos=(list move)  bind:m  (call ~[/http-blah] %cancel-request ~)
  =/  mov-1  (ex-rest /channel/heartbeat/'0123456789abcdef' heartbeat)
  =/  mov-2
    (ex-wait /channel/timeout/'0123456789abcdef' :(add ~1111.1.2 ~m6 ~h12))
  ;<  ~  bind:m  (expect-moves mos mov-1 mov-2 ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  another subscription result while the user is disconnected
  ::
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '2'] ~])]
    (take wire ~[/http-blah] %gall %unto %fact cage)
  ;<  ~  bind:m  (expect-moves mos ~)
  ;<  ~  bind:m  (wait ~m1)
  ::  the client now retries to connect
  ::
  ::    Because the client has acknowledged up to event 1, we should start the connection by
  ::    resending events 2 and 3.
  ::
  ;<  now=@da  bind:m  get-now
  =/  heartbeat  (add now ~s20)
  =/  mov-1  (ex-wait /channel/heartbeat/'0123456789abcdef' heartbeat)
  ;<  mov-2=$-(move tang)  bind:m
    %+  make-ex-channel-resp  ~
    '''
    id: 2
    data: {"json":[1],"id":1,"response":"diff"}

    id: 3
    data: {"json":[2],"id":1,"response":"diff"}


    '''
  =/  mov-3
    (ex-rest /channel/timeout/'0123456789abcdef' :(add ~1111.1.2 ~m6 ~h12))
  ;<  mos=(list move)  bind:m
    (get '/~/channel/0123456789abcdef' ~)
  (expect-moves mos mov-1 mov-2 mov-3 ~)
::
++  test-channel-subscription-clogged
  %-  eval-mare
  =/  m  (mare ,~)
  ;<  ~  bind:m  perform-init-start-channel
  ::TODO  also test that if we get a bunch within +clog-timeout, it doesn't
  ::      clog the channel yet
  ;<  ~  bind:m  (wait (add ~s1 clog-timeout:eyre-gate))
  ::  subscription gets a success message
  ::
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mos=(list move)  bind:m
    (take wire ~[/http-blah] %gall %unto %watch-ack ~)
  ;<  ~  bind:m  (expect-moves mos ~)
  ::  opens the http channel
  ::
  ;<  tested-elsewhere=(list move)  bind:m
    (get '/~/channel/0123456789abcdef' ~)
  ::  user gets sent multiple subscription results
  ::
  =/  max=@ud  clog-threshold:eyre-gate
  =/  cur=@ud  0
  |-  ^-  form:m
  =*  loop-fact  $
  ?.  =(cur max)
    ;<  tested-elsewhere=(list move)  bind:m
      =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
      =/  =cage  [%json !>(`json`[%a [%n '1'] ~])]
      (take wire ~[/http-blah] %gall %unto %fact cage)
    loop-fact(cur +(cur))
  ::  the next subscription result should trigger a clog
  ::
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '1'] ~])]
    (take wire ~[/http-blah] %gall %unto %fact cage)
  =/  mov-1
    %-  ex-continue-response  :_  %.n  :-  ~
    %-  as-octt:mimes:html
    """
    id: {((d-co:co 1) +(clog-threshold:eyre-gate))}
    data: \{"json":[1],"id":1,"response":"diff"}


    """
  =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
  ;<  mov-2=$-(move tang)  bind:m
    (ex-gall-deal wire ~nul %two %leave ~)
  =/  mov-3
    %-  ex-continue-response  :_  %.n  :-  ~
    %-  as-octt:mimes:html
    """
    id: {((d-co:co 1) (add 2 clog-threshold:eyre-gate))}
    data: \{"id":1,"response":"quit"}


    """
  ;<  ~  bind:m  (expect-moves mos mov-1 mov-2 mov-3 ~)
  ::  subsequent subscription updates, which might have gotten sent out during
  ::  the same event in which a clog triggered, should be silently ignored
  ::
  ;<  mos=(list move)  bind:m
    =/  wire  /channel/subscription/'0123456789abcdef'/'1'/~nul/two/~nul
    =/  =cage  [%json !>(`json`[%a [%n '1'] ~])]
    (take wire ~[/http-blah] %gall %unto %fact cage)
  (expect-moves mos ~)
::
::  tests: authentication with 'authenticated' header
++  test-header-authentication
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  perform-authentication
  ::
  ;<  ~  bind:m  (connect %app %desk /app ~)
  ;<  ~  bind:m  (do-holm %desk '/app' &)
  ::  clear out the sesh so that we don't send a cookie,
  ::  then request our name while passing in header auth with the same token
  ::
  ;<  t=@t  bind:m  get-token
  ;<  ~     bind:m  |=(=state [%& ~ state(sesh ~)])
  ;<  mos=(list move)  bind:m
    =/  headers
      :~  ['host' 'desk.localhost']
          ['authorization' (cat 3 'Bearer ' t)]
      ==
    (get '/~/name' headers)
  ?.  ?=([[* %give %response %start * * %.y] ~] mos)
    (fail:m [leaf+"expected %response, got: {<mos>}" ~])
  =/  name=(unit @p)
    (slaw %p `@t`q:(need data.http-event.p.card.i.mos))
  (try (expect-eq !>(`~nul) !>(name)))
::
::  +test-invalid-header-auth-ignore-cookie: invalid auth header should
::  prevent cookie-based authentication
::
++  test-invalid-header-auth-ignore-cookie
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  perform-authentication
  ::
  ;<  ~  bind:m  (connect %app %desk /app ~)
  ;<  ~  bind:m  (do-holm %desk '/app' &)
  ::
  ;<  mos=(list move)  bind:m
    =/  headers
    :~  ['host' 'desk.localhost']
        ['authorization' 'Basic foo']
    ==
    (get '/~/name' headers)
  =/  ex-rs   (ex-response [401 ~] `(as-octs:mimes:html 'invalid auth: invalid. refreshing...'))
  (expect-moves mos ex-rs ~)
::
::  tests: subdomain handling
::
::  +test-unknown-domain: unknown domain must receive 421 response
::
++  test-unknown-domain
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  mos=(list move)  bind:m
    (get '/~/name' ~['host'^'foo.bar'])
  =/  body  `(as-octs:mimes:html 'bad host')
  ;<  ~  bind:m  (expect-moves mos (ex-response [421 ~] body) ~)
  ::
  ;<  mos=(list move)  bind:m
    (call ~[/set-turf] [%rule %turf %put ['bar' 'foo' ~]])
  ::
  ;<  mos=(list move)  bind:m
    (get '/~/name' ~['host'^'foo.bar'])
  =/  body  `(as-octs:mimes:html (scot %p g-name))
  (expect-moves mos (ex-response [200 ~] body) ~)
::  +test-eyre-bindings: eyre-backed "bindings" should be
::  accessible on root and subdomains
::
++  test-eyre-bindings
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app1 %desk /app1 ~)
  ::
  ;<  mos=(list move)  bind:m  (get '/~/name' ~)
  =/  body   `(as-octs:mimes:html (scot %p g-name))
  =/  ex-res  (ex-response [200 ~] body)
  ;<  ~  bind:m
    (expect-moves mos ex-res ~)
  ::  subdomain GET request goes through holm flow
  ::  before it gets response from eyre binding
  ::
  ;<  ~  bind:m  (do-holm %desk '/~/name' |)
  ;<  mos=(list move)  bind:m
    (get '/~/name' ~['host'^'desk.localhost'])
  (expect-moves mos ex-res ~)
::  +test-desk-bindings: desk-backed bindings should be
::  accessible only on the appropriate subdomain
::
++  test-desk-bindings
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app %desk /app ~)
  ;<  ~  bind:m  (wait ~d1)
  ::  request to a desk binding on a different desk subdomain
  ::  redirected to the correct desk subdomain
  ::
  ;<  mos=(list move)  bind:m  (get '/app' 'host'^'foo.localhost' ~)
  =/  ex-res  (ex-response [307 ~['location'^'//desk.localhost/app']] ~)
  ;<  ~  bind:m  (expect-moves mos ex-res ~)
  ::  request to a desk binding on a root
  ::  redirected to the correct desk subdomain
  ::
  ;<   mos=(list move)  bind:m  (get '/app' 'host'^'localhost' ~)
  (expect-moves mos ex-res ~)
::  +test-base-bindings: %base desk bindings should be accessible
::  only on root domain, base.domain/ must redirect to domain/
::
++  test-base-bindings
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app %base /app ~)
  ;<  ~  bind:m  (wait ~d1)
  ::
  ;<  mos=(list move)  bind:m  (get '/app' 'host'^'foo.localhost' ~)
  =/  ex-res  (ex-response [307 ~['location'^'//localhost/app']] ~)
  ;<  ~  bind:m  (expect-moves mos ex-res ~)
  ::
  ;<  mos=(list move)  bind:m  (get '/app' 'host'^'base.localhost' ~)
  (expect-moves mos ex-res ~)
::  +test-options-cross-origin: CORS preflight answered by eyre
::
++  test-options-cross-origin
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  ~  bind:m  (connect %app-foo %foo /foo ~)
  ;<  ~  bind:m  perform-authentication
  ;<  ~  bind:m  (do-holm %foo '/foo' &)
  =.  verify-headers  &
  ::  cross-subdomain GET request allowed, no credentials (%drop)
  ::
  =/  origin  'https://bar.localhost'
  ;<  mos=(list move)  bind:m
    =/  headers
      :~  'origin'^origin
          'access-control-request-method'^'GET'
          'access-control-request-headers'^'content-type'
          'sec-fetch-site'^'same-site'
          'sec-fetch-mode'^'cors'
      ==
    %+  call-request  ~[/http-blah]
    [%'OPTIONS' '/foo' headers ~]
  =/  ex-headers
    :~  'eyre-auth-info'^'read=none; tag=drop; tmp=none'
        'access-control-allow-origin'^origin
        'access-control-allow-methods'^'GET'
        'access-control-allow-headers'^'content-type'
    ==
  ;<  ~  bind:m  (expect-moves mos (ex-response [200 ex-headers] ~) ~)
  ::  cross-subdomain POST, rejected
  ::
  ;<  mos-2=(list move)  bind:m
    =/  headers
      :~  'origin'^origin
          'access-control-request-method'^'POST'
          'sec-fetch-site'^'same-site'
          'sec-fetch-mode'^'cors'
      ==
    %+  call-request  ~[/http-blah]
    [%'OPTIONS' '/foo' headers ~]
  ;<  ~  bind:m  (expect-moves mos-2 (ex-response [403 ~] ~) ~)
  ::  same-origin POST, allowed with credentials (%respect)
  ::
  ;<  mos-3=(list move)  bind:m
    =/  headers
      :~  'origin'^'https://foo.localhost'
          'access-control-request-method'^'POST'
          'sec-fetch-site'^'same-origin'
          'sec-fetch-mode'^'cors'
      ==
    %+  call-request  ~[/http-blah]
    [%'OPTIONS' '/foo' headers ~]
  =/  ex-headers-3
    :~  'access-control-allow-origin'^'https://foo.localhost'
        'access-control-allow-methods'^'POST'
        'access-control-allow-credentials'^'true'
    ==
  ;<  ~  bind:m  (expect-moves mos-3 (ex-response [200 ex-headers-3] ~) ~)
  ::  origin null, rejected
  ::
  ;<  mos-4=(list move)  bind:m
    =/  headers
      :~  'origin'^'null'
          'access-control-request-method'^'GET'
          'sec-fetch-mode'^'cors'
      ==
    %+  call-request  ~[/http-blah]
    [%'OPTIONS' '/foo' headers ~]
  (expect-moves mos-4 (ex-response [403 ~] ~) ~)
::
::  tests: bare ip address request handling
::
::  +test-disabled-risk: request must be rejected 421 if
::  bare ip access not enabled
::
++  test-disabled-risk
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  =.  secure  |
  ;<  mos=(list move)  bind:m  (get '/foo' ~['host'^'192.168.1.1'])
  (expect-moves mos (ex-response [421 ~] `(as-octs:mimes:html 'bad host')) ~)
::  NOTE:  should auth=%respect on GET requests from ip if origin is exact or not present.
::  +test-ip-request-holm: request to /~/holm on bare ip must serve 400
::
++  test-ip-request-holm
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  =.  secure  |
  ;<  *  bind:m  (call ~[/set-risk] [%rule %risk &])
  ;<  mos=(list move)  bind:m  (get '/~/holm/jump/foo' ~['host'^'192.168.1.1'])
  =/  ex-rs
    (ex-response (error-page:eyre-gate 400 & '/~/holm/jump/foo' "holm: no domain"))
  (expect-moves mos ex-rs ~)
::  +test-ip-eyre-bindings: requests on bare ip to eyre-backed "bindings"
::  should resolve as intended
::
++  test-ip-eyre-bindings
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  *  bind:m  (call ~[/set-risk] [%rule %risk &])
  =.  secure  |
  ;<  mos=(list move)  bind:m  (get '/~/name' ~['host'^'192.168.1.1'])
  =/  body   `(as-octs:mimes:html (scot %p g-name))
  ;<  ex-rs=$-(move tang)  bind:m
    (make-ex-resp [200 ~['content-type'^'text/plain']] body)
  (expect-moves mos ex-rs ~)
::  +test-ip-agent-binding: requests on bare ip to an agent-handled binding
::  should resolve as intended
::
++  test-ip-agent-binding
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  *  bind:m  (call ~[/set-risk] [%rule %risk &])
  =.  secure  |
  ::  not setting desk for agent binding on bare IP case
  ::  no scope.identity, no provenance
  ::
  ;<  *  bind:m  (call ~[/app1] [%connect /app %app1])
  ;<  ~  bind:m  (wait ~d1)
  =/  headers=header-list:http  ~['host'^'192.168.1.1']
  ;<  mos=(list move)  bind:m  (get '/app' headers)
  ;<  mov-1=$-(move tang)  bind:m
    %^  ex-gall-deal  /watch-response/[eyre-id]  g-name
    [%app1 %watch /http-response/[eyre-id]]
  ;<  mov-2=$-(move tang)  bind:m
    =/  response  !>([eyre-id %.n %.n [%ipv4 .192.168.1.1] [%'GET' '/app' headers ~]])
    %^  ex-gall-deal  /run-app-request/[eyre-id]  g-name
    [%app1 %poke %handle-http-request response]
  (expect-moves mos mov-1 mov-2 ~)
::  +test-ip-login-redirect: POST request to /~/login
::  should ignore 'desk' query param when constructing response
::  and not redirect to /~/holm
::
++  test-ip-login-empty-desk-param
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  *  bind:m  (call ~[/set-risk] [%rule %risk &])
  =.  secure  |
  ;<  mos=(list move)      bind:m
    =/  headers
      :~  'host'^'192.168.1.1'
          'origin'^'http://192.168.1.1'
      ==
    =/  body
      'password=lidlut-tabwed-pillex-ridrup&desk=bar&redirect=/foo'
    (post '/~/login' headers body)
  ;<  ~                     bind:m  (set-guest [%.n ~])
  ;<  ex-ses=$-(move tang)  bind:m  ex-sessions
  ;<  t=@t                  bind:m  get-token
  ;<  ex-rs=$-(move tang)   bind:m
    (make-ex-resp [303 'location'^'/foo' ~] `(as-octs:mimes:html t))
  (expect-moves mos ex-ses ex-rs ~)
::  +test-ip-scoped-session: session created while using bare ip
::  must have a root scope
::
++  test-ip-scoped-session
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ;<  *  bind:m  (call ~[/set-risk] [%rule %risk &])
  =.  secure  |
  ::
  ;<  mos=(list move)  bind:m
    =/  headers
      :~  'host'^'192.168.1.1'
          'origin'^'http://192.168.1.1'
      ==
    =/  body  'password=lidlut-tabwed-pillex-ridrup'
    (post '/~/login' headers body)
  ;<  ~        bind:m  (set-guest [%.n ~])
  ;<  mos-name=(list move)  bind:m  (get '/~/name' ~['host'^'192.168.1.1'])
  =/  name=(unit @p)
    ?.  ?=([[* %give %response %start * * %.y] ~] mos-name)  ~
    (slaw %p q:(need data.http-event.p.card.i.mos-name))
  ?^  fail=(expect-eq !>(`~nul) !>(name))  (fail:m fail)
  ::
  ;<  tok=@t  bind:m  get-token
  ;<  sesh=(unit session:eyre)  bind:m
    (get-session (slav %uv tok))
  ?~  sesh    (fail:m 'missing session' ~)
  (try (expect-eq !>([%& ~]) !>(scopes.u.sesh)))
::
::  +test-holm-redirect-bug: testing for a bug case where
::  upon request to cache entry subdomain cookie being
::  overwritten by guest cookie from browser request
++  test-holm-redirect-bug
  %-  eval-mare
  =/  m  (mare ,~)
  ^-  form:m
  ;<  ~  bind:m  perform-init-wo-timer
  ;<  ~  bind:m  perform-born
  ::  authenticate on root
  ;<  ~  bind:m  perform-authentication
  ::  create cache entry on subdomain
  ;<  mos=(list move)  bind:m
    (call ~[/cache/foo] [%set-response %desk '/foo/bar' `[& %payload [200 ['content-type' 'text/html']~] `(as-octs:mimes:html 'hi')]])
  ;<  ~  bind:m
    %-  try
    %+  expect-eq
      !>([[duct=~[/unix] %give %grow /cache/1/~~~2f.foo~2f.bar] ~])
    !>(mos)
  ::  send request to cache entry
  ;<  ~  bind:m  (set-subdomain `%desk)
  ;<  mos=(list move)  bind:m
    (get '/foo/bar' ~['host'^'desk.localhost'])
  ;<  ~  bind:m
    =/  headers
      :~  'cache-control'^'no-store'
          'location'^'//localhost/~/holm/sink/desk/foo/bar'
      ==
    (expect-moves mos (ex-response [303 headers] ~) ~)
  ::  fetch icon
  ::
  ;<  *  bind:m  (get '/favicon.ico' ~['host'^'desk.localhost'])
  ::  proceed with redirect to holm flow
  ::
  ;<  ~  bind:m  (holm-sink %desk '/foo/bar' &)
  ;<  ~  bind:m  (holm-gain %desk '/foo/bar' &)
  ::  redirect back to cache entry
  ::
  ;<  mos=(list move)  bind:m
    (get '/foo/bar' ~['host'^'desk.localhost'])
  ::  REVIEW: cache entry does not append 'content-length' headers
  ;<  ex-rs=$-(move tang)  bind:m
    (make-ex-resp [200 ['content-type' 'text/html']~] `(as-octs:mimes:html 'hi'))
  (expect-moves mos ex-rs ~)
--
