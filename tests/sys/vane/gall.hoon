/+  *test
/=  gall-raw  /sys/vane/gall
::
=/  nec  (gall-raw ~nec)
::
|%
++  time  ~1111.1.1
::  The message crashes if forced. Only an enabled trace for a
::  selected agent should evaluate it.
::
++  test-trace-filters
  ^-  tang
  =/  msg=(trap (each tape tang))  |.(!!)
  =/  only=(set term)  (silt ~[%hood])
  ?>  =(%ok ((trace:nec | %hood ~ msg) %ok))
  ?>  =(%ok ((trace:nec & %dojo only msg) %ok))
  %-  expect-fail
  |.  ((trace:nec & %hood only msg) %ok)
::
::  A fact with no matching subscription leaves the agent unchanged.
::
++  test-missing-subscription
  ^-  tang
  =/  app  ap:mo:(nec time *@uvJ *roof)
  =/  wir=wire  /out/(scot %p ~zod)/hood/1/events
  =/  next  (ap-specific-take:app wir %fact %noun !>(42))
  (expect !>(=(app next)))
::
::  +test-init: test %init
::
++  test-init
  ^-  tang
  ::
  ::
  =/  call-args
    =/  =duct  ~[/init]
    =/  =task:gall  [%init ~]
    [duct task]
  ::
  ::
  =^  moves  nec
    (gall-call nec time *roof call-args)
  (expect-eq !>(moves) !>(*(list move:nec)))
::  +gall-call: have %gall run a +task and assert it produces expected-moves
::
++  gall-call
  |=  $:  nec=_nec
          now=@da
          scry=roof
          call-args=[=duct wrapped-task=(hobo task:gall)]
      ==
  =/  gall-core  (nec now=now eny=`@`0xdead.beef scry=scry)
  (call:gall-core duct.call-args dud=~ wrapped-task.call-args)
--
