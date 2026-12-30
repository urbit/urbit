/-  *dice
/+  *test, dice, naive, *naive-transactions
::
|%
::  +run: sponsor index after a list of L1 logs, starting from nothing
::
++  run
  |=  logs=(list event-log:naive)
  ^-  sponsors
  =|  nas=^state:naive
  =|  =indices
  |-  ^-  sponsors
  ?~  logs  spo.indices
  =/  cache=points:naive  points.nas
  =^  effects  nas
    (%*(. naive lac |) verifier 1.337 nas 0 %log i.logs)
  =.  indices
    =<  indices
    (point-effects:dice effects cache points.nas indices)
  $(logs t.logs)
::
++  log
  |=  [name=@ux topics=(list @)]
  ^-  event-log:naive
  [*@ux *@ux name topics]
::
++  owned
  |=  =ship
  (log owner-changed:log-names:naive ship 0x1234 ~)
::
++  request
  |=  [=ship to=ship]
  (log escape-requested:log-names:naive ship to ~)
::
++  accept
  |=  [=ship by=ship]
  (log escape-accepted:log-names:naive ship by ~)
::
++  detach
  |=  [=ship from=ship]
  (log lost-sponsor:log-names:naive ship from ~)
::  +spawned: ~bud and ~wes are galaxies, ~marbud is a star of ~bud
::
++  spawned  `(list event-log:naive)`~[(owned ~bud) (owned ~wes) (owned ~marbud)]
::
++  entry
  |=  [residents=(list ship) requests=(list ship)]
  ^-  [residents=(set ship) requests=(set ship)]
  [(silt residents) (silt requests)]
::
++  check
  |=  [expected=(list [ship (set ship) (set ship)]) logs=(list event-log:naive)]
  %+  expect-eq
    !>  `sponsors`(~(gas by *sponsors) expected)
  !>  (run (weld spawned logs))
::
++  test-spawn
  (check ~[[~bud (entry ~[~marbud] ~)]] ~)
::
++  test-accept-same-sponsor
  %+  check  ~[[~bud (entry ~[~marbud] ~)]]
  ~[(accept ~marbud ~bud)]
::
++  test-accept-same-sponsor-with-request
  %+  check  ~[[~bud (entry ~[~marbud] ~)]]
  ~[(request ~marbud ~bud) (accept ~marbud ~bud)]
::
++  test-detach-and-rejoin
  %+  check  ~[[~bud (entry ~[~marbud] ~)]]
  ~[(detach ~marbud ~bud) (request ~marbud ~bud) (accept ~marbud ~bud)]
::
++  test-change-sponsor
  %+  check  ~[[~bud (entry ~ ~)] [~wes (entry ~[~marbud] ~)]]
  ~[(request ~marbud ~wes) (accept ~marbud ~wes)]
::  a new request replaces the open one, without a cancel event
::
++  test-request-replaced
  %+  check  ~[[~bud (entry ~[~marbud] ~)] [~wes (entry ~ ~)] [~nec (entry ~ ~[~marbud])]]
  ~[(owned ~nec) (request ~marbud ~wes) (request ~marbud ~nec)]
::
::  ~wes has no entry in the index when it accepts
::
++  test-accept-no-entry
  %+  check  ~[[~bud (entry ~ ~)] [~wes (entry ~[~marbud] ~)]]
  ~[(accept ~marbud ~wes)]
--
