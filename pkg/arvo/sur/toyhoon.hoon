::  toyhoon: xx
::
|%
+$  axis  $~(1 @)
::TODO  custom $limb (and $wing) type that doesn't have a silly (unit term) case
::  naty: natural runes
::
::    each of these represents a digraph followed by its "sub runes".
::    later, we will have a type that also has synthetic runes.
::
+$  naty        (naty-xtra ~)
+$  naty-sugar  (naty-xtra sugar)
::
+$  sugar
  $~  [%brcl [%noun `%noun 0] [%noun `%noun 0]]
  $%  [%brcl sam=naty-sugar bod=naty-sugar]
      [%brts sam=mold bod=naty-sugar]
      [%mold =mold]
      [%dbug =pint bod=naty-sugar]
  ==
+$  mold
  $~  [%base %noun]
  $^  [p=mold q=mold]
  $%  [%base ?(%noun %cell %null)]
      [%atom aura=term]
      [%bcts p=term q=mold]
      [%bcmc p=naty-sugar]
      [%bccb p=naty-sugar]
      [%bcpt tom=mold cel=mold]
      [%bccn p=(map @ [=aura mold=$~([%base %noun] mold)])]
      [%bckt cel=mold tom=mold]
      [%bcwt p=(map @ aura)]
      ::TODO  %rock or w/e, constant atoms
      ::TODO  %bcpt, %bccn, %bckt, %bcwt for our $type
      ::TODO  $_, $~, $;
      ::      (could always fall back to $; %= for name references)
      ::TODO  gates, cores, ??
      ::TODO  $>, etc
      [%dbug =pint =mold]
  ==
::
++  naty-xtra
  |$  [xtra]
  $~  [%noun `%noun 0]  ::[%look [&+1]~]
  $^  [$ $]
  $%  ::  nock operations
      ::
      :: [%look =wing]                         ::  %0
      [%noun =type =noun]                      ::  %1
      [%dttr p=$ q=$]                          ::  %2
      [%dtwt p=$]                              ::  %3
      [%dtls p=$]                              ::  %4
      [%dtts p=$ q=$]                          ::  %5
      [%wtcl p=$ q=$ r=$]                      ::  %6
      [%tsgr p=$ q=$]                          ::  %7
      [%tsls p=$ q=$]                          ::  %8
      :: [%pull =axis =$]                      ::  %9
      [%cnts =wing diff=(list (pair wing $))]  ::  %10
      [%sggr tag=$@(@ (pair @ $)) naty=$]      ::  %11
    ::
      ::  hoon constructs
      ::
      [%brcn var=?(%gold %iron %lead) lay=(unit layout) bat=(map term $)]
      [%brpt lay=(unit layout) bat=(map term $)]
    ::
      ::  type operations
      ::
      [%ktls p=$ q=$]
      [%ktts p=term q=$]
      ::[%bccb =$]
      [%wtpt =wing y=$ n=$]
      [%wtcn =wing tom=@ y=$ n=$]
      [%wtkt =wing y=$ n=$]
    ::
      [%xtra xtra]
  ==
::
+$  type  (pair name suit)
+$  name
  $@  ~
  ::  p: is there a name here?
  ::  q: optionally, either:
  ::     %& names underneath us (cell)
  ::     %| battery names & payload names underneath us (core)
  ::TODO  better faces lol
  ::TODO  remove +each
  (pair (unit term) $@(~ (each (dupe name) (pair (map term axis) name))))
  ::TODO  want holds in here
::
+$  suit
  $~  %noun
  $@  $?  %noun
          %void
      ==
  $%  [%atom p=term q=(unit @)]
      [%cell p=suit q=suit]
      ::  .p: current payload suit
      ::  .pay: formal payload suit
      ::TODO  rename .cur and .for ?
      [%core p=suit var=?(%wet ?(%gold %iron %lead)) pay=suit bat=naty]
      [%bcpt tom=suit cel=suit]
      [%bccn p=(map @ [=aura suit=$~(%noun suit)])]  ::NOTE  strange compiler bug
      [%bckt cel=suit tom=suit]
      [%bcwt p=(map @ aura)]
      [%hold p=type q=naty]  ::  ):
  ==
+$  vase  (pair type noun)
::
++  dupe  |$  [a]  (pair a a)
+$  layout  $@(term ?([~ ~] (dupe layout)))
--
