::  UIP-0122.  Inspect the compiler's Nock without requiring jet support.
::
/+  *test
|%
++  vial
  %+  ~(mint ut %noun)  %noun
  %-  ream
  '''
  =>  %vial
  =>  ~%  %vial.100  ~  ~
      |%
      ++  version  +
      --
  ~%  %one  +  ~
  |%
  ++  inc
    ~/  %inc
    |=  a=@
    +(a)
  --
  '''
::
++  test-wild
  =/  lib  .*(~ q:vial)
  =/  pro  (~(mint ut p:vial) %noun (ream '~.  .  (inc 41)'))
  =/  raw  (~(mint ut p:vial) %noun (ream '(inc 41)'))
  ?>  ?=([%11 [%wild %1 *] *] q.pro)
  =/  regs  ;;((list [path *]) p.q.p.q.pro)
  =/  root  [~.vial.100 ~]
  =/  one  [%one root]
  =/  inc  [%inc one]
  =/  bat  -:.*(lib -.lib)
  ;:  weld
    (expect !>(=(p.pro p.raw)))
    (expect !>(=(q.q.pro q.raw)))
    (expect !>(=(42 .*(lib q.pro))))
    (expect !>(=(3 (lent regs))))
    (expect !>((lien regs |=([p=path s=*] =([p s] [root & +.lib])))))
    (expect !>((lien regs |=([p=path s=*] =([p s] [one & lib])))))
    (expect !>((lien regs |=([p=path s=*] =([p s] [inc [& | &] bat ~ lib])))))
  ==
::
++  test-wild-scope
  =/  pro  (~(mint ut p:vial) %noun (ream '~.  .  ~.(42 7)'))
  ?>  ?=([%11 [%wild %1 ^] *] q.pro)
  (expect !>(=([11 [%wild 1 ~] 1 7] q.q.pro)))
::
++  entries
  |=  [lib=type src=@t]
  ^-  (list [path *])
  =/  fol  q:(~(mint ut lib) %noun (ream src))
  ?>  ?=([%11 [%wild %1 *] [%1 %42]] fol)
  ;;((list [path *]) p.q.p.fol)
::
++  paths
  |=  [lib=type src=@t]
  ^-  (list path)
  (turn (entries lib src) |=([p=path *] p))
::
++  test-wild-declarations
  ::  The outer cast leaves no trace of the intermediate core in
  ::  the result type.  Both placements must retain its declaration.
  =/  pro
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    =>  %root
    ~%  %root  ~  ~
    |%
    ++  inside
      =<  $
      ~%  %inner  +  ~
      |.  ^-  @  11
    ++  outside
      ^-  @
      =<  $
      ~%  %outer  +  ~
      |.  12
    ++  nested
      ^-  @
      =<  $
      ~%  %first  +  ~
      |.
      =<  $
      ~%  %second  +  ~
      |.
      =<  $
      ~%  %third  +  ~
      |.  13
    --
    '''
  =/  got  (paths p.pro '~.  .  42')
  =/  want=(list path)
    :~  /root  /inner/root  /outer/root
        /first/root  /second/first/root  /third/second/first/root
    ==
  =/  run  q:(~(mint ut p.pro) %noun (ream '[inside outside nested]'))
  ::  The traps have no sample.  Their sockets must cover the entire
  ::  core, including the root battery and its payload.
  =/  lib  .*(~ q.pro)
  =/  fol  q:(~(mint ut p.pro) %noun (ream '~.  .  42'))
  ?>  ?=([%11 [%wild %1 *] *] fol)
  =/  regs  ;;((list [path *]) p.q.p.fol)
  ;:  weld
    (expect !>(=([11 12 13] .*(lib run))))
    (expect !>(=((sort want aor) (sort got aor))))
    (expect !>((lien regs |=([p=path s=*] =([p s] [/outer/root & [1 12] lib])))))
    (expect !>((lien regs |=([p=path s=*] =([p s] [/inner/root & [1 11] lib])))))
    ::  Computing a scalar selector does not select the enclosing core.
    (expect !>(=(~ (paths p.pro '~.  nested  42'))))
    (expect !>(=(got (paths p.pro '~.  [. .]  42'))))
  ==
::
++  test-wild-parents
  ::  Include declarations in this hierarchy, even if discarded.
  ::  Exclude independent roots, missing parents and nested scopes.
  =/  pro
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    =>  %root
    ~%  %root  ~  ~
    |%
    ++  context
      =/  other  =>  %other  ~%  %root  ~  ~  |%  ++  x  14  --
      =<  $
      ~%  %local  +>  ~
      |.  15
    ++  sample
      =/  call  ~/  %temp  |*  a=*  16
      =/  other  =>  %other  ~%  %other  ~  ~  |%  ++  y  17  --
      (call other)
    ++  discard
      =/  unused  ~%  %child  +  ~  |.  18
      19
    ++  construct
      ^-  @
      =<  $
      ~%  %trap  +>  ~
      =/  unused  ~%  %setup  +  ~  |.  23
      |.  24
    ++  orphan
      =+  20
      =<  $
      ~%  %orphan  +  ~
      |.  21
    ++  scoped
      ~.  42
      =<  $
      ~%  %private  +  ~
      |.  22
    --
    '''
  =/  got  (paths p.pro '~.  .  42')
  =/  want=(list path)
    :~  /root  /local/root  /temp/root  /child/root
        /trap/root  /setup/root
    ==
  (expect !>(=((sort want aor) (sort got aor))))
::
++  test-wild-select
  ::  Compare the complete clue, including sockets.  Only the returned
  ::  value contributes registrations, even if a wet call edits a face
  ::  that used to contain a registered core.
  =/  env
    %+  ~(mint ut [%face %need -:!>(need)])  %noun
    %-  ream
    '''
    =/  lib  =>  %lib  ~%  %lib  ~  ~  |%  ++  x  11  --
    =/  alt  =>  %alt  ~%  %alt  ~  ~  |%  ++  y  22  --
    =/  box  =>  %plain  |%  ++  x  42  --
    =/  fst  |*  [a=* b=*]  a
    =/  swap
      |*  [run=* a=* b=*]
      ?@  run  a
      $(run ~, a b)
    =/  wrap  =>  ~  |*  a=*  42
    =/  flag  ^-  ?  &
    .
    '''
  =/  clue
    |=  src=@t
    =/  gen  (ream (rap 3 '~.  ' src '  42' ~))
    =/  fol  q:(~(mint ut p.env) %noun gen)
    ?>  ?=([%11 [%wild %1 *] [%1 %42]] fol)
    p.q.p.fol
  =/  lib  (clue 'lib')
  =/  alt  (clue 'alt')
  =/  both  (clue '[lib alt]')
  ;:  weld
    (expect !>(&(?=(^ lib) ?=(^ alt) !=(lib alt))))
    (expect !>(=(lib (clue '(need [~ lib])'))))
    (expect !>(=(lib (clue '(need [~ (need [~ lib])])'))))
    (expect !>(=(both (clue '[(need [~ lib]) alt]'))))
    (expect !>(=(both (clue '?:(flag (need [~ lib]) alt)'))))
    (expect !>(=(lib (clue '(fst lib alt)'))))
    (expect !>(=(alt (clue '(fst alt lib)'))))
    (expect !>(=(~ (clue '(fst 42 lib)'))))
    (expect !>(=(lib (clue 'wrap(a (need [~ lib]))'))))
    ::  A type refinement preserves the registration.
    (expect !>(=(lib (clue '?@(lib 42 lib)'))))
    (expect !>(=(alt (clue '(swap [~ ~] lib alt)'))))
    (expect !>(=(~ (clue '(swap [~ ~] lib box)'))))
  ==
::
++  test-wild-descent
  ::  64 steps plus the base case exceed the specialization budget
  ::  unless a shrinking component counts as progress.
  =/  env
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    =/  lib  =>  %lib  ~%  %lib  ~  ~  |%  ++  x  11  --
    =/  left   |*  [a=* b=*]      ?@  a  b    $(a +.a)
    =/  right  |*  [a=* b=*]      ?@  b  a    $(b +.b)
    =/  pair   |*  [a=* b=*]      ?@  a  lib  $(a +.a, b +.b)
    =/  deep   |*  [[a=* b=*] c=*]  ?@  a  c  $(a +.a)
    =/  mixed  |*  [a=* b=*]      ?@  a  lib  $(a +.a, b [~ b])
    =/  rev    |*  [a=* b=*]      ?@  b  lib  $(b +.b, a [~ a])
    .
    '''
  =/  seq  (rap 3 '[' (rap 3 (reap 64 '~ ')) '~]' ~)
  =/  run
    |=  src=@t
    q:(~(mint ut p.env) %noun (ream (rap 3 '~.  ' src '  42' ~)))
  =/  ref  (run 'lib')
  ?>  ?=([%11 [%wild %1 ^] [%1 %42]] ref)
  ;:  weld
    (expect !>(=(ref (run (rap 3 '(left ' seq ' lib)' ~)))))
    (expect !>(=(ref (run (rap 3 '(right lib ' seq ')' ~)))))
    (expect !>(=(ref (run (rap 3 '(pair ' seq ' ' seq ')' ~)))))
    (expect !>(=(ref (run (rap 3 '(deep [' seq ' ~] lib)' ~)))))
    %+  expect-fail-message  'wild-specialization'
    |.  (run (rap 3 '(mixed ' seq ' ~)' ~))
    %+  expect-fail-message  'wild-specialization'
    |.  (run (rap 3 '(rev ~ ' seq ')' ~))
  ==
::
++  test-wild-door
  ::  Only the selected library contributes registrations to the gate.
  =/  mint  ~(mint ut p:vial)
  =/  fol  q:(mint %noun (ream '|_  n=@  ++  poke  |=  up=?  ~.  +7..  7  --'))
  =/  door  .*(.*(~ q:vial) fol)
  =/  gate  .*(door -.door)
  (expect !>(=(-.gate q:(mint %noun (ream '~.  .  7')))))
::
++  test-wild-lookup
  ::  Firing an arm must retain its labeled parent, even through a hold.
  ::  Two references to the same core contribute just one registration.
  =/  mint  ~(mint ut p:vial)
  =/  all  (mint %noun (ream '~.  .  7'))
  =/  arm  (mint %noun (ream '~.  inc  7'))
  =/  dup  (mint %noun (ream '~.  [. .]  7'))
  =/  top  (mint %noun (ream '~.  +  7'))
  ;:  weld
    (expect !>(=(all arm)))
    (expect !>(=(all dup)))
    (expect !>(?=([%11 [%wild %1 [* ~]] [%1 %7]] q.top)))
  ==
::
++  test-wild-deferred
  ::  A missing parent would crash if +play or +mull tried to mint it.
  =/  gen  (ream '~%  %child  missing  ~  |%  ++  a  1  --')
  =/  typ  (~(play ut %noun) gen)
  =/  both  (~(mull ut %noun) %noun %noun gen)
  ?>  ?=([%hint [* %wilt %child *] *] typ)
  ?>  ?=([%hint [* %wilt %child *] *] p.both)
  ?>  ?=([%hint [* %wilt %child *] *] q.both)
  =/  par  (ream 'missing')
  ;:  weld
    (expect !>(=(par q.q.p.typ)))
    (expect !>(=(par q.q.p.p.both)))
    (expect !>(=(par q.q.p.q.both)))
    ::  A computable non-slot still compiles for %fast alone.
    (expect-success |.((make '~%  %bad  +(1)  ~  |%  ++  a  1  --')))
  ==
::
++  test-wild-fail
  ;:  weld
    (expect-fail |.((make '=>  ~%  %bad  ~  ~  42  ~.  .  7')))
    %-  expect-fail  |.
    (make '=>  ~%  %bad  +(1)  ~  |%  ++  a  1  --  ~.  .  7')
    %-  expect-fail  |.
    (make '=>  ~  =>  ~%  %bad  +  ~  |%  ++  a  1  --  ~.  .  7')
  ==
::
++  test-wild-cycle
  ::  Only compile the loop.  Forcing the hold even once gives it back.
  =/  gen  (ream '~%  %loop  ~  ~  |-  $')
  =/  mint  ~(mint ut %noun)
  =/  pro  (mint %noun gen)
  =/  raw  (mint %noun ~(open ap gen))
  ?>  ?=([%hint [* %wilt %loop *] [%hold *]] p.pro)
  ;:  weld
    (expect !>(=(raw [q.p.pro q.pro])))
    (expect !>(=(p.raw ~(repo ut p.raw))))
    ::  Never emit a partial clue, even with another valid root.
    %+  expect-fail-message  'wild-cycle'
    |.  (~(mint ut (cell p:vial p.pro)) %noun (ream '~.  .  42'))
    %+  expect-fail-message  'wild-cycle'
    |.  (chain:wild p.pro &)
  ==
::
++  test-wild-alias
  =/  pro
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    =>  %payload
    ~%  %alias  ~  ~
    ~%  %lib  ~  ~
    ~%  %lib  ~  ~
    |%
    ++  x  ~%  %kid  +  ~  |.  11
    --
    '''
  =/  mint  ~(mint ut p.pro)
  =/  all  q:(mint %noun (ream '~.  .  42'))
  ?>  ?=([%11 [%wild %1 *] *] all)
  =/  regs  ;;((list [path *]) p.q.p.all)
  ::  Build the expected core without executing the stacked %fasts.
  ::  Vere's legacy registration audit expects a single name.
  =/  lib  .*(~ (make '=>  %payload  |%  ++  x  ~%  %kid  +  ~  |.  11  --'))
  =/  kid  [[1 11] lib]
  =/  want=(list [path *])
    :~  [/lib & lib]  [/alias & lib]
        [/kid/lib & kid]  [/kid/alias & kid]
    ==
  ;:  weld
    (expect !>(=((sort want aor) (sort regs aor))))
    (expect !>(=(all q:(mint %noun (ream '~.  x  42')))))
    (expect !>(=(all q:(mint %noun (ream '~.  [. x]  42')))))
    %+  expect-fail-message  'wild-conflict'
    |.  (make '=>  %p  =>  ~%  %x  ~  ~  ~%  %x  +  ~  |.  1  ~.  .  42')
  ==
::
++  test-wild-faces
  ::  The child's foo must shadow any foo on the ancestor.  Compare
  ::  ordinary Nock and the entire clue, including the socket masks.
  =/  run
    |=  [outer=@t par=@t]
    =/  src
      %+  rap  3
      :~  '=>  %p  =>  ~%  %base  ~  ~  |.  0  '
          '=>  ~%  %root  +  ~  '  outer  '|.  1  '
          '~%  %kid  '  par  '  ~  ^=  foo  |.  11'
      ==
    =/  pro  (~(mint ut %noun) %noun (ream src))
    [q.pro (entries p.pro '~.  .  42')]
  =/  plain  (run '' '+')
  =/  shadow  (run '^=  foo  ' '+')
  =/  stacked
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    =>  %p
    =>  ~%  %base  ~  ~  |.  0
    =>  ~%  %root  +  ~  ^=  foo  |.  1
    ~%  %alias  +.bar  ~  ^=  bar
    ~%  %kid  +.foo  ~  ^=  foo
    |%  ++  child  ~%  %child  +  ~  |.  11  --
    '''
  =/  got  (entries p.stacked '~.  child:foo:bar  42')
  ;:  weld
    (expect !>(=(plain (run '' '+.foo'))))
    (expect !>(=(shadow (run '^=  foo  ' '+.foo'))))
    %-  expect
    !>  %+  lien  +.plain
        |=  [p=path s=*]
        =([p s] [/kid/root/base & [1 11] [1 1] [1 0] %p])
    (expect !>(=(got (entries p.stacked '~.  .  42'))))
    (expect !>((lien got |=([p=path *] =(p /child/kid/root/base)))))
    (expect !>((lien got |=([p=path *] =(p /child/alias/root/base)))))
  ==
::
++  test-wild-fork
  =/  run
    |=  src=@t
    =/  pro  (~(mint ut [%face %flag bool]) %noun (ream src))
    (entries p.pro '~.  .  42')
  =/  src  '~%  %foo  ~  ~  ?:  flag  =>  %a  |.  11  =>  %b  |.  12'
  =/  outer  (run src)
  =/  inner
    %-  run
    '?:  flag  ~%  %foo  ~  ~  =>  %a  |.  11  ~%  %foo  ~  ~  =>  %b  |.  12'
  =/  child  (run (rap 3 '=>  ' src '  ~%  %bar  +  ~  |.  42' ~))
  =/  want=(list [path *])
    :~  [/foo & [1 11] %a]  [/foo & [1 12] %b]
        [/bar/foo & [1 42] [1 11] %a]  [/bar/foo & [1 42] [1 12] %b]
    ==
  ;:  weld
    (expect !>(=(outer inner)))
    (expect !>(=(2 (lent outer))))
    (expect !>(=((sort want aor) (sort child aor))))
    %+  expect-fail-message  'fast-core'
    |.  (run '~%  %foo  ~  ~  ?:  flag  =>  %a  |.  11  42')
    %+  expect-fail-message  'wild-cycle'
    |.  (run '~%  %foo  ~  ~  ?:  flag  =>  %a  |.  11  |-  $')
  ==
::
++  test-wild-fork-arms
  ::  Check both an arm product and a declaration discarded by the arm.
  =/  run
    |=  body=@t
    =/  src
      %+  rap  3
      :~  '=>  %r  ~%  %r  ~  ~  |%  ++  arm  |=  f=?  '  body  '  --'
      ==
    =/  pro  (~(mint ut %noun) %noun (ream src))
    (sort (paths p.pro '~.  .  42') aor)
  =/  src  '~%  %kid  +15  ~  ?:  f  |.  11  |.  12'
  =/  want  (sort `(list path)`~[/r /kid/r /kid/r] aor)
  ;:  weld
    (expect !>(=(want (run src))))
    (expect !>(=(want (run (rap 3 '=/  x  ' src '  42' ~)))))
    %+  expect-fail-message  'fast-core'
    |.  (run '=/  x  ~%  %kid  +15  ~  ?:  f  |.  11  12  42')
  ==
::
++  test-wild-sharing
  ::  Each step doubles the paths to x.  With faces alone they all
  ::  select one core.  With %mid the two distinct cores at each level
  ::  share a parent and contribute the same socket and lineage.
  =/  build
    |=  [n=@ud step=@t]
    =/  src
      %+  rap  3
      :~  '=/  x  =>  %p  ~%  %root  ~  ~  |.  1  '
          (rap 3 (reap n step))
          '=>  x  ~%  %kid  +  ~  |.  42'
      ==
    p:(~(mint ut [%face %flag bool]) %noun (ream src))
  =/  run
    |=  [n=@ud mid=?]
    ^-  ?
    =/  step
      ?.  mid  '=/  x  ?:  flag  ^=  a  x  ^=  b  x  '
      %+  rap  3
      :~  '=/  x  ?:  flag  =>  ^=  a  x  ~%  %mid  +  ~  |.  2  '
          '=>  ^=  b  x  ~%  %mid  +  ~  |.  2  '
      ==
    =/  typ  (build n step)
    =/  ref  ?:(mid (build n '=/  x  =>  x  ~%  %mid  +  ~  |.  2  ') (build 0 ''))
    =/  regs  (entries typ '~.  .  42')
    =/  par  (~(peek ut typ) %free 3)
    =/  res  (ancestry:wild typ & ~)
    ?&  =(regs (entries ref '~.  .  42'))
        =(?:(mid (add n 2) 2) (lent regs))
        =(?:(mid 2 1) (lent (variants:wild par)))
        =(1 (lent (chain:wild typ &)))
        (lte ~(wyt by +.res) (add 3 (mul 4 n)))
    ==
  ::  Even discarding duplicates at the end would visit 2^32 paths.
  ;:  weld
    (expect !>((run 4 |)))
    (expect !>((run 4 &)))
    (expect !>((run 32 |)))
    (expect !>((run 32 &)))
  ==
::
++  test-wild-cache
  ::  Same core and selector syntax, different selector scopes.
  =/  par  (ream '+.foo')
  =/  one  p:vial
  ?>  ?=([%hint * [%core *]] one)
  =/  foo  (face %foo one)
  =/  bar  (face %bar one)
  =/  a  (mark:wild %kid par foo)
  =/  b  (mark:wild %kid par bar)
  ::  One shared %one plus two independently scoped %kid labels.
  =/  want=(list type)
    :~  one
        (hint [foo %wilt %kid par] q.one)
        (hint [bar %wilt %kid par] q.one)
    ==
  =/  got  (variants:wild (fork a b ~))
  ::  A local orphan cannot satisfy a later strict parent lookup.
  =/  plain  p:(~(mint ut %noun) %noun (ream '|.  42'))
  =/  soft  (ancestry:wild plain | ~)
  ;:  weld
    (expect !>(=((sort want aor) (sort got aor))))
    (expect !>(=(~ regs.-.soft)))
    %+  expect-fail-message  'wild-parent'
    |.  (ancestry:wild plain & +.soft)
  ==
::
++  test-wild-cached-depth
  ::  Reusing a completed suffix still consumes its full path budget.
  =/  root  p:(~(mint ut %noun) %noun (ream '=>  %root  ~%  %root  ~  ~  |.  1'))
  =/  mid  p:(~(mint ut root) %noun (ream '~%  %mid  +  ~  |.  2'))
  ?>  ?=([%hint * [%core *]] mid)
  =/  typ=type  root
  =/  n=@ud  511
  |-  ^-  tang
  ?:  !=(0 n)  $(n (dec n), typ mid(p.q typ))
  =/  ok  (ancestry:wild typ & ~)
  ;:  weld
    (expect !>(=(512 height.-.ok)))
    %+  expect-fail-message  'wild-depth'
    |.  (ancestry:wild mid(p.q typ) & +.ok)
  ==
::
++  test-wild-selector-depth
  ::  The same completed suffix costs 512 holds from either sibling.
  =/  root  p:(~(mint ut %noun) %noun (ream '=>  %root  ~%  %root  ~  ~  |.  1'))
  =/  n=@ud  512
  =/  typ=type  root
  |-  ^-  tang
  ?:  !=(0 n)  $(n (dec n), typ [%hold typ [%$ 1]])
  =/  other=type  [%hold typ [%$ 1]]
  =/  run  |=(sub=type (entries sub '~.  .  42'))
  ;:  weld
    (expect !>(=((run root) (run (cell typ typ)))))
    (expect-fail-message 'wild-depth' |.((run (cell typ other))))
    (expect-fail-message 'wild-depth' |.((run (cell other typ))))
  ==
::
++  test-wild-selector-cycle
  ::  Every leaf closes over the same active hold.  Share the check
  ::  across siblings even though it depends on that ancestor.
  =/  run
    |=  step=@t
    =/  steps  (rap 3 (reap 32 step))
    =/  gen  (ream (rap 3 '|-  =/  x  $  ' steps 'x' ~))
    =/  pro  (~(mint ut %noun) %noun gen)
    ?>  =(~ (entries p.pro '~.  .  42'))
    ~(bran ut p.pro)
  =/  ref  ~(bran ut %noun)
  ;:  weld
    (expect !>(=(ref (run '=/  x  [x x]  '))))
    (expect !>(=(ref (run '=/  x  [|-(x) |-(=+(0 x))]  '))))
  ==
::
++  test-wild-selector-history
  ::  The longer call reaches the shorter sample after one growing step.
  =/  env
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    =/  lib  =>  %lib  ~%  %lib  ~  ~  |%  ++  x  11  --
    =/  strip
      |*  [a=* b=*]
      ?@  a  lib
      $(a +.a, b [~ b])
    .
    '''
  =/  short  (rap 3 '(strip [' (rap 3 (reap 63 '~ ')) '~] [~ ~])' ~)
  =/  long  (rap 3 '(strip [' (rap 3 (reap 64 '~ ')) '~] ~)' ~)
  =/  run
    |=  [a=@t b=@t]
    (entries p.env (rap 3 '~.  [' a ' ' b ']  42' ~))
  ::  Pad the shorter call with a dry hold to equalize depth.  The
  ::  shared suffix still has a different wet budget on each path.
  =/  mint  ~(mint ut p.env)
  =/  padded=type  [%hold p:(mint %noun (ream short)) [%$ 1]]
  =/  longer  p:(mint %noun (ream long))
  ;:  weld
    (expect !>(=((entries p.env '~.  lib  42') (run short short))))
    (expect-fail-message 'wild-specialization' |.((run short long)))
    (expect-fail-message 'wild-specialization' |.((run long short)))
    %+  expect-fail-message  'wild-specialization'
    |.  (entries (cell padded longer) '~.  .  42')
  ==
::
++  test-wild-label-sharing
  ::  2^32 stacks of labels for one parent.  Compare all sockets and
  ::  descendant paths with a single stack containing every alias.
  =/  build
    |=  [n=@ud same=? control=?]
    ^-  @t
    ?:  =(0 n)  '=>  x  ~%  %kid  +  ~  |.  42'
    =/  step
      ?:  same
        ?:  control  ''
        '=/  x  ?:  flag  ~%  %root  ~  ~  x  ~%  %root  0  ~  x  '
      =/  a  (rap 3 '~%  %a.' (scot %ud n) '  ~  ~  ' ~)
      =/  b  (rap 3 '~%  %b.' (scot %ud n) '  ~  ~  ' ~)
      ?:  control  (rap 3 '=/  x  ' a b 'x  ' ~)
      (rap 3 '=/  x  ?:  flag  ' a 'x  ' b 'x  ' ~)
    (rap 3 step $(n (dec n)) ~)
  =/  make-type
    |=  [same=? control=?]
    =/  src
      %+  rap  3
      :~  '=/  x  =>  %p  ~%  %root  ~  ~  |.  1  '
          (build 32 same control)
      ==
    p:(~(mint ut [%face %flag bool]) %noun (ream src))
  =/  run
    |=  same=?
    =/  typ  (make-type same |)
    =/  par  (~(peek ut typ) %free 3)
    =/  regs  (entries typ '~.  .  42')
    =/  count  ?:(same 1 65)
    ?&  =(regs (entries (make-type same &) '~.  .  42'))
        =(count (lent (variants:wild par)))
        =(+(count) ~(wyt in (select:wild typ)))
        =(count (lent (chain:wild typ &)))
        =((mul 2 count) (lent regs))
    ==
  (weld (expect !>((run &))) (expect !>((run |))))
::
++  test-wild-label-conflict
  ::  Only labels on the same path must agree on the parent axis.
  =/  root  p:(~(mint ut %noun) %noun (ream '=>  %r  ~%  %r  ~  ~  |.  1'))
  =/  kid  p:(~(mint ut root) %noun (ream '|.  2'))
  =/  a  (mark:wild %x (ream '~') kid)
  =/  b  (mark:wild %x (ream '+') kid)
  =/  both  (fork a b ~)
  =/  want=(list [path *])
    :~  [/r & [1 1] %r]  [/x & [1 2] [1 1] %r]  [/x/r & [1 2] [1 1] %r]
    ==
  ;:  weld
    (expect !>(=((sort want aor) (sort (entries both '~.  .  42') aor))))
    %+  expect-fail-message  'wild-conflict'
    |.  (entries (mark:wild %x (ream '~') both) '~.  .  42')
  ==
::
++  test-wild-mutual
  ::  The final arm closes cycles through many different active paths.
  =/  n=@ud  32
  =/  arms
    %+  turn  (gulf 0 (dec n))
    |=  i=@ud
    (rap 3 'a' (scot %ud i) ' ' ~)
  =/  src
    =/  i=@ud  0
    |-  ^-  @t
    =/  j  (scot %ud i)
    ?:  =(+(i) n)
      (rap 3 '++  a' j '  [' (rap 3 arms) '|-(0) |-(1)]  --' ~)
    =/  k  (scot %ud +(i))
    =/  h  (scot %ud (mod (add i 2) n))
    (rap 3 '++  a' j '  [a' k ' a' h ']  ' $(i +(i)) ~)
  =/  pro  (~(mint ut %noun) %noun (ream (rap 3 '=<  a0  |%  ' src ~)))
  ::  Force the precise pass in a sibling or before the component.
  ::  This chain of suspended samples resets its arm counter 64 times.
  =/  base  p:(~(mint ut %noun) %noun (ream '|*  x=*  x'))
  ?>  ?=([%core *] base)
  =/  legal
    |=  t=type
    =/  i=@ud  65
    |-  ^-  type
    ?:  =(0 i)  t
    =/  sub=type  [%core [%cell t %noun] q.base]
    $(t [%hold sub [%$ 6]], i (dec i))
  =/  check  |=(t=type =(~ (entries t '~.  .  42')))
  ::  513 distinct reachable holds, at most 512 on any path.
  =/  d  (sub 511 n)
  =/  typ=type  p.pro
  |-  ^-  tang
  ?:  !=(0 d)  $(d (dec d), typ [%hold typ [%$ 1]])
  ;:  weld
    (expect !>((check typ)))
    (expect !>((check (cell (legal %noun) typ))))
    (expect !>((check (cell typ (legal %noun)))))
    (expect !>((check (legal p.pro))))
    %+  expect-fail-message  'wild-depth'
    |.  (entries [%hold typ [%$ 1]] '~.  .  42')
  ==
::
++  test-wild-shared-wet
  ::  Each layer has two distinct wet calls to the same suffix.
  ::  Repeating the keys in the second half must not enumerate the
  ::  combinations of earlier choices.  Compare the complete clue.
  =/  build
    |=  n=@ud
    ^-  @t
    ?:  =(0 n)  'x'
    =/  m  (scot %ud n)
    %+  rap  3
    :~  '=/  a  |*  y=*  =+  '  m  '  y  '
        '=/  b  |*  z=*  =+  '  m  '  z  '
        '=/  x  [(a x) (b x)]  '  $(n (dec n))
    ==
  =/  run
    |=  n=@ud
    =/  src
      %+  rap  3
      :~  '=/  x  =>  %r  ~%  %r  ~  ~  |.  1  '
          '=/  x  '  (build n)  '  '  (build n)
      ==
    =/  pro  (~(mint ut %noun) %noun (ream src))
    (entries p.pro '~.  .  42')
  (expect !>(=((run 0) (run 16))))
::
++  test-wild-shared-limit
  ::  Specialize the same two pairs of wet arms alternately.  Each
  ::  path may take either side, with 64 calls allowed per arm.
  =/  root  p:(~(mint ut %noun) %noun (ream '=>  %r  ~%  %r  ~  ~  |.  1'))
  =/  cor  p:(~(mint ut %noun) %noun (ream '|*  x=*  x'))
  ?>  ?=([%core *] cor)
  =/  build
    |=  n=@ud
    =/  t=type  root
    |-  ^-  type
    ?:  =(0 n)  t
    =/  sub=type  [%core [%cell t %noun] q.cor]
    =/  wrap
      |=  k=@ud
      ^-  type
      [%hold sub %tsgr [%clhp [%rock %ud k] [%$ 1]] [%$ 14]]
    =/  j  (mul 2 (mod n 2))
    $(n (dec n), t (cell (wrap j) (wrap +(j))))
  =/  run  |=(n=@ud (entries (build n) '~.  .  42'))
  ;:  weld
    (expect !>(=((run 0) (run 128))))
    (expect-fail-message 'wild-specialization' |.((run 129)))
  ==
::
++  test-wild-shared-arm
  ::  Keep labels factored while looking up kid, also through two
  ::  different traps.  The control stacks all aliases on one core.
  =/  build
    |=  [n=@ud how=?(%same %bare %traps %stack)]
    ^-  @t
    ?:  =(0 n)  'x'
    =/  step
      ?:  =(%same how)
        '=/  x  ?:  flag  ~%  %root  ~  ~  x  ~%  %root  0  ~  x  '
      =/  a  (rap 3 '~%  %a.' (scot %ud n) '  ~  ~  ' ~)
      =/  b  (rap 3 '~%  %b.' (scot %ud n) '  ~  ~  ' ~)
      ?:  =(%stack how)  (rap 3 '=/  x  ' a b 'x  ' ~)
      ?:  =(%traps how)
        (rap 3 '=/  x  ?:  flag  ' a '|-(x)  ' b '|-(=+(0 x))  ' ~)
      (rap 3 '=/  x  ?:  flag  ' a 'x  ' b 'x  ' ~)
    (rap 3 step $(n (dec n)) ~)
  =/  run
    |=  [n=@ud how=?(%same %bare %traps %stack)]
    =/  src
      %+  rap  3
      :~  '=/  x  =>  %p  ~%  %root  ~  ~  '
          '|%  ++  kid  ~%  %kid  +  ~  |.  42  --  '
          (build n how)
      ==
    =/  pro  (~(mint ut [%face %flag bool]) %noun (ream src))
    =/  arm  (~(mint ut p.pro) %noun (ream 'kid'))
    ?>  ?=([%hold *] p.arm)
    ?>  =([9 2 0 1] q.arm)
    =/  regs  (entries p.pro '~.  kid  42')
    ?>  =(regs (entries ~(burp ut p.arm) '~.  .  42'))
    regs
  =/  ref  (run 32 %stack)
  ;:  weld
    (expect !>(=(130 (lent ref))))
    (expect !>(=(ref (run 32 %bare))))
    (expect !>(=(ref (run 32 %traps))))
    (expect !>(=((run 0 %bare) (run 32 %same))))
  ==
::
++  test-wild-arm-branches
  ::  Same name, different parent axes on disjoint paths.  A bare
  ::  sibling must still fail strict lookup.  Defer conflicts to ~.
  =/  root  p:(~(mint ut %noun) %noun (ream '=>  %r  ~%  %r  ~  ~  |.  1'))
  =/  src  '|%  ++  leaf  ~%  %leaf  +  ~  |.  42  --'
  =/  kid  p:(~(mint ut root) %noun (ream src))
  =/  a  (mark:wild %x (ream '~') kid)
  =/  b  (mark:wild %x (ream '+') kid)
  =/  both  (fork a b ~)
  =/  bad  (mark:wild %x (ream '~') both)
  =/  run  |=(t=type (entries t '~.  leaf  42'))
  =/  want  (~(gas in (silt (run a))) (run b))
  =/  arm  (~(mint ut bad) %noun (ream 'leaf'))
  ;:  weld
    (expect !>(=([9 2 0 1] q.arm)))
    (expect !>(=(want (silt (run both)))))
    (expect-fail-message 'wild-conflict' |.((run bad)))
    (expect-fail-message 'wild-parent' |.((run (fork a kid ~))))
  ==
::
++  test-wild-arm-burp
  ::  +burp must clean the original selector scopes without erasing
  ::  any label or changing the parent selected through foo.
  =/  root  p:(~(mint ut %noun) %noun (ream '=>  %p  =>  ~%  %base  ~  ~  |.  0  ~%  %root  +  ~  ^=  foo  |.  1'))
  =/  kid  p:(~(mint ut root) %noun (ream '|%  ++  leaf  ~%  %leaf  +  ~  |.  42  --'))
  ?>  ?=([%core *] kid)
  =/  soft  kid(p.r.q [[%half [%full ~] [%full ~]] [1 2]])
  =/  clean  ~(burp ut soft)
  =/  make-type
    |=  [sub=type par=@t]
    =/  sib  (mark:wild %alias (ream '+') kid)
    =/  tag  (mark:wild %kid (ream par) (face %foo sub))
    ?>  ?=([%hint * *] tag)
    =/  both  (fork tag(q kid) sib ~)
    p:(~(mint ut both) %noun (ream 'leaf'))
  =/  check
    |=  t=type
    (entries t '~.  .  42')
  =/  before  (make-type soft '+.foo')
  =/  after  ~(burp ut before)
  =/  ref  (check (make-type clean '+'))
  ;:  weld
    (expect !>(!=(before after)))
    (expect !>(=(after (make-type clean '+.foo'))))
    (expect !>(=(6 (lent ref))))
    (expect !>(=(ref (check before))))
    (expect !>(=(ref (check after))))
  ==
::
++  test-bran-cuts
  ::  Each arm reaches the other before repeating.  A cached cut in
  ::  one branch must not shorten the seminoun of the other branch.
  =/  env
    %+  ~(mint ut %noun)  %noun
    %-  ream
    '''
    |%
    ++  a  [%one b]
    ++  b  [%two a]
    ++  ab  [a b]
    ++  ba  [b a]
    --
    '''
  =/  run
    |=  src=@t
    =/  pro  (~(mint ut p.env) %noun (ream src))
    ~(bran ut p.pro)
  =/  a  (run 'a')
  =/  b  (run 'b')
  ;:  weld
    (expect !>(!=(a b)))
    (expect !>(=((combine:musk a b) (run 'ab'))))
    (expect !>(=((combine:musk b a) (run 'ba'))))
  ==
::
++  test-fast
  ::  Ordinary %fast also accepts a non-core product, as upstream does.
  =/  fol  (make '~%  %vial.100  ~  ~  |%  ++  version  +  --')
  ;:  weld
    (expect !>(=([8 [1 0 3] 11 [%fast 1 [%vial 100] [1 0] ~] 0 1] fol)))
    (expect-success |.((make '~%  %bad  ~  ~  42')))
  ==
::
++  test-wild-parse
  ;:  weld
    (expect !>(=((ream '~.  .  42') (ream '~.(. 42)'))))
    (expect !>(=([1 %foo] (make '~.foo'))))
    (expect !>(=([1 0] (make '~.'))))
  ==
--
