::  the compiler's type checks: programs it once took, or refused, wrongly
::
::    each program is source text, compiled against the standard library.
::    +refused: it does not compile. +gives: it compiles, runs, and
::    produces this noun.
::
/+  *test
|%
++  refused
  |=  txt=@t
  ^-  tang
  =/  gen  (ream txt)
  (expect-fail |.((~(mint ut -:!>(..zuse)) %noun gen)))
::
++  gives
  |=  [val=* txt=@t]
  ^-  tang
  =/  pro  (mule |.((slap !>(..zuse) (ream txt))))
  ?:  ?=(%| -.pro)
    ['expected a value - failed' p.pro]
  (expect-eq !>(val) !>(`*`q.p.pro))
::  a cast between cores that refer to each other is compared, not assumed
::
++  test-nest-core-cycle
  %-  refused
  '''
  =>  |%  ++  r  |.(r)  ++  s  |.(%foo)  --
  $:^+(s r)
  '''
::  an axis is read through a recursive type more than one cell down
::
++  test-take-recursive
  ;:  weld
    %+  gives  |
    '''
    =+(a="test" ?~(+>.a & |))
    '''
  ::
    %+  gives  |
    '''
    =+(a=`(list @)`~[1 2 3] ?~(+>.a & |))
    '''
  ::  the test leaves the recursive case in, where a value can be in it
  ::
    %-  refused
    '''
    =>  |%  +$  t  $%([%a n=@ m=*] [%b u=t])  --
    =/  v=t  [%b %a 5 6]
    ?^  +7.v  ^-(%a -.v)  !!
    '''
  ==
::  a name is not read through a recursive case that lacks it
::
++  test-find-recursive-case
  %-  refused
  '''
  =>  |%  +$  t  $%([%a n=@] [%b t])  --
  =/  v=t  [%b %a 5]
  n.v
  '''
::  a test on the product of a loop with no cast
::
++  test-fuse-crop-loop
  ;:  weld
    %+  gives  7
    '''
    =/  n  3
    =/  r  |-  ?:  =(n 0)  [1 2]  ?:  =(n 1)  7  $(n (dec n))
    ?^(r -.r r)
    '''
  ::
    %+  gives  7
    '''
    =/  n  3
    =/  r  |-  ?:  =(n 0)  [1 2]  ?:  =(n 1)  7  $(n (dec n))
    ?@(r r 0)
    '''
  ==
::  a hidden payload is read as a noun, not as a cell or as nothing
::
++  test-peek-hidden-payload
  ;:  weld
    %+  gives  %atom
    '''
    =/  h  ^?  =>  5  |%  ++  a  1  --
    =/  p  +.h
    ?@(p %atom %cell)
    '''
  ::
    %+  gives  %atom
    '''
    =/  h  ^|  =>  5  |%  ++  a  1  --
    =/  p  +.h
    ?@(p %atom %cell)
    '''
  ::
    %+  gives  %atom
    '''
    =/  h  ^&  =>  5  |%  ++  a  1  --
    =/  p  +.h
    ?@(p %atom %cell)
    '''
  ==
--
