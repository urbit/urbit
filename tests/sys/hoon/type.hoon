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
::  a skipped name is not skipped past a recursive case that has it
::
++  test-find-skip-recursive
  ;:  weld
    %-  refused
    '''
    =>  |%  +$  t  $%([%a n=@] [%b n=@ t])  --
    =/  n  7
    =+  `t`[%b 3 %a 5]
    ^n
    '''
  ::
    %-  refused
    '''
    =>  |%  +$  t  $%([%a n=@] [%b t n=@])  --
    =/  n  7
    =+  `t`[%b [%a 5] 3]
    ^n
    '''
  ::
    %-  refused
    '''
    =>  |%  +$  t  $%([%a n=@] [%b t n=@])  --
    =/  n  7
    =+  `t`[%b [%a 5] 3]
    =.  ^n  9
    -
    '''
  ::
    %-  refused
    '''
    =>  |%  +$  t  $%([%a n=@ n=@] [%b n=@ n=@ t])  --
    =/  n  7
    =+  `t`[%b 3 4 %a 5 6]
    ^^n
    '''
  ::  it is, past a type that has no such name
  ::
    %+  gives  7
    '''
    =/  n  7
    =/  n  8
    =+  `(list @)`~[1 2 3]
    ^n
    '''
  ::
    %+  gives  7
    '''
    =>  |%  +$  t  $%([%a m=@] [%b m=@ t])  --
    =/  n  7
    =/  n  8
    =+  `t`[%b 3 %a 5]
    ^n
    '''
  ::
    %+  gives  7
    '''
    =>  |%  +$  t  [n=@ m=$@(~ t)]  --
    =/  n  7
    =+  `t`[1 2 ~]
    ^n
    '''
  ::
    %+  gives  2
    '''
    =>  |%  +$  t  [n=@ n=@ $@(~ t)]  --
    =+  `t`[1 2 3 4 ~]
    ^n
    '''
  ==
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
::  a core that is not gold is not a cell with its payload's type
::
++  test-core-as-cell
  ;:  weld
    %-  refused
    '''
    =/  x  =+  c=5  =+  a=0  |%  ++  $  c  --
    =/  g  ^|  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  h(+2 [0 0])
    [+14.k c.k]
    '''
  ::
    %-  refused
    '''
    =/  x  =+  c=5  |%  ++  $  c  --
    =/  g  ^?  =+  c=[1 2]  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  h(+2 [0 0])
    [+6.k c.k]
    '''
  ::
    %+  gives  5
    '''
    =/  x  =+  c=5  =+  a=0  |%  ++  $  c  --
    =/  g  ^|  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    ?^  +2.h  +14.h  !!
    '''
  ::
    %+  gives  5
    '''
    =/  x  =+  c=5  =+  a=0  |%  ++  $  c  --
    =/  g  ^|  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    ?:  ?=([* *] h)  +14.h  !!
    '''
  ::
    %-  refused
    '''
    =/  x  =+  c=5  =+  a=0  |%  ++  $  c  --
    =/  g  ^|  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  ^-([* * c=[@ @] *] h)
    c.k
    '''
  ::
    %-  refused
    '''
    =/  x  =+  c=5  |%  ++  $  c  --
    =/  g  ^?  =+  c=[1 2]  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  ^-([* c=[@ @] *] h)
    c.k
    '''
  ::
    %-  refused
    '''
    =/  x  =+  c=5  =+  a=0  |%  ++  $  c  --
    =/  g  ^&  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  ^-([* * c=[@ @] *] h)
    c.k
    '''
  ::
    %-  refused
    '''
    =/  x  =+  c=5  =+  a=7  |%  ++  $  c  --
    =/  g  ^&  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  ^-([* a=@ c=[@ @] *] h)
    c.k
    '''
  ::
    %-  refused
    '''
    =/  x  =+  c=5  =+  a=`*`[1 2]  |%  ++  $  c  --
    =/  g  ^|  =+  c=5  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  ^-([* a=@ *] h)
    a.k
    '''
  ::  a zinc core's sample was compared: the cell keeps it
  ::
    %+  gives  7
    '''
    =/  x  =+  c=5  =+  a=7  |%  ++  $  c  --
    =/  g  ^&  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    =/  k  ^-([* a=@ *] h)
    a.k
    '''
  ==
::  a cast to a zinc core needs a payload with that sample
::
++  test-nest-zinc-sample
  ;:  weld
    %-  refused
    '''
    =/  x  =>  5  |%  ++  $  1  --
    =/  g  ^&  =+  c=5  =+  a=0  |%  ++  $  1  --
    =/  h  ^+(g x)
    +.h
    '''
  ::
    %+  gives  0
    '''
    =/  x  |=(a=@ 1)
    =/  g  ^&  |=(a=* 1)
    =/  h  ^+(g x)
    +6.h
    '''
  ::
    %+  gives  0
    '''
    =/  x  ^&  |=(a=@ 1)
    =/  g  ^&  |=(a=* 1)
    =/  h  ^+(g x)
    +6.h
    '''
  ==
::  ?# matches a core as the cell it is read as
::
++  test-skin-core
  ;:  weld
    %-  refused
    '''
    =/  h  =+  a=0  |.([.+(1) 2])
    ?:  ?#([* * *] h)  a.-.h  !!
    '''
  ::
    %-  refused
    '''
    =/  h  |.(1)
    ?:  ?#(@ h)  1  2
    '''
  ::
    %+  gives  [2 2]
    '''
    =/  h  =+  a=0  |.([.+(1) 2])
    ?:  ?#([* *] h)  (h)  !!
    '''
  ::
    %+  gives  5
    '''
    =/  h  =+  c=`$@(@ [@ @])`5  =+  a=0  |%  ++  $  +(0)  --
    ?:  ?#([* * @ *] h)  +14.h  !!
    '''
  ::  where the pattern fails, the rest of the type is left
  ::
    %+  gives  %atom
    '''
    =/  h  =+  c=`$@(@ [@ @])`5  =+  a=0  |%  ++  $  +(0)  --
    ?:  ?#([* * @ *] h)  %atom  %cell
    '''
  ==
::  a test is allowed where a read is
::
++  test-test-readable
  ;:  weld
    %+  gives  [%atom 7]
    '''
    =/  x  =+  c=5  =+  a=7  |%  ++  $  c  --
    =/  g  ^&  =+  c=[1 2]  =+  a=`*`0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    ?@  +6.h  [%atom +6.h]  %cell
    '''
  ::
    %+  gives  1
    '''
    =/  g  ^&  =+  c=5  =+  a=`$@(@ [@ @])`[1 2]  |%  ++  $  1  --
    ?@  +6.g  %atom  -.+6.g
    '''
  ::
    %+  gives  %atom
    '''
    =/  h  ^?  =>  5  |%  ++  a  1  --
    ?^  +.h  %cell  %atom
    '''
  ::
    %+  gives  %atom
    '''
    =/  x  =+  c=5  =+  a=0  |%  ++  $  c  --
    =/  g  ^|  =+  c=[1 2]  =+  a=0  |%  ++  $  +(0)  --
    =/  h  ^+(g x)
    ?:  ?=(@ +14.h)  %atom  %cell
    '''
  ==
::  the type a .^ quotes does not hold the compiler
::
++  test-scry-type
  %+  gives  &
  '''
  =/  f
    !=  =>  ~
        |%
        +$  l  $@(~ [@ l])
        ++  y  .^(l %cx /)
        --
  (lth (met 3 (jam f)) 10.000)
  '''
::  the tests of a ?= do not follow the faces of its cases
::
++  test-fish-order
  %+  gives  &
  '''
  =/  x=*  0
  .=  !=(?=($%([%a p=@] [%b p=@] [%c p=@]) x))
  !=(?=($%([%a q=@] [%b q=@] [%c q=@]) x))
  '''
::  a wet gate's sample that fits no case of the formal keeps the formal's face
::
++  test-redo-outside-formal
  ;:  weld
    %+  gives  [1 2]
    '''
    =/  f  |*  x=?(~ @)  x
    (f [1 2])
    '''
  ::
    %+  gives  [1 2]
    '''
    =/  f  |*  x=?(~ @)  x
    (f ^-(?(@ [@ @]) [1 2]))
    '''
  ::
    %+  gives  [[2 3] ~]
    '''
    =+(f=|*(a=$@(~ [@ *]) a) (f [[2 3] ~]))
    '''
  ::  the name is the sample's, not one outside the gate
  ::
    %+  gives  1
    '''
    =+  x=7
    =/  f  |*  x=?(~ @)  x
    -:(f [1 2])
    '''
  ::  so with a case that has no nouns
  ::
    %+  gives  ~
    '''
    =/  f  |*  x=(unit)  x
    (f `(unit _!!)`~)
    '''
  ::
    %+  gives  ~
    '''
    (turn `(list _!!)`~ |=(* 1))
    '''
  ::
    %+  gives  [1 2 ~]
    '''
    (weld `(list _!!)`~ ~[1 2])
    '''
  ==
::  a wet check that never meets its caller again is an error
::
++  test-wet-deep
  ;:  weld
    %-  refused
    '''
    =+  nums=`(list @)`~[1 2 3]
    =+  f=|*([a=* b=*] ?@(a b $(a +.a, b [-.a b])))
    %=($.f a nums, b ~)
    '''
  ::
    %-  refused
    '''
    =+  nums=`(list @)`~[1 2 3]
    =+  f=|*([a=* b=*] ?@(a b $(a +.a, b `(list @)`[-.a b])))
    (f nums `(list @)`~)
    '''
  ::
    %+  gives  [3 2 1 ~]
    '''
    =+  lm=(list @)
    =+  nums=`lm`~[1 2 3]
    =+  f=|*([a=* b=*] ?@(a b $(a +.a, b `lm`[-.a b])))
    (f nums `lm`~)
    '''
  ::
    %+  gives  [3 2 1 ~]
    '''
    =+  f=|*([a=* b=*] ?@(a b $(a +.a, b [-.a b])))
    (f ~[1 2 3] ~)
    '''
  ::  a literal list is one check deep for each item
  ::
    %+  gives  1
    '''
    =/  l
      :~  1  2  3  4  5  6  7  8  9  10  11  12  13  14  15  16  17  18
          19  20  21  22  23  24  25  26  27  28  29  30  31  32  33  34
          35  36  37  38  39  40  41  42  43  44  45  46  47  48  49  50
          51  52  53  54  55  56  57  58  59  60  61  62  63  64  65  66
          67  68  69  70  71  72  73  74  75  76  77  78  79  80
      ==
    -:(welp l ~[1])
    '''
  ::
    %+  gives  160
    '''
    =/  l
      :~  1  2  3  4  5  6  7  8  9  10  11  12  13  14  15  16  17  18
          19  20  21  22  23  24  25  26  27  28  29  30  31  32  33  34
          35  36  37  38  39  40  41  42  43  44  45  46  47  48  49  50
          51  52  53  54  55  56  57  58  59  60  61  62  63  64  65  66
          67  68  69  70  71  72  73  74  75  76  77  78  79  80
      ==
    (lent (zing ~[l l]))
    '''
  ==
::  a wet arm that builds a core and calls itself on a recursive type
::
++  test-wet-core-recursion
  %+  gives  ['b' 2]
  '''
  =>  |%
      ++  of
        |*  wer=(pole [@t $-(* *)])
        |=  jon=*
        |-
        ?~  wer  !!
        =>  .(wer [[key=* wit=*] t=*]=wer)
        ?:  =(key.wer jon)
          [key.wer (wit.wer jon)]
        ((of t.wer) jon)
      --
  =/  w  `(pole [@t $-(* *)])`~[[%a |=(* 1)] [%b |=(* 2)]]
  ((of w) %b)
  '''
::  a constant is folded through the other arms of its core
::
++  test-fold-arms
  ;:  weld
    %+  gives  1
    '''
    =>  |%  ++  a  ^~(b)  ++  b  ^~(c)  ++  c  1  --
    a
    '''
  ::  and a mold's default through its last case, if that one ends
  ::
    %+  gives  [%a 0]
    '''
    =>  |%  +$  t  $%([%b m=@ t] [%a m=@])  ++  x  1  --
    *t
    '''
  ==
--
