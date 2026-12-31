/+  pprint, *test
|%
++  test-wild
  =/  gen  (ream '~.  .  42')
  =/  lines  (render-hoon:pprint gen)
  (expect !>(=(~['~.(. 42)'] lines)))
--
