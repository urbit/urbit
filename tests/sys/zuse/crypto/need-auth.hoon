::  only explicit authentication requirements abort; decryption stays soft.
/+  *test
|%
++  test-need-auth-jet-parent
  ::  vere registers the gate at +63 under the same parent as +aes (+31).
  (expect !>(=(+63:need-auth:crypto +31:aes:crypto)))
++  test-need-auth-values
  ;:  weld
    (expect-eq !>(0) !>((need-auth:crypto `0)))
    (expect-eq !>([42 43]) !>((need-auth:crypto `[42 43])))
    (expect-eq !>('hello') !>((need-auth:crypto `'hello')))
  ==
++  test-cric-soft-decryption
  ;:  weld
    %+  expect-eq  !>(`'hello')
    !>  (de:cyf:cric:crypto 0x1 (en:cyf:cric:crypto 0x1 'hello'))
    %+  expect-eq  !>(~)
    !>  (de:cyf:cric:crypto 0x2 (en:cyf:cric:crypto 0x1 'hello'))
  ==
++  test-crub-soft-decryption
  ;:  weld
    %+  expect-eq  !>(`(unit @ux)`[~ `@ux`'hello'])
    !>  (de:crub:crypto 0x1 (en:crub:crypto 0x1 'hello'))
    (expect-eq !>(~) !>((de:crub:crypto 0x2 (en:crub:crypto 0x1 'hello'))))
  ==
::  the native null/%evil case is tested in vere's crypto-auth-test.
::  it deliberately aborts the enclosing event, not an ordinary test failure.
--
