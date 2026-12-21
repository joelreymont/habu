\ com-bind-spy.f - package COM-BIND-SPY, which tools/com-bind-test.f and
\ the programs it spawns count BSTRs with: an IMallocSpy on the task
\ allocator counting its live blocks, with the BSTR cache off, so each BSTR
\ is a block of its own, made and freed through the spy. Windows only. Its
\ counts are plain cells: a callback entered from a thread other than the
\ registering task's exits 106 before its body runs.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-object.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/task.f

package COM-BIND-SPY
private

LIBRARY oleaut32.dll
FUNCTION: NO-BSTR-CACHE SetOaNoCache ( -- ) ;FUNCTION

LIBRARY ole32.dll
FUNCTION: REGISTER-SPY CoRegisterMallocSpy ( n -- i32 ) ;FUNCTION
FUNCTION: REVOKE-SPY CoRevokeMallocSpy ( -- i32 ) ;FUNCTION

CAST: UNKNOWN>N ( COM:unknown -- n )

GUID: MALLOC-SPY-IID {0000001D-0000-0000-C000-000000000046}


public

\ The blocks made while the spy is registered and not yet freed; a block
\ made before it is not counted when it is freed.
TYPED-VARIABLE LIVE n

private

\ 1 while a realloc of no block, which makes one, is under way; else 0.
TYPED-VARIABLE SPY-GROW n

: PRE-ALLOC ( n n -- n ) nip ;

: POST-ALLOC ( n n -- n )
   {: this:n p:n :}
   p 0<> if 1 LIVE +! then
   p ;

: PRE-FREE ( n n n -- n )
   {: this:n p:n spied:n :}
   p 0<> spied 0<> and if -1 LIVE +! then
   p ;

: POST-FREE ( n n -- ) 2drop ;

\ A realloc of no block makes one, one to 0 bytes frees its block, any
\ other moves its block.
: PRE-REALLOC ( n n n ^u8 n -- n )
   {: this:n p:n size:n new:^ spied:n :}
   p new CELL-VIEW !
   p 0= if 1 else 0 then SPY-GROW !
   p 0<> size 0= and spied 0<> and if -1 LIVE +! then
   size ;

: POST-REALLOC ( n n n -- n )
   {: this:n p:n spied:n :}
   p 0<> if SPY-GROW @ LIVE +! then
   p ;

\ PreGetSize, PostGetSize and PreDidAlloc answer their argument unchanged.
: PASS-FIRST ( n n n -- n ) drop nip ;

: POST-DID-ALLOC ( n n n n -- n )
   {: this:n p:n spied:n actual:n :}
   actual ;

: MINIMIZE ( n -- ) drop ;

CALLBACK: ON-PRE-ALLOC ( n n -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-POST-ALLOC ( n n -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-PRE-FREE ( n n i32 -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-POST-FREE ( n i32 -- ) ;CALLBACK
CALLBACK: ON-PRE-REALLOC ( n n n ^u8 i32 -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-POST-REALLOC ( n n i32 -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-PRE-GET-SIZE ( n n i32 -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-POST-GET-SIZE ( n n i32 -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-PRE-DID-ALLOC ( n n i32 -- n ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-POST-DID-ALLOC ( n n i32 i32 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-PRE-MINIMIZE ( n -- ) ;CALLBACK
CALLBACK: ON-POST-MINIMIZE ( n -- ) ;CALLBACK

' PRE-ALLOC ON-PRE-ALLOC-BODY !
' POST-ALLOC ON-POST-ALLOC-BODY !
' PRE-FREE ON-PRE-FREE-BODY !
' POST-FREE ON-POST-FREE-BODY !
' PRE-REALLOC ON-PRE-REALLOC-BODY !
' POST-REALLOC ON-POST-REALLOC-BODY !
' PASS-FIRST ON-PRE-GET-SIZE-BODY !
' PASS-FIRST ON-POST-GET-SIZE-BODY !
' PASS-FIRST ON-PRE-DID-ALLOC-BODY !
' POST-DID-ALLOC ON-POST-DID-ALLOC-BODY !
' MINIMIZE ON-PRE-MINIMIZE-BODY !
' MINIMIZE ON-POST-MINIMIZE-BODY !

\ IMallocSpy's vtable: IUnknown's three entries, then its twelve.
create SPY-VTBL 15 cells allot

: SPY-ENTRY ( FFI-CB:callback n -- )
   {: cb k:n :}
   cb TASK:CALLER-CONTEXT FFI-CB:ENTRY  SPY-VTBL k cells + ! ;

public

\ Registers the spy, counting LIVE from 0, with the BSTR cache off; answers
\ CoRegisterMallocSpy's HRESULT. The arena holds the spy. A BSTR is made and
\ freed first, uncounted: the first BSTR a thread makes leaves two blocks
\ live for the thread's life, which would count as live and make REVOKE
\ answer E_ACCESSDENIED.
: REGISTER ( ^ARENA:arena -- n )
   {: a:^ :}
   SPY-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   ON-PRE-ALLOC 3 SPY-ENTRY
   ON-POST-ALLOC 4 SPY-ENTRY
   ON-PRE-FREE 5 SPY-ENTRY
   ON-POST-FREE 6 SPY-ENTRY
   ON-PRE-REALLOC 7 SPY-ENTRY
   ON-POST-REALLOC 8 SPY-ENTRY
   ON-PRE-GET-SIZE 9 SPY-ENTRY
   ON-POST-GET-SIZE 10 SPY-ENTRY
   ON-PRE-DID-ALLOC 11 SPY-ENTRY
   ON-POST-DID-ALLOC 12 SPY-ENTRY
   ON-PRE-MINIMIZE 13 SPY-ENTRY
   ON-POST-MINIMIZE 14 SPY-ENTRY
   0 LIVE !
   NO-BSTR-CACHE
   [: s" x" COM:>BSTR drop ;] ARENA:WITH
   a SPY-VTBL BYTE-VIEW MALLOC-SPY-IID 1 COM:OBJECT UNKNOWN>N REGISTER-SPY ;

\ CoRevokeMallocSpy's HRESULT, E_ACCESSDENIED while a block made under the
\ spy is live.
: REVOKE ( -- n ) REVOKE-SPY ;

;package
