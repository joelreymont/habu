\ db-session-allocation-test.f - DB:WITH-SESSION releases what it allocated
\ when an allocation fails, when its body throws and when it returns.
require src/lib/db.f
require src/lib/allocator.f
require src/lib/heap.f

package DB-SESSION-ALLOCATION-TEST
private
-239901 constant E-INJECT
variable REQUESTS
variable RELEASES
variable FAIL-AT
\ Test-only ABI view. Each wrapper delegates to the actual heap except at
\ the requested allocation ordinal; the global hooks are restored on throw.
STRUCTURE allocator-view OPAQUE DERIVE addr
   FIELD state ^u8
   FIELD allocate [ ^u8 n -- ^u8 ]
   FIELD resize [ ^u8 ^u8 n n -- ^u8 ]
   FIELD free [ ^u8 ^u8 -- ]
;STRUCTURE
CAST: >VIEW ( ^ALLOC:allocator -- ^allocator-view )
TYPED-VARIABLE SAVED allocator-view
TYPED-VARIABLE DB DB:database
: CHECK ( bool -- ) 0= if -1 throw then ;

: ALLOCATE ( ^u8 n -- ^u8 ) {: st:^ bytes:n :}
   1 REQUESTS +!
   REQUESTS @ FAIL-AT @ = if E-INJECT throw then
   st bytes SAVED ALLOCATOR-VIEW-ALLOCATE @ execute ;
: RELEASE ( ^u8 ^u8 -- ) {: st:^ p:^ :}
   1 RELEASES +!
   st p SAVED ALLOCATOR-VIEW-FREE @ execute ;
: INJECT ( -- )
   HEAP:ALLOCATOR >VIEW {: heap:^ :}
   heap ALLOCATOR-VIEW-ALLOCATE @ SAVED ALLOCATOR-VIEW-ALLOCATE !
   heap ALLOCATOR-VIEW-FREE @ SAVED ALLOCATOR-VIEW-FREE !
   ['] ALLOCATE heap ALLOCATOR-VIEW-ALLOCATE !
   ['] RELEASE heap ALLOCATOR-VIEW-FREE ! ;
: RESTORE ( -- )
   SAVED ALLOCATOR-VIEW-ALLOCATE @ HEAP:ALLOCATOR >VIEW ALLOCATOR-VIEW-ALLOCATE !
   SAVED ALLOCATOR-VIEW-FREE @ HEAP:ALLOCATOR >VIEW ALLOCATOR-VIEW-FREE ! ;
\ Fails the session's stop-th allocation, if it makes that many: whether it
\ did.
: TEST-ONE ( n -- bool ) {: stop:n :}
   0 REQUESTS ! 0 RELEASES ! stop FAIL-AT !
   [: DB [: drop -1 throw ;] DB:WITH-SESSION ;] catch {: rc:n :}
   REQUESTS @ stop < if false exit then
   rc E-INJECT = CHECK
   REQUESTS @ stop = CHECK
   s" allocation failure ordinal " type stop . s" released " type RELEASES @ . cr
   RELEASES @ stop 1- = CHECK true ;
-239902 constant E-CALLBACK
: TEST-THROW ( -- )
   0 REQUESTS ! 0 RELEASES ! 0 FAIL-AT !
   [: DB [: drop E-CALLBACK throw ;] DB:WITH-SESSION ;]
   catch E-CALLBACK = CHECK
   REQUESTS @ RELEASES @ = CHECK ;
: TEST-RETURN ( -- )
   0 REQUESTS ! 0 RELEASES ! 0 FAIL-AT !
   42 DB [: drop 1+ ;] DB:WITH-SESSION 43 = CHECK
   REQUESTS @ RELEASES @ = CHECK ;
\ Each of the session's allocations failed in turn, from the first.
: TEST-EACH ( -- ) 1 begin dup TEST-ONE while 1+ repeat drop ;
: RUN ( -- )
   INJECT [: TEST-EACH TEST-THROW TEST-RETURN ;] ['] RESTORE finally ;
RUN
;package
