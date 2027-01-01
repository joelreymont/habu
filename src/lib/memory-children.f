\ memory-children.f - the programs src/lib/memory-test.f runs in children. A
\ touch of released memory ends its process, so one program holds one touch.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/memory.f
require src/lib/adt/nullable.f
require src/lib/adt/result.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/os-limit.f
require src/lib/os-memory.f
require src/lib/test/assert.f
require src/lib/test/wait.f

65 constant MEMT-MARK-A
90 constant MEMT-MARK-Z

using MEM
package MEMT
private

-7777 constant E-PRIMARY

: MEMT-EXIT0 ( -- )
   s" " EXIT-STATUS:SUCCESS die ;

: MEMT-CHECKED ( -- )
   T-FAILURES 0 <> if s" memory case failed" EXIT-STATUS:FAILURE die then ;

: RBT-RELEASED-BASE ( -- ^u8 )
   MEM-64K 2 * BYTES-ALLOC-LEN ALLOC-BYTES
   over {: base:^ :}
   MEMT-MARK-A base c!
   MEMT-MARK-Z base MEM-64K 2 * 1 - + c!
   RELEASE-BYTES
   base ;

: RBT-RELEASE-FIRST ( -- )
   RBT-RELEASED-BASE c@ drop ;

: RBT-RELEASE-LAST ( -- )
   RBT-RELEASED-BASE MEM-64K 2 * 1 - + c@ drop ;

\ One byte longer than the largest pooled body, so a scope of it is a mapping
\ its exit releases.
MEM-64K 1 + constant WBT-MAPPED-LEN
TYPED-VARIABLE WBT-SAVED nullable<u8> SCRATCH-ONLY
TYPED-VARIABLE WBT-OUTER nullable<u8> SCRATCH-ONLY
TASK:MIN-STACK TASK:TASK WBT-PEER
TASK:SEMAPHORE WBT-OWN-MARKED
variable WBT-PEER-IN

\ The address a cell holds; the case fails when its body never stored one.
: HELD ( nullable<u8> -- ^u8 )
   MATCH nullable
      none OF E-PRIMARY throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ Ends the child at a touch of the address WBT-SAVED holds: 110, the memory
\ fault, once it is released, 0 while it is mapped. `touch` on stdout tells that
\ fault from an earlier one.
: WBT-TOUCH ( -- )
   MEMT-CHECKED
   s" touch" type
   WBT-SAVED @ HELD c@ drop
   MEMT-EXIT0 ;

: WBT-RESULT-BODY ( ^u8 NUMBER:alloc-byte-len -- n )
   drop {: buf:^ :}
   buf NULLABLE:SOME WBT-SAVED !
   MEMT-MARK-A buf c!
   buf c@ ;

: WBT-THROW-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   buf NULLABLE:SOME WBT-SAVED !
   E-PRIMARY throw ;

: WBT-SAVE-INNER ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   buf NULLABLE:SOME WBT-SAVED !
   MEMT-MARK-Z buf c! ;

: WBT-TOUCH-INNER ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   MEMT-MARK-Z buf c!
   buf c@ MEMT-MARK-Z <> if E-PRIMARY throw then ;

: WBT-INNER-RELEASE ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: outer:^ :}
   outer NULLABLE:SOME WBT-OUTER !
   MEMT-MARK-A outer c!
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-SAVE-INNER ;] WITH-BYTES
   WBT-OUTER @ HELD c@ MEMT-MARK-A <> if E-PRIMARY throw then
   WBT-TOUCH ;

: WBT-OUTER-RELEASE ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: outer:^ :}
   outer NULLABLE:SOME WBT-SAVED !
   MEMT-MARK-A outer c!
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-TOUCH-INNER ;] WITH-BYTES
   outer c@ MEMT-MARK-A <> if E-PRIMARY throw then ;

: WBT-RESULT ( -- n )
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-RESULT-BODY ;] WITH-BYTES ;

: WBT-THROW ( -- )
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-THROW-BODY ;] WITH-BYTES ;

: WBT-NORMAL-CHILD ( -- )
   WBT-RESULT MEMT-MARK-A <> if E-PRIMARY throw then
   WBT-TOUCH ;

: WBT-THROW-CHILD ( -- )
   [: WBT-THROW ;] catch E-PRIMARY <> if E-PRIMARY throw then
   WBT-TOUCH ;

: WBT-INNER-CHILD ( -- )
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-INNER-RELEASE ;] WITH-BYTES ;

: WBT-OUTER-CHILD ( -- )
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-OUTER-RELEASE ;] WITH-BYTES
   WBT-TOUCH ;

: WBT-RETAINED-CHILD ( -- )
   MEM-64K BYTES-ALLOC-LEN ALLOC-BYTES
   drop {: buf:^ :}
   buf NULLABLE:SOME WBT-SAVED !
   MEMT-MARK-A buf c!
   WBT-TOUCH ;

\ Scopes nest per task: a peer leaving its own scope leaves this task's open
\ mapping intact, where a process-wide scope stack would release it and fault.
: WBT-PEER-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   MEMT-MARK-Z buf c!
   1 WBT-PEER-IN atomic!
   WBT-OWN-MARKED TASK:WAIT-SEM
   buf c@ TASK:RETURN ;

: WBT-PEER-WORK ( -- )
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-PEER-BODY ;] WITH-BYTES ;

: WBT-OWN-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   MEMT-MARK-A buf c!
   WBT-OWN-MARKED TASK:SIGNAL-SEM
   WBT-PEER TASK:JOIN MATCH result
      ok OF MEMT-MARK-Z <> if E-PRIMARY throw then ENDOF
      err OF drop E-PRIMARY throw ENDOF
   ;MATCH
   buf c@ MEMT-MARK-A <> if E-PRIMARY throw then ;

: WBT-TWO-TASK-CHILD ( -- )
   0 WBT-PEER-IN atomic!
   0 WBT-OWN-MARKED TASK:SEMAPHORE-INIT
   ['] WBT-PEER-WORK WBT-PEER TASK:ACTIVATE
   WBT-PEER-IN 1 WBT-PEER TEST-WAIT:FOR-CELL
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-OWN-BODY ;] WITH-BYTES
   WBT-OWN-MARKED TASK:SEMAPHORE-DESTROY
   MEMT-EXIT0 ;

\ A task halted at TASK:PAUSE inside WITH-BYTES leaves the scope as a throw
\ does: the scope's cleanup releases the mapping, and the join answers
\ E-TASK-NO-RESULT because the halt is no body error. The task stores its
\ buffer and raises the ready cell before its PAUSE loop, so the HALT lands
\ inside the scope.
align
variable WBT-HALT-READY
TASK:MIN-STACK TASK:TASK WBT-HALT-TASK

: WBT-HALT-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop NULLABLE:SOME WBT-SAVED !
   1 WBT-HALT-READY atomic!
   begin TASK:PAUSE again ;

: WBT-HALT-WORK ( -- )
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-HALT-BODY ;] WITH-BYTES ;

: WBT-HALT-CHILD ( -- )
   T-RESET
   0 WBT-HALT-READY atomic!
   ['] WBT-HALT-WORK WBT-HALT-TASK TASK:ACTIVATE
   WBT-HALT-READY 1 WBT-HALT-TASK TEST-WAIT:FOR-CELL
   WBT-HALT-TASK TASK:HALT
   s" a task halted inside WITH-BYTES ends without a result" T-LABEL
   WBT-HALT-TASK TASK:JOIN
   MATCH result
      ok OF drop E-PRIMARY throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   WBT-TOUCH ;

\ A WBP-LEN body's slot is under POOL-MAX, so pooled; WBP-DEPTH of them nest
\ into a third chunk: the first holds 125 and the second, WBP-MID-LEVEL's, 252.
1024 constant WBP-LEN
512 constant WBP-DEPTH
256 constant WBP-MID-LEVEL
TYPED-VARIABLE WBP-FIRST nullable<u8> SCRATCH-ONLY
TYPED-VARIABLE WBP-MID nullable<u8> SCRATCH-ONLY
TYPED-VARIABLE WBP-LAST nullable<u8> SCRATCH-ONLY
variable WBP-THROW-DEEP
TASK:MIN-STACK TASK:TASK WBP-TASK

: WBP-FILL ( ^u8 u8 -- )
   {: a:^ c :}
   WBP-LEN 0 ?do c a i + c! loop ;

\ The count of body bytes that do not hold `c`.
: WBP-MISS ( ^u8 n -- n )
   {: a:^ c :}
   0 WBP-LEN 0 ?do a i + c@ c <> if 1 + then loop ;

: WBP-EXIT ( -- )
   MEMT-CHECKED
   MEMT-EXIT0 ;

: WBP-DIRTY ( ^u8 NUMBER:alloc-byte-len -- )
   drop MEMT-MARK-A WBP-FILL ;

: WBP-CLEAN ( ^u8 NUMBER:alloc-byte-len -- )
   drop
   s" a reentered pooled scope reads 0" T-LABEL
   0 WBP-MISS 0 T= ;

: WBP-REENTER ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBP-DIRTY ;] WITH-BYTES
   WBP-LEN BYTES-ALLOC-LEN [: WBP-CLEAN ;] WITH-BYTES ;

: WBP-REENTER-OUTER ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: outer:^ :}
   outer MEMT-MARK-Z WBP-FILL
   WBP-REENTER
   s" an outer pooled scope keeps its marks" T-LABEL
   outer MEMT-MARK-Z WBP-MISS 0 T= ;

: WBP-TWICE-MISS ( ^u8 NUMBER:alloc-byte-len -- n )
   drop {: buf:^ :}
   buf 0 WBP-MISS buf WBP-LEN + 0 WBP-MISS + ;

: WBP-PART-WORK ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBP-DIRTY ;] WITH-BYTES
   WBP-LEN 2 * BYTES-ALLOC-LEN [: WBP-TWICE-MISS ;] WITH-BYTES
   TASK:RETURN ;

\ In a task of its own, whose chunk has lent nothing yet.
: WBP-PART-LENT ( -- )
   ['] WBP-PART-WORK WBP-TASK TASK:ACTIVATE
   s" a body over lent and never lent bytes reads 0" T-LABEL
   WBP-TASK TASK:JOIN
   MATCH result
      ok OF 0 T= ENDOF
      err OF drop E-PRIMARY throw ENDOF
   ;MATCH ;

: WBP-ZERO-CHILD ( -- )
   T-RESET
   WBP-REENTER
   WBP-LEN BYTES-ALLOC-LEN [: WBP-REENTER-OUTER ;] WITH-BYTES
   WBP-PART-LENT
   WBP-EXIT ;

: WBP-SAVE ( ^u8 NUMBER:alloc-byte-len -- )
   drop NULLABLE:SOME WBT-SAVED ! ;

: WBP-SAME ( ^u8 NUMBER:alloc-byte-len -- )
   drop NULLABLE:SOME WBT-SAVED @ = TTRUE ;

: WBP-THROW ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBT-THROW-BODY ;] WITH-BYTES ;

: WBP-REUSE ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBP-SAVE ;] WITH-BYTES
   s" a pooled scope reuses the body a returned one left" T-LABEL
   WBP-LEN BYTES-ALLOC-LEN [: WBP-SAME ;] WITH-BYTES
   [: WBP-THROW ;] E-PRIMARY TTHROWSQ
   s" a pooled scope reuses the body a thrown one left" T-LABEL
   WBP-LEN BYTES-ALLOC-LEN [: WBP-SAME ;] WITH-BYTES ;

: WBP-REUSE-CHILD ( -- )
   T-RESET
   WBP-REUSE
   WBP-LEN BYTES-ALLOC-LEN [: 2drop WBP-REUSE ;] WITH-BYTES
   MEM-64K BYTES-ALLOC-LEN [: WBT-SAVE-INNER ;] WITH-BYTES
   s" a left MEM-64K body stays in the pool" T-LABEL
   WBT-SAVED @ HELD c@ MEMT-MARK-Z T=
   WBP-EXIT ;

defer WBP-NEST ( n -- )

\ Never 0, so a level's bytes differ from a fresh body's and its neighbours'.
: WBP-LEVEL-MARK ( n -- u8 )
   251 mod 1 + >U8 ;

: WBP-LEVEL-BODY ( n ^u8 NUMBER:alloc-byte-len -- )
   drop {: lvl buf:^ :}
   buf NULLABLE:SOME {: it :}
   lvl 1 = if it WBP-FIRST ! then
   lvl WBP-MID-LEVEL = if it WBP-MID ! then
   lvl WBP-DEPTH = if it WBP-LAST ! then
   buf lvl WBP-LEVEL-MARK WBP-FILL
   lvl WBP-DEPTH < if
      lvl 1 + WBP-NEST
   else
      WBP-THROW-DEEP @ 0 <> if E-PRIMARY throw then
   then
   s" a nested pooled body keeps its bytes" T-LABEL
   buf lvl WBP-LEVEL-MARK WBP-MISS 0 T= ;

: WBP-LEVEL ( n -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBP-LEVEL-BODY ;] WITH-BYTES ;

: WBP-DEEP ( -- )
   [: WBP-LEVEL ;] is WBP-NEST
   1 WBP-NEST ;

\ A left body keeps its bytes while its chunk is mapped; a read of an unmapped
\ one ends the child with 110.
: WBP-TWO-LEFT ( -- )
   s" an unwound nest leaves its first chunk mapped" T-LABEL
   WBP-FIRST @ HELD 1 WBP-LEVEL-MARK WBP-MISS 0 T=
   s" an unwound nest leaves its second chunk mapped" T-LABEL
   WBP-MID @ HELD WBP-MID-LEVEL WBP-LEVEL-MARK WBP-MISS 0 T=
   WBP-LAST @ WBT-SAVED ! ;

: WBP-DEEP-CHILD ( -- )
   T-RESET
   0 WBP-THROW-DEEP !
   WBP-DEEP WBP-TWO-LEFT
   WBT-TOUCH ;

: WBP-DEEP-AGAIN-CHILD ( -- )
   T-RESET
   0 WBP-THROW-DEEP !
   WBP-DEEP WBP-TWO-LEFT
   WBP-DEEP WBP-TWO-LEFT
   WBT-TOUCH ;

: WBP-FIRST-AGAIN ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   s" a pooled scope after an unwind reuses the first body" T-LABEL
   buf NULLABLE:SOME WBP-FIRST @ = TTRUE
   s" a pooled scope after an unwind reads 0" T-LABEL
   buf 0 WBP-MISS 0 T= ;

: WBP-UNWIND-CHILD ( -- )
   T-RESET
   1 WBP-THROW-DEEP !
   [: WBP-DEEP ;] E-PRIMARY TTHROWSQ
   WBP-TWO-LEFT
   WBT-TOUCH ;

: WBP-UNWIND-AGAIN-CHILD ( -- )
   T-RESET
   1 WBP-THROW-DEEP !
   [: WBP-DEEP ;] E-PRIMARY TTHROWSQ
   WBP-TWO-LEFT
   WBP-LEN BYTES-ALLOC-LEN [: WBP-FIRST-AGAIN ;] WITH-BYTES
   0 WBP-THROW-DEEP ! WBP-DEEP WBP-TWO-LEFT
   WBT-TOUCH ;

: WBP-HALT-WORK ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBT-HALT-BODY ;] WITH-BYTES ;

: WBP-HALT-CHILD ( -- )
   T-RESET
   0 WBT-HALT-READY atomic!
   ['] WBP-HALT-WORK WBP-TASK TASK:ACTIVATE
   WBT-HALT-READY 1 WBP-TASK TEST-WAIT:FOR-CELL
   WBP-TASK TASK:HALT
   s" a task halted inside a pooled scope ends without a result" T-LABEL
   WBP-TASK TASK:JOIN
   MATCH result
      ok OF drop E-PRIMARY throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   WBT-TOUCH ;

: WBP-JOIN-WORK ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBP-SAVE ;] WITH-BYTES
   0 TASK:RETURN ;

: WBP-JOIN-CHILD ( -- )
   T-RESET
   ['] WBP-JOIN-WORK WBP-TASK TASK:ACTIVATE
   s" a task that ran a pooled scope joins with its answer" T-LABEL
   WBP-TASK TASK:JOIN
   MATCH result
      ok OF 0 T= ENDOF
      err OF drop E-PRIMARY throw ENDOF
   ;MATCH
   WBT-TOUCH ;

: WBP-PEER-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   buf MEMT-MARK-Z WBP-FILL
   1 WBT-PEER-IN atomic!
   WBT-OWN-MARKED TASK:WAIT-SEM
   buf MEMT-MARK-Z WBP-MISS TASK:RETURN ;

: WBP-PEER-WORK ( -- )
   WBP-LEN BYTES-ALLOC-LEN [: WBP-PEER-BODY ;] WITH-BYTES ;

: WBP-OWN-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   buf MEMT-MARK-A WBP-FILL
   WBT-OWN-MARKED TASK:SIGNAL-SEM
   s" a peer's pooled body keeps its marks" T-LABEL
   WBP-TASK TASK:JOIN
   MATCH result
      ok OF 0 T= ENDOF
      err OF drop E-PRIMARY throw ENDOF
   ;MATCH
   WBP-LEN BYTES-ALLOC-LEN [: WBP-REENTER-OUTER ;] WITH-BYTES
   s" a task's pooled body keeps its marks beside a peer" T-LABEL
   buf MEMT-MARK-A WBP-MISS 0 T= ;

: WBP-TWO-TASK-CHILD ( -- )
   T-RESET
   0 WBT-PEER-IN atomic!
   0 WBT-OWN-MARKED TASK:SEMAPHORE-INIT
   ['] WBP-PEER-WORK WBP-TASK TASK:ACTIVATE
   WBT-PEER-IN 1 WBP-TASK TEST-WAIT:FOR-CELL
   WBP-LEN BYTES-ALLOC-LEN [: WBP-OWN-BODY ;] WITH-BYTES
   WBT-OWN-MARKED TASK:SEMAPHORE-DESTROY
   WBP-EXIT ;

: WBP-MAX-16 ( -- )
   MEM-MAX-N 16 - BYTES-ALLOC-LEN [: 2drop ;] WITH-BYTES ;

: WBP-MAX-30 ( -- )
   MEM-MAX-N 30 - BYTES-ALLOC-LEN [: 2drop ;] WITH-BYTES ;

: WBP-MAX-CHILD ( -- )
   T-RESET
   s" a near-maximum scope is rejected as a mapping" T-LABEL
   [: WBP-MAX-16 ;] E-MEM-MAP TTHROWSQ
   s" a near-maximum scope is rejected as a mapping" T-LABEL
   [: WBP-MAX-30 ;] E-MEM-MAP TTHROWSQ
   WBP-REENTER
   WBP-EXIT ;

\ Neither MEMT-MARK-A nor MEMT-MARK-Z, so the pooled body around the mapped one
\ reads apart from both.
66 constant WBP-MARK-B

: WBP-MAPPED-BODY ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   buf MEMT-MARK-A WBP-FILL
   WBP-LEN BYTES-ALLOC-LEN [: WBP-REENTER-OUTER ;] WITH-BYTES
   s" a mapped body keeps its marks around a pooled scope" T-LABEL
   buf MEMT-MARK-A WBP-MISS 0 T= ;

: WBP-MIXED-OUTER ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf:^ :}
   buf WBP-MARK-B WBP-FILL
   WBP-LEN BYTES-ALLOC-LEN [: WBP-SAVE ;] WITH-BYTES
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBP-MAPPED-BODY ;] WITH-BYTES
   s" a pooled scope after a mapped one takes the slot before it" T-LABEL
   WBP-LEN BYTES-ALLOC-LEN [: WBP-SAME ;] WITH-BYTES
   s" a pooled body keeps its marks around a mapped scope" T-LABEL
   buf WBP-MARK-B WBP-MISS 0 T= ;

: WBP-MIXED-CHILD ( -- )
   T-RESET
   WBP-LEN BYTES-ALLOC-LEN [: WBP-MIXED-OUTER ;] WITH-BYTES
   WBP-REENTER
   WBP-EXIT ;

HB-TARGET-LINUX? [if]
\ Over 64 MiB, so MEM:ALLOC-ALIGNED's first ask takes the place the system
\ chooses, and a page past a multiple of MEM-64K.
$6001000 constant LIM-BYTES
128 constant STATM-CAP
create STATM STATM-CAP allot

: VM-BYTES ( -- n )
   s" /proc/self/statm" STATM STATM-CAP FS:READ-ALL {: u:n :}
   0 u 0 ?do
      STATM i + c@ dup $20 = if drop unloop OS-MEMORY:PAGE-SIZE * exit then
      $30 - swap 10 * +
   loop
   E-PRIMARY throw ;

\ Whether the system answers LIM-BYTES off the multiple, as it then answers the
\ next such ask. A chunk on it stays mapped: the next answer ends where it starts.
: OFF-MULTIPLE? ( -- bool )
   LIM-BYTES MEM-ALLOC-PTR {: p:^ :}
   p PTR>N MEM-64K mod 0= if false exit then
   p LIM-BYTES BYTES-ALLOC-LEN RELEASE-BYTES true ;

: SOFT-LIMIT ( n -- )
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET nip OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET ;

\ Runs the body with room for LIM-BYTES and `more` bytes. The first VM-BYTES maps
\ what the second then does not.
: WITH-ROOM ( n [ -- ] -- )
   {: more:n body :}
   VM-BYTES drop
   begin OFF-MULTIPLE? until
   VM-BYTES LIM-BYTES + more + SOFT-LIMIT
   s" the first answer is off the multiple" T-LABEL
   OFF-MULTIPLE? TTRUE
   body execute
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET nip SOFT-LIMIT ;

: LIM-TAKE ( n -- )
   {: bytes:n :}
   bytes BYTES-ALLOC-LEN ALLOC-ALIGNED drop {: a:^ :}
   a PTR>N MEM-64K mod 0 T=
   a c@ 0 T=
   a bytes 1- + c@ 0 T=
   MEMT-MARK-A a c!
   MEMT-MARK-Z a bytes 1- + c! ;

: LIM-FITS ( -- )
   s" chunks the limit has room for are mapped" T-LABEL
   [: LIM-BYTES LIM-TAKE  16384 LIM-TAKE  16384 LIM-TAKE ;] catch 0 T= ;

: LIM-REFUSED ( -- )
   s" a chunk the limit has no room to trim is refused" T-LABEL
   [: LIM-BYTES LIM-TAKE ;] catch E-MEM-MAP T=
   REJECTION:SEND-SAVED ;

: LIM-FITS-CHILD ( -- )
   T-RESET
   $2000000 [: LIM-FITS ;] WITH-ROOM
   WBP-EXIT ;

: LIM-REFUSED-CHILD ( -- )
   T-RESET
   $8000 [: LIM-REFUSED ;] WITH-ROOM
   WBP-EXIT ;
[then]

;package
;using
