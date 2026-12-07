\ suite.f - package TEST: suite, group and test registration and the run loop.
\ A project adapter installs the hooks (SETUP! through
\ STDIN-RUNNER!); fixture helper words belong in a private package, not
\ global stemmed names.
\ STORAGE CLASS. PROCESS-WIDE: the tests, group table, argument buffer and
\ hooks are one per process; one task registers and runs a suite.

require src/lib/error.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/span.f
require src/lib/vector.f

package TEST

128 constant NAME-CAP
1024 constant STDIN-CAP
0 constant GROUP-PARALLEL
1 constant GROUP-SEQUENTIAL
0 constant ITEM-FILE
1 constant ITEM-STDIN

STRUCTURE item DERIVE addr
   BUFFER name NAME-CAP
   FIELD name-u n
   FIELD kind n
   FIELD group n
   FIELD arg-off n
   FIELD arg-count n
   FIELD preload-count n
   BUFFER input STDIN-CAP
   FIELD input-u n
   FIELD chosen bool
;STRUCTURE

STRUCTURE group DERIVE addr
   BUFFER name NAME-CAP
   FIELD name-u n
   FIELD mode n
;STRUCTURE

TYPED-VARIABLE ITEMS ^VEC:vector<item> SCRATCH-ONLY
TYPED-VARIABLE GROUPS ^VEC:vector<group> SCRATCH-ONLY
\ Each argument is its length in a cell, then its bytes; an item holds the
\ offset of its first.
TYPED-VARIABLE ARGS ^VEC:vector<u8> SCRATCH-ONLY

variable ITEM-RAN
variable CHOSEN?
variable GROUP-CUR
variable ARG-SCAN
variable DEF-ID
variable DEF-SCRIPT
variable DEF-ENTRIES
variable LAST-GROUP

defer SETUP ( -- )
defer TEARDOWN ( n -- )
defer DRAIN ( -- )
defer ARGS-BEGIN ( -- )
defer ARG+ ( str -- )
defer RUNNER ( str -- )
defer STDIN-RUNNER ( str str -- )

: TRUE ( -- bool )
   0 0= ;

: NOOP ( -- )
;

: ARG-DROP ( str -- )
   drop ;

: RUN-MISSING ( str -- )
   drop E-FS-OPEN throw ;

: STDIN-RUN-MISSING ( str str -- )
   drop drop E-FS-OPEN throw ;

: CAP-CHECK ( n n -- ) {: u:n cap:n :}
   u 0 < if E-STR-BOUNDS throw then
   u cap > if E-STR-CAPACITY throw then ;

\ A build leaves ITEMS, GROUPS and ARGS out, so the first use in a built
\ program makes each vector.
: ITEM-VEC ( -- ^VEC:vector<item> )
   ITEMS @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] item VEC:NEW ITEMS !
   then
   ITEMS @ ;

: GROUP-VEC ( -- ^VEC:vector<group> )
   GROUPS @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] group VEC:NEW GROUPS !
   then
   GROUPS @ ;

: ARG-VEC ( -- ^VEC:vector<u8> )
   ARGS @ NULL-PTR = if
      HEAP:ALLOCATOR VEC:NEW-BYTES ARGS !
   then
   ARGS @ ;

: ITEM-COUNT ( -- n )
   ITEM-VEC VEC:COUNT ;

: ITEM-REC ( n -- ^item )
   ITEM-VEC swap VEC:AT ;

: GROUP-REC ( n -- ^group )
   GROUP-VEC swap VEC:AT ;

: ITEM-NAME-BUF ( n -- ^u8 )
   ITEM-REC ITEM-NAME SPAN:$ STR:DATA ;

: ITEM-STDIN-BUF ( n -- ^u8 )
   ITEM-REC ITEM-INPUT SPAN:$ STR:DATA ;

: GROUP-NAME-BUF ( n -- ^u8 )
   GROUP-REC GROUP-NAME SPAN:$ STR:DATA ;

: ITEM-NAME! ( str n -- ) {: s:str id:n :}
   s STR:LEN NAME-CAP CAP-CHECK
   s STR:DATA id ITEM-NAME-BUF s STR:LEN BYTE-COPY
   s STR:LEN id ITEM-REC ITEM-NAME-U ! ;

: GROUP-NAME! ( str n -- ) {: s:str id:n :}
   s STR:LEN NAME-CAP CAP-CHECK
   s STR:DATA id GROUP-NAME-BUF s STR:LEN BYTE-COPY
   s STR:LEN id GROUP-REC GROUP-NAME-U ! ;

: ITEM-STDIN! ( str n -- ) {: s:str id:n :}
   s STR:LEN STDIN-CAP CAP-CHECK
   s STR:DATA id ITEM-STDIN-BUF s STR:LEN BYTE-COPY
   s STR:LEN id ITEM-REC ITEM-INPUT-U ! ;

: ITEM-NAME$ ( n -- str ) {: id:n :}
   id ITEM-NAME-BUF
   id ITEM-REC ITEM-NAME-U @ >str ;

: GROUP-NAME$ ( n -- str ) {: id:n :}
   id GROUP-NAME-BUF
   id GROUP-REC GROUP-NAME-U @ >str ;

: ITEM-STDIN$ ( n -- str ) {: id:n :}
   id ITEM-STDIN-BUF
   id ITEM-REC ITEM-INPUT-U @ >str ;

: ITEM-GROUP@ ( n -- n )
   ITEM-REC ITEM-GROUP @ ;

: ITEM-KIND@ ( n -- n )
   ITEM-REC ITEM-KIND @ ;

: ITEM-ARG-OFF@ ( n -- n )
   ITEM-REC ITEM-ARG-OFF @ ;

: ITEM-ARG-COUNT@ ( n -- n )
   ITEM-REC ITEM-ARG-COUNT @ ;

: ITEM-PRELOAD-COUNT@ ( n -- n )
   ITEM-REC ITEM-PRELOAD-COUNT @ ;

: GROUP-MODE@ ( n -- n )
   GROUP-REC GROUP-MODE @ ;

\ A token that must be there. Never name it `parse-name`: the wordlist is
\ case-insensitive, so a private PARSE-NAME shadows the engine's word for every
\ later definition in this package, and PARSE-ARGS' end-of-input branch then
\ answers E-STR-BOUNDS instead of the test rejection.
: REQUIRED-NAME ( -- str )
   parse-name dup STR:LEN 0= if drop E-STR-BOUNDS throw then ;

: RESERVED-NAME? ( str -- bool ) {: s:str :}
   s s" GROUP"       STR:=CI
   s s" SUITE"       STR:=CI or
   s s" SUITE-STDIN" STR:=CI or
   s s" ;GROUP"      STR:=CI or
   s s" ;SUITE"      STR:=CI or
   s s" SEQ"         STR:=CI or
   s s" PARA"        STR:=CI or ;

: MODE-OF ( str -- n ) {: s:str :}
   s s" SEQ"  STR:=CI if GROUP-SEQUENTIAL else
   s s" PARA" STR:=CI if GROUP-PARALLEL else
      E-SUITE-MODE throw
   then then ;

: CHECK-NAME ( str -- str )
   dup STR:LEN 0= if drop E-SUITE-NAME throw then
   dup RESERVED-NAME? if drop E-SUITE-NAME throw then ;

: MODE-TOKEN ( -- n )
   REQUIRED-NAME MODE-OF ;

: NAME-TOKEN ( -- str )
   REQUIRED-NAME CHECK-NAME ;

: ;SUITE? ( str -- bool )              \ suite terminator: qualified TEST:;SUITE or bare ;SUITE under `using TEST`
   dup s" TEST:;SUITE" STR:= if drop TRUE exit then
   s" ;SUITE" STR:= ;

: UNQUALIFIED ( str -- str ) {: s:str :}
   s STR:LEN 5 > if s STR:DATA 5 >str s" TEST:" STR:=CI if s STR:DATA 5 + s STR:LEN 5 - >str exit then then
   s ;

\ A test opener, bare or TEST:-qualified. Such a token can never be an argument:
\ the test before it was never closed, so its argument list ran on into this test.
\ SEQ/PARA are absent on purpose — they are mode tokens, reserved only as names.
: ITEM-KEYWORD? ( str -- bool )
   UNQUALIFIED {: s:str :}
   s s" SUITE"          STR:=CI
   s s" SUITE-STDIN"    STR:=CI or
   s s" GROUP"          STR:=CI or
   s s" ;GROUP"         STR:=CI or ;

: ITEM-ALLOC ( -- n )
   ITEM-COUNT
   ITEM-VEC VEC:PUSH drop ;

: GROUP-ALLOC ( -- n )
   GROUP-VEC VEC:COUNT
   GROUP-VEC VEC:PUSH drop ;

: GROUP-ADD ( str n -- n ) {: s:str mode:n :}
   GROUP-ALLOC {: id:n :}
   s id GROUP-NAME!
   mode id GROUP-REC GROUP-MODE !
   id ;

: DEFAULT-GROUP ( -- )
   s" default" GROUP-PARALLEL GROUP-ADD GROUP-CUR ! ;

: ARG-AT ( n -- ^u8 )
   ARG-VEC swap VEC:AT ;

\ The argument at byte offset n; registering another may move its bytes.
: ARG$ ( n -- str ) {: off:n :}
   off cell + ARG-AT
   off ARG-AT LE:U64@ >str ;

: ARG-NEXT ( n -- n )
   dup ARG$ STR:LEN + cell + ;

: ARG-WRITE ( str -- ) {: s:str :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   ARG-VEC VEC:COUNT {: off:n :}
   ARG-VEC off cell + VEC:RESIZE
   s STR:LEN off ARG-AT LE:U64!
   s ARG-VEC VEC:APPEND ;

: ITEM-ADD-ARG ( str n -- ) {: s:str id:n :}
   s ARG-WRITE
   id ITEM-ARG-COUNT@ 1+ id ITEM-REC ITEM-ARG-COUNT ! ;

: ITEM-ARGS-BEGIN ( n -- ) {: id:n :}
   id ITEM-REC {: it:^ :}
   ARG-VEC VEC:COUNT it ITEM-ARG-OFF !
   0 it ITEM-ARG-COUNT !
   0 it ITEM-PRELOAD-COUNT ! ;

: ITEM-UNTERMINATED ( n -- ) {: id:n :}
   s" test: " type id ITEM-NAME$ type s"  has no ;SUITE" type cr
   E-SUITE-TEST throw ;

: ITEM-BAD-ENTRIES ( n -- ) {: id:n :}
   s" test: " type id ITEM-NAME$ type s"  has invalid ENTRIES boundary" type cr
   E-SUITE-TEST throw ;

: ENTRY-PRESENT? ( n -- bool ) {: id:n :}
   id ITEM-ARG-COUNT@ id ITEM-PRELOAD-COUNT@ > ;

\ One token of a test's argument list. A test ends at ;SUITE and nowhere else, so
\ the end of input and a test keyword are both the missing terminator, named.
: ARG-TOKEN ( str n -- ) {: s:str id:n :}
   s ;SUITE? if
      DEF-ENTRIES @ if id ENTRY-PRESENT? 0= if id ITEM-BAD-ENTRIES then then
      -1 DEF-ID ! exit
   then
   s STR:LEN 0= if id ITEM-UNTERMINATED then
   s ITEM-KEYWORD? if id ITEM-UNTERMINATED then
   s s" --" STR:= if
      DEF-ENTRIES @ if id ENTRY-PRESENT? 0= if id ITEM-BAD-ENTRIES then then
      0 0= DEF-SCRIPT !
   then
   DEF-SCRIPT @ 0= if
      s s" ENTRIES" STR:=CI if
         DEF-ENTRIES @ if id ITEM-BAD-ENTRIES then
         id ITEM-ARG-COUNT@ id ITEM-REC ITEM-PRELOAD-COUNT !
         0 0= DEF-ENTRIES ! exit
      then
   then
   s id ITEM-ADD-ARG ;

: PARSE-ARGS ( n -- ) {: id:n :}
   0 DEF-ID !
   0 DEF-SCRIPT !
   0 DEF-ENTRIES !
   begin DEF-ID @ 0= while
      parse-name id ARG-TOKEN
   repeat ;

: ITEM-ADD ( n str str -- ) {: kind:n name:str inptr:str :}
   ITEM-ALLOC {: id:n :}
   name id ITEM-NAME!
   kind id ITEM-REC ITEM-KIND !
   GROUP-CUR @ id ITEM-REC ITEM-GROUP !
   inptr id ITEM-STDIN!
   TRUE 0= id ITEM-REC ITEM-CHOSEN !
   id ITEM-ARGS-BEGIN
   id PARSE-ARGS ;

: SEQUENTIAL? ( n -- bool )
   ITEM-GROUP@ GROUP-MODE@ GROUP-SEQUENTIAL = ;

: ITEM-ARGS-FEED ( n -- ) {: id:n :}
   id ITEM-ARG-OFF@ ARG-SCAN !
   id ITEM-ARG-COUNT@ 0 ?do
      ARG-SCAN @ ARG$ ARG+
      ARG-SCAN @ ARG-NEXT ARG-SCAN !
   loop ;

: ITEM-RUN-FILE ( n -- ) {: id:n :}
   ARGS-BEGIN
   id ITEM-ARGS-FEED
   id ITEM-NAME$ RUNNER ;

: ITEM-RUN-STDIN ( n -- ) {: id:n :}
   ARGS-BEGIN
   id ITEM-ARGS-FEED
   id ITEM-STDIN$ id ITEM-NAME$ STDIN-RUNNER ;

: ITEM-DISPATCH ( n -- ) {: id:n :}
   id ITEM-KIND@
   case
      ITEM-FILE of id ITEM-RUN-FILE endof
      ITEM-STDIN of id ITEM-RUN-STDIN endof
      E-TBL-FIELD throw
   endcase ;

: GROUP-HEADER? ( n -- bool ) {: gid:n :}
   gid LAST-GROUP @ <> ;

: GROUP-HEADER ( n -- ) {: gid:n :}
   gid GROUP-HEADER? if
      gid GROUP-MODE@ GROUP-SEQUENTIAL = if DRAIN then
      s" GROUP: " type gid GROUP-NAME$ type
      gid GROUP-MODE@ GROUP-SEQUENTIAL = if s"  (sequential)" else s"  (parallel)" then
      type cr
      gid LAST-GROUP !
   then ;

: ITEM-RUN ( n -- ) {: id:n :}
   id ITEM-GROUP@ GROUP-HEADER
   id SEQUENTIAL? if DRAIN then
   id ITEM-DISPATCH
   ITEM-RAN @ 1+ ITEM-RAN !
   id SEQUENTIAL? if DRAIN then ;

: RUNS? ( n -- bool )
   {: id:n :}
   CHOSEN? @ 0= if TRUE exit then
   id ITEM-REC ITEM-CHOSEN @ ;

: RUN-BODY ( -- )
   -1 LAST-GROUP !
   ITEM-COUNT 0 ?do
      i RUNS? if i ITEM-RUN then
   loop
   DRAIN ;

: RUN-ACT ( -- )
   SETUP
   [: RUN-BODY ;] catch {: rc:n :}
   rc TEARDOWN
   rc 0 <> if rc throw then ;

public

EXPORT ITEM-NAME$

: SETUP! ( [ -- ] -- )
   is SETUP ;

: TEARDOWN! ( [ n -- ] -- )
   is TEARDOWN ;

: DRAIN! ( [ -- ] -- )
   is DRAIN ;

: ARGS-BEGIN! ( [ -- ] -- )
   is ARGS-BEGIN ;

: ARG+! ( [ str -- ] -- )
   is ARG+ ;

: RUNNER! ( [ str -- ] -- )
   is RUNNER ;

: STDIN-RUNNER! ( [ str str -- ] -- )
   is STDIN-RUNNER ;

: ITEMS-REGISTERED ( -- n )
   ITEM-COUNT ;

: ITEMS-RUN ( -- n )
   ITEM-RAN @ ;

\ Mark every item with this name; answer whether one has it. Once any is marked,
\ RUN and VISIT-LOAD-FILES skip the unmarked ones.
: ONLY ( str -- bool )
   {: s:str :}
   TRUE 0=
   ITEM-COUNT 0 ?do
      i ITEM-NAME$ s STR:= if
         TRUE i ITEM-REC ITEM-CHOSEN !
         TRUE CHOSEN? !
         drop TRUE
      then
   loop ;

\ Visit the source files before a test's script separator. The registry is the
\ authority for what the adapter passes after --load; the same file can belong
\ to several tests with different argv.
: VISIT-ITEM-FILES ( n [ n bool str -- ] -- ) {: id:n visit :}
   id ITEM-ARG-OFF@
   id ITEM-ARG-COUNT@ 0 ?do
      dup ARG$ {: path:str :}
      path s" --" STR:= if drop unloop exit then
      id i id ITEM-PRELOAD-COUNT@ >= path visit execute
      ARG-NEXT
   loop drop ;

: VISIT-LOAD-FILES ( [ n bool str -- ] -- ) {: visit :}
   ITEM-COUNT 0 ?do i RUNS? if i visit VISIT-ITEM-FILES then loop ;

: DEFAULTS ( -- )
   [: NOOP ;] SETUP!
   [: drop ;] TEARDOWN!
   [: NOOP ;] DRAIN!
   [: NOOP ;] ARGS-BEGIN!
   [: ARG-DROP ;] ARG+!
   [: RUN-MISSING ;] RUNNER!
   [: STDIN-RUN-MISSING ;] STDIN-RUNNER! ;

: RESET ( -- )
   ITEM-VEC 0 VEC:RESIZE
   0 ITEM-RAN !
   0 CHOSEN? !
   GROUP-VEC 0 VEC:RESIZE
   ARG-VEC 0 VEC:RESIZE
   DEFAULT-GROUP ;

\ `TEST:GROUP SEQ|PARA name` ... `TEST:;GROUP`; PARA tests start without waiting
\ for each other, so a test that needs an idle pool belongs in a SEQ group.
: GROUP ( -- )
   MODE-TOKEN {: mode:n :}
   NAME-TOKEN {: s:str :}
   s mode GROUP-ADD GROUP-CUR ! ;

: ;GROUP ( -- )
   0 GROUP-CUR ! ;

: SUITE ( -- )
   REQUIRED-NAME {: name:str :}
   ITEM-FILE name s" " ITEM-ADD ;

: SUITE-STDIN ( -- )
   REQUIRED-NAME {: name:str :}
   REQUIRED-NAME {: inptr:str :}
   ITEM-STDIN name inptr ITEM-ADD ;

: ;SUITE ( -- )
;

\ What each opener reads, so the source pre-verifier checks what follows it
\ (docs/forth-card.md § 3).
parses: GROUP 2
parses-through: SUITE 1 ( ;SUITE TEST:;SUITE )
parses-through: SUITE-STDIN 2 ( ;SUITE TEST:;SUITE )

\ Called once. Offers tests to their runner in registration order between SETUP
\ and TEARDOWN, which receives the run's throw code; RUN rethrows it. DRAIN runs
\ on entry to a SEQ group, before and after each of its tests, and once at the
\ end. A test whose arguments reach another test keyword or the end of input
\ throws E-SUITE-TEST (`test: <name> has no ;SUITE`).
: RUN ( -- )
   RUN-ACT ;

DEFAULTS
RESET

;package
