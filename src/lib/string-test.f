\ string-test.f - focused tests for checked stdlib string helpers.
\ Run: bin/hb --load src/lib/string-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/test/guard-page.f
require src/lib/fmt.f
require src/core/exit-status.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/time.f
require src/lib/time-cpu.f

64 constant STR-TEST-BUF-LEN
44 constant STR-TEST-COMMA
45 constant STR-TEST-DASH
124 constant STR-TEST-BAR
65 constant STR-TEST-A-CHAR

variable STR-TEST-N
variable STR-TEST-FAIL
TYPED-VARIABLE STR-TEST-SPLIT-A ^u8
variable STR-TEST-SPLIT-U
variable STR-TEST-SPLIT-NEXT
variable STR-TEST-SPLIT-OK
variable STR-TEST-EACH-N
variable STR-TEST-BYTE-VIEW-CELL
create STR-TEST-BUF STR-TEST-BUF-LEN allot
create STR-TEST-LEFT-WS
   STR:TAB c, STR:LF c, 97 c, 98 c, 99 c,
create STR-TEST-RIGHT-WS
   97 c, 98 c, 99 c, STR:TAB c, STR:LF c,
create STR-TEST-BYTEPLUS
   65 c, 66 c, 67 c,
create STR-TEST-ORDER-LOW
   0 c, 127 c,
create STR-TEST-ORDER-HIGH
   0 c, 128 c,
16 BUFFER: STR-TEST-BUF2
variable STR-TEST-BUF2-LEN
\ Byte i of a builder test's text is i mod STR-TEST-BIG-LEN mod 251, so a
\ lost or misplaced byte shows.
5000 constant STR-TEST-BIG-LEN
STR-TEST-BIG-LEN BUFFER: STR-TEST-BIG

: STR-ASSERT ( bool -- )
   STR-TEST-N @ 1+ STR-TEST-N !
   0= if
      s" string-test: assertion " type STR-TEST-N @ FMT:.INT s"  failed" type cr
      STR-TEST-FAIL @ 1+ STR-TEST-FAIL !
   then ;

: STR-ASSERT= ( n n -- )
   = STR-ASSERT ;

: STR-ASSERT$ ( str str -- )
   STR:= STR-ASSERT ;

: STR-CHECK-REJECTS ( str -- )
   CHECK-QUIET-CANDIDATE! 0 STR-ASSERT= ;

: STR-SPLIT-CHECK ( str n n str n bool -- ) {: s:str sep start exp:str exp-next exp-ok :}
   s sep start STR:SPLIT-NEXT
   STR-TEST-SPLIT-OK !
   STR-TEST-SPLIT-NEXT !
   dup STR:LEN STR-TEST-SPLIT-U !
   STR:DATA STR-TEST-SPLIT-A !
   STR-TEST-SPLIT-A @ STR-TEST-SPLIT-U @ >str exp STR-ASSERT$
   STR-TEST-SPLIT-NEXT @ exp-next STR-ASSERT=
   exp-ok if
      STR-TEST-SPLIT-OK @ 0= 0= STR-ASSERT
   else
      STR-TEST-SPLIT-OK @ 0= STR-ASSERT
   then ;

: STR-PARSE-CHECK ( str n bool -- ) {: s:str want ok :}
   s STR:>NUMBER? MATCH option
     none OF ok 0= STR-ASSERT ENDOF
     some OF ok STR-ASSERT want STR-ASSERT= ENDOF
   ;MATCH ;

: STR-TEST-BYTE ( n -- n ) STR-TEST-BIG-LEN mod 251 mod ;

: STR-TEST-BIG-FILL ( -- )
   STR-TEST-BIG-LEN 0 ?do i STR-TEST-BYTE >U8 STR-TEST-BIG i + c! loop ;

: STR-TEST-BIG$ ( -- str ) STR-TEST-BIG STR-TEST-BIG-LEN >str ;

: STR-TEST-PATTERN? ( str -- bool ) {: t:str :}
   t STR:LEN 0 ?do
      t STR:DATA i + c@ i STR-TEST-BYTE = 0= if unloop false exit then
   loop true ;

: STR-TEST-SB-BYTES ( -- )
   SB-RESET
   3000 0 ?do i STR-TEST-BYTE SB-APPEND-C loop
   SB$ STR:LEN 3000 STR-ASSERT=
   SB$ STR-TEST-PATTERN? STR-ASSERT ;

: STR-TEST-SB-BIG ( -- )
   SB-RESET
   STR-TEST-BIG$ SB-APPEND
   SB$ STR-TEST-BIG$ STR-ASSERT$ ;

\ SB$ appended to itself until a growth moves the text, so the last append
\ reads its source from the block the growth left.
: STR-TEST-SB-SELF ( -- )
   SB-RESET
   STR-TEST-BIG$ SB-APPEND
   begin SB$ STR:DATA  SB$ SB-APPEND  SB$ STR:DATA = 0= until
   SB$ STR:LEN STR-TEST-BIG-LEN mod 0 STR-ASSERT=
   SB$ STR-TEST-PATTERN? STR-ASSERT ;

\ A text taken before the growth that moves the text reads its bytes after it.
: STR-TEST-SB-KEPT ( -- )
   SB-RESET
   STR-TEST-BIG$ SB-APPEND
   SB$ {: was:str :}
   begin STR-TEST-BIG$ SB-APPEND  SB$ STR:DATA was STR:DATA = 0= until
   was STR-TEST-BIG$ STR-ASSERT$ ;

\ More than BLOCK-HEAP's largest request on every target.
: STR-TEST-SB-HUGE ( -- )
   s" x" STR:DATA 1 48 lshift >str SB-APPEND ;

: STR-TEST-BUILDER ( -- )
   SB-RESET
   s" ab" SB-APPEND
   99 SB-APPEND-C
   SB$ s" abc" STR-ASSERT$
   SB-RESET
   s" alpha" SB-APPEND
   STR-TEST-DASH SB-APPEND-C
   s" beta" SB-APPEND
   SB$ s" alpha-beta" STR-ASSERT$
   STR-TEST-BIG-FILL
   STR-TEST-SB-BYTES
   STR-TEST-SB-BIG
   STR-TEST-SB-SELF
   STR-TEST-SB-KEPT
   SB-RESET
   s" ab" SB-APPEND
   [: STR-TEST-SB-HUGE ;] catch E-MEM-MAP STR-ASSERT=
   SB$ s" ab" STR-ASSERT$
   STR-TEST-BYTE-VIEW-CELL BYTE-VIEW
      STR-TEST-BYTE-VIEW-CELL 0 STRUCT-BYTE+ = STR-ASSERT
   STR-TEST-A-CHAR STR-TEST-BYTE-VIEW-CELL BYTE-VIEW c!
   STR-TEST-BYTE-VIEW-CELL BYTE-VIEW c@ STR-TEST-A-CHAR STR-ASSERT=
   STR-TEST-BYTEPLUS 1 BYTE+ c@ STR-TEST-A-CHAR 1+ STR-ASSERT=
   STR-TEST-BYTEPLUS 2 BYTE@ STR-TEST-A-CHAR 2 + STR-ASSERT=
   s" BAD-BYTE-VIEW-LOAD ( ^a -- n ) BYTE-VIEW @" STR-CHECK-REJECTS
   s" BAD-BYTE-VIEW-STORE ( n ^a -- ) BYTE-VIEW !" STR-CHECK-REJECTS
   s" BAD-BYTE-VIEW-WIDEN ( ^a -- ^cell ) BYTE-VIEW" STR-CHECK-REJECTS
   s" BAD-BYTE-PLUS-RESULT ( ^u8 n -- n ) BYTE+" STR-CHECK-REJECTS
   s" BAD-BYTE-AT-RESULT ( ^u8 n -- ^u8 ) BYTE@" STR-CHECK-REJECTS
   s" BAD-BYTE-COPY-LEN ( ^u8 ^u8 off -- ) BYTE-COPY-LEN" STR-CHECK-REJECTS
   s" BAD-SB-APPEND-LEN ( ^u8 off -- ) SB-APPEND" STR-CHECK-REJECTS
   SB-RESET ;

: STR-TEST-BUF-OVERFLOW ( -- )
   15 >LEN STR-TEST-BUF2-LEN !
   s" xx" STR-TEST-BUF2 16 STR-TEST-BUF2-LEN BUF-APPEND ;

: STR-TEST-BUFFER ( -- )
   STR-TEST-BUF2-LEN BUF-RESET
   s" hi" STR-TEST-BUF2 16 STR-TEST-BUF2-LEN BUF-APPEND
   33 STR-TEST-BUF2 16 STR-TEST-BUF2-LEN BUF-APPEND-C
   STR-TEST-BUF2 STR-TEST-BUF2-LEN BUF-LEN@ >str s" hi!" STR-ASSERT$
   [: STR-TEST-BUF-OVERFLOW ;] catch E-STR-CAPACITY STR-ASSERT=
   s" BAD-BUF-RESET ( ^n -- ) BUF-RESET" STR-CHECK-REJECTS
   s" BAD-BUF-LEN@ ( ^n -- n ) BUF-LEN@" STR-CHECK-REJECTS
   s" BAD-BUF-APPEND-LEN ( ^u8 off ^u8 len ^len -- ) BUF-APPEND-LEN" STR-CHECK-REJECTS ;

: STR-TEST-SPLIT ( -- )
   s" a,b,c" STR-TEST-COMMA 0 s" a" 2 STR:TRUE STR-SPLIT-CHECK
   s" a,b,c" STR-TEST-COMMA 2 s" b" 4 STR:TRUE STR-SPLIT-CHECK
   s" a,b,c" STR-TEST-COMMA 4 s" c" 6 STR:TRUE STR-SPLIT-CHECK
   s" a,b,c" STR-TEST-COMMA 6 s" " 6 STR:FALSE STR-SPLIT-CHECK
   s" ,a,," STR-TEST-COMMA 0 s" " 1 STR:TRUE STR-SPLIT-CHECK
   s" ,a,," STR-TEST-COMMA 1 s" a" 3 STR:TRUE STR-SPLIT-CHECK
   s" ,a,," STR-TEST-COMMA 3 s" " 4 STR:TRUE STR-SPLIT-CHECK
   s" ,a,," STR-TEST-COMMA 4 s" " 5 STR:TRUE STR-SPLIT-CHECK
   s" " STR-TEST-COMMA 0 s" " 1 STR:TRUE STR-SPLIT-CHECK
   s" " STR-TEST-COMMA 1 s" " 1 STR:FALSE STR-SPLIT-CHECK ;

: STR-TEST-SLICE ( -- )
   s" hello" {: s:str :}
   s 1 3 STR:SLICE s" ell" STR-ASSERT$
   s 0 5 STR:SLICE s" hello" STR-ASSERT$
   s 5 0 STR:SLICE STR:LEN 0 STR-ASSERT=
   s 0 0 STR:SLICE STR:LEN 0 STR-ASSERT=
   s 1 3 STR:SLICE STR:DATA s STR:DATA 1 + = STR-ASSERT ;

: STR-TEST-EACH-PIECE ( str -- )
   STR-TEST-EACH-N @ 0 > if STR-TEST-BAR SB-APPEND-C then
   SB-APPEND 1 STR-TEST-EACH-N +! ;

\ The pieces joined with `|` and their count.
: STR-EACH-CHECK ( str n str n -- ) {: s:str sep exp:str count :}
   SB-RESET 0 STR-TEST-EACH-N !
   s sep [: STR-TEST-EACH-PIECE ;] STR:EACH-SPLIT
   SB$ exp STR-ASSERT$
   STR-TEST-EACH-N @ count STR-ASSERT= ;

: STR-TEST-EACH-SPLIT ( -- )
   s" a,b,c" STR-TEST-COMMA s" a|b|c" 3 STR-EACH-CHECK
   s" ,a,," STR-TEST-COMMA s" |a||" 4 STR-EACH-CHECK
   s" " STR-TEST-COMMA s" " 1 STR-EACH-CHECK
   s" a-b,c" STR-TEST-DASH s" a|b,c" 2 STR-EACH-CHECK ;

\ The before text also starts at the given text's first byte.
: STR-CUT-CHECK ( str n str str bool -- )
   {: s:str c:n exp-before:str exp-after:str exp-ok:bool :}
   s c STR:CUT {: before:str after:str ok:bool :}
   before exp-before STR-ASSERT$
   after exp-after STR-ASSERT$
   ok bool>n exp-ok bool>n STR-ASSERT=
   before STR:DATA s STR:DATA = STR-ASSERT ;

: STR-TEST-CUT ( -- )
   s" ,ab" STR-TEST-COMMA s" " s" ab" STR:TRUE STR-CUT-CHECK
   s" ab," STR-TEST-COMMA s" ab" s" " STR:TRUE STR-CUT-CHECK
   s" a,b" STR-TEST-COMMA s" a" s" b" STR:TRUE STR-CUT-CHECK
   s" a,b,c" STR-TEST-COMMA s" a" s" b,c" STR:TRUE STR-CUT-CHECK
   s" abc" STR-TEST-COMMA s" abc" s" " STR:FALSE STR-CUT-CHECK
   s" " STR-TEST-COMMA s" " s" " STR:FALSE STR-CUT-CHECK ;

: STR-TEST-PARSE ( -- )
   s" 12345" 12345 STR:TRUE STR-PARSE-CHECK
   s" -456" -456 STR:TRUE STR-PARSE-CHECK
   s" +77" 77 STR:TRUE STR-PARSE-CHECK
   s" " 0 STR:FALSE STR-PARSE-CHECK
   s" abc" 0 STR:FALSE STR-PARSE-CHECK
   s" 12x" 0 STR:FALSE STR-PARSE-CHECK
   s" 9223372036854775807" STR:MAX-I64 STR:TRUE STR-PARSE-CHECK
   s" -9223372036854775808" STR:MIN-I64 STR:TRUE STR-PARSE-CHECK
   s" 9223372036854775808" 0 STR:FALSE STR-PARSE-CHECK
   s" -9223372036854775809" 0 STR:FALSE STR-PARSE-CHECK ;

: STR-PARSE-SOME ( str n [ str -- option<n> ] -- ) {: s:str want:n q :}
   s q execute MATCH option
     none OF 0 0= 0= ENDOF
     some OF want = ENDOF
   ;MATCH STR-ASSERT ;
: STR-PARSE-NONE ( str [ str -- option<n> ] -- ) {: s:str q :}
   s q execute MATCH option
     none OF 0 0= ENDOF
     some OF drop 0 0= 0= ENDOF
   ;MATCH STR-ASSERT ;
: STR-TEST-PARSE-OPTION ( -- )
   s" 42" 42 [: STR:PARSE-POS ;] STR-PARSE-SOME
   s" 0" 0 [: STR:PARSE-POS ;] STR-PARSE-SOME
   s" abc" [: STR:PARSE-POS ;] STR-PARSE-NONE
   s" 9223372036854775808" [: STR:PARSE-POS ;] STR-PARSE-NONE
   s" 456" -456 [: STR:PARSE-NEG ;] STR-PARSE-SOME
   s" 9223372036854775808" STR:MIN-I64 [: STR:PARSE-NEG ;] STR-PARSE-SOME
   s" 4x6" [: STR:PARSE-NEG ;] STR-PARSE-NONE
   s" 9223372036854775809" [: STR:PARSE-NEG ;] STR-PARSE-NONE
   s" 77" 77 [: STR:>NUMBER? ;] STR-PARSE-SOME
   s" nope" [: STR:>NUMBER? ;] STR-PARSE-NONE
   s" 00000000000000000000" 0 [: STR:>NUMBER? ;] STR-PARSE-SOME
   s" 00000000000000000000123" 123 [: STR:>NUMBER? ;] STR-PARSE-SOME
   s" -0000000000009223372036854775808" STR:MIN-I64 [: STR:>NUMBER? ;] STR-PARSE-SOME
   s" 00009223372036854775808" [: STR:>NUMBER? ;] STR-PARSE-NONE
   s" 0" 0 [: STR:HEX>NUMBER? ;] STR-PARSE-SOME
   s" ff" 255 [: STR:HEX>NUMBER? ;] STR-PARSE-SOME
   s" FF" 255 [: STR:HEX>NUMBER? ;] STR-PARSE-SOME
   s" 4008000000000000" $4008000000000000 [: STR:HEX>NUMBER? ;] STR-PARSE-SOME
   s" FFFFFFFFFFFFFFFF" -1 [: STR:HEX>NUMBER? ;] STR-PARSE-SOME
   s" 00000000000000001" [: STR:HEX>NUMBER? ;] STR-PARSE-NONE
   s" " [: STR:HEX>NUMBER? ;] STR-PARSE-NONE
   s" 0x10" [: STR:HEX>NUMBER? ;] STR-PARSE-NONE
   s" -1" [: STR:HEX>NUMBER? ;] STR-PARSE-NONE
   s" 1G" [: STR:HEX>NUMBER? ;] STR-PARSE-NONE ;

: STR-TEST-HEX-DIGIT ( -- )
   [char] 0 STR:HEX-DIGIT-VALUE 0 STR-ASSERT=
   [char] 9 STR:HEX-DIGIT-VALUE 9 STR-ASSERT=
   [char] A STR:HEX-DIGIT-VALUE 10 STR-ASSERT=
   [char] F STR:HEX-DIGIT-VALUE 15 STR-ASSERT=
   [char] a STR:HEX-DIGIT-VALUE 10 STR-ASSERT=
   [char] f STR:HEX-DIGIT-VALUE 15 STR-ASSERT=
   [char] 0 STR:HEX-DIGIT? STR-ASSERT
   [char] 9 STR:HEX-DIGIT? STR-ASSERT
   [char] A STR:HEX-DIGIT? STR-ASSERT
   [char] F STR:HEX-DIGIT? STR-ASSERT
   [char] a STR:HEX-DIGIT? STR-ASSERT
   [char] f STR:HEX-DIGIT? STR-ASSERT
   [char] / STR:HEX-DIGIT? 0= STR-ASSERT
   [char] : STR:HEX-DIGIT? 0= STR-ASSERT
   [char] @ STR:HEX-DIGIT? 0= STR-ASSERT
   [char] G STR:HEX-DIGIT? 0= STR-ASSERT
   [char] ` STR:HEX-DIGIT? 0= STR-ASSERT
   [char] g STR:HEX-DIGIT? 0= STR-ASSERT ;

: STR-TEST-ALNUM ( -- )
   [char] 0 STR:ALNUM? STR-ASSERT
   [char] 9 STR:ALNUM? STR-ASSERT
   [char] A STR:ALNUM? STR-ASSERT
   [char] Z STR:ALNUM? STR-ASSERT
   [char] a STR:ALNUM? STR-ASSERT
   [char] z STR:ALNUM? STR-ASSERT
   [char] / STR:ALNUM? 0= STR-ASSERT
   [char] : STR:ALNUM? 0= STR-ASSERT
   [char] @ STR:ALNUM? 0= STR-ASSERT
   [char] [ STR:ALNUM? 0= STR-ASSERT
   [char] ` STR:ALNUM? 0= STR-ASSERT
   [char] { STR:ALNUM? 0= STR-ASSERT
   STR:SPACE STR:ALNUM? 0= STR-ASSERT
   0 STR:ALNUM? 0= STR-ASSERT
   127 STR:ALNUM? 0= STR-ASSERT
   200 STR:ALNUM? 0= STR-ASSERT ;

: STR-IDX>N ( option<idx> -- n )
   MATCH option
     none OF -1 ENDOF
     some OF IDX>N ENDOF
   ;MATCH ;

: STR-INDEX-OF>N ( str n -- n ) STR:INDEX-OF STR-IDX>N ;
: STR-FIND-SUB>N ( str str -- n ) STR:FIND-SUB STR-IDX>N ;
: STR-FIND-SUB-FROM>N ( str str n -- n ) STR:FIND-SUB-FROM STR-IDX>N ;

: STR-TEST-FIND-SUB-OPTION ( -- )
   s" abcdef" s" bcd" STR:FIND-SUB MATCH option
     none OF STR:FALSE ENDOF
     some OF IDX>N 1 = ENDOF
   ;MATCH STR-ASSERT
   s" abcdef" s" z" STR:FIND-SUB MATCH option
     none OF STR:TRUE ENDOF
     some OF drop STR:FALSE ENDOF
   ;MATCH STR-ASSERT ;

\ The quadratic search FIND-SUB-FROM replaced: the first offset of t in s
\ at or after start, else -1.
: STR-TEST-NAIVE ( str str n -- n )
   {: s:str t:str start:n :}
   start 0< start s STR:LEN > or if -1 exit then
   start begin dup s STR:LEN t STR:LEN - <= while
      dup s STR:DATA + t STR:LEN >str t STR:= if exit then
      1+
   repeat drop -1 ;

variable STR-TEST-SEED
24 BUFFER: STR-TEST-HAY
24 BUFFER: STR-TEST-NEEDLE

\ A value in [0, n) from a fixed-seed linear congruential sequence.
: STR-TEST-RAND ( n -- n )
   STR-TEST-SEED @ 6364136223846793005 * 1442695040888963407 +
   dup STR-TEST-SEED !
   33 rshift swap mod ;

\ Fewer than n random bytes from a and b at buf.
: STR-TEST-RAND$ ( ^u8 n -- str )
   {: buf len:n :}
   len STR-TEST-RAND {: u:n :}
   u 0 ?do 2 STR-TEST-RAND 97 + >U8 buf i + c! loop
   buf u >str ;

\ Against the naive search at every start from -1 to past the end;
\ two-letter texts are often periodic, so they reach both shift rules.
: STR-TEST-FIND-SUB-RANDOM ( -- )
   1 STR-TEST-SEED !
   3000 0 ?do
      STR-TEST-HAY 21 STR-TEST-RAND$ STR-TEST-NEEDLE 9 STR-TEST-RAND$
      {: s:str t:str :}
      s t STR-FIND-SUB>N  s t 0 STR-TEST-NAIVE STR-ASSERT=
      s STR:LEN 3 + 0 ?do
         s t i 1- STR-FIND-SUB-FROM>N  s t i 1- STR-TEST-NAIVE STR-ASSERT=
      loop
   loop ;

\ The quadratic count COUNT-SUB replaced: hits of t in s, each search
\ resuming after the last hit.
: STR-TEST-NAIVE-COUNT ( str str -- n )
   {: s:str t:str :}
   t STR:LEN 0= if 0 exit then
   0 0 begin dup s STR:LEN t STR:LEN - <= while
      dup s STR:DATA + t STR:LEN >str t STR:= if swap 1+ swap t STR:LEN + else 1+ then
   repeat drop ;

\ The quadratic search CONTAINS-CI? replaced.
: STR-TEST-NAIVE-CI ( str str -- bool )
   {: s:str t:str :}
   0 begin dup s STR:LEN t STR:LEN - <= while
      dup s STR:DATA + t STR:LEN >str t STR:=CI if drop STR:TRUE exit then
      1+
   repeat drop STR:FALSE ;

\ Fewer than n random bytes from a, b, A and B at buf.
: STR-TEST-RAND-CI$ ( ^u8 n -- str )
   {: buf len:n :}
   len STR-TEST-RAND {: u:n :}
   u 0 ?do
      2 STR-TEST-RAND 97 + 2 STR-TEST-RAND STR:SPACE * - >U8 buf i + c!
   loop
   buf u >str ;

\ Against the naive count and case-free search; folded, the texts have
\ two letters, so case-free needles are often periodic.
: STR-TEST-COUNT-CI-RANDOM ( -- )
   1 STR-TEST-SEED !
   3000 0 ?do
      STR-TEST-HAY 21 STR-TEST-RAND-CI$ STR-TEST-NEEDLE 9 STR-TEST-RAND-CI$
      {: s:str t:str :}
      s t STR:COUNT-SUB  s t STR-TEST-NAIVE-COUNT STR-ASSERT=
      s t STR:CONTAINS-CI? bool>n  s t STR-TEST-NAIVE-CI bool>n STR-ASSERT=
   loop ;

1048576 constant STR-TEST-MIB

\ n bytes of a, the last one b when tail is set.
: STR-TEST-RUN-OF ( n bool -- ^VEC:vector<u8> )
   {: n:n tail:bool :}
   HEAP:ALLOCATOR n [type] u8 VEC:NEW-N {: v:^VEC:vector<u8> :}
   n 0 ?do 97 v i VEC:AT c! loop
   tail if 98 v n 1- VEC:AT c! then
   v ;

\ Repeated bytes cost a naive search CPU time quadratic in the lengths, about
\ 24 s for each search here and over ten minutes for the case-free one;
\ 2 s is far above linear time.
: STR-TEST-LINEAR ( n -- )
   TIME:THREAD-CPU-NS swap - 2000 TIME:NS-PER-MS * < STR-ASSERT ;

: STR-TEST-REPEATED ( -- )
   STR-TEST-MIB false STR-TEST-RUN-OF {: a:^VEC:vector<u8> :}
   STR-TEST-MIB true STR-TEST-RUN-OF {: ab:^VEC:vector<u8> :}
   STR-TEST-MIB 2 / true STR-TEST-RUN-OF {: t:^VEC:vector<u8> :}
   TIME:THREAD-CPU-NS {: t0:n :}
   a VEC:BYTES t VEC:BYTES STR-FIND-SUB>N -1 STR-ASSERT=
   ab VEC:BYTES t VEC:BYTES STR-FIND-SUB>N STR-TEST-MIB 2 / STR-ASSERT=
   t0 STR-TEST-LINEAR
   TIME:THREAD-CPU-NS {: t1:n :}
   a VEC:BYTES t VEC:BYTES STR:COUNT-SUB 0 STR-ASSERT=
   t1 STR-TEST-LINEAR
   TIME:THREAD-CPU-NS {: t2:n :}
   a VEC:BYTES t VEC:BYTES STR:CONTAINS-CI? 0= STR-ASSERT
   t2 STR-TEST-LINEAR
   a VEC:DELETE  ab VEC:DELETE  t VEC:DELETE ;

\ The end of readable memory: a word that reads a byte of a span it should have
\ rejected faults here instead of answering.
: STR-TEST-EDGE ( -- ^u8 )
   0 0 GUARD-PAGE:TAIL ;

\ Equality must stay inside both spans, at every alignment and through NUL.
\ The guarded span ends at unreadable memory; the other is independently
\ aligned. A difference at each byte must remain visible after preceding NULs.
3 cells BUFFER: STR-TEST-EQ-BUF

: STR-TEST-EQ-SPANS ( -- )
   3 cells 0 ?do 0 STR-TEST-EQ-BUF i + c! loop
   2 cells 2 + 0 ?do
      i {: u:n :}
      u 0 GUARD-PAGE:TAIL {: a:^ :}
      CELL 0 ?do
         STR-TEST-EQ-BUF i + {: b:^ :}
         a u >str b u >str STR:= STR-ASSERT
         u 0 ?do
            128 b i + c!
            a u >str b u >str STR:= 0= STR-ASSERT
            0 b i + c!
         loop
      loop
   loop
   STR-TEST-EDGE 0 >str STR-TEST-EDGE 1 >str STR:= 0= STR-ASSERT
   STR-TEST-EDGE 1 >str STR-TEST-EDGE 0 >str STR:= 0= STR-ASSERT ;

: STR-TEST-ORDER ( -- )
   s" " s" " STR:< 0= STR-ASSERT
   s" " s" a" STR:< STR-ASSERT
   s" a" s" " STR:< 0= STR-ASSERT
   s" ab" s" ab" STR:< 0= STR-ASSERT
   s" ab" s" abc" STR:< STR-ASSERT
   s" abc" s" ab" STR:< 0= STR-ASSERT
   s" azzz" s" ba" STR:< STR-ASSERT
   s" ba" s" azzz" STR:< 0= STR-ASSERT
   s" abcdefghijkb" s" abcdefghijka" STR:< 0= STR-ASSERT
   s" abcdefghijka" s" abcdefghijkb" STR:< STR-ASSERT
   s" abcdefgb" s" abcdefha" STR:< STR-ASSERT
   s" abcdefghijkl" s" abcdefghijk" STR:< 0= STR-ASSERT
   s" abzzzzzz1" s" acaaaaaa1" STR:< STR-ASSERT
   s" acaaaaaa1" s" abzzzzzz1" STR:< 0= STR-ASSERT
   s" abcdefgh" s" abcdefgh1" STR:< STR-ASSERT
   s" abcdefgh1" s" abcdefgh" STR:< 0= STR-ASSERT
   STR-TEST-ORDER-LOW 2 >str STR-TEST-ORDER-HIGH 2 >str STR:< STR-ASSERT
   STR-TEST-ORDER-HIGH 2 >str STR-TEST-ORDER-LOW 2 >str STR:< 0= STR-ASSERT ;

: STR-TEST-INDEX-OF-OPTION ( -- )
   s" abcdef" 100 STR:INDEX-OF MATCH option
     none OF STR:FALSE ENDOF
     some OF IDX>N 3 = ENDOF
   ;MATCH STR-ASSERT
   s" abcdef" 120 STR:INDEX-OF MATCH option
     none OF STR:TRUE ENDOF
     some OF drop STR:FALSE ENDOF
   ;MATCH STR-ASSERT ;

s" abc" s" abc" STR:= STR-ASSERT
s" " s" " STR:= STR-ASSERT
s" abc" s" abd" STR:= 0= STR-ASSERT
s" abc" s" abcd" STR:= 0= STR-ASSERT
$41 STR:ASCII-LOWER $61 STR-ASSERT=
$5A STR:ASCII-LOWER $7A STR-ASSERT=
$7A STR:ASCII-LOWER $7A STR-ASSERT=
$40 STR:ASCII-LOWER $40 STR-ASSERT=
$5B STR:ASCII-LOWER $5B STR-ASSERT=
$C1 STR:ASCII-LOWER $C1 STR-ASSERT=
$DA STR:ASCII-LOWER $DA STR-ASSERT=
$FF STR:ASCII-LOWER $FF STR-ASSERT=
$61 STR:ASCII-UPPER $41 STR-ASSERT=
$7A STR:ASCII-UPPER $5A STR-ASSERT=
$5A STR:ASCII-UPPER $5A STR-ASSERT=
s" AbC" s" aBc" STR:=CI STR-ASSERT
s" AbCd" s" aBce" STR:=CI 0= STR-ASSERT
s" abcdef" s" abc" STR:STARTS-WITH? STR-ASSERT
s" abcdef" s" " STR:STARTS-WITH? STR-ASSERT
s" abcdef" s" abd" STR:STARTS-WITH? 0= STR-ASSERT
s" abc" s" abcdef" STR:STARTS-WITH? 0= STR-ASSERT
s" abcdef" s" def" STR:ENDS-WITH? STR-ASSERT
s" abcdef" s" " STR:ENDS-WITH? STR-ASSERT
s" abcdef" s" cef" STR:ENDS-WITH? 0= STR-ASSERT
s" abc" s" abcdef" STR:ENDS-WITH? 0= STR-ASSERT
s" abcdef" s" bcd" STR-FIND-SUB>N 1 STR-ASSERT=
s" abcabc" s" abc" STR-FIND-SUB>N 0 STR-ASSERT=
s" abcdef" s" z" STR-FIND-SUB>N -1 STR-ASSERT=
s" abcdef" s" " STR-FIND-SUB>N 0 STR-ASSERT=
s" abcabc" s" abc" 3 STR-FIND-SUB-FROM>N 3 STR-ASSERT=
s" abcabc" s" abc" 4 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" abcabc" s" bc" 2 STR-FIND-SUB-FROM>N 4 STR-ASSERT=
s" abcabc" s" " 2 STR-FIND-SUB-FROM>N 2 STR-ASSERT=
s" abc" s" " 3 STR-FIND-SUB-FROM>N 3 STR-ASSERT=
s" abc" s" c" 3 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" abc" s" " 4 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" abc" s" a" -1 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
STR-TEST-EDGE 0 >str s" a" 5 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" abababc" s" ababc" STR-FIND-SUB>N 2 STR-ASSERT=
s" abababab" s" ababab" STR-FIND-SUB>N 0 STR-ASSERT=
s" abababab" s" ababab" 1 STR-FIND-SUB-FROM>N 2 STR-ASSERT=
s" abababab" s" ababab" 3 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" aabaabaabaac" s" aabaac" STR-FIND-SUB>N 6 STR-ASSERT=
s" ababab" s" abababa" STR-FIND-SUB>N -1 STR-ASSERT=
s" abc" s" abcd" STR-FIND-SUB>N -1 STR-ASSERT=
s" abcxyz" s" abc" STR-FIND-SUB>N 0 STR-ASSERT=
s" xyzabc" s" abc" STR-FIND-SUB>N 3 STR-ASSERT=
s" aaaa" s" aa" 1 STR-FIND-SUB-FROM>N 1 STR-ASSERT=
s" aaaa" s" aaa" 1 STR-FIND-SUB-FROM>N 1 STR-ASSERT=
s" aaaa" s" aa" 3 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" xxabxx" s" ab" 1 STR-FIND-SUB-FROM>N 2 STR-ASSERT=
s" xxabxx" s" ab" 2 STR-FIND-SUB-FROM>N 2 STR-ASSERT=
s" xxabxx" s" ab" 3 STR-FIND-SUB-FROM>N -1 STR-ASSERT=
s" abcdef" s" cde" STR:CONTAINS? STR-ASSERT
s" abcdef" s" " STR:CONTAINS? STR-ASSERT
s" abcdef" s" xyz" STR:CONTAINS? 0= STR-ASSERT
s" abCDef" s" cdE" STR:CONTAINS-CI? STR-ASSERT
s" abcdef" s" " STR:CONTAINS-CI? STR-ASSERT
s" " s" " STR:CONTAINS-CI? STR-ASSERT
s" abc" s" ABCD" STR:CONTAINS-CI? 0= STR-ASSERT
s" a-b" s" A-B" STR:CONTAINS-CI? STR-ASSERT
s" a[b" s" A{B" STR:CONTAINS-CI? 0= STR-ASSERT
s" xAbAbAbAc" s" aBaBaC" STR:CONTAINS-CI? STR-ASSERT
s" AbAbAbAb" s" abababc" STR:CONTAINS-CI? 0= STR-ASSERT
s" abcdef" s" XYZ" STR:CONTAINS-CI? 0= STR-ASSERT
s" abcdef" 100 STR-INDEX-OF>N 3 STR-ASSERT=
s" abcdef" 97 STR-INDEX-OF>N 0 STR-ASSERT=
s" abcdef" 120 STR-INDEX-OF>N -1 STR-ASSERT=
s" banana" 97 STR:COUNT-CHAR 3 STR-ASSERT=
s" " 97 STR:COUNT-CHAR 0 STR-ASSERT=
s" banana" 120 STR:COUNT-CHAR 0 STR-ASSERT=
s" abcabc" s" abc" STR:COUNT-SUB 2 STR-ASSERT=
s" aaaa" s" aa" STR:COUNT-SUB 2 STR-ASSERT=
s" aaa" s" aa" STR:COUNT-SUB 1 STR-ASSERT=
s" aaaaa" s" aa" STR:COUNT-SUB 2 STR-ASSERT=
s" abababa" s" aba" STR:COUNT-SUB 2 STR-ASSERT=
s" aaaaaaa" s" aaa" STR:COUNT-SUB 2 STR-ASSERT=
s" xabab" s" ab" STR:COUNT-SUB 2 STR-ASSERT=
s" abcdef" s" xyz" STR:COUNT-SUB 0 STR-ASSERT=
s" abcdef" s" " STR:COUNT-SUB 0 STR-ASSERT=
s" " s" a" STR:COUNT-SUB 0 STR-ASSERT=
s" ab" s" abc" STR:COUNT-SUB 0 STR-ASSERT=
s"    abc" STR:LTRIM s" abc" STR-ASSERT$
STR-TEST-LEFT-WS 5 >str STR:LTRIM s" abc" STR-ASSERT$
s" abc   " STR:RTRIM s" abc" STR-ASSERT$
STR-TEST-RIGHT-WS 5 >str STR:RTRIM s" abc" STR-ASSERT$
s"    abc   " STR:TRIM s" abc" STR-ASSERT$
s"   " STR:TRIM STR:LEN 0 STR-ASSERT=
s" " STR:LTRIM STR:LEN 0 STR-ASSERT=
s" " STR:RTRIM STR:LEN 0 STR-ASSERT=
s" copy" STR:DATA STR-TEST-BUF 4 BYTE-COPY
STR-TEST-BUF 4 >str s" copy" STR-ASSERT$
STR-TEST-BUF STR-TEST-BUF 0 STR-LEN BYTE-COPY-LEN
STR-TEST-BUF STR-TEST-BUF 0 BYTE-COPY
STR-TEST-BUILDER
STR-TEST-BUFFER
STR-TEST-SPLIT
STR-TEST-SLICE
STR-TEST-EACH-SPLIT
STR-TEST-CUT
STR-TEST-PARSE
STR-TEST-PARSE-OPTION
STR-TEST-HEX-DIGIT
STR-TEST-ALNUM
STR-TEST-INDEX-OF-OPTION
STR-TEST-FIND-SUB-OPTION
STR-TEST-FIND-SUB-RANDOM
STR-TEST-COUNT-CI-RANDOM
STR-TEST-REPEATED
STR-TEST-EQ-SPANS
STR-TEST-ORDER

false [if] \ off until dot habu-add-the-checks-a49d054d
: STR-TEST-LEN-NEG ( -- )
   -1 STR-LEN drop ;

: STR-TEST-OFF-NEG ( -- )
   -1 STR-OFF drop ;

: STR-TEST-COUNT-NEG ( -- )
   -1 STR-COUNT drop ;

: STR-TEST-SB-APPEND-LEN ( n -- ) {: u:n :}
   s" x" STR:DATA u >str SB-APPEND ;

: STR-TEST-BUILDER-NEGATIVE ( -- )
   [: STR-TEST-LEN-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR-TEST-OFF-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR-TEST-COUNT-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   SB-RESET                                         \ a negative length would move the cursor back
   s" ab" SB-APPEND
   [: -1 STR-TEST-SB-APPEND-LEN ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-SB-APPEND-LEN ;] catch E-STR-BOUNDS STR-ASSERT=
   SB$ s" ab" STR-ASSERT$ ;

: STR-TEST-BUF-BAD-C ( -- )
   300 STR-TEST-BUF2 16 STR-TEST-BUF2-LEN BUF-APPEND-C ;

: STR-TEST-BUF-BAD-LEN ( -- )
   -1 STR-TEST-BUF2-LEN !
   s" x" STR-TEST-BUF2 16 STR-TEST-BUF2-LEN BUF-APPEND ;

: STR-TEST-BUFFER-NEGATIVE ( -- )
   [: STR-TEST-BUF-BAD-C ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR-TEST-BUF-BAD-LEN ;] catch E-STR-BOUNDS STR-ASSERT= ;

: STR-TEST-FIND-SUB-NEG ( n -- ) {: v:n :}
   s" abc" s" x" drop v STR-FIND-SUB>N drop ;

: STR-TEST-FIND-SUB-NEGATIVE ( -- )
   [: -1 STR-TEST-FIND-SUB-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-FIND-SUB-NEG ;] catch E-STR-BOUNDS STR-ASSERT= ;

: STR-TEST-FIND-SUB-HAY ( n n -- ) {: u:n v:n :}
   s" abc" drop u s" abc" drop v STR-FIND-SUB>N drop ;

: STR-TEST-EQ-NEG ( n n -- ) {: u:n v:n :}
   s" abc" drop u s" abc" drop v STR:= drop ;

: STR-TEST-EQ-CI-NEG ( n n -- ) {: u:n v:n :}
   s" abc" drop u s" abc" drop v STR:=CI drop ;

: STR-TEST-STARTS-NEG ( n n -- ) {: u:n v:n :}
   s" abc" drop u s" abc" drop v STR:STARTS-WITH? drop ;

: STR-TEST-ENDS-NEG ( n n -- ) {: u:n v:n :}
   s" abc" drop u s" abc" drop v STR:ENDS-WITH? drop ;

\ Caught: equal negative lengths comparing true, a negative needle matching
\ every haystack, a negative haystack holding the empty needle at 0.
: STR-TEST-COMPARE-NEGATIVE ( -- )
   [: -1 1 STR-TEST-FIND-SUB-HAY ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 0 STR-TEST-FIND-SUB-HAY ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 -1 STR-TEST-EQ-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR:MIN-I64 STR-TEST-EQ-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: 3 -1 STR-TEST-EQ-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 3 STR-TEST-EQ-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 -1 STR-TEST-EQ-CI-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR:MIN-I64 STR-TEST-EQ-CI-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: 3 -1 STR-TEST-EQ-CI-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 3 STR-TEST-EQ-CI-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: 3 -1 STR-TEST-STARTS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: 3 STR:MIN-I64 STR-TEST-STARTS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 1 STR-TEST-STARTS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 0 STR-TEST-STARTS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: 3 -1 STR-TEST-ENDS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: 3 STR:MIN-I64 STR-TEST-ENDS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 1 STR-TEST-ENDS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 0 STR-TEST-ENDS-NEG ;] catch E-STR-BOUNDS STR-ASSERT= ;

: STR-TEST-ORDER-LEFT-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u s" a" STR:< drop ;

: STR-TEST-ORDER-RIGHT-NEG ( n -- ) {: v:n :}
   s" a" STR-TEST-EDGE v STR:< drop ;

\ Invalid lengths throw before any byte is read.
: STR-TEST-ORDER-NEGATIVE ( -- )
   [: -1 STR-TEST-ORDER-LEFT-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-ORDER-LEFT-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-ORDER-RIGHT-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-ORDER-RIGHT-NEG ;] catch E-STR-BOUNDS STR-ASSERT= ;

\ A sign and one digit ending at the edge, so a length that wraps past the sign
\ scans on into the inaccessible page.
: STR-TEST-SIGNED ( n -- ^u8 ) {: sign:n :}
   2 STR:ZERO 1+ GUARD-PAGE:TAIL {: a:^ :}
   sign a c!
   a ;

: STR-TEST-DROP-N ( option<n> -- )
   MATCH option
     none OF ENDOF
     some OF drop ENDOF
   ;MATCH ;

: STR-TEST-INDEX-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR-TEST-A-CHAR STR-INDEX-OF>N drop ;

: STR-TEST-COUNT-CHAR-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR-TEST-A-CHAR STR:COUNT-CHAR drop ;

: STR-TEST-COUNT-SUB-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u s" a" STR:COUNT-SUB drop ;

: STR-TEST-COUNT-SUB-NEEDLE-NEG ( n -- ) {: v:n :}
   s" abc" STR-TEST-EDGE v STR:COUNT-SUB drop ;

: STR-TEST-LTRIM-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:LTRIM 2drop ;

: STR-TEST-RTRIM-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:RTRIM 2drop ;

: STR-TEST-TRIM-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:TRIM 2drop ;

: STR-TEST-SPLIT-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR-TEST-COMMA 0 STR:SPLIT-NEXT 2drop 2drop ;

: STR-TEST-DIGITS-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:DIGITS? drop ;

: STR-TEST-DIGITS<=-LEFT ( n -- ) {: u:n :}
   STR-TEST-EDGE u s" 1" STR:DIGITS<= drop ;

: STR-TEST-DIGITS<=-RIGHT ( n -- ) {: v:n :}
   s" 1" STR-TEST-EDGE v STR:DIGITS<= drop ;

: STR-TEST-PARSE-POS-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:PARSE-POS STR-TEST-DROP-N ;

: STR-TEST-PARSE-NEG-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:PARSE-NEG STR-TEST-DROP-N ;

: STR-TEST-NUMBER-NEG ( n -- ) {: u:n :}
   STR-TEST-EDGE u STR:>NUMBER? STR-TEST-DROP-N ;

: STR-TEST-SIGNED-NEG ( n n -- ) {: sign:n u:n :}
   sign STR-TEST-SIGNED u STR:>NUMBER? STR-TEST-DROP-N ;

\ Each span ends at the inaccessible page, so a read before the length check
\ faults. With no rejection, STR:INDEX-OF, STR:COUNT-CHAR and STR:SPLIT-NEXT answer NONE, 0 and no
\ more fields, the trims an empty string, STR:DIGITS? and STR:DIGITS<= true, and
\ the parsers SOME 0.
: STR-TEST-SCAN-NEGATIVE ( -- )
   [: -1 STR-TEST-INDEX-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-INDEX-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-COUNT-CHAR-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-COUNT-CHAR-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-COUNT-SUB-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-COUNT-SUB-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-COUNT-SUB-NEEDLE-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-LTRIM-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-LTRIM-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-RTRIM-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-RTRIM-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-TRIM-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-TRIM-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-SPLIT-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-SPLIT-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-DIGITS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-DIGITS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-DIGITS<=-LEFT ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-DIGITS<=-LEFT ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-DIGITS<=-RIGHT ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-DIGITS<=-RIGHT ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-PARSE-POS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-PARSE-POS-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-PARSE-NEG-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-PARSE-NEG-NEG ;] catch E-STR-BOUNDS STR-ASSERT= ;

\ Caught: STR:>NUMBER? reading the first byte of a negative span, answering
\ SOME 0 for -1 after a sign, and at the minimum cell `u 1-` wrapping to the
\ maximum and the digit scan running into the inaccessible page.
: STR-TEST-NUMBER-NEGATIVE ( -- )
   [: STR:MINUS -1 STR-TEST-SIGNED-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:PLUS -1 STR-TEST-SIGNED-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MINUS STR:MIN-I64 STR-TEST-SIGNED-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:PLUS STR:MIN-I64 STR-TEST-SIGNED-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: -1 STR-TEST-NUMBER-NEG ;] catch E-STR-BOUNDS STR-ASSERT=
   [: STR:MIN-I64 STR-TEST-NUMBER-NEG ;] catch E-STR-BOUNDS STR-ASSERT= ;

STR-TEST-BUILDER-NEGATIVE
STR-TEST-BUFFER-NEGATIVE
STR-TEST-FIND-SUB-NEGATIVE
STR-TEST-COMPARE-NEGATIVE
STR-TEST-ORDER-NEGATIVE
STR-TEST-SCAN-NEGATIVE
STR-TEST-NUMBER-NEGATIVE
[then]

: STR-TEST-REPORT ( -- )
   STR-TEST-FAIL @ 0= if s" string-test: ok" type cr exit then
   s" string-test: " type STR-TEST-FAIL @ FMT:.INT s"  failure(s)" type cr
   s" string-test: failures" EXIT-STATUS:FAILURE die ;

STR-TEST-REPORT
