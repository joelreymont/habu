\ perf-map-core.f - rewrite the addresses in `perf script` output as Habu words,
\ which perf prints as [unknown]: hb carries no symbol table.
\   perf record -g <engine> --load prog.f
\   perf script | <engine> --load tools/perf-map.f
\ An address resolves through the running engine's <engine>.map, which its
\ build wrote beside it and which names only its own words.
require src/lib/error.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/engine-id.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/crypto/sha256.f
require src/core/exit-status.f
require tools/image-names.f

package PERF-MAP
private

$10000 constant IN-CAP           \ one read chunk
4096 constant LINE-CAP
$4000 constant OUT-CAP           \ one rewritten line: LINE-CAP bytes plus a name and an offset
4 constant ADDR-MIN              \ hex digits before a token is taken for an address
16 constant ADDR-MAX
9 constant TAB

create IN-BUF IN-CAP allot
create LINE-BUF LINE-CAP allot
create OUT-BUF OUT-CAP allot

variable IN-U      variable IN-I
variable LINE-U
TYPED-VARIABLE OUT-U len
variable BASE      \ the address the map's offsets count from
variable CUR       variable TOK
variable ACC
variable OK
variable MAPPED    \ has this line's address column been rewritten already

\ ---- the rewritten line ------------------------------------------------------
\ A caller-owned builder: the shared SB is 1 KiB and a fixture may hand LINE$ a
\ line that lives in it, which is also why the offset does not go through
\ src/lib/fmt.f (FMT appends to SB only). A full buffer throws E-STR-CAPACITY.
: OUT+ ( str -- )
   OUT-BUF OUT-CAP OUT-U BUF-APPEND ;

: DIGIT+ ( n -- )
   [char] 0 + OUT-BUF OUT-CAP OUT-U BUF-APPEND-C ;

: DEC+ ( n -- )                         \ append a nonnegative decimal
   dup 10 < if DIGIT+ exit then
   dup 10 / RECURSE  10 mod DIGIT+ ;

\ ---- hex tokens ---------------------------------------------------------------
: HEX-DIGIT ( n -- n ) {: c:n :}        \ the digit's value, or -1
   c [char] 0 >= c [char] 9 <= and if c [char] 0 - exit then
   c [char] a >= c [char] f <= and if c [char] a - 10 + exit then
   c [char] A >= c [char] F <= and if c [char] A - 10 + exit then
   -1 ;

: HEX@ ( str -- n ) {: s:str :}
   0 ACC !
   s STR:LEN 0 ?do ACC @ 16 * s STR:DATA i + c@ HEX-DIGIT + ACC ! loop
   ACC @ ;

: HEX? ( str -- bool ) {: s:str :}
   s STR:LEN ADDR-MIN < if STR:FALSE exit then
   s STR:LEN ADDR-MAX > if STR:FALSE exit then
   1 OK !
   s STR:LEN 0 ?do s STR:DATA i + c@ HEX-DIGIT 0 < if 0 OK ! then loop
   OK @ 0<> ;

: ADDR+ ( str -- ) {: s:str :}
   s HEX@ BASE @ - IMAGE-NAMES:WORD-AT
   {: pkg:str name:str off:n found:bool :}
   found 0= if s OUT+ exit then
   pkg STR:LEN 0<> if pkg OUT+ s" :" OUT+ then
   name OUT+
   off 0 > if s" +" OUT+ off DEC+ then ;

\ ---- one line ------------------------------------------------------------------
: SEP? ( n -- bool ) {: c:n :}
   c STR:SPACE = c TAB = or ;

: INDENTED? ( str -- bool ) {: s:str :}
   s STR:LEN 0= if STR:FALSE exit then
   s STR:DATA 0 + c@ SEP? ;

\ The address column is the first token of an indented line, and only that
\ one: a sample's unindented header holds a decimal pid and period that are
\ also valid hex.
: ADDR-HERE? ( str -- bool ) {: s:str :}
   MAPPED @ 0<> if STR:FALSE exit then
   s HEX? ;

public
\ The dso column is not read: an address outside the engine's code (every
\ shared library sits above it) is left alone.
: LINE$ ( str -- str ) {: s:str :}
   OUT-U BUF-RESET
   0 CUR !
   s INDENTED? 0= if 1 else 0 then MAPPED !
   begin CUR @ s STR:LEN < while
      s STR:DATA CUR @ + c@ SEP? if
         s STR:DATA CUR @ + 1 >str OUT+  CUR @ 1+ CUR !
      else
         CUR @ TOK !
         begin
            CUR @ s STR:LEN < if
               s STR:DATA CUR @ + c@ SEP? 0=
            else STR:FALSE then
         while
            CUR @ 1+ CUR !
         repeat
         s STR:DATA TOK @ +  CUR @ TOK @ - >str
         dup ADDR-HERE? if
            ADDR+  1 MAPPED !
         else
            OUT+  1 MAPPED !
         then
      then
   repeat
   OUT-BUF OUT-U BUF-LEN@ >str ;
private

: LINE. ( str -- )
   LINE$ type cr ;

\ ---- streaming stdin ----------------------------------------------------------
: REFILL ( -- bool )
   0 IN-BUF IN-CAP SPAN:MAKE read {: got:n :}
   got 0 < if s" perf-map: cannot read stdin" EXIT-STATUS:IOERR die then
   got IN-U !  0 IN-I !
   got 0 > ;

: NEXT-BYTE ( -- n )                    \ -1 at end of input
   IN-I @ IN-U @ >= if
      REFILL 0= if -1 exit then
   then
   IN-BUF IN-I @ + c@  IN-I @ 1+ IN-I ! ;

: LINE+ ( n -- ) {: c:n :}
   LINE-U @ LINE-CAP >= if exit then    \ a line past the buffer keeps its tail unmapped
   c LINE-BUF LINE-U @ + c!
   LINE-U @ 1+ LINE-U ! ;

CAST: XT>N ( xt -- n )

: MAP-STOP ( str -- ) {: map:str :}
   2 s" perf-map: cannot read " write drop
   map EXIT-STATUS:NOINPUT die ;

\ On Linux the engine is position-dependent, so an address from another run
\ of it is where this run put the word: `+`'s entry less its map row's start
\ is where the map's offsets count from.
: BASE! ( str -- ) {: map:str :}
   s" +" IMAGE-NAMES:WORD-START {: at:n :}
   at 0 < if map MAP-STOP then
   ['] + XT>N at - BASE ! ;

\ Whether the loaded map names the file at hb by its SHA-256: another build's
\ map can agree at `+` and differ after it.
: SAME-IMAGE? ( str -- bool )
   {: hb:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: file:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: hash:^ :}
   hb file FS:READ-FILE+ drop
   file VEC:BYTES hash SHA256:HEX+
   hash VEC:BYTES IMAGE-NAMES:IMAGE-HASH$ STR:=
   file VEC:DELETE  hash VEC:DELETE ;

public
\ Reads the map once; a missing or unreadable one, or one of another image,
\ stops the tool.
: ARM ( -- )
   ENGINE-ID:OWN-PATH {: hb:str :}
   hb IMAGE-NAMES:MAP$ drop {: map:str :}
   hb [: IMAGE-NAMES:LOAD ;] catch 0<> if map MAP-STOP then
   hb SAME-IMAGE? 0= if map MAP-STOP then
   map BASE! ;

: RUN ( -- )
   ARM
   0 LINE-U !
   begin NEXT-BYTE dup 0 >= while
      dup STR:LF = if
         drop
         LINE-BUF LINE-U @ >str LINE.  0 LINE-U !
      else
         LINE+
      then
   repeat
   drop
   LINE-U @ 0 > if LINE-BUF LINE-U @ >str LINE. then ;

: MAIN ( -- ) RUN ;
;package
