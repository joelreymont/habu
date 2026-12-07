\ perf-map-core.f - rewrite the addresses in `perf script` output as Habu words,
\ which perf prints as [unknown]: they live in one anonymous mapping.
\   perf record -g <engine> --load prog.f
\   perf script | <engine> --load tools/perf-map.f
\ An address resolves through the profiler's own index (prof-pc>rec, the code
\ the SIGALRM handler runs), never a second implementation that could disagree.
require src/lib/error.f
require src/lib/string.f
require src/habu/boot-cells.f
require src/core/exit-status.f
require src/habu/profiler.f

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
DYNAMIC-BUFFER PKG-WID n
DYNAMIC-BUFFER PKG-REC n

variable IN-U      variable IN-I
variable LINE-U
TYPED-VARIABLE OUT-U len
variable PKG-N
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

\ ---- the package qualifier table ---------------------------------------------
\ A namespace record publishes its public wid in the cell a word uses for its code
\ start and its private wid in the cell a word uses for its length; XREF names
\ both. Collected once: a dictionary scan per address would cost more than the
\ whole rewrite.
: PKG+ ( n n -- ) {: wid:n rec:n :}
   wid 0= if exit then
   PKG-N @ 1+ PKG-WID-RESERVE
   PKG-N @ 1+ PKG-REC-RESERVE
   wid PKG-N @ PKG-WID !
   rec PKG-N @ PKG-REC !
   PKG-N @ 1+ PKG-N ! ;

: PKG-SCAN ( -- )
   0 PKG-N !
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-WORDLIST BOOT:NAMESPACE-WL = if
         rec XREF-PKG-PUBLIC i PKG+
         rec XREF-PKG-PRIVATE i PKG+
      then
   loop ;

: PKG-OF ( n -- n ) {: wid:n :}         \ the package record for a wid, -1 when none
   wid 0= if -1 exit then
   -1 ACC !
   PKG-N @ 0 ?do
      i PKG-WID @ wid = if i PKG-REC @ ACC ! then
   loop
   ACC @ ;

: QNAME+ ( n -- ) {: idx:n :}           \ append the record's qualified name
   idx XREF-REC {: rec:^ :}
   rec XREF-WORDLIST PKG-OF {: p:n :}
   p 0 >= if p XREF-REC XREF-NAME$ OUT+ s" :" OUT+ then
   rec XREF-NAME$ OUT+ ;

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

\ A record past hb's seal is one this process compiled, at the addresses the
\ profiled program compiled its own words to, so it names nothing.
: ADDR+ ( str -- ) {: s:str :}
   s HEX@ {: addr:n :}
   addr prof-pc>rec {: idx:n :}
   idx 0 <  idx SEAL-NDICT@ >= or if s OUT+ exit then
   idx QNAME+
   addr idx XREF-REC XREF-START - {: off:n :}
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
\ The engine is position-dependent: an address from another run of the same
\ binary maps directly. Words the profiled program compiled stay hex, as in the
\ internal profiler's deferred bucket. The dso column is not read: an address
\ outside this dictionary's code range (every shared library sits above it) is
\ left alone.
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

public
: ARM ( -- )
   0 prof-on prof-off                   \ build the index; the clock stops before it matters
   PKG-SCAN ;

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
