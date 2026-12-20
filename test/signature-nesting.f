\ signature-nesting.f - a signature nested past the parser's limits is rejected
\ by name through the real load path: pointees or quotations nested past
\ EFFECT-DEPTH-MAX. 33 nested binders check, as does an effect with more than 64
\ quotations. A body of 70 nested IFs checks and runs, as does one of 70
\ nested DO loops that each unloop and exit with a value. A RECURSE with no
\ declared effect and a RECURSE in a does> clause are uncheckable for a reason
\ they name too, and each says so in its JSON packet with help of its own; the
\ packet of a RECURSE with no declared effect has no declared note and is in
\ the record form. A failure pinned before a name a rendering statement may
\ define keeps its packet and answer, and that name alone defers its
\ definition. A missing type after a statement that only defines words or
\ declares a typed variable is rejected, and after one that may register a
\ nominal type, or a top-level call of a definition the check left to the run,
\ defers its definition. An undefined word is rejected in packet and answer. A
\ mismatch over values below prints the word's inputs and the cells that fill
\ them, so it is a type fault and a surplus a depth fault; one over an open input (a
\ quotation's or an unsigned definition's) prints its found row over the cells
\ it would take, so it is a type fault too, while one over a row the signature
\ declares is a missing value. The tokens after a rejection check in time
\ linear in their count, and a body over a quotation type that holds another
\ twice at each of n levels with under 6 times the work at four times the
\ levels (16 against 64), and under 5 times where a call or run takes its
\ last two copies (64 against 256); an unsigned body over 14 such levels checks
\ with under 8 times the work of 12; such a type joined with one apart only in
\ an integer width checks. A body that copies and drops an open value n times
\ checks 320 with under 6 times the work of 80. A store of a value whose type
\ holds one type twice at each of n levels checks 20 levels with under 4 times
\ the work of 8 and 320 with under 5 times that of 80; one whose type holds the
\ input's type variable at each level checks 320 with under 5 times the work of
\ 80, and a quotation literal
\ over n such quotation levels checks 16 with under 4 times the work of 8. The
\ supplied-root check of a declaration whose type holds one 64 levels deep at
\ 256 places adds under a tenth of the check. A rejection ends the load, so
\ each rejected text runs in a child; the deepest are stored rows (`defer`). A
\ packet is read in this process. An effect split by line breaks and tabs
\ loads, and an unknown type
\ ending a line is rejected by name. A family nested past the unify worklist's
\ first capacity checks. A pointer is spelled ^T: `ptr` in a signature, a stored
\ signature or a local's annotation is an unknown type, and a `^` a blank parts
\ from its element type is a bare `^`. A local's annotation verdict names and
\ places the token it rejects.
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/string.f
require src/lib/adt/result.f
require src/lib/test/subject.f
require src/lib/test/ending.f
require src/lib/test/rejection-text.f
require tools/gate-json-assert-core.f
require src/lib/time.f
require src/lib/time-cpu.f
HB-TARGET-LINUX? [if] require src/lib/arena.f [then]
HB-TARGET-LINUX? [if] require src/lib/perf.f [then]
require src/lib/process.f
require src/habu/verify-source.f

package SIGNATURE-NESTING

$10000 constant CAP            \ bytes: the deepest text
create SRC-BUF CAP allot
TYPED-VARIABLE SRC-U len

: SRC-RESET ( -- )
   SRC-U BUF-RESET ;
: S+ ( str -- )
   SRC-BUF CAP SRC-U BUF-APPEND ;
: SRC$ ( -- str )
   SRC-BUF SRC-U @ LEN>N >str ;


: S+N ( str n -- )
   {: s:str k:n :}
   k 0 ?do s S+ loop ;


\ A colon definition NAME whose input is k binders nested around a quotation.
: BINDERS ( str n -- )
   {: name:str k:n :}
   SRC-RESET
   s" : " S+  name S+  s"  ( " S+
   s" forall<a," k S+N  s" [ -- ]" S+  s" >" k S+N
   s"  -- ) drop ;" S+ ;


: DEFER-OPEN ( -- )
   SRC-RESET
   s" defer SN-DEEP ( " S+ ;
: DEFER-CLOSE ( -- )
   s"  -- )" S+ ;

\ A stored row whose input is k nested pointees.
: POINTEES ( n -- )
   {: k:n :}
   DEFER-OPEN  s" ^" k S+N  s" n" S+  DEFER-CLOSE ;

\ A stored row whose input is k nested quotations, each the input of the next.
: QUOTATIONS ( n -- )
   {: k:n :}
   DEFER-OPEN  s" [ " k S+N  s" -- ]" S+  s"  -- ]" k 1 - S+N  DEFER-CLOSE ;

\ The input of a quotation nested k deep, each the input of the next.
: QUOT-INPUT ( n -- )
   {: k:n :}
   s" [ " k S+N  s" n -- ]" S+  s"  -- ]" k 1 - S+N ;

\ A word whose input quotation nests k deep, called by a word with that input.
: QUOT-CALL ( n -- )
   {: k:n :}
   SRC-RESET
   s" : SN-QK ( " S+  k QUOT-INPUT  s"  -- ) drop ; " S+
   s" : SN-QGO ( " S+  k QUOT-INPUT  s"  -- ) SN-QK ;" S+ ;

\ A colon definition whose signature opens k quotations it never closes.
: DEF-QUOTATIONS ( n -- )
   {: k:n :}
   SRC-RESET
   s" : SN-DEF-DEEP ( " S+  s" [" k S+N  s"  -- ) ;" S+ ;

\ A colon definition whose local's type opens k quotations it never closes.
: LOCAL-QUOTATIONS ( n -- )
   {: k:n :}
   SRC-RESET
   s" : SN-LOCAL-DEEP ( n -- ) {: x:" S+  s" [" k S+N  s"  :} ;" S+ ;

\ A colon definition SN-IFS-70 whose body nests k `IF`s.
: NESTED-IFS ( n -- )
   {: k:n :}
   SRC-RESET  s" : SN-IFS-70 ( bool -- ) " S+  s" dup IF " k S+N  s" THEN " k S+N
   s" drop ;" S+ ;

\ A colon definition SN-DOS whose body nests k `DO` loops and leaves 7 from the
\ innermost, unlooping each before it exits.
: NESTED-DOS ( n -- )
   {: k:n :}
   SRC-RESET  s" : SN-DOS ( -- n ) " S+  s" 1 0 DO " k S+N  s" 7 " S+
   s" unloop " k S+N  s" exit " S+  s" LOOP " k S+N  s" ;" S+ ;

\ A loop over 70 cells, more than a diagnostic prints of a row, whose body
\ leaves one more cell, from its name to its last token.
: BIGLOOP-TEXT ( -- )
   SRC-RESET  s" SN-BIGLOOP ( -- ) " S+  s" 1 " 70 S+N  s" 10 0 DO 1 LOOP" S+
   s"  drop" 70 S+N ;


\ A definition rejected at a `THEN` whose arm changes the depth over an empty
\ stack, followed by k `1 drop` pairs the walk still steps through.
: STRAY-THEN ( n -- )
   {: k:n :}
   SRC-RESET  s" SN-STRAY ( bool -- ) IF 1 THEN" S+  s"  1 drop" k S+N ;


\ Thread CPU nanoseconds; on Windows wall nanoseconds, because its thread CPU
\ clock moves in 15.625 ms ticks, coarser than a check of 1000 pairs.
HB-TARGET-WINDOWS? [if] : STRAY-CLOCK ( -- n ) TIME:MONO-NS ; [then]
HB-TARGET-WINDOWS? 0= [if] : STRAY-CLOCK ( -- n ) TIME:THREAD-CPU-NS ; [then]

\ STRAY-CLOCK's span of q.
: CLOCKED ( [ -- ] -- n ) {: q :}
   STRAY-CLOCK q execute STRAY-CLOCK swap - ;

\ The work q does once it has run: the user-mode instructions this thread retires
\ where the host has an accessible CPU PMU, else CLOCKED. A first run pays one-time
\ work whose size depends on what ran before it, so its ratio would pass or fail
\ by test order. A busy host can stretch that past a bound by running the thread
\ on a slower core or faulting its pages in.
HB-TARGET-LINUX? [if]
: WORK ( [ -- ] -- n ) {: q :}
   q execute
   [: [: q PERF:INSTRUCTIONS ;] ARENA:WITH ;] catch {: code:n :}
   code PERF:E-DENIED = code PERF:E-PMU = or if drop q CLOCKED exit then
   code 0<> if drop code throw then ;
[then]
HB-TARGET-LINUX? 0= [if]
: WORK ( [ -- ] -- n ) {: q :}   q execute  q CLOCKED ;
[then]

\ WORK of one quiet check of k pairs, which rejects.
: STRAY-WORK ( n -- n )
   STRAY-THEN  [: SRC$ CHECK-QUIET-CANDIDATE! VERDICT-REJECTED T= ;] WORK ;

\ A body over a quotation type holding another twice at each of k levels (SN-TW), met by a join, an
\ if, words taking [ a a -- ] or [ a b -- ], execute and SN-RUN2: one case a line.
: TWINS ( n -- ) {: k:n :}
   SRC-RESET  s" SN-TWINS ( bool -- ) >r" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  s"  dup SIGNATURE-NESTING:SN-TP drop" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  s"  r> if dup else dup then 2drop" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  s"  SIGNATURE-NESTING:SN-TK" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k 1 - S+N  s"  dup SIGNATURE-NESTING:SN-TW SIGNATURE-NESTING:SN-TK2" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k 1 - S+N  s"  dup dup SIGNATURE-NESTING:SN-TW execute" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k 1 - S+N  s"  dup dup SIGNATURE-NESTING:SN-TW SIGNATURE-NESTING:SN-RUN2" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  s"  SIGNATURE-NESTING:SN-TK1" S+ ;

\ WORK of one quiet check of TWINS of k levels, which accepts (-1).
: TWINS-WORK ( n -- n )
   TWINS  [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ A body pairing two quotation types of k levels of SN-TW from different sources.
: TWIN-PAIR ( n -- ) {: k:n :}
   SRC-RESET  s" SN-TWIN-PAIR ( -- )" S+
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N
   s"  [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  s"  SIGNATURE-NESTING:SN-TP drop" S+ ;

\ WORK of one quiet check of TWIN-PAIR of k levels, which accepts (-1).
: TWIN-PAIR-WORK ( n -- n )
   TWIN-PAIR  [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ WORK of one quiet check of an unsigned body over k levels of SN-TW, which accepts (-1) and
\ records its effect.
: UNSIGNED-TWINS-WORK ( n -- n ) {: k:n :}
   SRC-RESET  s" SN-UTW 0" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ WORK of one quiet check of a body over k levels of SN-TW whose last two copies tail
\ takes, which accepts (-1).
: CHAIN-WORK ( n str -- n ) {: k:n tail:str :}
   SRC-RESET  s" SN-CHAIN ( -- ) [: ;]" S+  s"  SIGNATURE-NESTING:SN-TW" k 1 - S+N  tail S+
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;
\ Whether tail's CHAIN-WORK at 256 levels is under 5 times that at 64.
: CHAIN-LINEAR? ( str -- bool ) {: tail:str :}
   64 tail CHAIN-WORK {: few:n :}   256 tail CHAIN-WORK {: many:n :}
   many  few 5 *  < ;

\ SPREAD-WORK's levels and its runs so far.
variable SPREAD-K   variable SPREAD-RUNS
\ One quiet check of a store over SPREAD-K levels of SN-SP2, which accepts (-1). The first run's
\ levels hold 0 and later ones SN-U8, so the measured run meets types the first did not.
: SPREAD-RUN ( -- )
   SRC-RESET  s" SN-SPREAD ( -- )" S+
   SPREAD-RUNS @ 0= IF s"  0" ELSE s"  SIGNATURE-NESTING:SN-U8" THEN S+
   s"  SIGNATURE-NESTING:SN-SP2" SPREAD-K @ S+N  s"  SIGNATURE-NESTING:SN-BOX !" S+
   1 SPREAD-RUNS +!
   SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;
\ WORK of SPREAD-RUN over k levels.
: SPREAD-WORK ( n -- n ) SPREAD-K !  0 SPREAD-RUNS !  [: SPREAD-RUN ;] WORK ;

\ WORK of one quiet check of a store over k levels of SN-SP3, each holding the input's type
\ variable, which accepts (-1).
: VAR-SPREAD-WORK ( n -- n ) {: k:n :}
   SRC-RESET  s" SN-VAR-SPREAD ( b -- b ) 0" S+
   s"  over SIGNATURE-NESTING:SN-SP3" k S+N  s"  SIGNATURE-NESTING:SN-BOX !" S+
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ WORK of one quiet check of a quotation literal over k levels of SN-TW, which accepts (-1).
: HELD-WORK ( n -- n ) {: k:n :}
   SRC-RESET  s" SN-HELD ( -- ) [: 0" S+  s"  SIGNATURE-NESTING:SN-TW" k S+N
   s"  ;] drop" S+
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ WORK of one quiet check, which rejects, of a declaration whose input holds
\ SN-RL64 at 256 places (8 levels of SN-RP2), between head and tail.
: ROOT-WORK ( str str -- n ) {: head:str tail:str :}
   SRC-RESET  head S+  s"  SIGNATURE-NESTING:SN-RL64" S+  s"  SIGNATURE-NESTING:SN-RP2" 8 S+N
   s"  SIGNATURE-NESTING:SN-TP" S+  tail S+
   [: SRC$ CHECK-QUIET-CANDIDATE! VERDICT-REJECTED T= ;] WORK ;
\ Whether a `root<a>` view beside that input adds under a tenth of the check without it.
: ROOT-ADDS-LITTLE? ( -- bool )
   s" SN-ROOTS ( b -- b )"  s"  [: ( b -- ) drop ;] drop"  ROOT-WORK {: plain:n :}
   s" SN-ROOTS ( b mut-view<p,p,C2-MEM:root<a>,u8> -- b mut-view<p,p,C2-MEM:root<a>,u8> ) >r"
   s"  r> [: ( b mut-view<p,p,C2-MEM:root<a>,u8> -- mut-view<p,p,C2-MEM:root<a>,u8> ) nip ;] drop"
   ROOT-WORK {: rooted:n :}
   rooted plain -  10 *  plain < ;

\ WORK of one quiet check of k literals then k drops, which accepts (-1).
: WIDTH-WORK ( n -- n ) {: k:n :}
   SRC-RESET  s" SN-WIDE ( -- )" S+  s"  1" k S+N  s"  drop" k S+N
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ WORK of one quiet check of an unsigned body that copies and drops its input k
\ times, which accepts (-1).
: TAINTS-WORK ( n -- n ) {: k:n :}
   SRC-RESET  s" SN-TAINTS" S+  s"  dup drop" k S+N
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;

\ WORK of one quiet check of n literals under k repeats of a literal, +, SN-DW,
\ dup drop and >r r>, then n drops, which accepts (-1).
: DEPTH-WORK ( n n -- n ) {: n:n k:n :}
   SRC-RESET  s" SN-DEEP ( -- )" S+  s"  1" n S+N
   s"  1 + SIGNATURE-NESTING:SN-DW dup drop >r r>" k S+N  s"  drop" n S+N
   [: SRC$ CHECK-QUIET-CANDIDATE! -1 T= ;] WORK ;
\ The work k repeats add over n cells.
: REPEATS-WORK ( n n -- n ) {: n:n k:n :}
   n k DEPTH-WORK  n 0 DEPTH-WORK - ;

\ x over k levels of SN-TW, copied, then y, apart from x only in an integer width, over k
\ levels, and tail joining them.
: WIDTH-TWINS ( str str n str -- ) {: x:str y:str k:n tail:str :}
   SRC-RESET  s" SN-WIDTHS ( -- )" S+
   x S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  s"  dup" S+
   y S+  s"  SIGNATURE-NESTING:SN-TW" k S+N  tail S+ ;

\ WIDTH-TWINS of x and y over 1 to 3 levels, with each of three tails, accepts.
: WIDTH-TWINS-CHECK ( str str -- ) {: x:str y:str :}
   4 1 ?do
      x y i s"  SIGNATURE-NESTING:SN-TP swap SIGNATURE-NESTING:SN-TP drop" WIDTH-TWINS
      SRC$ CHECK-QUIET-CANDIDATE! -1 T=
      x y i s"  SIGNATURE-NESTING:SN-TP over SIGNATURE-NESTING:SN-TP 2drop" WIDTH-TWINS
      SRC$ CHECK-QUIET-CANDIDATE! -1 T=
      x y i s"  SIGNATURE-NESTING:SN-TP over SIGNATURE-NESTING:SN-TP SIGNATURE-NESTING:SN-TP drop" WIDTH-TWINS
      SRC$ CHECK-QUIET-CANDIDATE! -1 T=
   loop ;

\ A 23-parameter family nested k deep in its last slot, a word whose input it
\ is and a caller with the same input.
: WIDE-NEST ( n -- ) {: k:n :}
   k 0 ?do s" sn-wide<" S+  s" n," 22 S+N loop  s" n" S+  s" >" k S+N ;
: WIDE ( n -- ) {: k:n :}
   SRC-RESET  s" NEWTYPE sn-wide<a,b,c,d,e,g,h,i,j,k,l,m,o,p,q,s,t,u,v,w,x,y,z>" S+
   s"  : SN-WK ( " S+  k WIDE-NEST  s"  -- ) drop ;" S+
   s"  : SN-WGO ( " S+  k WIDE-NEST  s"  -- ) SN-WK ;" S+ ;


\ A definition with no signature that recurses, from its name to its last token.
: RECURSE-TEXT ( -- )   s" SN-DOWN dup 0 > IF 1 - RECURSE THEN" S+ ;

: RECURSE-NOSIG ( -- )
   SRC-RESET  s" : " S+  RECURSE-TEXT  s"  ;" S+ ;

\ A definer whose does> clause recurses.
: RECURSE-DOES ( -- )
   SRC-RESET  s" : SN-MK ( n -- ) create , does> ( -- n ) @ dup 0 > IF RECURSE THEN ;" S+ ;


\ Effects whose blanks are line breaks and tabs: `S\"` writes bytes 10 and 9.
: ADD-BLANKS ( -- )
   SRC-RESET  S\" : SN-ADD (\nn\tn\n-- n\n) + ;" S+ ;
: RESULT-LINE ( -- )
   SRC-RESET  S\" : SN-RESULT-LINE ( result<n,\nn> -- result<n,n> ) ;" S+ ;
: UNKNOWN-LINE ( -- )
   SRC-RESET  S\" : SN-UNKNOWN-LINE ( n sn-nosuch\n-- ) drop drop ;" S+ ;

\ Words with no signature whose facts text holds a quotation from a callee.
: QUOT-NIP ( -- )
   SRC-RESET  s" : SN-MK2 ( -- [ -- ] [ -- ] ) [: ;] [: ;] ; : SN-W15 SN-MK2 nip ;" S+ ;
: QUOT-SWAP ( -- )
   SRC-RESET  s" : SN-AP3 ( a [ -- ] -- ) execute drop ; : SN-W3 5 swap SN-AP3 ;" S+ ;
: QUOT-PAIR ( -- )
   SRC-RESET  s" : SN-AP2 ( [ -- ] [ -- ] -- ) execute execute ; : SN-W5 [: ;] swap SN-AP2 ;" S+ ;


\ The text in SRC-BUF, run as the subject, exits 70 and names why on stderr.
: REJECTS ( str -- )
   {: why:str :}
   SRC$ TIME:FOREVER SUBJECT:RUN
   {: out:str err:str oc :}
   SRC$ out err oc 70 T-ENDING-EXITED=
   err why STR:CONTAINS? TTRUE ;

\ The text in SRC-BUF, run as the subject, exits 0: a facts text that cannot
\ say an effect ends the load with status 89.
: LOADS ( -- )
   SRC$ TIME:FOREVER SUBJECT:RUN
   {: out:str err:str oc :}
   SRC$ out err oc 0 T-ENDING-EXITED= ;

\ The last REJECTS's stderr also holds this text, gutters dropped.
: SAID ( str -- )
   {: s:str :}
   SUBJECT:ERR$ s REJECTION-TEXT:HAS? TTRUE ;


: PACKET-OPEN ( -- )   REJECTION:CAPTURE  true REJECTION:JSON! ;

\ REJECTS reads prose from a fork that inherits the format, and a run under
\ `tools/check.f --json-errors` starts in JSON; a packet sets prose back.
TYPED-VARIABLE JSON-WAS bool   REJECTION:JSON@ JSON-WAS !   false REJECTION:JSON!


\ The packet the text in SRC-BUF writes, checked in this process with JSON
\ diagnostics captured; it stays in REJECTION's capture until the next one.
: PACKET$ ( -- str )
   PACKET-OPEN  SRC$ CHECK-CANDIDATE! drop
   false REJECTION:JSON! REJECTION:BUFFER-OFF  REJECTION:BUFFER$ ;


: PACKET-PASSES ( -- )
   PACKET$ GJA-PARSE GJA-RECORD-FORM ;


\ A caller passes CODE, TOKEN and WHY as packet fields in text; SRC-BUF's packet
\ holds all three: checked as a candidate, or compiled to walk a does> clause.
: PACKET-HOLDS ( str str str -- )
   {: code:str token:str why:str :}
   REJECTION:BUFFER$ code STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ token STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ why STR:CONTAINS? TTRUE
   false REJECTION:JSON! REJECTION:BUFFER-OFF ;


\ CHECK-CANDIDATE! also answers ANSWER: VERDICT-REJECTED or VERDICT-UNCHECKABLE.
: PACKET-HAS ( str str str n -- )
   {: answer:n :}
   PACKET-OPEN  SRC$ CHECK-CANDIDATE! answer T=  PACKET-HOLDS ;


: CLAUSE-PACKET-HAS ( str str str -- )
   PACKET-OPEN  SRC$ TEST-EVAL:RC drop  PACKET-HOLDS ;

public

\ TWINS's levels.
: SN-TW ( a -- [ a a -- ] ) drop [: 2drop ;] ;
: SN-TP ( a a -- a ) drop ;
: SN-TK ( [ a a -- ] -- ) drop ;
: SN-TK2 ( a [ a a -- ] -- ) 2drop ;
: SN-RUN2 ( a a [ a a -- ] -- ) execute ;
: SN-TK1 ( [ a b -- ] -- ) drop ;
\ DEPTH-WORK's word.
: SN-DW ( n -- n ) 1+ ;
\ WIDTH-TWINS's quotations, in pairs apart only in an integer width.
: SN-O8 ( -- [ -- u8 ] ) [: 1 ;] ;
: SN-OC ( -- [ -- cell ] ) [: 1 ;] ;
: SN-L8 ( -- [ u8 -- ] ) [: drop ;] ;
: SN-LC ( -- [ cell -- ] ) [: drop ;] ;
: SN-N8 ( -- [ [ -- u8 ] -- ] ) [: drop ;] ;
: SN-NC ( -- [ [ -- cell ] -- ] ) [: drop ;] ;
\ SPREAD-WORK's and VAR-SPREAD-WORK's levels, a record of two pointers, and a base type.
STRUCTURE sn-sp<a,b> FIELD spa ^a FIELD spb ^b ;STRUCTURE
defer SN-SP2 ( a -- ^sn-sp<a,a> )
defer SN-SP3 ( a b -- ^sn-sp<a,b> )
defer SN-BOX ( a -- a ^a )
defer SN-U8 ( -- u8 )
\ ROOT-WORK's levels: a pair of one type, and a quotation over a type 64 levels deep.
NEWTYPE sn-rp<a,b>
defer SN-RP2 ( a -- sn-rp<a,a> )
defer SN-RL64 ( -- [
   sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<
   sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<
   sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<
   sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<sn-rp<
   n
   ,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>
   ,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>
   ,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>
   ,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>,n>
   -- ] )

: PAIR-CASE ( -- )
   s" a body pairing two quotation types from different sources checks 64 levels within 5 times 16" T-LABEL
   16 TWIN-PAIR-WORK {: few:n :}   64 TWIN-PAIR-WORK {: many:n :}
   many  few 5 *  < TTRUE ;

: RUN ( -- )
   T-RESET
   s" 33 nested binders check" T-LABEL
   s" SN-BINDERS-33" 33 BINDERS
   SRC$ TEST-EVAL:RC 0 T=
   s" a 23-parameter family nested 24 deep checks" T-LABEL
   24 WIDE  SRC$ TEST-EVAL:RC 0 T=
   s" 9000 nested pointees reject by the depth limit" T-LABEL
   9000 POINTEES
   s" effect too deep to record (more than 2048 levels)" REJECTS
   s" 4500 nested quotations reject by the depth limit" T-LABEL
   4500 QUOTATIONS
   s" effect too deep to record (more than 2048 levels)" REJECTS
   s" a word whose input quotation nests 65 deep checks" T-LABEL
   65 QUOT-CALL  LOADS
   s" a definition's signature nested past the depth limit rejects by it" T-LABEL
   1025 DEF-QUOTATIONS
   s" effect too deep to record (more than 2048 levels)" REJECTS
   s" a local's type nested past the depth limit rejects by it" T-LABEL
   1025 LOCAL-QUOTATIONS
   S\" error[E-BAD-SIGNATURE]: effect too deep to record (more than 2048 levels) at `[` in the annotation of local `x`\n" REJECTS
   s" 70 nested IFs check and run" T-LABEL
   70 NESTED-IFS
   SRC$ TEST-EVAL:RC 0 T=  s" true SN-IFS-70" TEST-EVAL:RC 0 T=
   s" 70 nested DO loops each unlooped exit with a value" T-LABEL
   70 NESTED-DOS
   SRC$ TEST-EVAL:RC 0 T=  s" SN-DOS" TEST-EVAL:N 7 T=
   s" an undefined word is rejected and writes a rejected packet" T-LABEL
   SRC-RESET  s" SN-UNDEF ( -- ) SN-NO-SUCH-WORD" S+
   S\" \"code\":\"E-UNDEFINED\"" S\" \"token\":\"SN-NO-SUCH-WORD\""
   S\" \"message\":\"cannot find word `SN-NO-SUCH-WORD`\"" VERDICT-REJECTED PACKET-HAS
   s" a word the engine holds that no entry answers is rejected and writes a rejected packet" T-LABEL
   SRC-RESET  s" SN-PRIVPRIM ( -- ) 0 0 0 xref-retarget" S+
   S\" \"code\":\"E-UNDEFINED\"" S\" \"token\":\"xref-retarget\""
   S\" \"message\":\"cannot find word `xref-retarget`\"" VERDICT-REJECTED PACKET-HAS
   s" a call's wrong input over cells below is a type fault over the same cells" T-LABEL
   SRC-RESET  s" : SN-CF ( n bool -- ) drop drop ;" S+  SRC$ TEST-EVAL:RC 0 T=
   SRC-RESET  s" SN-CALLB ( n -- ) 1 2 SN-CF drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-CF\""
   S\" \"expected\":\"n bool\",\"found\":\"n n\"" VERDICT-REJECTED PACKET-HAS
   s" a RECURSE's wrong input over cells below is a type fault over the same cells" T-LABEL
   SRC-RESET  s" SN-RC1 ( n bool -- ) IF dup 1 RECURSE THEN drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"RECURSE\""
   S\" \"expected\":\"n bool\",\"found\":\"n n\"" VERDICT-REJECTED PACKET-HAS
   s" a quotation's wrong condition over cells below is a type fault over the same cells" T-LABEL
   SRC-RESET  s" SN-Q1 ( -- ) [: 0 0= 1 IF THEN drop ;] drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"IF\""
   S\" \"expected\":\"bool\",\"found\":\"n\"" VERDICT-REJECTED PACKET-HAS
   s" a does> clause's wrong condition over cells below is a type fault over the same cells" T-LABEL
   SRC-RESET  s" : SN-DO1 ( n -- ) create , does> ( -- ) drop 0 0= 1 IF THEN drop ;" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"IF\""
   S\" \"expected\":\"bool\",\"found\":\"n\"" CLAUSE-PACKET-HAS
   s" a loop body that leaves one more cell over 70 cells is a surplus" T-LABEL
   BIGLOOP-TEXT
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"LOOP\""
   S\" \"help\":\"drop the extra value" VERDICT-REJECTED PACKET-HAS
   s" a surplus value over cells below stays a surplus" T-LABEL
   SRC-RESET  s" SN-SU1 ( n -- n ) 1" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"1\""
   S\" \"expected\":\"n\",\"found\":\"n n\"" VERDICT-REJECTED PACKET-HAS
   s" a generic bundle input over a caller's group is a type fault over the same cells" T-LABEL
   SRC-RESET  s" STRUCTURE snz<a,b> FIELD fst a FIELD snd b ;STRUCTURE" S+  SRC$ TEST-EVAL:RC 0 T=
   SRC-RESET  s" : SN-SNZ ( n n -- snz<n,n> ) SNZ:MAKE ;" S+  SRC$ TEST-EVAL:RC 0 T=
   SRC-RESET  s" : SN-LHT ( snz<a,b> bool -- ) drop SNZ:UNMAKE drop drop ;" S+  SRC$ TEST-EVAL:RC 0 T=
   SRC-RESET  s" SN-LH1 ( n -- ) 1 2 SN-SNZ 3 SN-LHT drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-LHT\""
   S\" \"expected\":\"snz<a,b> bool\",\"found\":\"snz<n,n> n\"" VERDICT-REJECTED PACKET-HAS
   s" a group input over a generic bundle is a type fault over the same cells" T-LABEL
   SRC-RESET  s" : SN-LHN ( snz<n,n> bool -- ) drop SNZ:UNMAKE drop drop ;" S+  SRC$ TEST-EVAL:RC 0 T=
   SRC-RESET  s" SN-LH2 ( n snz<a,b> -- ) 3 SN-LHN drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-LHN\""
   S\" \"expected\":\"snz<n,n> bool\",\"found\":\"snz<a,b> n\"" VERDICT-REJECTED PACKET-HAS
   s" a scalar input over a generic bundle is a type fault" T-LABEL
   SRC-RESET  s" SN-GL0 ( snz<a,b> -- ) 1+ drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"1+\""
   S\" \"expected\":\"n\",\"found\":\"snz<a,b>\"" VERDICT-REJECTED PACKET-HAS
   s" a generic bundle input over scalars is a type fault" T-LABEL
   SRC-RESET  s" : SN-TGL ( snz<a,b> -- ) SNZ:UNMAKE drop drop ;" S+  SRC$ TEST-EVAL:RC 0 T=
   SRC-RESET  s" SN-GM2 ( n -- ) 7 8 9 SN-TGL drop" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-TGL\""
   S\" \"expected\":\"snz<a,b>\",\"found\":\"n n\"" VERDICT-REJECTED PACKET-HAS
   s" an if arm that turns a cell into a group is a depth fault counted in cells" T-LABEL
   SRC-RESET  s" SN-IFZ ( n bool -- n ) IF dup SN-SNZ THEN" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"THEN\""
   S\" \"message\":\"the if arm changes the stack's depth\"" VERDICT-REJECTED PACKET-HAS
   s" the tokens after a rejection check in time linear in their count" T-LABEL
   \ Eight times the tokens takes about 8 times the work when each token's
   \ cost is bounded, and up to 64 when it grows with the tokens before it.
   1000 STRAY-WORK {: small:n :}   8000 STRAY-WORK {: big:n :}
   big  small 24 *  < TTRUE
   s" a definition of 8000 literals then drops checks within 6 times one of 2000" T-LABEL
   \ Linear work grows about 4 times at four times the width; work that grows with
   \ the cells or tokens before each step grows about 16 times.
   2000 WIDTH-WORK {: narrow:n :}   8000 WIDTH-WORK {: wide:n :}
   wide  narrow 6 *  < TTRUE
   s" a body that copies and drops an open value 320 times checks within 6 times 80" T-LABEL
   \ Each copy and drop taints the value; a scan that judges every taint after each
   \ token grows with the taints' square, past 6 times.
   80 TAINTS-WORK {: few:n :}   320 TAINTS-WORK {: many:n :}
   many  few 6 *  < TTRUE
   s" a literal, +, a call, dup drop and >r r> cost under 512 cells within 3 times under 16" T-LABEL
   \ A step's cost bounded by the cells it touches stays near 1 time at 32 times
   \ the depth; a step that walks the whole stack grows toward 32.
   16 1000 REPEATS-WORK {: shallow:n :}   512 1000 REPEATS-WORK {: deep:n :}
   deep  shallow 3 *  < TTRUE
   s" a body over a quotation type twice at each level checks 64 levels within 6 times 16" T-LABEL
   \ Linear work grows about 4 times at four times the levels, as a call or run pairs
   \ copies of one source without making the pair; 6 fails work that grows with their square.
   16 TWINS-WORK {: few:n :}   64 TWINS-WORK {: many:n :}
   many  few 6 *  < TTRUE
   s" an unsigned body over a quotation type twice at each level checks 14 levels within 8 times 12" T-LABEL
   \ A walk that renders each copy of a shared quotation again grows about 14 times; copying each
   \ occurrence, as the record build and the check do, grows about 4.
   12 UNSIGNED-TWINS-WORK {: few:n :}   14 UNSIGNED-TWINS-WORK {: many:n :}
   many  few 8 *  < TTRUE
   s" a call or run of a chain's last two copies checks 256 levels within 5 times 64" T-LABEL
   \ An occurs check that walks the whole type built so far at each bind grows a call's and a run's
   \ work with the levels' square, past 5 times; the rest of the work stays under 4 times.
   s"  dup SIGNATURE-NESTING:SN-TW SIGNATURE-NESTING:SN-TK2" CHAIN-LINEAR? TTRUE
   s"  dup dup SIGNATURE-NESTING:SN-TW SIGNATURE-NESTING:SN-RUN2" CHAIN-LINEAR? TTRUE
   s" a store over a type holding one type twice at each level checks 20 levels within 4 times 8" T-LABEL
   \ A walk of the stored type that passes a shared part again doubles its work at each level.
   8 SPREAD-WORK {: few:n :}   20 SPREAD-WORK {: many:n :}
   many  few 4 *  < TTRUE
   s" a store over a type holding one type twice at each level checks 320 levels within 5 times 80" T-LABEL
   \ A scope, spread or stored walk of the whole term at each level grows with the levels' square;
   \ answers kept on the type's structure key grow about 4 times.
   80 SPREAD-WORK {: few:n :}   320 SPREAD-WORK {: many:n :}
   many  few 5 *  < TTRUE
   s" a store over a type holding the input's type variable at each level checks 320 levels within 5 times 80" T-LABEL
   \ An open type has no structure key: answers kept on it pass to the var a call renames its own
   \ to, so the work grows about 4 times, not with the square.
   80 VAR-SPREAD-WORK {: few:n :}   320 VAR-SPREAD-WORK {: many:n :}
   many  few 5 *  < TTRUE
   s" a quotation literal over a quotation type twice at each level checks 16 levels within 4 times 8" T-LABEL
   \ A walk of the literal's type that opens each copy it passes doubles its work at each level.
   8 HELD-WORK {: few:n :}   16 HELD-WORK {: many:n :}
   many  few 4 *  < TTRUE
   s" a root check over a type holding one 64 levels deep at 256 places adds under a tenth" T-LABEL
   \ A root walk that passes the shared deep type again pays its 64 levels at each place.
   ROOT-ADDS-LITTLE? TTRUE
   s" a quotation type twice at each level joined with one apart only in an integer width checks" T-LABEL
   s"  SIGNATURE-NESTING:SN-O8" s"  SIGNATURE-NESTING:SN-OC" WIDTH-TWINS-CHECK
   s"  SIGNATURE-NESTING:SN-OC" s"  SIGNATURE-NESTING:SN-O8" WIDTH-TWINS-CHECK
   s"  SIGNATURE-NESTING:SN-L8" s"  SIGNATURE-NESTING:SN-LC" WIDTH-TWINS-CHECK
   s"  SIGNATURE-NESTING:SN-LC" s"  SIGNATURE-NESTING:SN-L8" WIDTH-TWINS-CHECK
   s"  SIGNATURE-NESTING:SN-N8" s"  SIGNATURE-NESTING:SN-NC" WIDTH-TWINS-CHECK
   s"  SIGNATURE-NESTING:SN-NC" s"  SIGNATURE-NESTING:SN-N8" WIDTH-TWINS-CHECK
   s" a quotation's wrong input over its open input is a type fault over the same values" T-LABEL
   SRC-RESET  s" SN-QS2 ( n -- ) [: 1 SN-CF ;] execute" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-CF\""
   S\" \"expected\":\"n bool\",\"found\":\"n n\"" VERDICT-REJECTED PACKET-HAS
   s" a quotation's wrong input over a group it takes from below is a type fault" T-LABEL
   SRC-RESET  s" SN-QG ( snz<n,n> -- ) [: 1 SN-LHN ;] execute" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-LHN\""
   S\" \"expected\":\"snz<n,n> bool\",\"found\":\"snz<n,n> n\"" VERDICT-REJECTED PACKET-HAS
   s" an unsigned definition's wrong input over its inferred input is a type fault" T-LABEL
   SRC-RESET  s" SN-QI 1 SN-CF" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-CF\""
   S\" \"expected\":\"n bool\",\"found\":\"n n\"" VERDICT-REJECTED PACKET-HAS
   s" a call short against a declared empty input is a missing producer" T-LABEL
   SRC-RESET  s" SN-S ( -- ) 1 SN-CF" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-CF\""
   S\" \"expected\":\"n bool\",\"found\":\"n\"" VERDICT-REJECTED PACKET-HAS
   s" a call short against a named row is a missing producer" T-LABEL
   SRC-RESET  s" SN-SX ( R [ R -- S ] -- S ) execute 1 SN-CF" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"SN-CF\""
   S\" \"expected\":\"n bool\",\"found\":\"n\"" VERDICT-REJECTED PACKET-HAS
   s" a RECURSE with no declared effect is uncheckable for want of one, and says to declare one" T-LABEL
   RECURSE-NOSIG
   s" error[E-UNCHECKABLE]: recursion needs a declared stack effect" REJECTS
   s" = evaluated: : SN-DOWN dup 0 > IF 1 - RECURSE THEN ;" SAID  s" no effect to call" SAID
   s" help: declare the definition's stack effect after its name" SAID
   s" a RECURSE with no declared effect writes an uncheckable packet that says why" T-LABEL
   SRC-RESET RECURSE-TEXT
   S\" \"code\":\"E-UNCHECKABLE\"" S\" \"token\":\"RECURSE\""
   S\" \"message\":\"recursion needs a declared stack effect\"" VERDICT-UNCHECKABLE PACKET-HAS
   s" a RECURSE with no declared effect suggests declaring one" T-LABEL
   S\" \"code\":\"E-UNCHECKABLE\"" S\" \"token\":\"RECURSE\""
   S\" \"help\":\"declare the definition's stack effect after its name" VERDICT-UNCHECKABLE PACKET-HAS
   s" a RECURSE with no declared effect writes no declared note" T-LABEL
   PACKET-OPEN  SRC$ CHECK-CANDIDATE! VERDICT-UNCHECKABLE T=
   REJECTION:BUFFER$ S\" \"code\":\"E-UNCHECKABLE\"" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ S\" \"declared\"" STR:CONTAINS? TFALSE
   false REJECTION:JSON! REJECTION:BUFFER-OFF
   PACKET-PASSES
   s" a RECURSE in a does> clause is uncheckable for calling the defining word, and says where to recurse" T-LABEL
   RECURSE-DOES
   s" error[E-UNCHECKABLE]: recurse in a does> clause would call the defining word" REJECTS
   s" = evaluated: : SN-MK ( n -- ) create , does>" SAID  s" inside a `does>` clause" SAID
   s" help: move the recursion into a named word" SAID
   s" a RECURSE in a does> clause writes an uncheckable packet that says why" T-LABEL
   RECURSE-DOES
   S\" \"code\":\"E-UNCHECKABLE\"" S\" \"token\":\"RECURSE\""
   S\" \"message\":\"recurse in a does> clause would call the defining word\"" CLAUSE-PACKET-HAS
   s" a RECURSE in a does> clause suggests a named word to recurse in" T-LABEL
   RECURSE-DOES
   S\" \"code\":\"E-UNCHECKABLE\"" S\" \"token\":\"RECURSE\""
   S\" \"help\":\"move the recursion into a named word" CLAUSE-PACKET-HAS
   s" an effect with line breaks after (, before -- and before ) and a tab between its inputs loads" T-LABEL
   ADD-BLANKS  SRC$ TEST-EVAL:RC 0 T=   s" 1 2 SN-ADD" TEST-EVAL:N 3 T=
   s" a line break after a comma inside a family loads" T-LABEL
   RESULT-LINE  SRC$ TEST-EVAL:RC 0 T=
   s" an unknown type that ends a line rejects by its name alone" T-LABEL
   UNKNOWN-LINE
   s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `sn-nosuch`" REJECTS
   s" a word with no signature that drops a callee's quotation loads" T-LABEL
   QUOT-NIP  LOADS
   s" a word with no signature that passes a quotation over a value loads" T-LABEL
   QUOT-SWAP  LOADS
   s" a word with no signature that passes two quotations loads" T-LABEL
   QUOT-PAIR  LOADS
   s" a type mismatch prints its expected and found rows" T-LABEL
   SRC-RESET  s" : SN-MIS ( -- bool ) 1 ;" S+
   s" error[E-MISMATCH]: SN-MIS ends with n on the stack; its signature promises bool" REJECTS
   s" = expected: bool" SAID  s" = found: n" SAID
   s" a bare ^ in a signature is rejected for its missing element type" T-LABEL
   SRC-RESET  s" : SN-BP ( ^ -- ) drop ;" S+
   s" error[E-BARE-PTR-SIGNATURE]: `^` needs an element type" REJECTS
   s" a ^ a blank parts from its element type is a bare ^" T-LABEL
   SRC-RESET  s" : SN-BPU ( ^ u8 -- ) drop ;" S+
   s" error[E-BARE-PTR-SIGNATURE]: `^` needs an element type" REJECTS
   SRC-RESET  s" SN-BPU ( ^ u8 -- ) drop" S+
   S\" \"code\":\"E-BARE-PTR-SIGNATURE\"" S\" \"token\":\"^\""
   S\" \"message\":\"`^` needs an element type\"" VERDICT-REJECTED PACKET-HAS
   s" ptr in a signature is an unknown type: a pointer is ^T" T-LABEL
   SRC-RESET  s" : SN-PTR ( ptr u8 -- ) drop ;" S+
   s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `ptr`" REJECTS
   S\" = help: spell a pointer `^T`, `^` joined to the type it points at, as in `^u8`\n" SAID
   SRC-RESET  s" SN-PTR ( ptr u8 -- ) drop" S+
   S\" \"code\":\"E-UNKNOWN-SIGNATURE-TYPE\"" S\" \"token\":\"ptr\""
   S\" \"message\":\"unknown type `ptr` in signature\"" VERDICT-REJECTED PACKET-HAS
   s" ptr in a local's annotation is an unknown type" T-LABEL
   SRC-RESET  s" : SN-PTRL ( ^u8 -- ) {: p:ptr :} ;" S+
   s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `ptr` in the annotation of local `p`" REJECTS
   S\" = help: spell a pointer `^T`, `^` joined to the type it points at, as in `p:^u8`\n" SAID
   SRC-RESET  s" SN-PTRL ( ^u8 -- ) {: p:ptr :}" S+
   S\" \"code\":\"E-UNKNOWN-SIGNATURE-TYPE\"" S\" \"token\":\"ptr\""
   S\" \"message\":\"unknown type `ptr` in the annotation of local `p`\"" VERDICT-REJECTED PACKET-HAS
   s" an unknown type inside a local's annotation is named, placed and helped as in a signature" T-LABEL
   SRC-RESET  s" : SN-NU ( n -- ) {: p:option<ptr> :} ;" S+
   s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `ptr` in the annotation of local `p`" REJECTS
   S\" ^ evaluates the text below\n" SAID
   S\" = evaluated: : SN-NU ( n -- ) {: p:option<ptr> :} ;\n                                          ^^^ unknown type\n" SAID
   S\" = help: spell a pointer `^T`, `^` joined to the type it points at, as in `p:option<^u8>`\n" SAID
   s" a `ptr` after a local's `^` is helped by the annotation with `^u8` in its place" T-LABEL
   SRC-RESET  s" : SN-NP ( n -- ) {: p:^ptr :} ;" S+
   s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `ptr` in the annotation of local `p`" REJECTS
   S\" = help: spell a pointer `^T`, `^` joined to the type it points at, as in `p:^^u8`\n" SAID
   s" a local's annotation of the wrong arity names its family, then its local, and places the family" T-LABEL
   SRC-RESET  s" : SN-AR ( n -- ) {: p:option<n,n> :} ;" S+
   s" error[E-WRONG-ARITY]: type family `option` in the annotation of local `p` takes 1 type argument, not 2" REJECTS
   S\" ^ evaluates the text below\n" SAID
   S\" = evaluated: : SN-AR ( n -- ) {: p:option<n,n> :} ;\n                                   ^^^^^^ wrong number of type arguments\n" SAID
   S\" = help: give `option` 1 type argument\n" SAID
   s" a local's annotation that ends early names its local and asks for one whole type" T-LABEL
   SRC-RESET  s" : SN-EN ( n -- ) {: p:option< :} ;" S+
   s" error[E-BAD-SIGNATURE]: the annotation of local `p` ends before it is complete" REJECTS
   S\" = help: write one whole type after `p:`, as in `p:n`\n" SAID
   s" an empty local's annotation ends before it is complete" T-LABEL
   SRC-RESET  s" : SN-EM ( n -- ) {: p: :} ;" S+
   s" error[E-BAD-SIGNATURE]: the annotation of local `p` ends before it is complete" REJECTS
   S\" = help: write one whole type after `p:`, as in `p:n`\n" SAID
   s" a token a local's annotation cannot hold is named as unexpected there" T-LABEL
   SRC-RESET  s" : SN-DD ( n -- ) {: p:option<--> :} ;" S+
   S\" error[E-BAD-SIGNATURE]: unexpected `--` in the annotation of local `p`\n" REJECTS
   s" a type scheme in a local's annotation is rejected as polymorphic: a local holds one type" T-LABEL
   SRC-RESET  s" : SN-LS ( n -- ) {: q:forall<p,[--]> :} ;" S+
   s" error[E-BAD-SIGNATURE]: polymorphic type `forall<p,[--]>` in the annotation of local `q`" REJECTS
   S\" ^ evaluates the text below\n" SAID
   S\" = evaluated: : SN-LS ( n -- ) {: q:forall<p,[--]> :} ;\n                                   ^^^^^^^^^^^^^^ a local holds one type\n" SAID
   S\" = help: write the type without `forall`: its type variables are then the definition's, as in `q:[--]`\n" SAID
   s" a nested type scheme in a local's annotation is placed and named by its binder, helped by the annotation without it" T-LABEL
   SRC-RESET  s" : SN-LP ( n -- ) {: q:^forall<p,[--]> :} ;" S+
   s" error[E-BAD-SIGNATURE]: polymorphic type `forall<p,[--]>` in the annotation of local `q`" REJECTS
   S\" = evaluated: : SN-LP ( n -- ) {: q:^forall<p,[--]> :} ;\n                                    ^^^^^^^^^^^^^^ a local holds one type\n" SAID
   S\" = help: write the type without `forall`: its type variables are then the definition's, as in `q:^[--]`\n" SAID
   s" a name that begins with forall holds no binder: the scheme inside it is placed and cut" T-LABEL
   SRC-RESET  s" NEWTYPE forallish<a> : SN-LX ( n -- ) {: q:forallish<forall<p,[--]>> :} drop ;" S+
   s" error[E-BAD-SIGNATURE]: polymorphic type `forall<p,[--]>` in the annotation of local `q`" REJECTS
   S\" ^ evaluates the text below\n" SAID
   S\" = evaluated: NEWTYPE forallish<a> : SN-LX ( n -- ) {: q:forallish<forall<p,[--]>> :} drop ;\n                                                                  ^^^^^^^^^^^^^^ a local holds one type\n" SAID
   S\" = help: write the type without `forall`: its type variables are then the definition's, as in `q:forallish<[--]>`\n" SAID
   s" a declared signature's binder after a name that begins with forall is placed at the binder" T-LABEL
   SRC-RESET  s" NEWTYPE forallish<a> defer SN-SB ( forallish<n> forall<p,[--]> -- )" S+
   s" error[E-BAD-SIGNATURE]: the declared signature of `SN-SB` binds a callback scope" REJECTS
   S\" ^ evaluates the text below\n" SAID
   S\" = evaluated: NEWTYPE forallish<a> defer SN-SB ( forallish<n> forall<p,[--]> -- )\n                                                             ^^^^^^^ binder in a declared signature\n" SAID
   S\" = signature: forallish<n> forall<p,[--]> --\n" SAID
   S\" = help: drop the binder from the signature of `SN-SB`: only a checked `:` definition binds a callback scope\n" SAID
   s" ptr in a stored signature is an unknown type: a pointer is ^T" T-LABEL
   SRC-RESET  s" defer SN-PTRD ( ptr -- )" S+
   s" error[E-BAD-STORED-SIGNATURE]: the signature of `SN-PTRD` cannot be recorded" REJECTS
   S\" = help: spell a pointer `^T`, `^` joined to the type it points at, as in `^u8`\n" SAID
   s" a stored row that is one rejected token is placed at its name, helped by that token" T-LABEL
   SRC-RESET  s" defer SN-ARD (option)" S+
   s" error[E-BAD-STORED-SIGNATURE]: the signature of `SN-ARD` cannot be recorded" REJECTS
   S\" = help: give `option` 1 type argument\n" SAID
   s" a body's tick of another package's private primitive is rejected as undefined" T-LABEL
   SRC-RESET  s" : SN-TICK ( -- ) ['] xref-retarget drop ;" S+
   s" error[E-UNDEFINED]: cannot find word `xref-retarget`" REJECTS ;

\ Run while a package holding a rendering statement's mark is open, so MADE is
\ a name the run may define to these texts and to no other.
: UNSEEN-CASES ( -- )
   s" an is target the run may define defers its definition to the run" T-LABEL
   SRC-RESET  s" SN-IS-UNSEEN ( -- ) ['] T-RESET is MADE-D" S+
   SRC$ CHECK-CANDIDATE! VERDICT-DEFERRED T=
   s" a covered name after a pinned reason keeps the reason" T-LABEL
   SRC-RESET  s" SN-LOOPLESS ( -- ) i drop MADE" S+
   S\" \"code\":\"E-NO-LOOP\"" S\" \"token\":\"i\""
   S\" \"message\":\"no loop is open here\"" VERDICT-REJECTED PACKET-HAS
   s" a covered name after a pinned mismatch keeps the mismatch" T-LABEL
   SRC-RESET  s" SN-MISMATCH ( -- ) 1 IF THEN MADE" S+
   S\" \"code\":\"E-MISMATCH\"" S\" \"token\":\"IF\""
   S\" \"expected\":\"bool\",\"found\":\"n\"" VERDICT-REJECTED PACKET-HAS
   s" the mark does not cover another package's qualified name" T-LABEL
   SRC-RESET  s" SN-QUAL-UNSEEN ( -- ) SIGNATURE-NESTING:MADE" S+
   S\" \"code\":\"E-UNDEFINED\"" S\" \"token\":\"SIGNATURE-NESTING:MADE\""
   S\" \"message\":\"cannot find word `SIGNATURE-NESTING:MADE`\"" VERDICT-REJECTED PACKET-HAS ;

\ A definer that makes a word from a name and an effect, and evaluates no text.
: SN-MAKE ( -- ) s" SN-MADE" EFFECT:EMPTY define-word postpone ; ;
\ A word that may register a nominal type, and evaluates no text.
TYPED-VARIABLE SN-NOMQ [ -- nominal ]
: SN-NOM ( -- ) SN-NOMQ @ execute ;
\ A definer that declares a typed variable.
: SN-MKV ( -- ) s" SN-VV" EFFECT:N EFFECT:VARIABLE-OF ;

\ A definition whose signature names a type no source declares, which the
\ check rejects or defers.
: MISSING-TYPE ( -- ) SRC-RESET  s" SN-MT ( sn-unmade -- ) drop" S+ ;
: MISSING-REJECTED ( -- )
   MISSING-TYPE
   S\" \"code\":\"E-UNKNOWN-SIGNATURE-TYPE\"" S\" \"token\":\"sn-unmade\""
   S\" \"message\":\"unknown type `sn-unmade` in signature\"" VERDICT-REJECTED PACKET-HAS ;
: MISSING-DEFERRED ( -- ) MISSING-TYPE  SRC$ CHECK-CANDIDATE! VERDICT-DEFERRED T= ;

\ Each runs in scope after the statement its label names.
: MADE-TYPE-CASES ( -- )
   s" a missing type after a call that only defines words is rejected" T-LABEL
   MISSING-REJECTED ;
: VARIABLE-TYPE-CASES ( -- )
   s" a missing type after a call that declares a typed variable is rejected" T-LABEL
   MISSING-REJECTED ;
: NOMINAL-TYPE-CASES ( -- )
   s" a missing type after a call that may register a nominal type defers its definition" T-LABEL
   MISSING-DEFERRED ;
: LEFT-TYPE-CASES ( -- )
   s" a missing type after a top-level call of a definition the check left to the run defers its definition" T-LABEL
   MISSING-DEFERRED ;

: REPORT ( -- )
   JSON-WAS @ REJECTION:JSON!
   T-REPORT
   s" signature-nesting: ok" type cr ;
;package

SIGNATURE-NESTING:RUN
false [if] \ off until dot habu-check-two-different-0674c57c
SIGNATURE-NESTING:PAIR-CASE
[then]

\ The source scan of a rendering statement marks the open package, and the mark
\ covers it alone; the cases run in the scan's scope.
package UNSEEN-NAMES
s\" s\" \" evaluate-closed" ' SIGNATURE-NESTING:UNSEEN-CASES VERIFY:SOURCE-BUF-THEN-IN-SCOPE
s" SIGNATURE-NESTING:SN-MAKE" ' SIGNATURE-NESTING:MADE-TYPE-CASES VERIFY:SOURCE-BUF-THEN-IN-SCOPE
s" SIGNATURE-NESTING:SN-NOM" ' SIGNATURE-NESTING:NOMINAL-TYPE-CASES VERIFY:SOURCE-BUF-THEN-IN-SCOPE
s" SIGNATURE-NESTING:SN-MKV" ' SIGNATURE-NESTING:VARIABLE-TYPE-CASES VERIFY:SOURCE-BUF-THEN-IN-SCOPE
s" SIGNATURE-NESTING:SN-MAKE : SN-USE ( -- ) SN-MADE ; SN-USE" ' SIGNATURE-NESTING:LEFT-TYPE-CASES VERIFY:SOURCE-BUF-THEN-IN-SCOPE
;package

SIGNATURE-NESTING:REPORT
