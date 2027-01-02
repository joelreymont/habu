\ reason.f - a failure's stated text, package REASON. A throw code's ERROR:TEXT$
\ is one static text; REASON:THROW throws a code together with a text the
\ thrower composed, the numbers that made it fail, and REASON:TEXT$ answers it
\ at the catch. ERROR cannot keep it: it is sealed and loads below VEC.
\ CONTRACT. A text answers while the throw that stated it, or one carrying it
\ on (`finally`, a catch's throw on, in its body or out of a word the body
\ handed the code to, an `evaluate` or `include` it leaves with a code other
\ than an exit status 1-255), is the newest the task began. A `finally` or
\ `c2-invoke` whose body's throw states a text holds it while its cleanup
\ runs, so texts the cleanup states, thrown or caught, leave it to answer
\ once the throw goes on. A catch reads REASON:TEXT$ before it runs anything
\ else. TASK:JOIN's err keeps the text the task's throw stated; a joiner that
\ throws it writes `e REASON:TEXT$ e REASON:THROW`. A memory fault the crash
\ handler delivers as a throw states its kind; the first TEXT$ that answers
\ it writes the kind, the address and the word whose code faulted as the
\ task's last text, so that text stays until the next THROW, THROW-STAMPED or
\ STOP. A text is written between REASON:OPEN and REASON:STOP; only REASON's
\ part words and pure reads run between them, since an OPEN there would clear
\ the text being written.
\ A stated text's STAMP names the throw that stated it, unlike any other throw
\ the task began, and answers while TEXT$ does; a throw carrying the text on
\ keeps it, and a throw stating it again (THROW of TEXT$, THROW-KEPT,
\ TASK:JOIN's err) takes its own. A word learns its throw's stamp before
\ throwing through THROW-STAMPED.
\ FAULT TEXT. Per task, FAULT-THROW-CELL is 0, no fault yet, k, the number of
\ the throw the last delivered memory fault began, its text pending, or -k, its
\ text written: the crash handler stores k from any state; the TEXT$ whose
\ carried stamp is k stores -k and writes the text; a TEXT$ of any other throw
\ leaves it. A `finally` holds the FAULT- cells with the text, so its body's
\ fault keeps its address and word past a fault or a TEXT$ in its cleanup.
\ READER'S CATCH. READER-CATCH-CELL is 0 or the catch frame READER-RUN runs a
\ text in. READER-RUN stores its frame and puts back the one before; the crash
\ handler, delivering a fault to that frame, stores 0 and writes no record, and
\ READER-RUN, finding 0, writes it at the running token. A fault a nearer catch
\ takes finds another frame: the handler writes its record, with no place. In an
\ `hb --check --json` the handler writes none while any text is being read, and
\ the first READER-RUN each fault reaches, whichever frame took it, writes it.
\ STORAGE CLASS. TASK-LOCAL: per task two vector cells, the last text and the
\ next, and a hide count in the REASON-ABI band (src/habu/layout.f), beside
\ the text cells REJECTION keeps, and REASON-ABI's levels cell: a vector of
\ the last text for each depth of cleanups that hold a throw, as its hold-depth
\ cell counts them; a vector is made on its first use and TASK releases them
\ all as each activation ends; the main task's vectors last the process.

require src/habu/layout.f
require src/core/exit-status.f
require src/core/rejection.f
require src/lib/error.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/fmt.f
require src/lib/unicode/visible.f
require src/lib/utf8-scalar.f

package REASON
EXPORT BOOT:data-base
EXPORT POINTER-STORAGE:DATA-CELL
EXPORT XREF:XREF-ADDR>REC
EXPORT REASON-ABI:HOLDS-CELL
EXPORT REASON-ABI:LEVELS-CELL
EXPORT REJECTION:STEP-AT$
EXPORT REJECTION:OUT-CELL
EXPORT REJECTION:BUF-ON
EXPORT REJECTION:HUSH

\ The band states each cell's width in bytes; a narrower one would let the
\ last cell's store reach the next band.
: BAND-AGREE ( -- )
   REASON-ABI:TEXT-OFF REASON-ABI:CODE-OFF -  CELL <>
   REASON-ABI:NEXT-OFF REASON-ABI:TEXT-OFF -  CELL <>  or
   REASON-ABI:HIDE-OFF REASON-ABI:NEXT-OFF -  CELL <>  or
   REASON-ABI:TEXT-A-OFF REASON-ABI:HIDE-OFF -  CELL <>  or
   REASON-ABI:TEXT-U-OFF REASON-ABI:TEXT-A-OFF -  CELL <>  or
   REASON-ABI:END REASON-ABI:TEXT-U-OFF -  CELL <>  or if
      s" reason: a cell differs from the REASON-ABI band's widths"
      EXIT-STATUS:INTERNAL die
   then ;
BAND-AGREE

: HIDE-COUNT ( -- ^n )
   data-base REASON-ABI:HIDE-OFF + ;

\ The band's text cells hold a vector's address, none until its first use, or
\ DROP-MARK's once the heap could not grow the text.
CAST: >TEXT-CELL ( ^n -- ^nullable<VEC:vector<u8>> )

: LAST-CELL ( -- ^nullable<VEC:vector<u8>> )
   data-base REASON-ABI:TEXT-OFF + >TEXT-CELL ;

: NEXT-CELL ( -- ^nullable<VEC:vector<u8>> )
   data-base REASON-ABI:NEXT-OFF + >TEXT-CELL ;

\ A dropped text's mark; no vector word runs on it.
TYPED-VARIABLE DROP-MARK VEC:vector<u8>

: DROPPED? ( ^nullable<VEC:vector<u8>> -- bool )
   @ DROP-MARK NULLABLE:SOME = ;

\ The cell's vector, made on its first use and after a drop.
: MADE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> ) {: c:^ :}
   c DROPPED? if NULLABLE:NONE c ! then
   c @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: NEXT-TEXT ( -- ^VEC:vector<u8> )  NEXT-CELL MADE ;

: DELETE-TEXT ( ^nullable<VEC:vector<u8>> -- ) {: c:^ :}
   c DROPPED? if NULLABLE:NONE c ! then
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

\ Whether the span starts in the vector's block, as the old text does.
: HELD? ( str ^VEC:vector<u8> -- bool ) {: s:str t:^ :}
   s STR:DATA  t VEC:BYTES STR:DATA  - {: off:n :}
   off 0 >=  off t VEC:CAP <  and ;

\ The span as the vector's bytes: one the block holds moves to its start, so
\ only a span from elsewhere takes room.
: STORE ( str ^VEC:vector<u8> -- ) {: s:str t:^ :}
   s t HELD? if
      s STR:DATA  t VEC:BYTES STR:DATA  s STR:LEN BYTE-COPY
      t s STR:LEN VEC:RESIZE-N exit
   then
   t 0 VEC:RESIZE  s t VEC:APPEND ;

\ Runs the part, which writes the cell's text; when the heap cannot grow it,
\ the text is dropped, so its throw keeps its code.
: WRITTEN ( [ -- ] ^nullable<VEC:vector<u8>> -- ) {: part c:^ :}
   part catch {: rc:n :}
   rc 0= if exit then
   rc E-MEM-MAP <> if rc throw then
   c DELETE-TEXT  DROP-MARK NULLABLE:SOME c ! ;

\ The cell's text, empty once dropped.
: CELL$ ( ^nullable<VEC:vector<u8>> -- str ) {: c:^ :}
   c DROPPED? if s" " exit then
   c MADE VEC:BYTES ;

\ The number of frames holding a throw while their cleanup runs, a text it stated
\ in the vector of the depth below.
: DEPTH ( -- n )  data-base HOLDS-CELL + @ ;

CAST: >LEVELS ( ^n -- ^nullable<VEC:vector<nullable<VEC:vector<u8>>>> )

: LEVELS ( -- ^nullable<VEC:vector<nullable<VEC:vector<u8>>>> )
   data-base LEVELS-CELL + >LEVELS ;

\ The levels vector with at least n elements, none until a text's first use.
: LEVELS-FOR ( n -- ^VEC:vector<nullable<VEC:vector<u8>>> ) {: n:n :}
   LEVELS @ MATCH nullable
      none OF
         HEAP:ALLOCATOR n [type] nullable<VEC:vector<u8>> VEC:NEW-N
         dup NULLABLE:SOME LEVELS !
      ENDOF
      some OF {: v:^ :}
         v VEC:COUNT n < if v n VEC:RESIZE-N then  v
      ENDOF
   ;MATCH ;

\ The cell of the last text at the hold depth: LAST-CELL at depth 0, else the
\ levels vector's element depth - 1. Growing the vector can throw E-MEM-MAP.
: LEVEL-CELL ( -- ^nullable<VEC:vector<u8>> )
   DEPTH {: d:n :}
   d 0= if LAST-CELL exit then
   d LEVELS-FOR d 1 - VEC:AT ;

\ Runs the part on the vector of the task's last text at the hold depth: that
\ text, and whether the heap could hold it; empty when not.
: LAST-WRITTEN ( [ ^VEC:vector<u8> -- ] -- str bool ) {: part :}
   [: LEVEL-CELL ;] catch {: rc:n :}
   rc 0<> if
      drop  rc E-MEM-MAP <> if rc throw then  s" " false exit
   then
   {: c:^ :}
   [: c MADE part execute ;] c WRITTEN
   c CELL$  c DROPPED? 0= ;

\ A copy of the span in the task's last text at the hold depth, empty when the
\ heap cannot hold it.
: COPIED ( str -- str ) {: s:str :}
   [: s swap STORE ;] LAST-WRITTEN drop ;

\ A Wasm module traps on a fault, so it states none, and it holds no record to
\ name a word by.
HB-TARGET-WASM? [if]
: FAULT-TEXT ( n -- ) drop ;
[then]

HB-TARGET-WASM? 0= [if]
\ The task's cell at the offset, such as a FAULT- cell (src/habu/layout.f) the
\ crash handler keeps.
: FAULT-CELL ( n -- ^n )  data-base swap + cell-view ;

\ Hex digit k of n's 16, the first the highest, lower case as the fault's
\ record has them.
: DIGIT ( n n -- u8 ) {: v:n k:n :}
   v 60 k 4 * - rshift 15 and
   dup 10 < if [char] 0 + else 10 - [char] a + then >U8 ;

\ Appends 0x and n's 16 hex digits.
: HEX-PUT ( n ^VEC:vector<u8> -- ) {: v:n t:^ :}
   s" 0x" t VEC:APPEND
   16 0 ?do v i DIGIT t VEC:PUSH c! loop ;

: HEX-SAY ( n -- ) {: v:n :}
   s" 0x" REJECTION:EMIT-STR
   16 0 ?do v i DIGIT REJECTION:EMIT1 loop ;

\ Whether the record at the address, 0 for none, still holds code address n: a
\ definition made since the fault may have taken the record of a dropped word.
: HOLDS-CODE? ( n n -- bool ) {: owner:n at:n :}
   owner 0= if false exit then
   owner XREF-ADDR>REC {: rec:^ :}
   at rec XREF-START - dup 0 >= swap rec XREF-CODE-BYTES < and ;

\ The kind's text, then the address and the word or code address the FAULT-
\ cells hold, as the vector's bytes.
: FAULT-PUT ( str ^VEC:vector<u8> -- ) {: kind:str t:^ :}
   FAULT-OWNER-CELL FAULT-CELL @  FAULT-AT-CELL FAULT-CELL @ {: owner:n at:n :}
   t 0 VEC:RESIZE  kind t VEC:APPEND
   s" , address " t VEC:APPEND  FAULT-ADDRESS-CELL FAULT-CELL @ t HEX-PUT
   owner at HOLDS-CODE? 0= if  s" , at " t VEC:APPEND  at t HEX-PUT exit  then
   s" , in " t VEC:APPEND  owner XREF-ADDR>REC XREF-NAME$ t VEC:APPEND ;

\ When code n's carried text is the kind a delivered memory fault or stack
\ overflow stated, states the kind, address and word, or code address, as the
\ last text; a heap refusal leaves the kind, carried to the throw the refusal
\ began.
: FAULT-TEXT ( n -- ) {: code:n :}
   FAULT-THROW-CELL FAULT-CELL {: pending:^ :}
   pending @ {: k:n :}
   k 0 <= if exit then
   code REJECTION:CARRIED-STAMP k <> if exit then
   k negate pending !
   code REJECTION:CARRIED-TEXT$ {: kind:str :}
   [: kind swap FAULT-PUT ;] LAST-WRITTEN {: s:str kept:bool :}
   kept 0= if
      THROWS-CELL FAULT-CELL @ TEXT-STAMP-CELL FAULT-CELL ! exit
   then
   s STR:DATA REASON-ABI:TEXT-A-OFF DATA-CELL !
   s STR:LEN REASON-ABI:TEXT-U-OFF FAULT-CELL ! ;

\ A stack overflow's help, in fault-record.f CRS-HELP$'s words: that file is
\ the builder's and hb holds no copy of it.
: BOUNDS-HELP$ ( -- str )
   s" give a recursion an exit, or keep fewer values on the stack" ;

\ The notes of a fault's record: its address, for a memory fault, and the word
\ whose code faulted, else that code's address.
: FAULT-NOTES ( bool -- ) {: memory:bool :}
   memory if
      s" address" REJECTION:NOTE  FAULT-ADDRESS-CELL FAULT-CELL @ HEX-SAY
   then
   FAULT-OWNER-CELL FAULT-CELL @  FAULT-AT-CELL FAULT-CELL @ {: owner:n at:n :}
   owner at HOLDS-CODE? 0= if  s" at" REJECTION:NOTE  at HEX-SAY exit  then
   s" in" REJECTION:NOTE  owner XREF-ADDR>REC XREF-NAME$ REJECTION:EMIT-STR ;

\ Writes the record the crash handler left of the fault thrown as code, at the
\ running token, as the handler writes one (src/habu/fault-record.f). A text
\ already written has the address and the word; a lost one, neither.
: FAULT-SAID ( n -- ) {: code:n :}
   code REJECTION:CARRIED-TEXT$ {: kind:str :}
   code EXIT-STATUS:MEMORY-FAULT = {: memory:bool :}
   memory if s" E-MEMORY-FAULT" else s" E-STACK-BOUNDS" then REJECTION:OPEN
   kind STR:LEN 0= if s" a fault caught and thrown on" else kind then REJECTION:EMIT-STR
   STEP-AT$ {: t:str :}
   t STR:LEN 0<> if t REJECTION:AT  s" this faulted" REJECTION:EMIT-STR then
   code REJECTION:CARRIED-STAMP FAULT-THROW-CELL FAULT-CELL @ = if memory FAULT-NOTES then
   memory 0= if REJECTION:HELP  BOUNDS-HELP$ REJECTION:EMIT-STR then
   REJECTION:SAVE  REJECTION:SEND-SAVED ;

\ The throw of the last fault FAULT-LEFT recorded; src/habu/check-run.f puts back
\ what it was as it drops the record.
variable FAULT-TOLD

\ Whether code is a fault's that a check that writes JSON has yet to record: a
\ text goes with it, the fault's own or one stated again, or it lost its text to
\ a later fault and is thrown on with no place, as no other is.
: FAULT-UNTOLD? ( n -- bool ) {: code:n :}
   OUT-CELL @ 0= if false exit then
   code EXIT-STATUS:MEMORY-FAULT =  code EXIT-STATUS:STACK-BOUNDS =  or 0= if false exit then
   FAULT-THROW-CELL FAULT-CELL @ abs {: last:n :}
   last 0=  last FAULT-TOLD @ =  or if false exit then
   code REJECTION:CARRIED-STAMP 0<> if true exit then
   PLACE-STAMP-CELL FAULT-CELL @ THROWS-CELL FAULT-CELL @ =
   CHAIN-N-CELL FAULT-CELL @ 0 <  and ;

\ Records such a fault, past any capture or quiet scope, as the handler does.
: FAULT-LEFT ( n -- ) {: code:n :}
   code FAULT-UNTOLD? 0= if exit then
   FAULT-THROW-CELL FAULT-CELL @ abs FAULT-TOLD !
   BUF-ON @ HUSH @ {: on:n hush:n :}
   0 BUF-ON !  0 HUSH !  code FAULT-SAID  on BUF-ON !  hush HUSH ! ;

\ Runs q, which reads and runs a text, in a catch: the code it throws, 0 for
\ none. A fault this catch takes has its record written here.
: READER-RUN ( [ -- ] -- n ) {: q :}
   READER-CATCH-CELL FAULT-CELL @ {: outer:n :}
   [: HND-CELL FAULT-CELL @ READER-CATCH-CELL FAULT-CELL !  q execute ;] catch {: rc:n :}
   READER-CATCH-CELL FAULT-CELL @ {: mine:n :}
   outer READER-CATCH-CELL FAULT-CELL !
   rc 0<> if mine 0= if rc FAULT-SAID else rc FAULT-LEFT then then
   rc ;
[then]

\ Runs the part on the next text; a text dropped since OPEN takes none.
: PART ( [ -- ] -- ) {: part :}
   NEXT-CELL DROPPED? if exit then
   part NEXT-CELL WRITTEN ;

public

\ Whether input is hidden: inside HIDDEN.
: HIDDEN? ( -- bool )  HIDE-COUNT @ 0 > ;

\ Runs the quotation with VISIBLE, QUOTE and BYTE writing `(hidden)` for the
\ input's bytes; nested runs stay hidden until the outermost ends.
: HIDDEN ( R [ R -- S ] -- S )
   {: body :}
   1 HIDE-COUNT +!  body [: -1 HIDE-COUNT +! ;] finally ;

\ The text the task's newest throw stated, or carries on by the CONTRACT, when
\ that threw code n, else empty; the bytes stay until the next THROW,
\ THROW-STAMPED or STOP, or the first TEXT$ of a caught memory fault or stack
\ overflow, which writes its kind, address and word as the task's last text.
: TEXT$ ( n -- str )  dup FAULT-TEXT  REJECTION:CARRIED-TEXT$ ;

\ The stamp of the throw that stated the text TEXT$ n answers, read when TEXT$
\ is: no other throw the task began has it, and each throw carrying the text
\ on keeps it; 0 when TEXT$ answers no stated text.
: STAMP ( n -- n )  REJECTION:CARRIED-STAMP ;

\ Code n's text, read when TEXT$ is: the text its throw stated, else the text
\ its declaration gave it; empty when it has neither.
: CAUGHT$ ( n -- str ) {: code:n :}
   code TEXT$ {: t:str :}
   t STR:LEN 0<> if t exit then
   code ERROR:TEXT$ ;

\ Throws n with a copy of the span as the task's text, an empty text when the
\ heap cannot hold the copy; an empty span throws n plain and the text stays.
\ The span may be the old text.
: THROW ( str n -- ) {: s:str code:n :}
   s STR:LEN 0= if code throw then
   s COPIED code REJECTION:PASS-TEXT ;

\ Throws n with a copy of the span as THROW does, an empty span stated too,
\ after running the quotation with that throw's stamp, so a word records the
\ stamp STAMP n answers in the catch. A throw leaving the quotation goes on
\ stated again, under a stamp of its own. The quotation begins no throw it
\ catches itself: that throw would take the stamp, and this one another.
: THROW-STAMPED ( str n [ n -- ] -- ) {: s:str code:n note :}
   \ Copied before the stamp is read: a copy the heap rejects begins throws.
   s COPIED {: c:str :}
   REJECTION:NEXT-THROW {: k:n :}
   [: k note execute ;] catch {: rc:n :}
   rc 0<> if rc TEXT$ rc THROW then
   c code REJECTION:PASS-TEXT ;

\ A heap copy of the text code n's throw stated, none when it stated none
\ or no memory holds one; called first after the catch that took n.
: KEEP ( n -- nullable<VEC:vector<u8>> ) {: code:n :}
   code TEXT$ {: t:str :}
   t STR:LEN 0= if NULLABLE:NONE exit then
   [: HEAP:ALLOCATOR t STR:LEN [type] u8 VEC:NEW-N ;] catch {: rc:n :}
   rc 0<> if drop NULLABLE:NONE exit then
   {: v:^ :}
   t STR:DATA v VEC:BYTES STR:DATA t STR:LEN BYTE-COPY
   v NULLABLE:SOME ;

\ Throws n with the kept text, plain for none, and deletes the vector.
: THROW-KEPT ( nullable<VEC:vector<u8>> n -- ) {: v code:n :}
   v MATCH nullable
      none OF s" " code THROW ENDOF
      some OF {: w:^ :}
         [: w VEC:BYTES code THROW ;] [: w VEC:DELETE ;] finally
      ENDOF
   ;MATCH ;

\ The most bytes of the input a quoted part shows.
32 constant QUOTE-MOST

\ The span as far as a quote shows it, cut at QUOTE-MOST on a character's
\ first byte, and whether that cuts it.
: SHOWN ( str -- str bool ) {: s:str :}
   s QUOTE-MOST UTF8:FIT {: k:n :}
   s STR:DATA k >str  k s STR:LEN < ;

\ Empties the next text, making it afresh once dropped.
: OPEN ( -- )  [: NEXT-TEXT 0 VEC:RESIZE ;] NEXT-CELL WRITTEN ;

\ Appends the span as given.
: APPEND ( str -- ) {: s:str :}  [: s NEXT-TEXT VEC:APPEND ;] PART ;

\ Appends `L:C: `, the line then the column.
: AT ( n n -- ) {: line:n col:n :}
   line FMT:INT$ APPEND  s" :" APPEND  col FMT:INT$ APPEND  s" : " APPEND ;

: EXPECTED ( -- )  s" expected " APPEND ;

: FOUND ( -- )  s" , found " APPEND ;

: FIX ( -- )  s" ; " APPEND ;

\ Appends the span's visible form, or `(hidden)` inside HIDDEN.
: VISIBLE ( str -- ) {: s:str :}
   HIDDEN? if s" (hidden)" APPEND exit then
   [: s NEXT-TEXT UNICODE-VISIBLE:APPEND ;] PART ;

\ Appends the span's visible form in backticks, with `...` before the closing
\ one when the flag is true, or `(hidden)` alone inside HIDDEN.
: QUOTE ( str bool -- ) {: s:str cut:bool :}
   HIDDEN? if s" (hidden)" APPEND exit then
   s" `" APPEND
   s VISIBLE
   cut if s" ..." APPEND then
   s" `" APPEND ;

\ Appends `byte $HH`, or `(hidden)` inside HIDDEN.
: BYTE ( n -- )
   HIDDEN? if drop s" (hidden)" APPEND exit then
   s" byte $" APPEND  2 FMT:HEX-WIDTH$ APPEND ;

\ Appends `, found byte $HH at offset N`, the byte `(hidden)` inside HIDDEN.
: FOUND-BYTE ( n n -- ) {: c:n at:n :}
   FOUND c BYTE  s"  at offset " APPEND  at FMT:INT$ APPEND ;

\ Throws code n with the next text through REASON:THROW, plain once dropped.
: STOP ( n -- ) {: code:n :}
   NEXT-CELL CELL$ code THROW ;

\ Deletes the calling task's texts no frame holds: those of the hold depth and
\ deeper, and at depth 0 the last text and the levels vector too.
: RELEASE ( -- )
   REJECTION:DROP-TEXT
   NEXT-CELL DELETE-TEXT
   DEPTH {: d:n :}
   LEVELS @ MATCH nullable
      none OF ENDOF
      some OF {: v:^ :}
         v VEC:COUNT  d 1 - 0 max  ?do  v i VEC:AT DELETE-TEXT  loop
         d 0= if  v VEC:DELETE  NULLABLE:NONE LEVELS !  then
      ENDOF
   ;MATCH
   d 0= if LAST-CELL DELETE-TEXT then ;

;package
