\ reason.f - a failure's stated text, package REASON. A throw code's ERROR:TEXT$
\ is one static text; REASON:THROW throws a code together with a text the
\ thrower composed, the numbers that made it fail, and REASON:TEXT$ answers it
\ at the catch. ERROR cannot keep it: it is sealed and loads below VEC.
\ CONTRACT. A text answers while the throw that stated it, or one carrying it
\ on (`finally`, a catch's throw on, in its body or out of a word the body
\ handed the code to, an `evaluate` or `include` it leaves with a code other
\ than an exit status 1-255), is the newest the task began. A stated throw
\ caught inside a cleanup leaves the throw unwinding through it with no text
\ (the task keeps one). A catch reads REASON:TEXT$ before it runs anything
\ else. A code a task ends with, as TASK:JOIN's err, carries no text:
\ the joiner's REASON:TEXT$ reads its own. A text is written between
\ REASON:OPEN and REASON:STOP; only REASON's part words and pure reads run
\ between them, since an OPEN there would clear the text being written.
\ STORAGE CLASS. TASK-LOCAL: per task two vector cells, the last text and the
\ next, and a hide count in the REASON-ABI band (src/habu/layout.f), beside
\ the text cells REJECTION keeps; a vector is made on its first use and TASK
\ releases both as each activation ends; the main task's vectors last the
\ process.

require src/habu/layout.f
require src/core/exit-status.f
require src/core/rejection.f
require src/lib/error.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/unicode/visible.f
require src/lib/utf8-scalar.f

package REASON
EXPORT BOOT:data-base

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

\ The band's text cells hold a vector's address.
CAST: >TEXT-CELL ( ^n -- ^^VEC:vector<u8> )

: LAST-CELL ( -- ^^VEC:vector<u8> )
   data-base REASON-ABI:TEXT-OFF + >TEXT-CELL ;

: NEXT-CELL ( -- ^^VEC:vector<u8> )
   data-base REASON-ABI:NEXT-OFF + >TEXT-CELL ;

\ The cell's vector, made on its first use; the cell is NULL-PTR until then.
: MADE ( ^^VEC:vector<u8> -- ^VEC:vector<u8> ) {: c:^ :}
   c @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW c ! then
   c @ ;

: LAST-TEXT ( -- ^VEC:vector<u8> )  LAST-CELL MADE ;

: NEXT-TEXT ( -- ^VEC:vector<u8> )  NEXT-CELL MADE ;

: DELETE-TEXT ( ^^VEC:vector<u8> -- ) {: c:^ :}
   c @ VEC:DELETE  NULL-PTR c ! ;

public

\ Whether input is hidden: inside HIDDEN.
: HIDDEN? ( -- bool )  HIDE-COUNT @ 0 > ;

\ Runs the quotation with VISIBLE, QUOTE and BYTE writing `(hidden)` for the
\ input's bytes; nested runs stay hidden until the outermost ends.
: HIDDEN ( R [ R -- S ] -- S )
   {: body :}
   1 HIDE-COUNT +!  body [: -1 HIDE-COUNT +! ;] finally ;

\ The text the task's newest throw stated, or carries on, when that threw code
\ n, else empty. A catch's throw carries the caught text on only when it
\ throws the cell catch answered, moved only by stack words, >r r> or a local,
\ or when that code leaves a word the body called with the cell as an input; a
\ code read from a variable, answered by a word or computed, `c 0 +` included,
\ is a new throw with no text.
\ The bytes stay until the task's next REASON:THROW or REASON:STOP.
: TEXT$ ( n -- str )  REJECTION:CARRIED-TEXT$ ;

\ Code n's text, read when TEXT$ is: the text its throw stated, else the text
\ its declaration gave it; empty when it has neither.
: CAUGHT$ ( n -- str ) {: code:n :}
   code TEXT$ {: t:str :}
   t STR:LEN 0<> if t exit then
   code ERROR:TEXT$ ;

\ Throws code n with the span kept as the calling task's text, replacing any
\ earlier one. The span is appended after the old text, then moved to the
\ front, so it may be the caller's scratch or the old text, a rethrow's
\ REASON:TEXT$; a copy that throws passes its own code on with no text kept.
: THROW ( str n -- ) {: s:str code:n :}
   LAST-TEXT {: t:^ :}
   t VEC:COUNT {: k:n :}
   s t VEC:APPEND
   t VEC:BYTES STR:DATA {: p:^ :}
   p k + p s STR:LEN BYTE-COPY
   t s STR:LEN VEC:RESIZE
   t VEC:BYTES code REJECTION:PASS-TEXT ;

\ The most bytes of the input a quoted part shows.
32 constant QUOTE-MOST

\ The span as far as a quote shows it, cut at QUOTE-MOST on a character's
\ first byte, and whether that cuts it.
: SHOWN ( str -- str bool ) {: s:str :}
   s QUOTE-MOST UTF8:FIT {: k:n :}
   s STR:DATA k >str  k s STR:LEN < ;

\ Empties the next text.
: OPEN ( -- )  NEXT-TEXT 0 VEC:RESIZE ;

\ Appends the span as given.
: APPEND ( str -- )  NEXT-TEXT VEC:APPEND ;

\ Appends `L:C: `, the line then the column.
: AT ( n n -- ) {: line:n col:n :}
   line FMT:INT$ APPEND  s" :" APPEND  col FMT:INT$ APPEND  s" : " APPEND ;

: EXPECTED ( -- )  s" expected " APPEND ;

: FOUND ( -- )  s" , found " APPEND ;

: FIX ( -- )  s" ; " APPEND ;

\ Appends the span's visible form, or `(hidden)` inside HIDDEN.
: VISIBLE ( str -- ) {: s:str :}
   HIDDEN? if s" (hidden)" APPEND exit then
   s NEXT-TEXT UNICODE-VISIBLE:APPEND ;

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

\ Throws code n with the next text through REASON:THROW.
: STOP ( n -- ) {: code:n :}
   NEXT-TEXT VEC:BYTES code THROW ;

\ Deletes the calling task's texts.
: RELEASE ( -- )
   REJECTION:DROP-TEXT
   LAST-CELL DELETE-TEXT
   NEXT-CELL DELETE-TEXT ;

;package
