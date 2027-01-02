\ fault-record.f - the text of the fault records a rejection's machine code
\ writes. A fault record is the bytes package REJECTION writes for an unplaced
\ rejection of the same parts, in prose or as one JSON object, on the
\ descriptor, as the main DATA's REJECTION-OUT-CELL and REJECTION-JSON-CELL
\ say. A site's emitter opens the record with its code and message, adds notes,
\ then stops or keeps it, the open record a linear token the checker holds to
\ that order; each
\ part's static text is built here twice, prose and JSON, and the run writes
\ the one the flag picks. REJECTION is Forth on a thread's VM stacks, and these
\ sites run where none can: a signal handler (no Forth word is
\ async-signal-safe), a stack past its bounds, a callback thread with no Habu
\ frame, a stop that must not be caught.
require src/core/exit-status.f
require src/core/rejection.f
require src/lib/string.f
require src/lib/arena.f
require src/lib/vector.f

package FAULT-RECORD
public
256 constant FAULT-FRAME
DEFLINEAR FAULT-RECORD:record
private
\ A file link zeroes scratch cells after each piece, so the texts are made when
\ first needed and released by the emitter that lays them. They live in an arena:
\ a cross-build runs this file on its host, and the heap here is the target's.
TYPED-VARIABLE TEXTS nullable<ARENA:arena> SCRATCH-ONLY
TYPED-VARIABLE PROSE-TEXT nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE JSON-TEXT nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE GUARD-TEXT nullable<VEC:vector<u8>> SCRATCH-ONLY
: TEXT-ARENA ( -- ^ARENA:arena )
   TEXTS @ MATCH nullable
      none OF ARENA:NEW dup NULLABLE:SOME TEXTS ! ENDOF
      some OF ENDOF
   ;MATCH ;
: NEW-TEXT ( -- ^VEC:vector<u8> )
   TEXT-ARENA ARENA:ALLOCATOR 0 [type] u8 VEC:NEW ;
\ The text in cell c, made when c holds none.
: CELL-TEXT ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF NEW-TEXT dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;
: PROSE ( -- ^VEC:vector<u8> ) PROSE-TEXT CELL-TEXT ;
: JSON ( -- ^VEC:vector<u8> ) JSON-TEXT CELL-TEXT ;
: GUARD ( -- ^VEC:vector<u8> ) GUARD-TEXT CELL-TEXT ;
public
\ The text an emitter lays next, then empties.
: FAULT-PROSE$ ( -- str ) PROSE VEC:BYTES ;
: FAULT-JSON$ ( -- str ) JSON VEC:BYTES ;
: FAULT-EMPTY ( -- )
   TEXTS @ MATCH nullable
      none OF ENDOF
      some OF ARENA:RELEASE ENDOF
   ;MATCH
   NULLABLE:NONE TEXTS !  NULLABLE:NONE PROSE-TEXT !
   NULLABLE:NONE JSON-TEXT !  NULLABLE:NONE GUARD-TEXT ! ;
private
\ An open record carries its open part: its message, or a note.
1 constant PART-MESSAGE
2 constant PART-NOTE
LINEAR: MINT ( n -- FAULT-RECORD:record )
LINEAR: ERASE ( FAULT-RECORD:record -- n )
: PART ( FAULT-RECORD:record -- FAULT-RECORD:record n )
   ERASE dup MINT swap ;

: PROSE+ ( str -- )  PROSE VEC:APPEND ;
: JSON+ ( str -- )  JSON VEC:APPEND ;
: BOTH+ ( str -- ) {: s:str :}  s PROSE+  s JSON+ ;

\ The byte at the pointer, as a JSON string holds it.
: ESC-BYTE ( ^u8 -- ) {: p:^ :}
   p c@ REJECTION:JSON-ESCAPE$ {: e:str :}
   e STR:LEN 0= IF p 1 >str JSON+ ELSE e JSON+ THEN ;
\ A caller's text, as a JSON string holds it.
: ESC+ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + ESC-BYTE loop ;

\ Closes the open part's JSON string, and the notes object after a note.
: SHUT ( FAULT-RECORD:record -- )
   ERASE PART-NOTE = IF S\" \"}" ELSE S\" \"" THEN JSON+ ;

public
\ A note's key, after the text before it.
: NOTE+ ( FAULT-RECORD:record str -- FAULT-RECORD:record )
   {: k:str :}
   S\" \n  = " PROSE+  k PROSE+  s" : " PROSE+
   S\" \"," JSON+
   ERASE PART-MESSAGE = IF S\" \"notes\":{" JSON+ THEN
   S\" \"" JSON+  k ESC+  S\" \":\"" JSON+
   PART-NOTE MINT ;

\ The record's start: its code and message.
: FAULT-OPEN ( str str -- FAULT-RECORD:record )
   {: code:str msg:str :}
   s" error[" PROSE+  code PROSE+  s" ]: " PROSE+  msg PROSE+
   S\" {\"severity\":\"error\",\"code\":\"" JSON+  code ESC+
   S\" \",\"message\":\"" JSON+  msg ESC+
   PART-MESSAGE MINT ;

\ A note whose value is an address, `0x` and its hex digits.
: FAULT-ADDRESS ( FAULT-RECORD:record str -- FAULT-RECORD:record )
   NOTE+  s" 0x" BOTH+ ;

\ Note `in`, the word whose code holds an address; n is the part open before
\ it, which FAULT-AT takes when the site finds no such word.
: FAULT-IN ( FAULT-RECORD:record -- FAULT-RECORD:record n )
   PART {: was:n :}  s" in" NOTE+  was ;

\ Note `at` and the address, from the part FAULT-IN found open.
: FAULT-AT ( FAULT-RECORD:record n -- FAULT-RECORD:record )
   swap ERASE drop MINT  s" at" FAULT-ADDRESS ;

\ The record's end, with its help, for a site that exits.
: FAULT-STOP ( FAULT-RECORD:record str -- ) {: h:str :}
   S\" \n  = help: " PROSE+  h PROSE+  S\" \n\n" PROSE+
   SHUT
   S\" ,\"help\":\"" JSON+  h ESC+  S\" \"}\n" JSON+ ;

\ The record's end, with its help, none for an empty text, for a site that
\ returns.
: FAULT-KEEP ( FAULT-RECORD:record str -- ) {: h:str :}
   h STR:LEN 0 <> IF S\" \n  = help: " PROSE+  h PROSE+ THEN
   S\" \n\n" PROSE+
   SHUT
   h STR:LEN 0 <> IF S\" ,\"help\":\"" JSON+  h ESC+  S\" \"" JSON+ THEN
   S\" }\n" JSON+ ;

\ The four stack-bounds messages and their help.
: CRS-DATA$ ( -- str ) s" the data stack ran past its bounds" ;
: CRS-RET$ ( -- str ) s" the return stack ran past its bounds" ;
: CRS-LOOP$ ( -- str ) s" the loop stack ran past its bounds" ;
: CRS-MACHINE$ ( -- str ) s" the machine stack ran past its bounds" ;
: CRS-HELP$ ( -- str )
   s" give a recursion an exit, or keep fewer values on the stack" ;

: TASK-GUARD$ ( -- str )
   s" ran on a task's thread, and only the main thread defines and allots" ;
: TASK-GUARD-HELP$ ( -- str )
   s" define and allot on the main thread before the task starts" ;

\ The lines both kernels' dictionary and code primitives print on a rejection,
\ with the lr and, after a colon, the rejected value: no fault record.
: NAMESPACE-RECORD-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: namespace-record with a definition pending, no record room, an empty name or one reaching the code ceiling, a colon at an edge or twice, or a name already recorded" ;
: NAMESPACE-PRIVATE-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: namespace-private index not a live package record below NDICT, or a record that has a private wordlist" ;
: ALIAS-RECORD-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: alias-record with a marker wid, a definition pending, a source that is no live definition or is internal, no record room, an empty name or one reaching the code ceiling, or a name taken" ;
: ALIAS-RECORD-SEALED$ ( -- str )
   s" E-SEAL-WORDLIST habu: alias-record into a wordlist protected by the seal" ;
: PACKAGE-SCOPE-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: package-scope! index not a live package record below NDICT with a private wordlist, a part outside a package or inside a part, or -1 with a parent" ;
: REPLAY-OPEN-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: replay-open with an overlay open, or a definition pending while a task is live" ;
: REPLAY-RECORD-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: replay-record with a marker wid, no overlay, a definition pending, no record room, an empty name or one reaching the code ceiling, or a name taken" ;
: RECORD-WID-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: record-wid! with no overlay, an index at or past NDICT, or an old or new wid neither a wordlist nor a retired marker" ;
: REPLAY-PRIVATE-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: replay-private with no overlay, an index not a live package record below NDICT, a grant to a record that has one, or a take-back below the saved WIDN" ;
: REPLAY-CLOSE-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: replay-close with no overlay, a definition pending, a parked definition while a task is live, NDICT below the saved count or above HW, CP below the saved CP, or WIDN below the saved WIDN" ;
: REPLAY-WIDN-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: replay-widn! with no overlay, or a mark below the saved WIDN or above WIDN" ;
: DEF-OPEN-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: def-open with a bad kind, a marker wid, a definition pending, CP at the code ceiling, no record room, an empty name or one reaching the code ceiling, or a name taken" ;
: DEF-OPEN-SEALED$ ( -- str )
   s" E-SEAL-WORDLIST habu: def-open into a wordlist protected by the seal" ;
: BODY-CAPTURE-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: body-capture past the body text capacity or wrapping" ;
: TRUST-SIG-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: trust-sig! with no definition pending" ;
: CREATED-SIG-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: created-sig! with no definition pending" ;
: DEF-CLOSE-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: def-close with no definition pending or no compiler latched" ;
: CODE-DEST-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: code destination is not CP:" ;
: RETARGET-INDEX-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: xref-retarget record index above NDICT:" ;
: RETARGET-LEN-BAD$ ( -- str )
   s" E-SEAL-VIOLATION habu: xref-retarget length 0 or above CODE-SPAN:MAX:" ;

\ "`<name>` <rest>", held until the record's next PIECE,.
: GUARD-MSG$ ( str str -- str )
   {: p:str r:str :}
   GUARD 0 VEC:RESIZE
   s" `" GUARD VEC:APPEND  p GUARD VEC:APPEND  s" ` " GUARD VEC:APPEND
   r GUARD VEC:APPEND
   GUARD VEC:BYTES ;

\ The callback rejections' messages and help: a thunk C entered, and an
\ outbound foreign call on a context another thread runs in.
: CB-NO-TABLE$ ( -- str )
   s" C called a callback before any callback was bound" ;
: CB-NO-TABLE-HELP$ ( -- str )
   s" bind it with `FFI-CB:ENTRY` before C can call it" ;
: CB-BUSY$ ( -- str )
   s" C called the callback on a second thread while another thread runs it" ;
: CB-BUSY-HELP$ ( -- str )
   s" bind it to `TASK:CALLER-CONTEXT` for calls from many threads at once" ;
: CB-UNBOUND$ ( -- str ) s" C called a callback whose slot is not bound" ;
: CB-UNBOUND-HELP$ ( -- str )
   s" keep the callback bound until the C library drops the pointer" ;
: CB-NO-REGION$ ( -- str )
   s" C called a callback bound to the caller's context on a thread with no region of its own" ;
: CB-NO-REGION-HELP$ ( -- str )
   s" call it only on a thread a Habu task runs" ;
: CB-OWNER-BUSY$ ( -- str )
   s" C called the callback on one thread while another thread runs in its context" ;
: CB-OWNER-BUSY-HELP$ ( -- str )
   s" call it only on the thread whose context it is bound to" ;
: CB-NO-FRAME$ ( -- str )
   s" C called the callback outside the foreign call that passed it" ;
: CB-NO-FRAME-HELP$ ( -- str )
   s" call it only while that foreign call runs" ;
: CB-NO-XT$ ( -- str )
   s" C called a callback slot that no `CALLBACK:` declared" ;
: CB-NO-XT-HELP$ ( -- str )
   s" pass C only the pointer `FFI-CB:ENTRY` answers" ;
: CB-DEFINED$ ( -- str ) s" the callback's body defined a word" ;
: CB-DEFINED-HELP$ ( -- str )
   s" define words on the main thread, outside callbacks" ;
: CB-CONTEXT-BUSY$ ( -- str )
   s" a foreign call ran in a context another thread is running in" ;
: CB-CONTEXT-BUSY-HELP$ ( -- str )
   s" call C from one thread at a time in a context, and bind callbacks other threads call to `TASK:CALLER-CONTEXT`" ;
;package
