\ rejection.f - every byte a diagnostic writes: the growable text a record is
\ built in, its JSON escaping and numbers, and the sink that sends a finished
\ record to a file descriptor or to a capture it grows. It also holds where a
\ diagnostic's source sits: the armed source, its map and the loader's file
\ path. Loads before the checker, where no emit exists, so bytes go out through
\ a one-byte buffer. Every cell, buffer and first room it writes is the running
\ task's own: its block, or its region's carry stamp, carried record and ended
\ cells, or a check's; SENT's cell, the main DATA's, is bumped atomically.
\ A rejection is printed in parts, called in this order: OPEN, or WARN for a
\ warning, at most one AT, any NOTEs, HELP, then STOP or KEEP. The caller
\ writes each part's text with EMIT-STR, EMIT-U or EMIT1 before the next part
\ word, which ends it. The record is built in TEXT, so a renderer that resets
\ TEXT-LEN cannot run inside one.

package REJECTION
private
EXPORT BOOT:data-base
EXPORT BOOT:MAIN-REGION
EXPORT POINTER-STORAGE:DATA-CELL
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL

\ Rounds n bytes up to whole cells.
: ROUND ( n -- n ) 1 cells 1 - +  1 cells negate and ;
\ TEXT holds the record being built, TEXT-LEN bytes of it. Each growable room
\ here but the pending one starts in TEXT-FIRST bytes of the block, so a record
\ is written after the system runs out of memory; a larger room is mapped.
16384 constant TEXT-FIRST                \ bytes of each first room
\ The block holds every cell, buffer and first room of a record; the cells
\ come first, each zero at its start, so FREE zeroes them as one run.
0
dup constant TEXT-P-OFF  1 cells +
dup constant TEXT-CAP-OFF  1 cells +
dup constant TEXT-LEN-OFF  1 cells +
dup constant DEST-OFF  1 cells +
dup constant AS-JSON-OFF  1 cells +
dup constant IN-JSON-OFF  1 cells +
dup constant UTF-NEED-OFF  1 cells +
dup constant UTF-LO-OFF  1 cells +
dup constant UTF-HI-OFF  1 cells +
dup constant UTF-N-OFF  1 cells +
dup constant PART-OFF  1 cells +
dup constant BUF-ON-OFF  1 cells +
dup constant BUF-FD-OFF  1 cells +
dup constant HELD-P-OFF  1 cells +
dup constant HELD-CAP-OFF  1 cells +
dup constant HELD-U-OFF  1 cells +
dup constant HELD-N-OFF  1 cells +
dup constant SAVED-P-OFF  1 cells +
dup constant SAVED-CAP-OFF  1 cells +
dup constant SAVED-U-OFF  1 cells +
dup constant SAVED-JSON-OFF  1 cells +
dup constant PENDING-P-OFF  1 cells +
dup constant PENDING-CAP-OFF  1 cells +
dup constant PENDING-U-OFF  1 cells +
dup constant PENDING-FAILS-OFF  1 cells +
dup constant NUM-V-OFF  1 cells +
dup constant NUM-N-OFF  1 cells +
dup constant QUIET-OFF  1 cells +
dup constant TALLY-OFF  1 cells +
dup constant FILE-U-OFF  1 cells +
dup constant LABELED-OFF  1 cells +
dup constant NAMED-OFF  1 cells +
dup constant LABEL-U-OFF  1 cells +
dup constant LABEL-NAME-U-OFF  1 cells +
dup constant SOURCE-A-OFF  1 cells +
dup constant SOURCE-U-OFF  1 cells +
dup constant SOURCE-LINE-OFF  1 cells +
dup constant SOURCE-COLUMN-OFF  1 cells +
dup constant SOURCE-BYTE-OFF  1 cells +
dup constant MAP-A-OFF  1 cells +
dup constant MAP-U-OFF  1 cells +
dup constant RUN-A-OFF  1 cells +
dup constant RUN-N-OFF  1 cells +
dup constant RUN-BIAS-OFF  1 cells +
dup constant RUN-HINT-OFF  1 cells +
dup constant CLOSER-A-OFF  1 cells +
dup constant CLOSER-U-OFF  1 cells +
dup constant CLOSER-BASE-OFF  1 cells +
dup constant NOTES-OFF  1 cells +
dup constant KEY-AT-OFF  1 cells +
dup constant GUTTER-OFF  1 cells +
dup constant PLACED-OFF  1 cells +
dup constant PLACE-FILE-A-OFF  1 cells +
dup constant PLACE-FILE-U-OFF  1 cells +
dup constant AT-LINE-OFF  1 cells +
dup constant AT-COLUMN-OFF  1 cells +
dup constant AT-BYTE-OFF  1 cells +
dup constant AT-END-OFF  1 cells +
dup constant LINE-A-OFF  1 cells +
dup constant LINE-U-OFF  1 cells +
dup constant LEAD-U-OFF  1 cells +
dup constant LAST-U-OFF  1 cells +
dup constant LAST-AT-OFF  1 cells +
dup constant CODE-A-OFF  1 cells +
dup constant CODE-U-OFF  1 cells +
dup constant EVALUATED-OFF  1 cells +
dup constant EVALUATED-A-OFF  1 cells +
dup constant EVALUATED-U-OFF  1 cells +
dup constant EVAL-TOKEN-A-OFF  1 cells +
dup constant EVAL-TOKEN-U-OFF  1 cells +
dup constant EVAL-LEAD-U-OFF  1 cells +
dup constant READER-A-OFF  1 cells +
dup constant READER-U-OFF  1 cells +
dup constant WORD-A-OFF  1 cells +
dup constant WORD-U-OFF  1 cells +
dup constant ROOT-A-OFF  1 cells +
dup constant ROOT-U-OFF  1 cells +
dup constant ROOT-OWN-OFF  1 cells +
dup constant LINES-OFF  1 cells +
dup constant WARNING-OFF  1 cells +
dup constant LABELS-P-OFF  1 cells +
dup constant LABELS-CAP-OFF  1 cells +
dup constant LABELS-U-OFF  1 cells +
dup constant EXIT-FILE-A-OFF  1 cells +
dup constant EXIT-FILE-U-OFF  1 cells +
dup constant HUSH-OFF  1 cells +
dup constant CELLS-BYTES
dup constant BYTE-BUF-OFF  1 ROUND +
dup constant UTF-BUF-OFF  3 ROUND +
dup constant NUM-BUF-OFF  20 ROUND +
dup constant FILE-BUF-OFF  PATH-CAP 1 + ROUND +
dup constant LABEL-BUF-OFF  PATH-CAP ROUND +
dup constant LABEL-NAME-BUF-OFF  PATH-CAP ROUND +
dup constant LAST-BUF-OFF  PATH-CAP ROUND +
dup constant TEXT-BASE-OFF  TEXT-FIRST ROUND +
dup constant HELD-BASE-OFF  TEXT-FIRST ROUND +
dup constant SAVED-BASE-OFF  TEXT-FIRST ROUND +
dup constant LABELS-BASE-OFF  TEXT-FIRST ROUND +
public
constant BLOCK-BYTES
private
\ A DATA cell the engine layout reserves that holds an address or none.
CAST: >OPTION-CELL ( ^u8 -- ^nullable<u8> )
: OPTION-AT ( n -- ^nullable<u8> ) data-base swap + >OPTION-CELL ;
\ The calling thread's block, which ends its task-variable area.
: BLOCK ( -- ^u8 )
   data-base USER-BAND:AREA-CELL + 0 ptr-field @ BLOCK-BYTES - ;
: CELL-AT ( n -- ^n ) BLOCK + cell-view ;
: PTR-AT ( n -- ^^u8 ) BLOCK + 0 ptr-field ;

: BYTE-BUF ( -- ^u8 ) BLOCK BYTE-BUF-OFF + ;
: TEXT-BASE ( -- ^u8 ) BLOCK TEXT-BASE-OFF + ;
: HELD-BASE ( -- ^u8 ) BLOCK HELD-BASE-OFF + ;
: SAVED-BASE ( -- ^u8 ) BLOCK SAVED-BASE-OFF + ;
: TEXT-P ( -- ^^u8 ) TEXT-P-OFF PTR-AT ;
: TEXT-CAP ( -- ^n ) TEXT-CAP-OFF CELL-AT ;               \ bytes at TEXT-P, 0 for none
: IN-JSON ( -- ^n ) IN-JSON-OFF CELL-AT ;          \ inside a JSON string: EMIT1 escapes
\ Which text of the record is open. A prose AT opens GAP-PART: the label's
\ first byte writes the space after the carets and opens LABEL-PART. An AT no
\ source holds opens DROP-PART, which drops the label: no place carries it.
\ Its end writes nothing and leaves LABEL-PART, so the notes after it print.
0 constant NO-PART
1 constant MESSAGE-PART
2 constant LABEL-PART
3 constant VALUE-PART
4 constant HELP-PART
5 constant GAP-PART
6 constant DROP-PART
: PART ( -- ^n ) PART-OFF CELL-AT ;
: BUF-ON ( -- ^n ) BUF-ON-OFF CELL-AT ;
: BUF-FD ( -- ^n ) BUF-FD-OFF CELL-AT ;   \ the descriptor records go to, xor 2
\ The capture, grown as TEXT is, holds HELD-U bytes; CAPTURE empties it.
: HELD-P ( -- ^^u8 ) HELD-P-OFF PTR-AT ;
: HELD-CAP ( -- ^n ) HELD-CAP-OFF CELL-AT ;        \ bytes at HELD-P, 0 for none
: HELD-U ( -- ^n ) HELD-U-OFF CELL-AT ;
: HELD-N ( -- ^n ) HELD-N-OFF CELL-AT ;            \ error records it holds
\ The record SAVE kept, SAVED-U bytes, in a buffer grown as the capture is.
: SAVED-P ( -- ^^u8 ) SAVED-P-OFF PTR-AT ;
: SAVED-CAP ( -- ^n ) SAVED-CAP-OFF CELL-AT ;
: SAVED-U ( -- ^n ) SAVED-U-OFF CELL-AT ;
: SAVED-JSON ( -- ^n ) SAVED-JSON-OFF CELL-AT ;    \ nonzero when it is JSON
\ The record PEND kept, PENDING-U bytes, in a mapped room of PENDING-CAP bytes;
\ PENDING-FAILS is nonzero while the rejection pending fails the build.
: PENDING-P ( -- ^^u8 ) PENDING-P-OFF PTR-AT ;
: PENDING-CAP ( -- ^n ) PENDING-CAP-OFF CELL-AT ;
: PENDING-U ( -- ^n ) PENDING-U-OFF CELL-AT ;
: PENDING-FAILS ( -- ^n ) PENDING-FAILS-OFF CELL-AT ;
: NUM-BUF ( -- ^u8 ) BLOCK NUM-BUF-OFF + ;
: NUM-V ( -- ^n ) NUM-V-OFF CELL-AT ;
: NUM-N ( -- ^n ) NUM-N-OFF CELL-AT ;

: DEST ( -- ^n ) DEST-OFF CELL-AT ;   \ 0 = stdout, 1 = TEXT (sig recording)
: TEXT-LEN ( -- ^n ) TEXT-LEN-OFF CELL-AT ;
: SENT-CELL ( -- ^n ) MAIN-REGION REJECTION-SENT-CELL + cell-view ;
: ENDED-CELL ( -- ^n ) data-base REJECTION-ENDED-CELL + cell-view ;
: TALLY-CELL ( -- ^n ) TALLY-OFF CELL-AT ;
CAST: >FLAG ( ^n -- ^bool )
: JSON ( -- ^bool )
   MAIN-REGION REJECTION-JSON-CELL + cell-view >FLAG ;
: OUT-CELL ( -- ^n ) MAIN-REGION REJECTION-OUT-CELL + cell-view ;
\ The lines of this process, an `hb --check --json`, go to descriptor n from here
\ on; -1 makes it no such process. Private: a program a check runs calls no such
\ word.
: LINES-TO ( n -- ) 1 + OUT-CELL ! ;
\ Whether a record opened now is JSON: as the program set, or a check's own.
: JSON-NOW? ( -- bool )
   OUT-CELL @ 0 <>  BUF-ON @ 0=  and  JSON @ or ;
\ Whether the record being written is JSON, as it was when it was opened.
: AS-JSON ( -- ^n ) AS-JSON-OFF CELL-AT ;
: JSON? ( -- bool ) AS-JSON @ 0 <> ;
: QUIET ( -- ^n ) QUIET-OFF CELL-AT ;
: HUSH ( -- ^n ) HUSH-OFF CELL-AT ;                \ the quiet scopes the engine has open
\ A check's own cells, the process's. LOUD is 0 where a quiet scope of the
\ program's drops a record as in a load, 1 where only the engine's do, and 2
\ where the program's errors wait too, in WAIT-U bytes of a mapped room, until
\ src/habu/check-run.f sends them or cuts them back to a length it read before.
variable LOUD        0 LOUD !
variable WAIT-U      0 WAIT-U !
variable WAIT-CAP    0 WAIT-CAP !
PTR-VARIABLE WAIT-P
\ HELD-PROSE is nonzero once the run of the program's made an error in prose, no
\ line of the check's; src/habu/check-run.f cuts it back as it does WAIT-U.
variable HELD-PROSE  0 HELD-PROSE !
\ The capture's records in a check, by form: FORMS-N cells of a mapped room, each
\ the byte where the form changes. The first stretch is JSON, empty or not.
variable FORMS-N     0 FORMS-N !
variable FORMS-CAP   0 FORMS-CAP !
PTR-VARIABLE FORMS-P
: HUSH+ ( n -- ) HUSH +! ;
\ Whether a record ended now is dropped.
: HUSHED? ( -- bool ) HUSH @ 0 <>  LOUD @ 0=  QUIET @ 0 <> and  or ;
public
\ True when every thread writes rejections as JSON.
: JSON@ ( -- bool ) JSON @ ;
\ Sets whether every thread writes rejections as JSON.
: JSON! ( bool -- ) JSON ! ;
\ The quiet-check scopes open in this task; outside a check a record ended in one
\ is dropped.
: QUIET@ ( -- n ) QUIET @ ;
\ Sets the count of quiet-check scopes open in this task.
: QUIET! ( n -- ) QUIET ! ;
\ The error records KEEP ended in this task and no quiet scope dropped, sent or
\ captured.
: TALLY ( -- n ) TALLY-CELL @ ;
\ The error records this process wrote to a descriptor, from any thread.
: SENT ( -- n ) SENT-CELL @ ;

private
: TEXT-MAP ( -- )
   TEXT-BASE TEXT-P !  TEXT-FIRST TEXT-CAP ! ;


: TEXT ( -- ^u8 )
   TEXT-CAP @ 0= IF TEXT-MAP THEN
   TEXT-P @ ;


\ Grows the room of c bytes at p, whose first room is f, to nc bytes that hold
\ its c bytes. The first room is the block's: it moves to fresh pages and is
\ zeroed; a later room's mapping grows, moving its pages where the system can.
\ ARENA-BYTES-GROW is not used: it loads after this file and reports a failed
\ map as a rejection, which the record writer cannot do for its own room.
: ROOM-GROW ( ^u8 ^u8 n n -- ^u8 ) {: p:^ f:^ c:n nc:n :}
   p f <> IF
      p c nc mremap 0 <> IF
         drop s" rejection: a record room's mremap failed" EXIT-STATUS:SYSTEM die
      THEN EXIT
   THEN
   nc map-anon 0 <> IF
      drop s" rejection: a record room's mmap failed" EXIT-STATUS:SYSTEM die
   THEN {: q:^ :}
   p q c >span ARENA-COPY  p c >span ARENA-ZERO  q ;

\ Doubles TEXT, keeping its bytes; a span taken from it before is stale.
: TEXT-GROW ( -- )
   TEXT-CAP @ 0= IF TEXT-MAP EXIT THEN
   TEXT-CAP @ {: oc:n :}
   TEXT-P @ TEXT-BASE oc oc 2 * ROOM-GROW TEXT-P !
   oc 2 * TEXT-CAP ! ;

\ The cap bytes at p, or the first room f when cap is 0, grown by doubling and
\ keeping their bytes until u more fit after the first used, and their new
\ capacity.
: FIT ( ^u8 ^u8 n n n -- ^u8 n ) {: p:^ f:^ cap:n used:n u:n :}
   cap 0= IF f TEXT-FIRST ELSE p cap THEN
   {: q:^ c:n :}
   c BEGIN dup used u + < WHILE 2 * REPEAT {: nc:n :}
   nc c > IF q f c nc ROOM-GROW nc EXIT THEN
   q c ;

\ Grows the capture, keeping its bytes, until n more fit.
: HELD-ROOM ( n -- ) {: u:n :}
   HELD-P @ HELD-BASE HELD-CAP @ HELD-U @ u FIT  HELD-CAP !  HELD-P ! ;

: SAVED-ROOM ( n -- )
   {: u:n :}
   SAVED-P @ SAVED-BASE SAVED-CAP @ 0 u FIT  SAVED-CAP !  SAVED-P ! ;

\ Unmaps the pending room, if one is mapped.
: PENDING-UNMAP ( -- )
   PENDING-CAP @ {: c:n :}
   c 0 > IF PENDING-P @ c ARENA-UNMAP THEN ;

\ Doubles the pending room until n fit, keeping none of its bytes; false when the
\ system gives none. Only a build pends, in hb, which maps: no room is the block's.
: PENDING-ROOM ( n -- bool ) {: u:n :}
   PENDING-CAP @ {: c:n :}
   c u >= IF 0 0= EXIT THEN
   c 0= IF TEXT-FIRST ELSE c THEN
   BEGIN dup u < WHILE 2 * REPEAT {: nc:n :}
   nc map-anon 0 <> IF drop 0 0= 0= EXIT THEN {: q:^ :}
   PENDING-UNMAP
   q PENDING-P !  nc PENDING-CAP !  0 0= ;


public
: EMIT-RAW ( n -- )
   >U8 {: c:u8 :}
   DEST @ 0= 0= IF
     TEXT-LEN @ TEXT-CAP @ 2 - > IF TEXT-GROW THEN
     c TEXT TEXT-LEN @ + c!  TEXT-LEN @ 1 + TEXT-LEN !
   ELSE c BYTE-BUF c! BYTE-BUF 1 >str type THEN ;
private


: HEX-CHAR ( n -- u8 ) {: d:n :} d 10 < IF d 48 + ELSE d 55 + THEN >U8 ;

\ ESCAPES: for each byte up to `\`, its escape's length, then the escape.
\ RFC 8259 section 7: \n \r \t \" \\ by letter, else \u00XX, uppercase hex.
92 constant LAST-ESCAPED
8 constant ESC-WIDTH
: ZEROS, ( n -- ) 0 ?do 0 c, loop ;
: PAIR, ( u8 -- ) 2 c, 92 c, c, 5 ZEROS, ;
: ESCAPE, ( n -- ) {: c:n :}
   c case
      10 of 110 PAIR, endof
      13 of 114 PAIR, endof
      9 of 116 PAIR, endof
      34 of 34 PAIR, endof
      92 of 92 PAIR, endof
      c 32 < IF
         6 c, 92 c, 117 c, 48 c, 48 c,
         c 4 rshift HEX-CHAR c,  c 15 and HEX-CHAR c,  0 c,
      ELSE ESC-WIDTH ZEROS, THEN
   endcase ;
: ESCAPES, ( -- ) LAST-ESCAPED 1 + 0 ?do i ESCAPE, loop ;
create ESCAPES  ESCAPES,

public
\ The bytes that stand for byte c inside a record's JSON string, empty for a
\ byte that stands for itself.
: JSON-ESCAPE$ ( u8 -- str ) {: c:u8 :}
   c LAST-ESCAPED > IF ESCAPES 0 >str EXIT THEN
   ESCAPES c ESC-WIDTH * + {: e:^u8 :}
   e 1 +  e c@ >str ;
private

: RAW-STR ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ EMIT-RAW loop ;
: JSON-CHAR ( u8 -- ) {: c:u8 :}
   c JSON-ESCAPE$ {: e:str :}
   e STR:LEN 0= IF c EMIT-RAW ELSE e RAW-STR THEN ;

\ The UTF-8 machine of a JSON string. READY: a byte below $80 is
\ written, a lead byte is held and enters NEED, any other byte
\ writes U+FFFD. NEED wants UTF-NEED more bytes, the next in
\ UTF-LO..UTF-HI (Unicode Table 3-7): one inside is held, and the
\ last writes the UTF-N held bytes and returns to READY; one
\ outside writes one U+FFFD for them and is taken again in READY,
\ as is the string's end. Each maximal ill-formed subpart becomes
\ one U+FFFD (Unicode section 3.9), so the string is UTF-8.
: UTF-NEED ( -- ^n ) UTF-NEED-OFF CELL-AT ;       \ 0 in READY
: UTF-LO ( -- ^n ) UTF-LO-OFF CELL-AT ;
: UTF-HI ( -- ^n ) UTF-HI-OFF CELL-AT ;
: UTF-N ( -- ^n ) UTF-N-OFF CELL-AT ;
: UTF-BUF ( -- ^u8 ) BLOCK UTF-BUF-OFF + ;

\ The bytes after lead byte c and the bounds of the first; 0 bytes
\ for a byte that starts no sequence.
: UTF-LEAD ( u8 -- n n n ) {: c:u8 :}
   c $C2 < IF 0 0 0 EXIT THEN
   c $E0 < IF 1 $80 $BF EXIT THEN
   c $E0 = IF 2 $A0 $BF EXIT THEN
   c $ED = IF 2 $80 $9F EXIT THEN
   c $F0 < IF 2 $80 $BF EXIT THEN
   c $F0 = IF 3 $90 $BF EXIT THEN
   c $F4 < IF 3 $80 $BF EXIT THEN
   c $F4 = IF 3 $80 $8F EXIT THEN
   0 0 0 ;
\ Holds byte c, after which n more are wanted, the next in lo..hi.
: UTF-HOLD ( u8 n n n -- ) {: c:u8 n:n lo:n hi:n :}
   c UTF-BUF UTF-N @ + c!  UTF-N @ 1 + UTF-N !
   n UTF-NEED !  lo UTF-LO !  hi UTF-HI ! ;
: UTF-READY ( -- )   0 UTF-NEED !  0 UTF-N ! ;
: UTF-BAD ( -- )
   $EF EMIT-RAW  $BF EMIT-RAW  $BD EMIT-RAW  UTF-READY ;
: UTF-WHOLE ( -- )
   UTF-N @ 0 ?do UTF-BUF i + c@ EMIT-RAW loop  UTF-READY ;
: UTF-START ( u8 -- ) {: c:u8 :}
   c $80 < IF c JSON-CHAR EXIT THEN
   c UTF-LEAD {: n:n lo:n hi:n :}
   n 0= IF UTF-BAD EXIT THEN
   c n lo hi UTF-HOLD ;
: UTF-NEXT ( u8 -- ) {: c:u8 :}
   c UTF-LO @ <  c UTF-HI @ >  or IF
      UTF-BAD  c UTF-START  EXIT
   THEN
   c UTF-NEED @ 1 - $80 $BF UTF-HOLD
   UTF-NEED @ 0= IF UTF-WHOLE THEN ;
: JSON-BYTE ( u8 -- ) {: c:u8 :}
   UTF-NEED @ 0= IF c UTF-START ELSE c UTF-NEXT THEN ;
\ The machine's state in one cell, a byte each: UTF-N, UTF-NEED, UTF-HI, UTF-LO
\ and the held bytes, the first lowest.
: UTF-MARK ( -- n )
   UTF-N @ 8 lshift  UTF-NEED @ or  8 lshift  UTF-HI @ or  8 lshift  UTF-LO @ or
   3 0 ?do  8 lshift  UTF-BUF 2 i - + c@ or  loop ;
: UTF-BACK ( n -- ) {: m:n :}
   3 0 ?do  m i 8 * rshift >U8  UTF-BUF i + c!  loop
   m 24 rshift $FF and UTF-LO !   m 32 rshift $FF and UTF-HI !
   m 40 rshift $FF and UTF-NEED !   m 48 rshift $FF and UTF-N ! ;

public
\ The record's text so far, its open part and the UTF-8 machine's state, which
\ TEXT-BACK puts back.
: TEXT-MARK ( -- n n n ) TEXT-LEN @ PART @ UTF-MARK ;
: TEXT-BACK ( n n n -- ) UTF-BACK  PART !  TEXT-LEN ! ;
\ Between JSON-OPEN and JSON-CLOSE every byte is escaped, as a
\ package may be named `\`, and the bytes are made UTF-8.
: EMIT1 {: c :}
   PART @ DROP-PART = IF EXIT THEN
   PART @ GAP-PART = IF  LABEL-PART PART !  32 EMIT-RAW  THEN
   IN-JSON @ 0= 0= IF c JSON-BYTE ELSE c EMIT-RAW THEN ;
: JSON-OPEN ( -- )   34 EMIT-RAW  -1 IN-JSON ! ;
: JSON-CLOSE ( -- )
   UTF-NEED @ 0= 0= IF UTF-BAD THEN
   0 IN-JSON !  34 EMIT-RAW ;

private
: FD ( -- n )
   OUT-CELL @ 0 <> IF OUT-CELL @ 1 - ELSE BUF-FD @ 2 xor THEN ;
\ FIT for a room of a check's own, mapped from the start.
: MAPPED-FIT ( ^u8 n n n -- ^u8 n ) {: p:^ cap:n used:n u:n :}
   TEXT-BASE {: f:^ :}
   cap 0= IF f f 0 TEXT-FIRST ROOM-GROW TEXT-FIRST ELSE p cap THEN
   {: q:^ c:n :}
   q f c used u FIT ;
: WAIT-APPEND ( str -- ) {: s:str :}
   WAIT-P @ WAIT-CAP @ WAIT-U @ s STR:LEN MAPPED-FIT  WAIT-CAP !  WAIT-P !
   s STR:DATA WAIT-P @ WAIT-U @ + s STR:LEN >span ARENA-COPY
   WAIT-U @ s STR:LEN + WAIT-U ! ;
\ Sends what waits and holds none.
: WAIT-SEND ( -- )
   WAIT-U @ 0= IF EXIT THEN
   FD WAIT-P @ WAIT-U @ >str write drop  0 WAIT-U ! ;
\ Sends a record no capture takes, or a capture's text. In a check prose is no
\ line, and an error may have to wait: in a JSON record byte 13 starts the
\ severity's value, `e` for an error.
: SEND ( str bool -- ) {: s:str json:bool :}
   OUT-CELL @ 0= IF FD s write drop EXIT THEN
   json 0= IF 2 s write drop EXIT THEN
   LOUD @ 1 >  s STR:DATA 13 + c@ 101 =  and IF s WAIT-APPEND EXIT THEN
   FD s write drop ;
\ Sends each line of a check's JSON by itself, as an error among them may wait.
: SEND-LINES ( str -- ) {: s:str :}
   0 s STR:LEN 0 ?do
      s STR:DATA i + c@ 10 = IF
         {: at:n :}  s STR:DATA at +  i 1 + at -  >str 0 0= SEND  i 1 +
      THEN
   loop drop ;
: FORM-AT ( n -- ^n ) cells FORMS-P @ + cell-view ;
\ Notes where the record a check's capture is about to take starts a stretch.
: FORM-NOTE ( bool -- ) {: json:bool :}
   FORMS-N @ {: n:n :}
   json IF n 1 and 0= ELSE n 1 and 0 <> THEN IF EXIT THEN
   FORMS-P @ FORMS-CAP @ n cells CELL MAPPED-FIT  FORMS-CAP !  FORMS-P !
   HELD-U @ n FORM-AT !  n 1 + FORMS-N ! ;
\ Sends a check's capture, each stretch of one form as that form goes.
: SEND-FORMS ( -- )
   0 FORMS-N @ 1 + 0 ?do
      {: at:n :}
      i FORMS-N @ < IF i FORM-AT @ ELSE HELD-U @ THEN {: end:n :}
      HELD-P @ at +  end at -  >str
      i 1 and 0= IF SEND-LINES ELSE 0 0= 0= SEND THEN
      end
   loop drop ;
public

: CAPTURE ( -- )
   0 HELD-U !  0 HELD-N !  0 FORMS-N !
   -1 BUF-ON ! ;

\ Records go to the file descriptor again; BUFFER$ still answers the capture.
: BUFFER-OFF ( -- )
   0 BUF-ON ! ;

\ Ends the capture and sends what it holds: a run that a throw or a fatal
\ rejection ends sends every record it made.
: RELEASE ( -- )
   BUF-ON @ 0= IF EXIT THEN
   0 BUF-ON !
   OUT-CELL @ 0= IF HELD-P @ HELD-U @ >str 0 0= SEND ELSE SEND-FORMS THEN
   HELD-N @ SENT-CELL atomic-add drop
   0 HELD-U !  0 HELD-N !  0 FORMS-N ! ;

: FD! ( n -- ) 2 xor BUF-FD ! ;

: BUFFER$ ( -- str )
   HELD-P @ HELD-U @ >str ;
private

\ Sends the ended record s, JSON or prose, or adds it to the capture.
: BUF-APPEND ( str bool -- ) {: s:str json:bool :}
   BUF-ON @ 0= IF s json SEND EXIT THEN
   OUT-CELL @ 0 <> IF json FORM-NOTE THEN
   s STR:LEN HELD-ROOM
   s STR:DATA HELD-P @ HELD-U @ + s STR:LEN >span ARENA-COPY
   HELD-U @ s STR:LEN + HELD-U ! ;

: FLUSH ( -- )
   TEXT TEXT-LEN @ >str
   0 DEST !  0 TEXT-LEN !
   JSON? BUF-APPEND ;

\ Counts an error record, JSON or prose, BUF-APPEND takes: sent now, or by RELEASE
\ of the capture.
: COUNT-SENT ( bool -- )
   0= IF -1 HELD-PROSE ! THEN
   BUF-ON @ 0= IF  1 SENT-CELL atomic-add drop  EXIT  THEN
   HELD-N @ 1 + HELD-N ! ;

public
: EMIT-STR ( str -- ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE dup s STR:DATA + c@ EMIT1 1 + REPEAT drop ;

\ n, read as unsigned, in decimal; the text holds until the next DIGITS or EMIT-U.
: DIGITS ( n -- str )
   NUM-V !  20 NUM-N !
   NUM-V @ 0 < IF
      NUM-V @ 1 rshift 5 /
      NUM-V @ over 10 * - 48 + >U8  NUM-BUF 19 + c!
      19 NUM-N !  NUM-V !
   THEN
   BEGIN
      NUM-N @ 1 - NUM-N !
      NUM-V @ 10 mod 48 + >U8  NUM-BUF NUM-N @ + c!
      NUM-V @ 10 / NUM-V !
   NUM-V @ 0= UNTIL
   NUM-BUF NUM-N @ +  20 NUM-N @ - >str ;

: EMIT-U ( n -- ) DIGITS EMIT-STR ;

\ A signed number in decimal, as EMIT-U prints one from 0 up.
: EMIT-N ( n -- ) {: v:n :}
   v 0 >= IF v EMIT-U EXIT THEN
   45 EMIT1
   v negate EMIT-U ;
private
: JSON-STRING ( str -- )
   JSON-OPEN EMIT-STR JSON-CLOSE ;
: JSON-KEY ( str -- ) {: s:str :}
   s JSON-STRING  58 EMIT1 ;

\ Where a top step's token sits: the active file's path, which an inner
\ `evaluate` never changes. FILE-PATH is private so no program writes it.
: FILE-PATH ( -- ^nullable<u8> ) SRCLOC:PATH-CELL OPTION-AT ;
\ The n bytes at a, empty for none.
: SPAN$ ( nullable<u8> n -- str )
   swap MATCH nullable
      none OF drop s" " ENDOF
      some OF swap >str ENDOF
   ;MATCH ;
public

\ The active file's path; empty when no file is being read.
: PATH$ ( -- str )
   FILE-PATH @ data-base SRCLOC:PATHLEN-CELL + @ SPAN$ ;

\ The file a rejection names when no file holds its source.
: NO-FILE$ ( -- str ) s" <input>" ;

private
: FILE-BUF ( -- ^u8 ) BLOCK FILE-BUF-OFF + ;
: FILE-U ( -- ^n ) FILE-U-OFF CELL-AT ;   \ 0 when no file is named
public
\ The file FILE! named, NO-FILE$ when none is.
: FILE$ ( -- str )
   FILE-U @ 0= IF NO-FILE$ EXIT THEN
   FILE-BUF FILE-U @ >str ;
private
\ LABEL-BUF holds the path of the file LABEL! ran in, empty for none, and
\ LABEL-NAME-BUF the label a top-level step in that file is placed at.
: LABELED ( -- ^n ) LABELED-OFF CELL-AT ;
\ Whether a tool named a file by FILE!.
: NAMED ( -- ^n ) NAMED-OFF CELL-AT ;
: LABEL-BUF ( -- ^u8 ) BLOCK LABEL-BUF-OFF + ;
: LABEL-U ( -- ^n ) LABEL-U-OFF CELL-AT ;
: LABEL-NAME-BUF ( -- ^u8 ) BLOCK LABEL-NAME-BUF-OFF + ;
: LABEL-NAME-U ( -- ^n ) LABEL-NAME-U-OFF CELL-AT ;
: LABEL-NAME$ ( -- str ) LABEL-NAME-BUF LABEL-NAME-U @ >str ;
: COPY ( ^u8 ^u8 n -- ) {: a:^ d:^ u:n :}
   0 BEGIN dup u < WHILE
      dup a + c@
      over d + c!
      1 +
   REPEAT drop ;
: LABELS? ( str -- bool ) {: s:str :}
   LABELED @ 0= IF 0 0= 0= EXIT THEN
   s LABEL-BUF LABEL-U @ >str STR:= ;
\ Line, column and byte of p in a buffer whose first byte is at line bl, column
\ bc, byte bb; LF ends a line, a column counts bytes; tasks may call it.
public
: POSITION ( ^u8 ^u8 n n n -- n n n )
   {: base:^ p:^ bl:n bc:n bb:n :}
   p base - {: off:n :}
   1 1 0                                    \ line, column, index
   BEGIN dup off < WHILE
      base over + c@ 10 = IF
         rot 1 + rot drop 1 rot
      ELSE
         swap 1 + swap
      THEN
      1 +
   REPEAT drop {: line:n column:n :}
   bl line + 1 -
   line 1 = IF bc column + 1 - ELSE column THEN
   bb off + ;

private
: SOURCE-A ( -- ^^u8 ) SOURCE-A-OFF PTR-AT ;
: SOURCE-U ( -- ^n ) SOURCE-U-OFF CELL-AT ;
: SOURCE-LINE ( -- ^n ) SOURCE-LINE-OFF CELL-AT ;
: SOURCE-COLUMN ( -- ^n ) SOURCE-COLUMN-OFF CELL-AT ;
: SOURCE-BYTE ( -- ^n ) SOURCE-BYTE-OFF CELL-AT ;
: MAP-A ( -- ^^u8 ) MAP-A-OFF PTR-AT ;
: MAP-U ( -- ^n ) MAP-U-OFF CELL-AT ;
: RUN-A ( -- ^^n ) BLOCK RUN-A-OFF + 0 ptr-field ;
: RUN-N ( -- ^n ) RUN-N-OFF CELL-AT ;
\ The runs' source offset of the armed source's first byte, subtracted from
\ each run's: the engine's runs count from the input buffer's start.
: RUN-BIAS ( -- ^n ) RUN-BIAS-OFF CELL-AT ;
\ The run RUN-AT last answered, in whichever runs it was given: it walks on
\ from it only when it starts at or before the offset asked.
: RUN-HINT ( -- ^n ) RUN-HINT-OFF CELL-AT ;
: CLOSER-A ( -- ^^u8 ) CLOSER-A-OFF PTR-AT ;
: CLOSER-U ( -- ^n ) CLOSER-U-OFF CELL-AT ;
: CLOSER-BASE ( -- ^nullable<u8> ) BLOCK CLOSER-BASE-OFF + >OPTION-CELL ;
: SOURCE-TEXT! ( str -- ) str> SOURCE-U !  SOURCE-A ! ;
: MAP-TEXT! ( str -- ) str> MAP-U !  MAP-A ! ;
: CLOSER-TEXT! ( str -- ) str> CLOSER-U !  CLOSER-A ! ;
public
: CLOSER-OFF ( -- )
   s" " CLOSER-TEXT!  NULLABLE:NONE CLOSER-BASE ! ;
private
\ RUN-A is read only below RUN-N.
: MAP-OFF ( -- )
   s" " MAP-TEXT!  0 RUN-N !  0 RUN-BIAS !
   CLOSER-OFF ;
public
: SOURCE-OFF ( -- )
   s" " SOURCE-TEXT!
   MAP-OFF ;
\ Arms the text s, which lies byte bytes into a buffer whose first byte is at
\ line, column: a record counts its line and column from that byte.
: SOURCE! ( str n n n -- )
   {: s:str line:n col:n byte:n :}
   s SOURCE-TEXT!
   line SOURCE-LINE !  col SOURCE-COLUMN !  byte SOURCE-BYTE !
   MAP-OFF ;
: MAP! ( str ^n n -- )
   {: s:str runs:^ count:n :}
   s MAP-TEXT!  runs RUN-A !  count RUN-N !  0 RUN-BIAS !
   CLOSER-OFF ;
\ Set after MAP!, which clears it.
: MAP-BIAS! ( n -- )
   RUN-BIAS ! ;
\ The token a u that closes the text whose first byte is base, which the text
\ does not hold: a structure still open there is rejected at it, as the load
\ rejects it.
: CLOSER! ( str ^u8 -- )
   {: s:str base:^ :}
   s CLOSER-TEXT!  base NULLABLE:SOME CLOSER-BASE ! ;
: SOURCE$ ( -- str ) SOURCE-A @ SOURCE-U @ >str ;
\ Whether a closer was given for the text whose first byte is base.
: CLOSES? ( ^u8 -- bool ) {: p:^ :}
   CLOSER-BASE @ MATCH nullable
      none OF 0 0= 0= ENDOF
      some OF p swap - 0=  CLOSER-U @ 0 > and ENDOF
   ;MATCH ;
: CLOSER$ ( -- str ) CLOSER-A @ CLOSER-U @ >str ;
private
: RUN@ ( n -- n )
   RUN-A @ {: i:n runs:^ :}
   i cells runs + @ ;
\ The text offset run i starts at.
: RUN-START ( ^n n -- n ) 2 * cells + @ ;
\ The runs RUN-AT steps over one at a time before it searches the rest.
8 constant RUN-STEPS
\ The first cell of the last of count two-cell runs at or before text offset x,
\ run 0 when none is. The runs ascend by text offset. A body's tokens are
\ asked about in order, a few runs apart, so the walk starts after the run last
\ answered when that run starts at or before x, else after run 0.
: RUN-AT ( ^n n n -- n )
   {: runs:^ count:n x:n :}
   RUN-HINT @ {: h:n :}
   h count <  IF h 0= IF 0 0= ELSE runs h RUN-START x <= THEN ELSE 0 0= 0= THEN
   IF h 1 + ELSE 1 THEN {: lo:n :}
   lo RUN-STEPS + count min {: stop:n :}
   lo BEGIN dup stop < IF runs over RUN-START x <= ELSE 0 0= 0= THEN WHILE 1 + REPEAT
   {: p:n :}
   p stop =  p count < and IF
      p count [: 2 * cells runs + @ x <= ;] KERNEL-SEARCH:PARTITION-POINT
   ELSE p THEN
   1 - dup RUN-HINT ! 2 * ;
: RUN-IDX ( n -- n )
   {: x:n :}
   RUN-A @ RUN-N @ x RUN-AT ;
\ The length of the token at s: its bytes up to a blank or e.
: TOKEN-LEN ( ^u8 ^u8 -- n ) {: s:^ e:^ :}
   s BEGIN dup e < IF dup c@ 32 > ELSE 0 0= 0= THEN WHILE 1 + REPEAT  s - ;
\ The source of the run text offset x lies in (layout.f BODY-SOURCE).
: MAP-RUN ( n -- n )
   RUN-IDX 1 + RUN@ ;
\ Whether a run of that source copies no text: it has none, or a definer built
\ it.
: UNSPELLED? ( n -- bool )
   {: src:n :}
   src BODY-SOURCE:NONE =  src BODY-SOURCE:BUILT? or ;
\ Whether text offset x lies in such a run.
: MAP-NONE? ( n -- bool )
   MAP-RUN UNSPELLED? ;
\ The token in the armed source that built the run text offset x lies in;
\ empty when no definer built the run.
: MAP-BUILDER ( n -- str )
   MAP-RUN {: src:n :}
   src BODY-SOURCE:BUILT? 0= IF s" " EXIT THEN
   SOURCE-A @ src BODY-SOURCE:BUILT + RUN-BIAS @ - {: s:^ :}
   s  s SOURCE-A @ SOURCE-U @ + TOKEN-LEN >str ;
\ The separator after a run maps to the byte after the run, where its last
\ token ends.
: MAP>SOURCE ( n -- n )
   {: x:n :}
   x RUN-IDX {: idx:n :}
   idx 1 + RUN@  x +  idx RUN@ -  RUN-BIAS @ - ;
: IN-SPAN? ( n n -- bool )  \ an end pointer sits at len
   {: off:n len:n :}
   off 0 >=  off len <= and ;
: SOURCE-POSITION ( n -- n n n )
   {: off:n :}
   SOURCE-A @ SOURCE-BYTE @ -  SOURCE-A @ off +
   SOURCE-LINE @ SOURCE-COLUMN @ 0  POSITION ;
public
: >SOURCE ( ^u8 -- n bool )
   {: p:^ :}
   SOURCE-U @ 0 = IF 0 0 0= 0= EXIT THEN
   RUN-N @ 0 >  p MAP-A @ -  MAP-U @ IN-SPAN?  and IF
      p MAP-A @ - MAP-NONE? IF 0 0 0= 0= EXIT THEN
      p MAP-A @ - MAP>SOURCE 0 0= EXIT
   THEN
   p SOURCE-A @ -  SOURCE-U @ IN-SPAN? IF
      p SOURCE-A @ - 0 0= EXIT
   THEN
   0 0 0= 0= ;
\ 0 0 0 false when there is no map for p.
: LOCATE ( ^u8 -- n n n bool )
   >SOURCE 0= IF drop 0 0 0 0 0= 0= EXIT THEN
   SOURCE-POSITION 0 0= ;

private
\ The name a record gives the file at path pa pu: its label, else its path.
: FILE-NAME$ ( str -- str ) {: ps:str :}
   ps LABELS? IF LABEL-NAME$ EXIT THEN
   ps ;
\ The file a top-level step names; empty when no file or label names it.
: LOAD-FILE$ ( -- str )   PATH$ FILE-NAME$ ;

: KEY-AT ( -- ^n ) KEY-AT-OFF CELL-AT ;            \ TEXT offset of the newest note's key
\ The JSON notes object's state. NO-NOTES: none is open. SINGLE-NOTE: open,
\ the newest key's value a string. ARRAY-NOTE: open, the newest key's value an
\ array still open, its label repeated. Each label is one key: its value is a
\ string when it appears once, an array of strings when it repeats.
0 constant NO-NOTES
1 constant SINGLE-NOTE
2 constant ARRAY-NOTE
: NOTES ( -- ^n ) NOTES-OFF CELL-AT ;
: GUTTER ( -- ^n ) GUTTER-OFF CELL-AT ;            \ digits of AT's line, 1 unplaced
: OWNED ( -- ^nullable<u8> ) SRCLOC:OWNED-CELL OPTION-AT ;
SRCLOC:INB-CELL RESERVED-PTR-U8-CELL INPUT-START
EXPORT SRCLOC:INPUT-END
: BODY-BASE ( -- ^nullable<u8> ) BODY-TEXT:BASE-CELL OPTION-AT ;
PENDTKA-CELL RESERVED-PTR-U8-CELL PEND-NAME
\ The file whose exit actions run, empty while none do: LINKER names it around
\ them, lending its own path's bytes.
: EXIT-FILE-A ( -- ^^u8 ) EXIT-FILE-A-OFF PTR-AT ;
: EXIT-FILE-U ( -- ^n ) EXIT-FILE-U-OFF CELL-AT ;
: EXIT-FILE! ( str -- ) {: s:str :}
   s STR:DATA EXIT-FILE-A !  s STR:LEN EXIT-FILE-U ! ;
\ AT's place: whether a buffer holds the token, its file, line, column and
\ byte, the byte after it, and the source line with the bytes before the token.
1 constant FILE-PLACED   \ PLACED for a file and no line; -1 is a line, 0 none
: PLACED ( -- ^n ) PLACED-OFF CELL-AT ;
: PLACE-FILE-A ( -- ^^u8 ) PLACE-FILE-A-OFF PTR-AT ;
: PLACE-FILE-U ( -- ^n ) PLACE-FILE-U-OFF CELL-AT ;
: AT-LINE ( -- ^n ) AT-LINE-OFF CELL-AT ;
: AT-COLUMN ( -- ^n ) AT-COLUMN-OFF CELL-AT ;
: AT-BYTE ( -- ^n ) AT-BYTE-OFF CELL-AT ;
: AT-END ( -- ^n ) AT-END-OFF CELL-AT ;
: LINE-A ( -- ^^u8 ) LINE-A-OFF PTR-AT ;
: LINE-U ( -- ^n ) LINE-U-OFF CELL-AT ;
: LEAD-U ( -- ^n ) LEAD-U-OFF CELL-AT ;
\ The newest record's place as AT copies it: its file's path, PATH-CAP bytes at
\ most, and its first byte plus one, 0 for none.
: LAST-BUF ( -- ^u8 ) BLOCK LAST-BUF-OFF + ;
: LAST-U ( -- ^n ) LAST-U-OFF CELL-AT ;
: LAST-AT ( -- ^n ) LAST-AT-OFF CELL-AT ;
\ The newest record's code, its opener's bytes.
: CODE-A ( -- ^^u8 ) CODE-A-OFF PTR-AT ;
: CODE-U ( -- ^n ) CODE-U-OFF CELL-AT ;
\ A token in an evaluated text is placed where the evaluation ran, followed by
\ the line EVALUATED-A EVALUATED-U, the token EVAL-LEAD-U bytes in.
: EVALUATED ( -- ^n ) EVALUATED-OFF CELL-AT ;
: EVALUATED-A ( -- ^^u8 ) EVALUATED-A-OFF PTR-AT ;
: EVALUATED-U ( -- ^n ) EVALUATED-U-OFF CELL-AT ;
: EVAL-TOKEN-A ( -- ^^u8 ) EVAL-TOKEN-A-OFF PTR-AT ;
: EVAL-TOKEN-U ( -- ^n ) EVAL-TOKEN-U-OFF CELL-AT ;
: EVAL-LEAD-U ( -- ^n ) EVAL-LEAD-U-OFF CELL-AT ;
: EVAL-TOP ( -- ^nullable<u8> ) EVAL-TOP-CELL OPTION-AT ;
\ A token no source holds is placed at the token READER-A READER-U the reader
\ walking the subject is on, an empty one for none, else at RUNNING, the token
\ the engine read last; the label is followed by a `word` note naming the token
\ WORD-A WORD-U; WORD-U is 0 for no note.
: READER-A ( -- ^^u8 ) READER-A-OFF PTR-AT ;
: READER-U ( -- ^n ) READER-U-OFF CELL-AT ;
TKA-CELL RESERVED-PTR-U8-CELL RUNNING
: WORD-A ( -- ^^u8 ) WORD-A-OFF PTR-AT ;
: WORD-U ( -- ^n ) WORD-U-OFF CELL-AT ;
\ Bytes of a prose line or quoted text shown: rustc's width when its output is
\ not a terminal. A longer one shows a window, `...` in place of each cut end.
140 constant WIDTH
40 constant ROOM                        \ bytes shown before a windowed token

\ Whether byte c continues a UTF-8 character, taking no column of its own.
: CONT? ( n -- bool )  192 and 128 = ;
\ The offset at or before n of the bytes at a where a UTF-8 character starts.
: CHAR-START ( str -- n ) {: s:str :}
   s STR:LEN BEGIN dup 0 > WHILE
      dup s STR:DATA + c@ CONT? 0= IF EXIT THEN
      1 -
   REPEAT ;
\ The offset of the first byte c in the u bytes at a, else u.
: BYTE-AT ( str n -- n ) {: s:str c:n :}
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ c = IF EXIT THEN
      1 +
   REPEAT ;
: ESC-BYTE ( u8 -- ) {: c:u8 :}
   c 92 = IF 92 EMIT1 92 EMIT1 EXIT THEN
   c 10 = IF 92 EMIT1 110 EMIT1 EXIT THEN
   c 13 = IF 92 EMIT1 114 EMIT1 EXIT THEN
   c 9 = IF 92 EMIT1 116 EMIT1 EXIT THEN
   c 32 <  c 127 =  or IF
      92 EMIT1 120 EMIT1  c 4 rshift HEX-CHAR EMIT1  c 15 and HEX-CHAR EMIT1 EXIT
   THEN
   c EMIT1 ;
public
\ Emits the program text a u a note quotes. In prose it shows one line of at
\ most WIDTH bytes: past its first line or its first WIDTH - 3 bytes, the rest
\ becomes `...`. Other text a note holds, a path or a type, shows in full.
: EMIT-CUT ( str -- ) {: s:str :}
   JSON? IF s EMIT-STR EXIT THEN
   s 10 BYTE-AT {: f:n :}
   f s STR:LEN =  s STR:LEN WIDTH <= and IF s EMIT-STR EXIT THEN
   s STR:DATA  s STR:DATA f WIDTH 3 - min >str CHAR-START  >str EMIT-STR
   s" ..." EMIT-STR ;
\ Text a record quotes from outside the source, such as a path, shows on one line.
: EMIT-ESC ( str -- ) {: s:str :}
   JSON? IF s EMIT-STR EXIT THEN
   0 BEGIN dup s STR:LEN < WHILE dup s STR:DATA + c@ ESC-BYTE 1 + REPEAT drop ;
private
: END-TEXT ( -- )
   PART @ GAP-PART = IF LABEL-PART PART ! THEN
   PART @ DROP-PART = IF LABEL-PART PART ! EXIT THEN
   JSON? IF JSON-CLOSE EXIT THEN
   10 EMIT1 ;
: BLANKS ( n -- ) {: k:n :}
   0 BEGIN dup k < WHILE 32 EMIT1 1 + REPEAT drop ;
: DIGIT-COUNT ( n -- n ) {: v:n :}
   1 v BEGIN dup 9 > WHILE 10 / swap 1 + swap REPEAT drop ;
: FIELD ( str -- )   44 EMIT1 JSON-KEY ;
: MARGIN ( -- )   GUTTER @ 1 + BLANKS ;

: PLACE-FILE! ( str -- ) {: s:str :}
   s STR:DATA PLACE-FILE-A !  s STR:LEN PLACE-FILE-U ! ;
: PLACE-FILE$ ( -- str )   PLACE-FILE-A @ PLACE-FILE-U @ >str ;
: ROOT-A ( -- ^^u8 ) ROOT-A-OFF PTR-AT ;
: ROOT-U ( -- ^n ) ROOT-U-OFF CELL-AT ;
: ROOT-OWN ( -- ^bool ) ROOT-OWN-OFF CELL-AT >FLAG ;
public
\ The bytes the loader owns for the active file.
: OWNED$ ( -- str )   OWNED @ data-base SRCLOC:OWNEDLEN-CELL + @ SPAN$ ;
\ The root stream's text, set while the loader runs it; empty outside it. own:
\ the program wrote it, as on stdin, not the command line.
: ROOT-TEXT! ( str bool -- ) {: s:str own:bool :}
   s STR:DATA ROOT-A !  s STR:LEN ROOT-U !  own ROOT-OWN ! ;
: ROOT-TEXT$ ( -- str )   ROOT-A @ ROOT-U @ >str ;
: ROOT-OWN? ( -- bool )   ROOT-OWN @ ;
\ The buffer the engine reads.
: INPUT$ ( -- str )
   INPUT-START @ {: b:^ :}
   b  INPUT-END @ b - >str ;
private
\ REPL lines, never moved, so a token kept past its line names its bytes; a
\ block cell holds the newest chunk, none before the first, so no task reads
\ one the REPL unmaps.
: LINES-NEWEST ( -- ^nullable<u8> ) BLOCK LINES-OFF + >OPTION-CELL ;
\ A chunk's older chunk, none for the first, size and free end; then each line,
\ its length first.
3 cells constant LINES-HEAD

: CHUNK-OLDER ( ^u8 -- nullable<u8> ) >OPTION-CELL @ ;
: CHUNK-SIZE ( ^u8 -- n ) CELL + cell-view @ ;
: CHUNK-USED ( ^u8 -- n ) 2 cells + cell-view @ ;

: RECORD$ ( n ^u8 -- str ) {: o:n c:^ :}
   c o + CELL +  c o + cell-view @ >str ;

: RECORD-HAS? ( n ^u8 ^u8 -- bool ) {: o:n p:^ c:^ :}
   p c o + CELL + - {: d:n :}
   d 0 >=  d c o + cell-view @ <= and ;

\ The line of chunk c holding p, else a zero-length string.
: CHUNK-LINE ( ^u8 ^u8 -- str ) {: p:^ c:^ :}
   LINES-HEAD
   BEGIN dup c CHUNK-USED < WHILE
      dup p c RECORD-HAS? IF c RECORD$ EXIT THEN
      c over + cell-view @ CELL + +
   REPEAT
   drop s" " ;

\ The kept line holding p, looked for from chunk c on; else a zero-length string.
: CHAIN-LINE ( ^u8 nullable<u8> -- str ) {: p:^ c :}
   c MATCH nullable
      none OF s" " ENDOF
      some OF {: k:^ :}
         p k CHUNK-LINE {: s:str :}
         s STR:LEN 0 <> IF s ELSE p k CHUNK-OLDER RECURSE THEN ENDOF
   ;MATCH ;

public
: KEPT-LINE ( ^u8 -- str )
   LINES-NEWEST @ CHAIN-LINE ;
private
\ Whether buffer b holds the token t whole; an empty t at its end is held. An
\ empty b, as on a task, which reads no source, holds nothing, an empty t included.
: HOLDS? ( str str -- bool ) {: b:str t:str :}
   b STR:LEN 0= IF 0 0= 0= EXIT THEN
   t STR:DATA b STR:DATA - {: at:n :}
   at 0 >=  at t STR:LEN + b STR:LEN <= and ;
\ The kept line holding the token t tu whole, else a zero-length string.
: KEPT-HOLDING ( str -- str ) {: t:str :}
   t STR:DATA KEPT-LINE {: l:str :}
   l STR:LEN 0 >  l t HOLDS?  and IF l EXIT THEN
   s" " ;
public
\ Whether the engine reads file text: an `evaluate` of a slice of the open file
\ does, of any other string does not.
: FILE-BUFFER? ( -- bool )
   OWNED$ INPUT$ HOLDS? ;
private
\ Whether the armed source holds the n bytes at p: its map's text, outside a
\ run it does not copy, else its own bytes.
: ARMED? ( str -- bool ) {: s:str :}
   SOURCE-U @ 0 = IF 0 0= 0= EXIT THEN
   RUN-N @ 0 >  MAP-A @ MAP-U @ >str s HOLDS?  and IF s STR:DATA MAP-A @ - MAP-NONE? 0= EXIT THEN
   SOURCE$ s HOLDS? ;
\ The line of b's bu bytes that holds t: from the byte after the last LF before
\ t up to the next LF, or the buffer's edge.
: LINE! ( str ^u8 -- ) {: b:str t:^ :}
   t b STR:DATA - {: at:n :}
   at BEGIN dup 0 > IF dup 1 - b STR:DATA + c@ 10 <> ELSE 0 0= 0= THEN WHILE 1 - REPEAT
   {: s:n :}
   at BEGIN dup b STR:LEN < IF dup b STR:DATA + c@ 10 <> ELSE 0 0= 0= THEN WHILE 1 + REPEAT
   {: e:n :}
   b STR:DATA s + LINE-A !  e s - LINE-U !  at s - LEAD-U ! ;
\ A body's source is armed from its name on, so a file or the buffer read,
\ which hold the bytes before the name, cut the line first.
: CUT ( ^u8 -- ) {: t:^ :}
   OWNED$ t 0 >str HOLDS? IF OWNED$ t LINE! EXIT THEN
   INPUT$ t 0 >str HOLDS? IF INPUT$ t LINE! EXIT THEN
   SOURCE$ t LINE! ;
: POSITION! ( n n n -- )
   AT-BYTE !  AT-COLUMN !  AT-LINE !  -1 PLACED ! ;
: SOURCE-PLACE ( n str -- ) {: off:n t:str :}
   off SOURCE-POSITION POSITION!
   t STR:DATA t STR:LEN + >SOURCE IF SOURCE-BYTE @ + ELSE drop AT-BYTE @ t STR:LEN + THEN AT-END !
   SOURCE-A @ off + {: s:^ :}
   s CUT
   OWNED$ s 0 >str HOLDS? IF LOAD-FILE$ ELSE FILE$ THEN PLACE-FILE! ;
: BUFFER-PLACE ( str str -- ) {: b:str t:str :}
   b STR:DATA t STR:DATA 1 1 0 POSITION POSITION!
   AT-BYTE @ t STR:LEN + AT-END !
   b t STR:DATA LINE! ;
\ INPUT-RUN in the body text whose first byte is base.
: BODY-RUN ( ^u8 ^u8 -- ^u8 n bool ) {: t:^ base:^ :}
   t base - {: x:n :}
   x 0 <  x data-base BODYLEN-CELL + @ >= or IF t 0 0 0= 0= EXIT THEN
   data-base BODY-TEXT:COUNT-CELL + @ {: count:n :}
   count 0 <=  INPUT$ PEND-NAME @ 1 >str HOLDS? 0= or IF t 0 0 0= 0= EXIT THEN
   base data-base BODY-TEXT:CAP-CELL + @ + cell-view {: runs:^ :}
   runs count x RUN-AT {: r:n :}
   base r cells runs + @ +  r 1 + cells runs + @  0 0= ;
\ The run of the pending definition's body text that t lies in, by the runs
\ the copy records (layout.f BODY-SOURCE): its first byte and its source;
\ false when t is in no recorded run.
\ Runs count from the buffer's first byte, and they name this buffer only
\ while the definition's name lies in it: each REPL line is a copy of its own.
: INPUT-RUN ( ^u8 -- ^u8 n bool ) {: t:^ :}
   data-base PEND-CELL + @ 0= IF t 0 0 0= 0= EXIT THEN
   BODY-BASE @ MATCH nullable
      none OF t 0 0 0= 0= ENDOF
      some OF t swap BODY-RUN ENDOF
   ;MATCH ;
\ The bytes of the buffer read that the pending definition's body text
\ copied the token t tu from; else t.
: BODY>INPUT ( str -- ^u8 ) {: t:str :}
   t STR:DATA INPUT-RUN 0= IF 2drop t STR:DATA EXIT THEN {: run:^ src:n :}
   src UNSPELLED? IF t STR:DATA EXIT THEN
   INPUT-START @ src +  t STR:DATA run - + {: p:^ :}
   INPUT$ p t STR:LEN >str HOLDS? IF p EXIT THEN
   t STR:DATA ;
public
\ Whether t lies in a run of the pending definition's body text that the buffer
\ read does not spell: its definer's, or text a word evaluated into it.
: RENDERED? ( ^u8 -- bool )
   INPUT-RUN 0= IF 2drop 0 0= 0= EXIT THEN nip UNSPELLED? ;
private
\ The token that built the run t lies in, in the armed source or the buffer
\ read; empty when no definer built the run.
: BUILDER ( ^u8 -- str ) {: t:^ :}
   SOURCE-U @ 0 >  RUN-N @ 0 > and  t MAP-A @ - MAP-U @ IN-SPAN? and IF
      t MAP-A @ - MAP-BUILDER EXIT
   THEN
   t INPUT-RUN 0= IF 2drop s" " EXIT THEN nip {: src:n :}
   src BODY-SOURCE:BUILT? 0= IF s" " EXIT THEN
   INPUT-START @ src BODY-SOURCE:BUILT + {: s:^ :}
   s  s INPUT-END @ TOKEN-LEN >str ;
\ Each evaluate frame saved the input it interrupted, its start, end and read
\ position (layout.f EVAL-INB), and links to the frame it runs in (EVAL-PREV).
\ A loaded file and a REPL line run in frames of their own.
: FRAME@ ( ^u8 n -- ^u8 ) + 0 ptr-field @ ;
\ The frame or copy a frame's cell at offset n links to, none for none.
: LINK@ ( ^u8 n -- nullable<u8> ) + >OPTION-CELL @ ;
: OUTER ( ^u8 -- nullable<u8> )   EVAL-PREV LINK@ ;
: SAVED$ ( ^u8 -- str ) {: f:^ :}
   f EVAL-INB FRAME@ {: b:^ :}
   b  f EVAL-INE FRAME@ b - >str ;
\ The loader's frames, innermost first, one per open file: each links to the
\ frame of the file it interrupted.
: LOADER ( -- ^nullable<u8> ) SRCLOC:SOURCE-CELL OPTION-AT ;
\ The bytes the open file of frame fr runs; empty until they are read.
: FRAME-BYTES$ ( ^u8 -- str ) {: fr:^ :}
   fr SRCLOC:FR-SIZE + cell-view @ {: u:n :}
   u 0 < IF s" " EXIT THEN
   fr SRCLOC:FR-EXEC-COPY LINK@ MATCH nullable
      none OF fr dup SRCLOC:FR-BYTES + cell-view @ + u >str ENDOF
      some OF u >str ENDOF
   ;MATCH ;
\ The name a record gives the file of frame fr.
: FRAME-FILE$ ( ^u8 -- str ) {: fr:^ :}
   fr SRCLOC:FR-PATH +  fr SRCLOC:FR-PATHLEN + cell-view @ >str FILE-NAME$ ;
\ The frame from fr outward whose bytes hold the n bytes at t; none when none
\ does.
: HOLDER-FROM ( str nullable<u8> -- nullable<u8> ) {: t:str fr :}
   fr MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: f:^ :}
         f FRAME-BYTES$ t HOLDS? IF fr ELSE t f SRCLOC:FR-PREV LINK@ RECURSE THEN
      ENDOF
   ;MATCH ;
\ The frame of the innermost open file whose bytes hold the n bytes at t;
\ none when none does.
: HOLDER ( str -- nullable<u8> ) {: t:str :}
   LOADER @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF t swap SRCLOC:REC-TOP LINK@ HOLDER-FROM ENDOF
   ;MATCH ;
\ Places the token t tu in the open file holding it; answers whether one does.
: FILE-PLACE ( str -- bool ) {: t:str :}
   t HOLDER MATCH nullable
      none OF 0 0= 0= ENDOF
      some OF {: fr:^ :}
         fr FRAME-BYTES$ t BUFFER-PLACE  fr FRAME-FILE$ PLACE-FILE!  0 0= ENDOF
   ;MATCH ;
\ Whether frame f, which runs in frame o, is the first evaluation its input
\ ran: f interrupted an open file's bytes, or o is the outermost, a REPL line's.
: INVOKED? ( ^u8 ^u8 -- bool ) {: f:^ o:^ :}
   f EVAL-INB FRAME@ 0 >str HOLDER NULLABLE:SOME?
   o OUTER NULLABLE:SOME? 0=  or ;
\ The first evaluation from frame f outward; none when f runs in no frame.
: INVOKER-FROM ( ^u8 -- nullable<u8> ) {: f:^ :}
   f OUTER MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: o:^ :}
         f o INVOKED? IF f NULLABLE:SOME ELSE o RECURSE THEN ENDOF
   ;MATCH ;
\ The frame of the first evaluation, outward from the innermost; none when the
\ input read is no evaluated text.
: INVOKER ( -- nullable<u8> )
   EVAL-TOP @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF INVOKER-FROM ENDOF
   ;MATCH ;
\ Records the line LINE! found as the evaluated place of the token t tu.
: EVALUATED! ( str -- ) {: t:str :}
   LINE-A @ EVALUATED-A !  LINE-U @ EVALUATED-U !  LEAD-U @ EVAL-LEAD-U !
   t STR:DATA EVAL-TOKEN-A !  t STR:LEN EVAL-TOKEN-U ! ;
\ Whether the input a frame from f out to the invoker inv interrupted holds the
\ token t; records the token's evaluated place.
: SAVED-HOLDS? ( str nullable<u8> ^u8 -- bool ) {: t:str f inv:^ :}
   f MATCH nullable
      none OF
         s" rejection: the invoker is not on the evaluation chain"
         EXIT-STATUS:INTERNAL die ENDOF
      some OF {: g:^ :}
         g inv = IF 0 0= 0= ELSE
            g SAVED$ t HOLDS? IF
               g SAVED$ t STR:DATA LINE!  t EVALUATED!  0 0=
            ELSE t g OUTER inv RECURSE THEN
         THEN ENDOF
   ;MATCH ;
\ Whether an evaluated text inside the invoker inv holds the token t tu: the
\ buffer read, or one an inner frame interrupted. Records the token's evaluated
\ place, and answers the token in that text.
: IN-EVALUATED? ( str ^u8 -- ^u8 bool ) {: t:str inv:^ :}
   t BODY>INPUT t STR:LEN >str {: s:str :}
   INPUT$ s HOLDS? IF
      INPUT$ s STR:DATA LINE!  s EVALUATED!
      s STR:DATA 0 0= EXIT
   THEN
   t STR:DATA  t EVAL-TOP @ inv SAVED-HOLDS? ;
\ The token in b that ends at or before p: back over blanks, then over the
\ token's bytes, never before b; empty when only blanks stand between them.
: TOKEN-BEFORE ( ^u8 ^u8 -- str ) {: b:^ p:^ :}
   p b - BEGIN dup 0 > IF dup 1 - b + c@ 33 < ELSE 0 0= 0= THEN WHILE 1 - REPEAT
   {: e:n :}
   e BEGIN dup 0 > IF dup 1 - b + c@ 32 > ELSE 0 0= 0= THEN WHILE 1 - REPEAT
   {: s:n :}
   b s +  e s - >str ;
\ The token the invoker inv's input had read as the evaluation began.
: INVOKE-TOKEN ( ^u8 -- str ) {: inv:^ :}
   inv SAVED$ STR:DATA  inv EVAL-INP FRAME@ TOKEN-BEFORE ;
\ Places at INVOKE-TOKEN, in the open file holding it or else the line it interrupted.
: INVOKE-PLACE ( ^u8 -- ) {: inv:^ :}
   inv SAVED$ {: b:str :}
   inv INVOKE-TOKEN {: k:str :}
   k STR:LEN 0= IF EXIT THEN
   -1 EVALUATED !
   k FILE-PLACE IF EXIT THEN
   b k BUFFER-PLACE NO-FILE$ PLACE-FILE! ;
\ IN-EVALUATED? of t at the invoker; false when there is none.
: INVOKED-HOLDS? ( str -- bool ) {: t:str :}
   INVOKER MATCH nullable
      none OF 0 0= 0= ENDOF
      some OF t swap IN-EVALUATED? nip ENDOF
   ;MATCH ;
\ FILE-TOKEN$ of a, which an evaluated text inside the invoker inv may hold:
\ the token inv's input read as the evaluation began, in an open file.
: INVOKED-TOKEN$ ( str ^u8 -- str ) {: a:str inv:^ :}
   a inv IN-EVALUATED? nip 0= IF s" " EXIT THEN
   inv INVOKE-TOKEN {: k:str :}
   k STR:LEN 0 >  k HOLDER NULLABLE:SOME?  and IF k EXIT THEN
   s" " ;
\ Places t where the invoker inv ran it, when an evaluated text inside inv
\ holds t; answers whether that placed it.
: EVALUATED-PLACE ( str ^u8 -- bool ) {: t:str inv:^ :}
   t inv IN-EVALUATED? nip 0= IF 0 0= 0= EXIT THEN
   inv INVOKE-PLACE  PLACED @ 0= 0= IF 0 0= EXIT THEN
   0 EVALUATED !  0 0= 0= ;
public
\ Whether one source a rejection places from holds the token p n whole while
\ the rejection is written: the armed source, the given closer's bytes, an open
\ file's bytes, the root stream's text, a kept REPL line or an evaluated text
\ being run, each of which stays put while it is open or runs. A zero-length
\ token is held at any offset from 0 to the buffer's length.
: HELD? ( str -- bool ) {: s:str :}
   s ARMED? IF 0 0= EXIT THEN
   CLOSER$ s HOLDS? IF 0 0= EXIT THEN
   s HOLDER NULLABLE:SOME? IF 0 0= EXIT THEN
   ROOT-TEXT$ s HOLDS? IF 0 0= EXIT THEN
   s KEPT-HOLDING STR:LEN 0 > IF 0 0= EXIT THEN
   s INVOKED-HOLDS? ;
\ The open file's token a record at t tu would place at now, by PLACE's file
\ branches; empty for none. It places there while that file stays open.
: FILE-TOKEN$ ( str -- str ) {: t:str :}
   t STR:DATA BUILDER {: b:str :}
   b STR:LEN 0 > IF b ELSE t THEN {: a:str :}
   a BODY>INPUT a STR:LEN >str {: s:str :}
   s HOLDER NULLABLE:SOME? IF s EXIT THEN
   INVOKER MATCH nullable
      none OF s" " ENDOF
      some OF a swap INVOKED-TOKEN$ ENDOF
   ;MATCH ;
private
\ Whether t lies in root text the command line generated, which no file holds
\ and no record places.
: GENERATED? ( str -- bool ) {: t:str :}
   ROOT-OWN? 0=  ROOT-TEXT$ t HOLDS?  and ;
\ Places the token t in the first source holding all of it, as itself or as the
\ bytes a body copied it from; answers whether one did; never a definer's run.
: PLACE-IN ( str -- bool ) {: t:str :}
   t STR:DATA >SOURCE IF t SOURCE-PLACE 0 0= EXIT THEN drop
   t STR:DATA BUILDER STR:LEN 0 > IF 0 0= 0= EXIT THEN
   t BODY>INPUT t STR:LEN >str {: s:str :}
   s FILE-PLACE IF 0 0= EXIT THEN
   INVOKER MATCH nullable
      none OF 0 0= 0= ENDOF
      some OF t swap EVALUATED-PLACE ENDOF
   ;MATCH IF 0 0= EXIT THEN
   INPUT$ s HOLDS? IF INPUT$ s BUFFER-PLACE NO-FILE$ PLACE-FILE!  0 0= EXIT THEN
   \ Only root text the program wrote is placed: a stream the command line
   \ generated means nothing to its reader.
   ROOT-OWN?  ROOT-TEXT$ s HOLDS?  and IF
      ROOT-TEXT$ s BUFFER-PLACE NO-FILE$ PLACE-FILE!  0 0= EXIT
   THEN
   s KEPT-HOLDING {: l:str :}
   l STR:LEN 0 > IF l s BUFFER-PLACE NO-FILE$ PLACE-FILE!  0 0= EXIT THEN
   0 0= 0= ;
public
\ Whether a record at the byte p underlines that byte in its source, never the
\ token that built its run.
: PLACES-IN? ( ^u8 -- bool ) {: p:^ :}
   p >SOURCE nip IF 0 0= EXIT THEN
   p BUILDER STR:LEN 0 > IF 0 0= 0= EXIT THEN
   p 1 >str {: t:str :}
   t BODY>INPUT 1 >str {: s:str :}
   s HOLDER NULLABLE:SOME? IF 0 0= EXIT THEN
   INPUT$ s HOLDS? IF 0 0= EXIT THEN
   t KEPT-HOLDING STR:LEN 0 > IF 0 0= EXIT THEN
   t INVOKED-HOLDS? ;
private
\ Whether a tool named a file while the file being read is not labelled: that
\ file is then the tool's own.
: TOOL-OWN? ( -- bool )
   NAMED @ 0= IF 0 0= 0= EXIT THEN
   PATH$ LABELS? 0= ;
public
\ Whether PLACE places the byte p points at, at itself or at the token that
\ built its run.
: PLACES? ( ^u8 -- bool ) {: p:^ :}
   p PLACES-IN? IF 0 0= EXIT THEN
   p BUILDER {: b:str :}
   b STR:LEN 0 > 0= IF 0 0= 0= EXIT THEN
   TOOL-OWN? IF b STR:DATA >SOURCE nip ELSE b STR:DATA PLACES-IN? THEN ;
private
\ The running step's token, where a record places it: the place of what its
\ word's run met and no source token spells. Empty for none.
: STEP-AT$ ( -- str )
   RUNNING @ data-base TKL-CELL + @ >str {: t:str :}
   t STR:LEN 0=  t GENERATED?  or IF s" " EXIT THEN
   t STR:DATA PLACES? IF t ELSE s" " THEN ;
\ While exit actions run, places at their file and no line: the token an action
\ reads last is no line of that file. Else places the token t tu, else the
\ token that built its run, else the reader's token when it is on one or the
\ running token when not, naming t tu in a `word` note, else nowhere.
\ While the file being read is the tool's own, that token places only in an
\ armed source.
: PLACE ( str -- ) {: t:str :}
   0 PLACED !  0 EVALUATED !  0 WORD-U !
   EXIT-FILE-U @ 0 > IF
      EXIT-FILE-A @ EXIT-FILE-U @ >str FILE-NAME$ PLACE-FILE!  FILE-PLACED PLACED !  EXIT
   THEN
   t PLACE-IN IF EXIT THEN
   t STR:DATA WORD-A !  t STR:LEN WORD-U !
   t STR:DATA BUILDER {: b:str :}
   b STR:LEN 0 > IF b ELSE
      READER-U @ 0 > IF READER-A @ READER-U @ >str
      ELSE RUNNING @ data-base TKL-CELL + @ >str THEN
   THEN
   {: r:str :}
   TOOL-OWN? IF
      r STR:DATA >SOURCE IF r SOURCE-PLACE ELSE drop THEN
   ELSE
      r PLACE-IN drop
   THEN ;

: PLACE-JSON ( str -- ) {: t:str :}
   s" file" FIELD  PLACE-FILE$ JSON-STRING
   s" line" FIELD  AT-LINE @ EMIT-U
   s" column" FIELD  AT-COLUMN @ EMIT-U
   s" byte_start" FIELD  AT-BYTE @ EMIT-U
   s" byte_end" FIELD  AT-END @ EMIT-U
   s" token" FIELD  t JSON-STRING
   s" source_line" FIELD  LINE-A @ LINE-U @ >str JSON-STRING
   s" label" FIELD  JSON-OPEN ;
\ The caret line copies the tabs in the line's first n bytes, before the token,
\ and a blank for each other character, so the carets line up.
: LEAD ( str -- ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ {: c:n :}
      c CONT? 0= IF c 9 = IF 9 ELSE 32 THEN >U8 EMIT1 THEN
      1 +
   REPEAT drop ;
\ A caret under each character of the token t tu, one under an empty token.
: CARETS ( str -- ) {: t:str :}
   t STR:LEN 0= IF 94 EMIT1 EXIT THEN
   0 BEGIN dup t STR:LEN < WHILE
      dup t STR:DATA + c@ CONT? 0= IF 94 EMIT1 THEN
      1 +
   REPEAT drop ;
\ The bytes s to e shown of the line a u whose token starts k bytes in: all of
\ a line of at most WIDTH, else from ROOM bytes before the token, at most WIDTH
\ with the `...` of each cut end; neither cut splits a UTF-8 character.
: WINDOW ( str n -- n n ) {: l:str k:n :}
   l STR:LEN WIDTH <= IF 0 l STR:LEN EXIT THEN
   k ROOM > IF k ROOM - ELSE 0 THEN {: s0:n :}
   l STR:DATA s0 >str CHAR-START {: s:n :}
   s 0 > IF WIDTH 6 - ELSE WIDTH 3 - THEN {: w:n :}
   l STR:LEN s - w 3 + <= IF s l STR:LEN EXIT THEN
   s  l STR:DATA s w + >str CHAR-START ;
\ The line l, whose token starts k bytes in, as its window.
: SHOW-LINE ( str n -- ) {: l:str k:n :}
   l k WINDOW {: s:n e:n :}
   s 0 > IF s" ..." EMIT-STR THEN
   l STR:DATA s + e s - >str EMIT-STR
   e l STR:LEN < IF s" ..." EMIT-STR THEN ;
\ The carets under the token tu bytes long that starts k bytes into the line
\ l, up to its window's end.
: SHOW-CARETS ( str n n -- ) {: l:str k:n tu:n :}
   l k WINDOW {: s:n e:n :}
   s 0 > IF 3 BLANKS THEN
   l STR:DATA s + k s - >str LEAD
   l STR:DATA k +  tu e k - > IF e k - ELSE tu THEN >str CARETS ;
: PLACE-PROSE ( str -- ) {: t:str :}
   GUTTER @ BLANKS  s" --> " EMIT-STR  PLACE-FILE$ EMIT-STR
   58 EMIT1  AT-LINE @ EMIT-U  58 EMIT1  AT-COLUMN @ EMIT-U  10 EMIT1
   MARGIN 124 EMIT1 10 EMIT1
   AT-LINE @ EMIT-U  s"  | " EMIT-STR
   LINE-A @ LINE-U @ >str LEAD-U @ SHOW-LINE  10 EMIT1
   MARGIN s" | " EMIT-STR
   LINE-A @ LINE-U @ >str LEAD-U @ t STR:LEN SHOW-CARETS ;

\ Whether k is the newest note's key.
: LAST-KEY? ( str -- bool ) {: k:str :}
   KEY-AT @ 1 + {: a:n :}
   a k STR:LEN + TEXT-LEN @ < 0= IF 0 0= 0= EXIT THEN
   TEXT a + k STR:LEN >str  k STR:=
   TEXT a + k STR:LEN + c@ 34 =  and ;
\ Puts byte c at offset at in TEXT, the bytes from there one later.
: TEXT-INSERT ( n n -- ) {: c:n at:n :}
   0 EMIT-RAW  TEXT {: t:^ :}
   TEXT-LEN @ 1 - BEGIN dup at > WHILE
      dup t + 1 - c@  over t + c!  1 -
   REPEAT drop
   c >U8 t at + c! ;
\ Ends the newest key's value: an array's `]`.
: NOTE-END ( -- )
   NOTES @ ARRAY-NOTE = IF 93 EMIT1 THEN ;
\ Closes the notes object, if one is open.
: NOTES-CLOSE ( -- )
   NOTES @ NO-NOTES = IF EXIT THEN
   NOTE-END  125 EMIT1  NO-NOTES NOTES ! ;
\ The newest key's label repeats: its string becomes an array's first item,
\ `[` put before its opening quote, after `"k":`; the next item opens.
: NOTE-REPEAT ( str -- ) {: k:str :}
   NOTES @ SINGLE-NOTE = IF
      91 KEY-AT @ k STR:LEN + 3 + TEXT-INSERT  ARRAY-NOTE NOTES !
   THEN
   44 EMIT1  JSON-OPEN ;
\ Only adjacent notes repeat a label (GJA-RECORD-FORM rejects a repeated key).
: JSON-NOTE-KEY ( str -- ) {: k:str :}
   NOTES @ NO-NOTES = IF  s" notes" FIELD  123 EMIT1
   ELSE
      k LAST-KEY? IF  k NOTE-REPEAT  EXIT  THEN
      NOTE-END  44 EMIT1
   THEN
   SINGLE-NOTE NOTES !  TEXT-LEN @ KEY-AT !  k JSON-KEY  JSON-OPEN ;
\ A note's key; its value follows.
: NOTE-KEY ( str -- ) {: k:str :}
   JSON? IF
      k JSON-NOTE-KEY
   ELSE
      MARGIN  s" = " EMIT-STR  k EMIT-STR  s" : " EMIT-STR
   THEN
   VALUE-PART PART ! ;
\ The evaluated place: in JSON an object after the label, in prose its line
\ with carets under the token.
: EVALUATED-JSON ( -- )
   s" evaluated" FIELD  123 EMIT1
   s" source_line" JSON-KEY  EVALUATED-A @ EVALUATED-U @ >str JSON-STRING
   s" column" FIELD  EVAL-LEAD-U @ 1 + EMIT-U
   s" token" FIELD  EVAL-TOKEN-A @ EVAL-TOKEN-U @ >str JSON-STRING
   125 EMIT1 ;
: EVALUATED-PROSE ( -- )
   s" = evaluated: " {: k:str :}
   EVALUATED-A @ EVALUATED-U @ >str EVAL-LEAD-U @ {: l:str lead:n :}
   MARGIN  k EMIT-STR  l lead SHOW-LINE  10 EMIT1
   MARGIN  k STR:LEN BLANKS  l lead EVAL-TOKEN-U @ SHOW-CARETS ;
\ Ends the open text; the label's end, or a dropped label's, writes the
\ evaluated place JSON still owes, then the `word` note.
: CLOSE-PART ( -- )
   END-TEXT
   PART @ LABEL-PART = 0= IF EXIT THEN
   EVALUATED @ 0= 0= IF  0 EVALUATED !  EVALUATED-JSON  THEN
   WORD-U @ 0= IF EXIT THEN
   s" word" NOTE-KEY  WORD-A @ WORD-U @ >str EMIT-STR  0 WORD-U !  END-TEXT ;

\ Closes a notes object no HELP closed, then the record.
: CLOSE-RECORD ( -- )
   CLOSE-PART
   JSON? IF  NOTES-CLOSE  125 EMIT1  THEN  10 EMIT1
   NO-PART PART ! ;

\ Ends the record and sends it, or drops it where HUSHED? says so.
: END-RECORD ( -- )
   CLOSE-RECORD
   HUSHED? 0= IF FLUSH ELSE 0 TEXT-LEN !  0 DEST ! THEN ;

: WARNING ( -- ^n ) WARNING-OFF CELL-AT ;           \ the open record is a warning
: BEGIN-RECORD ( str str -- ) {: sev:str code:str :}
   1 DEST !  0 TEXT-LEN !  NO-NOTES NOTES !  1 GUTTER !  0 EVALUATED !  0 WORD-U !
   0 LAST-U !  0 LAST-AT !  code STR:DATA CODE-A !  code STR:LEN CODE-U !
   NO-PART PART !  JSON-NOW? IF -1 ELSE 0 THEN AS-JSON !
   JSON? IF
      123 EMIT1  s" severity" JSON-KEY  sev JSON-STRING
      s" code" FIELD  code JSON-STRING
      s" message" FIELD  JSON-OPEN
   ELSE
      sev EMIT-STR  91 EMIT1  code EMIT-STR  s" ]: " EMIT-STR
   THEN
   MESSAGE-PART PART ! ;

\ The place at the file whose exit actions run, labelled; DROP-PART drops the
\ label the caller gives.
: EXIT-PLACE ( -- )
   s" raised by an exit action this file's top level registered" {: l:str :}
   JSON? IF
      s" file" FIELD  PLACE-FILE$ JSON-STRING
      s" label" FIELD  l JSON-STRING
   ELSE
      GUTTER @ BLANKS  s" --> " EMIT-STR  PLACE-FILE$ EMIT-STR  10 EMIT1
      MARGIN  s" | " EMIT-STR  l EMIT-STR  10 EMIT1
   THEN
   DROP-PART PART ! ;

public
\ Opens a record with its code; the message follows.
: OPEN ( str -- ) {: code:str :}
   0 WARNING !  s" error" code BEGIN-RECORD ;
\ Opens a warning with its code, which KEEP does not count; the message follows.
: WARN ( str -- ) {: code:str :}
   -1 WARNING !  s" warning" code BEGIN-RECORD ;
\ Places the token t tu as PLACE does; its label follows. With no place the
\ record writes none and drops the label. In prose an evaluated token's call is
\ labelled as such, and the label follows the evaluated place. At a file and no
\ line the record's label says an exit action raised it, and t's is dropped.
: AT ( str -- ) {: t:str :}
   END-TEXT
   t PLACE
   PLACED @ 0= IF DROP-PART PART ! EXIT THEN
   PLACE-FILE$ {: f:str :}
   f STR:DATA LAST-BUF f STR:LEN COPY  f STR:LEN LAST-U !
   PLACED @ FILE-PLACED = IF  0 LAST-AT !  EXIT-PLACE  EXIT  THEN
   AT-BYTE @ 1 + LAST-AT !
   AT-LINE @ DIGIT-COUNT GUTTER !
   \ The placed bytes as the file holds them: a checked copy stands its tokens
   \ one blank apart, so a span across blanks is not the copy's length.
   LINE-A @ LEAD-U @ +  AT-END @ AT-BYTE @ - >str {: p:str :}
   JSON? IF p PLACE-JSON  LABEL-PART PART !  EXIT THEN
   p PLACE-PROSE
   EVALUATED @ 0= 0= IF
      0 EVALUATED !
      s"  evaluates the text below" EMIT-STR  10 EMIT1  EVALUATED-PROSE
   THEN
   GAP-PART PART ! ;
\ The path and first byte of the newest record's place, the byte -1 when it
\ had none. The path is borrowed until the next record is placed.
: LAST-PLACE ( -- str n )   LAST-BUF LAST-U @ >str LAST-AT @ 1 - ;
\ Drops the `word` note AT added to its place.
: NO-WORD ( -- )   0 WORD-U ! ;
\ A note's key; its value follows.
: NOTE ( str -- )
   CLOSE-PART NOTE-KEY ;
\ Opens a record with code c and message m, and places the token t tu with
\ label l; the label may go on.
: OPEN-AT ( str str str str -- )
   {: c:str m:str t:str l:str :}
   c OPEN  m EMIT-STR  t AT  l EMIT-STR ;
\ The limit note: the number n, then the unit w wu if it has one.
: LIMIT ( n str -- ) {: n:n w:str :}
   s" limit" NOTE  n EMIT-U
   w STR:LEN 0 > IF s"  " EMIT-STR  w EMIT-STR THEN ;
\ The token a u if HELD? holds its source, else its copy c cu.
: KEPT ( str str -- str ) {: s:str c:str :}
   s HELD? IF s EXIT THEN
   c ;
\ The help text follows.
: HELP ( -- )
   CLOSE-PART
   JSON? IF
      NOTES-CLOSE
      s" help" FIELD  JSON-OPEN
   ELSE
      MARGIN  s" = help: " EMIT-STR
   THEN
   HELP-PART PART ! ;
\ Ends the record and returns; an error HUSHED? does not drop counts in TALLY, and in SENT once it reaches the
\ descriptor.
: KEEP ( -- )
   END-RECORD
   HUSHED? 0=  WARNING @ 0=  and IF  TALLY-CELL @ 1 + TALLY-CELL !  JSON? COUNT-SENT  THEN ;
\ Ends the record, counts it as KEEP does and throws status n.
: STOP ( n -- )
   KEEP throw ;
\ Ends the open record and the process with status n; a capture's records go
\ out first, since `die` sends none.
: END ( n -- ) {: rc:n :}
   1 ENDED-CELL !
   KEEP  RELEASE  s" " rc die ;
\ True once END has begun ending the process on this thread.
: ENDED? ( -- bool ) ENDED-CELL @ 0= 0= ;

private
: CARRY-A ( -- ^^u8 ) REJECTION-CARRY-A-CELL DATA-CELL ;
\ Nonzero while the stamp's throw carries a record.
: CARRY-U ( -- ^n ) data-base REJECTION-CARRY-U-CELL + cell-view ;
: STAMP ( -- ^n ) data-base STAMP-CELL + cell-view ;
: TEXT-STAMP ( -- ^n ) data-base TEXT-STAMP-CELL + cell-view ;
: TEXT-ORIGIN ( -- ^n ) data-base TEXT-ORIGIN-CELL + cell-view ;
: PLACE-STAMP ( -- ^n ) data-base PLACE-STAMP-CELL + cell-view ;
: CHAIN-N ( -- ^n ) data-base CHAIN-N-CELL + cell-view ;
: THROWS ( -- n ) data-base THROWS-CELL + @ ;

\ Each stamp equal to n, a kept count, names the throw about to begin.
: MOVE-STAMPS ( n -- ) {: kept:n :}
   THROWS 1 + {: t:n :}
   STAMP @ kept = IF t STAMP ! THEN
   TEXT-STAMP @ kept = IF t TEXT-STAMP ! THEN
   PLACE-STAMP @ kept = IF t PLACE-STAMP ! THEN ;

\ The throw about to begin goes on from an earlier one: it has the place and
\ the chain a stamp moved to it, which its switches extend, else none, never
\ the `throw` of the site's own word.
: PLACE-ON ( -- )
   THROWS 1 + {: t:n :}
   PLACE-STAMP @ t = IF EXIT THEN
   -1 CHAIN-N !  t PLACE-STAMP ! ;

\ T0 calls these two by name, just before the `throw` of the site. A throw on
\ from the throw counted n, a kept count; from a catch that answered 0, -1,
\ it goes on from no throw, so the site's `throw` is its place.
: THROW-ON ( n -- ) {: kept:n :}
   kept MOVE-STAMPS  kept -1 = IF EXIT THEN  PLACE-ON ;

\ A hop call's landing for code d, with its catch's kept code c and kept count
\ k; THROWS is the throw that left the call. When d is c, the callee threw the
\ caught code on, so a place its own `throw` stamped is lost.
: HOP-LAND ( n n n -- n ) {: d:n c:n k:n :}
   d c = IF  k MOVE-STAMPS  PLACE-STAMP @ THROWS = IF 0 PLACE-STAMP ! THEN  THEN
   THROWS MOVE-STAMPS  PLACE-ON  d ;

\ Whether the stamp in the cell names the newest throw this thread began.
: NEWEST? ( ^n -- bool )
   @ {: stamp:n :}
   stamp 0 <>  stamp THROWS =  and ;

\ The stated text's code, 0 for none, and its bytes, which stay the stater's.
: REASON-CODE ( -- ^n ) data-base REASON-ABI:CODE-OFF + cell-view ;
: REASON-A ( -- ^^u8 ) REASON-ABI:TEXT-A-OFF DATA-CELL ;
: REASON-U ( -- ^n ) data-base REASON-ABI:TEXT-U-OFF + cell-view ;

\ Whether the newest throw this thread began states or carries no text of
\ code n.
: NO-TEXT? ( n -- bool ) {: n:n :}
   n 0=  n REASON-CODE @ <>  or  TEXT-STAMP NEWEST? 0=  or ;

\ Keeps the u bytes at a as the record, in place of the one kept before; no throw carries it yet.
: KEEP-SAVED ( str -- ) {: s:str :}
   0 SAVED-U !  s STR:LEN SAVED-ROOM
   s STR:DATA SAVED-P @ s STR:LEN >span ARENA-COPY
   s STR:LEN SAVED-U !  AS-JSON @ SAVED-JSON !  0 CARRY-U ! ;

public
\ Ends the record and keeps it, in place of the one kept before, for
\ SEND-SAVED; one HUSHED? drops it does not keep.
: SAVE ( -- )
   CLOSE-RECORD
   HUSHED? 0= IF
      TEXT TEXT-LEN @ >str KEEP-SAVED
   ELSE
      0 SAVED-U !  0 CARRY-U !
   THEN
   0 TEXT-LEN !  0 DEST ! ;

\ Sends the record SAVE kept, counted in SENT once it reaches the descriptor, and keeps none.
: SEND-SAVED ( -- )
   0 CARRY-U !
   SAVED-U @ 0= IF EXIT THEN
   SAVED-JSON @ 0 <> {: json:bool :}
   json COUNT-SENT
   SAVED-P @ SAVED-U @ >str  0 SAVED-U !  json BUF-APPEND ;

\ Ends the record and keeps it pending for PASS-PENDING, marked to fail the build when fails, unless
\ the one pending fails it and this one does not; one HUSHED? drops keeps no bytes. A throw's record stays.
: PEND ( bool -- ) {: fails:bool :}
   CLOSE-RECORD
   PENDING-FAILS @ 0 <>  fails 0=  and IF  0 TEXT-LEN !  0 DEST !  EXIT  THEN
   fails IF -1 ELSE 0 THEN PENDING-FAILS !
   0 PENDING-U !
   HUSHED? 0= IF
      TEXT-LEN @ PENDING-ROOM IF
         TEXT PENDING-P @ TEXT-LEN @ >span ARENA-COPY
         TEXT-LEN @ PENDING-U !
      THEN
   THEN
   0 TEXT-LEN !  0 DEST ! ;

: DROP-PENDING ( -- ) 0 PENDING-U !  0 PENDING-FAILS ! ;

: PENDING-FAILS? ( -- bool ) PENDING-FAILS @ 0 <> ;

\ Whether the newest throw this thread began carries the kept record. One a
\ checked program's capture had made prose is none once a line of the check's
\ would be JSON.
: CARRIED? ( -- bool )
   STAMP NEWEST?  CARRY-U @ 0 <>  and 0= IF 0 0= 0= EXIT THEN
   OUT-CELL @ 0=  JSON-NOW? 0=  or  SAVED-JSON @ 0 <>  or ;

\ The text stated with code n, while the throw that stated it, or one carrying
\ it on, is the newest this thread began; else empty.
: CARRIED-TEXT$ ( n -- str )
   NO-TEXT? IF s" " EXIT THEN
   REASON-A @ REASON-U @ >str ;

\ The number of the throw that stated the text CARRIED-TEXT$ n answers, which
\ each throw carrying it on keeps; 0 when the newest throw this thread began
\ states or carries no text of code n.
: CARRIED-STAMP ( n -- n )
   NO-TEXT? IF 0 EXIT THEN
   TEXT-ORIGIN @ ;

\ The number the next throw this thread begins takes, whichever throw that is;
\ REASON:THROW-STAMPED is its one reader.
: NEXT-THROW ( -- n )  THROWS 1 + ;

: DROP-TEXT ( -- )  0 REASON-CODE ! ;

private
\ Keeps the carried record as SAVE keeps one when another copy of this file kept it (a build's program).
: ADOPT ( -- )
   CARRY-A @ SAVED-P @ = IF EXIT THEN
   CARRY-A @ CARRY-U @ >str KEEP-SAVED ;

public
\ Throws n as the throw that carries the kept record, if SAVE kept one; while the newest throw is carried, n passes
\ it on and keeps its record, whichever copy kept it.
: PASS ( n -- )
   CARRIED? IF ADOPT THEN
   SAVED-U @ 0 <> IF
      SAVED-P @ CARRY-A !  SAVED-U @ CARRY-U !
   ELSE
      0 CARRY-U !
   THEN
   THROWS 1 +  STAMP !
   throw ;

\ Throws n on as the newest throw's own failure: it carries that throw's record,
\ as PASS does, and the text that throw stated.
: PASS-ON ( n -- )
   TEXT-STAMP NEWEST? IF THROWS 1 +  TEXT-STAMP ! THEN
   PASS ;

\ Throws n with the span as its stated text and no record, the throw's number
\ as the text's stamp; the bytes stay the caller's.
: PASS-TEXT ( str n -- ) {: s:str n:n :}
   s STR:DATA REASON-A !  s STR:LEN REASON-U !  n REASON-CODE !
   THROWS 1 + {: t:n :}  t TEXT-STAMP !  t TEXT-ORIGIN !
   n throw ;

\ With a record pending, keeps it as SAVE keeps one and throws n carrying it; the record stays
\ pending, so each later pass carries it again. With none pending, throws n carrying none.
: PASS-PENDING ( n -- ) {: n:n :}
   PENDING-U @ {: u:n :}
   u 0= IF n throw THEN
   PENDING-P @ u >str KEEP-SAVED
   n PASS ;

\ The word kw ku has no operand after it, which what names with its article
\ ("a name"): the record stands at t tu, which why labels. It is written
\ through the start of its help: the caller writes the help and stops it.
: MISSING-OPERAND ( str str str str -- )
   {: kw:str what:str t:str why:str :}
   s" E-MISSING-NAME" OPEN
   96 EMIT1  kw EMIT-STR  s" ` needs " EMIT-STR  what EMIT-STR
   t AT  why EMIT-STR
   HELP ;

\ The definer kw ku has no name of one token: the record stands at t tu, which
\ why labels. It is written through its help, and the caller stops it.
: MISSING-NAME ( str str str -- )
   {: kw:str t:str why:str :}
   kw s" a name" t why MISSING-OPERAND
   s" give `" EMIT-STR  kw EMIT-STR
   s" ` one name, a token with no blanks" EMIT-STR ;

\ The checker reads a `(` as a signature and a `\` as a comment wherever either
\ stands, so the source token t tu names nothing when definer kw ku takes it as
\ a name. Neither byte has a case.
: NOT-A-NAME ( str str -- ) {: kw:str t:str :}
   t s" (" STR:= IF
      kw t s" a signature, not a name" MISSING-NAME
      EXIT-STATUS:REJECTED STOP
   THEN
   t s" \" STR:= IF
      kw t s" a comment, not a name" MISSING-NAME
      EXIT-STATUS:REJECTED STOP
   THEN ;

\ The counted string the literal's opener t tu opens is longer than the max
\ bytes its count byte holds. It is written through its help, and the caller
\ stops it.
: COUNTED-RANGE ( str n -- ) {: t:str max:n :}
   s" E-COUNTED-STRING-TOO-LONG" OPEN
   s" the counted string `" EMIT-STR  t EMIT-STR
   s" ` opens is longer than its count byte holds" EMIT-STR
   t AT  s" too long" EMIT-STR
   max s" bytes" LIMIT
   HELP  s" shorten the text, or write it with " EMIT-STR
   S\" `s\"`" EMIT-STR  s" , which has no count byte" EMIT-STR ;

private
\ The range the form of the number token t tu reads: a `$` one's, a double's
\ for one with a `.`, or a decimal integer's.
: RANGE-NOTE ( str -- ) {: t:str :}
   s" range" NOTE
   t 36 BYTE-AT t STR:LEN < IF
      s" a cell holds `$0` to `$FFFFFFFFFFFFFFFF`" EMIT-STR EXIT
   THEN
   t 46 BYTE-AT t STR:LEN < IF
      s" a number with a `.` holds a magnitude up to the largest double, about 1.7976931348623157 * 10^308" EMIT-STR EXIT
   THEN
   s" a cell holds `-9223372036854775808` to `9223372036854775807`" EMIT-STR ;
public

\ The number token t tu does not fit in a cell, or with a `.` rounds past the
\ largest double. It is written through its help; the caller stops or keeps it.
: LITERAL-RANGE ( str -- ) {: t:str :}
   s" E-LITERAL-RANGE" OPEN
   s" the number `" EMIT-STR  t EMIT-STR  s" ` is out of range" EMIT-STR
   t AT
   t 46 BYTE-AT t STR:LEN < IF
      s" rounds past the largest double" EMIT-STR
   ELSE
      s" does not fit in a cell" EMIT-STR
   THEN
   t RANGE-NOTE
   HELP  s" write a number in that range" EMIT-STR ;

\ The operand t of a `char` or `[char]`, which takes one byte, is longer. It is
\ written through its help; the caller stops or keeps it.
: CHAR-TOO-LONG ( str -- ) {: t:str :}
   s" E-CHAR-TOO-LONG" OPEN
   s" the character `" EMIT-STR  t EMIT-STR  s" ` is longer than one byte" EMIT-STR
   t AT  s" not one byte" EMIT-STR
   HELP  s" `char` and `[char]` take one byte: a quote is " EMIT-STR
   S\" `char \"` or `[char] \"`, and a backslash `char \\` or `[char] \\`" EMIT-STR ;

\ Writes the record of word w given a path len bytes long, empty or past cap,
\ the longest length the failing test allows, through its message: the caller
\ may write one AT, then writes the help and ends the record. A w of length 0
\ names no word: the message's subject is the path.
: PATH-RANGE ( str n n -- ) {: w:str len:n cap:n :}
   s" E-PATH-RANGE" OPEN
   w STR:LEN 0= IF
      len 0= IF s" a path is empty" EMIT-STR  EXIT THEN
      s" a path is " EMIT-STR
   ELSE
      96 EMIT1  w EMIT-STR
      len 0= IF s" ` got an empty path" EMIT-STR  EXIT THEN
      s" ` got a path " EMIT-STR
   THEN
   len EMIT-U  s"  bytes long, more than the " EMIT-STR
   cap EMIT-U  s"  bytes a path may have" EMIT-STR ;

\ Writes the record of word w given a path that resolves to more than cap
\ bytes; the caller's part is as for PATH-RANGE.
: PATH-RESOLVED-RANGE ( str n -- ) {: w:str cap:n :}
   s" E-PATH-RANGE" OPEN
   w STR:LEN 0= IF
      s" a path resolves to more than the " EMIT-STR
   ELSE
      96 EMIT1  w EMIT-STR
      s" ` got a path that resolves to more than the " EMIT-STR
   THEN
   cap EMIT-U  s"  bytes a path may have" EMIT-STR ;

private

\ Ends an E-MEM-MAP record with its help line and throws it.
: MAP-END ( -- )
   HELP
   s" raise the process's address-space limit (ulimit -v), or reserve less storage"
   EMIT-STR
   SAVE  E-MEM-MAP PASS ;

public

\ Throws E-MEM-MAP carrying the record of n bytes the system did not give for what
\ the first str names, while loading the file the second names, if any.
: MAP-PASS-FILE ( n str str -- ) {: bytes:n s:str f:str :}
   s" E-MEM-MAP" OPEN
   s" the system gave no " EMIT-STR  bytes EMIT-U
   s"  bytes of storage" EMIT-STR
   s STR:LEN 0 > if s"  for " EMIT-STR  s EMIT-STR then
   f STR:LEN 0 > if s" file" NOTE  f EMIT-STR then
   MAP-END ;

\ Throws E-MEM-MAP carrying the record of n bytes the system did not give for what
\ the str names, if anything.
: MAP-PASS ( n str -- )
   s" " MAP-PASS-FILE ;

\ Throws E-MEM-MAP carrying the record of n elements of n bytes each the system
\ did not give for what the str names.
: MAP-PASS-ELEMENTS ( n n str -- ) {: count:n width:n s:str :}
   s" E-MEM-MAP" OPEN
   s" the system gave no storage for " EMIT-STR  count EMIT-U
   s"  elements of " EMIT-STR  width EMIT-U
   s"  bytes for " EMIT-STR  s EMIT-STR
   MAP-END ;

private
65536 constant LINES-CHUNK

: CHUNK-USED! ( n ^u8 -- ) 2 cells + cell-view ! ;

\ A chunk after older, with room for a line of u bytes.
: CHUNK-NEW ( nullable<u8> n -- ^u8 ) {: older u:n :}
   LINES-HEAD CELL + u + LINES-CHUNK max {: size:n :}
   size map-anon 0 <> IF drop size s" a REPL line" MAP-PASS THEN {: c:^ :}
   older c >OPTION-CELL !
   size c CELL + cell-view !
   LINES-HEAD c CHUNK-USED!
   c NULLABLE:SOME LINES-NEWEST !
   c ;

\ The newest chunk if a line of u bytes fits at its free end, else a new one.
: CHUNK-ROOM ( n -- ^u8 ) {: u:n :}
   LINES-NEWEST @ {: newest :}
   newest MATCH nullable
      none OF newest u CHUNK-NEW ENDOF
      some OF {: c:^ :}
         c CHUNK-USED CELL + u + c CHUNK-SIZE > IF newest u CHUNK-NEW ELSE c THEN ENDOF
   ;MATCH ;

public
\ The kept copy of line a u.
: KEEP-LINE ( str -- str ) {: s:str :}
   s STR:LEN CHUNK-ROOM {: c:^ :}
   c CHUNK-USED {: o:n :}
   s STR:LEN c o + cell-view !
   s STR:DATA c o + CELL + s STR:LEN >span ARENA-COPY
   o CELL + s STR:LEN + c CHUNK-USED!
   c o + CELL + s STR:LEN >str ;

\ Unmaps every chunk but the first and empties the first.
: DROP-LINES ( -- )
   LINES-NEWEST @ MATCH nullable
      none OF ENDOF
      some OF {: c:^ :}
         c CHUNK-OLDER {: o :}
         o NULLABLE:SOME? IF
            o LINES-NEWEST !
            c c CHUNK-SIZE ARENA-UNMAP
            RECURSE
         ELSE LINES-HEAD c CHUNK-USED! THEN ENDOF
   ;MATCH ;

private
: DUPLICATE-OPEN ( str str -- ) {: s:str t:str :}
   s" E-DUPLICATE-DEFINITION" OPEN
   96 EMIT1  s EMIT-STR  s" ` is already defined in this wordlist" EMIT-STR
   t AT  s" already defined" EMIT-STR ;
public

\ The name a u is already defined where it is defined again: the record stands
\ at t tu. It is written through its help, and the caller stops it.
: DUPLICATE ( str str -- )
   DUPLICATE-OPEN
   HELP  s" rename this word, or remove the earlier definition" EMIT-STR ;

\ DUPLICATE's record when the package's section named sec holds the name: a
\ package's names are one set across its sections.
: DUPLICATE-SECTION ( str str str -- ) {: s:str t:str sec:str :}
   s" E-DUPLICATE-DEFINITION" OPEN
   96 EMIT1  s EMIT-STR  s" ` is already defined in this package's " EMIT-STR
   sec EMIT-STR  s"  section" EMIT-STR
   t AT  s" already defined" EMIT-STR
   HELP  s" rename one of the two" EMIT-STR ;

\ DUPLICATE's record when the name defined again is one the type f fu generates.
: DUPLICATE-GENERATED ( str str str -- ) {: s:str t:str f:str :}
   s t DUPLICATE-OPEN
   s" generated by" NOTE  s" type `" EMIT-STR  f EMIT-STR  96 EMIT1
   HELP  s" rename this word, or the type `" EMIT-STR  f EMIT-STR
   s" `, which generates it" EMIT-STR ;

\ The does> clause of definer stem, named stem then suffix, takes a name
\ already defined: the record stands at t tu. It is written through its help,
\ and the caller stops it.
: CLAUSE-TAKEN ( str str str -- )
   {: stem:str sfx:str t:str :}
   s" E-DUPLICATE-DEFINITION" OPEN
   96 EMIT1  stem EMIT-STR  sfx EMIT-STR
   s" ` is already defined in this wordlist" EMIT-STR
   t AT  s" its clause's name is taken" EMIT-STR
   HELP  s" rename `" EMIT-STR  stem EMIT-STR
   s" `, or the word already named `" EMIT-STR
   stem EMIT-STR  sfx EMIT-STR  96 EMIT1 ;

\ A definition's second `does>`, the token given. It is written through its help, and
\ the caller stops it.
: DOES-TWICE ( str -- )
   s" E-DOES-TWICE" OPEN
   s" `does>` appears twice in one definition" EMIT-STR
   AT  s" second `does>`" EMIT-STR
   HELP  s" keep one `does>` per definition" EMIT-STR ;

\ The name a u would change a sealed package: the record stands at the source
\ token t tu, which is not a u when the name is generated. It is written
\ through its help, and the caller stops it.
: SEALED ( str str -- ) {: s:str t:str :}
   s" E-SEALED-PACKAGE" OPEN
   96 EMIT1  s EMIT-STR  96 EMIT1  s"  would change a sealed package" EMIT-STR
   t AT  s" sealed" EMIT-STR
   HELP
   s" put this in a package of your own: a sealed package takes no new words"
   EMIT-STR ;

\ The package name t tu that `using` takes holds a colon. It is written through
\ its help, and the caller stops it.
: USING-BAD-NAME ( str -- ) {: t:str :}
   s" E-USING-BAD-NAME" OPEN
   s" the package name `" EMIT-STR  t EMIT-STR  s" ` contains a colon" EMIT-STR
   t AT  s" not a package name" EMIT-STR
   HELP  s" use a top-level package, named without `:`" EMIT-STR ;

\ The `using` of the package name t tu would open more usings than may be open
\ at once. It is written through its help, and the caller stops it.
: USING-OVERFLOW ( str -- ) {: t:str :}
   s" E-USING-OVERFLOW" OPEN
   s" using `" EMIT-STR  t EMIT-STR
   s" ` opens more usings than may be open at once" EMIT-STR
   t AT  s" one using too many" EMIT-STR
   USE-MAX s" " LIMIT
   HELP  s" close a using with `;using` before opening another" EMIT-STR ;

\ The comment its opener t tu, a `(`, opens is never closed. It is written
\ through its help, and the caller stops it.
: UNCLOSED-COMMENT ( str -- ) {: t:str :}
   s" E-UNTERMINATED-COMMENT" OPEN
   s" the comment `" EMIT-STR  t EMIT-STR  s" ` opens is never closed" EMIT-STR
   t AT  s" the comment opens here" EMIT-STR
   HELP  s" close the comment with `)`" EMIT-STR ;

\ The `;using` token t tu has no open using to close. It is written through its
\ help, and the caller stops it.
: USING-UNBALANCED ( str -- ) {: t:str :}
   s" E-USING-UNBALANCED" OPEN
   96 EMIT1  t EMIT-STR  s" ` has no open using to close" EMIT-STR
   t AT  s" nothing to close" EMIT-STR
   HELP  s" remove this `" EMIT-STR  t EMIT-STR
   s" `, or open a using before it" EMIT-STR ;

\ The `;using` token t tu would close a using opened outside w wu, a package or
\ a file. It is written through its help, and the caller stops it.
: USING-OUTER ( str str -- ) {: t:str w:str :}
   s" E-USING-OUTER" OPEN
   96 EMIT1  t EMIT-STR  s" ` would close a using opened outside this " EMIT-STR
   w EMIT-STR
   t AT  s" using opened outside" EMIT-STR
   HELP  s" close each using in the " EMIT-STR  w EMIT-STR
   s"  that opens it" EMIT-STR ;

private
\ FILE! takes any path a tool names, so a long one is rejected here, after the
\ words that print a rejection. The record stands at the path where a source
\ holds it; one from a command line or the environment is in none.
: PATH-COPY ( str ^u8 -- n ) {: s:str d:^ :}
   s STR:LEN PATH-CAP > IF
      s" REJECTION:FILE!" s STR:LEN PATH-CAP PATH-RANGE
      s STR:DATA PLACES? IF  s AT  s" too long" EMIT-STR  THEN
      HELP  s" name the file by a path of at most " EMIT-STR
      PATH-CAP EMIT-U  s"  bytes" EMIT-STR
      EXIT-STATUS:REJECTED STOP
   THEN
   s STR:DATA d s STR:LEN COPY  s STR:LEN ;
: FILE-COPY ( str -- )
   FILE-BUF PATH-COPY FILE-U ! ;
public
: FILE! ( str -- )
   FILE-COPY  -1 NAMED ! ;
\ Places in the bytes of the file p pu name label a u; the files it loads are the program's.
: FILE-LABEL! ( str str -- ) {: s:str p:str :}
   s LABEL-NAME-BUF PATH-COPY LABEL-NAME-U !
   p LABEL-BUF PATH-COPY LABEL-U !
   -1 LABELED ! ;
\ Places in the bytes of the file being read name this file; the files it
\ loads are the program's, not the tool's own.
: LABEL! ( str -- )
   PATH$ FILE-LABEL! ;

private
\ The bytes of the labels PRESERVE-LABEL holds, innermost last: LABELS-U bytes
\ at LABELS-P, grown to fit. A save is found by its offset, since a nested
\ save may move them.
: LABELS-BASE ( -- ^u8 ) BLOCK LABELS-BASE-OFF + ;
: LABELS-P ( -- ^^u8 ) LABELS-P-OFF PTR-AT ;
: LABELS-CAP ( -- ^n ) LABELS-CAP-OFF CELL-AT ;
: LABELS-U ( -- ^n ) LABELS-U-OFF CELL-AT ;

: LABELS-PUSH ( str -- ) {: s:str :}
   LABELS-P @ LABELS-BASE LABELS-CAP @ LABELS-U @ s STR:LEN FIT  LABELS-CAP !  LABELS-P !
   s STR:DATA LABELS-P @ LABELS-U @ + s STR:LEN COPY
   LABELS-U @ s STR:LEN + LABELS-U ! ;

\ The label's bytes are saved; where they start, their lengths, LABELED and
\ NAMED stay on the stack for LABEL-RESTORE.
: LABEL-SAVE ( -- n n n n n n )
   LABELS-U @  FILE-BUF FILE-U @ >str LABELS-PUSH
   LABEL-BUF LABEL-U @ >str LABELS-PUSH
   LABEL-NAME$ LABELS-PUSH
   FILE-U @ LABEL-U @ LABEL-NAME-U @ LABELED @ NAMED @ ;

: LABEL-RESTORE ( n n n n n n -- )
   {: at:n fu:n lu:n nu:n on:n nm:n :}
   LABELS-P @ at + {: k:^ :}
   k FILE-BUF fu COPY  fu FILE-U !
   k fu + LABEL-BUF lu COPY  lu LABEL-U !
   k fu + lu + LABEL-NAME-BUF nu COPY  nu LABEL-NAME-U !
   on LABELED !  nm NAMED !  at LABELS-U ! ;
public

\ Runs q, then puts back the label it found, on a throw too.
: PRESERVE-LABEL ( [ -- ] -- ) {: q :}
   LABEL-SAVE  q catch {: rc:n :}
   LABEL-RESTORE  rc 0 <> IF rc throw THEN ;

\ Runs q with a u as the token the reader walking the subject is on, then puts
\ back the one it found, on a throw too.
: READING ( R str [ R -- S ] -- S ) {: s:str q :}
   READER-A @ READER-U @ {: was:^ wu:n :}
   s STR:DATA READER-A !  s STR:LEN READER-U !
   q [: was READER-A !  wu READER-U ! ;] finally ;

private
\ Unmaps the room of c bytes at p unless it is the first room f or none.
: ROOM-FREE ( ^u8 ^u8 n -- ) {: p:^ f:^ c:n :}
   c 0=  p f =  or IF EXIT THEN
   p c ARENA-UNMAP ;
public

\ Sends the task's capture, unmaps the rooms it grew and zeroes the block's
\ cells, so none names an unmapped room; TASK calls it as each activation ends.
: FREE ( -- )
   RELEASE
   TEXT-P @ TEXT-BASE TEXT-CAP @ ROOM-FREE
   HELD-P @ HELD-BASE HELD-CAP @ ROOM-FREE
   SAVED-P @ SAVED-BASE SAVED-CAP @ ROOM-FREE
   PENDING-UNMAP
   LABELS-P @ LABELS-BASE LABELS-CAP @ ROOM-FREE
   BLOCK CELLS-BYTES >span ARENA-ZERO ;
;package
