\ pty-harness.f - the pseudo-terminal harness the engine's PTY suites drive: a
\ child engine on the other side of a terminal (the pair from src/lib/pty.f),
\ read into one buffer a suite makes claims about.
\ STORAGE CLASS. PROCESS-WIDE: one child and one wait at a time; SPAWN-ON-PTY
\ rejects a second pair while one is open. The reading words take a descriptor,
\ so the same buffer also serves a suite's pipe children. The watches are heap
\ vectors made at the first WATCH+, which a build leaves out.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/type/deftype.f
require src/lib/process.f
require src/lib/fd-lock.f
require src/lib/pty.f
require src/lib/time.f
require src/lib/fd.f
require src/lib/heap.f
require src/lib/vector.f

package PTY-HARNESS
public

DEFTYPE WATCH                      \ a registered never-seen needle

private

10 constant POLL-MS                \ one poll blocks at most this long
60000000000 constant WAIT-NS       \ 60 s: one wait gives up after this long
$4000 constant BUF-CAP
$200 constant TAIL-KEEP            \ bytes kept when a full buffer is compacted
10 constant LF

create RBUF BUF-CAP SCRATCH-ALLOT
create PTYNAME PTY:SLAVE-PATH-CAP SCRATCH-ALLOT
create OUTB 1 SCRATCH-ALLOT        \ the one byte SEND-BYTE and SEND-LINE write
create PATH-BUF PATH-CAP SCRATCH-ALLOT \ the path the spawn transaction execs
\ A watch's needle: where its bytes start in NEEDLE-TEXT, how many, and
\ whether the reads have shown them.
STRUCTURE needle DERIVE addr
   FIELD from n
   FIELD len n
   FIELD seen bool
;STRUCTURE

TYPED-VARIABLE NEEDLES-VEC ^VEC:vector<needle> SCRATCH-ONLY  \ one per watch, in WATCH+ order
TYPED-VARIABLE NEEDLE-TEXT-VEC ^VEC:vector<u8> SCRATCH-ONLY \ every needle's bytes, in that order

SCRATCH-VARIABLE RN                \ bytes in RBUF
SCRATCH-VARIABLE WEND              \ end of the window an absence claim reads; 0 with no barrier
SCRATCH-VARIABLE MFD               \ the master plus one; 0 with no child
SCRATCH-VARIABLE SFD               \ the slave plus one; 0 but between opening it and the spawn
SCRATCH-VARIABLE KID               \ the pty child; 0 with no child
SCRATCH-VARIABLE PATH-U


: NEEDLES ( -- ^VEC:vector<needle> )
   NEEDLES-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] needle VEC:NEW NEEDLES-VEC ! then
   NEEDLES-VEC @ ;


: NEEDLE-TEXT ( -- ^VEC:vector<u8> )
   NEEDLE-TEXT-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NEEDLE-TEXT-VEC ! then
   NEEDLE-TEXT-VEC @ ;


\ The watches registered; a read before the first WATCH+ makes no vector.
: WATCH-N ( -- n )
   NEEDLES-VEC @ NULL-PTR = if 0 exit then
   NEEDLES VEC:COUNT ;


: NEEDLE$ ( ^needle -- str ) {: r:^ :}
   NEEDLE-TEXT 0 VEC:AT r NEEDLE-FROM @ +  r NEEDLE-LEN @ >str ;


\ Where a needle that straddles the append could start: the new bytes plus the
\ tail of the old ones a match could have begun in.
: SCAN-START ( n ^needle -- n ) {: old:n r:^ :}
   old  r NEEDLE-LEN @ 1 -  - dup 0 < if drop 0 then ;


: SCAN-ONE ( n n -- ) {: old:n w:n :}
   NEEDLES w VEC:AT {: r:^ :}
   r NEEDLE-SEEN @ if exit then
   old r SCAN-START {: from:n :}
   RBUF from +  RN @ from - >str  r NEEDLE$ STR:CONTAINS? if true r NEEDLE-SEEN ! then ;


\ Every watched needle is asked of the bytes appended since `old`, so the fact
\ outlives the compaction that will drop them.
: SCAN-WATCHES ( n -- ) {: old:n :}
   WATCH-N 0 ?do old i SCAN-ONE loop ;


\ A full buffer keeps its tail rather than dropping everything: a marker split
\ across the compaction survives whole in what is kept, and every older byte has
\ already been searched and offered to every watch. The barrier window retires
\ with the dropped bytes, so a claim behind it is rejected rather than answered
\ from a buffer that lost the evidence.
: KEEP-TAIL! ( -- )
   RN @ BUF-CAP TAIL-KEEP - < if exit then
   RBUF RN @ TAIL-KEEP - +  RBUF TAIL-KEEP BYTE-COPY
   TAIL-KEEP RN !
   0 WEND ! ;


\ The slave is opened here, never by PTY:OPEN: it must never become this
\ process's controlling terminal, and it is the child's to hold from the spawn on.
: OPEN-SLAVE ( -- )
   PTYNAME PTY:PTY-OPEN-FLAGS 0 open {: s:n :}
   s 0 < if E-PTY-OPEN throw then
   s 1+ SFD ! ;


: OPEN-MASTER-HELD ( -- )
   PTYNAME PTY:SLAVE-PATH-CAP PTY:OPEN drop PTY:MASTER>N {: m:n :}
   m 1+ MFD !
   m >FD FD:FD-CLOEXEC! ;


: OPEN-PAIR ( -- )
   [: OPEN-MASTER-HELD ;] FD-LOCK:WITH
   OPEN-SLAVE ;


: CLOSE-FD! ( ^n -- ) {: slot:^ :}
   slot @ 0= if exit then
   slot @ 1- close
   0 slot ! ;

public

: BUF$ ( -- str )
   RBUF RN @ >str ;


\ Clearing retires the barrier with it: the bytes a claim would have read are
\ gone. A watch fact is not cleared - it is what survives this.
: BUF-CLEAR ( -- )
   0 RN !
   0 WEND ! ;


private

\ Write room after the bytes, compacted first so the span is never empty; the
\ writer hands back what it wrote with TOOK.
: ROOM ( -- SPAN:span<u8> )
   KEEP-TAIL!
   RBUF RN @ +  BUF-CAP RN @ - SPAN:MAKE ;


\ The count is what the writer wrote into ROOM: never negative, never past the
\ room, so the cursor never moves back or past the buffer.
: TOOK ( n -- ) {: got:n :}
   RN @ {: old:n :}
   got 0 < got BUF-CAP old - > or if E-PTY-CAPACITY throw then
   old got + RN !
   old SCAN-WATCHES ;


: READ-CHUNK ( fd -- n ) {: f:fd :}
   f FD>N ROOM read {: got:n :}
   got 0 > if got TOOK then
   got ;

public

\ Bytes a reader this module does not own read, appended after ROOM's
\ compaction, which leaves room for more than TAIL-KEEP bytes.
: APPEND ( str -- ) {: s:str :}
   ROOM SPAN:$ {: room:str :}
   s STR:LEN room STR:LEN > if E-PTY-CAPACITY throw then
   s STR:DATA room STR:DATA s STR:LEN BYTE-COPY
   s STR:LEN TOOK ;


\ One poll and, when the descriptor has bytes, one read: above zero for bytes
\ appended, 0 for a quiet poll (an errno included), below zero once the far side
\ is gone - a ready descriptor that reads nothing is the hang-up.
: READ-STEP ( fd -- n ) {: f:fd :}
   f POLL-MS >MS PROCESS:POLL-IN COUNT>N 0 <= if 0 exit then
   f READ-CHUNK 0 > if 1 exit then
   -1 ;


\ A pipe hands over what the writer has flushed, not what it will write. Read to
\ the far end's close, so a child that answers in pieces is never truncated into
\ a wrong verdict by one short read.
: READ-TO-EOF ( fd -- ) {: f:fd :}
   begin f READ-CHUNK 0 > while repeat ;


\ A short write is an error, never a silent truncation.
: WRITE-ALL ( fd str -- ) {: f:fd s:str :}
   f FD>N s write s STR:LEN <> if E-PTY-IO throw then ;


: WRITE-BYTE ( fd n -- ) {: f:fd c:n :}
   c >U8 OUTB c!
   f OUTB 1 >str WRITE-ALL ;


: WRITE-LINE ( fd str -- ) {: f:fd s:str :}
   f s WRITE-ALL
   f LF WRITE-BYTE ;


: MASTER-FD ( -- fd )
   MFD @ 1- >FD ;


: CHILD-PID ( -- pid )
   KID @ >PID ;


: SEND ( str -- ) {: s:str :}
   MASTER-FD s WRITE-ALL ;


: SEND-LINE ( str -- ) {: s:str :}
   MASTER-FD s WRITE-LINE ;


: SEND-BYTE ( n -- ) {: c:n :}
   MASTER-FD c WRITE-BYTE ;


: CLOSE-MASTER ( -- )
   MFD CLOSE-FD! ;


private

: DRAIN-TO-HANGUP ( -- )
   begin MASTER-FD READ-STEP 0 >= while repeat ;

public

\ Reap the pty child. A child on a terminal nobody reads blocks in write() once
\ the terminal's buffer fills, so the master is read to the hang-up before the
\ wait.
: REAP ( -- PROCESS:ending )
   CHILD-PID PID>N 0 <= if E-PTY-IO throw then
   DRAIN-TO-HANGUP
   CHILD-PID PROCESS:WAIT PROCESS:STATUS>ENDING
   0 KID ! ;


private

\ The transaction below cannot read a local, so the path it execs travels
\ through storage.
: STORE-PATH ( str -- ) {: s:str :}
   s STR:LEN PATH-CAP > if E-PTY-CAPACITY throw then
   s STR:DATA PATH-BUF s STR:LEN BYTE-COPY
   s STR:LEN PATH-U ! ;


: SLAVE-FD ( -- fd )
   SFD @ 1- >FD ;


\ Open the pair and start the child on its slave. Every throw here leaves both
\ ends to the abort path: the child owns the slave only once the spawn returned.
: SPAWN-BUILD ( -- )
   OPEN-PAIR
   PATH-BUF PATH-U @ >str SLAVE-FD SLAVE-FD SLAVE-FD PROCESS:SPAWN-IO PID>N KID !
   KID @ 0 <= if E-PTY-IO throw then
   SFD CLOSE-FD! ;


\ Close what the build opened and forget the child it never started, so the next
\ spawn opens its own pair instead of being rejected over a dead one.
: SPAWN-CLEAN ( -- )
   SFD CLOSE-FD!
   MFD CLOSE-FD!
   0 KID ! ;

public

\ Open a pseudo-terminal pair, start the executable with the slave as its whole
\ terminal - input, output and diagnostics - and keep the master. The slave is
\ closed here: the child holds the only copies, so its exit hangs the master up.
\ A failed spawn throws what failed and leaves nothing open.
: SPAWN-ON-PTY ( str -- )
   MFD @ 0<> if E-PTY-IO throw then
   STORE-PATH
   [: SPAWN-BUILD ;] catch dup 0 <> if
      SPAWN-CLEAN
      throw
   then
   drop
   BUF-CLEAR ;


\ Offset of the first occurrence at or after `from` in the bytes read so far,
\ or -1.
: FIND-FROM ( n str -- n ) {: from:n s:str :}
   from 0 < from RN @ > or if -1 exit then
   RBUF from +  RN @ from - >str  s STR:FIND-SUB MATCH option
     none OF -1 ENDOF
     some OF IDX>N from + ENDOF
   ;MATCH ;


: IN-BUF? ( str -- bool ) {: s:str :}
   RBUF RN @ >str s STR:CONTAINS? ;


\ Offset of the tail at or after the END of the first head, or -1: the two
\ markers in that order, which is what tells a prompt the child printed after its
\ answer from one the line editor redrew before it. An empty head puts the tail
\ anywhere.
: FIND-AFTER ( str str -- n ) {: hs:str ts:str :}
   0 hs FIND-FROM {: at:n :}
   at 0 < if -1 exit then
   at hs STR:LEN + ts FIND-FROM ;


: AFTER? ( str str -- bool )
   FIND-AFTER 0 >= ;


private

\ Read until the quotation holds; a hang-up or the deadline answers its last
\ answer.
: WAIT-UNTIL ( [ -- bool ] -- bool )
   TIME:MONO-NS WAIT-NS + {: end:n :}
   begin
      dup execute if drop true exit then
      MASTER-FD READ-STEP 0 < if execute exit then
      TIME:MONO-NS end > if execute exit then
   again ;

public

\ The editor redraws "🐍> " per key, so only a prompt after the answer shows
\ the child raw again; a ^D sent before it is read cooked and dropped as a NUL.
: WAIT-AFTER ( str str -- bool ) {: hs:str ts:str :}
   [: hs ts AFTER? ;] WAIT-UNTIL ;


\ The text anywhere: an empty head puts the tail anywhere.
: WAIT-FOR ( str -- bool ) {: s:str :}
   s" " s WAIT-AFTER ;


\ The answer is the line just before the editor redraws its prompt: neither
\ the echo nor the line's own output can end there.
: WAIT-ANSWER ( -- bool )
   s\"  ok\r\n\r\x1B[K🐍> " {: s:str :}
   [: s IN-BUF?  s\" ?\r\n\r\x1B[K🐍> " IN-BUF? or ;]
   WAIT-UNTIL
   s IN-BUF? and ;


\ Wait for a marker and close an absence claim's window at its end. The marker
\ has to be one the child prints PAST the point where the rejected text could
\ have appeared. The window retires before the wait, so a wait the child hangs
\ up on leaves none, and the claim behind it is rejected as well.
: WAIT-BARRIER ( str -- bool ) {: s:str :}
   0 WEND !
   s WAIT-FOR 0= if false exit then
   0 s FIND-FROM {: at:n :}
   at 0 < if false exit then
   at s STR:LEN + WEND !
   true ;


\ An absence claim reads the window a barrier closed, never the whole buffer, so
\ it reads the child's answer instead of a buffer that is merely still empty.
\ With no window there is no claim and the answer is false.
: WINDOW-ABSENT? ( str -- bool ) {: s:str :}
   WEND @ 0= if false exit then
   RBUF WEND @ >str s STR:CONTAINS? 0= ;


\ Register a needle the reads from here on are asked about. The fact survives
\ every compaction and every BUF-CLEAR, which is what a negative claim over a
\ whole run needs; a match that straddles the registration point counts as seen,
\ so the fact can only reject a claim, never grant one wrongly.
: WATCH+ ( str -- watch ) {: s:str :}
   s STR:LEN 0= if E-PTY-CAPACITY throw then
   WATCH-N {: w:n :}
   NEEDLE-TEXT VEC:COUNT {: from:n :}
   s NEEDLE-TEXT VEC:APPEND
   NEEDLES VEC:PUSH {: r:^ :}
   from r NEEDLE-FROM !
   s STR:LEN r NEEDLE-LEN !
   false r NEEDLE-SEEN !
   w >WATCH ;


: NEVER-SEEN? ( watch -- bool ) {: h:watch :}
   h WATCH>N {: w:n :}
   w 0 < w WATCH-N >= or if E-PTY-CAPACITY throw then
   NEEDLES w VEC:AT NEEDLE-SEEN @ 0= ;


: WATCH-RESET ( -- )
   WATCH-N 0= if exit then
   NEEDLES 0 VEC:RESIZE
   NEEDLE-TEXT 0 VEC:RESIZE ;

;package
