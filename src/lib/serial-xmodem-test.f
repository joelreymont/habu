\ serial-xmodem-test.f - package SERIAL-XMODEM over pseudoterminal pairs, in one
\ process: the transfer runs in a task on the slave, the main task is the peer
\ at the master and builds every packet with TEST-XMODEM.
\ No case depends on how soon a side wakes. A window is TIME:FOREVER unless the
\ case wants it to end, and then no answer of the peer has to arrive within it:
\ every repeat and limit is counted in bytes. The task closes the slave as it ends,
\ so a peer left waiting reads the end of the line instead of hanging.
\ Run: bin/hb --load src/lib/serial-xmodem-test.f

\ Off on Windows: its peer is a pseudoterminal, which only POSIX has.
HB-TARGET-WINDOWS? 0= [if]
require src/lib/error.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/test/xmodem-frame.f
require src/lib/adt/result.f
require src/lib/string.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/pty.f
require src/lib/serial.f
require src/lib/xmodem.f
require src/lib/serial-xmodem.f
require src/lib/time.f

package SERIAL-XMODEM-TEST
private
using TEST-XMODEM

CAST: BLEN>N ( NUMBER:byte-len -- n )

115200 constant SPEED
20 constant SHORT-MS               \ a window the case wants to end
100 constant QUIET-MS              \ ends a bad packet; one write arrives whole
10 constant MAX-TRIES
4 constant ROUNDS

\ A transfer's result as one number: the bytes completed, or one of these.
-1 constant R-TIMEOUT
-2 constant R-CLOSED
-3 constant R-CANCELLED
-4 constant R-RETRIES
-5 constant R-CAPACITY
-100 constant R-FAILED             \ less the errno

\ One pair, the transfer its task runs and what the transfer left. The task
\ owns the record while it runs, except that the peer sets `hung`.
STRUCTURE line DERIVE addr
   FIELD master PTY:master
   FIELD hung bool                 \ the peer closed the master
   FIELD handle SERIAL:handle
   FIELD session SERIAL-XMODEM:session
   FIELD control-wait ms
   FIELD receive-wait ms
   FIELD total ms
   FIELD block n
   FIELD maximum n
   FIELD source ^VEC:vector<u8>
   FIELD output ^VEC:vector<u8>
   FIELD kept ^VEC:vector<u8>      \ every RECEIVE's output, joined
   FIELD results ^VEC:vector<n>
;STRUCTURE

2 TYPED-BUFFER LINES line
variable CURRENT                   \ the line the peer's words speak on
create PATH PTY:SLAVE-PATH-CAP allot
TYPED-VARIABLE SAID ^VEC:vector<u8>
TYPED-VARIABLE HEARD ^VEC:vector<u8>
TYPED-VARIABLE DATA ^VEC:vector<u8>

TASK:MIN-STACK TASK:TASK TASK0
TASK:MIN-STACK TASK:TASK TASK1

: LINE ( -- ^line ) CURRENT @ LINES ;

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

: EMPTY ( ^VEC:vector<u8> -- ^VEC:vector<u8> ) dup 0 VEC:RESIZE ;

\ ---- the transfer's side: a task asserts nothing, it records ----------------

: RESULT>N ( SERIAL-XMODEM:transfer-result -- n )
   MATCH SERIAL-XMODEM:transfer-result
      completed OF BLEN>N ENDOF
      timeout OF R-TIMEOUT ENDOF
      closed OF R-CLOSED ENDOF
      failed OF SERIAL:ERRNO>N R-FAILED swap - ENDOF
      cancelled OF R-CANCELLED ENDOF
      retry-limit OF R-RETRIES ENDOF
      capacity OF R-CAPACITY ENDOF
   ;MATCH ;

: RECORD ( SERIAL-XMODEM:transfer-result ^line -- )
   {: line:^ :}
   RESULT>N line LINE-RESULTS @ VEC:PUSH ! ;

: SEND ( ^line -- )
   {: line:^ :}
   line LINE-SOURCE @ VEC:BYTES line LINE-BLOCK @ XMODEM:BLOCK
   line LINE-TOTAL @ line LINE-SESSION SERIAL-XMODEM:SEND
   line RECORD ;

: RECEIVE ( ^line -- )
   {: line:^ :}
   line LINE-MAXIMUM @ XMODEM:BYTES line LINE-OUTPUT @
   line LINE-TOTAL @ line LINE-SESSION SERIAL-XMODEM:RECEIVE
   line RECORD
   line LINE-OUTPUT @ VEC:BYTES line LINE-KEPT @ VEC:APPEND ;

: INIT ( ^line -- )
   {: line:^ :}
   line LINE-HANDLE @ line LINE-CONTROL-WAIT @ line LINE-RECEIVE-WAIT @
   line LINE-SESSION SERIAL-XMODEM:INIT ;

: CLOSE ( ^line -- )
   LINE-HANDLE @ SERIAL:CLOSE MATCH SERIAL:status
      ok OF ENDOF
      failed OF SERIAL:ERRNO>N throw ENDOF
   ;MATCH ;

\ Runs the transfers on one session and answers the join with their throw code.
: WORK ( ^line [ ^line -- ] -- )
   {: line:^ transfers :}
   [: line INIT line transfers execute ;] catch {: rc:n :}
   line LINE-SESSION SERIAL-XMODEM:DISPOSE
   line CLOSE
   rc TASK:RETURN ;

: SENDING ( ^line -- ) [: SEND ;] WORK ;
: RECEIVING ( ^line -- ) [: RECEIVE ;] WORK ;
: SENDING-TWICE ( ^line -- ) [: dup SEND SEND ;] WORK ;

: BOTH-WAYS ( ^line -- )
   {: line:^ :}
   line SEND line RECEIVE
   1024 line LINE-BLOCK !
   line SEND line RECEIVE ;

: REUSING ( ^line -- ) [: BOTH-WAYS ;] WORK ;

\ Each round sends the one source byte, one higher each time.
: TRADE ( ^line -- )
   {: line:^ :}
   ROUNDS 0 do
      line SEND line RECEIVE
      line LINE-SOURCE @ 0 VEC:AT {: p :}
      p c@ 1+ >U8 p c!
   loop ;

: TRADING ( ^line -- ) [: TRADE ;] WORK ;

\ ---- the line and its ends --------------------------------------------------

: OPENED ( SERIAL:open-result -- SERIAL:handle )
   MATCH SERIAL:open-result
      opened OF ENDOF
      failed OF SERIAL:ERRNO>N throw ENDOF
      unsupported OF E-PROC-OUTPUT throw ENDOF
   ;MATCH ;

\ A new pair on the current line, every window without end.
: LAY ( -- )
   LINE {: line:^ :}
   PATH PTY:SLAVE-PATH-CAP PTY:OPEN {: m:PTY:master len:n :}
   m line LINE-MASTER !  false line LINE-HUNG !
   PATH len >str SPEED SERIAL:BAUD SERIAL:OPEN8N1 OPENED line LINE-HANDLE !
   TIME:FOREVER line LINE-CONTROL-WAIT !
   TIME:FOREVER line LINE-RECEIVE-WAIT !
   TIME:FOREVER line LINE-TOTAL !
   128 line LINE-BLOCK !  65536 line LINE-MAXIMUM !
   s" payload" line LINE-SOURCE @ EMPTY VEC:APPEND
   line LINE-KEPT @ 0 VEC:RESIZE
   line LINE-RESULTS @ 0 VEC:RESIZE ;

: HANG-UP ( -- )
   LINE LINE-HUNG @ if exit then
   true LINE LINE-HUNG !
   LINE LINE-MASTER @ PTY:CLOSE ;

\ ---- the peer's side --------------------------------------------------------

\ A peer whose expectation failed throws, for its next wait could not end.
: MUST ( bool -- )
   dup TTRUE 0= if E-PROC-OUTPUT throw then ;

: SAY$ ( str -- ) LINE LINE-MASTER @ swap PTY:WRITE ;

: SAY ( n -- ) SAID @ EMPTY PUT  SAID @ VEC:BYTES SAY$ ;

: HEAR-CHUNK ( n -- )
   {: size:n :}
   LINE LINE-MASTER @ HEARD @ size TIME:FOREVER PTY:READ
   0= if E-PTY-IO throw then ;

\ Compared as it arrives, so a shorter answer fails here instead of hanging.
: HEAR$ ( str -- )
   {: want:str :}
   HEARD @ EMPTY {: v:^ :}
   begin v VEC:COUNT want STR:LEN < while
      want STR:LEN v VEC:COUNT - HEAR-CHUNK
      want v VEC:BYTES STR:STARTS-WITH? MUST
   repeat ;

: HEAR-BYTE ( -- n )
   HEARD @ EMPTY drop  1 HEAR-CHUNK
   HEARD @ 0 VEC:AT c@ ;

: HEAR ( n -- )
   {: want:n :}
   HEAR-BYTE {: got:n :}
   got want T=
   got want <> if E-PROC-OUTPUT throw then ;

: HEAR-TIMES ( n n -- )
   {: want:n times:n :}
   times 0 do want HEAR loop ;

: HEAR-CANCEL ( -- ) CAN 3 HEAR-TIMES ;

: FRAME$ ( str n n bool -- str )
   SAID @ EMPTY FRAME+  SAID @ VEC:BYTES ;

: SAY-FRAME ( str n n bool -- ) FRAME$ SAY$ ;

: HEAR-FRAME ( str n n bool -- ) FRAME$ HEAR$ ;

\ The line's end: the task closed the slave and left nothing unread. Linux's
\ read of such a master fails, and Darwin's answers no bytes.
: HEAR-END ( -- )
   LINE LINE-HUNG @ if exit then
   HEARD @ EMPTY drop
   [: LINE LINE-MASTER @ HEARD @ 1 TIME:FOREVER PTY:READ drop ;] catch {: rc:n :}
   rc 0= rc E-PTY-IO = or TTRUE
   HEARD @ VEC:COUNT 0 T= ;

: PAYLOAD$ ( -- str ) s" payload" ;

: COUNTING ( n -- str ) DATA @ EMPTY COUNTING+  DATA @ VEC:BYTES ;

\ A block holding no control byte, for a case that cuts or repeats a packet.
: PLAIN$ ( -- str )
   DATA @ EMPTY {: v:^ :}
   128 0 do [char] 0 i 64 mod + v PUT loop
   v VEC:BYTES ;

\ n bytes of one value.
: FILLED ( n n -- str )
   {: value:n size:n :}
   DATA @ EMPTY {: v:^ :}
   size 0 ?do value v PUT loop
   v VEC:BYTES ;

\ ---- one case ---------------------------------------------------------------

: JOINED ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

\ Runs the peer to its end. One that fails hangs up, which ends the transfer.
: PLAY ( [ -- ] -- )
   {: peer :}
   [: peer execute HEAR-END ;] catch {: rc:n :}
   rc 0 T=
   HANG-UP ;

: EXCHANGE ( [ -- ] [ ^line -- ] -- )
   {: peer transfer :}
   LINE transfer TASK0 TASK:ACTIVATE-WITH
   peer PLAY
   TASK0 JOINED ;

: WANT-RESULT ( n n -- )
   {: want:n at:n :}
   LINE LINE-RESULTS @ {: v:^ :}
   at v VEC:COUNT < if v at VEC:AT @ want T= else T-FAIL then ;

: WANT ( n -- )
   0 WANT-RESULT  LINE LINE-RESULTS @ VEC:COUNT 1 T= ;

: WANT-KEPT ( str -- )
   LINE LINE-KEPT @ VEC:BYTES STR:= TTRUE ;

\ ---- the peer receives ------------------------------------------------------

: TAKE-EOT ( -- ) EOT HEAR  ACK SAY ;

: TAKE-PAYLOAD ( -- )
   PAYLOAD$ 1 128 true HEAR-FRAME ;

\ The source's nth block, short at its end.
: BLOCK$ ( n n -- str )
   {: at:n block:n :}
   LINE LINE-SOURCE @ VEC:BYTES {: s:str :}
   s STR:DATA at block * +  s STR:LEN at block * - block min  >str ;

: TAKE-SOURCE ( n bool -- )
   {: block:n crc:bool :}
   crc if REQUEST-CRC else NAK then SAY
   LINE LINE-SOURCE @ VEC:COUNT block 1- + block / 0 ?do
      i block BLOCK$  i 1+ $FF and block crc HEAR-FRAME
      ACK SAY
   loop
   TAKE-EOT ;

\ The source bytes, the block SEND is asked for and the one the peer wants.
: SEND-CASE ( n n n bool -- )
   {: size:n asked:n block:n crc:bool :}
   LAY
   asked LINE LINE-BLOCK !
   size COUNTING LINE LINE-SOURCE @ EMPTY VEC:APPEND
   [: block crc TAKE-SOURCE ;] ['] SENDING EXCHANGE
   size WANT ;

: SEND-CASES ( -- )
   s" SEND: 128-byte CRC packets, the last one padded" T-LABEL
   259 128 128 true SEND-CASE
   s" SEND: 1024-byte CRC packets, the last one padded" T-LABEL
   2051 1024 1024 true SEND-CASE
   s" SEND: a source that fills its packet adds no other" T-LABEL
   1024 1024 1024 true SEND-CASE
   s" SEND: a NAK asks for checksums, in 128-byte packets only" T-LABEL
   260 1024 128 false SEND-CASE
   s" SEND: an empty source is an EOT alone" T-LABEL
   0 128 128 true SEND-CASE
   s" SEND: the sequence wraps after 255" T-LABEL
   128 257 * 128 128 true SEND-CASE ;

: RESEND-PEER ( -- )
   REQUEST-CRC SAY
   TAKE-PAYLOAD  NAK SAY
   TAKE-PAYLOAD  CAN SAY ACK SAY
   EOT HEAR  NAK SAY
   TAKE-EOT ;

: RESEND-CASE ( -- )
   s" SEND: a NAK repeats a packet or the EOT, and one CAN cancels nothing" T-LABEL
   LAY ['] RESEND-PEER ['] SENDING EXCHANGE
   7 WANT ;

: CANCEL ( -- ) CAN SAY CAN SAY  ACK HEAR ;

: CANCEL-CASES ( -- )
   s" SEND: two CANs before the first packet cancel and are ACKed" T-LABEL
   LAY ['] CANCEL ['] SENDING EXCHANGE
   R-CANCELLED WANT

   s" SEND: ... and so do two in a packet's answer" T-LABEL
   LAY [: REQUEST-CRC SAY TAKE-PAYLOAD CANCEL ;] ['] SENDING EXCHANGE
   R-CANCELLED WANT ;

: REJECT-PEER ( -- )
   REQUEST-CRC SAY
   MAX-TRIES 0 do TAKE-PAYLOAD NAK SAY loop
   HEAR-CANCEL ;

: UNANSWERED-PEER ( -- )
   REQUEST-CRC SAY
   MAX-TRIES 0 do TAKE-PAYLOAD loop
   HEAR-CANCEL ;

: NO-EOT-ACK-PEER ( -- )
   REQUEST-CRC SAY
   EOT MAX-TRIES HEAR-TIMES
   HEAR-CANCEL ;

\ The receive wait has no end, so only the control wait can end these.
: UNANSWERED-CASES ( n -- )
   >MS {: wait:ms :}
   s" SEND: an unanswered packet is repeated unchanged to the limit" T-LABEL
   LAY wait LINE LINE-CONTROL-WAIT !
   ['] UNANSWERED-PEER ['] SENDING EXCHANGE
   R-RETRIES WANT

   s" SEND: ... and so is an unanswered EOT" T-LABEL
   LAY wait LINE LINE-CONTROL-WAIT !
   LINE LINE-SOURCE @ 0 VEC:RESIZE
   ['] NO-EOT-ACK-PEER ['] SENDING EXCHANGE
   R-RETRIES WANT ;

: LIMIT-CASES ( -- )
   s" SEND: the tenth NAK of a packet ends the transfer" T-LABEL
   LAY ['] REJECT-PEER ['] SENDING EXCHANGE
   R-RETRIES WANT
   SHORT-MS UNANSWERED-CASES  0 UNANSWERED-CASES ;

: SEND-SILENT-CASE ( n -- )
   >MS {: total:ms :}
   s" SEND: a silent peer ends the transfer at its deadline" T-LABEL
   LAY total LINE LINE-TOTAL !
   ['] HEAR-CANCEL ['] SENDING EXCHANGE
   R-TIMEOUT WANT ;

\ The task may close the slave at any moment: Linux then drops the bytes and
\ Darwin's write fails.
: SAY-LATE ( str -- )
   {: s:str :}
   [: s SAY$ ;] catch {: rc:n :}
   rc 0= rc E-PTY-IO = or MUST ;

\ One byte a millisecond until the transfer ends.
: NOISE ( -- )
   begin TASK0 TASK:DONE? 0= while
      s" x" SAY-LATE  1 >MS TASK:SLEEP
   repeat ;

: SEND-NOISE-CASE ( -- )
   s" SEND: noise does not move the deadline" T-LABEL
   LAY SHORT-MS >MS LINE LINE-TOTAL !
   [: NOISE HEAR-CANCEL ;] ['] SENDING EXCHANGE
   R-TIMEOUT WANT ;

: AWAIT-HANGUP ( -- )
   LINE LINE-HANDLE @ HEARD @ EMPTY 1 SERIAL:BYTES TIME:FOREVER SERIAL:READ
   MATCH SERIAL:io-result
      transferred OF drop T-FAIL ENDOF
      timeout OF T-FAIL ENDOF
      closed OF ENDOF
      failed OF SERIAL:ERRNO>N 0 T= ENDOF
   ;MATCH ;

: PASSED-CLOSED-CASE ( -- )
   s" SEND: a passed deadline still meets a line that hung up" T-LABEL
   LAY 0 >MS LINE LINE-TOTAL !
   HANG-UP AWAIT-HANGUP
   [: ;] ['] SENDING EXCHANGE
   R-CLOSED WANT ;

: SEND-END-CASES ( -- )
   SHORT-MS SEND-SILENT-CASE  0 SEND-SILENT-CASE
   SEND-NOISE-CASE
   s" SEND: a peer that hangs up closes the transfer" T-LABEL
   LAY ['] HANG-UP ['] SENDING EXCHANGE
   R-CLOSED WANT
   PASSED-CLOSED-CASE ;

\ ---- the peer sends ---------------------------------------------------------

: GIVE-EOT ( -- ) EOT SAY  ACK HEAR ;

: GIVE ( str n n bool -- ) SAY-FRAME ACK HEAR ;

\ Hears the request, or the whole cancel in its place, and answers whether it
\ was the request. A deadline still to come may pass inside the wait to write
\ the request, and AIO then ends that wait timed out, the line ready or not.
: ASKED? ( -- bool )
   HEAR-BYTE {: got:n :}
   got CAN = if CAN 2 HEAR-TIMES false exit then
   got REQUEST-CRC T=  true ;

: RECEIVE-SHORT-CASE ( -- )
   s" RECEIVE: a silent peer ends the transfer at its deadline" T-LABEL
   LAY SHORT-MS >MS LINE LINE-TOTAL !
   [: ASKED? if HEAR-CANCEL then ;] ['] RECEIVING EXCHANGE
   R-TIMEOUT WANT  s" " WANT-KEPT ;

: RECEIVE-PASSED-CASE ( -- )
   s" RECEIVE: a silent peer is asked once at a passed deadline" T-LABEL
   LAY 0 >MS LINE LINE-TOTAL !
   [: REQUEST-CRC HEAR HEAR-CANCEL ;] ['] RECEIVING EXCHANGE
   R-TIMEOUT WANT  s" " WANT-KEPT ;

: SAY-PART ( str n n -- )
   {: s:str from:n to:n :}
   s STR:DATA from + to from - >str SAY$ ;

\ Whether the transfer has read every byte said: Linux's poll of the slave
\ first delivers what the line still holds.
: TAKEN? ( -- bool )
   LINE LINE-HANDLE @ SERIAL:HANDLE>N >FD AIO:READABLE 0 >MS AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop false ENDOF
      timed-out OF true ENDOF
      rejected OF throw ENDOF
   ;MATCH ;

: AWAIT-TAKEN ( -- ) [: TAKEN? ;] TEST-WAIT:POLL ;

: FRAGMENTS-PEER ( -- )
   REQUEST-CRC HEAR
   1024 COUNTING 1 1024 true FRAME$ {: frame:str :}
   frame 0 1 SAY-PART  AWAIT-TAKEN
   frame 1 4 SAY-PART  AWAIT-TAKEN
   frame 4 19 SAY-PART  AWAIT-TAKEN
   frame 19 frame STR:LEN SAY-PART
   ACK HEAR  GIVE-EOT ;

: FRAGMENTS-CASE ( -- )
   s" RECEIVE: a packet in fragments is one packet" T-LABEL
   LAY ['] FRAGMENTS-PEER ['] RECEIVING EXCHANGE
   1024 WANT  1024 COUNTING WANT-KEPT ;

: CORRUPT$ ( -- str )
   PLAIN$ 1 128 true FRAME$ {: frame:str :}
   frame STR:DATA frame STR:LEN 1- + {: last :}
   last c@ 1 xor >U8 last c!
   frame ;

: REPAIR-PEER ( -- )
   REQUEST-CRC HEAR
   CORRUPT$ SAY$ NAK HEAR
   PLAIN$ 1 128 true GIVE
   PLAIN$ 1 128 true GIVE
   s" next" 2 1024 true GIVE
   GIVE-EOT ;

: REPAIR-CASE ( -- )
   s" RECEIVE: a bad CRC is NAKed, a repeat kept once, a longer block taken" T-LABEL
   LAY QUIET-MS >MS LINE LINE-RECEIVE-WAIT !
   ['] REPAIR-PEER ['] RECEIVING EXCHANGE
   1152 WANT
   PLAIN$ drop  s" next" 1024 DATA @ PADDED+
   DATA @ VEC:BYTES WANT-KEPT ;

: SEQUENCE-PEER ( -- )
   REQUEST-CRC HEAR
   PLAIN$ 0 128 true SAY-FRAME NAK HEAR
   PLAIN$ 3 128 true SAY-FRAME NAK HEAR
   PLAIN$ 1 128 true GIVE
   GIVE-EOT ;

\ A cut packet: the control wait has no end, so only the receive wait NAKs it.
: CUT-PEER ( -- )
   REQUEST-CRC HEAR
   PLAIN$ 1 128 true FRAME$ 0 19 SAY-PART NAK HEAR
   PLAIN$ 1 128 true GIVE
   GIVE-EOT ;

: NAK-CASES ( -- )
   s" RECEIVE: a sequence other than the next is NAKed" T-LABEL
   LAY QUIET-MS >MS LINE LINE-RECEIVE-WAIT !
   ['] SEQUENCE-PEER ['] RECEIVING EXCHANGE
   128 WANT  PLAIN$ WANT-KEPT

   s" RECEIVE: a packet cut short is NAKed after the receive wait" T-LABEL
   LAY QUIET-MS >MS LINE LINE-RECEIVE-WAIT !
   ['] CUT-PEER ['] RECEIVING EXCHANGE
   128 WANT  PLAIN$ WANT-KEPT ;

\ Three bytes of noise, a checksum packet and the EOT, all waiting at the slave
\ before the transfer starts. A control wait of 0 reads one byte a try, so the
\ noise uses up the three CRC requests and no clock decides when the packet
\ is met.
: QUEUE-FALLBACK ( -- )
   SAID @ EMPTY {: v:^ :}
   s" xxx" v VEC:APPEND
   PLAIN$ 1 128 false v FRAME+
   EOT v PUT
   v VEC:BYTES SAY$
   [: TAKEN? 0= ;] TEST-WAIT:POLL ;

: FALLBACK-PEER ( -- )
   REQUEST-CRC 3 HEAR-TIMES  NAK HEAR
   ACK 2 HEAR-TIMES ;

: FALLBACK-CASE ( -- )
   s" RECEIVE: three failed CRC requests fall back to checksums" T-LABEL
   LAY 0 >MS LINE LINE-CONTROL-WAIT !
   QUEUE-FALLBACK
   ['] FALLBACK-PEER ['] RECEIVING EXCHANGE
   128 WANT  PLAIN$ WANT-KEPT ;

: WRAP-PEER ( -- )
   REQUEST-CRC HEAR
   257 0 do i 128 FILLED i 1+ $FF and 128 true GIVE loop
   GIVE-EOT ;

: WRAP-CASE ( -- )
   s" RECEIVE: the sequence wraps after 255" T-LABEL
   LAY ['] WRAP-PEER ['] RECEIVING EXCHANGE
   128 257 * WANT
   DATA @ EMPTY {: v:^ :}
   128 257 * 0 do i 128 / v PUT loop
   v VEC:BYTES WANT-KEPT ;

: CAPACITY-PEER ( n -- )
   {: taken:n :}
   REQUEST-CRC HEAR
   taken 0 ?do PLAIN$ i 1+ 128 true GIVE loop
   PLAIN$ taken 1+ 128 true SAY-FRAME
   HEAR-CANCEL ;

: CAPACITY-CASE ( -- )
   s" RECEIVE: a first packet past the maximum ends the transfer" T-LABEL
   LAY 127 LINE LINE-MAXIMUM !
   [: 0 CAPACITY-PEER ;] ['] RECEIVING EXCHANGE
   R-CAPACITY WANT  s" " WANT-KEPT

   s" RECEIVE: ... and so does a second one, which leaves the first" T-LABEL
   LAY 128 LINE LINE-MAXIMUM !
   [: 1 CAPACITY-PEER ;] ['] RECEIVING EXCHANGE
   R-CAPACITY WANT  PLAIN$ WANT-KEPT ;

: RECEIVE-CANCEL-PEER ( -- )
   REQUEST-CRC HEAR
   PLAIN$ 1 128 true GIVE
   CANCEL ;

\ The packet's end never comes; its bytes do, until the deadline.
: DRIP-PEER ( -- )
   ASKED? if S\" \x02\x01\xFE" SAY-LATE  NOISE HEAR-CANCEL then ;

: SILENT-PEER ( -- )
   REQUEST-CRC 3 HEAR-TIMES
   NAK 7 HEAR-TIMES
   HEAR-CANCEL ;

\ The receive wait has no end, so only the control wait can end these.
: RECEIVE-SILENT-CASE ( n -- )
   >MS {: wait:ms :}
   s" RECEIVE: ten unanswered requests end the transfer" T-LABEL
   LAY wait LINE LINE-CONTROL-WAIT !
   ['] SILENT-PEER ['] RECEIVING EXCHANGE
   R-RETRIES WANT  s" " WANT-KEPT ;

: RECEIVE-END-CASES ( -- )
   CAPACITY-CASE
   s" RECEIVE: two CANs cancel and leave the packets taken" T-LABEL
   LAY ['] RECEIVE-CANCEL-PEER ['] RECEIVING EXCHANGE
   R-CANCELLED WANT  PLAIN$ WANT-KEPT

   s" RECEIVE: a dripping packet does not move the deadline" T-LABEL
   LAY SHORT-MS >MS LINE LINE-TOTAL !
   ['] DRIP-PEER ['] RECEIVING EXCHANGE
   R-TIMEOUT WANT  s" " WANT-KEPT

   SHORT-MS RECEIVE-SILENT-CASE  0 RECEIVE-SILENT-CASE

   s" RECEIVE: a peer that hangs up closes the transfer" T-LABEL
   LAY [: REQUEST-CRC HEAR HANG-UP ;] ['] RECEIVING EXCHANGE
   R-CLOSED WANT  s" " WANT-KEPT

   s" RECEIVE: an EOT alone is an empty transfer" T-LABEL
   LAY 0 LINE LINE-MAXIMUM !
   [: REQUEST-CRC HEAR GIVE-EOT ;] ['] RECEIVING EXCHANGE
   0 WANT  s" " WANT-KEPT ;

\ ---- one session, more transfers --------------------------------------------

: REUSE-ROUND ( n bool -- )
   {: block:n crc:bool :}
   crc if REQUEST-CRC else NAK then SAY
   PAYLOAD$ 1 128 crc HEAR-FRAME ACK SAY TAKE-EOT
   REQUEST-CRC HEAR
   s" reply" 1 block true GIVE GIVE-EOT ;

: REUSE-CASE ( -- )
   s" one session sends and receives twice, each from a fresh start" T-LABEL
   LAY [: 128 true REUSE-ROUND 1024 false REUSE-ROUND ;] ['] REUSING EXCHANGE
   7 0 WANT-RESULT  128 1 WANT-RESULT  7 2 WANT-RESULT  1024 3 WANT-RESULT
   DATA @ EMPTY {: v:^ :}
   s" reply" 128 v PADDED+  s" reply" 1024 v PADDED+
   v VEC:BYTES WANT-KEPT ;

: RECOVER-PEER ( -- )
   CANCEL
   REQUEST-CRC SAY TAKE-PAYLOAD ACK SAY TAKE-EOT ;

: RECOVER-CASE ( -- )
   s" a session sends again after the peer cancelled" T-LABEL
   LAY ['] RECOVER-PEER ['] SENDING-TWICE EXCHANGE
   R-CANCELLED 0 WANT-RESULT  7 1 WANT-RESULT ;

\ ---- two transfers at once --------------------------------------------------

\ The first byte the line sends.
: IDENTITY ( -- n ) CURRENT @ 17 * 160 + ;

: ON-BOTH ( [ -- ] -- )
   {: peer :}
   2 0 do i CURRENT ! peer execute loop
   0 CURRENT ! ;

: LAY-TRADER ( -- )
   LAY IDENTITY LINE LINE-SOURCE @ EMPTY PUT ;

: HEAR-TRADE ( n -- )
   IDENTITY + 1 FILLED 1 128 true HEAR-FRAME ;

: GIVE-TRADE ( n -- )
   IDENTITY + 128 FILLED 1 128 true GIVE ;

\ Each step is taken on both lines before the next, so both transfers are open.
: TRADE-ROUND ( n -- )
   {: round:n :}
   [: REQUEST-CRC SAY ;] ON-BOTH
   [: round HEAR-TRADE ;] ON-BOTH
   [: ACK SAY TAKE-EOT ;] ON-BOTH
   [: REQUEST-CRC HEAR ;] ON-BOTH
   [: round GIVE-TRADE ;] ON-BOTH
   [: GIVE-EOT ;] ON-BOTH ;

: WANT-TRADES ( -- )
   DATA @ EMPTY {: v:^ :}
   ROUNDS 0 do
      1 i 2 * WANT-RESULT  128 i 2 * 1+ WANT-RESULT
      128 0 do IDENTITY j + v PUT loop
   loop
   v VEC:BYTES WANT-KEPT ;

: TRADE-CASE ( -- )
   s" two tasks trade on two lines at once, each its own bytes" T-LABEL
   [: LAY-TRADER ;] ON-BOTH
   0 LINES ['] TRADING TASK0 TASK:ACTIVATE-WITH
   1 LINES ['] TRADING TASK1 TASK:ACTIVATE-WITH
   [: ROUNDS 0 do i TRADE-ROUND loop
      [: HEAR-END ;] ON-BOTH ;] catch 0 T=
   [: HANG-UP ;] ON-BOTH
   TASK0 JOINED TASK1 JOINED
   [: WANT-TRADES ;] ON-BOTH ;

: MAKE-LINE ( -- )
   FRESH LINE LINE-SOURCE !  FRESH LINE LINE-OUTPUT !  FRESH LINE LINE-KEPT !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW LINE LINE-RESULTS ! ;

: DELETE-LINE ( -- )
   LINE LINE-SOURCE @ VEC:DELETE  LINE LINE-OUTPUT @ VEC:DELETE
   LINE LINE-KEPT @ VEC:DELETE  LINE LINE-RESULTS @ VEC:DELETE ;

: RECEIVE-CASES ( -- )
   RECEIVE-SHORT-CASE
   RECEIVE-PASSED-CASE
   FRAGMENTS-CASE
   REPAIR-CASE
   NAK-CASES
   FALLBACK-CASE
   WRAP-CASE
   RECEIVE-END-CASES ;

public

: RUN ( -- )
   T-RESET
   [: MAKE-LINE ;] ON-BOTH
   FRESH SAID !  FRESH HEARD !  FRESH DATA !
   SEND-CASES
   RESEND-CASE
   CANCEL-CASES
   LIMIT-CASES
   SEND-END-CASES
   RECEIVE-CASES
   REUSE-CASE
   RECOVER-CASE
   TRADE-CASE
   SAID @ VEC:DELETE  HEARD @ VEC:DELETE  DATA @ VEC:DELETE
   [: DELETE-LINE ;] ON-BOTH
   T-REPORT
   s" serial-xmodem-test: ok" type cr ;

;package

SERIAL-XMODEM-TEST:RUN
[then]
