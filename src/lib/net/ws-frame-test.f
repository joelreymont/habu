\ ws-frame-test.f - the RFC 6455 frame codec: section 5.7's examples byte for
\ byte, every length form at its edges, rejections, and two properties: every
\ header round-trips with its prefixes short, and masking twice restores.
\ Run: bin/hb --load src/lib/net/ws-frame-test.f
\ Frames are hex, as section 5.7 prints them. A decoded header is checked by
\ encoding it again: the RFC's examples pin the encoder byte for byte.

require src/lib/test/assert.f
require src/lib/span.f
require src/lib/property.f
require src/lib/net/ws-frame.f

package WS-FRAME-TEST

$A5 constant CANARY
$37FA213D constant RFC-KEY        \ the masking key of section 5.7's examples
$7FFFFFFFFFFFFFFF constant LEN-MAX
$FFFFFFFF constant KEY-MAX
125 constant LEN7-MAX
$FFFF constant LEN16-MAX
16 constant PAYLOAD-MAX
2000 constant PROPERTY-CASES

WS:HEADER-MAX SPAN-BUFFER: OUT
32 SPAN-BUFFER: HEX
16 SPAN-BUFFER: STAGED
PAYLOAD-MAX SPAN-BUFFER: CLEAR
TYPED-VARIABLE PROPERTY-RUN PROP:config
variable STAGED-LEN
variable BOUND
TYPED-VARIABLE WHO WS:sender

: OUT$ ( n -- str )
   OUT SPAN:$ STR:DATA swap >str ;

: HEX$ ( str -- str ) {: s:str :}
   HEX s STR:LEN 2 * SPAN:TAKE SPAN:$ {: h:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ h STR:DATA i 2 * + BYTE>HEX loop
   h ;

: NIBBLE ( n -- n ) {: c:n :}
   c [char] a >= if c [char] a - $0A + exit then
   c [char] 0 - ;

\ A case's bytes are staged, with the sender and the bound, because a rejection
\ runs in a quotation and a quotation sees no locals.
: STAGE ( str WS:sender n -- ) {: s:str who max:n :}
   s STR:LEN 2 / {: k:n :}
   k 0 ?do
      s STR:DATA i 2 * + c@ NIBBLE 4 lshift
      s STR:DATA i 2 * + 1+ c@ NIBBLE or $FF and
      STAGED i SPAN:U8!
   loop
   k STAGED-LEN !
   who WHO !
   max BOUND ! ;

: STAGED$ ( -- str )
   STAGED SPAN:$ STR:DATA STAGED-LEN @ >str ;

: DECODE-STAGED ( -- WS:decoded )
   STAGED$ WHO @ BOUND @ WS:DECODE-HEADER ;

: PUT ( WS:header WS:sender -- )
   OUT WS:ENCODE-HEADER drop ;

: ENCODES ( WS:header WS:sender str -- ) {: h who want:str :}
   want T-LABEL
   h who OUT WS:ENCODE-HEADER OUT$ HEX$ want T$= ;

: DECODES ( str WS:sender n n -- ) {: s:str who max:n size:n :}
   s who max STAGE
   s T-LABEL
   DECODE-STAGED MATCH WS:decoded
      need OF drop s" a need, not a frame" T-FAIL-AS ENDOF
      frame OF {: h got:n :}
         got size T=
         s T-LABEL
         h who OUT WS:ENCODE-HEADER OUT$ HEX$ s STR:DATA size 2 * >str T$=
      ENDOF
   ;MATCH ;

: NEEDS ( str WS:sender n -- ) {: s:str who want:n :}
   s who LEN-MAX STAGE
   s T-LABEL
   DECODE-STAGED MATCH WS:decoded
      need OF want T= ENDOF
      frame OF drop drop s" a frame, not a need" T-FAIL-AS ENDOF
   ;MATCH ;

: REJECTS ( str WS:sender n n -- ) {: s:str who max:n code:n :}
   s who max STAGE
   s T-LABEL
   [: DECODE-STAGED drop ;] code TTHROWSQ ;

: RFC-ENCODE ( -- )
   true WS-OPCODE:TEXT 5 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 8105" ENCODES
   true WS-OPCODE:TEXT 5 RFC-KEY WS-HEADER:MAKE WS-SENDER:CLIENT s" 818537fa213d" ENCODES
   false WS-OPCODE:TEXT 3 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 0103" ENCODES
   true WS-OPCODE:CONTINUATION 2 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 8002" ENCODES
   true WS-OPCODE:PING 5 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 8905" ENCODES
   true WS-OPCODE:PONG 5 RFC-KEY WS-HEADER:MAKE WS-SENDER:CLIENT s" 8a8537fa213d" ENCODES
   true WS-OPCODE:BINARY 256 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 827e0100" ENCODES
   true WS-OPCODE:BINARY 65536 0 WS-HEADER:MAKE WS-SENDER:SERVER
   s" 827f0000000000010000" ENCODES ;

: RFC-DECODE ( -- )
   s" 810548656c6c6f" WS-SENDER:SERVER LEN-MAX 2 DECODES
   s" 818537fa213d7f9f4d5158" WS-SENDER:CLIENT LEN-MAX 6 DECODES
   s" 010348656c" WS-SENDER:SERVER LEN-MAX 2 DECODES
   s" 80026c6f" WS-SENDER:SERVER LEN-MAX 2 DECODES
   s" 890548656c6c6f" WS-SENDER:SERVER LEN-MAX 2 DECODES
   s" 8a8537fa213d7f9f4d5158" WS-SENDER:CLIENT LEN-MAX 6 DECODES
   s" 827e0100" WS-SENDER:SERVER LEN-MAX 4 DECODES
   s" 827f0000000000010000" WS-SENDER:SERVER LEN-MAX 10 DECODES ;

: MASKS ( -- )
   s" Hello" STAGED SPAN:COPY
   RFC-KEY STAGED 5 SPAN:TAKE WS:MASK
   s" Hello masked" T-LABEL
   STAGED SPAN:$ STR:DATA 5 >str HEX$ s" 7f9f4d5158" T$=
   s" a negative key" T-LABEL
   [: -1 STAGED WS:MASK ;] E-WS-MASK TTHROWSQ
   s" a key past 32 bits" T-LABEL
   [: $100000000 STAGED WS:MASK ;] E-WS-MASK TTHROWSQ ;

: UNMASKS ( -- )
   s" 818537fa213d7f9f4d5158" WS-SENDER:CLIENT LEN-MAX STAGE
   s" the masked Hello frame" T-LABEL
   DECODE-STAGED MATCH WS:decoded
      need OF drop s" a need, not a frame" T-FAIL-AS ENDOF
      frame OF {: h size:n :}
         h WS-HEADER:UNMAKE {: fin:bool op len:n key:n :}
         key STAGED size len SPAN:SUB WS:MASK
         STAGED size len SPAN:SUB SPAN:$ s" Hello" T$=
      ENDOF
   ;MATCH ;

: LENGTHS ( -- )
   true WS-OPCODE:BINARY 125 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 827d" ENCODES
   true WS-OPCODE:BINARY 126 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 827e007e" ENCODES
   true WS-OPCODE:BINARY 65535 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 827effff" ENCODES
   true WS-OPCODE:BINARY $123456789A 0 WS-HEADER:MAKE WS-SENDER:SERVER
   s" 827f000000123456789a" ENCODES
   true WS-OPCODE:BINARY LEN-MAX 0 WS-HEADER:MAKE WS-SENDER:SERVER
   s" 827f7fffffffffffffff" ENCODES ;

\ n random bits, drawn 31 at a time.
: BITS ( n -- n )
   0 swap begin dup 0 > while
      dup 31 min >r
      swap r@ lshift  1 r@ lshift PROP:RND% or
      swap r> -
   repeat drop ;

\ A value in lo..hi at a drawn count of bits from lo or from hi, so each
\ edge is drawn often and zero draws give lo.
: NEAR ( n n n -- n ) {: lo:n hi:n bits:n :}
   2 PROP:RND% {: side:n :}
   bits 1+ PROP:RND% BITS  hi lo - 1+ mod {: off:n :}
   side 0= if lo off + else hi off - then ;

: NTH-OPCODE ( n -- WS:opcode ) {: i:n :}
   i 0= if WS-OPCODE:CONTINUATION exit then
   i 1 = if WS-OPCODE:TEXT exit then
   i 2 = if WS-OPCODE:BINARY exit then
   i 3 = if WS-OPCODE:CLOSE exit then
   i 4 = if WS-OPCODE:PING exit then
   WS-OPCODE:PONG ;

: OPCODE-AT ( WS:opcode -- n )
   MATCH WS:opcode
      continuation OF 0 ENDOF
      text OF 1 ENDOF
      binary OF 2 ENDOF
      close OF 3 ENDOF
      ping OF 4 ENDOF
      pong OF 5 ENDOF
   ;MATCH ;

\ A control frame's length takes the 7-bit form; another's takes any form.
: LENGTH ( bool -- n ) {: control:bool :}
   control if 0 else 3 PROP:RND% then {: form:n :}
   form 0= if 0 LEN7-MAX 7 NEAR exit then
   form 1 = if LEN7-MAX 1+ LEN16-MAX 16 NEAR exit then
   LEN16-MAX 1+ LEN-MAX 63 NEAR ;

\ A header a sender may write: a control frame is final.
: DRAWN ( -- WS:header WS:sender )
   6 PROP:RND% {: i:n :}
   i 3 >= {: control:bool :}
   control  2 PROP:RND% 0<>  or {: fin:bool :}
   control LENGTH {: len:n :}
   2 PROP:RND% 0<> {: client:bool :}
   client if 0 KEY-MAX 32 NEAR else 0 then {: key:n :}
   s" fin " fin bool>n PROP:NOTE-N  s" opcode " i PROP:NOTE-N
   s" len " len PROP:NOTE-N  s" key " key PROP:NOTE-N
   client if s" client" else s" server" then PROP:NOTE
   fin i NTH-OPCODE len key WS-HEADER:MAKE
   client if WS-SENDER:CLIENT else WS-SENDER:SERVER then ;

: SAME? ( WS:header WS:header -- bool ) {: a b :}
   a WS-HEADER:UNMAKE {: af:bool ao al:n ak:n :}
   b WS-HEADER:UNMAKE {: bf:bool bo bl:n bk:n :}
   af bool>n bf bool>n =  ao OPCODE-AT bo OPCODE-AT =  and
   al bl =  and  ak bk =  and ;

\ Too few bytes answer the count the whole header takes: 2 until the second
\ byte says how long the rest is.
: PREFIX-OK? ( WS:sender n n -- bool ) {: who n:n k:n :}
   k OUT$ who LEN-MAX WS:DECODE-HEADER MATCH WS:decoded
      need OF k 2 < if 2 else n then = ENDOF
      frame OF drop drop false ENDOF
   ;MATCH ;

: SHORT-OK? ( WS:sender n -- bool ) {: who n:n :}
   n 0 ?do who n i PREFIX-OK? 0= if false unloop exit then loop
   true ;

: TRIP-OK? ( -- bool )
   DRAWN {: h who :}
   h who OUT WS:ENCODE-HEADER {: n:n :}
   n OUT$ who LEN-MAX WS:DECODE-HEADER MATCH WS:decoded
      need OF drop false ENDOF
      frame OF {: back got:n :} back h SAME?  got n =  and ENDOF
   ;MATCH
   who n SHORT-OK? and ;

: CLEAR$ ( n -- str )
   CLEAR SPAN:$ STR:DATA swap >str ;

: MASK-OK? ( -- bool )
   0 KEY-MAX 32 NEAR {: key:n :}
   PAYLOAD-MAX 1+ PROP:RND% {: len:n :}
   len 0 ?do 256 PROP:RND% $FF and CLEAR i SPAN:U8! loop
   s" key " key PROP:NOTE-N  s" payload " PROP:NOTE  len CLEAR$ HEX$ PROP:NOTE
   len CLEAR$ STAGED SPAN:COPY
   key STAGED len SPAN:TAKE WS:MASK
   key STAGED len SPAN:TAKE WS:MASK
   STAGED SPAN:$ STR:DATA len >str  len CLEAR$ STR:= ;

: PROPERTIES ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" a header round-trips and its prefixes are short" T-LABEL
   PROPERTY-RUN [: TRIP-OK? ;] PROP:CHECK TTRUE
   s" masking twice restores the payload" T-LABEL
   PROPERTY-RUN [: MASK-OK? ;] PROP:CHECK TTRUE ;

: SHORT ( -- )
   s" a negative count" T-LABEL
   [: 0 OUT$ STR:DATA -1 >str WS-SENDER:SERVER LEN-MAX WS:DECODE-HEADER drop ;]
   E-SPAN-LENGTH TTHROWSQ ;

: RESERVED-OPCODE ( n -- ) {: b:n :}
   b $FF and STAGED 0 SPAN:U8!
   1 STAGED-LEN !
   WS-SENDER:SERVER WHO !
   LEN-MAX BOUND !
   s" a reserved opcode" T-LABEL
   [: DECODE-STAGED drop ;] E-WS-OPCODE TTHROWSQ ;

\ Each rejection is made from the fewest bytes that show it.
: FIRST-BYTE ( -- )
   s" c1" WS-SENDER:SERVER LEN-MAX E-WS-RSV REJECTS
   s" a1" WS-SENDER:SERVER LEN-MAX E-WS-RSV REJECTS
   s" 91" WS-SENDER:SERVER LEN-MAX E-WS-RSV REJECTS
   $88 $83 do i RESERVED-OPCODE loop
   $90 $8B do i RESERVED-OPCODE loop
   s" 08" WS-SENDER:SERVER LEN-MAX E-WS-CONTROL REJECTS
   s" 09" WS-SENDER:SERVER LEN-MAX E-WS-CONTROL REJECTS
   s" 0a" WS-SENDER:SERVER LEN-MAX E-WS-CONTROL REJECTS ;

: SECOND-BYTE ( -- )
   s" 8105" WS-SENDER:CLIENT LEN-MAX E-WS-MASK REJECTS
   s" 8185" WS-SENDER:SERVER LEN-MAX E-WS-MASK REJECTS
   s" 82fe" WS-SENDER:SERVER LEN-MAX E-WS-MASK REJECTS
   s" 897e" WS-SENDER:SERVER LEN-MAX E-WS-CONTROL REJECTS
   s" 887f" WS-SENDER:SERVER LEN-MAX E-WS-CONTROL REJECTS
   s" 89fe" WS-SENDER:CLIENT LEN-MAX E-WS-CONTROL REJECTS
   s" 897d" WS-SENDER:SERVER LEN-MAX 2 DECODES ;

\ A length in a longer form than it needs, or with the 64-bit high bit set, is
\ rejected as soon as its bytes are held, before the key.
: NOT-MINIMAL ( -- )
   s" 827e0000" WS-SENDER:SERVER LEN-MAX E-WS-LENGTH REJECTS
   s" 827e007d" WS-SENDER:SERVER LEN-MAX E-WS-LENGTH REJECTS
   s" 827f000000000000007e" WS-SENDER:SERVER LEN-MAX E-WS-LENGTH REJECTS
   s" 827f000000000000ffff" WS-SENDER:SERVER LEN-MAX E-WS-LENGTH REJECTS
   s" 827f8000000000000000" WS-SENDER:SERVER LEN-MAX E-WS-LENGTH REJECTS
   s" 827fffffffffffffffff" WS-SENDER:SERVER LEN-MAX E-WS-LENGTH REJECTS
   s" 82fe007d" WS-SENDER:CLIENT LEN-MAX E-WS-LENGTH REJECTS ;

\ A payload of exactly the bound is taken and one byte more is rejected, in each
\ length form, and before the key.
: AT-BOUND ( -- )
   s" 8205" WS-SENDER:SERVER 5 2 DECODES
   s" 8205" WS-SENDER:SERVER 4 E-WS-TOO-BIG REJECTS
   s" 827e0100" WS-SENDER:SERVER 256 4 DECODES
   s" 827e0100" WS-SENDER:SERVER 255 E-WS-TOO-BIG REJECTS
   s" 827f0000000000010000" WS-SENDER:SERVER 65536 10 DECODES
   s" 827f0000000000010000" WS-SENDER:SERVER 65535 E-WS-TOO-BIG REJECTS
   s" 82fe0100" WS-SENDER:CLIENT 255 E-WS-TOO-BIG REJECTS ;

: ENCODE-REJECTIONS ( -- )
   s" a fragmented ping" T-LABEL
   [: false WS-OPCODE:PING 0 0 WS-HEADER:MAKE WS-SENDER:SERVER PUT ;]
   E-WS-CONTROL TTHROWSQ
   s" a close of 126 bytes" T-LABEL
   [: true WS-OPCODE:CLOSE 126 0 WS-HEADER:MAKE WS-SENDER:SERVER PUT ;]
   E-WS-CONTROL TTHROWSQ
   true WS-OPCODE:CLOSE 125 0 WS-HEADER:MAKE WS-SENDER:SERVER s" 887d" ENCODES
   s" a negative length" T-LABEL
   [: true WS-OPCODE:BINARY -1 0 WS-HEADER:MAKE WS-SENDER:SERVER PUT ;]
   E-WS-LENGTH TTHROWSQ
   s" a key on a server frame" T-LABEL
   [: true WS-OPCODE:TEXT 0 1 WS-HEADER:MAKE WS-SENDER:SERVER PUT ;]
   E-WS-MASK TTHROWSQ
   s" a negative key" T-LABEL
   [: true WS-OPCODE:TEXT 0 -1 WS-HEADER:MAKE WS-SENDER:CLIENT PUT ;]
   E-WS-MASK TTHROWSQ
   s" a key past 32 bits" T-LABEL
   [: true WS-OPCODE:TEXT 0 $100000000 WS-HEADER:MAKE WS-SENDER:CLIENT PUT ;]
   E-WS-MASK TTHROWSQ ;

\ A span short of the header is rejected before a byte is written, and an exact
\ fit is written whole.
: CAPACITY ( -- )
   CANARY OUT SPAN:FILL
   s" a 14-byte header in 13 bytes" T-LABEL
   [: true WS-OPCODE:BINARY 65536 RFC-KEY WS-HEADER:MAKE WS-SENDER:CLIENT
      OUT 13 SPAN:TAKE WS:ENCODE-HEADER drop ;]
   E-SPAN-CAPACITY TTHROWSQ
   s" writes none of it" T-LABEL
   OUT 0 SPAN:U8@ CANARY T=
   s" and fills 14 exactly" T-LABEL
   true WS-OPCODE:BINARY 65536 RFC-KEY WS-HEADER:MAKE WS-SENDER:CLIENT
   OUT WS:ENCODE-HEADER WS:HEADER-MAX T=
   s" a close code in one byte" T-LABEL
   [: WS:CLOSE-NORMAL OUT 1 SPAN:TAKE WS:CLOSE-CODE! ;] E-SPAN-CAPACITY TTHROWSQ ;

: CLOSES ( -- )
   true WS-OPCODE:CLOSE 2 0 WS-HEADER:MAKE WS-SENDER:SERVER OUT WS:ENCODE-HEADER
   {: n:n :}
   WS:CLOSE-NORMAL OUT n SPAN:SKIP WS:CLOSE-CODE!
   s" a normal close" T-LABEL
   n 2 + OUT$ HEX$ s" 880203e8" T$=
   WS:CLOSE-PROTOCOL OUT WS:CLOSE-CODE!
   s" 1002" T-LABEL
   2 OUT$ HEX$ s" 03ea" T$=
   WS:CLOSE-INVALID-DATA OUT WS:CLOSE-CODE!
   s" 1007" T-LABEL
   2 OUT$ HEX$ s" 03ef" T$=
   WS:CLOSE-TOO-BIG OUT WS:CLOSE-CODE!
   s" 1009" T-LABEL
   2 OUT$ HEX$ s" 03f1" T$= ;

public

: RUN ( -- )
   T-RESET
   RFC-ENCODE RFC-DECODE MASKS UNMASKS LENGTHS PROPERTIES SHORT
   FIRST-BYTE SECOND-BYTE NOT-MINIMAL AT-BOUND ENCODE-REJECTIONS CAPACITY CLOSES ;

;package

WS-FRAME-TEST:RUN
T-REPORT
