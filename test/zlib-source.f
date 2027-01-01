\ ZLIB cases. Rejections are made before C is called; each failure after libz has
\ a live stream is followed by a successful operation. Each codec case appends
\ to a vector it makes on the heap allocator and deletes.
\ The truncation property writes streams of stored blocks
\ itself, so it knows what each prefix carries: a block's
\ LEN bytes follow its five header bytes and libz copies
\ them as they arrive; a framed stream adds 78 01 and the
\ Adler-32. A whole stream decodes within its length and is
\ a capacity error below it; a cut one is a capacity error
\ when its prefix carries more than the most, else truncated
\ data. A failure leaves the vector empty.
require src/lib/zlib.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f

package ZLIB-SOURCE
private

\ The observed SolidWorks workload's largest expanded member is about 10 MiB.
$A00000 constant PAYLOAD-BYTES
64 constant SMALL-CAP
create SMALL-IN SMALL-CAP allot

: CHECK$ ( -- str ) s" 123456789" ;
: HELLO$ ( -- str ) s" hello" ;
: NOTHING$ ( -- str ) HELLO$ STR:DATA 0 >str ;
: EMPTY-STREAM$ ( -- str ) s\" \x03\x00" ;
: STORED-HELLO$ ( -- str ) s\" \x01\x05\x00\xFA\xFFhello" ;
: FIXED-HELLO$ ( -- str ) s\" \xCB\x48\xCD\xC9\xC9\x07\x00" ;
\ FIXED-HELLO$ in the zlib wrapper: header 78 9C, then the big-endian Adler-32
\ of "hello", 062C0215.
: FRAMED-HELLO$ ( -- str ) s\" \x78\x9C\xCB\x48\xCD\xC9\xC9\x07\x00\x06\x2C\x02\x15" ;
: EMPTY-FRAMED$ ( -- str ) s\" \x78\x9C\x03\x00\x00\x00\x00\x01" ;

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ The codec appends at most n bytes of src to a fresh vector, which then
\ holds exactly want.
: INFLATES ( str n str [ str ^VEC:vector<u8> n -- ] -- )
   {: src:str most:n want:str codec :}
   FRESH {: v:^ :}
   src v most codec execute
   v VEC:BYTES want T$=
   v VEC:DELETE ;

\ A decode for its throw: the fresh vector is deleted on every path.
: INFLATE-CASE ( str n [ str ^VEC:vector<u8> n -- ] -- )
   {: src:str most:n codec :}
   FRESH {: v:^ :}
   [: src v most codec execute ;] [: v VEC:DELETE ;] finally ;

: DECODES ( str n str -- ) [: ZLIB:INFLATE-RAW ;] INFLATES ;
: DECODE ( str n -- ) [: ZLIB:INFLATE-RAW ;] INFLATE-CASE ;
: FRAMED-DECODES ( str n str -- ) [: ZLIB:INFLATE-FRAMED ;] INFLATES ;
: FRAMED-DECODE ( str n -- ) [: ZLIB:INFLATE-FRAMED ;] INFLATE-CASE ;

\ A deflate for its throw, on a fresh vector deleted on every path.
: DEFLATE-CASE ( str -- ) {: src:str :}
   FRESH {: v:^ :}
   [: src v ZLIB:DEFLATE-RAW ;] [: v VEC:DELETE ;] finally ;

\ A live stream was abandoned before this call: the next one still works.
: STILL-WORKS ( -- )
   STORED-HELLO$ SMALL-CAP HELLO$ DECODES ;

: CRC-CASES ( -- )
   s" CRC-32 of 123456789 is CBF43926" T-LABEL
   CHECK$ ZLIB:CRC32 $CBF43926 T=
   s" CRC-32 of nothing is zero" T-LABEL
   SMALL-IN 0 >str ZLIB:CRC32 0 T=
   s" CRC-32 fed in two pieces equals the whole's" T-LABEL
   0 CHECK$ STR:DATA 4 >str ZLIB:CRC32-FEED
   CHECK$ STR:DATA 4 + 5 >str ZLIB:CRC32-FEED
   $CBF43926 T=
   s" CRC-32 fed nothing answers the value given" T-LABEL
   $CBF43926 SMALL-IN 0 >str ZLIB:CRC32-FEED $CBF43926 T= ;

: LITERAL-CASES ( -- )
   s" a fixed-Huffman empty stream decodes to nothing" T-LABEL
   EMPTY-STREAM$ SMALL-CAP NOTHING$ DECODES
   s" an empty stream decodes into zero capacity" T-LABEL
   EMPTY-STREAM$ 0 NOTHING$ DECODES
   s" a fixed-Huffman block decodes" T-LABEL
   FIXED-HELLO$ SMALL-CAP HELLO$ DECODES
   s" exact destination capacity completes" T-LABEL
   FIXED-HELLO$ 5 HELLO$ DECODES ;

: FIXED-SHORT ( -- ) FIXED-HELLO$ 4 DECODE ;
: FIXED-CUT ( -- )
   FIXED-HELLO$ dup STR:DATA swap STR:LEN 1- >str SMALL-CAP DECODE ;
: BAD-COMPLEMENT ( -- )
   s\" \x01\x05\x00\xFA\xFEhello" SMALL-CAP DECODE ;
: RESERVED-TYPE ( -- ) s\" \x07\x00" SMALL-CAP DECODE ;
: EMPTY-TRAILING ( -- ) s\" \x03\x00\x00" SMALL-CAP DECODE ;
: STORED-TRAILING$ ( -- str ) s\" \x01\x05\x00\xFA\xFFhello\x00" ;
: STORED-TRAILING ( -- ) STORED-TRAILING$ SMALL-CAP DECODE ;
: EXACT-TRAILING ( -- ) STORED-TRAILING$ 5 DECODE ;

: STREAM-FAILURES ( -- )
   s" an understated expanded size is a capacity error" T-LABEL
   [: FIXED-SHORT ;] ZLIB:E-CAPACITY TTHROWSQ STILL-WORKS
   s" a truncated final block is rejected" T-LABEL
   [: FIXED-CUT ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" an invalid stored-block complement is rejected" T-LABEL
   [: BAD-COMPLEMENT ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" the reserved block type is rejected" T-LABEL
   [: RESERVED-TYPE ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" a byte after the final block is rejected" T-LABEL
   [: EMPTY-TRAILING ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   [: STORED-TRAILING ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   [: EXACT-TRAILING ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS ;

16 constant GEN-BLOCKS
1024 constant GEN-BLOCK-MOST
GEN-BLOCKS GEN-BLOCK-MOST * constant GEN-PLAIN-MOST
GEN-BLOCKS 5 * GEN-PLAIN-MOST + 6 + constant GEN-STREAM-MOST
300 constant TRUNC-CASES
create GEN-POOL GEN-BLOCK-MOST 2 * allot
create GEN-PLAIN GEN-PLAIN-MOST allot
create GEN-STREAM GEN-STREAM-MOST allot
\ stream offset of each block's data
create GEN-AT GEN-BLOCKS cells allot
create GEN-LEN GEN-BLOCKS cells allot
variable GEN-PLAIN-U
variable GEN-STREAM-U
variable GEN-COUNT
TYPED-VARIABLE GEN-FRAMED bool
TYPED-VARIABLE TRUNC-RUN PROP:config

: GEN-AT@ ( n -- n ) cells GEN-AT + CELL-VIEW @ ;
: GEN-LEN@ ( n -- n ) cells GEN-LEN + CELL-VIEW @ ;

: GEN-C+ ( n -- )
   >U8 GEN-STREAM GEN-STREAM-U @ + c!  1 GEN-STREAM-U +! ;

: ADLER ( str -- n ) {: s:str :}
   1 0 s STR:LEN 0 ?do
      swap s STR:DATA i + c@ + 65521 mod
      swap over + 65521 mod
   loop 16 lshift or ;

: GEN-BLOCK ( n -- ) {: final:n :}
   11 PROP:RND% {: k:n :}
   1 k lshift PROP:RND% {: u:n :}
   GEN-BLOCK-MOST 2 * u - 1+ PROP:RND% GEN-POOL +
   {: src:^ :}
   final GEN-C+
   u $FF and GEN-C+  u 8 rshift GEN-C+
   u invert $FF and GEN-C+  u invert 8 rshift $FF and GEN-C+
   GEN-STREAM-U @  GEN-COUNT @ cells GEN-AT + CELL-VIEW !
   u  GEN-COUNT @ cells GEN-LEN + CELL-VIEW !
   1 GEN-COUNT +!
   src GEN-STREAM GEN-STREAM-U @ + u BYTE-COPY
   u GEN-STREAM-U +!
   src GEN-PLAIN GEN-PLAIN-U @ + u BYTE-COPY
   u GEN-PLAIN-U +! ;

: GEN-BUILD ( -- )
   0 GEN-PLAIN-U !  0 GEN-STREAM-U !  0 GEN-COUNT !
   2 PROP:RND% 0<> GEN-FRAMED !
   GEN-FRAMED @ if $78 GEN-C+ $01 GEN-C+ then
   begin
      GEN-COUNT @ GEN-BLOCKS 1- <  24 PROP:MORE?  and
   while 0 GEN-BLOCK repeat
   1 GEN-BLOCK
   GEN-FRAMED @ 0= if exit then
   GEN-PLAIN GEN-PLAIN-U @ >str ADLER {: a:n :}
   a 24 rshift GEN-C+  a 16 rshift $FF and GEN-C+
   a 8 rshift $FF and GEN-C+  a $FF and GEN-C+ ;

\ The plaintext bytes in the stream's first k bytes.
: CARRIED ( n -- n ) {: k:n :}
   0 GEN-COUNT @ 0 ?do
      k i GEN-AT@ - 0 max  i GEN-LEN@ min  +
   loop ;

: TRUNC-DECODE ( str ^VEC:vector<u8> n -- )
   {: s:str v:^ most:n :}
   GEN-FRAMED @ if s v most ZLIB:INFLATE-FRAMED exit then
   s v most ZLIB:INFLATE-RAW ;

\ The most is the plaintext's length, any length up to two
\ past it, or up to three more.
: TRUNC-MOST ( -- n )
   3 PROP:RND% {: kind:n :}
   kind 0= if GEN-PLAIN-U @ exit then
   kind 1 = if GEN-PLAIN-U @ 3 + PROP:RND% exit then
   GEN-PLAIN-U @ 4 PROP:RND% + ;

: TRUNC-OK? ( -- bool )
   GEN-BUILD
   4 PROP:RND% 0= if 0 else GEN-STREAM-U @ 1+ PROP:RND% then
   {: cut:n :}
   GEN-STREAM-U @ cut - {: k:n :}
   TRUNC-MOST {: most:n :}
   GEN-FRAMED @ if s" framed; " else s" raw; " then
   PROP:NOTE
   s" blocks " GEN-COUNT @ PROP:NOTE-N
   s" plain " GEN-PLAIN-U @ PROP:NOTE-N
   s" stream " GEN-STREAM-U @ PROP:NOTE-N
   s" cut to " k PROP:NOTE-N  s" most " most PROP:NOTE-N
   0  cut 0<> if drop ZLIB:E-DATA then
   k CARRIED most > if drop ZLIB:E-CAPACITY then
   {: want:n :}
   FRESH {: v:^ :}
   [: GEN-STREAM k >str v most TRUNC-DECODE ;] catch
   {: got:n :}
   got want <> if v VEC:DELETE false exit then
   got 0= if
      v VEC:BYTES GEN-PLAIN GEN-PLAIN-U @ >str STR:=
   else
      v VEC:COUNT 0=
   then
   v VEC:DELETE ;

: TRUNCATION ( -- )
   GEN-BLOCK-MOST 2 * 0 ?do
      i 7 *  i 9 rshift +  >U8  GEN-POOL i + c!
   loop
   TRUNC-CASES TRUNC-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED TRUNC-RUN PROP-CONFIG:SEED !
   s" a stored stream cut anywhere is truncated, or a capacity error past the most" T-LABEL
   TRUNC-RUN [: TRUNC-OK? ;] PROP:CHECK TTRUE ;

\ A vector's earlier bytes stay through an append and through a failure
\ after the stream wrote into the room.
: KEPT ( ^VEC:vector<u8> -- ) VEC:BYTES s" 123456789hello" T$= ;

: KEEPS-INFLATE ( ^VEC:vector<u8> -- ) {: v:^ :}
   STORED-HELLO$ v SMALL-CAP ZLIB:INFLATE-RAW  v KEPT
   [: STORED-HELLO$ v 4 ZLIB:INFLATE-RAW ;] ZLIB:E-CAPACITY TTHROWSQ
   v KEPT
   [: STORED-TRAILING$ v SMALL-CAP ZLIB:INFLATE-RAW ;] ZLIB:E-DATA TTHROWSQ
   v KEPT ;

\ The appended stream starts past the 14 bytes KEPT reads.
: KEEPS-DEFLATE ( ^VEC:vector<u8> -- ) {: v:^ :}
   HELLO$ v ZLIB:DEFLATE-RAW
   v VEC:COUNT 14 - {: k:n :}
   v 14 VEC:AT k >str SMALL-CAP HELLO$ DECODES
   v 14 VEC:RESIZE  v KEPT ;

: KEEPS ( -- )
   s" an append keeps the vector's earlier bytes, on success and failure" T-LABEL
   FRESH {: v:^ :}
   CHECK$ v VEC:APPEND
   v KEEPS-INFLATE v KEEPS-DEFLATE
   v VEC:DELETE ;

\ Each span is a real 64-byte buffer with a length that, if dereferenced,
\ would read or write far past it: only a rejection made before C passes.
$100000000 constant U32-OVER
: CRC-WIDE ( -- ) SMALL-IN U32-OVER >str ZLIB:CRC32 drop ;
: IN-WIDE ( -- ) SMALL-IN U32-OVER >str SMALL-CAP DECODE ;
: MOST-NEGATIVE ( -- ) SMALL-IN 2 >str -1 DECODE ;
: MOST-WIDE ( -- ) SMALL-IN 2 >str U32-OVER DECODE ;
: DEFLATE-WIDE ( -- ) SMALL-IN U32-OVER >str DEFLATE-CASE ;
: DEFLATE-ROOM-WIDE ( -- ) SMALL-IN U32-OVER 1- >str DEFLATE-CASE ;

: SPAN-REJECTIONS ( -- )
   s" wide spans are rejected before C" T-LABEL
   [: CRC-WIDE ;] ZLIB:E-SIZE TTHROWSQ
   [: IN-WIDE ;] ZLIB:E-SIZE TTHROWSQ
   [: DEFLATE-WIDE ;] ZLIB:E-SIZE TTHROWSQ
   s" a negative or past-32-bit most is rejected before C" T-LABEL
   [: MOST-NEGATIVE ;] ZLIB:E-SIZE TTHROWSQ
   [: MOST-WIDE ;] ZLIB:E-SIZE TTHROWSQ
   s" a bound past 32 bits is rejected before deflate" T-LABEL
   [: DEFLATE-ROOM-WIDE ;] ZLIB:E-SIZE TTHROWSQ
   STILL-WORKS ;

\ Compresses SMALL-IN's first n bytes and decodes them back; answers the
\ stream, which the caller deletes.
: SMALL-ROUND ( n -- ^VEC:vector<u8> ) {: n:n :}
   FRESH {: packed:^ :}
   SMALL-IN n >str packed ZLIB:DEFLATE-RAW
   packed VEC:BYTES SMALL-CAP SMALL-IN n >str DECODES
   packed ;

: SMALL-DEFLATE ( -- )
   32 0 ?do 255 i 37 * - >U8 SMALL-IN i + c! loop
   s" empty plaintext round-trips, exactly in two bytes" T-LABEL
   0 SMALL-ROUND {: empty:^ :}
   empty VEC:BYTES EMPTY-STREAM$ T$=
   empty VEC:DELETE
   s" binary plaintext round-trips" T-LABEL
   32 SMALL-ROUND VEC:DELETE
   s" text round-trips" T-LABEL
   HELLO$ STR:DATA SMALL-IN HELLO$ STR:LEN BYTE-COPY
   5 SMALL-ROUND VEC:DELETE ;

: TRAILER ( str -- str ) {: s:str :} s STR:DATA s STR:LEN + 4 - 4 >str ;

\ Compress text, then decode it back; lit is its literal framed stream, whose
\ trailer it shares.
: FRAMED-ROUND ( str str -- ) {: src:str lit:str :}
   FRESH {: packed:^ :}
   src packed ZLIB:DEFLATE-FRAMED
   packed VEC:BYTES {: s:str :}
   s STR:DATA c@ $78 T=
   s TRAILER lit TRAILER T$=
   s SMALL-CAP src FRAMED-DECODES
   packed VEC:DELETE ;

: BAD-ADLER ( -- )
   s\" \x78\x9C\xCB\x48\xCD\xC9\xC9\x07\x00\x06\x2C\x02\x16" SMALL-CAP FRAMED-DECODE ;
: BAD-FCHECK ( -- )
   s\" \x78\x9D\xCB\x48\xCD\xC9\xC9\x07\x00\x06\x2C\x02\x15" SMALL-CAP FRAMED-DECODE ;
\ FDICT set, FCHECK valid (0x78BB is 31 * 997), dictionary id 1, an empty body.
: PRESET-DICT ( -- )
   s\" \x78\xBB\x00\x00\x00\x01\x03\x00\x00\x00\x00\x01" SMALL-CAP FRAMED-DECODE ;
: RAW-AS-FRAMED ( -- ) FIXED-HELLO$ SMALL-CAP FRAMED-DECODE ;
: FRAMED-AS-RAW ( -- ) FRAMED-HELLO$ SMALL-CAP DECODE ;
: FRAMED-TRAILING ( -- )
   s\" \x78\x9C\xCB\x48\xCD\xC9\xC9\x07\x00\x06\x2C\x02\x15\x00" SMALL-CAP FRAMED-DECODE ;

: FRAMED-CASES ( -- )
   s" a zlib-framed fixed-Huffman stream decodes" T-LABEL
   FRAMED-HELLO$ SMALL-CAP HELLO$ FRAMED-DECODES
   s" an empty zlib-framed stream decodes into zero capacity" T-LABEL
   EMPTY-FRAMED$ 0 NOTHING$ FRAMED-DECODES
   s" a corrupt Adler-32 trailer is rejected" T-LABEL
   [: BAD-ADLER ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" a header that fails its check is rejected" T-LABEL
   [: BAD-FCHECK ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" a stream that asks for a preset dictionary is rejected" T-LABEL
   [: PRESET-DICT ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" raw and framed streams are not interchangeable" T-LABEL
   [: RAW-AS-FRAMED ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   [: FRAMED-AS-RAW ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" a byte after the trailer is rejected" T-LABEL
   [: FRAMED-TRAILING ;] ZLIB:E-DATA TTHROWSQ STILL-WORKS
   s" framed text round-trips with header and Adler-32" T-LABEL
   HELLO$ FRAMED-HELLO$ FRAMED-ROUND
   s" framed empty input round-trips" T-LABEL
   NOTHING$ EMPTY-FRAMED$ FRAMED-ROUND ;

\ A deterministic mix: runs of one byte, a repeating text and an LCG's bytes,
\ each part `run` bytes long, so both literal and match coding are exercised.
: FILL ( ^u8 n n -- ) {: p:^ u:n run:n :}
   $2545F491 u 0 ?do
      $41C64E6D * $3039 + $FFFFFFFF and
      i run / 3 mod
      dup 0= if drop i run 4 / / else
      1 = if i 26 mod [char] a + else dup 16 rshift then then
      >U8 p i + c!
   loop drop ;

4096 constant STEP-BYTES
7 constant STEP-FEED
13 constant STEP-ROOM
create STEP-PLAIN STEP-BYTES allot
create STEP-OUT STEP-ROOM allot
variable STEP-AT
TYPED-VARIABLE STEP-DONE bool
: STEP-TAIL$ ( -- str ) s\" \xAA\xBB" ;

\ Feeds at most STEP-FEED bytes of s from STEP-AT and appends what the step
\ made. A step that moves nothing ends the loop, so a stall fails the case
\ instead of hanging it.
: STEP ( ^ZLIB:zstream str ^VEC:vector<u8> -- bool ) {: z:^ s:str out:^ :}
   s STR:LEN STEP-AT @ - STEP-FEED min {: k:n :}
   z s STR:DATA STEP-AT @ + k >str STEP-OUT STEP-ROOM SPAN:MAKE
   ZLIB:INFLATE-STEP {: used:n made:n done:bool :}
   done STEP-DONE !
   STEP-OUT made >str out VEC:APPEND
   used STEP-AT +!
   done 0= used made + 0<> and ;

: STEPS ( ^ZLIB:zstream str ^VEC:vector<u8> -- ) {: z:^ s:str out:^ :}
   0 STEP-AT !
   begin z s out STEP 0= until ;

: STEP-INVALID ( ^ZLIB:zstream -- )
   s\" \xFF\xFF" STEP-OUT STEP-ROOM SPAN:MAKE ZLIB:INFLATE-STEP drop drop drop ;
: STEP-BAD ( -- ) [: STEP-INVALID ;] ZLIB:WITH-INFLATE-RAW ;

\ A fresh vector's empty room has a null base.
: STEP-IDLE ( ^ZLIB:zstream -- n n bool ) {: z:^ :}
   FRESH {: v:^ :}
   z NOTHING$ v 0 VEC:EXTEND ZLIB:INFLATE-STEP
   v VEC:DELETE ;

\ The stream is followed by STEP-TAIL$, which the step that ends it leaves
\ unused.
: STEP-CASES ( -- )
   s" a raw stream inflates in steps, 7 bytes in and 13 out at a time" T-LABEL
   STEP-PLAIN STEP-BYTES $400 FILL
   STEP-PLAIN STEP-BYTES >str {: plain:str :}
   FRESH {: packed:^ :}
   plain packed ZLIB:DEFLATE-RAW
   packed VEC:COUNT {: k:n :}
   STEP-TAIL$ packed VEC:APPEND
   packed VEC:BYTES {: s:str :}
   FRESH {: out:^ :}
   [: s out STEPS ;] ZLIB:WITH-INFLATE-RAW
   STEP-DONE @ TTRUE
   STEP-AT @ k T=
   out VEC:BYTES plain T$=
   out VEC:DELETE packed VEC:DELETE
   s" a step over invalid data is a data error" T-LABEL
   [: STEP-BAD ;] ZLIB:E-DATA TTHROWSQ
   s" a step with no input into an empty room answers 0 0 false" T-LABEL
   [: STEP-IDLE ;] ZLIB:WITH-INFLATE-RAW {: used:n made:n done:bool :}
   used 0 T= made 0 T= done TFALSE ;

: OUT-STEP ( ^ZLIB:zstream str ^VEC:vector<u8> n bool -- n bool ) {: z:^ in:str out:^ room:n finish:bool :}
   z in STEP-OUT room SPAN:MAKE finish ZLIB:DEFLATE-STEP {: used:n made:n done:bool :}
   STEP-OUT made >str out VEC:APPEND
   finish 0= if done TFALSE then
   used made + 0<> done or TTRUE used done ;
: COMPRESS ( ^ZLIB:zstream str ^VEC:vector<u8> n n -- ) {: z:^ plain:str out:^ feed:n room:n :}
   0 begin dup plain STR:LEN < while {: at:n :}
      plain at plain STR:LEN at - feed min STR:SLICE {: input:str :}
      z input out room false OUT-STEP drop at +
   repeat drop
   begin z NOTHING$ out room true OUT-STEP nip until ;
: ROUND-STREAM ( str n n -- ) {: plain:str feed:n room:n :}
   FRESH {: packed:^ :} FRESH {: back:^ :}
   [: [: plain packed feed room COMPRESS ;] ZLIB:WITH-DEFLATE-FRAMED
      packed VEC:BYTES back plain STR:LEN ZLIB:INFLATE-FRAMED
      back VEC:BYTES plain T$= ;]
   [: packed VEC:DELETE back VEC:DELETE ;] finally ;
: ABANDON ( ^ZLIB:zstream -- ) {: z:^ :}
   z HELLO$ STEP-OUT STEP-ROOM SPAN:MAKE false ZLIB:DEFLATE-STEP drop 2drop
   -9522 throw ;
: STREAMS ( -- )
   s" streamed deflation across independent input/output boundaries" T-LABEL
   STEP-PLAIN STEP-BYTES $400 FILL
   STEP-PLAIN STEP-BYTES >str {: plain:str :}
   13 1 do plain i i ROUND-STREAM loop
   NOTHING$ 1 1 ROUND-STREAM
   [: [: ABANDON ;] ZLIB:WITH-DEFLATE-FRAMED ;] ZLIB:E-DATA TTHROWSQ
   plain 7 13 ROUND-STREAM ;
PTR-VARIABLE PLAIN

: PLAIN$ ( -- str ) PLAIN @ PAYLOAD-BYTES >str ;
: RELEASE ( ^u8 n -- ) MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ The stream decodes to the payload at exactly its size, and not one byte
\ less; the decoded vector, which the caller deletes, is answered.
: LARGE-BACK ( str [ str ^VEC:vector<u8> n -- ] -- ^VEC:vector<u8> )
   {: packed:str codec :}
   FRESH {: back:^ :}
   packed back PAYLOAD-BYTES codec execute
   back VEC:COUNT PAYLOAD-BYTES T=
   back VEC:BYTES PLAIN$ STR:= TTRUE
   [: packed PAYLOAD-BYTES 1- codec INFLATE-CASE ;] ZLIB:E-CAPACITY TTHROWSQ
   back ;

: LARGE-RAW ( -- )
   s" a 10 MiB payload round-trips" T-LABEL
   FRESH {: packed:^ :}
   PLAIN$ packed ZLIB:DEFLATE-RAW
   packed VEC:BYTES [: ZLIB:INFLATE-RAW ;] LARGE-BACK {: back:^ :}
   back VEC:DELETE packed VEC:DELETE ;

: LARGE-FRAMED ( -- )
   s" a 10 MiB payload round-trips framed" T-LABEL
   FRESH {: packed:^ :}
   PLAIN$ packed ZLIB:DEFLATE-FRAMED
   packed VEC:BYTES [: ZLIB:INFLATE-FRAMED ;] LARGE-BACK
   VEC:DELETE packed VEC:DELETE ;

: LARGE ( -- )
   PAYLOAD-BYTES MEM-ALLOC-BYTES drop PLAIN !
   PLAIN @ PAYLOAD-BYTES $10000 FILL
   LARGE-RAW LARGE-FRAMED
   PLAIN @ PAYLOAD-BYTES RELEASE ;

public
: MAIN ( -- )
   T-RESET
   CRC-CASES LITERAL-CASES STREAM-FAILURES TRUNCATION
   KEEPS SPAN-REJECTIONS
   SMALL-DEFLATE FRAMED-CASES STEP-CASES STREAMS LARGE
   T-REPORT
   s" zlib-source: ok" type cr ;
;package

ZLIB-SOURCE:MAIN
