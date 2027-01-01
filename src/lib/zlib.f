\ zlib.f - raw DEFLATE (RFC 1951), zlib-framed DEFLATE (RFC 1950) and CRC-32
\ by libz. A one-shot word reads its source and appends to the caller's vector:
\ deflate the whole stream, inflate at most the count it is given. A failure
\ rethrows its code and leaves COUNT as it was, earlier bytes intact. The
\ source must not lie in the vector's block: growing it may move the block.
\ INFLATE-RAW-OPEN answers a raw inflater, fed in pieces through INFLATE-STEP,
\ that INFLATE-CLOSE ends; WITH-INFLATE-RAW lends one to its body. libz
\ allocates from init to the matching *End, which every path of a one-shot
\ word and of WITH-INFLATE-RAW reaches.
\ STORAGE CLASS. TASK-LOCAL: the one-shot words' z_stream and the overflow
\ byte are TASK:+USER slots, cleared after every call, so no address survives
\ into a saved image. CALLER-OWNED: an INFLATE-RAW-OPEN stream and its libz
\ state live in heap memory until INFLATE-CLOSE.

require src/lib/error.f
require src/lib/le.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/arena.f

package ZLIB
public

-9520 constant E-FIRST
-9529 constant E-LAST
-9520 s" a negative most, or a length or bound past 32 bits"
   ERROR:CODE E-SIZE
-9521 s" the expanded stream is longer than the most the caller allows"
   ERROR:CODE E-CAPACITY
-9522 s" invalid, truncated or trailing compressed data" ERROR:CODE E-DATA
-9523 s" libz reports Z_MEM_ERROR" ERROR:FAULT E-MEMORY
-9524 s" a libz version, layout or state error, or an unexpected libz status" ERROR:FAULT E-ABI

private

\ z_stream: pointers are eight bytes, uInt four, and uLong a C long: four
\ bytes on Windows (LLP64), eight on Linux and macOS (LP64).
HB-TARGET-WINDOWS? [if]
88 constant Z-BYTES
16 constant NEXT-OUT-AT
24 constant AVAIL-OUT-AT
28 constant TOTAL-OUT-AT
: TOTAL-AT@ ( ^u8 -- n ) LE:U32@ ;
[then]
HB-TARGET-WINDOWS? 0= [if]
112 constant Z-BYTES
24 constant NEXT-OUT-AT
32 constant AVAIL-OUT-AT
40 constant TOTAL-OUT-AT
: TOTAL-AT@ ( ^u8 -- n ) LE:U64@ ;
[then]
0 constant NEXT-IN-AT
8 constant AVAIL-IN-AT

public

STRUCTURE zstream OPAQUE
   BUFFER bytes Z-BYTES
;STRUCTURE

private

$FFFFFFFF constant U32-MAX

0 constant Z-OK
1 constant Z-STREAM-END
2 constant Z-NEED-DICT
-3 constant Z-DATA-ERROR
-4 constant Z-MEM-ERROR
-5 constant Z-BUF-ERROR
0 constant Z-NO-FLUSH
4 constant Z-FINISH
-1 constant Z-DEFAULT-COMPRESSION
8 constant Z-DEFLATED
-15 constant RAW-WINDOW     \ negative window bits select raw framing
15 constant FRAMED-WINDOW   \ positive window bits select the RFC 1950 header and Adler-32 trailer
8 constant MEM-LEVEL
0 constant Z-DEFAULT-STRATEGY

TASK:+USER STREAM zstream
TASK:+USER PROBE u8
: FIELD-AT ( ^zstream n -- ^u8 ) swap BYTE-VIEW + ;
: AVAIL-IN@ ( ^zstream -- n ) AVAIL-IN-AT FIELD-AT LE:U32@ ;
: AVAIL-IN! ( n ^zstream -- ) AVAIL-IN-AT FIELD-AT LE:U32! ;
: AVAIL-OUT@ ( ^zstream -- n ) AVAIL-OUT-AT FIELD-AT LE:U32@ ;
: AVAIL-OUT! ( n ^zstream -- ) AVAIL-OUT-AT FIELD-AT LE:U32! ;
: TOTAL-OUT@ ( -- n ) STREAM TOTAL-OUT-AT FIELD-AT TOTAL-AT@ ;
: PTR! ( ^u8 ^zstream n -- ) FIELD-AT swap NULL-PTR - swap LE:U64! ;
: NEXT-IN! ( ^u8 ^zstream -- ) NEXT-IN-AT PTR! ;
: NEXT-OUT! ( ^u8 ^zstream -- ) NEXT-OUT-AT PTR! ;

\ The only asserted effects are exact C entry points; Habu owns every check.
HB-TARGET-WINDOWS? [if] LIBRARY $ORIGIN/zlib1.dll [then]
HB-TARGET-WINDOWS? 0= [if] VERSIONED-LIBRARY z 1 [then]
FUNCTION: C-VERSION zlibVersion ( -- ^u8 ) ;FUNCTION
FUNCTION: C-CRC32 crc32 ( n str -- n ) ;FUNCTION
FUNCTION: C-INFLATE-INIT inflateInit2_ ( ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: C-INFLATE inflate ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: C-INFLATE-END inflateEnd ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-DEFLATE-INIT deflateInit2_ ( ^u8 n n n n n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: C-DEFLATE deflate ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: C-DEFLATE-END deflateEnd ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-BOUND deflateBound ( ^u8 n -- u32 ) ;FUNCTION

\ Null allocator callbacks select libz's own malloc and free.
: CLEAR ( -- )
   [type] zstream width>n 0 ?do 0 STREAM BYTE-VIEW i + c! loop
   0 PROBE c! ;


\ libz counts lengths in 32 bits.
: SPAN-CHECK ( str -- ) {: s:str :}
   s STR:LEN U32-MAX > if E-SIZE throw then ;

\ A framed stream that asks for a preset dictionary is data no caller can
\ supply one for.
: FAIL ( n -- )
   dup Z-DATA-ERROR = if drop E-DATA throw then
   dup Z-NEED-DICT = if drop E-DATA throw then
   Z-MEM-ERROR = if E-MEMORY throw then
   E-ABI throw ;

\ A failed init owns nothing, so no *End follows it.
: INIT-CHECK ( n -- )
   dup Z-OK = if drop exit then
   FAIL ;

\ The caller has checked both lengths fit libz's 32 bits; libz rejects a null
\ next_out even where there is no room.
: AIM ( ^zstream str str -- )
   {: z:^ src:str dst:str :}
   src STR:DATA z NEXT-IN! src STR:LEN z AVAIL-IN!
   dst STR:DATA dst STR:LEN 0= if drop PROBE then z NEXT-OUT!
   dst STR:LEN z AVAIL-OUT! ;

: STAGE ( str str -- )
   {: src:str dst:str :}
   CLEAR
   STREAM src dst AIM ;

\ The *End status of an operation that succeeded. After a failure the caught
\ code is the report: abandoning an unfinished deflater ends with Z_DATA_ERROR.
: END-CHECK ( n -- ) Z-OK <> if E-ABI throw then ;

: DEFLATER-INIT ( ^zstream n -- ) {: z:^ window:n :}
   z BYTE-VIEW Z-DEFAULT-COMPRESSION Z-DEFLATED window MEM-LEVEL
   Z-DEFAULT-STRATEGY C-VERSION [type] zstream width>n C-DEFLATE-INIT
   INIT-CHECK ;

: DEFLATE-OPEN ( n -- ) STREAM swap DEFLATER-INIT ;

: INFLATE-OPEN ( ^zstream n -- ) {: z:^ window:n :}
   z BYTE-VIEW window C-VERSION [type] zstream width>n C-INFLATE-INIT
   INIT-CHECK ;

: BOUND ( n -- n ) STREAM BYTE-VIEW swap C-BOUND ;

: STALLED? ( n -- bool ) dup Z-OK = swap Z-BUF-ERROR = or ;

: ENDED ( -- n )
   STREAM AVAIL-IN@ 0<> if E-DATA throw then
   TOTAL-OUT@ ;

\ The room is full, or there was none, and the stream has not ended. One
\ more byte of room tells completion from an overrun without exposing
\ anything past the most the caller allows.
: PROBE-STEP ( -- n )
   PROBE STREAM NEXT-OUT! 1 STREAM AVAIL-OUT!
   STREAM BYTE-VIEW Z-FINISH C-INFLATE {: status:n :}
   status Z-STREAM-END = if
      STREAM AVAIL-OUT@ 0= if E-CAPACITY throw then
      ENDED exit
   then
   status STALLED? 0= if status FAIL then
   STREAM AVAIL-OUT@ 0= if E-CAPACITY throw then
   E-DATA throw ;

\ Z_FINISH lets a stream that completes in this call skip libz's window. A
\ stall with room left means the input ran out first: truncated.
: INFLATE-RUN ( -- n )
   STREAM AVAIL-OUT@ 0= if PROBE-STEP exit then
   STREAM BYTE-VIEW Z-FINISH C-INFLATE {: status:n :}
   status Z-STREAM-END = if ENDED exit then
   status STALLED? 0= if status FAIL then
   STREAM AVAIL-OUT@ 0<> if E-DATA throw then
   PROBE-STEP ;

\ With Z_FINISH, all input supplied and libz's bound for room, deflate ends
\ in this call; a stall short of the end is a libz contract breach.
: DEFLATE-RUN ( -- n )
   STREAM BYTE-VIEW Z-FINISH C-DEFLATE {: status:n :}
   status Z-STREAM-END = if TOTAL-OUT@ exit then
   status STALLED? 0= if status FAIL then
   E-ABI throw ;

: BOUND-SESSION ( n n -- n )
   CLEAR DEFLATE-OPEN
   [: BOUND ;] catch {: rc:n :}
   STREAM BYTE-VIEW C-DEFLATE-END {: status:n :}
   rc 0<> if rc throw then
   status END-CHECK ;

: DEFLATE-SESSION ( n -- n )
   DEFLATE-OPEN
   [: DEFLATE-RUN ;] catch {: rc:n :}
   STREAM BYTE-VIEW C-DEFLATE-END {: status:n :}
   rc 0<> if rc throw then
   status END-CHECK ;

: INFLATE-SESSION ( n -- n )
   STREAM swap INFLATE-OPEN
   [: INFLATE-RUN ;] catch {: rc:n :}
   STREAM BYTE-VIEW C-INFLATE-END {: status:n :}
   rc 0<> if rc throw then
   status END-CHECK ;

\ A bound past 32 bits, cut to them as a Windows uLong is, lands below the
\ source length.
: BOUND-FOR ( n n -- n ) {: n:n window:n :}
   n window [: BOUND-SESSION ;] [: CLEAR ;] finally
   dup n < if E-SIZE throw then ;

: DEFLATE-INTO ( str str n -- n )
   {: src:str dst:str window:n :}
   window src dst [: STAGE DEFLATE-SESSION ;] [: CLEAR ;] finally ;

: INFLATE-INTO ( str str n -- n )
   {: src:str dst:str window:n :}
   window src dst [: STAGE INFLATE-SESSION ;] [: CLEAR ;] finally ;

: DEFLATE-FOR ( str ^VEC:vector<u8> n -- )
   {: src:str v:^ window:n :}
   src SPAN-CHECK
   src STR:LEN window BOUND-FOR {: room:n :}
   v VEC:COUNT {: old:n :}
   [: src v room VEC:EXTEND-N SPAN:$ window DEFLATE-INTO ;] catch
   dup 0<> if nip v old VEC:RESIZE-N throw then
   drop old + v swap VEC:RESIZE-N ;

: INFLATE-FOR ( str ^VEC:vector<u8> n n -- )
   {: src:str v:^ most:n window:n :}
   src SPAN-CHECK
   most 0 < most U32-MAX > or if E-SIZE throw then
   v VEC:COUNT {: old:n :}
   [: src v most VEC:EXTEND-N SPAN:$ window INFLATE-INTO ;] catch
   dup 0<> if nip v old VEC:RESIZE-N throw then
   drop old + v swap VEC:RESIZE-N ;

: RUN-BODY ( R ^zstream [ R ^zstream -- S ] -- S ) execute ;

public

\ The finalized IEEE CRC-32 of bytes whose earlier part's CRC-32 is crc,
\ followed by these bytes, so a stream's CRC-32 is fed piece by piece from 0;
\ crc itself for no bytes.
: CRC32-FEED ( u32 str -- u32 ) {: crc:u32 s:str :}
   s SPAN-CHECK
   crc s C-CRC32 >U32 ;

\ The finalized IEEE CRC-32; zero for no bytes.
: CRC32 ( str -- u32 ) 0 swap CRC32-FEED ;

\ Default compression, method 8, window bits -15, memory level 8, default
\ strategy.
: DEFLATE-RAW ( str ^VEC:vector<u8> -- ) RAW-WINDOW DEFLATE-FOR ;

\ Exactly one complete raw stream that uses the whole source, at most n
\ bytes expanded.
: INFLATE-RAW ( str ^VEC:vector<u8> n -- ) RAW-WINDOW INFLATE-FOR ;

\ DEFLATE-RAW's settings in the zlib wrapper, window bits +15: a 78 header,
\ no dictionary and a big-endian Adler-32 trailer.
: DEFLATE-FRAMED ( str ^VEC:vector<u8> -- ) FRAMED-WINDOW DEFLATE-FOR ;

\ Exactly one complete zlib stream that uses the whole source; libz checks
\ its method, window, header check and Adler-32, at most n bytes expanded. A
\ preset dictionary is rejected.
: INFLATE-FRAMED ( str ^VEC:vector<u8> n -- ) FRAMED-WINDOW INFLATE-FOR ;

private
: OPEN-INFLATER ( n -- ^zstream )
   {: window:n :}
   HEAP:ALLOCATOR [type] zstream ALLOC:NEW {: z:^ :}
   [: z window INFLATE-OPEN ;] catch {: code:n :}
   code 0<> if HEAP:ALLOCATOR z ALLOC:DELETE code throw then z ;

public
\ Incremental inflater, with framing owned by libz. Its caller supplies
\ bounded input and output spans to INFLATE-STEP and checks completion.
: INFLATE-RAW-OPEN ( -- ^zstream ) RAW-WINDOW OPEN-INFLATER ;
: INFLATE-FRAMED-OPEN ( -- ^zstream ) FRAMED-WINDOW OPEN-INFLATER ;

\ Ends a stream INFLATE-RAW-OPEN answered and frees it, even when libz
\ reports the end failed.
: INFLATE-CLOSE ( ^zstream -- ) {: z:^ :}
   z BYTE-VIEW C-INFLATE-END {: status:n :}
   HEAP:ALLOCATOR z ALLOC:DELETE
   status END-CHECK ;

\ Runs the body on a raw inflater and ends it when the body returns or
\ throws; a failed open runs no body.
: WITH-INFLATE-RAW ( R [ R &^zstream -- S ] -- S )
   {: body :}
   INFLATE-RAW-OPEN {: z:^ :}
   z body [: RUN-BODY ;] [: z INFLATE-CLOSE ;] finally ;

\ As WITH-INFLATE-RAW, for one zlib-framed stream.
: WITH-INFLATE-FRAMED ( R [ R &^zstream -- S ] -- S )
   {: body :}
   INFLATE-FRAMED-OPEN {: z:^ :}
   z body [: RUN-BODY ;] [: z INFLATE-CLOSE ;] finally ;

private
: OPEN-DEFLATER ( n -- ^zstream ) {: window:n :}
   HEAP:ALLOCATOR [type] zstream ALLOC:NEW {: z:^ :}
   [: z window DEFLATER-INIT ;] catch {: code:n :}
   code 0<> if HEAP:ALLOCATOR z ALLOC:DELETE code throw then z ;
public
: DEFLATE-RAW-OPEN ( -- ^zstream ) RAW-WINDOW OPEN-DEFLATER ;
: DEFLATE-FRAMED-OPEN ( -- ^zstream ) FRAMED-WINDOW OPEN-DEFLATER ;
\ End may report DATA_ERROR when a live compressor is abandoned after a
\ failing sink. That is normal cleanup, not a second error or leaked state.
: DEFLATE-CLOSE ( ^zstream -- ) {: z:^ :}
   z BYTE-VIEW C-DEFLATE-END {: code:n :}
   HEAP:ALLOCATOR z ALLOC:DELETE
   code Z-DATA-ERROR <> if code END-CHECK then ;
: WITH-DEFLATE-RAW ( R [ R &^zstream -- S ] -- S ) {: body :}
   DEFLATE-RAW-OPEN {: z:^ :}
   z body [: RUN-BODY ;] [: z DEFLATE-CLOSE ;] finally ;
: WITH-DEFLATE-FRAMED ( R [ R &^zstream -- S ] -- S ) {: body :}
   DEFLATE-FRAMED-OPEN {: z:^ :}
   z body [: RUN-BODY ;] [: z DEFLATE-CLOSE ;] finally ;
\ Incremental compression into caller-owned output, the same framing and
\ lifetime as the inflater. Pass finish only for the last input, repeating
\ with its unused suffix or empty input until done. No source is retained.
: DEFLATE-STEP ( ^zstream str SPAN:span<u8> bool -- n n bool )
   {: z:^ src:str dst:SPAN:span<u8> finish:bool :}
   src SPAN-CHECK dst SPAN:$ {: out:str :} out SPAN-CHECK
   z src out AIM
   z BYTE-VIEW finish if Z-FINISH else Z-NO-FLUSH then C-DEFLATE {: status:n :}
   status Z-STREAM-END = status STALLED? or 0= if status FAIL then
   src STR:LEN z AVAIL-IN@ - out STR:LEN z AVAIL-OUT@ - status Z-STREAM-END = ;
\ Answers bytes used/made and true at the stream end; 0 0 false means stalled.
: INFLATE-STEP ( ^zstream str SPAN:span<u8> -- n n bool )
   SPAN:$ {: z:^ src:str dst:str :}
   src SPAN-CHECK dst SPAN-CHECK
   z src dst AIM
   z BYTE-VIEW Z-NO-FLUSH C-INFLATE {: status:n :}
   status Z-STREAM-END = status STALLED? or 0= if status FAIL then
   src STR:LEN z AVAIL-IN@ -
   dst STR:LEN z AVAIL-OUT@ -
   status Z-STREAM-END = ;

private
: EACH-CHUNK ( str [ str -- ] SPAN:span<u8> ^zstream -- n )
   {: source:str sink buffer z:^ :}
   0 0 begin {: at:n total:n :}
      source STR:LEN at - 65536 min {: wanted:n :}
      z source at wanted STR:SLICE buffer INFLATE-STEP {: used:n made:n done:bool :}
      total 9223372036854775807 made - > if E-SIZE throw then
      made 0<> if buffer made SPAN:TAKE SPAN:$ sink execute then
      done if at used + source STR:LEN <> if E-DATA throw then total made + exit then
      used made + 0= if E-DATA throw then at used + total made +
   again ;

public
\ Deliver a complete framed stream to a synchronous sink in borrowed chunks.
\ The sink must consume each chunk before returning; the buffer is reused.
\ The result counts expanded bytes. No complete output is allocated here.
: INFLATE-FRAMED-EACH ( str [ str -- ] -- n )
   {: data:str sink :} ARENA:NEW {: a:^ :}
   [: data sink a 16384 ARENA:ALLOC SPAN:MAKE [: EACH-CHUNK ;] WITH-INFLATE-FRAMED ;]
   [: a ARENA:RELEASE ;] finally ;

;package
