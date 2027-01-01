\ webp.f - a WebP decoded into 8-bit RGB rows by libwebp's simple decoding
\ API: WebPGetInfo reads its size and WebPDecodeRGBInto writes its pixels
\ into the caller's vector. A WebP with alpha is read without its alpha, as
\ a page render carries none. Every failure throws E-DATA, logged first with
\ the size of what failed; libwebp's simple API states no message.
\ STORAGE CLASS. SCOPE-OWNED: a call's two C ints are a MEM:WITH-RECORD
\ record, released when the call returns or throws.

require src/lib/error.f
require src/lib/le.f
require src/lib/ffi-abi.f
require src/lib/memory.f
require src/lib/vector.f
require src/lib/log.f
require src/lib/adt/nullable.f

package WEBP

private
-10200 constant E-FIRST
-10209 constant E-LAST

public
-10200 s" WebP bytes libwebp cannot encode or decode, or a canvas past a still WebP's 16384 pixels a side"
   ERROR:CODE E-DATA

private

\ WebPGetInfo's width and height, two C ints.
STRUCTURE sides OPAQUE
   BUFFER bytes 8
;STRUCTURE

4 constant HEIGHT-AT
3 constant RGB-BYTES
\ A still WebP's sides take 14 bits, 16384 at most. WebPGetInfo answers an
\ animation's canvas, or one whose image is cut off, which libwebp rejects.
16384 constant SIDE-MAX

VERSIONED-LIBRARY webp 7
FUNCTION: C-INFO WebPGetInfo ( str ^u8 ^u8 -- i32 ) ;FUNCTION
\ The second str is the vector's bytes, which libwebp fills; the i32 is the
\ stride of a row in bytes.
FUNCTION: C-DECODE WebPDecodeRGBInto
   ( str str i32 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-ENCODE WebPEncodeLosslessBGRA ( ^u8 i32 i32 i32 ^u8 -- n ) ;FUNCTION
FUNCTION: C-FREE WebPFree ( ^u8 -- ) ;FUNCTION

: LOG-OPEN ( -- ) LOG:ERROR s" webp" LOG:LINE ;

: REJECTED ( str -- )
   {: src:str :}
   LOG-OPEN s" libwebp rejected the header of " LOG:TEXT+
   src STR:LEN LOG:INT+ s"  bytes" LOG:TEXT+ LOG:;LINE
   E-DATA throw ;

: TOO-LARGE ( n n -- )
   {: w:n h:n :}
   LOG-OPEN w LOG:INT+ s"  by " LOG:TEXT+ h LOG:INT+
   s"  pixels pass libwebp's 16384 a side" LOG:TEXT+ LOG:;LINE
   E-DATA throw ;

: UNDECODED ( str n n -- )
   {: src:str w:n h:n :}
   LOG-OPEN s" libwebp cannot decode " LOG:TEXT+ w LOG:INT+
   s"  by " LOG:TEXT+ h LOG:INT+ s"  pixels from " LOG:TEXT+
   src STR:LEN LOG:INT+ s"  bytes" LOG:TEXT+ LOG:;LINE
   E-DATA throw ;

\ The width and height the header states, checked before the vector grows.
: SIDES ( ^sides str -- n n )
   {: s:^ src:str :}
   s BYTE-VIEW {: p:^ :}
   src p p HEIGHT-AT + C-INFO 0= if src REJECTED then
   p LE:U32@  p HEIGHT-AT + LE:U32@ {: w:n h:n :}
   w SIDE-MAX >  h SIDE-MAX >  or if w h TOO-LARGE then
   w h ;

: DECODE ( str ^VEC:vector<u8> -- n n )
   {: src:str v:^ :}
   [type] sides [: src SIDES ;] MEM:WITH-RECORD {: w:n h:n :}
   v w h * RGB-BYTES * VEC:RESIZE-N
   src v VEC:BYTES w RGB-BYTES * C-DECODE MATCH nullable
      none OF src w h UNDECODED ENDOF
      some OF drop ENDOF
   ;MATCH
   w h ;

public

\ Replaces the vector's bytes with the WebP's pixels as 8-bit RGB rows, top
\ row first, no padding, and answers its width and height. The source must
\ not lie in the vector's block. On a throw the vector is empty.
: DECODE-RGB ( str ^VEC:vector<u8> -- n n )
   {: src:str v:^ :}
   [: src v DECODE ;] catch {: rc:n :}
   rc 0<> if v 0 VEC:RESIZE rc throw then ;
private
STRUCTURE encoded OPAQUE DERIVE addr
   FIELD data nullable<u8>
;STRUCTURE
: ENCODE-IN ( ^encoded str n n n [ str -- ] -- )
   {: e:^ src:str w:n h:n stride:n sink :}
   NULLABLE:NONE e ENCODED-DATA !
   src STR:DATA w h stride e ENCODED-DATA BYTE-VIEW C-ENCODE {: n:n :}
   e ENCODED-DATA @ MATCH nullable
      none OF E-DATA throw ENDOF
      some OF {: p:^ :}
         [: n 0 <= if E-DATA throw then p n >str sink execute ;]
         [: p C-FREE ;] finally
      ENDOF
   ;MATCH ;
public
\ Encode straight-alpha BGRA with WebP's simple lossless API (alpha-zero RGB
\ may be normalised). The callback borrows the
\ compressed bytes synchronously; the native result is then freed.
: ENCODE-BGRA ( str n n n [ str -- ] -- )
   {: src:str w:n h:n stride:n sink :}
   w 0 <= h 0 <= or w SIDE-MAX > or h SIDE-MAX > or if E-DATA throw then
   stride w 4 * < stride $7FFFFFFF > or stride src STR:LEN h / > or if E-DATA throw then
   [type] encoded [: src w h stride sink ENCODE-IN ;] MEM:WITH-RECORD ;

;package
