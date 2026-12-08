\ webp-test.f - WEBP:DECODE-RGB on a lossless WebP Pillow wrote, on its
\ bytes cut short, on bytes that are no WebP and on an animation's canvas
\ past a still's 16384 a side.
\ Run: bin/hb --load src/lib/webp-test.f

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/webp.f

package WEBP-TEST
private

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ Three by two pixels, lossless: FF0000 00FF00 0000FF over 0A141E FFFFFF
\ 000000, written by Pillow's Image.save(lossless=True).
: LOSSLESS ( -- ^VEC:vector<u8> )
   FRESH {: v:^ :}
   s\" RIFF\x38\x00\x00\x00WEBPVP8L\x2B\x00\x00\x00\x2F\x02\x40\x00"
   v VEC:APPEND
   s\" \x00\x2F\x20\x10\x20\x88\xF0\x9F\x6A\x43\x48\x90\xD0\xFD\xBF\x57"
   v VEC:APPEND
   s\" \x81\x00\x41\x89\xFF\x4A\xF3\x1F\x20\x36\x39\xB6\x0A\x04\x02\x64"
   v VEC:APPEND
   s\" \x88\x16\x2D\x22\xFA\x1F\x39\x00" v VEC:APPEND
   v ;

: PIXELS$ ( -- str )
   s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\x0A\x14\x1E\xFF\xFF\xFF\x00\x00\x00" ;

\ An animation's header alone, its canvas 16385 by 1: sides less one as
\ three little-endian bytes each, the width one past a still's 16384.
: CANVAS$ ( -- str )
   s\" RIFF\x16\x00\x00\x00WEBPVP8X\x0A\x00\x00\x00\x02\x00\x00\x00\x00\x40\x00\x00\x00\x00" ;

: STALE ( -- ^VEC:vector<u8> )
   FRESH {: out:^ :}
   s" stale" out VEC:APPEND
   out ;

: DECODES ( -- )
   s" a lossless WebP replaces the vector's bytes with its rows" T-LABEL
   LOSSLESS {: webp:^ :}
   STALE {: out:^ :}
   webp VEC:BYTES out WEBP:DECODE-RGB
   2 T=  3 T=
   out VEC:BYTES PIXELS$ T$=
   out VEC:DELETE  webp VEC:DELETE ;

\ The bytes throw WEBP:E-DATA and leave the vector empty.
: REJECTS ( str -- )
   {: src:str :}
   STALE {: out:^ :}
   [: src out WEBP:DECODE-RGB drop drop ;] WEBP:E-DATA TTHROWSQ
   out VEC:COUNT 0 T=
   out VEC:DELETE ;

\ The WebP's first bytes, as many as the quotation makes of its length.
: CUT ( [ n -- n ] -- )
   {: keep :}
   LOSSLESS {: webp:^ :}
   webp VEC:SPAN  webp VEC:COUNT keep execute  SPAN:TAKE SPAN:$ REJECTS
   webp VEC:DELETE ;

\ 20 bytes end at the VP8L chunk's header; 10 short of the end is inside
\ the pixel data, past the header WebPGetInfo reads.
: TRUNCATED ( -- )
   s" bytes cut inside the header throw WEBP:E-DATA" T-LABEL
   [: drop 20 ;] CUT
   s" bytes cut inside the pixel data throw WEBP:E-DATA" T-LABEL
   [: 10 - ;] CUT ;

: NOT-WEBP ( -- )
   s" bytes that are no WebP throw WEBP:E-DATA" T-LABEL
   s" GIF89a, not a WebP at all" REJECTS ;

: TOO-LARGE ( -- )
   s" a canvas past 16384 a side throws before the vector grows" T-LABEL
   STALE {: out:^ :}
   out VEC:CAP {: room:n :}
   [: CANVAS$ out WEBP:DECODE-RGB drop drop ;] WEBP:E-DATA TTHROWSQ
   out VEC:COUNT 0 T=
   out VEC:CAP room T=
   out VEC:DELETE ;

public
: RUN ( -- )
   T-RESET
   DECODES TRUNCATED NOT-WEBP TOO-LARGE
   T-REPORT ;
;package

WEBP-TEST:RUN
