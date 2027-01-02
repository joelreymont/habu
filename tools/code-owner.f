\ code-owner.f - turn a live code address into the records that own it. Runs inside
\ the engine under study: code-region addresses have no external symbols, and each
\ record holds its routine's start and length. Every owner is reported, as an
\ `EXPORT` alias or `;does` companion can cover one routine twice. REGION-OWNER.
\ takes a region offset, which is stable across ASLR runs.
\   <engine> --load tools/code-owner-main.f -- <hex-or-decimal region offset>

require src/lib/fmt.f                        \ FMT:.INT
require src/habu/boot-cells.f

package CODE-OWNER

private

variable HITS

: SPAN? ( n ^n -- bool ) {: a:n r:^ :}
   \ a package record's [0] is a wid, not code
   r XREF-WORDLIST BOOT:NAMESPACE-WL = if 0 0= 0= exit then
   r XREF-RETIRED? if 0 0= 0= exit then
   a r XREF-START >=  a r XREF-START r XREF-CODE-BYTES + <  and ;

: RECORD. ( n ^n -- ) {: a:n r:^ :}
   s" owner=" type r XREF-NAME$ type
   s"  wid=" type r XREF-WORDLIST FMT:.INT
   s"  start=" type r XREF-START FMT:.INT
   s"  len=" type r XREF-CODE-BYTES FMT:.INT
   s"  off=" type a r XREF-START - FMT:.INT cr ;

public

\ The code region's base in this run, so a caller can turn its own offsets into
\ addresses the way REGION-OWNER. does.
: BASE ( -- n ) CODE:START ;

\ Every record whose routine contains `a`. Prints one line each and answers how
\ many there were, so a caller can tell "no owner" (a primitive in the loaded
\ __text, or an address in no routine at all) from a silent success.
: AT ( n -- n ) {: a:n :}
   0 HITS !
   ndict@ 0 ?do
      i XREF-REC {: r:^ :}
      a r SPAN? if  a r RECORD.  1 HITS +!  then
   loop
   HITS @ ;

: AT. ( n -- ) {: a:n :}
   s" addr=" type a FMT:.INT
   s"  region-off=" type a BASE - FMT:.INT cr
   a AT 0= if s" no record owns it - a primitive in __text, or not in a routine" type cr then ;

: REGION-OWNER. ( n -- ) {: off:n :}
   BASE off + AT. ;

;package
