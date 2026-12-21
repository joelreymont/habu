\ src/arch/wasm/kernel-words.f on the host: a SAME case runs an engine name and the word WKMAP
\ (kernel-map.f) answers for it. Every case's engine spelling is one program and
\ every map spelling another, each run in one child; both exit 0 with nothing on
\ stderr and print each case's bytes alike, a case's record ended by a NUL.

require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/process.f
require src/arch/wasm/kernel-map.f
require src/lib/time.f

package WKERNEL-TEST
private

$4000 constant CAP
create EPROG CAP allot                 \ the engine spellings' program
TYPED-VARIABLE EPROG-U len
create MPROG CAP allot                 \ the map spellings' program
TYPED-VARIABLE MPROG-U len
create LABELS CAP allot                \ the cases' labels, each ended by a NUL
TYPED-VARIABLE LABELS-U len

DYNAMIC-BUFFER OUT-E u8
DYNAMIC-BUFFER ERR-E u8

: EPROG+ ( str -- )  EPROG CAP EPROG-U BUF-APPEND ;
: MPROG+ ( str -- )  MPROG CAP MPROG-U BUF-APPEND ;
: LABEL+ ( str -- )  LABELS CAP LABELS-U BUF-APPEND  0 LABELS CAP LABELS-U BUF-APPEND-C ;

: EPROG$ ( -- str )  EPROG EPROG-U BUF-LEN@ >str ;
: MPROG$ ( -- str )  MPROG MPROG-U BUF-LEN@ >str ;
: LABELS$ ( -- str )  LABELS LABELS-U BUF-LEN@ >str ;

\ The word the map names for an engine name; an empty spelling is a failed case.
: WORD$ ( str -- str )
   WKMAP:WORD-OF {: w:str :}
   w STR:LEN 0= if  s" the map answers a word" T-LABEL  false TTRUE  then
   w ;

\ The program text args, w and tail, its record ended by a NUL.
: CASE$ ( str str str -- str )
   {: a:str w:str t:str :}
   SB-RESET  a SB-APPEND  s"  " SB-APPEND  w SB-APPEND
   s"  " SB-APPEND  t SB-APPEND  S\"  0 emit\n" SB-APPEND  SB$ ;

\ The program run in a child that loads WKWORDS and BITS>REALS: its stdout and
\ stderr, valid until the next CHILD, and its exit status.
: CHILD ( str -- str str n )
   {: p:str :}
   SB-RESET
   s\" require src/arch/wasm/kernel-words.f\n" SB-APPEND
   s\" require test/wasm/kernel-reals.f\n" SB-APPEND
   p SB-APPEND
   SB$  TIME:FOREVER  SUBJECT:RUN
   PROCESS:ENDING>RC RC>N ;

\ s copied to dst, which has room for it.
: KEEP ( str ^u8 -- str ) {: s:str dst:^ :}
   s STR:DATA dst s STR:LEN BYTE-COPY
   dst s STR:LEN >str ;

\ CHILD, its streams copied so they outlive the next CHILD.
: ENGINE ( str -- str str n )
   CHILD {: o:str e:str rc:n :}
   o STR:LEN OUT-E-RESERVE  e STR:LEN ERR-E-RESERVE
   o 0 OUT-E KEEP  e 0 ERR-E KEEP  rc ;

\ The engine name on args, its results consumed by tail, against the word the
\ map names for it: one case of each program.
: SAME ( str str str -- )
   {: a:str nm:str t:str :}
   SB-RESET  a SB-APPEND  s"  " SB-APPEND  nm SB-APPEND  SB$ LABEL+
   a nm t CASE$ EPROG+
   a nm WORD$ t CASE$ MPROG+ ;

: INTEGERS ( -- )
   s" 0" s" ." s" " SAME
   s" 7" s" ." s" " SAME
   s" -7" s" ." s" " SAME
   s" 1234567890" s" ." s" " SAME
   s" $8000000000000000" s" ." s" " SAME
   s" $7FFFFFFFFFFFFFFF" s" ." s" " SAME
   s" 0" s" u." s" " SAME
   s" 10" s" u." s" " SAME
   s" -1" s" u." s" " SAME
   s" $8000000000000000" s" u." s" " SAME ;

\ Each real by its bits.
: REALS ( -- )
   s" $3FF8000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ 1.5
   s" $C004000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ -2.5
   s" $4008800000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ 3.0625, a fraction that pads
   s" $405EDD2F1A9FBE77 IEEE754:BITS>F64" s" f." s" " SAME   \ 123.456, one that truncates
   s" $3EB0C6F7A0B5ED8D IEEE754:BITS>F64" s" f." s" " SAME   \ 1e-6, at the sixth digit
   s" $0000000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ +0.0
   s" $8000000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ -0.0
   s" $7FF8000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ a NaN
   s" $FFF8000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ a NaN, bit 63 set
   s" $7FF0000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ +inf
   s" $FFF0000000000000 IEEE754:BITS>F64" s" f." s" " SAME   \ -inf
   s" $43E0000000000000 IEEE754:BITS>F64" s" f." s" " SAME ; \ 2^63, past MAX-N

\ fma on three doubles' bits: the answer's bits, or `nan` through `f.`, as a
\ made NaN's sign and payload are the target's.
: FMA-BITS ( str -- ) s" fma" s" IEEE754:F64>BITS ." SAME ;
: FMA-NAN ( str -- ) s" fma" s" f." SAME ;

: FMAS ( -- )
   s" $3FF0000000000001 $3FF0000000000001 $BFF0000000000002 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $4008000000000000 $4010000000000000 $C028000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $C008000000000000 $4010000000000000 $4028000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $8000000000000000 $4014000000000000 $8000000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $8000000000000000 $4014000000000000 0 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" 0 $C014000000000000 $8000000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $3FEFFFFFFFFFFFFF $0010000000000000 0 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $3FEFFFFFFFFFFFFF $0010000000000000 $8000000000000001 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $3FF0000000000001 $0010000000000000 $8010000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $7FEFFFFFFFFFFFFF $3FF0000000000000 $7C90000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $7FEFFFFFFFFFFFFF $4000000000000000 0 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $C000000000000000 $7FF0000000000000 $3FF0000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $3FF0000000000000 $3FF0000000000000 $FFF0000000000000 WKERNEL-TEST:BITS>REALS" FMA-BITS
   s" $7FF0000000000000 $4000000000000000 $FFF0000000000000 WKERNEL-TEST:BITS>REALS" FMA-NAN
   s" $7FF8000000000000 $3FF0000000000000 $3FF0000000000000 WKERNEL-TEST:BITS>REALS" FMA-NAN
   s" $3FF0000000000000 $3FF0000000000000 $FFF8000000000000 WKERNEL-TEST:BITS>REALS" FMA-NAN
   s" $7FF0000000000000 0 $3FF0000000000000 WKERNEL-TEST:BITS>REALS" FMA-NAN
   s" 0 $FFF0000000000000 $7FF8000000000000 WKERNEL-TEST:BITS>REALS" FMA-NAN ;

: TEXT ( -- )
   s\" s\" kernel words\" " s" type" s" " SAME
   s\" s\" \" " s" type" s" " SAME
   s" " s" cr" s" " SAME
   s" " s" space" s" " SAME ;

: NUMBERS ( -- )
   s" 5" s" negate" s" ." SAME
   s" $8000000000000000" s" negate" s" ." SAME
   s" -7" s" abs" s" ." SAME
   s" 7" s" abs" s" ." SAME
   s" $8000000000000000" s" abs" s" ." SAME
   s" 3 5" s" min" s" ." SAME
   s" 5 3" s" min" s" ." SAME
   s" $8000000000000000 $7FFFFFFFFFFFFFFF" s" min" s" ." SAME
   s" 7 2" s" /mod" s" . ." SAME
   s" -7 2" s" /mod" s" . ." SAME
   s" 7 -2" s" /mod" s" . ." SAME
   s" -7 -2" s" /mod" s" . ." SAME
   s" $8000000000000000 -1" s" /mod" s" . ." SAME
   s" variable V 5 V" s" +!" s" V @ ." SAME ;

: TESTS ( -- )
   s" -1" s" 0<" s" bool>n ." SAME
   s" 0" s" 0<" s" bool>n ." SAME
   s" $8000000000000000" s" 0<" s" bool>n ." SAME
   s" 0" s" 0<>" s" bool>n ." SAME
   s" -1" s" 0<>" s" bool>n ." SAME
   s" " s" true" s" bool>n ." SAME
   s" " s" false" s" bool>n ." SAME ;

variable LPOS
variable EPOS
variable MPOS

\ The record of s from the position in p, ended by a NUL; p moves past it.
: NEXT ( str ^n -- str ) {: s:str p:^ :}
   s 0 p @ STR:SPLIT-NEXT drop p ! ;

\ Both programs, each in one child: each case's records alike.
: CHECK ( -- )
   EPROG$ ENGINE {: oe:str ee:str re:n :}
   MPROG$ CHILD {: om:str em:str rm:n :}
   s" the engine spellings exit 0" T-LABEL  re 0 T=
   s" the engine spellings write no stderr" T-LABEL  ee s" " T$=
   s" the map spellings exit 0" T-LABEL  rm 0 T=
   s" the map spellings write no stderr" T-LABEL  em s" " T$=
   0 LPOS !  0 EPOS !  0 MPOS !
   begin LPOS @ LABELS-U BUF-LEN@ < while
      LABELS$ LPOS NEXT T-LABEL
      om MPOS NEXT  oe EPOS NEXT  T$=
   repeat
   s" each program prints one record per case" T-LABEL
   EPOS @ oe STR:LEN T=  MPOS @ om STR:LEN T= ;

public

: RUN ( -- )
   T-RESET
   INTEGERS
   REALS
   FMAS
   TEXT
   NUMBERS
   TESTS
   CHECK
   T-REPORT ;

;package

WKERNEL-TEST:RUN
