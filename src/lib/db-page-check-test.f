\ db-page-check-test.f - what a page's check finds, on the pages of a store
\ in a fresh private directory: any two flipped bits, a page torn between two
\ contents, a page of zeros, a page moved, and a damaged pages file; for a page
\ of each length from 1 to 8 slots any one or two flipped bits, any change to
\ one word and one change to two words of a lane; and a store whose pages carry the check written before
\ PAGE-VERSION reads whole, keeps those pages as they are and writes the rest
\ with the new check, neither check standing for the other.
\ Run: bin/hb --load src/lib/db-page-check-test.f
require src/lib/test/assert.f
require src/lib/db.f
require src/lib/le.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/sort.f

package DB-PAGE-CHECK-TEST
private
EXPORT DB:SEALED
EXPORT DB:PAGE-CHECK
EXPORT DB:PAGE-BYTES
EXPORT DB:PAGE-WORDS
EXPORT DB:PAGE-VERSION
\ The first two words of a page from before PAGE-VERSION.
$5A42505041474531 constant OLD-MAGIC
1 constant OLD-VERSION
PAGE-BYTES 1 cells - constant CHECK-AT
CHECK-AT 1 cells / constant WORDS
PAGE-BYTES 8 * constant PAGE-BITS
\ The page the cases change; page 1, the empty root the store began with, is
\ one no root refers to any longer.
2 constant ID
300 constant KEYS
40 constant BODIES
131072 constant IMAGE-CAP
create STORE DB:HANDLE-BYTES allot
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
PAGE-BYTES BUFFER: PAGE
PAGE-BYTES BUFFER: OTHER
PAGE-BYTES BUFFER: TORN
IMAGE-CAP BUFFER: IMAGE     \ the pages file, IMAGE-U bytes
variable IMAGE-U
\ The longest page the check is tried on, its bits before the check, and what
\ flipping each of them, then each of the check's own 64, does to the check.
8 constant MOST-PAGES
MOST-PAGES PAGE-BYTES * BUFFER: LONG
variable LONG-WORDS
MOST-PAGES PAGE-BITS * constant MOST-BITS
MOST-BITS TYPED-BUFFER CHANGE n
MOST-BITS TYPED-BUFFER ORDERED n
64 TYPED-BUFFER LEAD n
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PATHS ( -- str str ) PAGES-AT PAGES-U @ >str ROOT-AT ROOT-U @ >str ;
: SETUP ( -- )
   s" hb-db-page-check" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;

\ Scalars at the keys below 0, bodies at those above.
: TEXT$ ( -- str ) s" a body long enough that forty of them take some pages" ;
: FILL-STORE ( -- )
   KEYS 0 do i 1+ negate i 7919 * DB:PUT loop
   BODIES 0 do i 1+ 7 TEXT$ DB:PUT-BODY loop ;
: BODY-WHOLE? ( n -- bool ) {: key:n :}
   key DB:GET 0= if drop false exit then {: head:n :}
   key head TORN PAGE-BYTES DB:READ-BODY {: kind:n size:n :}
   kind 7 = TORN size >str TEXT$ STR:= and ;
: STORE-WHOLE ( -- )
   DB:VERIFY
   KEYS 0 do i 1+ negate DB:GET TTRUE i 7919 * T= loop
   BODIES 0 do i 1+ BODY-WHOLE? TTRUE loop ;

: LOAD-IMAGE ( -- ) PATHS drop IMAGE IMAGE-CAP FS:READ-ALL IMAGE-U ! ;
: SAVE-IMAGE ( -- ) PATHS drop IMAGE IMAGE-U @ >str FS:WRITE-ALL ;
: PAGE-COUNT ( -- n ) IMAGE-U @ PAGE-BYTES / ;
: IMAGE-PAGE ( n -- ^u8 ) 1- PAGE-BYTES * IMAGE + ;
: COPY ( ^u8 ^u8 -- ) PAGE-BYTES BYTE-COPY ;

\ Whether p passes as page id of the open store.
: PASSES? ( n ^u8 -- bool ) {: id:n p:^u8 :}
   [: id p SEALED ;] catch {: code:n :}
   code 0= if true exit then
   code DB:E-CORRUPT <> if code throw then false ;
: SEAL ( ^u8 -- ) {: p:^u8 :} p 1 PAGE-CHECK p CHECK-AT + LE:U64! ;
\ p's check made FNV-1a, as before PAGE-VERSION; SEAL-OLD, its head too.
: SEAL-FNV ( ^u8 -- ) {: p:^u8 :}
   $CBF29CE484222325 CHECK-AT 0 do p i + c@ xor $100000001B3 * loop
   p CHECK-AT + LE:U64! ;
: SEAL-OLD ( ^u8 -- ) {: p:^u8 :}
   OLD-MAGIC p LE:U64! OLD-VERSION p 8 + LE:U64! p SEAL-FNV ;
: FLIP-IN ( ^u8 n -- ) {: p:^u8 bit:n :}
   p bit 3 rshift + {: at:^u8 :}
   at c@ 1 bit 7 and lshift xor >U8 at c! ;
: FLIP ( n -- ) PAGE swap FLIP-IN ;

\ PAGE-CHECK is linear over xor, so a change of many bits does to the check
\ the xor of what each does, on this page as on any of its length.
: CHANGES ( n -- ) {: pages:n :}
   LONG pages PAGE-CHECK {: whole:n :}
   LONG-WORDS @ 64 * {: bits:n :}
   bits 0 do
      LONG i FLIP-IN  LONG pages PAGE-CHECK whole xor i CHANGE !  LONG i FLIP-IN
   loop
   64 0 do 1 i lshift bits i + CHANGE ! loop ;
: LEADS-CLEAR ( -- ) 64 0 do 0 i LEAD ! loop ;
\ Whether x is no xor of the numbers taken since LEADS-CLEAR; x taken.
: FRESH? ( n -- bool )
   64 0 do
      dup 1 i lshift and 0<> if
         i LEAD @ 0= if i LEAD ! true unloop exit then
         i LEAD @ xor
      then
   loop drop false ;
\ Whether every change to word a, made to word b too unless b is a, changes
\ the check: no xor of its 64 bits' changes is 0.
: SURE? ( n n -- bool ) {: a:n b:n :}
   LEADS-CLEAR
   64 0 do
      a 64 * i + CHANGE @
      a b <> if b 64 * i + CHANGE @ xor then
      FRESH? 0= if false unloop exit then
   loop true ;
: SURE-WORDS ( -- n )
   0 LONG-WORDS @ 0 do i i SURE? if 1+ then loop ;
\ The pairs of words of a lane that one change made to both can leave.
: LANE-MISSES ( -- n )
   0 LONG-WORDS @ 0 do
      LONG-WORDS @ i 1+ ?do i j - 3 mod 0= if j i SURE? 0= if 1+ then then loop
   loop ;
\ The flips and pairs of flips that leave the check: a change of 0, or two
\ that are the same.
: FLIP-MISSES ( -- n )
   LONG-WORDS @ 1+ 64 * {: bits:n :}
   bits 0 do i CHANGE @ i ORDERED ! loop
   0 ORDERED bits [: < ;] SORT:SORT!
   0 bits 0 do
      i CHANGE @ 0= if 1+ then
      i 0<> if i ORDERED @ i 1- ORDERED @ = if 1+ then then
   loop ;
: LENGTH-LABEL ( n str -- ) {: pages:n what:str :}
   SB-RESET s" a page of " SB-APPEND pages FMT:SB-INT
   s"  slots: " SB-APPEND what SB-APPEND SB$ T-LABEL ;
: LENGTH-CASE ( n -- ) {: pages:n :}
   pages PAGE-WORDS * 1- LONG-WORDS !  pages CHANGES
   pages s" one or two flipped bits change the check" LENGTH-LABEL
   FLIP-MISSES 0 T=
   pages s" any change to one word changes the check" LENGTH-LABEL
   SURE-WORDS LONG-WORDS @ T=
   pages s" one change to two words of a lane changes the check" LENGTH-LABEL
   LANE-MISSES 0 T= ;
: LENGTH-CASES ( -- )
   MOST-PAGES PAGE-WORDS * 0 do i 7919 * LONG i cells + LE:U64! loop
   MOST-PAGES 1+ 1 do i LENGTH-CASE loop ;

\ Every two bits of the page, its check's own included, and every one.
: FLIP-CASE ( -- )
   s" a page with one or two bits flipped is refused" T-LABEL
   0 PAGE-BITS 0 do
      i FLIP
      ID PAGE PASSES? if 1+ then
      PAGE-BITS i 1+ ?do
         i FLIP ID PAGE PASSES? if 1+ then i FLIP
      loop
      i FLIP
   loop 0 T= ;

\ TORN: the first k words of a, the rest of b.
: TEAR ( ^u8 ^u8 n -- ) {: a:^u8 b:^u8 k:n :}
   b TORN COPY a TORN k cells BYTE-COPY ;
\ The tears of a and b, both sound and differing from word k on, that pass.
: TEARS ( ^u8 ^u8 n -- n ) {: a:^u8 b:^u8 k:n :}
   ID a PASSES? TTRUE ID b PASSES? TTRUE
   0 WORDS 1+ k 1+ do a b i TEAR ID TORN PASSES? if 1+ then loop ;
\ OTHER: PAGE with every word past its head's identity changed, unsealed.
: OTHER-MADE ( -- )
   PAGE OTHER COPY
   WORDS 4 do OTHER i cells + dup LE:U64@ i 7919 * xor swap LE:U64! loop ;
: TEAR-CASE ( -- )
   s" a page torn between two contents at any word is refused" T-LABEL
   OTHER-MADE OTHER SEAL
   PAGE OTHER 4 TEARS OTHER PAGE 4 TEARS + 0 T=
   s" a page torn between an old page and a new one is refused" T-LABEL
   OTHER SEAL-OLD
   PAGE OTHER 0 TEARS OTHER PAGE 0 TEARS + 0 T= ;
: PLACE-CASE ( -- )
   s" a page of zeros and a page moved are refused" T-LABEL
   PAGE-BYTES 0 do 0 TORN i + c! loop
   ID TORN PASSES? TFALSE  ID 1+ PAGE PASSES? TFALSE
   OTHER SEAL-OLD ID 1+ OTHER PASSES? TFALSE ;

\ Whether a page whose first two words are these passes under each check.
: MARKED ( n n -- bool bool ) {: first:n version:n :}
   PAGE TORN COPY first TORN LE:U64! version TORN 8 + LE:U64!
   TORN SEAL ID TORN PASSES?  TORN SEAL-FNV ID TORN PASSES? ;
: MARK-CASE ( -- )
   s" a page's check stands only under its own version" T-LABEL
   PAGE LE:U64@ {: first:n :}
   PAGE 8 + LE:U64@ PAGE-VERSION T=
   first PAGE-VERSION MARKED TFALSE TTRUE
   OLD-MAGIC OLD-VERSION MARKED TTRUE TFALSE
   first OLD-VERSION MARKED TFALSE TFALSE
   OLD-MAGIC PAGE-VERSION MARKED TFALSE TFALSE
   first 1+ PAGE-VERSION 1+ MARKED TFALSE TFALSE ;
\ In a read of the store, for its tree's identity.
: PAGE-CASES ( -- )
   STORE-WHOLE
   ID IMAGE-PAGE PAGE COPY  ID PAGE PASSES? TTRUE
   FLIP-CASE TEAR-CASE PLACE-CASE MARK-CASE ;

: READ-STORE ( [ -- ] -- ) {: body :} STORE PATHS body DB:WITH-READ ;
: SPOIL ( n -- ) IMAGE-PAGE 100 + dup c@ 1 xor >U8 swap c! ;
: DAMAGE-CASE ( -- )
   s" a damaged pages file reads as E-CORRUPT" T-LABEL
   PAGE-COUNT 1+ ID do
      i SPOIL SAVE-IMAGE
      [: ['] STORE-WHOLE READ-STORE ;] DB:E-CORRUPT TTHROWS
      i SPOIL
   loop SAVE-IMAGE ;
\ The pages from first to last whose version is version.
: VERSIONED ( n n n -- n ) {: first:n last:n version:n :}
   0 last 1+ first ?do
      i IMAGE-PAGE 8 + LE:U64@ version = if 1+ then loop ;
\ Every page the store holds, packed ones too, sealed as before.
: OLD-STORE-CASE ( -- )
   s" a store from before PAGE-VERSION reads whole" T-LABEL
   PAGE-COUNT {: count:n :}
   1 count PAGE-VERSION VERSIONED count T=
   count 1+ 1 do i IMAGE-PAGE SEAL-OLD loop SAVE-IMAGE
   ['] STORE-WHOLE READ-STORE
   s" its next write keeps those pages and adds pages of PAGE-VERSION" T-LABEL
   STORE PATHS [: [: -5 4 7919 * 1+ DB:PUT -5 4 7919 * DB:PUT
         BODIES 1+ 7 TEXT$ DB:PUT-BODY ;] DB:WITH-TRANSACTION
      STORE-WHOLE ;] DB:WITH-WRITER
   LOAD-IMAGE
   PAGE-COUNT count > TTRUE
   1 count OLD-VERSION VERSIONED count T=
   count 1+ PAGE-COUNT PAGE-VERSION VERSIONED PAGE-COUNT count - T=
   [: STORE-WHOLE BODIES 1+ BODY-WHOLE? TTRUE ;] READ-STORE ;
: CASES ( -- )
   STORE [: PATHS DB:CREATE-STORE
      ['] FILL-STORE DB:WITH-TRANSACTION DB:CLOSE ;] DB:WITH-HANDLE
   LOAD-IMAGE
   ['] PAGE-CASES READ-STORE DAMAGE-CASE OLD-STORE-CASE ;
: RUN ( -- )
   T-RESET LENGTH-CASES SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally T-REPORT ;
RUN
;package
