\ hot-band.f - the checkout's bin/hb lays the words src/habu/hot-words.txt names
\ first. Read through bin/hb.map, the code a listed record enters, an alias's
\ included, lies below all other code of the files past the kernel, and its
\ starts rise in definition order. A does> definer and its clause are one
\ emission, so a listed one takes the other with it.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/hashmap.f
require src/lib/map-core.f
require src/lib/map.f
require src/lib/test/assert.f
require src/habu/xref.f
require tools/image-names.f

package HOT-BAND
private

DYNAMIC-BUFFER TEXT u8                \ the list's bytes
DYNAMIC-BUFFER KEY u8                 \ a record's name as the list spells it

\ Code starts, a table over HM; MARKS holds LISTED and MET bits per slot.
DYNAMIC-BUFFER STARTS n
DYNAMIC-BUFFER USED n
DYNAMIC-BUFFER MARKS n
variable CAP
1 constant LISTED                     \ a listed record enters the start
2 constant MET                        \ the order walk met the start

variable BASE                         \ where bin/hb.map counts code from
variable LAST-HOT                     \ the last listed start the walk met
variable MAX-HOT
variable MIN-COLD
variable HOT-N
variable DISORDER                     \ listed starts met below the one before

: SLOT ( n -- n )
   {: a:n :}
   0 STARTS  0 USED  CAP @  a HM:PROBE ;

: MARK ( n n -- )
   {: a:n bit:n :}
   a SLOT {: k:n :}
   k USED @ 0= if 1 k USED !  a k STARTS !  0 k MARKS ! then
   k MARKS @ bit or k MARKS ! ;

: MARKED? ( n n -- bool )
   {: a:n bit:n :}
   a SLOT {: k:n :}
   k USED @ 0= if false exit then
   k MARKS @ bit and 0<> ;

\ A table for every record's start, at most half full.
: EMPTY-STARTS ( -- )
   ndict@ 2 * 16 max  1 begin 2dup > while 2 * repeat nip {: cap:n :}
   cap CAP !
   cap STARTS-RESERVE  cap USED-RESERVE  cap MARKS-RESERVE
   0 USED cap HM:CLEAR ;

\ Record d's name as the list spells it. An engine's wordlists are each held by
\ one package record, the one NS-RECORD answers.
: KEY$ ( n -- str )
   {: d:n :}
   d XREF-REC XREF-NAME$ {: w:str :}
   d XREF-REC XREF-WORDLIST {: wid:n :}
   wid 0 <= if w exit then
   wid XREF:NS-RECORD MATCH nullable
      none OF s" " false ENDOF
      some OF XREF-NAME$ true ENDOF
   ;MATCH {: p:str in:bool :}
   in 0= if w exit then
   p STR:LEN {: pu:n :}
   pu 1+ w STR:LEN + {: u:n :}
   u KEY-RESERVE
   p STR:DATA 0 KEY pu BYTE-COPY
   [char] : >U8 pu KEY c!
   w STR:DATA pu 1+ KEY w STR:LEN BYTE-COPY
   0 KEY u >str ;

\ The list's lines, a set.
: LIST ( -- ^n )
   s" src/habu/hot-words.txt" {: p:str :}
   p FS:FILE-SIZE {: size:n :}
   size TEXT-RESERVE
   p 0 TEXT size FS:READ-ALL {: got:n :}
   0 TEXT got >str {: t:str :}
   1  got 0 ?do t STR:DATA i + c@ 10 = if 1+ then loop {: lines:n :}
   HEAP:ALLOCATOR lines 2 * >COUNT MAP:IN {: set:^ :}
   t 10 [: dup STR:LEN 0<> if 1 set rot MAP:SET else drop then ;] STR:EACH-SPLIT
   set ;

\ Record d's start marked LISTED when the set holds its key.
: LISTED-REC ( ^n n -- )
   {: set:^ d:n :}
   set d KEY$ MAP:HAS? if d XREF-REC XREF-START LISTED MARK then ;

\ The starts each record the list names enters.
: LISTED-STARTS ( ^n -- )
   {: set:^ :}
   ndict@ 0 ?do set i LISTED-REC loop ;

\ Whether key k is package name p, a colon and name w, or w alone for no p.
: SPELLS? ( str str str -- bool )
   {: k:str p:str w:str :}
   p STR:LEN {: pu:n :}
   pu 0= if k w STR:= exit then
   k STR:LEN  pu 1+ w STR:LEN +  <> if false exit then
   k STR:DATA pu >str p STR:= 0= if false exit then
   k STR:DATA pu + c@ [char] : <> if false exit then
   k STR:DATA pu 1+ + w STR:LEN >str w STR:= ;

\ Record d's map offset, and whether a word row of a source file (the kernel's
\ rows name none) starts there spelling d's key; an alias may precede its word.
: BAND-OFF ( n -- n bool )
   {: d:n :}
   d XREF-REC XREF-START BASE @ - {: off:n :}
   off IMAGE-NAMES:WORD-AT {: p:str w:str dist:n row:bool :}
   row 0=  dist 0<> or if off false exit then
   off IMAGE-NAMES:SOURCE-AT {: src:str has:bool :}
   has 0= if off false exit then
   src s" -" STR:= if off false exit then
   off  d KEY$ p w SPELLS? ;

: START-LISTED? ( n -- bool ) XREF-REC XREF-START LISTED MARKED? ;

\ Whether record d's emission holds a listed start: its own, or its does>
\ clause's or definer's.
: HOT? ( n -- bool )
   {: d:n :}
   d START-LISTED? if true exit then
   d XREF-DOES-COMPANION? if d 1+ START-LISTED? exit then
   d 0 > if d 1- XREF-DOES-COMPANION? if d 1- START-LISTED? exit then then
   false ;

\ Record d's start, once per start, against the listed starts met before it.
: STEP ( n -- )
   {: d:n :}
   d BAND-OFF {: off:n band:bool :}
   band 0= if exit then
   d XREF-REC XREF-START {: a:n :}
   a MET MARKED? if exit then
   a MET MARK
   d HOT? if
      off LAST-HOT @ <= if 1 DISORDER +! then
      off LAST-HOT !  off MAX-HOT @ max MAX-HOT !  1 HOT-N +!
   else
      off MIN-COLD @ min MIN-COLD !
   then ;

: RUN ( -- )
   T-RESET
   s" bin/hb.map is the running engine's" T-LABEL
   IMAGE-NAMES:OWN-BASE {: base:n own:bool :}
   own TTRUE
   own 0= if T-REPORT exit then
   base BASE !
   EMPTY-STARTS
   LIST LISTED-STARTS
   -1 LAST-HOT !  -1 MAX-HOT !  -1 1 rshift MIN-COLD !
   0 HOT-N !  0 DISORDER !
   ndict@ 0 ?do i STEP loop
   s" the map holds listed words past the kernel" T-LABEL
   HOT-N @ 0 > TTRUE
   s" every listed word lies below every unlisted one" T-LABEL
   MAX-HOT @ MIN-COLD @ < TTRUE
   s" listed words rise in definition order" T-LABEL
   DISORDER @ 0 T=
   T-REPORT ;

RUN
;package
