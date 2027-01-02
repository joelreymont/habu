\ Unicode and horizontal CID CMaps share indexed source-code ranges.
\ Larger destination strings and multi-byte range carries are nonconforming
\ but retain the reader's established permissive input semantics.
\ Direct ranges remain ranges; sequential decoding reuses a small buffer.
\ No PostScript is executed.
\ Damage refuses a CMap that selects CIDs, since it would show other glyphs. A
\ ToUnicode CMap tells text alone (ISO 32000-2 9.10.3), and each of its
\ entries stands by itself: one not well formed is left out, and its code reads
\ as one the map does not name. Neither the counts before its groups nor the
\ bytes before damage in its stream are in doubt then.
require src/lib/pdf.f
require src/lib/pdf-content.f
require src/lib/arena.f
require src/lib/zlib.f
require src/lib/span.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/string.f
require src/lib/utf8-scalar.f
require src/lib/spool.f
require src/lib/cursor.f
require src/lib/task.f

package PDF-CMAP
private
STRUCTURE range OPAQUE DERIVE addr
   FIELD width n
   FIELD low n
   FIELD high n
   \ Insertion ordinal while reading; original low after normalization.
   FIELD origin n
   FIELD mapped str
   FIELD cid n
;STRUCTURE
public
STRUCTURE cmap OPAQUE DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD base ^cmap
   FIELD name str
   FIELD spaces ^VEC:vector<^range>
   FIELD ranges ^VEC:vector<^range>
   FIELD notdef ^VEC:vector<^range>
   FIELD cid bool
;STRUCTURE
private
STRUCTURE reader DERIVE addr
   FIELD map ^cmap
   FIELD work ^ARENA:arena
   FIELD kind n
   FIELD count n
   FIELD last n
   FIELD phase n
   FIELD wmode bool
   FIELD decoder ^PDF-CONTENT:decoder
   FIELD token ^VEC:vector<u8>
   FIELD source ^VEC:vector<u8>
   FIELD destination ^SPOOL:stream
   FIELD dest bool
   FIELD fragment bool
   FIELD numeric bool
   FIELD overflow bool
   FIELD number-bad bool
   FIELD number n
   FIELD width n
   FIELD low n
   FIELD high n
   FIELD naming bool
   FIELD base-name bool
   FIELD used-base bool
   FIELD defined bool
   FIELD name-token bool
   \ The entry being read is left out.
   FIELD spoilt bool
;STRUCTURE
: NEW ( ^ARENA:arena bool -- ^cmap )
   {: a:^ cid:bool :} a ARENA:ALLOCATOR [type] cmap ALLOC:NEW {: m:^ :}
   a m CMAP-OWNER ! cid m CMAP-CID !
   a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-SPACES !
   a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-RANGES !
   cid if a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-NOTDEF ! then
   m ;
: BYTE ( str n -- n ) {: s:str i:n :} s STR:DATA i + c@ ;
: CODE ( str -- n )
   {: s:str :} s STR:LEN dup 1 < swap 4 > or if PDF:E-SYNTAX throw then
   0 s STR:LEN 0 ?do 256 * s i BYTE + loop ;
: ADD-ROW ( ^reader n n ^VEC:vector<^range> -- ^range )
   {: r:^ lo:n hi:n rows:^ :}
   lo hi > if PDF:E-SYNTAX throw then
   r READER-MAP @ {: m:^ :} m CMAP-OWNER @ {: a:^ :}
   a ARENA:ALLOCATOR [type] range ALLOC:NEW {: row:^ :}
   r READER-WIDTH @ row RANGE-WIDTH ! lo row RANGE-LOW ! hi row RANGE-HIGH !
   rows VEC:COUNT row RANGE-ORIGIN !
   row rows VEC:PUSH ! row ;
: ADD ( ^reader n n str bool -- )
   {: r:^ lo:n hi:n dest:str space:bool :}
   r READER-MAP @ {: m:^ :}
   r lo hi space if m CMAP-SPACES @ else m CMAP-RANGES @ then ADD-ROW
   dest swap RANGE-MAPPED ! ;
: ADD-CID ( ^reader n n n bool -- )
   {: r:^ lo:n hi:n cid:n notdef:bool :}
   cid 65535 > hi lo < or if PDF:E-SYNTAX throw then
   notdef 0= if cid hi lo - + 65535 > if PDF:E-SYNTAX throw then then
   r READER-MAP @ {: m:^ :}
   r lo hi notdef if m CMAP-NOTDEF @ else m CMAP-RANGES @ then ADD-ROW
   cid swap RANGE-CID ! ;
: TEXT? ( ^reader -- bool ) READER-MAP @ CMAP-CID @ 0= ;
: FINISH-ENTRY ( ^reader -- )
   {: r:^ :}
   r TEXT? 0= if r READER-COUNT @ dup 0 <= if PDF:E-SYNTAX throw then 1- r READER-COUNT ! then
   false r READER-SPOILT ! 0 r READER-PHASE ! ;
\ The next of a range's listed texts, or phase 4, the end of its list.
: LISTED ( ^reader -- )
   {: r:^ :} r READER-LOW @ {: lo:n :}
   lo r READER-HIGH @ >= if 4 r READER-PHASE ! else lo 1+ r READER-LOW ! then ;
\ A token an entry has no use for still fills its place there.
: MISPLACED ( ^reader -- )
   {: r:^ :} r TEXT? 0= if PDF:E-SYNTAX throw then
   r READER-PHASE @ {: phase:n :}
   phase 3 = if r LISTED exit then phase 3 > if exit then
   true r READER-SPOILT !
   phase r READER-KIND @ 3 = if 2 else 1 then = if r FINISH-ENTRY else phase 1+ r READER-PHASE ! then ;
\ A bracket where no list can be: what follows has no sure place, so phase 5
\ passes over the rest of the group.
: LOST ( ^reader -- )
   {: r:^ :} r TEXT? 0= if PDF:E-SYNTAX throw then 5 r READER-PHASE ! ;
: START ( ^reader n -- )
   {: r:^ kind:n :}
   r TEXT? if
      kind 4 >= if 5 else 0 then r READER-PHASE ! false r READER-SPOILT !
   else
      r READER-KIND @ 0<> r READER-LAST @ 0< or if PDF:E-SYNTAX throw then
      kind 2 = kind 3 = or if PDF:E-STREAM-FORM throw then
      r READER-LAST @ r READER-COUNT ! 0 r READER-PHASE !
   then
   true r READER-DEFINED ! kind r READER-KIND ! ;
: END ( ^reader n -- )
   {: r:^ kind:n :}
   r TEXT? 0= if
      r READER-KIND @ kind <> r READER-COUNT @ 0<> or r READER-PHASE @ 0<> or if PDF:E-SYNTAX throw then then
   0 r READER-KIND ! -1 r READER-LAST ! ;
: CONTROL ( str ^reader -- bool )
   {: word:str r:^ :}
   word s" begincodespacerange" STR:= if r 1 START true exit then
   word s" endcodespacerange" STR:= if r 1 END true exit then
   word s" beginbfchar" STR:= if r 2 START true exit then
   word s" endbfchar" STR:= if r 2 END true exit then
   word s" beginbfrange" STR:= if r 3 START true exit then
   word s" endbfrange" STR:= if r 3 END true exit then
   word s" begincidchar" STR:= if r 4 START true exit then
   word s" endcidchar" STR:= if r 4 END true exit then
   word s" begincidrange" STR:= if r 5 START true exit then
   word s" endcidrange" STR:= if r 5 END true exit then
   word s" beginnotdefchar" STR:= if r 6 START true exit then
   word s" endnotdefchar" STR:= if r 6 END true exit then
   word s" beginnotdefrange" STR:= if r 7 START true exit then
   word s" endnotdefrange" STR:= if r 7 END true exit then
   word s" usecmap" STR:= if
      r READER-BASE-NAME @ 0= r READER-USED-BASE @ or r READER-DEFINED @ or r READER-KIND @ 0<> or if PDF:E-STREAM-FORM throw then
      true r READER-USED-BASE ! -1 r READER-LAST ! true exit then
   false ;
: NUMBER-IN ( n ^reader -- )
   {: value:n r:^ :} r READER-KIND @ {: group:n :}
   group 0= if r READER-WMODE @ if value 0<> if PDF:E-STREAM-FORM throw then
         false r READER-WMODE ! -1 r READER-LAST ! else value r READER-LAST ! then exit then
   r TEXT? if r MISPLACED exit then
   r READER-COUNT @ 0 <= if PDF:E-SYNTAX throw then
   r READER-PHASE @ {: phase:n :}
   group 4 = group 6 = or phase 1 = and if
      r r READER-LOW @ dup value group 6 = ADD-CID r FINISH-ENTRY exit then
   group 5 = group 7 = or phase 2 = and if
      r r READER-LOW @ r READER-HIGH @ value group 7 = ADD-CID r FINISH-ENTRY exit then
   PDF:E-SYNTAX throw ;
: SOURCE-IN ( str ^reader -- )
   {: bytes:str r:^ :} r READER-KIND @ {: group:n :}
   r TEXT? 0= r READER-COUNT @ 0 <= and if PDF:E-SYNTAX throw then
   bytes STR:LEN 0= if r MISPLACED exit then
   bytes CODE {: value:n :} r READER-PHASE @ {: phase:n :}
   phase 0= if value r READER-LOW ! bytes STR:LEN r READER-WIDTH ! 1 r READER-PHASE ! exit then
   phase 1 <> group 1 = group 3 = or group 5 = or group 7 = or 0= or if r MISPLACED exit then
   bytes STR:LEN r READER-WIDTH @ <> value r READER-LOW @ < or if r MISPLACED exit then
   value r READER-HIGH !
   group 1 = if r READER-SPOILT @ 0= if r r READER-LOW @ value s" " true ADD then r FINISH-ENTRY
   else 2 r READER-PHASE ! then ;
: DEST? ( ^reader -- bool )
   {: r:^ :} r READER-KIND @ {: group:n :} r READER-PHASE @ {: phase:n :}
   group 2 = phase 1 = and group 3 = phase 2 = phase 3 = or and or ;
: DECODED ( str ^reader -- )
   {: bytes:str r:^ :} r READER-DEST @ if bytes r READER-DESTINATION @ SPOOL:APPEND exit then
   r READER-SOURCE @ {: b:^ :}
   bytes STR:LEN b VEC:COUNT + 4 > if
      r TEXT? 0= if PDF:E-SYNTAX throw then true r READER-SPOILT ! exit then
   bytes b VEC:APPEND ;
\ A text of one byte, which is no UTF-16, can only be the number of its letter.
: WIDENED ( str ^ARENA:arena -- str )
   {: text:str a:^ :} text STR:LEN 1 <> if text exit then
   a 2 ARENA:ALLOC drop {: two:^ :} 0 two c! text STR:DATA c@ two 1+ c! two 2 >str ;
: DESTINATION ( ^reader -- )
   {: r:^ :} r READER-DESTINATION @ {: spool:^ :} spool SPOOL:SIZE {: len:n :}
   len 0= len 1 <> len 2 mod 0<> and or r READER-SPOILT @ or if spool SPOOL:RESET r MISPLACED exit then
   r READER-MAP @ CMAP-OWNER @ {: owner:^ :}
   spool owner SPOOL:TAKE owner WIDENED {: dest:str :}
   r READER-LOW @ {: lo:n :}
   r lo r READER-KIND @ 3 = r READER-PHASE @ 2 = and if r READER-HIGH @ else lo then dest false ADD
   r READER-PHASE @ 3 = if r LISTED else r FINISH-ENTRY then ;
\ Keep grammar spelling and a literal PostScript name (127 bytes plus
\ the marker). Ignored long boilerplate stays bounded.
\ Decimal values are folded independently, including arbitrary leading zeros.
: TOKEN-TEXT ( str ^reader -- )
   {: part:str r:^ :} r READER-TOKEN @ {: b:^ :}
   r READER-NAME-TOKEN @ if 128 else 24 then b VEC:COUNT - part STR:LEN min {: take:n :}
   part 0 take STR:SLICE b VEC:APPEND
   part STR:LEN take > if true r READER-OVERFLOW ! then
   r READER-NUMERIC @ if part STR:LEN 0 ?do part i BYTE 48 - {: digit:n :}
      digit 0< digit 9 > or if false r READER-NUMERIC ! unloop exit then
      r READER-NUMBER-BAD @ 0= if
         r READER-NUMBER @ dup 9223372036854775807 digit - 10 / > if drop true r READER-NUMBER-BAD !
         else 10 * digit + r READER-NUMBER ! then then
   loop then ;
: SET-NAME ( str ^cmap -- )
   {: raw:str m:^ :}
   m CMAP-CID @ 0= if m CMAP-NAME @ STR:LEN 0<> raw STR:LEN 128 > or if exit then then
   raw STR:LEN 128 > if PDF:E-STREAM-FORM throw then
   m CMAP-NAME @ STR:LEN 0<> if raw m CMAP-NAME @ STR:= 0= if PDF:E-SYNTAX throw then exit then
   raw m CMAP-OWNER @ ARENA:COPY m CMAP-NAME ! ;
: DICT-NAME ( str ^cmap ^ARENA:arena -- )
   {: raw:str m:^ tmp:^ :}
   raw STR:LEN 382 > if m CMAP-CID @ if PDF:E-STREAM-FORM throw then exit then
   tmp ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   raw v PDF:NAME+ v VEC:BYTES m SET-NAME ;
: NAME-IN ( str ^reader -- )
   {: token:str r:^ :} r READER-MAP @ {: m:^ :}
   r READER-NAMING @ if
      false r READER-NAMING !
      r READER-OVERFLOW @ if r TEXT? 0= if PDF:E-STREAM-FORM throw then else token m SET-NAME then exit then
   r READER-OVERFLOW @ if exit then
   token s" /CMapName" STR:= if true r READER-NAMING ! exit then
   m CMAP-BASE @ dup NULL-PTR <> if CMAP-NAME @ token STR:= r READER-BASE-NAME ! else drop then ;
: TEXT-END ( ^reader -- )
   {: r:^ :} r READER-NUMERIC @ if false r READER-BASE-NAME !
      r READER-NUMBER-BAD @ r TEXT? 0= and if PDF:E-SYNTAX throw then r READER-NUMBER @ r NUMBER-IN exit then
   r READER-WMODE @ if PDF:E-SYNTAX throw then
   r READER-TOKEN @ VEC:BYTES {: token:str :}
   r READER-OVERFLOW @ 0= if token r CONTROL if false r READER-BASE-NAME ! exit then then
   false r READER-BASE-NAME !
   r READER-KIND @ 0<> if r MISPLACED exit then
   r READER-NAME-TOKEN @ if token r NAME-IN then
   r READER-OVERFLOW @ 0= r READER-MAP @ CMAP-CID @ and if token s" /WMode" PDF:NAME= if true r READER-WMODE ! then then -1 r READER-LAST ! ;
: WORD? ( PDF:token-kind -- bool )
   MATCH PDF:token-kind word OF true ENDOF name OF false ENDOF hex-string OF false ENDOF literal OF false ENDOF
      array-open OF false ENDOF array-close OF false ENDOF dict-open OF false ENDOF dict-close OF false ENDOF eof OF false ENDOF ;MATCH ;
: HEX? ( PDF:token-kind -- bool )
   MATCH PDF:token-kind hex-string OF true ENDOF word OF false ENDOF name OF false ENDOF literal OF false ENDOF
      array-open OF false ENDOF array-close OF false ENDOF dict-open OF false ENDOF dict-close OF false ENDOF eof OF false ENDOF ;MATCH ;
: NAME? ( PDF:token-kind -- bool )
   MATCH PDF:token-kind name OF true ENDOF word OF false ENDOF hex-string OF false ENDOF literal OF false ENDOF
      array-open OF false ENDOF array-close OF false ENDOF dict-open OF false ENDOF dict-close OF false ENDOF eof OF false ENDOF ;MATCH ;
: PUNCTUATION ( ^reader -- )
   {: r:^ :} r READER-WMODE @ if PDF:E-SYNTAX throw then
   r READER-KIND @ 0<> if r LOST then -1 r READER-LAST ! ;
: MAP-PART ( str PDF:token-kind bool ^reader -- )
   {: part:str kind:PDF:token-kind final:bool r:^ :}
   r READER-FRAGMENT @ 0= if
      r READER-TOKEN @ 0 VEC:RESIZE-N false r READER-OVERFLOW ! false r READER-NUMBER-BAD ! 0 r READER-NUMBER !
      kind WORD? r READER-NUMERIC ! true r READER-FRAGMENT !
      kind NAME? r READER-NAME-TOKEN !
      \ Only the immediately following literal name can declare CMapName.
      kind NAME? 0= if false r READER-NAMING ! then
      kind WORD? 0= kind NAME? 0= and if false r READER-BASE-NAME ! then
      kind HEX? r READER-KIND @ 0<> and if
         r DEST? r READER-DEST ! r READER-SOURCE @ 0 VEC:RESIZE-N
         kind r READER-DECODER @ PDF-CONTENT:DECODE-START then
   then
   kind MATCH PDF:token-kind
      word OF part r TOKEN-TEXT final if r TEXT-END then ENDOF
      name OF part r TOKEN-TEXT final if r TEXT-END then ENDOF
      hex-string OF r READER-KIND @ 0<> if
         part final r READER-DECODER @ [: r DECODED ;] PDF-CONTENT:DECODE-FEED
         final if r READER-DEST @ if r DESTINATION else r READER-SOURCE @ VEC:BYTES r SOURCE-IN then then
      else final if r READER-WMODE @ if PDF:E-SYNTAX throw then -1 r READER-LAST ! then then ENDOF
      literal OF r READER-WMODE @ if PDF:E-SYNTAX throw then
         final if r READER-KIND @ 0<> if r MISPLACED then -1 r READER-LAST ! then ENDOF
      array-open OF r READER-KIND @ 3 = r READER-PHASE @ 2 = and if 3 r READER-PHASE ! else r PUNCTUATION then ENDOF
      \ A list shorter than its range names the codes it has texts for.
      array-close OF r READER-PHASE @ dup 3 = swap 4 = or if r FINISH-ENTRY else r PUNCTUATION then ENDOF
      dict-open OF r PUNCTUATION ENDOF
      dict-close OF r PUNCTUATION ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF
   ;MATCH final if false r READER-FRAGMENT ! then ;
: LESS? ( ^range ^range -- bool )
   {: a:^ b:^ :} a RANGE-WIDTH @ b RANGE-WIDTH @ = if a RANGE-LOW @ b RANGE-LOW @ < else a RANGE-WIDTH @ b RANGE-WIDTH @ < then ;
: SORT-RANGES ( ^VEC:vector<^range> -- )
   {: v:^ :} v 0 VEC:AT v VEC:COUNT [: LESS? ;] SORT:HEAPIFY!
   v VEC:COUNT begin dup 1 > while {: left:n :}
      left 16383 and 0= if TASK:PAUSE then
      v 0 VEC:AT left [: LESS? ;] SORT:HEAP-POP! drop left 1-
   repeat drop ;
: OVERLAPPING? ( ^VEC:vector<^range> -- bool )
   {: v:^ :} v VEC:COUNT {: n:n :} n 2 < if false exit then
   n 1 ?do i 16383 and 16383 = if TASK:PAUSE then
      v i 1- VEC:AT @ {: a:^ :} v i VEC:AT @ {: b:^ :}
      a RANGE-WIDTH @ b RANGE-WIDTH @ = a RANGE-HIGH @ b RANGE-LOW @ >= and if true unloop exit then
   loop false ;
: EARLIER? ( ^range ^range -- bool )
   {: a:^ b:^ :} a RANGE-ORIGIN @ b RANGE-ORIGIN @ < ;
: ACTIVE+ ( ^range ^VEC:vector<^range> -- )
   {: row:^ heap:^ :}
   row heap VEC:PUSH ! heap VEC:COUNT 1-
   begin dup 0 > while {: at:n :}
      at 1- 2 / {: parent:n :} heap parent VEC:AT @ {: prior:^ :}
      prior row EARLIER? if prior heap at VEC:AT ! parent else row heap at VEC:AT ! exit then
   repeat {: at:n :} row heap at VEC:AT ! ;
: EXPIRE ( n ^VEC:vector<^range> -- )
   {: pos:n heap:^ :}
   begin heap VEC:COUNT 0 > while
      heap 0 VEC:AT @ RANGE-HIGH @ pos >= if exit then
      heap 0 VEC:AT heap VEC:COUNT [: EARLIER? ;] SORT:HEAP-POP! drop
      heap heap VEC:COUNT 1- VEC:RESIZE-N
   repeat ;
STRUCTURE span-piece DERIVE addr
   FIELD row ^range
   FIELD lo n
   FIELD hi n
;STRUCTURE
: PIECE+ ( ^range n n ^VEC:vector<span-piece> -- )
   {: row:^ lo:n hi:n out:^ :}
   out VEC:COUNT 0<> if out out VEC:COUNT 1- VEC:AT {: prior:^ :}
      prior SPAN-PIECE-ROW @ row = prior SPAN-PIECE-HI @ 1+ lo = and if hi prior SPAN-PIECE-HI ! exit then
   then row lo hi SPAN-PIECE-MAKE out VEC:PUSH ! ;
: ADD-ACTIVE ( ^VEC:vector<^range> n n n ^VEC:vector<^range> -- n )
   {: v:^ first:n limit:n pos:n heap:^ :}
   first begin dup limit < while {: at:n :} v at VEC:AT @ {: row:^ :}
      row RANGE-LOW @ pos > if at exit then row heap ACTIVE+ at 1+
   repeat ;
: PIECES ( ^VEC:vector<^range> n n ^VEC:vector<^range> ^VEC:vector<span-piece> -- )
   {: v:^ first:n limit:n heap:^ out:^ :}
   first v first VEC:AT @ RANGE-LOW @
   begin {: at:n pos:n :} out VEC:COUNT 16383 and 16383 = if TASK:PAUSE then
      pos heap EXPIRE v at limit pos heap ADD-ACTIVE {: next:n :}
      heap VEC:COUNT 0= if next limit = if exit then next v next VEC:AT @ RANGE-LOW @
      else heap 0 VEC:AT @ {: row:^ :}
         row RANGE-HIGH @ 1+ next limit < if v next VEC:AT @ RANGE-LOW @ min then {: end:n :}
         row pos end 1- out PIECE+ next end
      then
   again ;
: GROUP-END ( ^VEC:vector<^range> n -- n )
   {: v:^ first:n :} v first VEC:AT @ RANGE-WIDTH @ {: width:n :}
   first 1+ begin dup v VEC:COUNT < while
      dup v swap VEC:AT @ RANGE-WIDTH @ width <> if exit then 1+
   repeat ;
: COPY-RANGE ( ^range ^ARENA:arena -- ^range )
   {: row:^ a:^ :} a ARENA:ALLOCATOR [type] range ALLOC:NEW {: copy:^ :}
   row RANGE-WIDTH @ copy RANGE-WIDTH ! row RANGE-ORIGIN @ copy RANGE-ORIGIN !
   row RANGE-MAPPED @ copy RANGE-MAPPED ! row RANGE-CID @ copy RANGE-CID ! copy ;
\ Adobe TN 5014: later code mappings supersede earlier maps. Sweep only
\ actual overlaps; a max heap chooses the latest range on each interval.
\ Keep sparse pieces and the original offset, never expand individual codes.
: NORMALIZE ( ^VEC:vector<^range> ^ARENA:arena ^ARENA:arena -- )
   {: v:^ owner:^ work:^ :}
   work ARENA:ALLOCATOR 0 [type] ^range VEC:NEW {: heap:^ :}
   work ARENA:ALLOCATOR 0 [type] span-piece VEC:NEW {: pieces:^ :}
   0 begin dup v VEC:COUNT < while {: first:n :}
      v first GROUP-END {: limit:n :} v first limit heap pieces PIECES limit
   repeat drop
   \ The priority is no longer needed. Reuse each original row for its
   \ first surviving piece; allocate a second row only for an actual split.
   v VEC:COUNT 0 ?do v i VEC:AT @ dup RANGE-LOW @ 1+ negate swap RANGE-ORIGIN ! loop
   v 0 VEC:RESIZE-N
   pieces VEC:COUNT 0 ?do i 16383 and 16383 = if TASK:PAUSE then pieces i VEC:AT {: part:^ :}
      part SPAN-PIECE-ROW @ {: row:^ :}
      row RANGE-ORIGIN @ dup 0< if negate 1- row RANGE-ORIGIN ! row else drop row owner COPY-RANGE then {: target:^ :}
      part SPAN-PIECE-LO @ target RANGE-LOW ! part SPAN-PIECE-HI @ target RANGE-HIGH !
      target v VEC:PUSH !
   loop ;
: ORDER ( ^VEC:vector<^range> ^ARENA:arena ^ARENA:arena -- )
   {: v:^ owner:^ work:^ :} v VEC:COUNT {: n:n :}
   n 1 > if v SORT-RANGES then
   v OVERLAPPING? if v owner work NORMALIZE
   else n 0 ?do v i VEC:AT @ dup RANGE-LOW @ swap RANGE-ORIGIN ! loop then ;
: OCTET ( n n -- n ) 8 * rshift 255 and ;
: SPACE-VALID? ( ^range -- bool )
   {: row:^ :} row RANGE-WIDTH @ 0 ?do
      row RANGE-LOW @ i OCTET row RANGE-HIGH @ i OCTET > if false unloop exit then
   loop true ;
: OVERLAP? ( ^range ^range -- bool )
   {: a:^ b:^ :} a RANGE-WIDTH @ 0 ?do
      a RANGE-LOW @ i OCTET b RANGE-HIGH @ i OCTET >
      b RANGE-LOW @ i OCTET a RANGE-HIGH @ i OCTET > or if false unloop exit then
   loop true ;
: ORDER-SPACES ( ^VEC:vector<^range> -- )
   {: v:^ :} v VEC:COUNT {: n:n :}
   n 1 > if v SORT-RANGES then
   n 0 ?do 0 TASK:HALT-UNWIND v i VEC:AT @ {: row:^ :}
      row SPACE-VALID? 0= if PDF:E-SYNTAX throw then
      i 1+ begin dup n < while {: at:n :} v at VEC:AT @ {: next:^ :}
         row RANGE-WIDTH @ next RANGE-WIDTH @ <> row RANGE-HIGH @ next RANGE-LOW @ < or if n
         else row next OVERLAP? if PDF:E-SYNTAX throw then at 1+ then
      repeat drop
   loop ;
: FINISH ( ^reader -- ^cmap )
   {: r:^ :} r READER-MAP @ {: m:^ :}
   r TEXT? 0= if
      r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then
      m CMAP-SPACES @ VEC:COUNT 0= m CMAP-BASE @ NULL-PTR = and if PDF:E-SYNTAX throw then
      m CMAP-SPACES @ ORDER-SPACES
      m CMAP-NOTDEF @ m CMAP-OWNER @ r READER-WORK @ ORDER then
   m CMAP-RANGES @ m CMAP-OWNER @ r READER-WORK @ ORDER m ;
: READER ( ^cmap ^ARENA:arena -- ^reader )
   {: m:^ a:^ :} a ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :}
   m r READER-MAP ! a r READER-WORK ! 0 r READER-KIND ! -1 r READER-LAST ! 0 r READER-PHASE ! false r READER-SPOILT ! 0 r READER-COUNT ! false r READER-WMODE !
   a PDF-CONTENT:DECODER r READER-DECODER ! a ARENA:ALLOCATOR VEC:NEW-BYTES r READER-TOKEN !
   a ARENA:ALLOCATOR VEC:NEW-BYTES r READER-SOURCE ! false r READER-FRAGMENT !
   m CMAP-CID @ 0= if a SPOOL:OPEN r READER-DESTINATION ! then r ;
: DAMAGE? ( n -- bool ) dup PDF:E-SYNTAX = swap ZLIB:E-DATA = or ;
\ What came before damage in a ToUnicode CMap stays.
: PASSED ( n ^cmap -- )
   {: code:n m:^ :} code 0= if exit then
   m CMAP-CID @ 0= code DAMAGE? and 0= if code throw then ;
: PARSE-IN ( str ^cmap ^ARENA:arena -- ^cmap )
   {: raw:str m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   [: l raw [: r MAP-PART ;] PDF:FEED-TOKEN-PARTS l [: r MAP-PART ;] PDF:FINISH-FRAGMENTS ;] catch m PASSED
   r FINISH ;
: FED ( ^PDF:index PDF:reference ^reader ^ARENA:arena -- )
   {: ix:^ ref:PDF:reference r:^ tmp:^ :} tmp PDF:LEXER {: l:^ :}
   ix ref [: l swap [: r MAP-PART ;] PDF:FEED-TOKEN-PARTS ;] PDF:STREAM-EACH drop
   l [: r MAP-PART ;] PDF:FINISH-FRAGMENTS ;
\ A decoder that meets damage gives nothing of that read, so a damaged
\ stream is read by single bytes, which loses none before the damage.
: FED-BYTES ( ^PDF:index PDF:reference ^reader ^ARENA:arena -- )
   {: ix:^ ref:PDF:reference r:^ tmp:^ :} tmp PDF:LEXER {: l:^ :}
   ix ix ref tmp PDF:STREAM-SOURCE tmp PDF:STREAM-OPEN {: source:^ :}
   tmp 1 ARENA:ALLOC SPAN:MAKE {: room:SPAN:span<u8> :}
   begin source room PDF:STREAM-READ 0<> while
      l room SPAN:$ [: r MAP-PART ;] PDF:FEED-TOKEN-PARTS repeat
   l [: r MAP-PART ;] PDF:FINISH-FRAGMENTS ;
: READ-IN ( ^PDF:index PDF:reference ^cmap ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference m:^ tmp:^ :}
   m tmp READER {: r:^ :} [: ix ref r tmp FED ;] catch {: code:n :}
   code m PASSED code 0= if r FINISH exit then
   m CMAP-SPACES @ 0 VEC:RESIZE-N m CMAP-RANGES @ 0 VEC:RESIZE-N
   m tmp READER {: again:^ :} [: ix ref again tmp FED-BYTES ;] catch m PASSED again FINISH ;
: IDENTITY ( ^ARENA:arena ^ARENA:arena -- ^cmap )
   {: owner:^ tmp:^ :} owner true NEW {: m:^ :}
   s" /Identity-H" m SET-NAME m tmp READER {: r:^ :}
   2 r READER-WIDTH ! r 0 65535 s" " true ADD r 0 65535 0 false ADD-CID r FINISH ;
: SAME-REF? ( PDF:reference PDF:reference -- bool )
   PDF-REFERENCE:UNMAKE {: b:n bg:n :} PDF-REFERENCE:UNMAKE {: a:n ag:n :} a b = ag bg = and ;
: VALUE-OF ( ^PDF:index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw STR:LEN 0= if raw exit then ix raw c PDF:RESOLVE c PDF:VALUE ;
\ Adobe TN 5014 permits five nested levels. Keep distinct maps instead of
\ expanding inherited source ranges or copying their mappings per child.
: READ-TREE ( ^PDF:index PDF:reference bool ^ARENA:arena ^ARENA:arena ^VEC:vector<PDF:reference> -- ^cmap )
   {: ix:^ ref:PDF:reference cid:bool owner:^ tmp:^ seen:^ :}
   seen VEC:COUNT 0 ?do seen i VEC:AT @ ref SAME-REF? if PDF:E-SYNTAX throw then loop
   seen VEC:COUNT 5 >= if PDF:E-STREAM-FORM throw then ref seen VEC:PUSH !
   owner cid NEW {: m:^ :}
   tmp ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix ref c PDF:OBJECT c PDF:VALUE {: dict:str :}
   ix ix dict s" /CMapName" c PDF:MEMBER c VALUE-OF {: name:str :}
   name STR:LEN 0<> if name STR:DATA c@ 47 <> if PDF:E-SYNTAX throw then name m tmp DICT-NAME then
   cid if ix ix dict s" /WMode" c PDF:MEMBER c VALUE-OF dup STR:LEN 0<> if
      PDF:UNSIGNED 0<> if PDF:E-STREAM-FORM throw then else drop then then
   ix dict s" /UseCMap" c PDF:MEMBER {: base:str :}
   ix base c VALUE-OF {: value:str :}
   value STR:LEN 0<> value s" null" STR:= 0= and if
      value STR:DATA c@ 47 = if
         cid value s" /Identity-H" PDF:NAME= and seen VEC:COUNT 5 < and if owner tmp IDENTITY else PDF:E-STREAM-FORM throw then
      else ix base c PDF:REF-OF cid owner tmp seen recurse then m CMAP-BASE !
   then ix ref m tmp READ-IN ;
: READ-ROOT ( ^PDF:index PDF:reference bool ^ARENA:arena ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference cid:bool owner:^ tmp:^ :}
   tmp ARENA:ALLOCATOR 0 [type] PDF:reference VEC:NEW {: seen:^ :}
   ix ref cid owner tmp seen READ-TREE ;
: READ-MAP ( ^PDF:index PDF:reference bool ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference cid:bool owner:^ :} ARENA:NEW {: tmp:^ :}
   [: ix ref cid owner tmp READ-ROOT ;] [: tmp ARENA:RELEASE ;] finally ;
public
: PARSE ( str ^ARENA:arena -- ^cmap )
   {: raw:str a:^ :} a false NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: raw m tmp PARSE-IN ;] [: tmp ARENA:RELEASE ;] finally ;
: READ ( ^PDF:index PDF:reference ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference a:^ :} ix ref false a READ-MAP ;
: PARSE-CID ( str ^ARENA:arena -- ^cmap )
   {: raw:str a:^ :} a true NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: raw m tmp PARSE-IN ;] [: tmp ARENA:RELEASE ;] finally ;
: READ-CID ( ^PDF:index PDF:reference ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference a:^ :} ix ref true a READ-MAP ;
private
: FIRST-RANGE ( ^VEC:vector<^range> n n -- ^range )
   {: v:^ width:n code:n :}
   0 v VEC:COUNT begin 2dup < while {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :} v mid VEC:AT @ {: row:^ :}
      row RANGE-WIDTH @ width < row RANGE-WIDTH @ width = row RANGE-HIGH @ code < and or if mid 1+ hi else lo mid then
   repeat drop {: at:n :}
   at v VEC:COUNT >= if NULL-PTR exit then
   v at VEC:AT @ dup RANGE-WIDTH @ width <> if drop NULL-PTR then ;
: FIND ( ^VEC:vector<^range> n n -- ^range )
   {: v:^ width:n code:n :}
   v width code FIRST-RANGE dup NULL-PTR <> if dup RANGE-LOW @ code > if drop NULL-PTR then then ;
: FIND-IN ( ^cmap n n bool -- ^range )
   {: m:^ width:n code:n notdef:bool :}
   m begin dup NULL-PTR <> while {: here:^ :}
      notdef if here CMAP-NOTDEF @ else here CMAP-RANGES @ then width code FIND
      dup NULL-PTR <> if exit then drop here CMAP-BASE @
   repeat drop NULL-PTR ;
\ False where the units are not UTF-16: a surrogate without its other half.
: UTF16-EACH ( n [ n -- n ] ^VEC:vector<u8> -- bool )
   {: len:n byte out:^ :}
   0 begin dup len < while {: at:n :}
      at byte execute 256 * at 1+ byte execute + {: unit:n :}
      unit $D800 >= unit $DBFF <= and if
         at 3 + len >= if false exit then
         at 2 + byte execute 256 * at 3 + byte execute + {: tail:n :}
         tail $DC00 < tail $DFFF > or if false exit then
         unit $D800 - 1024 * tail $DC00 - + $10000 + out UTF8:APPEND-SCALAR at 4 +
      else unit $DC00 >= unit $DFFF <= and if false exit then unit out UTF8:APPEND-SCALAR at 2 +
      then dup at xor 16383 > if TASK:PAUSE then
   repeat drop true ;
: UTF16 ( str ^VEC:vector<u8> -- bool )
   {: raw:str out:^ :} raw STR:LEN [: raw swap BYTE ;] out UTF16-EACH ;
\ Source ranges contain at most 32-bit offsets. Add just the tail, then
\ represent any carry through preceding FF bytes without copying the mapping.
\ -1: the carry leaves the text.
: CARRY-AT ( str n -- n )
   {: raw:str start:n :} start begin dup 0 > while 1- dup raw swap BYTE 255 <> if exit then repeat
   drop -1 ;
: ADD-TAIL ( str n -- n n n )
   {: raw:str offset:n :} raw STR:LEN 4 min {: width:n :} raw STR:LEN width - {: start:n :}
   1 width 8 * lshift {: mod:n :} raw start width STR:SLICE CODE offset + {: sum:n :}
   start sum mod 1- and sum mod >= if raw start CARRY-AT else start then ;
: ADDED-BYTE ( n str n n n -- n )
   {: at:n raw:str start:n tail:n carry:n :}
   at start >= if tail raw STR:LEN at - 1- OCTET exit then
   at carry < if raw at BYTE exit then at carry = if raw at BYTE 1+ else 0 then ;
: UTF16-ADDED ( str n ^VEC:vector<u8> -- bool )
   {: raw:str offset:n out:^ :} offset 0= if raw out UTF16 exit then
   raw offset ADD-TAIL {: start:n tail:n carry:n :}
   carry 0 < if false exit then
   raw STR:LEN [: raw start tail carry ADDED-BYTE ;] out UTF16-EACH ;
: SPACE-CODE? ( ^range n n -- bool )
   {: row:^ width:n code:n :}
   width row RANGE-WIDTH @ > if false exit then
   width 0 ?do code width i - 1- OCTET {: byte:n :}
      row RANGE-WIDTH @ i - 1- {: shift:n :}
      byte row RANGE-LOW @ shift OCTET < byte row RANGE-HIGH @ shift OCTET > or if false unloop exit then
   loop true ;
: IN-SPACE? ( ^cmap n n -- bool )
   {: m:^ width:n code:n :}
   0 m begin dup NULL-PTR <> while {: stated:n here:^ :} here CMAP-SPACES @ {: spaces:^ :}
      spaces VEC:COUNT 0 ?do i 16383 and 16383 = if TASK:PAUSE then spaces i VEC:AT @ {: row:^ :}
         row RANGE-WIDTH @ width = if row width code SPACE-CODE? if true unloop exit then then
      loop stated spaces VEC:COUNT + here CMAP-BASE @
   repeat drop 0= ;
: MATCH-SPACE ( n n n n bool ^cmap -- n n bool )
   {: available:n prefix-code:n found-width:n found-code:n prefix:bool here:^ :}
   here CMAP-SPACES @ {: spaces:^ :}
   found-width found-code prefix spaces VEC:COUNT 0 ?do {: found:n code:n more:bool :}
      i 16383 and 16383 = if TASK:PAUSE then
      spaces i VEC:AT @ {: row:^ :} row RANGE-WIDTH @ {: width:n :}
      available width min {: count:n :} prefix-code available count - 8 * rshift {: value:n :}
      row count value SPACE-CODE? if count width = if
         found 0<> found width <> and if PDF:E-SYNTAX throw then width value more
      else found code true then else found code more then
   loop ;
\ How many bytes there are from a position, at most the four of the longest
\ code, and their value.
: AHEAD ( str n -- n n )
   {: raw:str pos:n :}
   raw STR:LEN pos - 4 min {: len:n :}
   len raw pos len STR:SLICE CODE ;
\ The width and value of the code at a position; width 0 where no codespace
\ range holds it.
: SOURCE-CODE ( ^cmap str n -- n n )
   {: m:^ raw:str pos:n :}
   pos 0< pos raw STR:LEN >= or if PDF:E-REFERENCE throw then
   raw pos AHEAD {: available:n prefix-code:n :}
   0 0 false m begin dup NULL-PTR <> while {: found:n code:n prefix:bool here:^ :}
      available prefix-code found code prefix here MATCH-SPACE here CMAP-BASE @
   repeat drop {: width:n code:n prefix:bool :}
   m CMAP-CID @ prefix and width 0<> and if PDF:E-SYNTAX throw then
   width code ;
\ How many leading bytes of a code the range holds.
: HELD ( ^range n n -- n )
   {: row:^ len:n code:n :}
   len 0 ?do
      row i 1+ code len i - 1- 8 * rshift SPACE-CODE? 0= if i unloop exit then
   loop len ;
: BEST-SPACE ( n n n n ^cmap -- n n )
   {: len:n code:n held:n width:n here:^ :}
   here CMAP-SPACES @ {: spaces:^ :}
   held width spaces VEC:COUNT 0 ?do {: most:n best:n :}
      i 16383 and 16383 = if TASK:PAUSE then
      spaces i VEC:AT @ {: row:^ :}
      row len code HELD {: now:n :} row RANGE-WIDTH @ {: wide:n :}
      now most > now most = wide best < and or if now wide else most best then
   loop ;
\ ISO 32000-1 9.7.6.3: a code no range holds takes the bytes of the range that
\ holds its longest beginning, none included, the shortest among equals.
: BEST-WIDTH ( ^cmap n n -- n )
   {: m:^ len:n code:n :}
   -1 0 m begin dup NULL-PTR <> while {: held:n width:n here:^ :}
      len code held width here BEST-SPACE here CMAP-BASE @
   repeat drop nip ;
: UNICODE-APPEND ( ^cmap n n ^VEC:vector<u8> -- )
   {: m:^ width:n code:n out:^ :}
   m width code false FIND-IN {: row:^ :}
   row NULL-PTR = if exit then
   out VEC:COUNT {: start:n :}
   row RANGE-MAPPED @ code row RANGE-ORIGIN @ - out UTF16-ADDED 0= if out start VEC:RESIZE-N then ;
\ Whether a map names no code at all, and so tells nothing.
: BLANK? ( ^cmap -- bool )
   {: m:^ :} m CMAP-RANGES @ VEC:COUNT 0= m CMAP-BASE @ NULL-PTR = and ;
public
\ The font has determined the code width and value. A code the codespace
\ does not hold or no mapping names appends nothing. A map that states no
\ codespace holds every code.
: APPEND-CODE ( ^cmap n n ^VEC:vector<u8> -- )
   {: m:^ width:n code:n out:^ :}
   m CMAP-CID @ if PDF:E-STREAM-FORM throw then
   m width code IN-SPACE? 0= if exit then
   m width code out UNICODE-APPEND ;
\ The codespace determines the width, so a code outside it is an error; one
\ no mapping names appends nothing.
: NEXT ( ^cmap str n ^VEC:vector<u8> -- n )
   {: m:^ raw:str pos:n out:^ :}
   m CMAP-CID @ if PDF:E-STREAM-FORM throw then
   m raw pos SOURCE-CODE {: width:n code:n :}
   width 0= if PDF:E-REFERENCE throw then
   m width code out UNICODE-APPEND pos width + ;
\ CID mapping determines geometry and widths, independently of ToUnicode.
\ The source code remains independent of the actual descendant CID.
: NOTDEF ( ^cmap n n -- n )
   {: m:^ width:n code:n :} m CMAP-CID @ 0= if PDF:E-STREAM-FORM throw then
   m width code true FIND-IN dup NULL-PTR = if drop 0 else RANGE-CID @ then ;
private
\ CID 0, or its notdef CID, for a code no codespace range holds. One the string
\ ends in is held when more of the string follows, else shown as it is.
: SUBSTITUTE ( ^cmap str n bool -- n n n )
   {: m:^ raw:str pos:n partial:bool :}
   raw pos AHEAD {: len:n code:n :}
   m len code BEST-WIDTH {: width:n :}
   len width < partial and if 0 0 -1 exit then
   len width min {: take:n :}
   m take code len take - 8 * rshift NOTDEF -1 pos take + ;
public
\ The CID, the source code and the position after it. The code is -1, which no
\ ToUnicode names, where no codespace range holds it; the position is -1 where
\ the string ends inside a code and more of it follows.
: NEXT-CID-PART ( ^cmap str n bool -- n n n )
   {: m:^ raw:str pos:n partial:bool :}
   m CMAP-CID @ 0= if PDF:E-STREAM-FORM throw then
   m raw pos SOURCE-CODE {: width:n code:n :}
   width 0= if m raw pos partial SUBSTITUTE exit then
   m width code false FIND-IN dup NULL-PTR <> if
      dup RANGE-CID @ swap RANGE-ORIGIN @ - code + code pos width + exit then drop
   m width code NOTDEF code pos width + ;
: NEXT-CID ( ^cmap str n -- n n )
   false NEXT-CID-PART swap drop ;
;package
