\ Unicode and horizontal CID CMaps share indexed source-code ranges.
\ Direct ranges remain ranges; sequential decoding reuses a small buffer.
\ No PostScript is executed.
require src/lib/pdf.f
require src/lib/pdf-content.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/string.f
require src/lib/utf8-scalar.f

package PDF-CMAP
private
STRUCTURE range OPAQUE DERIVE addr
   FIELD width n
   FIELD low n
   FIELD high n
   FIELD mapped str
   FIELD cid n
;STRUCTURE
public
STRUCTURE cmap OPAQUE DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD spaces ^VEC:vector<^range>
   FIELD ranges ^VEC:vector<^range>
   FIELD notdef ^VEC:vector<^range>
   FIELD cid bool
   FIELD buf ^VEC:vector<u8>
;STRUCTURE
private
STRUCTURE reader DERIVE addr
   FIELD map ^cmap
   FIELD kind n
   FIELD count n
   FIELD last n
   FIELD phase n
   FIELD wmode bool
   FIELD decoder ^PDF-CONTENT:decoder
   FIELD token ^VEC:vector<u8>
   FIELD fragment bool
   FIELD numeric bool
   FIELD overflow bool
   FIELD number-bad bool
   FIELD number n
   FIELD width n
   FIELD low n
   FIELD high n
;STRUCTURE
: NEW ( ^ARENA:arena bool -- ^cmap )
   {: a:^ cid:bool :} a ARENA:ALLOCATOR [type] cmap ALLOC:NEW {: m:^ :}
   a m CMAP-OWNER ! cid m CMAP-CID !
   a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-SPACES !
   a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-RANGES !
   cid if a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-NOTDEF ! then
   a ARENA:ALLOCATOR VEC:NEW-BYTES m CMAP-BUF ! m ;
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
   row rows VEC:PUSH ! row ;
: ADD ( ^reader n n str bool -- )
   {: r:^ lo:n hi:n dest:str space:bool :}
   r READER-MAP @ {: m:^ :}
   r lo hi space if m CMAP-SPACES @ else m CMAP-RANGES @ then ADD-ROW
   dest m CMAP-OWNER @ ARENA:COPY swap RANGE-MAPPED ! ;
: ADD-CID ( ^reader n n n bool -- )
   {: r:^ lo:n hi:n cid:n notdef:bool :}
   cid 65535 > hi lo < or if PDF:E-SYNTAX throw then
   notdef 0= if cid hi lo - + 65535 > if PDF:E-SYNTAX throw then then
   r READER-MAP @ {: m:^ :}
   r lo hi notdef if m CMAP-NOTDEF @ else m CMAP-RANGES @ then ADD-ROW
   cid swap RANGE-CID ! ;
: DECODE ( str PDF:token-kind ^reader -- str )
   {: raw:str kind:PDF:token-kind r:^ :}
   r READER-MAP @ CMAP-BUF @ {: b:^ :} b 0 VEC:RESIZE-N
   kind MATCH PDF:token-kind
      hex-string OF raw kind b PDF-CONTENT:STRING+ ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF word OF PDF:E-SYNTAX throw ENDOF
      name OF PDF:E-SYNTAX throw ENDOF literal OF PDF:E-SYNTAX throw ENDOF
      array-open OF PDF:E-SYNTAX throw ENDOF array-close OF PDF:E-SYNTAX throw ENDOF
      dict-open OF PDF:E-SYNTAX throw ENDOF dict-close OF PDF:E-SYNTAX throw ENDOF
   ;MATCH b VEC:BYTES ;
: FINISH-ENTRY ( ^reader -- )
   {: r:^ :} r READER-COUNT @ dup 0 <= if PDF:E-SYNTAX throw then 1- r READER-COUNT !
   0 r READER-PHASE ! ;
: START ( ^reader n -- )
   {: r:^ kind:n :} r READER-KIND @ 0<> r READER-LAST @ 0< or if PDF:E-SYNTAX throw then
   kind 1 <> if kind 4 >= r READER-MAP @ CMAP-CID @ xor if PDF:E-STREAM-FORM throw then then
   kind r READER-KIND ! r READER-LAST @ r READER-COUNT ! 0 r READER-PHASE ! ;
: END ( ^reader n -- )
   {: r:^ kind:n :}
   r READER-KIND @ kind <> r READER-COUNT @ 0<> or r READER-PHASE @ 0<> or if PDF:E-SYNTAX throw then
   0 r READER-KIND ! -1 r READER-LAST ! ;
: INTEGER? ( str -- bool )
   {: s:str :} s STR:LEN 0= if false exit then
   s STR:LEN 0 ?do s i BYTE dup 48 < swap 57 > or if false unloop exit then loop true ;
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
   word s" usecmap" STR:= if PDF:E-STREAM-FORM throw then
   false ;
: DEST ( str -- str )
   dup STR:LEN dup 0= swap 2 mod 0<> or if PDF:E-SYNTAX throw then ;
: TOK ( str PDF:token-kind ^reader -- )
   {: raw:str kind:PDF:token-kind r:^ :}
   raw r CONTROL if exit then
   r READER-KIND @ {: group:n :}
   group 0= if raw INTEGER? if raw PDF:UNSIGNED else -1 then r READER-LAST ! exit then
   r READER-COUNT @ 0 <= if PDF:E-SYNTAX throw then
   r READER-PHASE @ {: phase:n :}
   phase 0= if
      raw kind r DECODE {: s:str :} s CODE r READER-LOW ! s STR:LEN r READER-WIDTH !
      1 r READER-PHASE ! exit
   then
   group 2 = if r r READER-LOW @ dup raw kind r DECODE DEST false ADD r FINISH-ENTRY exit then
   phase 1 = if
      raw kind r DECODE {: s:str :} s STR:LEN r READER-WIDTH @ <> if PDF:E-SYNTAX throw then
      s CODE {: hi:n :} hi r READER-LOW @ < if PDF:E-SYNTAX throw then hi r READER-HIGH !
      group 1 = if r r READER-LOW @ hi s" " true ADD r FINISH-ENTRY
      else 2 r READER-PHASE ! then exit
   then
   phase 2 = if
      raw s" [" STR:= if 3 r READER-PHASE ! exit then
      r r READER-LOW @ r READER-HIGH @ raw kind r DECODE DEST false ADD r FINISH-ENTRY exit
   then
   phase 4 = if raw s" ]" STR:= 0= if PDF:E-SYNTAX throw then r FINISH-ENTRY exit then
   r READER-LOW @ {: code:n :} r code code raw kind r DECODE DEST false ADD
   code r READER-HIGH @ = if 4 r READER-PHASE ! else code 1+ r READER-LOW ! then ;
: CID-VALUE ( n ^reader -- )
   {: value:n r:^ :} r READER-KIND @ {: group:n :}
   group 0= if r READER-WMODE @ if value 0<> if PDF:E-STREAM-FORM throw then
         false r READER-WMODE ! -1 r READER-LAST ! else value r READER-LAST ! then exit then
   r READER-COUNT @ 0 <= if PDF:E-SYNTAX throw then
   r READER-PHASE @ {: phase:n :}
   group 4 = group 6 = or phase 1 = and if
      r r READER-LOW @ dup value group 6 = ADD-CID r FINISH-ENTRY exit then
   group 5 = group 7 = or phase 2 = and if
      r r READER-LOW @ r READER-HIGH @ value group 7 = ADD-CID r FINISH-ENTRY exit then
   PDF:E-SYNTAX throw ;
: CID-CODE ( str ^reader -- )
   {: bytes:str r:^ :} r READER-KIND @ {: group:n :}
   r READER-COUNT @ 0 <= if PDF:E-SYNTAX throw then
   bytes CODE {: value:n :} r READER-PHASE @ {: phase:n :}
   phase 0= if value r READER-LOW ! bytes STR:LEN r READER-WIDTH ! 1 r READER-PHASE ! exit then
   phase 1 <> group 4 = group 6 = or or if PDF:E-SYNTAX throw then
   bytes STR:LEN r READER-WIDTH @ <> value r READER-LOW @ < or if PDF:E-SYNTAX throw then
   value r READER-HIGH ! group 1 = if r r READER-LOW @ value s" " true ADD r FINISH-ENTRY
   else 2 r READER-PHASE ! then ;
: CID-DECODED ( str ^reader -- )
   {: bytes:str r:^ :} r READER-MAP @ CMAP-BUF @ {: b:^ :}
   bytes STR:LEN b VEC:COUNT + 4 > if PDF:E-SYNTAX throw then bytes b VEC:APPEND ;
\ Keep only enough spelling for grammar words and escaped /WMode.
\ Decimal values are folded independently, including arbitrary leading zeros.
: CID-TEXT ( str ^reader -- )
   {: part:str r:^ :} r READER-TOKEN @ {: b:^ :}
   24 b VEC:COUNT - part STR:LEN min {: take:n :}
   part 0 take STR:SLICE b VEC:APPEND
   part STR:LEN take > if true r READER-OVERFLOW ! then
   r READER-NUMERIC @ if part STR:LEN 0 ?do part i BYTE 48 - {: digit:n :}
      digit 0< digit 9 > or if false r READER-NUMERIC ! unloop exit then
      r READER-NUMBER-BAD @ 0= if
         r READER-NUMBER @ dup 9223372036854775807 digit - 10 / > if drop true r READER-NUMBER-BAD !
         else 10 * digit + r READER-NUMBER ! then then
   loop then ;
: CID-FINISH-TEXT ( ^reader -- )
   {: r:^ :} r READER-NUMERIC @ if r READER-NUMBER-BAD @ if PDF:E-SYNTAX throw then r READER-NUMBER @ r CID-VALUE exit then
   r READER-WMODE @ if PDF:E-SYNTAX throw then
   r READER-TOKEN @ VEC:BYTES {: token:str :}
   r READER-OVERFLOW @ 0= if token r CONTROL if exit then then
   r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then
   r READER-OVERFLOW @ 0= if token s" /WMode" PDF:NAME= if true r READER-WMODE ! then then -1 r READER-LAST ! ;
: WORD? ( PDF:token-kind -- bool )
   MATCH PDF:token-kind word OF true ENDOF name OF false ENDOF hex-string OF false ENDOF literal OF false ENDOF
      array-open OF false ENDOF array-close OF false ENDOF dict-open OF false ENDOF dict-close OF false ENDOF eof OF false ENDOF ;MATCH ;
: HEX? ( PDF:token-kind -- bool )
   MATCH PDF:token-kind hex-string OF true ENDOF word OF false ENDOF name OF false ENDOF literal OF false ENDOF
      array-open OF false ENDOF array-close OF false ENDOF dict-open OF false ENDOF dict-close OF false ENDOF eof OF false ENDOF ;MATCH ;
: CID-PART ( str PDF:token-kind bool ^reader -- )
   {: part:str kind:PDF:token-kind final:bool r:^ :}
   r READER-FRAGMENT @ 0= if
      r READER-TOKEN @ 0 VEC:RESIZE-N false r READER-OVERFLOW ! false r READER-NUMBER-BAD ! 0 r READER-NUMBER !
      kind WORD? r READER-NUMERIC ! true r READER-FRAGMENT !
      kind HEX? r READER-KIND @ 0<> and if
         r READER-MAP @ CMAP-BUF @ 0 VEC:RESIZE-N kind r READER-DECODER @ PDF-CONTENT:DECODE-START then
   then
   kind MATCH PDF:token-kind
      word OF part r CID-TEXT final if r CID-FINISH-TEXT then ENDOF
      name OF part r CID-TEXT final if r CID-FINISH-TEXT then ENDOF
      hex-string OF r READER-KIND @ 0<> if
         part final r READER-DECODER @ [: r CID-DECODED ;] PDF-CONTENT:DECODE-FEED
         final if r READER-MAP @ CMAP-BUF @ VEC:BYTES r CID-CODE then
      else final if r READER-WMODE @ if PDF:E-SYNTAX throw then -1 r READER-LAST ! then then ENDOF
      literal OF r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then final if -1 r READER-LAST ! then ENDOF
      array-open OF r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then -1 r READER-LAST ! ENDOF
      array-close OF r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then -1 r READER-LAST ! ENDOF
      dict-open OF r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then -1 r READER-LAST ! ENDOF
      dict-close OF r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then -1 r READER-LAST ! ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF
   ;MATCH final if false r READER-FRAGMENT ! then ;
: LESS? ( ^range ^range -- bool )
   {: a:^ b:^ :} a RANGE-WIDTH @ b RANGE-WIDTH @ = if a RANGE-LOW @ b RANGE-LOW @ < else a RANGE-WIDTH @ b RANGE-WIDTH @ < then ;
: ORDER ( ^VEC:vector<^range> -- )
   {: v:^ :} v VEC:COUNT {: n:n :}
   n 2 < if exit then v 0 VEC:AT n [: LESS? ;] SORT:SORT!
   n 1 ?do
      v i 1- VEC:AT @ {: a:^ :} v i VEC:AT @ {: b:^ :}
      a RANGE-WIDTH @ b RANGE-WIDTH @ = a RANGE-HIGH @ b RANGE-LOW @ >= and if PDF:E-SYNTAX throw then
   loop ;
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
   n 1 > if v 0 VEC:AT n [: LESS? ;] SORT:SORT! then
   n 0 ?do v i VEC:AT @ {: row:^ :}
      row SPACE-VALID? 0= if PDF:E-SYNTAX throw then
      i 1+ begin dup n < while {: at:n :} v at VEC:AT @ {: next:^ :}
         row RANGE-WIDTH @ next RANGE-WIDTH @ <> row RANGE-HIGH @ next RANGE-LOW @ < or if n
         else row next OVERLAP? if PDF:E-SYNTAX throw then at 1+ then
      repeat drop
   loop ;
: FINISH ( ^reader -- ^cmap )
   {: r:^ :} r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then
   r READER-MAP @ {: m:^ :} m CMAP-SPACES @ VEC:COUNT 0= if PDF:E-SYNTAX throw then
   m CMAP-SPACES @ ORDER-SPACES m CMAP-RANGES @ ORDER
   m CMAP-CID @ if m CMAP-NOTDEF @ ORDER then m ;
: READER ( ^cmap ^ARENA:arena -- ^reader )
   {: m:^ a:^ :} a ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :}
   m r READER-MAP ! 0 r READER-KIND ! -1 r READER-LAST ! 0 r READER-PHASE ! 0 r READER-COUNT ! false r READER-WMODE !
   m CMAP-CID @ if a PDF-CONTENT:DECODER r READER-DECODER ! a ARENA:ALLOCATOR VEC:NEW-BYTES r READER-TOKEN ! false r READER-FRAGMENT ! then r ;
: PARSE-IN ( str ^cmap ^ARENA:arena -- ^cmap )
   {: raw:str m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   m CMAP-CID @ if l raw [: r CID-PART ;] PDF:FEED-TOKEN-PARTS l [: r CID-PART ;] PDF:FINISH-FRAGMENTS
   else l raw [: r TOK ;] PDF:FEED l [: r TOK ;] PDF:FINISH then r FINISH ;
: READ-IN ( ^PDF:index PDF:reference ^cmap ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   m CMAP-CID @ if ix ref [: l swap [: r CID-PART ;] PDF:FEED-TOKEN-PARTS ;] PDF:STREAM-EACH drop
      l [: r CID-PART ;] PDF:FINISH-FRAGMENTS
   else ix ref [: l swap [: r TOK ;] PDF:FEED ;] PDF:STREAM-EACH drop l [: r TOK ;] PDF:FINISH then r FINISH ;
public
: PARSE ( str ^ARENA:arena -- ^cmap )
   {: raw:str a:^ :} a false NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: raw m tmp PARSE-IN ;] [: tmp ARENA:RELEASE ;] finally ;
: READ ( ^PDF:index PDF:reference ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference a:^ :} a false NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: ix ref m tmp READ-IN ;] [: tmp ARENA:RELEASE ;] finally ;
: PARSE-CID ( str ^ARENA:arena -- ^cmap )
   {: raw:str a:^ :} a true NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: raw m tmp PARSE-IN ;] [: tmp ARENA:RELEASE ;] finally ;
: READ-CID ( ^PDF:index PDF:reference ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference a:^ :} a true NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: ix ref m tmp READ-IN ;] [: tmp ARENA:RELEASE ;] finally ;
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
: UTF16 ( str ^VEC:vector<u8> -- )
   {: bytes:str out:^ :}
   0 begin dup bytes STR:LEN < while {: at:n :}
      bytes at BYTE 256 * bytes at 1+ BYTE + {: unit:n :}
      unit $D800 >= unit $DBFF <= and if
         at 3 + bytes STR:LEN >= if PDF:E-SYNTAX throw then
         bytes at 2 + BYTE 256 * bytes at 3 + BYTE + {: tail:n :}
         tail $DC00 < tail $DFFF > or if PDF:E-SYNTAX throw then
         unit $D800 - 1024 * tail $DC00 - + $10000 + out UTF8:APPEND-SCALAR at 4 +
      else unit $DC00 >= unit $DFFF <= and if PDF:E-SYNTAX throw then
         unit out UTF8:APPEND-SCALAR at 2 +
      then
   repeat drop ;
: INCREMENT ( str n ^VEC:vector<u8> -- str )
   {: raw:str offset:n b:^ :}
   b 0 VEC:RESIZE-N raw b VEC:APPEND
   offset raw STR:LEN begin dup 0 > over 0<> and while {: carry:n i:n :}
      i 1- {: at:n :} b at VEC:AT {: ptr:^ :}
      ptr c@ carry + {: n-byte:n :} n-byte 255 and >U8 ptr c!
      n-byte 256 / at
   repeat drop 0<> if PDF:E-SYNTAX throw then b VEC:BYTES ;
: SPACE-CODE? ( ^range n n -- bool )
   {: row:^ width:n code:n :}
   width row RANGE-WIDTH @ > if false exit then
   width 0 ?do code width i - 1- OCTET {: byte:n :}
      row RANGE-WIDTH @ i - 1- {: shift:n :}
      byte row RANGE-LOW @ shift OCTET < byte row RANGE-HIGH @ shift OCTET > or if false unloop exit then
   loop true ;
: IN-SPACE? ( ^cmap n n -- bool )
   {: m:^ width:n code:n :} m CMAP-SPACES @ {: spaces:^ :}
   spaces VEC:COUNT 0 ?do spaces i VEC:AT @ {: row:^ :}
      row RANGE-WIDTH @ width = if row width code SPACE-CODE? if true unloop exit then then
   loop false ;
: SOURCE-CODE ( ^cmap str n bool -- n n )
   {: m:^ raw:str pos:n partial:bool :}
   pos 0< pos raw STR:LEN >= or if PDF:E-REFERENCE throw then
   raw STR:LEN pos - 4 min {: available:n :} raw pos available STR:SLICE CODE {: prefix-code:n :}
   m CMAP-SPACES @ {: spaces:^ :}
   0 0 false spaces VEC:COUNT 0 ?do {: found:n code:n prefix:bool :}
      spaces i VEC:AT @ {: row:^ :} row RANGE-WIDTH @ {: width:n :}
      available width min {: count:n :} prefix-code available count - 8 * rshift {: value:n :}
      row count value SPACE-CODE? if count width = if
         found 0<> if PDF:E-SYNTAX throw then width value prefix
      else found code true then else found code prefix then
   loop {: width:n code:n prefix:bool :}
   m CMAP-CID @ prefix and if width 0<> if PDF:E-SYNTAX throw then partial if 0 0 exit then then
   width 0= if PDF:E-REFERENCE throw then width code ;
: UNICODE-APPEND ( ^cmap n n ^VEC:vector<u8> -- )
   {: m:^ width:n code:n out:^ :}
   m CMAP-RANGES @ width code FIND {: row:^ :}
   row NULL-PTR = if PDF:E-REFERENCE throw then
   row RANGE-MAPPED @ code row RANGE-LOW @ - m CMAP-BUF @ INCREMENT out UTF16 ;
public
\ A font Encoding CMap has already determined the code width and value.
: APPEND-CODE ( ^cmap n n ^VEC:vector<u8> -- )
   {: m:^ width:n code:n out:^ :}
   m CMAP-CID @ if PDF:E-STREAM-FORM throw then
   m width code IN-SPACE? 0= if PDF:E-REFERENCE throw then
   m width code out UNICODE-APPEND ;
: NEXT ( ^cmap str n ^VEC:vector<u8> -- n )
   {: m:^ raw:str pos:n out:^ :}
   m CMAP-CID @ if PDF:E-STREAM-FORM throw then
   m raw pos false SOURCE-CODE {: width:n code:n :}
   m width code out UNICODE-APPEND pos width + ;
\ CID mapping determines geometry and widths, independently of ToUnicode.
\ Notdef applies here when there is no primary code mapping. A selected CID
\ absent from its actual descendant face still refuses at geometry resolution.
: NEXT-CID-PART ( ^cmap str n bool -- n n n )
   {: m:^ raw:str pos:n partial:bool :}
   m CMAP-CID @ 0= if PDF:E-STREAM-FORM throw then
   m raw pos partial SOURCE-CODE {: width:n code:n :}
   width 0= if 0 0 -1 exit then
   m CMAP-RANGES @ width code FIND dup NULL-PTR <> if
      dup RANGE-CID @ swap RANGE-LOW @ - code + code pos width + exit then drop
   m CMAP-NOTDEF @ width code FIND dup NULL-PTR = if drop PDF:E-REFERENCE throw then
   RANGE-CID @ code pos width + ;
: NEXT-CID ( ^cmap str n -- n n )
   false NEXT-CID-PART swap drop ;
;package
