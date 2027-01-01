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
: CID-NUMBER ( str -- n )
   dup INTEGER? 0= if PDF:E-SYNTAX throw then PDF:UNSIGNED ;
: TOK ( str PDF:token-kind ^reader -- )
   {: raw:str kind:PDF:token-kind r:^ :}
   raw r CONTROL if exit then
   r READER-KIND @ {: group:n :}
   group 0= if
      r READER-WMODE @ if raw CID-NUMBER 0<> if PDF:E-STREAM-FORM throw then
         false r READER-WMODE ! -1 r READER-LAST ! exit then
      r READER-MAP @ CMAP-CID @ if raw s" /WMode" PDF:NAME= if
         true r READER-WMODE ! -1 r READER-LAST ! exit then then
      raw INTEGER? if raw PDF:UNSIGNED else -1 then r READER-LAST ! exit then
   r READER-COUNT @ 0 <= if PDF:E-SYNTAX throw then
   r READER-PHASE @ {: phase:n :}
   phase 0= if
      raw kind r DECODE {: s:str :} s CODE r READER-LOW ! s STR:LEN r READER-WIDTH !
      1 r READER-PHASE ! exit
   then
   group 4 = group 6 = or if
      r r READER-LOW @ dup raw CID-NUMBER group 6 = ADD-CID r FINISH-ENTRY exit then
   group 2 = if r r READER-LOW @ dup raw kind r DECODE DEST false ADD r FINISH-ENTRY exit then
   phase 1 = if
      raw kind r DECODE {: s:str :} s STR:LEN r READER-WIDTH @ <> if PDF:E-SYNTAX throw then
      s CODE {: hi:n :} hi r READER-LOW @ < if PDF:E-SYNTAX throw then hi r READER-HIGH !
      group 1 = if r r READER-LOW @ hi s" " true ADD r FINISH-ENTRY
      else 2 r READER-PHASE ! then exit
   then
   phase 2 = if
      group 5 = group 7 = or if r r READER-LOW @ r READER-HIGH @
         raw CID-NUMBER group 7 = ADD-CID r FINISH-ENTRY exit then
      raw s" [" STR:= if 3 r READER-PHASE ! exit then
      r r READER-LOW @ r READER-HIGH @ raw kind r DECODE DEST false ADD r FINISH-ENTRY exit
   then
   phase 4 = if raw s" ]" STR:= 0= if PDF:E-SYNTAX throw then r FINISH-ENTRY exit then
   r READER-LOW @ {: code:n :} r code code raw kind r DECODE DEST false ADD
   code r READER-HIGH @ = if 4 r READER-PHASE ! else code 1+ r READER-LOW ! then ;
: LESS? ( ^range ^range -- bool )
   {: a:^ b:^ :} a RANGE-WIDTH @ b RANGE-WIDTH @ = if a RANGE-LOW @ b RANGE-LOW @ < else a RANGE-WIDTH @ b RANGE-WIDTH @ < then ;
: ORDER ( ^VEC:vector<^range> -- )
   {: v:^ :} v VEC:COUNT {: n:n :}
   n 2 < if exit then v 0 VEC:AT n [: LESS? ;] SORT:SORT!
   n 1 ?do
      v i 1- VEC:AT @ {: a:^ :} v i VEC:AT @ {: b:^ :}
      a RANGE-WIDTH @ b RANGE-WIDTH @ = a RANGE-HIGH @ b RANGE-LOW @ >= and if PDF:E-SYNTAX throw then
   loop ;
: FINISH ( ^reader -- ^cmap )
   {: r:^ :} r READER-KIND @ 0<> r READER-WMODE @ or if PDF:E-SYNTAX throw then
   r READER-MAP @ {: m:^ :} m CMAP-SPACES @ VEC:COUNT 0= if PDF:E-SYNTAX throw then
   m CMAP-SPACES @ ORDER m CMAP-RANGES @ ORDER
   m CMAP-CID @ if m CMAP-NOTDEF @ ORDER then m ;
: READER ( ^cmap ^ARENA:arena -- ^reader )
   {: m:^ a:^ :} a ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :}
   m r READER-MAP ! 0 r READER-KIND ! -1 r READER-LAST ! 0 r READER-PHASE ! 0 r READER-COUNT ! false r READER-WMODE ! r ;
: PARSE-IN ( str ^cmap ^ARENA:arena -- ^cmap )
   {: raw:str m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   l raw [: r TOK ;] PDF:FEED l [: r TOK ;] PDF:FINISH r FINISH ;
: READ-IN ( ^PDF:index PDF:reference ^cmap ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   ix ref [: l swap [: r TOK ;] PDF:FEED ;] PDF:STREAM-EACH drop
   l [: r TOK ;] PDF:FINISH r FINISH ;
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
: PREFIX? ( ^cmap str n -- bool )
   {: m:^ raw:str pos:n :}
   raw STR:LEN pos - {: count:n :}
   count 4 >= if false exit then raw pos count STR:SLICE CODE {: prefix:n :}
   5 count 1+ ?do
      i count - 8 * {: shift:n :}
      prefix shift lshift {: lo:n :} prefix 1+ shift lshift 1- {: hi:n :}
      m CMAP-SPACES @ i lo FIRST-RANGE dup NULL-PTR <> if
         RANGE-LOW @ hi <= if true unloop exit then else drop then
   loop false ;
: SOURCE-CODE ( ^cmap str n bool -- n n )
   {: m:^ raw:str pos:n partial:bool :}
   pos 0< pos raw STR:LEN >= or if PDF:E-REFERENCE throw then
   0 0 4 0 ?do {: found:n code:n :}
      i 1+ {: width:n :}
      pos width + raw STR:LEN <= if raw pos width STR:SLICE CODE {: value:n :}
         m CMAP-SPACES @ width value FIND NULL-PTR <> if
            found 0<> if PDF:E-SYNTAX throw then width value
         else found code then
      else found code then
   loop {: width:n code:n :}
   m CMAP-CID @ if m raw pos PREFIX? if
      width 0<> if PDF:E-SYNTAX throw then
      partial if 0 0 exit then
   then then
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
   m CMAP-SPACES @ width code FIND NULL-PTR = if PDF:E-REFERENCE throw then
   m width code out UNICODE-APPEND ;
: NEXT ( ^cmap str n ^VEC:vector<u8> -- n )
   {: m:^ raw:str pos:n out:^ :}
   m CMAP-CID @ if PDF:E-STREAM-FORM throw then
   m raw pos false SOURCE-CODE {: width:n code:n :}
   m width code out UNICODE-APPEND pos width + ;
\ CID mapping determines geometry and widths, independently of ToUnicode.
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
