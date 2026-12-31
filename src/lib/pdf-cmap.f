\ A ToUnicode CMap is an indexed table of source-code ranges and UTF-16BE
\ destinations. Direct ranges remain ranges; sequential glyph decoding
\ reuses one small byte buffer. No PostScript is executed.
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
;STRUCTURE
public
STRUCTURE cmap OPAQUE DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD spaces ^VEC:vector<^range>
   FIELD ranges ^VEC:vector<^range>
   FIELD buf ^VEC:vector<u8>
;STRUCTURE
private
STRUCTURE reader DERIVE addr
   FIELD map ^cmap
   FIELD kind n
   FIELD count n
   FIELD last n
   FIELD phase n
   FIELD width n
   FIELD low n
   FIELD high n
;STRUCTURE
: NEW ( ^ARENA:arena -- ^cmap )
   {: a:^ :} a ARENA:ALLOCATOR [type] cmap ALLOC:NEW {: m:^ :}
   a m CMAP-OWNER !
   a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-SPACES !
   a ARENA:ALLOCATOR 0 [type] ^range VEC:NEW m CMAP-RANGES !
   a ARENA:ALLOCATOR VEC:NEW-BYTES m CMAP-BUF ! m ;
: BYTE ( str n -- n ) {: s:str i:n :} s STR:DATA i + c@ ;
: CODE ( str -- n )
   {: s:str :} s STR:LEN dup 1 < swap 4 > or if PDF:E-SYNTAX throw then
   0 s STR:LEN 0 ?do 256 * s i BYTE + loop ;
: ADD ( ^reader n n str bool -- )
   {: r:^ lo:n hi:n dest:str space:bool :}
   lo hi > if PDF:E-SYNTAX throw then
   r READER-MAP @ {: m:^ :} m CMAP-OWNER @ {: a:^ :}
   a ARENA:ALLOCATOR [type] range ALLOC:NEW {: row:^ :}
   r READER-WIDTH @ row RANGE-WIDTH ! lo row RANGE-LOW ! hi row RANGE-HIGH !
   dest a ARENA:COPY row RANGE-MAPPED !
   row space if m CMAP-SPACES @ else m CMAP-RANGES @ then VEC:PUSH ! ;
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
   {: r:^ :} r READER-KIND @ 0<> if PDF:E-SYNTAX throw then
   r READER-MAP @ {: m:^ :} m CMAP-SPACES @ VEC:COUNT 0= if PDF:E-SYNTAX throw then
   m CMAP-SPACES @ ORDER m CMAP-RANGES @ ORDER m ;
: READER ( ^cmap ^ARENA:arena -- ^reader )
   {: m:^ a:^ :} a ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :}
   m r READER-MAP ! 0 r READER-KIND ! -1 r READER-LAST ! 0 r READER-PHASE ! 0 r READER-COUNT ! r ;
: PARSE-IN ( str ^cmap ^ARENA:arena -- ^cmap )
   {: raw:str m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   l raw [: r TOK ;] PDF:FEED l [: r TOK ;] PDF:FINISH r FINISH ;
: READ-IN ( ^PDF:index PDF:reference ^cmap ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference m:^ tmp:^ :} m tmp READER {: r:^ :} tmp PDF:LEXER {: l:^ :}
   ix ref [: l swap [: r TOK ;] PDF:FEED ;] PDF:STREAM-EACH drop
   l [: r TOK ;] PDF:FINISH r FINISH ;
public
: PARSE ( str ^ARENA:arena -- ^cmap )
   {: raw:str a:^ :} a NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: raw m tmp PARSE-IN ;] [: tmp ARENA:RELEASE ;] finally ;
: READ ( ^PDF:index PDF:reference ^ARENA:arena -- ^cmap )
   {: ix:^ ref:PDF:reference a:^ :} a NEW {: m:^ :} ARENA:NEW {: tmp:^ :}
   [: ix ref m tmp READ-IN ;] [: tmp ARENA:RELEASE ;] finally ;
private
: FIND ( ^VEC:vector<^range> n n -- ^range )
   {: v:^ width:n code:n :}
   0 v VEC:COUNT begin 2dup < while {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :} v mid VEC:AT @ {: row:^ :}
      row RANGE-WIDTH @ width < row RANGE-WIDTH @ width = row RANGE-HIGH @ code < and or if mid 1+ hi
      else row RANGE-WIDTH @ width > row RANGE-LOW @ code > or if lo mid else row exit then then
   repeat 2drop NULL-PTR ;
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
public
\ Consume a source code and append decoded Unicode to the caller's vector.
\ A missing or ambiguous code is an error; never emit a guessed glyph.
: NEXT ( ^cmap str n ^VEC:vector<u8> -- n )
   {: m:^ raw:str pos:n out:^ :}
   pos 0< pos raw STR:LEN >= or if PDF:E-REFERENCE throw then
   0 0 4 0 ?do {: found:n code:n :}
      i 1+ {: width:n :}
      pos width + raw STR:LEN <= if raw pos width STR:SLICE CODE {: value:n :}
         m CMAP-SPACES @ width value FIND NULL-PTR <> if
            found 0<> if PDF:E-SYNTAX throw then width value
         else found code then
      else found code then
   loop {: width:n code:n :}
   width 0= if PDF:E-REFERENCE throw then
   m CMAP-RANGES @ width code FIND {: row:^ :}
   row NULL-PTR = if PDF:E-REFERENCE throw then
   row RANGE-MAPPED @ code row RANGE-LOW @ - m CMAP-BUF @ INCREMENT out UTF16
   pos width + ;
;package
