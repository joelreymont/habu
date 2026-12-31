\ A content operator owns only its operands. Token lifetimes may end
\ before an operator arrives; the reused byte vector and offset records
\ keep them without retaining page text or allocating per operand.
require src/lib/pdf.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/span.f

package PDF-CONTENT
private
STRUCTURE operand-slot OPAQUE DERIVE addr
   FIELD off n
   FIELD len n
   FIELD kind PDF:token-kind
;STRUCTURE
public
STRUCTURE operands OPAQUE DERIVE addr
   FIELD buf ^VEC:vector<u8>
   FIELD items ^VEC:vector<operand-slot>
   FIELD open ^VEC:vector<n>
;STRUCTURE
private
: NEW ( ^ARENA:arena -- ^operands )
   {: a:^ :} a ARENA:ALLOCATOR [type] operands ALLOC:NEW {: o:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES o OPERANDS-BUF !
   a ARENA:ALLOCATOR 0 [type] operand-slot VEC:NEW o OPERANDS-ITEMS !
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW o OPERANDS-OPEN ! o ;
: HOLD ( str PDF:token-kind ^operands -- )
   {: text:str kind:PDF:token-kind o:^ :}
   o OPERANDS-ITEMS @ VEC:PUSH {: row:^ :}
   o OPERANDS-BUF @ {: bytes:^ :} bytes VEC:COUNT row OPERAND-SLOT-OFF !
   text STR:LEN row OPERAND-SLOT-LEN ! kind row OPERAND-SLOT-KIND !
   text bytes VEC:APPEND ;
public
\ Tokens of the operator's operand list, including array/dictionary
\ delimiters. Their spelling is borrowed only during the operator sink.
: OPERANDS# ( ^operands -- n ) OPERANDS-ITEMS @ VEC:COUNT ;
: OPERAND ( ^operands n -- str PDF:token-kind )
   {: o:^ at:n :} at 0< at o OPERANDS# >= or if PDF:E-SYNTAX throw then
   o OPERANDS-ITEMS @ at VEC:AT {: row:^ :}
   o OPERANDS-BUF @ VEC:BYTES row OPERAND-SLOT-OFF @ row OPERAND-SLOT-LEN @ STR:SLICE row OPERAND-SLOT-KIND @ ;
private
: BYTE ( str n -- n ) {: s:str at:n :} s STR:DATA at + c@ ;
: DIGIT? ( n -- bool ) dup 48 >= swap 57 <= and ;
: NUMBER? ( str -- bool )
   {: s:str :} s STR:LEN 0= if false exit then
   s 0 BYTE dup 43 = swap 45 = or if 1 else 0 then {: start:n :}
   false false s STR:LEN start ?do {: digit:bool dot:bool :}
      s i BYTE {: ch:n :}
      ch DIGIT? if true dot
      else ch 46 = dot 0= and if digit true else false unloop exit then then
   loop drop ;
: VALUE-WORD? ( str -- bool )
   {: text:str :}
   text NUMBER? text s" true" STR:= or text s" false" STR:= or text s" null" STR:= or ;
: CLOSE ( ^operands n -- )
   {: o:^ kind:n :} o OPERANDS-OPEN @ {: opens:^ :}
   opens VEC:COUNT dup 0= if PDF:E-SYNTAX throw then 1- {: at:n :}
   opens at VEC:AT @ kind <> if PDF:E-SYNTAX throw then opens at VEC:RESIZE-N ;
: OPERATOR ( str ^operands [ str ^operands -- ] -- )
   {: op:str o:^ sink :}
   o OPERANDS-OPEN @ VEC:COUNT 0<> if PDF:E-SYNTAX throw then
   op s" BI" STR:= if PDF:E-STREAM-FORM throw then
   op o sink execute
   o OPERANDS-BUF @ 0 VEC:RESIZE-N o OPERANDS-ITEMS @ 0 VEC:RESIZE-N ;
: TOKEN-IN ( str PDF:token-kind ^operands [ str ^operands -- ] -- )
   {: text:str kind:PDF:token-kind o:^ sink :}
   kind MATCH PDF:token-kind
      word OF text VALUE-WORD? if text kind o HOLD else text o sink OPERATOR then ENDOF
      name OF text kind o HOLD ENDOF
      literal OF text kind o HOLD ENDOF
      hex-string OF text kind o HOLD ENDOF
      array-open OF 1 o OPERANDS-OPEN @ VEC:PUSH ! text kind o HOLD ENDOF
      array-close OF o 1 CLOSE text kind o HOLD ENDOF
      dict-open OF 2 o OPERANDS-OPEN @ VEC:PUSH ! text kind o HOLD ENDOF
      dict-close OF o 2 CLOSE text kind o HOLD ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF
   ;MATCH ;
: OPERATORS-IN ( ^PDF:index ^PDF:page [ str ^operands -- ] ^ARENA:arena -- )
   {: ix:^ p:^ sink a:^ :} a NEW {: o:^ :}
   ix p [: o sink TOKEN-IN ;] PDF:CONTENT-TOKENS
   o OPERANDS# 0<> o OPERANDS-OPEN @ VEC:COUNT 0<> or if PDF:E-SYNTAX throw then ;
public
\ Synchronous visitor over logical page operators. Scratch scales with the
\ largest operand list, not the number of operators. Binary inline images
\ are explicitly unsupported until their own byte-oriented decoder exists.
: OPERATORS-EACH ( ^PDF:index ^PDF:page [ str ^operands -- ] -- )
   {: ix:^ p:^ sink :} ARENA:NEW {: a:^ :}
   [: ix p sink a OPERATORS-IN ;] [: a ARENA:RELEASE ;] finally ;

private
: STREAM-IN ( ^PDF:index PDF:reference [ str ^operands -- ] ^ARENA:arena -- )
   {: ix:^ ref:PDF:reference sink a:^ :} a NEW {: o:^ :} a PDF:LEXER {: l:^ :}
   ix ref [: l swap [: o sink TOKEN-IN ;] PDF:FEED ;] PDF:STREAM-EACH drop
   l [: o sink TOKEN-IN ;] PDF:FINISH
   o OPERANDS# 0<> o OPERANDS-OPEN @ VEC:COUNT 0<> or if PDF:E-SYNTAX throw then ;
public
\ A Form XObject is an ordinary content stream; it uses the same
\ lexical/operator ownership as page contents.
: STREAM-OPERATORS ( ^PDF:index PDF:reference [ str ^operands -- ] -- )
   {: ix:^ ref:PDF:reference sink :} ARENA:NEW {: a:^ :}
   [: ix ref sink a STREAM-IN ;] [: a ARENA:RELEASE ;] finally ;

private
: SPACE? ( n -- bool ) {: c:n :} c 0= c 9 = or c 10 = or c 12 = or c 13 = or c 32 = or ;
: HEX ( n -- n )
   {: c:n :} c DIGIT? if c 48 - exit then
   c 32 or dup 97 < over 102 > or if PDF:E-SYNTAX throw then 97 - 10 + ;
: OCTAL? ( n -- bool ) dup 48 >= swap 55 <= and ;
: OCTAL ( str n n -- n n )
   {: raw:str start:n last:n :}
   0 start 0 begin {: value:n at:n count:n :}
      count 3 >= at last >= or if value at exit then
      raw at BYTE {: ch:n :} ch OCTAL? 0= if value at exit then
      value 8 * ch 48 - + at 1+ count 1+
   again ;
: APPEND ( n ^VEC:vector<u8> -- ) {: c:n out:^ :} c 255 and >U8 out VEC:PUSH c! ;
: ESCAPE ( str n n ^VEC:vector<u8> -- n )
   {: raw:str at:n last:n out:^ :}
   at last >= if PDF:E-SYNTAX throw then raw at BYTE {: ch:n :}
   ch OCTAL? if raw at last OCTAL {: value:n next:n :} value out APPEND next exit then
   ch 10 = if at 1+ exit then
   ch 13 = if at 1+ last < if raw at 1+ BYTE 10 = if at 2 + exit then then at 1+ exit then
   ch 110 = if 10 else ch 114 = if 13 else ch 116 = if 9 else
      ch 98 = if 8 else ch 102 = if 12 else ch then then then then then out APPEND
   at 1+ ;
: LITERAL+ ( str ^VEC:vector<u8> -- )
   {: raw:str out:^ :}
   raw STR:LEN 1- {: last:n :}
   1 begin dup last < while {: at:n :}
      raw at BYTE {: ch:n :}
      ch 92 = if raw at 1+ last out ESCAPE
      else ch 13 = if 10 out APPEND
         at 1+ last < if raw at 1+ BYTE 10 = if at 2 + else at 1+ then else at 1+ then
      else ch out APPEND at 1+ then then
   repeat drop ;
: HEX+ ( str ^VEC:vector<u8> -- )
   {: raw:str out:^ :}
   -1 raw STR:LEN 1- 1 ?do {: high:n :}
      raw i BYTE {: ch:n :}
      ch SPACE? if high else ch HEX {: value:n :}
         high 0< if value else high 16 * value + out APPEND -1 then
      then
   loop dup 0< if drop else 16 * out APPEND then ;
public
\ Decode the lexical spelling of a PDF string operand into glyph bytes.
\ This is not Unicode decoding; the selected font determines that mapping.
: STRING+ ( str PDF:token-kind ^VEC:vector<u8> -- )
   {: raw:str kind:PDF:token-kind out:^ :}
   kind MATCH PDF:token-kind
      literal OF raw out LITERAL+ ENDOF
      hex-string OF raw out HEX+ ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF word OF PDF:E-SYNTAX throw ENDOF
      name OF PDF:E-SYNTAX throw ENDOF array-open OF PDF:E-SYNTAX throw ENDOF
      array-close OF PDF:E-SYNTAX throw ENDOF dict-open OF PDF:E-SYNTAX throw ENDOF
      dict-close OF PDF:E-SYNTAX throw ENDOF
   ;MATCH ;
;package
