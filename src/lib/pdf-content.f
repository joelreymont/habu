\ A content operator owns only its operands. Token lifetimes may end
\ before an operator arrives; the reused byte vector and offset records
\ keep them without retaining page text or allocating per operand.
require src/lib/pdf.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/span.f
require src/lib/spool.f
require src/lib/le.f
require src/lib/ieee754.f

package PDF-CONTENT
private
\ Negative offset marks a cached fixed-arity real; LEN then holds IEEE64 bits.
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
   row OPERAND-SLOT-OFF @ 0< if s" " else o OPERANDS-BUF @ VEC:BYTES row OPERAND-SLOT-OFF @ row OPERAND-SLOT-LEN @ STR:SLICE then
   row OPERAND-SLOT-KIND @ ;
: NUMBER ( ^operands n -- r )
   {: o:^ at:n :} at 0< at o OPERANDS# >= or if PDF:E-SYNTAX throw then
   o OPERANDS-ITEMS @ at VEC:AT {: row:^ :}
   row OPERAND-SLOT-OFF @ 0< if row OPERAND-SLOT-LEN @ IEEE754:BITS>F64 exit then
   o at OPERAND {: raw:str kind:PDF:token-kind :}
   kind MATCH PDF:token-kind word OF raw PDF:REAL ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF name OF PDF:E-SYNTAX throw ENDOF literal OF PDF:E-SYNTAX throw ENDOF
      hex-string OF PDF:E-SYNTAX throw ENDOF array-open OF PDF:E-SYNTAX throw ENDOF array-close OF PDF:E-SYNTAX throw ENDOF
      dict-open OF PDF:E-SYNTAX throw ENDOF dict-close OF PDF:E-SYNTAX throw ENDOF ;MATCH ;
private
: NUMBER-HOLD ( r ^operands -- )
   {: value:r o:^ :} o OPERANDS-ITEMS @ VEC:PUSH {: row:^ :}
   -1 row OPERAND-SLOT-OFF ! value IEEE754:F64>BITS row OPERAND-SLOT-LEN ! PDF-TOKEN--KIND:WORD row OPERAND-SLOT-KIND ! ;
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
private
10 constant RECORD-SIZE
: KIND-ID ( PDF:token-kind -- n )
   MATCH PDF:token-kind
      eof OF 0 ENDOF word OF 1 ENDOF name OF 2 ENDOF literal OF 3 ENDOF
      hex-string OF 4 ENDOF array-open OF 5 ENDOF array-close OF 6 ENDOF
      dict-open OF 7 ENDOF dict-close OF 8 ENDOF
   ;MATCH ;
: KIND-OF ( n -- PDF:token-kind )
   case
      1 of PDF-TOKEN--KIND:WORD endof 2 of PDF-TOKEN--KIND:NAME endof
      3 of PDF-TOKEN--KIND:LITERAL endof 4 of PDF-TOKEN--KIND:HEX-STRING endof
      5 of PDF-TOKEN--KIND:ARRAY-OPEN endof 6 of PDF-TOKEN--KIND:ARRAY-CLOSE endof
      7 of PDF-TOKEN--KIND:DICT-OPEN endof 8 of PDF-TOKEN--KIND:DICT-CLOSE endof
      PDF:E-SYNTAX throw
   endcase ;
public
private
STRUCTURE replay OPAQUE DERIVE addr
   FIELD header ^VEC:vector<u8>
   FIELD remain n
   FIELD kind PDF:token-kind
   FIELD final bool
;STRUCTURE
: REPLAY-NEW ( ^ARENA:arena -- ^replay )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] replay ALLOC:NEW {: r:^ :}
   al VEC:NEW-BYTES r REPLAY-HEADER ! -1 r REPLAY-REMAIN ! r ;
public
STRUCTURE stream OPAQUE DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD spool ^SPOOL:stream
   FIELD count n
   FIELD open ^VEC:vector<n>
   FIELD header ^VEC:vector<u8>
   FIELD replay ^replay
   FIELD word ^VEC:vector<u8>
   FIELD word-file ^SPOOL:stream
   FIELD mode n
   FIELD digit bool
   FIELD dot bool
;STRUCTURE
private
: STREAM-NEW ( ^ARENA:arena -- ^stream )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] stream ALLOC:NEW {: s:^ :}
   a s STREAM-OWNER ! a SPOOL:OPEN s STREAM-SPOOL ! 0 s STREAM-COUNT !
   al 0 [type] n VEC:NEW s STREAM-OPEN !
   al VEC:NEW-BYTES {: h:^ :} h RECORD-SIZE VEC:RESIZE-N h s STREAM-HEADER ! a REPLAY-NEW s STREAM-REPLAY !
   al VEC:NEW-BYTES s STREAM-WORD ! NULL-PTR s STREAM-WORD-FILE ! 0 s STREAM-MODE ! s ;
: RECORD ( str PDF:token-kind bool ^stream -- )
   {: part:str kind:PDF:token-kind final:bool s:^ :}
   s STREAM-HEADER @ VEC:BYTES {: header:str :}
   header STR:DATA {: p:^ :}
   part STR:LEN p LE:U64! kind KIND-ID >U8 p 8 + c!
   final if 1 else 0 then >U8 p 9 + c!
   s STREAM-SPOOL @ {: spool:^ :}
   header spool SPOOL:APPEND part spool SPOOL:APPEND
   final if 1 s STREAM-COUNT +! then ;
: STREAM-CLOSE ( ^stream n -- )
   {: s:^ kind:n :} s STREAM-OPEN @ {: opens:^ :}
   opens VEC:COUNT dup 0= if PDF:E-SYNTAX throw then 1- {: at:n :}
   opens at VEC:AT @ kind <> if PDF:E-SYNTAX throw then opens at VEC:RESIZE-N ;
: STREAM-OP ( str ^stream [ str ^stream -- ] -- )
   {: op:str s:^ sink :}
   s STREAM-OPEN @ VEC:COUNT 0<> if PDF:E-SYNTAX throw then
   op s" BI" STR:= if PDF:E-STREAM-FORM throw then
   op s sink execute s STREAM-SPOOL @ SPOOL:RESET 0 s STREAM-COUNT ! ;
: NUMBER-START? ( n -- bool )
   dup DIGIT? over 43 = or over 45 = or swap 46 = or ;
: NUMBER-PART ( str n bool ^stream -- )
   {: part:str start:n final:bool s:^ :}
   s STREAM-DIGIT @ s STREAM-DOT @ part STR:LEN start ?do {: digit:bool dot:bool :}
      part i BYTE {: ch:n :} ch DIGIT? if true dot
      else ch 46 = dot 0= and if digit true else PDF:E-SYNTAX throw then then
   loop {: digit:bool dot:bool :}
   final digit 0= and if PDF:E-SYNTAX throw then
   digit s STREAM-DIGIT ! dot s STREAM-DOT !
   part PDF-TOKEN--KIND:WORD final s RECORD ;
: LONG-WORD ( ^stream [ str ^stream -- ] -- )
   {: s:^ sink :} ARENA:NEW {: a:^ :}
   [: s STREAM-WORD-FILE @ a SPOOL:TAKE s sink STREAM-OP ;] [: a ARENA:RELEASE ;] finally ;
: WORD-FILE ( ^stream -- ^SPOOL:stream )
   {: s:^ :} s STREAM-WORD-FILE @ dup NULL-PTR = if drop s STREAM-OWNER @ SPOOL:OPEN dup s STREAM-WORD-FILE ! then ;
: WORD-PART ( str bool ^stream [ str ^stream -- ] -- )
   {: part:str final:bool s:^ sink :} s STREAM-MODE @ {: mode:n :}
   mode 0= final and if part VALUE-WORD? if part PDF-TOKEN--KIND:WORD true s RECORD
      else part s sink STREAM-OP then exit then
   mode 0= if part STR:LEN 0= if PDF:E-SYNTAX throw then
      part 0 BYTE {: first:n :} first NUMBER-START? if
         false s STREAM-DIGIT ! false s STREAM-DOT ! 1 s STREAM-MODE !
         part first 43 = first 45 = or if 1 else 0 then false s NUMBER-PART exit then
      2 s STREAM-MODE ! s STREAM-WORD @ 0 VEC:RESIZE-N
   then
   s STREAM-MODE @ 1 = if part 0 final s NUMBER-PART
   else s STREAM-MODE @ 3 = if part s WORD-FILE SPOOL:APPEND final if s sink LONG-WORD then
   else s STREAM-WORD @ {: b:^ :}
      part STR:LEN b VEC:COUNT + 5 > if
         b VEC:BYTES s WORD-FILE SPOOL:APPEND b 0 VEC:RESIZE-N part s WORD-FILE SPOOL:APPEND
         3 s STREAM-MODE ! final if s sink LONG-WORD then
      else part b VEC:APPEND final if b VEC:BYTES dup VALUE-WORD? if PDF-TOKEN--KIND:WORD true s RECORD
         else s sink STREAM-OP then b 0 VEC:RESIZE-N then then
   then then final if 0 s STREAM-MODE ! then ;
: STREAM-TOKEN ( str PDF:token-kind bool ^stream [ str ^stream -- ] -- )
   {: part:str kind:PDF:token-kind final:bool s:^ sink :}
   kind MATCH PDF:token-kind
      word OF part final s sink WORD-PART ENDOF
      name OF part kind final s RECORD ENDOF
      literal OF part kind final s RECORD ENDOF
      hex-string OF part kind final s RECORD ENDOF
      array-open OF 1 s STREAM-OPEN @ VEC:PUSH ! part kind final s RECORD ENDOF
      array-close OF s 1 STREAM-CLOSE part kind final s RECORD ENDOF
      dict-open OF 2 s STREAM-OPEN @ VEC:PUSH ! part kind final s RECORD ENDOF
      dict-close OF s 2 STREAM-CLOSE part kind final s RECORD ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF
   ;MATCH ;
: REPLAY-HEAD ( str ^replay [ str PDF:token-kind bool -- ] -- )
   {: header:str r:^ sink :} header STR:DATA {: p:^ :}
   p LE:U64@ dup 0< if PDF:E-SYNTAX throw then r REPLAY-REMAIN !
   p 8 + c@ KIND-OF r REPLAY-KIND ! p 9 + c@ 0<> r REPLAY-FINAL !
   r REPLAY-REMAIN @ 0= if
      s" " r REPLAY-KIND @ r REPLAY-FINAL @ sink execute -1 r REPLAY-REMAIN !
   then ;
: REPLAY-PIECE ( str ^replay [ str PDF:token-kind bool -- ] -- )
   {: data:str r:^ sink :}
   r REPLAY-HEADER @ {: h:^ :}
   0 begin dup data STR:LEN < while {: at:n :}
      r REPLAY-REMAIN @ 0< if
         h VEC:COUNT 0= data STR:LEN at - RECORD-SIZE >= and if
            data at RECORD-SIZE STR:SLICE r sink REPLAY-HEAD at RECORD-SIZE +
         else
            RECORD-SIZE h VEC:COUNT - data STR:LEN at - min {: n:n :}
            data at n STR:SLICE h VEC:APPEND
            h VEC:COUNT RECORD-SIZE = if h VEC:BYTES r sink REPLAY-HEAD h 0 VEC:RESIZE-N then
            at n +
         then
      else
         r REPLAY-REMAIN @ data STR:LEN at - min {: n:n :}
         n negate r REPLAY-REMAIN +!
         data at n STR:SLICE r REPLAY-KIND @ r REPLAY-REMAIN @ 0= r REPLAY-FINAL @ and sink execute
         r REPLAY-REMAIN @ 0= if -1 r REPLAY-REMAIN ! then
         at n +
      then
   repeat drop ;
: REPLAY-IN ( ^stream [ str PDF:token-kind bool -- ] -- )
   {: s:^ sink :} s STREAM-REPLAY @ {: r:^ :}
   r REPLAY-HEADER @ 0 VEC:RESIZE-N -1 r REPLAY-REMAIN !
   s STREAM-SPOOL @ [: r sink REPLAY-PIECE ;] SPOOL:EACH
   r REPLAY-REMAIN @ -1 <> r REPLAY-HEADER @ VEC:COUNT 0<> or if PDF:E-SYNTAX throw then ;
public
\ The token count is independent of fragment boundaries, as for OPERANDS#.
: STREAM# ( ^stream -- n ) STREAM-COUNT @ ;
\ Replay raw lexical spellings in order with the last-fragment flag. A
\ token may cross both decoder and spool chunks. The source is valid only
\ during the operator callback; an ordinary short operator stays in memory.
: STREAM-EACH ( ^stream [ str PDF:token-kind bool -- ] -- )
   {: s:^ sink :}
   s sink REPLAY-IN ;
private
: STREAM-DONE ( ^stream -- )
   {: s:^ :}
   s STREAM-COUNT @ 0<> s STREAM-OPEN @ VEC:COUNT 0<> or s STREAM-MODE @ 0<> or if PDF:E-SYNTAX throw then ;
: STREAM-PAGE ( ^PDF:index ^PDF:page [ str ^stream -- ] ^ARENA:arena -- )
   {: ix:^ p:^ sink a:^ :} a STREAM-NEW {: s:^ :}
   ix p [: s sink STREAM-TOKEN ;] PDF:CONTENT-TOKEN-PARTS s STREAM-DONE ;
public
\ The postfix operator arrives only after all its operands have been
\ lexically validated. No operand or glyph is emitted before the callback.
: OPERATORS-STREAMED ( ^PDF:index ^PDF:page [ str ^stream -- ] -- )
   {: ix:^ p:^ sink :} ARENA:NEW {: a:^ :}
   [: ix p sink a STREAM-PAGE ;] [: a ARENA:RELEASE ;] finally ;
private
: STREAM-FORM ( ^PDF:index PDF:reference [ str ^stream -- ] ^ARENA:arena -- )
   {: ix:^ ref:PDF:reference sink a:^ :} a STREAM-NEW {: s:^ :} a PDF:LEXER {: l:^ :}
   ix ref [: l swap [: s sink STREAM-TOKEN ;] PDF:FEED-TOKEN-PARTS ;] PDF:STREAM-EACH drop
   l [: s sink STREAM-TOKEN ;] PDF:FINISH-FRAGMENTS s STREAM-DONE ;
public
: FORM-OPERATORS-STREAMED ( ^PDF:index PDF:reference [ str ^stream -- ] -- )
   {: ix:^ ref:PDF:reference sink :} ARENA:NEW {: a:^ :}
   [: ix ref sink a STREAM-FORM ;] [: a ARENA:RELEASE ;] finally ;
private
8192 constant DECODE-PIECE
ENUM decode-mode normal escaped octal cr escaped-cr ;ENUM
public
STRUCTURE decoder OPAQUE DERIVE addr
   FIELD chunk ^VEC:vector<u8>
   FIELD kind PDF:token-kind
   FIELD mode decode-mode
   FIELD first bool
   FIELD active bool
   FIELD value n
   FIELD digits n
;STRUCTURE
: DECODER ( ^ARENA:arena -- ^decoder )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] decoder ALLOC:NEW {: d:^ :}
   al VEC:NEW-BYTES d DECODER-CHUNK ! false d DECODER-ACTIVE ! d ;
: DECODE-START ( PDF:token-kind ^decoder -- )
   {: kind:PDF:token-kind d:^ :}
   kind MATCH PDF:token-kind
      literal OF ENDOF hex-string OF ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF word OF PDF:E-SYNTAX throw ENDOF
      name OF PDF:E-SYNTAX throw ENDOF array-open OF PDF:E-SYNTAX throw ENDOF
      array-close OF PDF:E-SYNTAX throw ENDOF dict-open OF PDF:E-SYNTAX throw ENDOF
      dict-close OF PDF:E-SYNTAX throw ENDOF
   ;MATCH
   kind d DECODER-KIND ! construct decode-mode normal d DECODER-MODE !
   true d DECODER-FIRST ! true d DECODER-ACTIVE ! -1 d DECODER-VALUE ! 0 d DECODER-DIGITS !
   d DECODER-CHUNK @ 0 VEC:RESIZE-N ;
private
: DECODE-FLUSH ( ^decoder bool [ str bool -- ] -- )
   {: d:^ final:bool sink :} d DECODER-CHUNK @ {: v:^ :}
   v VEC:COUNT 0<> if v VEC:BYTES final sink execute v 0 VEC:RESIZE-N then ;
: DECODE-BYTE ( n ^decoder [ str bool -- ] -- )
   {: byte:n d:^ sink :}
   d DECODER-CHUNK @ VEC:COUNT DECODE-PIECE = if d false sink DECODE-FLUSH then
   byte d DECODER-CHUNK @ APPEND ;
: ESCAPED-BYTE ( n -- n )
   {: c:n :} c 110 = if 10 else c 114 = if 13 else c 116 = if 9 else
      c 98 = if 8 else c 102 = if 12 else c then then then then then ;
: OCTAL-OUT ( ^decoder [ str bool -- ] -- )
   {: d:^ sink :} d DECODER-VALUE @ d sink DECODE-BYTE construct decode-mode normal d DECODER-MODE ! ;
: LITERAL-BYTE ( n ^decoder [ str bool -- ] -- )
   {: c:n d:^ sink :}
   begin
      d DECODER-MODE @ MATCH decode-mode
         normal OF
            c 92 = if construct decode-mode escaped d DECODER-MODE ! exit then
            c 13 = if 10 d sink DECODE-BYTE construct decode-mode cr d DECODER-MODE ! exit then
            c d sink DECODE-BYTE exit
         ENDOF
         escaped OF
            c OCTAL? if c 48 - d DECODER-VALUE ! 1 d DECODER-DIGITS !
               construct decode-mode octal d DECODER-MODE ! exit then
            c 13 = if construct decode-mode escaped-cr d DECODER-MODE ! exit then
            construct decode-mode normal d DECODER-MODE !
            c 10 <> if c ESCAPED-BYTE d sink DECODE-BYTE then exit
         ENDOF
         octal OF
            c OCTAL? if
               d DECODER-VALUE @ 8 * c 48 - + d DECODER-VALUE ! 1 d DECODER-DIGITS +!
               d DECODER-DIGITS @ 3 = if d sink OCTAL-OUT then exit
            then d sink OCTAL-OUT
         ENDOF
         cr OF construct decode-mode normal d DECODER-MODE ! c 10 = if exit then ENDOF
         escaped-cr OF construct decode-mode normal d DECODER-MODE ! c 10 = if exit then ENDOF
      ;MATCH
   again ;
: HEX-BYTE ( n ^decoder [ str bool -- ] -- )
   {: c:n d:^ sink :} c SPACE? if exit then c HEX {: low:n :}
   d DECODER-VALUE @ dup 0< if drop low d DECODER-VALUE ! exit then
   16 * low + d sink DECODE-BYTE -1 d DECODER-VALUE ! ;
: LITERAL-END ( ^decoder [ str bool -- ] -- )
   {: d:^ sink :}
   d DECODER-MODE @ MATCH decode-mode
      octal OF d sink OCTAL-OUT ENDOF escaped OF PDF:E-SYNTAX throw ENDOF
      normal OF ENDOF cr OF ENDOF escaped-cr OF ENDOF
   ;MATCH ;
: HEADER-BYTE ( ^decoder -- n )
   DECODER-KIND @ KIND-ID 3 = if 40 else 60 then ;
: END-BYTE ( ^decoder -- n )
   DECODER-KIND @ KIND-ID 3 = if 41 else 62 then ;
public
\ Decode borrowed fragments of one lexical literal/hex spelling. Octal
\ escapes, CRLF continuations and hex half bytes carry across boundaries.
\ All nonfinal output pieces contain 8192 bytes, so 1- and 2-byte font codes
\ cannot be split. The final short piece is the only possible odd length.
: DECODE-FEED-FINAL ( str bool ^decoder [ str bool -- ] -- )
   {: part:str final:bool d:^ sink :}
   d DECODER-ACTIVE @ 0= if PDF:E-SYNTAX throw then
   part STR:LEN 0= if PDF:E-SYNTAX throw then
   d DECODER-FIRST @ if
      part 0 BYTE d HEADER-BYTE <> if PDF:E-SYNTAX throw then
      false d DECODER-FIRST ! 1
   else 0 then {: start:n :}
   part STR:LEN final if
      1- dup part swap BYTE d END-BYTE <> if PDF:E-SYNTAX throw then
   then {: end:n :}
   end start < if PDF:E-SYNTAX throw then
   d DECODER-KIND @ KIND-ID 3 = if
      end start ?do part i BYTE d sink LITERAL-BYTE loop
      final if d sink LITERAL-END then
   else
      end start ?do part i BYTE d sink HEX-BYTE loop
      final if d DECODER-VALUE @ dup 0< if drop else 16 * d sink DECODE-BYTE then then
   then
   final if d true sink DECODE-FLUSH false d DECODER-ACTIVE ! then ;
: DECODE-FEED ( str bool ^decoder [ str -- ] -- )
   {: part:str final:bool d:^ sink :}
   part final d [: drop sink execute ;] DECODE-FEED-FINAL ;
public
: OPERANDS ( ^ARENA:arena -- ^operands ) NEW ;
private
: FIXED-PIECE ( str PDF:token-kind bool ^operands ^VEC:vector<u8> ^PDF:decimal -- )
   {: part:str kind:PDF:token-kind final:bool o:^ scratch:^ number:^ :}
   kind KIND-ID dup 1 = if drop part number PDF:DECIMAL-FEED
      final if number PDF:DECIMAL-REAL o NUMBER-HOLD number PDF:DECIMAL-RESET then exit then
   2 <> if PDF:E-SYNTAX throw then
   final scratch VEC:COUNT 0= and if part kind o HOLD exit then
   part scratch VEC:APPEND
   final if scratch VEC:BYTES kind o HOLD scratch 0 VEC:RESIZE-N then ;
public
\ Fixed-arity operands retain numeric values, not their spellings; NUMBER
\ reads the values directly. Names keep their spelling. Strings and arrays
\ use their streamed representation.
: FIXED-OPERANDS ( ^stream ^operands ^VEC:vector<u8> ^PDF:decimal -- )
   {: s:^ o:^ scratch:^ number:^ :}
   o OPERANDS-BUF @ 0 VEC:RESIZE-N o OPERANDS-ITEMS @ 0 VEC:RESIZE-N scratch 0 VEC:RESIZE-N
   number PDF:DECIMAL-RESET s [: o scratch number FIXED-PIECE ;] STREAM-EACH ;
;package
