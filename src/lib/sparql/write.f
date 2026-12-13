\ write.f - a statement's text, written from its rel onto a vector's end,
\ and a rel's digest. The writer takes no plan and cannot reject.
\ A rel's digest is SipHash over the bytes the writer writes of it, each
\ child rel taken as that rel's own digest, one word, in place of its
\ bytes, so each byte is hashed once however deeply rels nest. Rels
\ of one text digest apart where their children split it differently, so
\ a digest only filters what REL= decides.
\ HEAD= reads two rels' texts at once, with a cursor each: a stack of
\ frames, one per rel the cursor is inside, the innermost last, each the
\ part of its rel reached and the bytes of it passed. It compares the
\ shorter of the two strings the cursors stand in, at most the bytes left
\ to compare, then moves both past it, so it reads each byte once.
\ RENAMED= reads the same cursors a byte, or a run of letters and digits,
\ at a time, pairing each name tK or vK outside quotes one-to-one with the
\ other text's. Two names apart pair only where both are named, written
\ right after `AS ` or `WITH ` as an alias, column or CTE is: a name the
\ texts read but do not name, such as the statement's CTE, is one in both.
\ A store text that writes a name of that form is renamed with the plan's,
\ and one that ends inside quotes inverts the quotes of the plan's text
\ after it, so a store where WRITES-NAME? holds of one shares no rest. The
\ pairs are a renaming record's, indexed by the names' keys, which the
\ caller bounds.
\ DROP-BRACKETS rewrites a text in place in one pass, reading at i and
\ writing at w, never past i. Quoted texts are copied whole. A stack holds,
\ per open bracket, where its `(` was written if the pair may drop, else -1,
\ which a `,` inside it sets; a `)` that ends a whole expression drops with
\ its `(` where that is set.
\ STORAGE CLASS. CALLER-OWNED: the vector written to, the arena a digest's
\ states are made in, and the cursors and renaming read and written.

require src/lib/allocator.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/siphash.f
require src/lib/sparql/statement.f

package SPARQL
private

\ Appends the rel's pieces, each its text then its child, and its open text;
\ children nest.
: WRITE-REL ( ^VEC:vector<u8> ^rel -- )
   {: v:^ r:^ :}
   r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} p PIECE-TEXT @ v VEC:APPEND
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF {: ch:^ :} v ch RECURSE ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop
   r OPEN? if r OPEN$ v VEC:APPEND then ;

\ The rel's digest, keyed by k0 k1, kept in its tail; a rel with no tail is
\ hashed at each call, as a digest cell on every leaf costs more than the few
\ leaves hashed twice. The arena holds at most one state per nesting level.
: DIGEST ( ^ARENA:arena n n ^rel -- n )
   {: work:^ k0:n k1:n r:^ :}
   r REL-TAIL @ MATCH nullable
      none OF k0 k1 r OPEN$ SIPHASH:BYTES exit ENDOF
      some OF ENDOF
   ;MATCH {: tl:^ :}
   tl TAIL-DIGEST @ 0<> if tl TAIL-DIGEST @ exit then
   work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR [type] SIPHASH:state ALLOC:NEW {: sip:^ :}
   sip k0 k1 SIPHASH:INIT
   r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} sip p PIECE-TEXT @ SIPHASH:ABSORB$
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF {: ch:^ :}
                  sip work k0 k1 ch RECURSE SIPHASH:ABSORB-WORD
               ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop
   r OPEN? if sip r OPEN$ SIPHASH:ABSORB$ then
   sip SIPHASH:FINISH {: h:n :} work mark ARENA:CUT
   h tl TAIL-DIGEST ! h ;

\ The bytes WRITE-REL writes of the rel, counted without writing or
\ allocating.
: SQL-LEN ( ^rel -- n )
   {: r:^ :}
   0 r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} p PIECE-TEXT @ STR:LEN +
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF RECURSE + ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop
   r OPEN$ STR:LEN + ;

\ The rel's copies and those of each child rel it holds, as SQL-LEN walks
\ them, counted without writing or allocating.
: COPIES ( ^rel -- n )
   {: r:^ :}
   r REL-COPIES@ r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :}
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF RECURSE + ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop ;

\ Marks read each CTE a write of the rel needs and links each late join's
\ text into its emptied slot: those it and its children need, then those
\ the CTEs' bodies and the joins' texts need.
: MARK-NEEDS ( ^rel -- )
   {: r:^ :}
   r REL-NEEDS@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: d:^ :}
            d NEED-CTE @ MATCH nullable
               none OF ENDOF
               some OF {: c:^ :}
                  \ Marked first: a recursive CTE's body names it.
                  c CTE-READ @ 0= if
                     true c CTE-READ ! c CTE-BODY @ RECURSE
                  then
               ENDOF
            ;MATCH
            d NEED-JOIN @ MATCH nullable
               none OF ENDOF
               some OF {: j:^ :}
                  j LATE-JOIN-SLOT @ EMPTY? if
                     j LINK-JOIN j LATE-JOIN-TEXT @ RECURSE
                  then
               ENDOF
            ;MATCH
            d NEED-NEXT @ true
         ENDOF
      ;MATCH
   while repeat drop
   r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :}
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF RECURSE ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop ;

\ The string's bytes from n on.
: STR-SKIP ( str n -- str )
   {: s:str k:n :} s STR:DATA k + s STR:LEN k - SPAN:MAKE SPAN:$ ;

\ The string's first n bytes.
: STR-TAKE ( str n -- str )
   {: s:str k:n :} s STR:DATA k SPAN:MAKE SPAN:$ ;

\ Where in its rel a cursor stands: its piece's text or child, the open
\ text.
ENUM part text child open ;ENUM

\ A rel a cursor is inside: the part it stands at, of the piece named, and
\ the bytes of that part passed.
STRUCTURE frame DERIVE addr
   FIELD rel ^rel
   FIELD piece ^piece
   FIELD part part
   FIELD off n
;STRUCTURE

\ HEAD='s and RENAMED='s two cursors, emptied at each call.
STRUCTURE cursors DERIVE addr
   FIELD a ^VEC:vector<frame>
   FIELD b ^VEC:vector<frame>
;STRUCTURE

: NEW-CURSORS ( ^ALLOC:allocator -- ^cursors )
   {: al:^ :}
   al [type] cursors ALLOC:NEW {: cs:^ :}
   al 0 [type] frame VEC:NEW cs CURSORS-A !
   al 0 [type] frame VEC:NEW cs CURSORS-B ! cs ;

: INNER ( ^VEC:vector<frame> -- ^frame )
   {: v:^ :} v v VEC:COUNT 1- VEC:AT ;

\ The frame stands at the piece's text, or past the last piece at the
\ open text, where it keeps no piece.
: AT-PIECE ( ^frame nullable<piece> -- )
   {: f:^ p :}
   p MATCH nullable
      none OF PART-OPEN f FRAME-PART ! ENDOF
      some OF f FRAME-PIECE ! PART-TEXT f FRAME-PART ! ENDOF
   ;MATCH ;

\ Moves the cursor into the rel, to its first byte.
: ENTER-REL ( ^VEC:vector<frame> ^rel -- )
   {: v:^ r:^ :}
   v VEC:PUSH {: f:^ :} r f FRAME-REL ! 0 f FRAME-OFF !
   f r REL-FIRST@ AT-PIECE ;

\ Moves the cursor past the part it stands at: from a child into its rel,
\ from the open text out of the rel.
: NEXT-PART ( ^VEC:vector<frame> -- )
   {: v:^ :}
   v INNER {: f:^ :} 0 f FRAME-OFF !
   f FRAME-REL @ {: r:^ :}
   f FRAME-PART @ MATCH part
      text OF PART-CHILD f FRAME-PART ! ENDOF
      child OF
         f FRAME-PIECE @ {: p:^ :} f r p NEXT-PIECE AT-PIECE
         p PIECE-REL @ MATCH nullable
            none OF ENDOF
            some OF v swap ENTER-REL ENDOF
         ;MATCH
      ENDOF
      open OF v v VEC:COUNT 1- VEC:RESIZE-N ENDOF
   ;MATCH ;

\ The part's string past the bytes passed; empty at a child.
: PART$ ( ^frame -- str )
   {: f:^ :}
   f FRAME-REL @ {: r:^ :}
   f FRAME-PART @ MATCH part
      text OF f FRAME-PIECE @ PIECE-TEXT @ ENDOF
      child OF s" " ENDOF
      open OF r OPEN? if r OPEN$ else s" " then ENDOF
   ;MATCH f FRAME-OFF @ STR-SKIP ;

\ The bytes from the cursor to the end of the string it stands in, the
\ cursor first moved past ended parts; empty past the text's end.
: LEFT$ ( ^VEC:vector<frame> -- str )
   {: v:^ :}
   begin v VEC:COUNT 0<> while
      v INNER PART$ {: s:str :}
      s STR:LEN 0<> if s exit then
      v NEXT-PART
   repeat s" " ;

: PASS ( ^VEC:vector<frame> n -- )
   {: v:^ k:n :} k v INNER FRAME-OFF +! ;

\ The bytes both cursors stand before in one string each, at most cap,
\ whether they are the same, and the cursors moved past them; 0 past
\ either's end, then the same only at cap 0.
: SAME-STRETCH ( ^VEC:vector<frame> ^VEC:vector<frame> n -- n bool )
   {: x:^ y:^ cap:n :}
   x LEFT$ y LEFT$ {: s:str t:str :}
   s STR:LEN t STR:LEN min cap min {: m:n :}
   m 0= if 0 cap 0= exit then
   x m PASS y m PASS
   m s m STR-TAKE t m STR-TAKE STR:= ;

\ cs's two cursors, moved to the first bytes of a and of b.
: ENTER-BOTH ( ^cursors ^rel ^rel
      -- ^VEC:vector<frame> ^VEC:vector<frame> )
   {: cs:^ a:^ b:^ :}
   cs CURSORS-A @ {: x:^ :} cs CURSORS-B @ {: y:^ :}
   x 0 VEC:RESIZE x a ENTER-REL
   y 0 VEC:RESIZE y b ENTER-REL x y ;

\ Whether the next n bytes at the two cursors are the same; both move.
: STRETCH= ( ^VEC:vector<frame> ^VEC:vector<frame> n -- bool )
   {: x:^ y:^ k:n :}
   k begin dup 0<> while
      {: left:n :} x y left SAME-STRETCH {: m:n same:bool :}
      same 0= if false exit then
      left m -
   repeat drop true ;

\ Whether b, n bytes long, writes the first n bytes of a.
: HEAD= ( ^cursors ^rel n ^rel -- bool )
   {: cs:^ a:^ k:n b:^ :}
   cs a b ENTER-BOTH k STRETCH= ;

\ Whether the rels write one text.
: REL= ( ^cursors ^rel ^rel -- bool )
   {: cs:^ a:^ b:^ :}
   a b = if true exit then
   a SQL-LEN {: k:n :}
   k b SQL-LEN <> if false exit then
   cs a k b HEAD= ;

\ The byte at the cursor, -1 past the text's end.
: CURSOR-BYTE ( ^VEC:vector<frame> -- n )
   LEFT$ {: s:str :} s STR:LEN 0= if -1 exit then s STR:DATA c@ ;

\ The byte at k of s, -1 outside it.
: BYTE-AT ( str n -- n )
   {: s:str k:n :}
   k 0< k s STR:LEN >= or if -1 exit then s STR:DATA k + c@ ;

\ Past the text quoted by q from the offset on, a doubled q inside it, and
\ where escapes is true a backslash's next byte too; length + 1 if unclosed.
: PAST-QUOTED ( str n n bool -- n )
   {: t:str at:n q:n escapes:bool :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   at begin dup len < while
      {: p:n :} d p + c@ {: b:n :}
      b q = if
         t p 1+ BYTE-AT q = if p 2 + else p 1+ exit then
      else b [char] \ = escapes and if p 2 + else p 1+ then then
   repeat drop len 1+ ;

\ Whether a `'` written at w of s opens `E'…'`: E before it ends no name.
: ESCAPES? ( str n -- bool )
   {: s:str w:n :}
   s w 1- BYTE-AT [char] E =
   s w 2 - BYTE-AT {: c:n :} c STR:ALNUM? c [char] _ = or 0= and ;

\ Moves k bytes of v from i to w, w not past i.
: MOVE-BYTES ( ^VEC:vector<u8> n n n -- )
   {: v:^ i:n w:n k:n :} v i VEC:AT v w VEC:AT k BYTE-COPY ;

\ Past the quoted text at i of v, written to w.
: COPY-QUOTED ( ^VEC:vector<u8> n n -- n n )
   {: v:^ i:n w:n :}
   v VEC:BYTES {: s:str :}  s i BYTE-AT {: q:n :}
   q [char] ' = s w ESCAPES? and {: esc:bool :}
   s i 1+ q esc PAST-QUOTED s STR:LEN min {: e:n :}
   v i w e i - MOVE-BYTES e w e + i - ;

\ The last open bracket's entry, taken off; -1 for none.
: POP-OPEN ( ^VEC:vector<n> -- n )
   {: opens:^ :}
   opens VEC:COUNT {: k:n :} k 0= if -1 exit then
   opens k 1- VEC:AT @  opens k 1- VEC:RESIZE-N ;

\ Whether the byte, -1 for the text's edge, may stand before a whole
\ expression's `(`; after its `)`.
: STARTS-GROUP? ( n -- bool )
   {: c:n :} c 0< c [char] ( = or c [char] , = or c [char] [ = or ;
: ENDS-GROUP? ( n -- bool )
   {: c:n :} c 0< c [char] ) = or c [char] , = or c [char] ] = or ;

\ Pushes for the `(` at i of v, written to w, w where it opens a whole
\ expression and no SELECT, else -1, which never drops.
: OPEN-GROUP ( ^VEC:vector<u8> ^VEC:vector<n> n n -- )
   {: v:^ opens:^ i:n w:n :}
   v VEC:BYTES {: s:str :}
   s w 1- BYTE-AT STARTS-GROUP?
   s i 1+ STR-SKIP s" SELECT" STR:STARTS-WITH? 0= and
   if w else -1 then opens VEC:PUSH ! ;

\ Notes on opens the bracket or comma c at i of v, written to w: a `,`
\ keeps the bracket it stands in.
: NOTE-BYTE ( ^VEC:vector<u8> ^VEC:vector<n> n n n -- )
   {: v:^ opens:^ i:n w:n c:n :}
   c [char] ( = if v opens i w OPEN-GROUP exit then
   c [char] [ = if -1 opens VEC:PUSH ! exit then
   c [char] ] = if opens POP-OPEN drop exit then
   c [char] , = opens VEC:COUNT 0<> and if
      -1 opens dup VEC:COUNT 1- VEC:AT !
   then ;

\ Past the `)` at i of v, written to w: dropped, with its `(`, where that
\ opens a whole expression and the `)` ends one.
: CLOSE-GROUP ( ^VEC:vector<u8> ^VEC:vector<n> n n -- n n )
   {: v:^ opens:^ i:n w:n :}
   opens POP-OPEN {: p:n :}
   p 0< p 1+ w = or v VEC:BYTES i 1+ BYTE-AT ENDS-GROUP? 0= or if
      v i w 1 MOVE-BYTES i 1+ w 1+ exit
   then v p 1+ p w p - 1- MOVE-BYTES i 1+ w 1- ;

\ Past the byte or quoted text at i of v, written to w.
: DROP-STEP ( ^VEC:vector<u8> ^VEC:vector<n> n n -- n n )
   {: v:^ opens:^ i:n w:n :}
   v VEC:BYTES i BYTE-AT {: c:n :}
   c [char] ' = c [char] " = or if v i w COPY-QUOTED exit then
   c [char] ) = if v opens i w CLOSE-GROUP exit then
   v opens i w c NOTE-BYTE  v i w 1 MOVE-BYTES i 1+ w 1+ ;

\ Removes each bracket pair that is the whole text, an argument or an element,
\ but one opening SELECT: PostgreSQL's parser keeps no trace of them.
: DROP-BRACKETS ( ^VEC:vector<u8> ^ALLOC:allocator -- )
   {: v:^ al:^ :}
   al 0 [type] n VEC:NEW {: opens:^ :}
   0 0 begin over v VEC:COUNT < while v opens 2swap DROP-STEP repeat
   nip v swap VEC:RESIZE-N ;

\ The length of the run of letters and digits the string starts with.
: ALNUM-LEN ( str -- n )
   {: s:str :}
   0 begin
      dup s STR:LEN < if dup s STR:DATA + c@ STR:ALNUM? else false then
   while 1+ repeat ;

\ The run of letters and digits at the cursor, within the string it stands
\ in; the cursor moves past it.
: RUN$ ( ^VEC:vector<frame> -- str )
   {: v:^ :}
   v LEFT$ {: s:str :} s ALNUM-LEN {: k:n :} v k PASS s k STR-TAKE ;

\ K of a name cK, c the byte given; -1 of any other text and of over 18
\ digits, which may wrap.
: LETTER-NUMBER ( str n -- n )
   {: s:str c:n :}
   s STR:LEN 2 < s STR:LEN 19 > or if -1 exit then
   s STR:DATA c@ c <> if -1 exit then
   0 s STR:LEN 1 ?do
      s STR:DATA i + c@ [char] 0 - dup 10 u< 0= if
         2drop -1 unloop exit
      then swap 10 * +
   loop ;

\ A name's key: 2K of tK, 2K+1 of vK, K without a leading zero; -1 of any
\ other text.
: KEY-OF ( str -- n )
   {: s:str :}
   s [char] t LETTER-NUMBER {: j:n :} s [char] v LETTER-NUMBER {: k:n :}
   j 0< k 0< and if -1 exit then
   s STR:LEN 2 > s STR:DATA 1+ c@ [char] 0 = and if -1 exit then
   j 0< if k 2 * 1+ else j 2 * then ;

\ Key k's entry in v, 0 past its end.
: ENTRY ( ^VEC:vector<n> n -- n )
   {: v:^ k:n :} k v VEC:COUNT < if v k VEC:AT @ else 0 then ;

\ Sets key k's entry in v, grown with zeros to hold it.
: ENTRY! ( n ^VEC:vector<n> n -- )
   {: e:n v:^ k:n :}
   begin v VEC:COUNT k > 0= while 0 v VEC:PUSH ! repeat
   e v k VEC:AT ! ;

\ RENAMED='s pairs, emptied at each call. Indexed by key, to-b holds
\ 2(K+1), plus 1 where both were named, of the b key K an a key pairs
\ with, to-a the a key plus one a b key pairs with, each 0 where none;
\ pairs lists the a keys paired. A key of cap or more is no name.
STRUCTURE renaming DERIVE addr
   FIELD to-b ^VEC:vector<n>
   FIELD to-a ^VEC:vector<n>
   FIELD pairs ^VEC:vector<n>
   FIELD cap n
;STRUCTURE

: NEW-RENAMING ( ^ALLOC:allocator -- ^renaming )
   {: al:^ :}
   al [type] renaming ALLOC:NEW {: rn:^ :}
   al 0 [type] n VEC:NEW rn RENAMING-TO-B !
   al 0 [type] n VEC:NEW rn RENAMING-TO-A !
   al 0 [type] n VEC:NEW rn RENAMING-PAIRS ! rn ;

\ The b key a's key x pairs with.
: B-KEY ( ^renaming n -- n )
   {: rn:^ x:n :} rn RENAMING-TO-B @ x ENTRY 1 rshift 1- ;

\ Whether a's x and b's y pair with nothing but each other; where neither
\ pairs they then do. named marks the pair.
: MAPS? ( ^renaming n n bool -- bool )
   {: rn:^ x:n y:n named:bool :}
   rn RENAMING-TO-B @ {: to-b:^ :} to-b x ENTRY {: e:n :}
   e 1 rshift y 1+ = if named if e 1 or to-b x ENTRY! then true exit then
   e 0<> rn RENAMING-TO-A @ y ENTRY 0<> or if false exit then
   y 1+ 2 * named if 1 else 0 then + to-b x ENTRY!
   x 1+ rn RENAMING-TO-A @ y ENTRY!  x rn RENAMING-PAIRS @ VEC:PUSH ! true ;

\ The key that key k pairs with, k a's at place s 0 or b's at 1; k where it
\ pairs with none.
: PAIRED ( ^renaming n n -- n )
   {: rn:^ s:n k:n :}
   s 0= if rn RENAMING-TO-B @ k ENTRY 1 rshift
   else rn RENAMING-TO-A @ k ENTRY then
   {: e:n :} e 0= if k else e 1- then ;

\ Whether each pair of two keys apart is named.
: PAIRS-NAMED? ( ^renaming -- bool )
   {: rn:^ :}
   rn RENAMING-PAIRS @ {: ps:^ :}
   ps VEC:COUNT 0 ?do
      ps i VEC:AT @ {: x:n :}
      rn x B-KEY x <> rn RENAMING-TO-B @ x ENTRY 1 and 0= and
      if false unloop exit then
   loop true ;

: UNPAIR ( ^renaming -- )
   {: rn:^ :}
   rn RENAMING-PAIRS @ {: ps:^ :}
   ps VEC:COUNT 0 ?do
      ps i VEC:AT @ {: x:n :}
      0 rn RENAMING-TO-A @ rn x B-KEY ENTRY!  0 rn RENAMING-TO-B @ x ENTRY!
   loop ps 0 VEC:RESIZE ;

\ Where RENAMED= stands: outside quotes, inside them, after the word AS or
\ WITH, or after it and a space, where a name is defined.
ENUM stance DERIVE eq plain quoted keyword named ;ENUM

\ The stance past byte p, read outside a run.
: STANCE-PAST ( stance n -- stance )
   {: st p:n :}
   st STANCE-QUOTED STANCE-EQ p [char] ' = xor
   if STANCE-QUOTED exit then
   p 32 = st STANCE-KEYWORD STANCE-EQ and
   if STANCE-NAMED else STANCE-PLAIN then ;

\ Whether runs s and t are one: of one text, else names of one letter
\ MAPS? pairs.
: NAMES= ( ^renaming str str bool -- bool )
   {: rn:^ s:str t:str named:bool :}
   s KEY-OF {: j:n :} t KEY-OF {: k:n :}
   j 0< k 0< or j k xor 1 and 0<> or j k max rn RENAMING-CAP @ < 0= or
   if s t STR:= exit then
   rn j k named MAPS? ;

\ Whether the cursors stand before one byte, or one run NAMES= holds of
\ outside quotes, and moves them past it; answers the stance after it. A
\ run a part's end splits is never one, its whole unread.
: NEXT= ( ^cursors ^renaming stance -- stance bool )
   {: cs:^ rn:^ st :}
   cs CURSORS-A @ {: x:^ :} cs CURSORS-B @ {: y:^ :}
   x CURSOR-BYTE {: p:n :} y CURSOR-BYTE {: q:n :}
   st STANCE-QUOTED STANCE-EQ 0= p STR:ALNUM? and if
      x RUN$ {: s:str :} y RUN$ {: t:str :}
      x CURSOR-BYTE STR:ALNUM? y CURSOR-BYTE STR:ALNUM? or
      if STANCE-PLAIN false exit then
      rn s t st STANCE-NAMED STANCE-EQ NAMES= {: same:bool :}
      s s" AS" STR:= s s" WITH" STR:= or
      if STANCE-KEYWORD else STANCE-PLAIN then same exit
   then
   x 1 PASS y 1 PASS st p STANCE-PAST p q = ;

\ Whether the rels write one text but for the renaming the header states,
\ names of keys under cap; the renaming, emptied first, holds it.
: RENAMED= ( ^cursors ^renaming n ^rel ^rel -- bool )
   {: cs:^ rn:^ cap:n a:^ b:^ :}
   rn UNPAIR  cap rn RENAMING-CAP !
   cs CURSORS-A @ {: x:^ :} cs CURSORS-B @ {: y:^ :}
   x 0 VEC:RESIZE x a ENTER-REL
   y 0 VEC:RESIZE y b ENTER-REL
   STANCE-PLAIN begin
      x CURSOR-BYTE 0< y CURSOR-BYTE 0< or 0=
   while
      cs rn rot NEXT= 0= if drop false exit then
   repeat drop
   x CURSOR-BYTE y CURSOR-BYTE <> if false exit then
   rn PAIRS-NAMED? ;

\ FNV-1a's 64-bit offset basis and prime.
-3750763034362895579 constant FNV-BASIS
1099511628211 constant FNV-PRIME

\ h with the string's bytes taken in, by FNV-1a.
: FNV ( n str -- n )
   {: h:n s:str :}
   h s STR:LEN 0 ?do s STR:DATA i + c@ xor FNV-PRIME * loop ;

\ h with the string taken in, and whether it then stands inside quotes,
\ given whether it starts there: a name tK or vK outside quotes counts as
\ its letter alone.
: NAMELESS ( n bool str -- n bool )
   {: s:str :}
   0 begin dup s STR:LEN < while
      {: h:n q:bool i:n :}
      s STR:DATA i + c@ {: c:n :}
      q 0= c STR:ALNUM? and if
         s i STR-SKIP {: rest:str :} rest ALNUM-LEN {: k:n :}
         rest k STR-TAKE {: run:str :}
         h run KEY-OF 0< if run else run 1 STR-TAKE then FNV q i k +
      else h c xor FNV-PRIME * q c [char] ' = xor i 1+ then
   repeat drop ;

\ Whether the string, read from outside quotes, writes a name tK or vK
\ outside them or ends inside them.
: WRITES-NAME? ( str -- bool )
   {: s:str :}
   false 0 begin dup s STR:LEN < while
      {: q:bool i:n :}
      s STR:DATA i + c@ {: c:n :}
      q 0= c STR:ALNUM? and if
         s i STR-SKIP {: rest:str :} rest ALNUM-LEN {: k:n :}
         rest k STR-TAKE KEY-OF 0< 0= if true exit then
         q i k +
      else q c [char] ' = xor i 1+ then
   repeat drop ;

\ A digest of the rel's text as NAMELESS takes it in, so rels RENAMED=
\ holds of digest alike.
: NAMELESS-DIGEST ( ^cursors ^rel -- n )
   {: cs:^ r:^ :}
   cs CURSORS-A @ {: x:^ :} x 0 VEC:RESIZE x r ENTER-REL
   FNV-BASIS false begin x LEFT$ {: s:str :} s STR:LEN 0<> while
      s NAMELESS x s STR:LEN PASS
   repeat drop ;

;package
