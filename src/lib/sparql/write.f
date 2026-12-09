\ write.f - a statement's text, written from its rel into a sink, and a
\ rel's digest. A sink counts the bytes it is given and appends them to its
\ vector, if it has one, so one writing sizes the text and the next writes
\ it. The writer takes no plan and cannot reject.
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
\ STORAGE CLASS. CALLER-OWNED: the sink, its vector, the arena a digest's
\ states are made in and HEAD='s cursors are the caller's.

require src/lib/allocator.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/siphash.f
require src/lib/sparql/statement.f

package SPARQL
private

STRUCTURE sink DERIVE addr
   FIELD count n
   FIELD out nullable<VEC:vector<u8>>
;STRUCTURE

: NEW-SINK ( ^ALLOC:allocator nullable<VEC:vector<u8>> -- ^sink )
   {: al:^ out :}
   al [type] sink ALLOC:NEW {: k:^ :}
   0 k SINK-COUNT ! out k SINK-OUT ! k ;

: SINK+ ( ^sink str -- )
   {: k:^ s:str :}
   s STR:LEN k SINK-COUNT +!
   k SINK-OUT @ MATCH nullable
      none OF ENDOF
      some OF s swap VEC:APPEND ENDOF
   ;MATCH ;

\ The rel's pieces, each its text then its child, and its open text;
\ children nest.
: WRITE-REL ( ^sink ^rel -- )
   {: k:^ r:^ :}
   r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} k p PIECE-TEXT @ SINK+
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF {: ch:^ :} k ch RECURSE ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop
   r OPEN? if k r OPEN$ SINK+ then ;

\ The rel's digest, keyed by k0 k1, kept in its tail; a rel with no tail is
\ hashed at each call. The arena holds at most one state per nesting level.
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

\ HEAD='s two cursors, emptied at each call.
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
      open OF v v VEC:COUNT 1- VEC:RESIZE ENDOF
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

\ Whether b, n bytes long, writes the first n bytes of a.
: HEAD= ( ^cursors ^rel n ^rel -- bool )
   {: cs:^ a:^ k:n b:^ :}
   cs CURSORS-A @ {: x:^ :} cs CURSORS-B @ {: y:^ :}
   x 0 VEC:RESIZE x a ENTER-REL
   y 0 VEC:RESIZE y b ENTER-REL
   k begin dup 0<> while
      {: left:n :} x y left SAME-STRETCH {: m:n same:bool :}
      same 0= if false exit then
      left m -
   repeat drop true ;

\ Whether the rels write one text.
: REL= ( ^cursors ^rel ^rel -- bool )
   {: cs:^ a:^ b:^ :}
   a b = if true exit then
   a SQL-LEN {: k:n :}
   k b SQL-LEN <> if false exit then
   cs a k b HEAD= ;

;package
