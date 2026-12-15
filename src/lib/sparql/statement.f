\ statement.f - the statement's records: a rel is a statement and its
\ text, which is its pieces in order, then its open text; a piece is one
\ string of that text, held as given, not copied, then a child rel when it
\ has one, whose text it stands for; the open text is the bytes copied in
\ since the last piece, which the next piece takes as its string; a cte is
\ one WITH entry, its name and body, a rel that reads only the CTEs before
\ it in the list and, where recursive, itself; a ctes is a list of CTEs
\ in written order, which a rel holds as the text of its WITH, of those
\ read. A WITH is WITH RECURSIVE when one it writes is recursive. A rel's
\ copies are the hidden bytes behind the text copied
\ into it, open or since turned into pieces: those of the expressions
\ PostgreSQL copies in for the derived tables' columns that text reads, and
\ a `rows` call's literals' bytes less its parameters'. A rel's needs are
\ the CTEs its own text names and the late joins it reads, its children's
\ kept in theirs. A late join is a lookup's `LEFT JOIN ... ON ...` text and
\ its slot, a lasting child linked in a FROM at the join's place, which
\ holds the text while the statement is planned and is emptied, when no
\ need of the written statement reaches the join, before it is written.
\ A rel's texts hold its copied bytes: a rel's open text is a range of a
\ chunk, which grows in place while it ends at the chunk's used end and
\ fits, else goes on at the used end: copied there when no longer than a
\ text piece, else ended as one. Bytes once written never move or change,
\ so a leaf's text holds while its texts does. Nothing appends to a rel
\ once it is copied in or listed as a condition, nor to a child once a
\ write, digest, length or comparison of a rel holding it reaches it, but
\ a rows read's column list, a lasting child filled once the statement is
\ planned: its read's own alias after it decides an earlier digest or
\ comparison, and an earlier length counts it empty, an estimate; and a
\ late join's slot, emptied and refilled after the last of them; and a
\ scan slot, a lasting child REFILL gives other text, of the same columns,
\ once the statement is planned: a digest, length or comparison taken before
\ read the text it held; and a screen record's head and tail slots, lasting
\ children filled once the union's screen is decided, or never, wrapping the
\ same union: a digest, length or comparison taken before reads them empty
\ and decides the same rows.
\ Lasting texts last the whole compile; framed and scratch texts' rels
\ end before the rels of other texts they are appended to, which copy them in.
\ Records are made one by one and never move.
\ STORAGE CLASS. CALLER-OWNED: every record lives in the allocator its
\ caller passes.

require src/lib/allocator.f
require src/lib/vector.f

package SPARQL
private

\ How a CTE's body is written: AS, AS MATERIALIZED or AS NOT MATERIALIZED.
ENUM cte-as plain materialized inlined ;ENUM

\ How long a texts' rels last: the compile, while the innermost frame is
\ open, or less.
ENUM lifetime lasting framed scratch ;ENUM

MUTUAL piece cte late-join need rel tail pair-hold texts
STRUCTURE piece DERIVE addr
   FIELD text str
   FIELD rel nullable<rel>
   FIELD next nullable<piece>
;STRUCTURE
STRUCTURE cte DERIVE addr
   FIELD name str
   FIELD as cte-as
   FIELD recursive bool
   FIELD read bool  \ whether a WITH writes it
   FIELD body ^rel
   FIELD next nullable<cte>
;STRUCTURE
STRUCTURE late-join DERIVE addr
   FIELD slot ^rel
   FIELD text ^rel
   FIELD digest n  \ the digest its text is found by
;STRUCTURE
\ A need is of a CTE or a late join: one of the two is some.
STRUCTURE need DERIVE addr
   FIELD cte nullable<cte>
   FIELD join nullable<late-join>
   FIELD next nullable<need>
;STRUCTURE
\ A rel's open text lies in a chunk of its texts, none when empty; it has a
\ tail only for a piece, a need, a view or a mark.
STRUCTURE rel DERIVE addr
   FIELD open str
   FIELD texts ^texts
   FIELD tail nullable<tail>
   FIELD copies n
;STRUCTURE
\ A rel's pieces, its needs, newest first, its digest, which is 0
\ until taken, and its marks, those set on it or a rel appended to it: bits
\ 1 selects, 2 aggregate, 4 opens, 8 subplan.
STRUCTURE tail DERIVE addr
   FIELD first nullable<piece>
   FIELD last nullable<piece>
   FIELD needs nullable<need>
   FIELD digest n
   FIELD marks u8
;STRUCTURE
\ A pair holds rel rel's value to the list of FILTER conjunct `conjunct`, so
\ it states that conjunct.
STRUCTURE pair-hold DERIVE addr
   FIELD rel ^rel
   FIELD conjunct n
;STRUCTURE
\ A texts' chunk is size bytes from base, used of them written; its pair
\ holds end with its rels.
STRUCTURE texts DERIVE addr
   FIELD al ^ALLOC:allocator  \ the chunks and every record of the statement
   FIELD base nullable<u8>  \ none until the first chunk
   FIELD used n
   FIELD size n
   \ The rel whose open text ends at the used end.
   FIELD last nullable<rel>
   FIELD lifetime lifetime
   FIELD least n  \ the least bytes of its next chunk
   \ The pair holds of its rels, made by al, none until the first.
   FIELD holds nullable<VEC:vector<pair-hold>>
;STRUCTURE
;MUTUAL

STRUCTURE ctes DERIVE addr
   FIELD first nullable<cte>
   FIELD last nullable<cte>
   FIELD added n  \ the CTEs +LIST-CTE appended
;STRUCTURE

\ The bytes of a chunk, unless one text needs more; framed and scratch
\ texts' first chunks have fewer.
4096 constant CHUNK-BYTES

\ Lasting texts with no chunk yet.
: NEW-TEXTS ( ^ALLOC:allocator -- ^texts )
   {: al:^ :}
   al [type] texts ALLOC:NEW {: ts:^ :}
   al ts TEXTS-AL ! NULLABLE:NONE ts TEXTS-BASE ! 0 ts TEXTS-USED !
   0 ts TEXTS-SIZE ! NULLABLE:NONE ts TEXTS-LAST !
   LIFETIME-LASTING ts TEXTS-LIFETIME ! CHUNK-BYTES ts TEXTS-LEAST !
   NULLABLE:NONE ts TEXTS-HOLDS ! ts ;

\ Scratch texts with no chunk yet, whose first chunk is at least 256
\ bytes.
: NEW-TRANSIENT ( ^ALLOC:allocator -- ^texts )
   NEW-TEXTS {: ts:^ :} LIFETIME-SCRATCH ts TEXTS-LIFETIME !
   256 ts TEXTS-LEAST ! ts ;

\ Framed texts with no chunk yet, whose first chunk is at least 256
\ bytes.
: NEW-FRAMED ( ^ALLOC:allocator -- ^texts )
   NEW-TEXTS {: ts:^ :} LIFETIME-FRAMED ts TEXTS-LIFETIME !
   256 ts TEXTS-LEAST ! ts ;

\ A read CTE of the name, how its body is written, the recursive flag and
\ the body, in no list.
: NEW-CTE ( ^ALLOC:allocator str cte-as bool ^rel -- ^cte )
   {: al:^ name:str as:cte-as rec:bool body:^ :}
   al [type] cte ALLOC:NEW {: c:^ :}
   name c CTE-NAME ! as c CTE-AS ! rec c CTE-RECURSIVE ! true c CTE-READ !
   body c CTE-BODY ! NULLABLE:NONE c CTE-NEXT ! c ;

: NEW-CTES ( ^ALLOC:allocator -- ^ctes )
   {: al:^ :}
   al [type] ctes ALLOC:NEW {: list:^ :}
   NULLABLE:NONE list CTES-FIRST ! NULLABLE:NONE list CTES-LAST !
   0 list CTES-ADDED ! list ;

: LIST-CTE ( ^ctes ^cte -- )
   {: list:^ cte:^ :}
   cte NULLABLE:SOME {: c :}
   list CTES-LAST @ MATCH nullable
      none OF c list CTES-FIRST ! ENDOF
      some OF c swap CTE-NEXT ! ENDOF
   ;MATCH
   c list CTES-LAST ! ;

\ LIST-CTE, counted in the list's added.
: +LIST-CTE ( ^ctes ^cte -- ) over 1 swap CTES-ADDED +! LIST-CTE ;

\ Lists a NEW-CTE, not recursive, of the name, how its body is written and
\ the body last in the list; answers it.
: +CTE ( ^ALLOC:allocator ^ctes str cte-as ^rel -- ^cte )
   {: al:^ list:^ name:str as:cte-as body:^ :}
   al name as false body NEW-CTE {: c:^ :} list c +LIST-CTE c ;

\ +CTE, the CTE put first in the list: a CTE later entries read goes first.
: +CTE-FIRST ( ^ALLOC:allocator ^ctes str cte-as ^rel -- ^cte )
   {: al:^ list:^ name:str as:cte-as body:^ :}
   al name as false body NEW-CTE {: c:^ :}
   list CTES-FIRST @ {: first :}
   first c CTE-NEXT !  c NULLABLE:SOME list CTES-FIRST !
   first MATCH nullable
      none OF c NULLABLE:SOME list CTES-LAST ! ENDOF
      some OF drop ENDOF
   ;MATCH c ;

: UNREAD-CTES ( ^ctes -- )
   CTES-FIRST @ begin
      MATCH nullable
         none OF exit ENDOF
         some OF {: c:^ :} false c CTE-READ ! c CTE-NEXT @ ENDOF
      ;MATCH
   again ;

\ A rel of the texts with no text and no tail.
: NEW-REL ( ^texts -- ^rel )
   {: ts:^ :}
   ts TEXTS-AL @ [type] rel ALLOC:NEW {: r:^ :}
   s" " r REL-OPEN ! ts r REL-TEXTS !
   NULLABLE:NONE r REL-TAIL ! 0 r REL-COPIES ! r ;

\ The rel's tail, made with no piece, need or digest when it has none.
: TAIL ( ^rel -- ^tail )
   {: r:^ :}
   r REL-TAIL @ MATCH nullable
      none OF
         r REL-TEXTS @ TEXTS-AL @ [type] tail ALLOC:NEW
         dup NULLABLE:SOME r REL-TAIL !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: REL-FIRST@ ( ^rel -- nullable<piece> )
   REL-TAIL @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF TAIL-FIRST @ ENDOF
   ;MATCH ;

: REL-LAST@ ( ^rel -- nullable<piece> )
   REL-TAIL @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF TAIL-LAST @ ENDOF
   ;MATCH ;

: REL-COPIES@ ( ^rel -- n ) REL-COPIES @ ;

: REL-COPIES! ( n ^rel -- ) REL-COPIES ! ;

: +COPIES ( n ^rel -- ) REL-COPIES +! ;

: REL-NEEDS@ ( ^rel -- nullable<need> )
   REL-TAIL @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF TAIL-NEEDS @ ENDOF
   ;MATCH ;

\ A need of the CTE or the late join, first of the rel's.
: +REL-NEED ( ^rel nullable<cte> nullable<late-join> -- )
   {: r:^ c j :}
   r REL-TEXTS @ TEXTS-AL @ [type] need ALLOC:NEW {: d:^ :}
   r TAIL {: tl:^ :}
   c d NEED-CTE !  j d NEED-JOIN !  tl TAIL-NEEDS @ d NEED-NEXT !
   d NULLABLE:SOME tl TAIL-NEEDS ! ;

: +CTE-NEED ( ^rel ^cte -- ) NULLABLE:SOME NULLABLE:NONE +REL-NEED ;

: +JOIN-NEED ( ^rel ^late-join -- )
   {: r:^ j:^ :} r NULLABLE:NONE j NULLABLE:SOME +REL-NEED ;

: +NEEDS ( ^rel nullable<need> -- )
   {: r:^ first :}
   first begin
      MATCH nullable
         none OF exit ENDOF
         some OF {: d:^ :}
            r d NEED-CTE @ d NEED-JOIN @ +REL-NEED d NEED-NEXT @
         ENDOF
      ;MATCH
   again ;

: MARKS ( ^rel -- u8 )
   REL-TAIL @ MATCH nullable
      none OF 0 >U8 ENDOF
      some OF TAIL-MARKS c@ ENDOF
   ;MATCH ;

\ Whether the rel has a mark: as +REL's test it runs fewer instructions than
\ MARKS 0<>.
: MARKED? ( ^rel -- bool )
   REL-TAIL @ MATCH nullable
      none OF false ENDOF
      some OF TAIL-MARKS c@ 0<> ENDOF
   ;MATCH ;

: +MARKS ( ^rel u8 -- )
   {: r:^ m:u8 :} r TAIL TAIL-MARKS {: a:^ :} a c@ m or >U8 a c! ;

\ Marks the rel's text as holding a subquery a source read's test runs.
: +SELECTS ( ^rel -- ) 1 +MARKS ;

: SELECTS? ( ^rel -- bool ) MARKS 1 and 0<> ;

\ Marks the rel's text as reading an aggregate.
: +READS-AGGREGATE ( ^rel -- ) 2 +MARKS ;

: READS-AGGREGATE? ( ^rel -- bool ) MARKS 2 and 0<> ;

\ Marks the rel's text as holding an open scan slot.
: +OPENS ( ^rel -- ) 4 +MARKS ;

: OPENS? ( ^rel -- bool ) MARKS 4 and 0<> ;

\ Marks the rel's text as holding a test PostgreSQL keeps as a SubPlan.
: +SUBPLAN ( ^rel -- ) 8 +MARKS ;

: SUBPLAN? ( ^rel -- bool ) MARKS 8 and 0<> ;

: OPEN$ ( ^rel -- str ) REL-OPEN @ ;

: OPEN? ( ^rel -- bool ) OPEN$ STR:LEN 0<> ;

: LINK-PIECE ( ^rel str nullable<rel> -- )
   {: r:^ t:str c :}
   r REL-TEXTS @ TEXTS-AL @ [type] piece ALLOC:NEW {: p:^ :}
   t p PIECE-TEXT ! c p PIECE-REL ! NULLABLE:NONE p PIECE-NEXT !
   p NULLABLE:SOME {: it :} r TAIL {: tl:^ :}
   tl TAIL-LAST @ MATCH nullable
      none OF it tl TAIL-FIRST ! ENDOF
      some OF it swap PIECE-NEXT ! ENDOF
   ;MATCH
   it tl TAIL-LAST ! ;

\ Leaves the rel with no open text, so its next byte starts a new range.
: CLEAR-OPEN ( ^rel -- )
   {: r:^ :}
   r OPEN$ STR:DATA 0 SPAN:MAKE SPAN:$ r REL-OPEN !
   r REL-TEXTS @ {: ts:^ :}
   ts TEXTS-LAST @ r NULLABLE:SOME = if NULLABLE:NONE ts TEXTS-LAST ! then ;

\ Links one piece of the rel's open text and the child, if any, and
\ leaves no open text; no piece when both are empty.
: END-OPEN ( ^rel nullable<rel> -- )
   {: r:^ c :}
   r OPEN? if r r OPEN$ c LINK-PIECE r CLEAR-OPEN exit then
   c MATCH nullable
      none OF ENDOF
      some OF drop r s" " c LINK-PIECE ENDOF
   ;MATCH ;

\ Links the late join's text into its slot.
: LINK-JOIN ( ^late-join -- )
   {: j:^ :} j LATE-JOIN-SLOT @ j LATE-JOIN-TEXT @ NULLABLE:SOME END-OPEN ;

\ Empties the late join's slot.
: UNLINK-JOIN ( ^late-join -- )
   LATE-JOIN-SLOT @ NULLABLE:NONE swap REL-TAIL ! ;

\ A late join of the texts whose slot holds the text, whose digest is h.
: NEW-LATE-JOIN ( ^texts ^rel n -- ^late-join )
   {: ts:^ t:^ h:n :}
   ts TEXTS-AL @ [type] late-join ALLOC:NEW {: j:^ :}
   ts NEW-REL j LATE-JOIN-SLOT !  t j LATE-JOIN-TEXT !  h j LATE-JOIN-DIGEST !
   j LINK-JOIN j ;

\ The used end, when the texts have a chunk with room for n more bytes.
: FIT-END ( ^texts n -- nullable<u8> )
   {: ts:^ k:n :}
   ts TEXTS-USED @ k + ts TEXTS-SIZE @ > if NULLABLE:NONE exit then
   ts TEXTS-BASE @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF ts TEXTS-USED @ + NULLABLE:SOME ENDOF
   ;MATCH ;

\ A chunk of n bytes or the texts' least, whichever is more, the old one
\ left as written, answered by its base; the least doubles up to
\ CHUNK-BYTES.
: NEW-CHUNK ( ^texts n -- ^u8 )
   {: ts:^ k:n :}
   ts TEXTS-AL @ k ts TEXTS-LEAST @ max ALLOC:BYTES
   ts TEXTS-SIZE ! {: base:^ :} base NULLABLE:SOME ts TEXTS-BASE !
   0 ts TEXTS-USED !
   ts TEXTS-LEAST @ 2 * CHUNK-BYTES min ts TEXTS-LEAST ! base ;

\ Whether the rel's open text takes no more bytes than the text piece
\ it would end as.
: SHORT? ( ^rel -- bool ) OPEN$ STR:LEN [type] piece width>n <= ;

\ Copies the rel's open text to the used end, in a new chunk when it and
\ n more bytes do not fit, and goes on there, answering the used end after
\ it; its old bytes stay unused.
: COPY-OPEN ( ^rel n -- ^u8 )
   {: r:^ k:n :}
   r REL-TEXTS @ {: ts:^ :} r OPEN$ {: t:str :} t STR:LEN {: m:n :}
   ts m k + FIT-END MATCH nullable
      none OF ts m k + NEW-CHUNK ENDOF
      some OF ENDOF
   ;MATCH {: at:^ :}
   t STR:DATA at m BYTE-COPY
   at m SPAN:MAKE SPAN:$ r REL-OPEN !
   m ts TEXTS-USED +! r NULLABLE:SOME ts TEXTS-LAST ! at m + ;

\ Goes on with the rel's open text at the used end, room for n more bytes,
\ answering the used end.
: MOVE-OPEN ( ^rel n -- ^u8 )
   {: r:^ k:n :}
   r SHORT? 0= if r NULLABLE:NONE END-OPEN then r k COPY-OPEN ;

\ Answers n new bytes, zero, at the end of the rel's open text.
: OPEN-BYTES ( ^rel n -- ^u8 )
   {: r:^ k:n :}
   r REL-TEXTS @ {: ts:^ :}
   ts TEXTS-LAST @ r NULLABLE:SOME = if ts k FIT-END else NULLABLE:NONE then
   MATCH nullable
      none OF r k MOVE-OPEN ENDOF
      some OF ENDOF
   ;MATCH {: at:^ :}
   r OPEN$ {: t:str :} t STR:DATA t STR:LEN k + SPAN:MAKE SPAN:$ r REL-OPEN !
   at k ts TEXTS-USED +! ;

\ Copies the bytes onto the end of the rel's open text; none leaves it
\ as it is.
: +SQL ( ^rel str -- )
   {: r:^ s:str :}
   s STR:LEN 0= if exit then
   s STR:DATA r s STR:LEN OPEN-BYTES s STR:LEN BYTE-COPY ;

\ Appends the CTE's name where the text reads its rows: the statement's WITH
\ writes only CTEs so named. A column's qualifier is plain text.
: +CTE-NAME ( ^rel ^cte -- )
   {: r:^ c:^ :} r c CTE-NAME @ +SQL r c +CTE-NEED ;

\ Answers a new last byte of the rel's open text, zero.
: +BYTE ( ^rel -- ^u8 ) 1 OPEN-BYTES ;

\ Appends the text, copied when no longer than a piece, else linked as a
\ piece that must outlive the write and that no later append may move.
: +TEXT ( ^rel str -- )
   {: r:^ t:str :}
   t STR:LEN [type] piece width>n <= if r t +SQL exit then
   r NULLABLE:NONE END-OPEN r t NULLABLE:NONE LINK-PIECE ;

\ Empties the lasting child and gives it the text.
: REFILL ( ^rel str -- )
   {: r:^ t:str :}
   NULLABLE:NONE r REL-TAIL ! 0 r REL-COPIES ! r CLEAR-OPEN r t +TEXT ;

\ The piece after p in the rel's text, none after its last, which a view's
\ next may pass.
: NEXT-PIECE ( ^rel ^piece -- nullable<piece> )
   {: r:^ p:^ :}
   p NULLABLE:SOME r REL-LAST@ = if NULLABLE:NONE else p PIECE-NEXT @ then ;

\ Whether the rel's text has a piece.
: PIECES? ( ^rel -- bool )
   REL-FIRST@ MATCH nullable none OF false ENDOF some OF drop true ENDOF ;MATCH ;

\ Whether the rel lasts the compile: its texts are lasting.
: LASTING? ( ^rel -- bool )
   REL-TEXTS @ TEXTS-LIFETIME @ MATCH lifetime
      lasting OF true ENDOF
      framed OF false ENDOF
      scratch OF false ENDOF
   ;MATCH ;

\ Whether the rel stays while the innermost frame is open: its texts are
\ not scratch.
: STAYS? ( ^rel -- bool )
   REL-TEXTS @ TEXTS-LIFETIME @ MATCH lifetime
      lasting OF true ENDOF
      framed OF true ENDOF
      scratch OF false ENDOF
   ;MATCH ;

\ Whether the child lasts as long as the rel: of its texts, or LASTING?.
: LASTS? ( ^rel ^rel -- bool )
   {: r:^ c:^ :}
   c REL-TEXTS @ r REL-TEXTS @ = c LASTING? or ;

\ Whether a read CTE from c on is recursive: the walk stops at the first
\ one, else past the last.
: RECURSIVE? ( ^cte -- bool )
   NULLABLE:SOME begin
      MATCH nullable
         none OF NULLABLE:NONE true ENDOF
         some OF {: c:^ :}
            c CTE-RECURSIVE @ c CTE-READ @ and
            if c NULLABLE:SOME true else c CTE-NEXT @ false then
         ENDOF
      ;MATCH
   until MATCH nullable none OF false ENDOF some OF drop true ENDOF ;MATCH ;

\ `WITH ` or `WITH RECURSIVE ` before the first CTE written, true when
\ none is yet, a comma before any other.
: CTE-SEP$ ( bool ^cte -- str )
   {: none:bool c:^ :}
   none 0= if s" ," exit then
   c RECURSIVE? if s" WITH RECURSIVE " else s" WITH " then ;

\ The AS after the CTE's name, which its body follows.
: CTE-AS$ ( ^cte -- str )
   CTE-AS @ MATCH cte-as
      plain OF s"  AS " ENDOF
      materialized OF s"  AS MATERIALIZED " ENDOF
      inlined OF s"  AS NOT MATERIALIZED " ENDOF
   ;MATCH ;

\ Copies the child's text, copies and needs in, each piece's child linked
\ when it LASTS?, else copied in.
: COPY-IN ( ^rel ^rel -- )
   {: r:^ c:^ :}
   c REL-COPIES@ r +COPIES  r c REL-NEEDS@ +NEEDS
   c REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} r p PIECE-TEXT @ +SQL
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF {: ch:^ :}
                  r ch LASTS? if r ch NULLABLE:SOME END-OPEN else r ch RECURSE then
               ENDOF
            ;MATCH
            c p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop
   c OPEN? if r c OPEN$ +SQL then ;

\ Appends the child's text: copied in when it does not last or is SHORT?
\ open text alone and r's is empty or ends at the used end, else linked.
: +REL ( ^rel ^rel -- )
   {: r:^ c:^ :}
   c MARKED? if r c MARKS +MARKS then
   r c LASTS? 0= if r c COPY-IN exit then
   c PIECES? 0= c SHORT? and
   r OPEN? 0= r REL-TEXTS @ TEXTS-LAST @ r NULLABLE:SOME = or and
   if r c COPY-IN else r c NULLABLE:SOME END-OPEN then ;

\ Appends to the empty rel the WITH of the read CTEs from first on, if any;
\ a CTE added or a body replaced after the call is not written.
: +WITH ( ^rel nullable<cte> -- )
   {: r:^ first :}
   true first begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: lead:bool c:^ :}
            c CTE-READ @ if
               r lead c CTE-SEP$ +SQL r c CTE-NAME @ +SQL
               r c CTE-AS$ +SQL r c CTE-BODY @ +REL false
            else lead then
            c CTE-NEXT @ true
         ENDOF
      ;MATCH
   while repeat drop
   0= if r s"  " +SQL then ;

: EMPTY? ( ^rel -- bool )
   {: r:^ :} r PIECES? 0= r OPEN? 0= and ;

\ Appends the text unless the rel is empty.
: +SEP ( ^rel str -- )
   {: r:^ t:str :}
   r EMPTY? 0= if r t +SQL then ;

: TEXT-REL ( ^texts str -- ^rel )
   {: ts:^ t:str :}
   ts NEW-REL {: r:^ :} r t +TEXT r ;

: NAME-REL ( ^texts ^cte -- ^rel )
   {: ts:^ c:^ :}
   ts NEW-REL {: r:^ :} r c +CTE-NAME r ;

\ Appends, linked, a view of the child's pieces first through last, with n
\ copies and the child's needs; the child LASTS?. A piece changes only in its next.
: +SPAN ( ^rel ^rel nullable<piece> nullable<piece> n nullable<need> -- )
   {: r:^ c:^ p q k:n needs :}
   c REL-TEXTS @ NEW-REL {: v:^ :} v TAIL {: tl:^ :}
   p tl TAIL-FIRST ! q tl TAIL-LAST ! k v REL-COPIES !
   needs tl TAIL-NEEDS !
   r v NULLABLE:SOME END-OPEN ;

\ Appends the child's text so far: a +SPAN of all its pieces when it
\ LASTS?, else copied in.
: +VIEW ( ^rel ^rel -- )
   {: r:^ c:^ :}
   c MARKED? if r c MARKS +MARKS then
   r c LASTS? 0= if r c COPY-IN exit then
   c NULLABLE:NONE END-OPEN
   r c c REL-FIRST@ c REL-LAST@ c REL-COPIES@ c REL-NEEDS@ +SPAN ;

;package
