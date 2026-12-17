\ lsp-workspace.f - the workspace files whose loads reach a file, for the LSP
\ server. Subjects are the .f files under the ROOT+ folders, outside repository
\ and tool state, and the open documents. A node is a path and a root: a load
\ resolves against the root that resolved its file (docs/forth-card.md section 7).
\ PROCESS-GLOBAL: the roots and the request's graph belong to the server's one
\ task; only the roots are kept between requests.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/sort.f
require tools/source-discovery.f
require tools/lsp-text.f
require src/habu/fnv.f
require src/habu/verify-source.f

package LSP-WORKSPACE

private

\ A node: its path's and its root's offsets and lengths in POOL, the hash of
\ both, 1 when it is a subject, 1 once it reaches F, and the code of the
\ throw that kept its loads from being found, else 0.
0 constant N-PATH
1 constant N-PATH-U
2 constant N-ROOT
3 constant N-ROOT-U
4 constant N-HASH
5 constant N-SUBJECT
6 constant N-REACH
7 constant N-FAULT
8 constant NODE-CELLS

0 constant EDGE-FROM
1 constant EDGE-TO
2 constant EDGE-CELLS

\ An open document: its node, and its text's offset and length in POOL.
0 constant O-NODE
1 constant O-TEXT
2 constant O-TEXT-U
3 constant OPEN-CELLS

\ A root: its path's offset and length in ROOT-BYTES.
0 constant R-PATH
1 constant R-PATH-U
2 constant ROOT-CELLS

1024 constant FIRST-SLOTS                \ the node index's first capacity, a power of two

DYNAMIC-BUFFER POOL u8                   \ the request's paths and open texts,
variable POOL-U
DYNAMIC-BUFFER NODES n                   \ its nodes,
variable NODE-N
DYNAMIC-BUFFER SLOTS n                   \ an index of them by hash, a node + 1 or 0,
variable SLOT-CAP
DYNAMIC-BUFFER EDGES n                   \ its loads,
variable EDGE-N
DYNAMIC-BUFFER OPENS n                   \ its open documents,
variable OPEN-N
DYNAMIC-BUFFER HITS n                    \ the subjects it gives, in order,
variable HIT-N
DYNAMIC-BUFFER BAD n                     \ and a node of each file it could not read
variable BAD-N
variable F-AT                            \ F's offset and length in POOL,
variable F-U
variable D-NODE                          \ D's node
TYPED-VARIABLE BLOCKED bool              \ whether a root rejected it,
DYNAMIC-BUFFER BLOCK-B u8                \ and which
variable BLOCK-U
DYNAMIC-BUFFER ROOT-BYTES u8             \ the roots, kept between requests
variable ROOT-BYTES-U
DYNAMIC-BUFFER ROOTS n
variable ROOT-N
variable CUR                             \ the node being followed,
variable CUR-OPEN                        \ the open document whose text is read,
variable CUR-ROOT                        \ and the root being walked
\ POOL+ reserves a byte past those POOL names: the accessor rejects an index at
\ capacity, and a string at the end, an empty one too, needs that address.

: NODE@ ( n n -- n )  swap NODE-CELLS * + NODES @ ;
: NODE! ( n n n -- )  swap NODE-CELLS * + NODES ! ;
: EDGE@ ( n n -- n )  swap EDGE-CELLS * + EDGES @ ;
: EDGE! ( n n n -- )  swap EDGE-CELLS * + EDGES ! ;
: OPEN@ ( n n -- n )  swap OPEN-CELLS * + OPENS @ ;
: OPEN! ( n n n -- )  swap OPEN-CELLS * + OPENS ! ;
: ROOT@ ( n n -- n )  swap ROOT-CELLS * + ROOTS @ ;
: ROOT! ( n n n -- )  swap ROOT-CELLS * + ROOTS ! ;

: POOL$ ( n n -- str )
   {: at:n u:n :}
   at POOL u >str ;

: PATH$ ( n -- str )  dup N-PATH NODE@ swap N-PATH-U NODE@ POOL$ ;
: DIR$ ( n -- str )  dup N-ROOT NODE@ swap N-ROOT-U NODE@ POOL$ ;
: F$ ( -- str )  F-AT @ F-U @ POOL$ ;

: ROOT-PATH$ ( n -- str )
   {: r:n :}
   r R-PATH ROOT@ ROOT-BYTES r R-PATH-U ROOT@ >str ;

\ The bytes appended to POOL: their offset there. They never lie in POOL,
\ which the append may move.
: POOL+ ( str -- n )
   {: s:str :}
   POOL-U @ {: at:n :}
   at s STR:LEN + 1+ POOL-RESERVE
   s STR:DATA at POOL s STR:LEN BYTE-COPY
   s STR:LEN POOL-U +!
   at ;

\ The name of a code that keeps a file's loads from being found, as
\ src/lib/error.f names a discovery's kind, and whether RC is one.
: FAULT$ ( n -- str bool )
   {: rc:n :}
   rc LSP-TEXT:FS-RC? if s" cannot be read" true exit then
   rc E-DISC-SHADOW = if s" E-DISC-SHADOW" true exit then
   rc E-DISC-DYNAMIC = if s" E-DISC-DYNAMIC" true exit then
   rc E-DISC-OPENER = if s" E-DISC-OPENER" true exit then
   rc E-DISC-UNTERM = if s" E-DISC-UNTERM" true exit then
   rc E-DISC-CAPACITY = if s" E-DISC-CAPACITY" true exit then
   rc E-DISC-RETIRE = if s" E-DISC-RETIRE" true exit then
   s" " false ;

: REJECT ( str -- )
   {: s:str :}
   s STR:LEN 1+ BLOCK-B-RESERVE
   s STR:DATA 0 BLOCK-B s STR:LEN BYTE-COPY
   s STR:LEN BLOCK-U !
   true BLOCKED ! ;

\ ---- the nodes, indexed by path and root ----------------------------------------

: MIX ( n str -- n )
   {: h:n s:str :}
   h s FNV:BYTES s STR:LEN FNV:STEP ;

: KEY ( str str -- n )
   {: s:str r:str :}
   FNV:BASIS s MIX r MIX ;

: SAME? ( n str str n -- bool )
   {: id:n s:str r:str h:n :}
   id N-HASH NODE@ h <> if false exit then
   id PATH$ s STR:= id DIR$ r STR:= and ;

\ The slot holding the node of this path, root and hash, else the empty slot
\ it would take.
: SLOT ( str str n -- n )
   {: s:str r:str h:n :}
   SLOT-CAP @ 1- {: mask:n :}
   h mask and
   begin dup SLOTS @ dup 0<> if 1- s r h SAME? 0= else drop false then while
      1+ mask and
   repeat ;

: FREE-SLOT ( n -- n )
   {: h:n :}
   SLOT-CAP @ 1- {: mask:n :}
   h mask and
   begin dup SLOTS @ 0<> while 1+ mask and repeat ;

\ The index at twice its capacity, or at its first, holding every node again.
: GROW ( -- )
   SLOT-CAP @ 2 * FIRST-SLOTS max SLOT-CAP !
   SLOT-CAP @ SLOTS-RESERVE
   SLOT-CAP @ 0 ?do 0 i SLOTS ! loop
   NODE-N @ 0 ?do i 1+ i N-HASH NODE@ FREE-SLOT SLOTS ! loop ;

\ The node of this path under this root, made when there is none. Neither
\ string lies in POOL.
: NODE-OF ( str str -- n )
   {: p:str r:str :}
   NODE-N @ 1+ 2 * SLOT-CAP @ > if GROW then
   p r KEY {: h:n :}
   p r h SLOT {: s:n :}
   s SLOTS @ 0<> if s SLOTS @ 1- exit then
   NODE-N @ {: id:n :}
   id 1+ NODE-CELLS * NODES-RESERVE
   p POOL+ id N-PATH NODE!
   p STR:LEN id N-PATH-U NODE!
   r POOL+ id N-ROOT NODE!
   r STR:LEN id N-ROOT-U NODE!
   h id N-HASH NODE!
   0 id N-SUBJECT NODE!
   0 id N-REACH NODE!
   0 id N-FAULT NODE!
   id 1+ s SLOTS !
   id 1+ NODE-N !
   id ;

: EDGE+ ( n n -- )
   {: from:n to:n :}
   EDGE-N @ {: e:n :}
   e 1+ EDGE-CELLS * EDGES-RESERVE
   from e EDGE-FROM EDGE!
   to e EDGE-TO EDGE!
   e 1+ EDGE-N ! ;

\ ---- the subjects ---------------------------------------------------------------

\ The subject at this canonical path, rooted at its directory as the checker
\ roots a document it checks.
: SUBJECT ( str -- n )
   {: s:str :}
   s s SOURCE-ROOT:DIRNAME NODE-OF {: id:n :}
   1 id N-SUBJECT NODE!
   id ;

: OPEN+ ( str str -- )
   {: p:str t:str :}
   p SUBJECT {: id:n :}
   OPEN-N @ {: o:n :}
   o 1+ OPEN-CELLS * OPENS-RESERVE
   id o O-NODE OPEN!
   t POOL+ o O-TEXT OPEN!
   t STR:LEN o O-TEXT-U OPEN!
   o 1+ OPEN-N ! ;

: FOUND ( str -- )
   {: s:str :}
   s s" .f" STR:ENDS-WITH? 0= if exit then
   s SOURCE-ROOT:CANONICAL drop SUBJECT drop ;

\ Below the root a file or directory whose name starts with `.` is skipped, as
\ src/habu/source-search.f's walk skips it: .jj, .git, .out, .dots,
\ .jj-ws.noindex and a built proof's .lake hold repository and tool state, not
\ workspace source.
: WALKED? ( str -- bool )
   {: s:str :}
   s STR:LEN CUR-ROOT @ R-PATH-U ROOT@ = if true exit then
   s FS:BASENAME s" ." STR:STARTS-WITH? 0= ;

: WALK ( -- )
   CUR-ROOT @ ROOT-PATH$ [: WALKED? ;] [: FOUND ;] FS:WALK-FILES-IF ;

\ A walk that fails with an E-FS-* code rejects the request, naming R; any
\ other throw propagates.
: WALK-ROOT ( n -- )
   {: r:n :}
   r CUR-ROOT !
   [: WALK ;] catch {: rc:n :}
   rc 0= if exit then
   rc LSP-TEXT:FS-RC? if r ROOT-PATH$ REJECT exit then
   rc throw ;

: WALK-ROOTS ( -- )
   0 begin dup ROOT-N @ < BLOCKED @ 0= and while
      dup WALK-ROOT 1+
   repeat drop ;

\ ---- the loads ------------------------------------------------------------------

: DISK-TEXT ( -- )
   CUR @ PATH$ CUR @ DIR$ DISCOVER:READ-IN
   DISCOVER:RUN-READ ;

: OPEN-TEXT ( -- )
   CUR-OPEN @ {: o:n :}
   CUR @ PATH$ CUR @ DIR$
   o O-TEXT OPEN@ o O-TEXT-U OPEN@ POOL$
   DISCOVER:RUN-BYTES ;

: LOADS ( n -- )
   {: k:n :}
   SOURCE-EVENT:COUNT 0 ?do
      k i SOURCE-EVENT:PATH@ i SOURCE-EVENT:ROOT@ NODE-OF EDGE+
   loop ;

: NAMED? ( str -- bool )
   {: s:str :}
   BAD-N @ 0 ?do
      i BAD @ PATH$ s STR:= if true unloop exit then
   loop
   false ;

: FAULT ( n n -- )
   {: k:n rc:n :}
   rc k N-FAULT NODE!
   k PATH$ NAMED? if exit then
   BAD-N @ {: b:n :}
   b 1+ BAD-RESERVE
   k b BAD !
   b 1+ BAD-N ! ;

: FAULT? ( n -- bool )  N-FAULT NODE@ 0<> ;

\ A discovery rejection (VERIFY:DISCOVERY-STOPPED holds its kind) or an unreadable file
\ (E-FS-*) leaves the node with no loads and names it; any other throw
\ propagates.
: FOLLOW ( [ -- ] -- )
   {: q :}
   q catch {: rc:n :}
   rc 0= if CUR @ LOADS exit then
   rc EXIT-STATUS:REJECTED =  VERIFY:DISCOVERY-STOPPED @ 0<>  and if
      CUR @ VERIFY:DISCOVERY-STOPPED @ FAULT exit
   then
   rc FAULT$ nip if CUR @ rc FAULT exit then
   rc throw ;

\ The first open document at the path of node K, -1 for none.
: OPEN-OF ( n -- n )
   {: k:n :}
   OPEN-N @ 0 ?do
      i O-NODE OPEN@ PATH$ k PATH$ STR:= if i unloop exit then
   loop
   -1 ;

\ Node K's loads: those of the text of the first open document at its path,
\ which a check reads in place of the file, else of its file on disk, when it
\ is there; none when they cannot be found.
: EXPAND ( n -- )
   {: k:n :}
   k CUR !
   k OPEN-OF {: o:n :}
   o 0 >= if o CUR-OPEN ! [: OPEN-TEXT ;] FOLLOW exit then
   k PATH$ FS:FILE? if [: DISK-TEXT ;] FOLLOW then ;

\ Harvest with the same open-document reader and root as expansion. A source
\ rejection still gives the loads before it; a later declaration can let a
\ retry read farther. The node's edges are built only in the final expansion.
: HARVEST-NODE ( n -- )
   {: k:n :}
   k CUR !
   k OPEN-OF {: o:n :}
   o 0 >= if
      o CUR-OPEN ! [: OPEN-TEXT ;] DISCOVER:HARVEST
   else
      k PATH$ FS:FILE? 0= if exit then
      [: DISK-TEXT ;] DISCOVER:HARVEST
   then
   SOURCE-EVENT:COUNT 0 ?do
      i SOURCE-EVENT:PATH@ i SOURCE-EVENT:ROOT@ NODE-OF drop
   loop ;

\ A newly found dependency may make the declaration needed to read a previous
\ subject farther. Continue until a pass adds neither a node nor a source
\ occurrence; repeated file occurrences are deduplicated by discovery.
: HARVEST-ALL ( -- )
   begin
      NODE-N @ DISCOVER:RECORDS-VERSION
      DISCOVER:PASS-BEGIN
      0 begin dup NODE-N @ < while dup HARVEST-NODE 1+ repeat drop
      DISCOVER:PASS-END
      DISCOVER:RECORDS-VERSION = swap NODE-N @ = and
      DISCOVER:PASS-STABLE? and
   until ;

: EXPAND-ALL ( -- )
   0 begin dup NODE-N @ < while
      dup EXPAND 1+
   repeat drop ;

\ Every node's loads, harvested then expanded. Discovery writes the record of
\ each form it rejects; the workspace keeps the code (FAULT$) and no record.
: DISCOVER-ALL ( -- )
   REJECTION:QUIET@ 1 + REJECTION:QUIET!
   [: HARVEST-ALL EXPAND-ALL ;] catch {: rc:n :}
   REJECTION:QUIET@ 1 - REJECTION:QUIET!
   rc 0<> if rc throw then ;

\ ---- what reaches F -------------------------------------------------------------

: REACHES? ( n -- bool )  N-REACH NODE@ 0<> ;

: MARK ( -- )
   NODE-N @ 0 ?do
      i PATH$ F$ STR:= if 1 i N-REACH NODE! then
   loop ;

: LIFT ( n -- bool )
   {: e:n :}
   e EDGE-FROM EDGE@ {: from:n :}
   e EDGE-TO EDGE@ REACHES? from REACHES? 0= and
   dup if 1 from N-REACH NODE! then ;

: PASS ( -- bool )
   false
   EDGE-N @ 0 ?do EDGE-N @ 1- i - LIFT or loop ;

: SPREAD ( -- )  begin PASS 0= until ;

: HIT+ ( n -- )
   {: id:n :}
   HIT-N @ {: h:n :}
   h 1+ HITS-RESERVE
   id h HITS !
   h 1+ HIT-N ! ;

\ Whether node N is given: D, or a subject that reaches F.
: GIVEN? ( n -- bool )
   {: id:n :}
   id D-NODE @ = if true exit then
   id N-SUBJECT NODE@ 0<> id REACHES? and ;

: GIVE ( -- )
   NODE-N @ 0 ?do i GIVEN? if i HIT+ then loop ;

: GIVE-SUBJECTS ( -- )
   NODE-N @ 0 ?do i N-SUBJECT NODE@ 0<> if i HIT+ then loop ;

public

: PATH< ( str str -- bool )
   {: a:str b:str :}
   a STR:LEN b STR:LEN min 0 ?do
      a STR:DATA i + c@ b STR:DATA i + c@ <> if
         a STR:DATA i + c@ b STR:DATA i + c@ < unloop exit
      then
   loop
   a STR:LEN b STR:LEN < ;

private

: BEFORE? ( n n -- bool )
   {: a:n b:n :}
   a PATH$ F$ STR:= if true exit then
   b PATH$ F$ STR:= if false exit then
   a PATH$ b PATH$ PATH< ;

: ORDER ( -- )
   HIT-N @ 2 < if exit then
   0 HITS HIT-N @ [: BEFORE? ;] SORT:SORT! ;

: BAD< ( n n -- bool )
   {: a:n b:n :}
   a PATH$ b PATH$ PATH< ;

: ORDER-BAD ( -- )
   BAD-N @ 2 < if exit then
   0 BAD BAD-N @ [: BAD< ;] SORT:SORT! ;

: RESET ( -- )
   SOURCE-INPUT:RESET
   DISCOVER:RECORDS-RESET
   0 POOL-U !
   0 NODE-N !
   0 SLOT-CAP !
   0 EDGE-N !
   0 OPEN-N !
   0 HIT-N !
   0 BAD-N !
   0 BLOCK-U !
   1 BLOCK-B-RESERVE
   false BLOCKED ! ;

public

: ROOT+ ( str -- )
   SOURCE-ROOT:CANONICAL drop {: s:str :}
   ROOT-BYTES-U @ {: at:n :}
   at s STR:LEN + 1+ ROOT-BYTES-RESERVE
   s STR:DATA at ROOT-BYTES s STR:LEN BYTE-COPY
   s STR:LEN ROOT-BYTES-U +!
   ROOT-N @ {: r:n :}
   r 1+ ROOT-CELLS * ROOTS-RESERVE
   at r R-PATH ROOT!
   s STR:LEN r R-PATH-U ROOT!
   r 1+ ROOT-N ! ;

\ The subjects whose closures (every file a check of the subject could read)
\ hold the file at canonical path F, and the document at canonical path D
\ whatever its closure holds: F first when it is a subject, then by path. Both
\ paths are copied before EACH runs; EACH calls the word it is given once per
\ open document, with its canonical path and text.
: REACHING ( str str [ [ str str -- ] -- ] -- )
   {: f:str d:str each :}
   RESET
   f POOL+ F-AT !
   f STR:LEN F-U !
   d SUBJECT D-NODE !
   [: OPEN+ ;] each execute
   WALK-ROOTS
   BLOCKED @ if exit then
   DISCOVER-ALL
   MARK
   SPREAD
   GIVE
   ORDER
   ORDER-BAD ;

\ Inventory every workspace .f file and open document. Primitive bindings
\ need no load graph: the engine supplies them in each independent check.
: ALL-SUBJECTS ( [ [ str str -- ] -- ] -- )
   {: each :}
   RESET
   0 F-AT ! 0 F-U !
   [: OPEN+ ;] each execute
   WALK-ROOTS
   BLOCKED @ if exit then
   GIVE-SUBJECTS
   ORDER ;

\ REACHING for another F over the last REACHING's graph and document: nothing
\ is walked or discovered, so UNREADABLE stays as that REACHING left it.
: REACHING-AGAIN ( str -- )
   {: f:str :}
   f POOL+ F-AT !
   f STR:LEN F-U !
   NODE-N @ 0 ?do 0 i N-REACH NODE! loop
   0 HIT-N !
   MARK
   SPREAD
   GIVE
   ORDER ;

\ Whether the last REACHING rejected, giving no subject, and the root it named.
: REJECTED? ( -- bool )  BLOCKED @ ;
: BLOCKED$ ( -- str )  0 BLOCK-B BLOCK-U @ >str ;

: SUBJECTS ( -- n )  HIT-N @ ;
: SUBJECT$ ( n -- str )  HITS @ PATH$ ;

\ The files whose loads the last REACHING could not find, in the byte order
\ of their paths: each one's path, and why, a discovery's kind as
\ src/lib/error.f names it or "cannot be read".
: UNREADABLE ( -- n )  BAD-N @ ;
: UNREADABLE$ ( n -- str str )
   BAD @ {: k:n :}
   k PATH$ k N-FAULT NODE@ FAULT$ drop ;

;package
