\ Shape inference to a fixpoint.
\
\ Shape inference keeps a candidate only while each of its always-bound
\ variables meets a live candidate of every other joined item binding it
\ always (one shape, or a part and its root; a shape and a term it holds;
\ two terms that are one), to a fixpoint; a joined item left with none
\ makes the group empty, with no SQL.

require src/lib/vector.f
require src/lib/sort.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f

package SPARQL
private

\ A slot's kind: a shape, then a term where known.
STRUCTURE kind-key DERIVE addr
   FIELD shape n
   FIELD term str
;STRUCTURE

\ A kind a site's choices take, how many of them are live, and the site's
\ place in its domain's sites.
STRUCTURE tally DERIVE addr
   FIELD kind kind-key
   FIELD live n
   FIELD place n
;STRUCTURE

\ A variable's sites, and their tallies ordered by KEY<, then site.
STRUCTURE domain DERIVE addr
   FIELD sites ^VEC:vector<n>
   FIELD queued bool
   FIELD holdings ^VEC:vector<^tally>
;STRUCTURE

\ Where an item binds a variable always, its kind'th column: held, a tally
\ per kind, and sorted, the item's choice numbers, both ascending by KEY<.
STRUCTURE site DERIVE addr
   FIELD item ^item
   FIELD kind n
   FIELD first n  \ the item's first site; an item's sites are consecutive
   FIELD domain n
   FIELD held ^VEC:vector<tally>
   FIELD index ^VEC:vector<n>  \ each choice's tally's index in held
   FIELD sorted ^VEC:vector<n>
;STRUCTURE

\ The queue's domains from head on are unswept; keys is CLASSIFY's scratch.
STRUCTURE pruning DERIVE addr
   FIELD plan ^plan
   FIELD sites ^VEC:vector<site>
   FIELD domains ^VEC:vector<domain>
   FIELD queue nullable<VEC:vector<n>>
   FIELD head n
   FIELD keys ^VEC:vector<kind-key>
   FIELD of nullable<VEC:vector<u16>>  \ by variable: domain index + 1, or 0
;STRUCTURE

: SITE@ ( ^pruning n -- ^site )
   {: w:^ k:n :} w PRUNING-SITES @ k VEC:AT ;

: DOMAIN@ ( ^pruning n -- ^domain )
   {: w:^ k:n :} w PRUNING-DOMAINS @ k VEC:AT ;

: NEW-PRUNING ( ^plan n -- ^pruning )
   {: plan most:n :}
   plan WORK-AL {: al:^ :}
   al [type] pruning ALLOC:NEW {: w:^ :}
   plan w PRUNING-PLAN !
   al 0 [type] site VEC:NEW dup most VEC:RESERVE-N w PRUNING-SITES !
   al 0 [type] domain VEC:NEW dup most VEC:RESERVE-N w PRUNING-DOMAINS ! w ;

\ The index of the variable's domain, with site k added to its sites; new
\ on its first use.
: DOMAIN-OF ( ^pruning n n -- n )
   {: w:^ var:n k:n :}
   w PRUNING-PLAN @ {: plan :}
   w PRUNING-OF @ MATCH nullable
      none OF
         plan WORK-AL plan PLAN-VARIABLES @ VEC:COUNT [type] u16 VEC:NEW-N
         dup NULLABLE:SOME w PRUNING-OF !
      ENDOF
      some OF ENDOF
   ;MATCH {: of:^ :}
   w PRUNING-DOMAINS @ {: ds:^ :}
   of var VEC:AT @ {: p:n :}
   p 0<> if k ds p 1- VEC:AT DOMAIN-SITES @ VEC:PUSH ! p 1- exit then
   ds VEC:COUNT ds VEC:PUSH {: at:n d:^ :}
   at 1+ >U16 of var VEC:AT !
   plan WORK-AL 0 [type] n VEC:NEW {: list:^ :}
   k list VEC:PUSH !  list d DOMAIN-SITES ! at ;

: +SITE ( ^pruning ^item n n n -- )
   {: w:^ it:^ kind:n var:n first:n :}
   w PRUNING-SITES @ {: sites:^ :}
   w var sites VEC:COUNT DOMAIN-OF {: d:n :}
   sites VEC:PUSH {: s:^ :}
   it s SITE-ITEM ! kind s SITE-KIND ! first s SITE-FIRST !
   d s SITE-DOMAIN ! ;

: +SITES ( ^pruning ^item -- )
   {: w:^ it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0= if exit then
   w PRUNING-SITES @ VEC:COUNT {: first:n :}
   it ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      b BINDING-ALWAYS? if w it i b BINDING-VAR @ first +SITE then
   loop ;

\ How many sites the item can have: its columns when it has choices.
: SITE-ROOM ( ^item -- n )
   {: it:^ :}
   it ITEM-CHOICES @ VEC:COUNT 0= if 0 exit then
   it ITEM-COLUMNS @ LEN ;

: SHARED? ( ^pruning ^site -- bool )
   {: w:^ s:^ :}
   w s SITE-DOMAIN @ DOMAIN@ DOMAIN-SITES @ VEC:COUNT 1 > ;

\ The most choices a shared site's item has.
: MOST-SHARED ( ^pruning -- n )
   {: w:^ :}
   0 w PRUNING-SITES @ VEC:COUNT 0 ?do
      w i SITE@ {: s:^ :}
      w s SHARED? if s SITE-ITEM @ ITEM-CHOICES @ VEC:COUNT max then
   loop ;

: +SCRATCH ( ^pruning -- )
   {: w:^ :}
   w PRUNING-PLAN @ WORK-AL {: al:^ :}
   w MOST-SHARED {: len:n :}
   al len [type] kind-key VEC:NEW-N w PRUNING-KEYS ! ;

: KEY@ ( ^kind-key -- n str )
   {: k:^ :} k KIND-KEY-SHAPE @ k KIND-KEY-TERM @ ;

: KEY! ( ^kind-key n str -- )
   {: k:^ y:n s:str :} y k KIND-KEY-SHAPE ! s k KIND-KEY-TERM ! ;

: KEY< ( n str n str -- bool )
   {: x:n s:str y:n t:str :}
   x y <> if x y < exit then
   s t STR:< ;

\ Whether choice a's key sorts before choice b's.
: ORDER< ( ^VEC:vector<kind-key> n n -- bool )
   {: keys:^ a:n b:n :}
   keys a VEC:AT KEY@ keys b VEC:AT KEY@ KEY< ;

\ Fills keys with each choice's kind and makes the site's sorted;
\ answers the choice count.
: SORT-KEYS ( ^pruning ^site -- n )
   {: w:^ s:^ :}
   w PRUNING-PLAN @ {: plan :}
   s SITE-ITEM @ {: it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT {: len:n :}
   w PRUNING-KEYS @ {: keys:^ :}
   plan WORK-AL len [type] n VEC:NEW-N {: sorted:^ :}
   sorted s SITE-SORTED !
   len 0 ?do
      keys i VEC:AT plan it cs i VEC:AT s SITE-KIND @ KIND@ KEY!
      i sorted i VEC:AT !
   loop
   sorted 0 VEC:AT len [: keys -rot ORDER< ;] SORT:SORT!
   len ;

\ Whether the j'th choice in the site's sorted starts a run of equal keys.
: RUN-START? ( ^pruning ^site n -- bool )
   {: w:^ s:^ j:n :}
   j 0= if true exit then
   s SITE-SORTED @ {: sorted:^ :}
   w PRUNING-KEYS @ sorted j 1- VEC:AT @ sorted j VEC:AT @ ORDER< ;

: CLASSIFY ( ^pruning ^site -- )
   {: w:^ s:^ :}
   w s SORT-KEYS {: len:n :}
   0 len 0 ?do w s i RUN-START? if 1+ then loop {: runs:n :}
   w PRUNING-PLAN @ WORK-AL {: al:^ :}
   al runs [type] tally VEC:NEW-N {: held:^ :}
   al len [type] n VEC:NEW-N {: index:^ :}
   held s SITE-HELD ! index s SITE-INDEX !
   w PRUNING-KEYS @ {: keys:^ :}
   s SITE-SORTED @ {: sorted:^ :}
   -1 len 0 ?do
      sorted i VEC:AT @ {: ch:n :}
      w s i RUN-START? if
         1+ dup held swap VEC:AT {: t:^ :}
         t TALLY-KIND keys ch VEC:AT KEY@ KEY!
      then
      dup index ch VEC:AT !
   loop drop ;

: COUNT-LIVE ( ^pruning ^site -- )
   {: w:^ s:^ :}
   s SITE-ITEM @ ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if
         1 s SITE-HELD @ s SITE-INDEX @ i VEC:AT @ VEC:AT TALLY-LIVE +!
      then
   loop ;

: EACH-SHARED ( ^pruning [ ^pruning ^site -- ] -- )
   {: w:^ q :}
   w PRUNING-SITES @ VEC:COUNT 0 ?do
      w w i SITE@ SHARED? if w w i SITE@ q execute then
   loop ;

: ENQUEUE ( ^pruning n -- )
   {: w:^ k:n :}
   w k DOMAIN@ {: d:^ :}
   d DOMAIN-QUEUED @ if exit then
   true d DOMAIN-QUEUED !
   w PRUNING-PLAN @ w PRUNING-QUEUE @ k +WORK-INDEX
   w PRUNING-QUEUE ! ;

\ Whether a live kind of the site is compatible with the key.
: SITE-SUPPORTS? ( ^pruning ^site n str -- bool )
   {: w:^ s:^ y:n t:str :}
   s SITE-HELD @ {: held:^ :}
   held VEC:COUNT 0 ?do
      held i VEC:AT {: o:^ :}
      o TALLY-LIVE @ 0<> if
         w PRUNING-PLAN @ o TALLY-KIND KEY@ y t KINDS-COMPATIBLE? if
            true unloop exit
         then
      then
   loop false ;

\ Counts choice ch out of the site.
: LOSE ( ^pruning ^site n -- )
   {: w:^ s:^ ch:n :}
   s SITE-HELD @ s SITE-INDEX @ ch VEC:AT @ VEC:AT TALLY-LIVE {: live:^ :}
   -1 live +!
   live @ 0= if w s SITE-DOMAIN @ ENQUEUE then ;

\ Kills choice ch of the site's item.
: KILL ( ^pruning ^site n -- )
   {: w:^ s:^ ch:n :}
   s SITE-ITEM @ {: it:^ :}
   false it ITEM-CHOICES @ ch VEC:AT CHOICE-ALIVE !
   w PRUNING-SITES @ VEC:COUNT s SITE-FIRST @ ?do
      w i SITE@ {: o:^ :}
      o SITE-ITEM @ it <> if unloop exit then
      w o SHARED? if w o ch LOSE then
   loop ;

\ The tally of the j'th choice in the site's sorted.
: SORTED-TALLY ( ^site n -- ^tally )
   {: s:^ j:n :}
   s SITE-HELD @ s SITE-INDEX @ s SITE-SORTED @ j VEC:AT @ VEC:AT @ VEC:AT ;

\ Kills the tally's live choices by walking their run in the site's
\ sorted, found by binary search.
: KILL-AT ( ^pruning ^site ^tally -- )
   {: w:^ s:^ t:^ :}
   t TALLY-LIVE @ 0= if exit then
   s SITE-ITEM @ ITEM-CHOICES @ {: cs:^ :}
   s SITE-SORTED @ {: sorted:^ :}
   t TALLY-KIND KEY@ {: y:n u:str :}
   sorted VEC:COUNT {: len:n :}
   0 len [: s swap SORTED-TALLY TALLY-KIND KEY@ y u KEY< ;]
   SORT:PARTITION-POINT
   len swap ?do
      s i SORTED-TALLY t <> if unloop exit then
      sorted i VEC:AT @ {: ch:n :}
      cs ch VEC:AT CHOICE-ALIVE @ if w s ch KILL then
   loop ;

: NTH-SITE ( ^pruning ^domain n -- ^site )
   {: w:^ d:^ k:n :} w d DOMAIN-SITES @ k VEC:AT @ SITE@ ;

\ Puts the k'th site's tallies into hs from j; answers the index after them.
: +SITE-TALLIES ( ^site n ^VEC:vector<^tally> n -- n )
   {: s:^ k:n hs:^ j:n :}
   s SITE-HELD @ {: held:^ :}
   held VEC:COUNT 0 ?do
      held i VEC:AT {: t:^ :}
      k t TALLY-PLACE ! t hs j i + VEC:AT !
   loop j held VEC:COUNT + ;

\ Fills hs with the sites' helds in site order, and b with their runs'
\ starts and then hs's count.
: +RUNS ( ^pruning ^domain ^VEC:vector<^tally> ^VEC:vector<n> -- )
   {: w:^ d:^ hs:^ b:^ :}
   d DOMAIN-SITES @ VEC:COUNT {: len:n :}
   0 len 0 ?do
      dup b i VEC:AT ! {: j:n :}
      w d i NTH-SITE i hs j +SITE-TALLIES
   loop b len VEC:AT ! ;

: TALLY< ( ^tally ^tally -- bool )
   {: a:^ b:^ :} a TALLY-KIND KEY@ b TALLY-KIND KEY@ KEY< ;

\ Whether the merge of src's runs [i, mid) and [j, hi) takes i next.
: TAKE-LEFT? ( ^VEC:vector<^tally> n n n n -- bool )
   {: src:^ i:n mid:n j:n hi:n :}
   i mid < 0= if false exit then
   j hi < 0= if true exit then
   src j VEC:AT @ src i VEC:AT @ TALLY< 0= ;

\ Merges src's runs [lo, mid) and [mid, hi) into dst from lo.
: MERGE-RUNS ( ^VEC:vector<^tally> ^VEC:vector<^tally> n n n -- )
   {: src:^ dst:^ lo:n mid:n hi:n :}
   lo mid hi lo ?do
      2dup {: a:n c:n :}
      src a mid c hi TAKE-LEFT? if
         src a VEC:AT @ dst i VEC:AT ! swap 1+ swap
      else
         src c VEC:AT @ dst i VEC:AT ! 1+
      then
   loop 2drop ;

\ Merges the r runs b bounds in pairs from src into dst, an odd last run
\ as is; makes b the merged runs' bounds and answers their count.
: MERGE-PASS ( ^VEC:vector<n> n ^VEC:vector<^tally>
      ^VEC:vector<^tally> -- n )
   {: b:^ r:n src:^ dst:^ :}
   r 1+ 2 / {: half:n :}
   half 0 ?do
      b i 2 * VEC:AT @ {: lo:n :}
      b i 2 * 1+ VEC:AT @ {: mid:n :}
      b i 2 * 2 + r min VEC:AT @ {: hi:n :}
      src dst lo mid hi MERGE-RUNS
      lo b i VEC:AT !
   loop
   b r VEC:AT @ b half VEC:AT ! half ;

\ Merges the r runs b bounds, from src and dst in turn; answers the one
\ holding them merged.
: MERGE-ALL ( ^VEC:vector<n> n ^VEC:vector<^tally>
      ^VEC:vector<^tally> -- ^VEC:vector<^tally> )
   {: b:^ r:n src:^ dst:^ :}
   r 2 < if src exit then
   b b r src dst MERGE-PASS dst src RECURSE ;

\ Merges the sites' helds once, the left run first on equal keys: held
\ never changes after CLASSIFY.
: +HOLDINGS ( ^pruning ^domain -- )
   {: w:^ d:^ :}
   d DOMAIN-SITES @ VEC:COUNT {: len:n :}
   0 len 0 ?do w d i NTH-SITE SITE-HELD @ VEC:COUNT + loop {: all:n :}
   w PRUNING-PLAN @ {: plan :}
   plan WORK-AL all [type] ^tally VEC:NEW-N {: hs:^ :}
   hs d DOMAIN-HOLDINGS !
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL len 1+ [type] n VEC:NEW-N {: b:^ :}
   plan WORK-AL all [type] ^tally VEC:NEW-N {: tmp:^ :}
   w d hs b +RUNS
   b len hs tmp MERGE-ALL tmp = if
      all 0 ?do tmp i VEC:AT @ hs i VEC:AT ! loop
   then work mark ARENA:CUT ;

: +SHARED-HOLDINGS ( ^pruning -- )
   {: w:^ :}
   w PRUNING-DOMAINS @ {: ds:^ :}
   ds VEC:COUNT 0 ?do
      ds i VEC:AT {: d:^ :}
      d DOMAIN-SITES @ VEC:COUNT 1 > if w d +HOLDINGS then
   loop ;

\ The end of the run of equal keys in hs that starts at lo.
: SAME-KEY-END ( ^VEC:vector<^tally> n -- n )
   {: hs:^ lo:n :}
   hs lo VEC:AT @ TALLY-KIND KEY@ {: y:n t:str :}
   hs VEC:COUNT lo 1+ ?do
      y t hs i VEC:AT @ TALLY-KIND KEY@ KEY< if i unloop exit then
   loop hs VEC:COUNT ;

: RUN-LIVE ( ^VEC:vector<^tally> n n -- n )
   {: hs:^ lo:n hi:n :}
   0 hi lo ?do hs i VEC:AT @ TALLY-LIVE @ 0<> if 1+ then loop ;

\ The k'th site's tally in the run [j, hi) of hs when the run starts with it.
: RUN-TALLY ( ^VEC:vector<^tally> n n n -- nullable<tally> )
   {: hs:^ j:n hi:n k:n :}
   j hi < 0= if NULLABLE:NONE exit then
   hs j VEC:AT @ {: t:^ :}
   t TALLY-PLACE @ k = if t NULLABLE:SOME else NULLABLE:NONE then ;

\ Whether the k'th site has no live tally of the key, u, and no live kind
\ compatible with it.
: LACKS? ( ^pruning ^domain nullable<tally> n n str -- bool )
   {: w:^ d:^ u k:n y:n t:str :}
   u MATCH nullable
      none OF false ENDOF
      some OF TALLY-LIVE @ 0<> ENDOF
   ;MATCH if false exit then
   w w d k NTH-SITE y t SITE-SUPPORTS? 0= ;

: UNSUPPORTED? ( ^pruning ^domain n n -- bool )
   {: w:^ d:^ lo:n hi:n :}
   d DOMAIN-HOLDINGS @ {: hs:^ :}
   hs lo VEC:AT @ TALLY-KIND KEY@ {: y:n t:str :}
   lo d DOMAIN-SITES @ VEC:COUNT 0 ?do
      {: j:n :} hs j hi i RUN-TALLY {: u :}
      w d u i y t LACKS? if true unloop exit then
      u MATCH nullable
         none OF j ENDOF
         some OF drop j 1+ ENDOF
      ;MATCH
   loop drop false ;

: KILL-RUN ( ^pruning ^domain n n -- )
   {: w:^ d:^ lo:n hi:n :}
   hi lo ?do
      d DOMAIN-HOLDINGS @ i VEC:AT @ {: u:^ :}
      w w d u TALLY-PLACE @ NTH-SITE u KILL-AT
   loop ;

\ A key live at every site supports itself.
: SWEEP-RUN ( ^pruning ^domain n n -- )
   {: w:^ d:^ lo:n hi:n :}
   d DOMAIN-HOLDINGS @ lo hi RUN-LIVE {: live:n :}
   live 0= live d DOMAIN-SITES @ VEC:COUNT = or if exit then
   w d lo hi UNSUPPORTED? if w d lo hi KILL-RUN then ;

\ Kills the choices giving the variable an unsupported kind, judging each
\ key once; a kill that ends a live count requeues d, so d is judged again.
: SWEEP ( ^pruning ^domain -- )
   {: w:^ d:^ :}
   false d DOMAIN-QUEUED !
   d DOMAIN-HOLDINGS @ {: hs:^ :}
   0 begin dup hs VEC:COUNT < while
      hs over SAME-KEY-END {: lo:n hi:n :} w d lo hi SWEEP-RUN hi
   repeat drop ;

: DRAIN ( ^pruning -- )
   {: w:^ :}
   begin w PRUNING-HEAD @ w PRUNING-QUEUE @ LEN < while
      w PRUNING-QUEUE @ MATCH nullable
         none OF ENDOF
         some OF w PRUNING-HEAD @ VEC:AT @ w swap DOMAIN@ w swap SWEEP ENDOF
      ;MATCH
      1 w PRUNING-HEAD +!
   repeat ;

\ Runs q on each item, then on each given item.
: EACH-ITEM ( ^VEC:vector<item> nullable<VEC:vector<item>> [ ^item -- ] -- )
   {: items:^ given q :}
   items VEC:COUNT 0 ?do items i VEC:AT q execute loop
   given MATCH nullable
      none OF ENDOF
      some OF {: gs:^ :} gs VEC:COUNT 0 ?do gs i VEC:AT q execute loop ENDOF
   ;MATCH ;

\ Kills each choice another item, given ones included, cannot support, until
\ none changes; its scratch lives in the work arena until it returns.
: PRUNE ( ^plan ^VEC:vector<item> nullable<VEC:vector<item>> -- )
   {: plan items:^ given :}
   items VEC:COUNT given LEN + 2 < if exit then
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   0 items VEC:COUNT 0 ?do items i VEC:AT SITE-ROOM + loop
   given MATCH nullable
      none OF ENDOF
      some OF {: gs:^ :} gs VEC:COUNT 0 ?do gs i VEC:AT SITE-ROOM + loop ENDOF
   ;MATCH {: most:n :}
   plan most NEW-PRUNING {: w:^ :}
   items given [: w swap +SITES ;] EACH-ITEM
   w +SCRATCH
   w [: CLASSIFY ;] EACH-SHARED
   w [: COUNT-LIVE ;] EACH-SHARED
   w +SHARED-HOLDINGS
   w [: SITE-DOMAIN @ ENQUEUE ;] EACH-SHARED
   w DRAIN work mark ARENA:CUT ;

;package
