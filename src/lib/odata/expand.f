\ expand.f - EXPAND, the $expand value of navigation paths; part of package
\ ODATA (src/lib/odata.f), which states the contract.
\ V4's paths are a tree: a node is a path and a depth, its name the path's
\ segment there, its children the first path of each name one segment deeper
\ among the paths sharing its segments. The walk keeps only the current node,
\ finding its first child, next sibling or parent by scanning the text, so its
\ stacks do not grow with depth.

require src/lib/string.f
require src/lib/vector.f
require src/lib/odata/metadata.f

package ODATA
private

: SEGMENTS ( str -- n ) [char] / STR:COUNT-CHAR 1+ ;

\ The first k segments of a path, the whole path when it has no more.
: HEAD$ ( str n -- str ) {: p:str k:n :}
   k 0= if p STR:DATA 0 >str exit then
   0 p STR:LEN 0 ?do
      p STR:DATA i + c@ [char] / = if
         1+ dup k = if drop p STR:DATA i >str unloop exit then
      then
   loop drop p ;

\ A path's segment k, from 1.
: SEGMENT$ ( str n -- str ) {: p:str k:n :}
   k 1 = if p 1 HEAD$ exit then
   p k 1- HEAD$ STR:LEN 1+ {: from:n :}
   p k HEAD$ {: h:str :}
   h STR:DATA from + h STR:LEN from - >str ;

\ Whether both paths have k segments or more and the same first k.
: SAME-HEAD? ( str str n -- bool ) {: a:str b:str k:n :}
   a SEGMENTS k <  b SEGMENTS k <  or if false exit then
   a k HEAD$ b k HEAD$ STR:= ;

\ Whether no path before c in the text has c's first k segments.
: FIRST? ( str str n -- bool ) {: text:str c:str k:n :}
   0 begin text [char] , rot STR:SPLIT-NEXT while
      swap dup STR:DATA c STR:DATA = if 2drop true exit then
      c k SAME-HEAD? if drop false exit then
   repeat 2drop true ;

\ Whether q is a child of the node of p at depth k.
: CHILD? ( str str str n -- bool ) {: q:str text:str p:str k:n :}
   q SEGMENTS k > 0= if false exit then
   q p k SAME-HEAD? 0= if false exit then
   text q k 1+ FIRST? ;

: HAS-CHILD? ( str str n -- bool ) {: p:str text:str k:n :}
   0 begin text [char] , rot STR:SPLIT-NEXT while
      swap text p k CHILD? if drop true exit then
   repeat 2drop false ;

\ Whether a path ends at the node of p at depth k.
: ENDS? ( str str n -- bool ) {: text:str p:str k:n :}
   0 begin text [char] , rot STR:SPLIT-NEXT while
      swap dup SEGMENTS k = if
         p k SAME-HEAD? if drop true exit then
      else drop then
   repeat 2drop false ;

\ The names of the children of the node of p at depth k, comma-separated.
: NAMES ( str str n ^VEC:vector<u8> -- ) {: p:str text:str k:n v:^ :}
   v VEC:COUNT {: n0:n :}
   0 begin text [char] , rot STR:SPLIT-NEXT while
      swap dup text p k CHILD? if
         v VEC:COUNT n0 > if s" ," v VEC:APPEND then
         dup k 1+ SEGMENT$ v VEC:APPEND
      then drop
   repeat 2drop ;

\ After a comma unless first, the node of q at depth k up to its children's
\ items; answers whether it opened a ( for them.
: ITEM-OPEN ( str str n ^VEC:vector<u8> bool -- bool )
   {: q:str text:str k:n v:^ first:bool :}
   first 0= if s" ," v VEC:APPEND then
   q k SEGMENT$ v VEC:APPEND
   q text k HAS-CHILD? 0= if false exit then
   s" (" v VEC:APPEND
   text q k ENDS? 0= if
      s" $select=" v VEC:APPEND  q text k v NAMES  s" ;" v VEC:APPEND
   then
   s" $expand=" v VEC:APPEND  true ;

\ The position SPLIT-NEXT continues from after the path q of the text.
: AFTER ( str str -- n ) {: text:str q:str :}
   0 begin text [char] , rot STR:SPLIT-NEXT while
      swap STR:DATA q STR:DATA = if exit then
   repeat nip ;

\ The first path from position pos on that is a child of the node of p at
\ depth k.
: CHILD-AT ( str str n n -- str bool ) {: text:str p:str k:n pos:n :}
   pos begin text [char] , rot STR:SPLIT-NEXT while
      swap dup text p k CHILD? if nip true exit then
      drop
   repeat drop false ;

\ The first child of the node of q at depth k, which has one.
: DOWN ( str str n -- str n ) {: text:str q:str k:n :}
   text q k 0 CHILD-AT drop  k 1+ ;

\ The next sibling of the node of q at depth k.
: SIBLING ( str str n -- str bool ) {: text:str q:str k:n :}
   text q k 1- text q AFTER CHILD-AT ;

\ The parent of the node of q at depth k, k past 1.
: PARENT$ ( str str n -- str ) {: text:str q:str k:n :}
   0 begin text [char] , rot STR:SPLIT-NEXT while
      swap dup q k 1- SAME-HEAD? if nip exit then
      drop
   repeat drop ;

\ From a node whose items are written to the next sibling of it or of its
\ nearest ancestor with one, closing each parent left; depth 0 for none.
: NEXT ( bool str n str ^VEC:vector<u8> -- bool str n ) {: text:str v:^ :}
   begin 2dup text -rot SIBLING 0= while
      drop  dup 1 = if 1- exit then
      s" )" v VEC:APPEND
      2dup text -rot PARENT$ rot drop swap 1-
      rot drop false -rot
   repeat rot drop swap ;

\ Writes the node of q at depth k, first while no node before it under its
\ parent wrote a byte, and answers the next node to write.
: VISIT ( bool str n str ^VEC:vector<u8> -- bool str n )
   {: first:bool q:str k:n text:str v:^ :}
   q text k v first ITEM-OPEN if true text q k DOWN exit then
   first  q k SEGMENT$ STR:LEN 0=  and  q k text v NEXT ;

public

\ Appends to the vector the $expand value of the comma-separated paths.
: EXPAND ( ^metadata str ^VEC:vector<u8> -- ) {: m:^ text:str v:^ :}
   m METADATA-VERSION @ V2-VERSION? if text v VEC:APPEND exit then
   true text text 0 DOWN
   begin dup 0 > while text v VISIT repeat drop 2drop ;

;package
