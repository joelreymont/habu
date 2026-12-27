\ Generated from lean-habu CompactionStep.lean and Compactor.lean. Do not edit.
\ NEXT-PAGE, HEADER-FITS, POSITION, CHUNK and READ-CHUNK are written by hand:
\ lean-habu states body pages of one slot, 464 bytes of data at 512 a page.
package NATIVE-COMPACTION public
: STEP ( n n n -- n n n )
   {: v0:n v1:n v2:n :} 
   v0 0 < if 1 negate 0 0 else 31 v0 < if 1 negate 0 0 else v1 0 < if 1 negate 0 0 else 29 v1 < if 1 negate 0 0 else v2 1 negate < if 1 negate 0 0 else v2 1 negate = if v0 0 = if 3 0 0 else v1 0 = if 0 0 0 else 1 1 40 then then else v2 v1 < if v0 0 = if 2 else 1 then v2 1 + 40 16 v2 * + else v2 v1 = if v0 0 = if 4 v1 1 + 0 else 0 0 0 then else v0 0 = if v2 v1 1 + = if 0 0 0 else 1 negate 0 0 then else 1 negate 0 0 then then then then then then then then then ;
: BODY-ENTRY ( n n n -- bool )
   {: v0:n v1:n v2:n :} 
   1 v0 < if 0 v1 < if 0 v2 < if true else false then else false then else false then ;
: SHADOW ( n -- n n )
   {: v0:n :} 
   v0 0 = if 1 1 else v0 1 = if 2 2 else v0 2 = if 3 3 else v0 3 = if 4 4 else v0 4 = if 5 5 else v0 5 = if 0 5 else 1 negate v0 then then then then then then ;
: SHADOW-VERSION ( n -- n )
   {: v0:n :} 
   1 v0 < if 3 else v0 then ;
: NEXT-PAGE ( n -- n )
   {: v0:n :} 
   v0 2251799813685247 < if v0 1 + else 0 then ;
: HEADER-FITS ( n n -- bool )
   {: v0:n v1:n :} 
   v1 4048 v0 - <= ;
: POSITION ( n n n -- n n )
   {: v0:n v1:n v2:n :} 
   v0 1 + 4096 * v1 + v1 v2 + ;
: CHUNK ( n n -- n )
   {: v0:n v1:n :} 
   4048 v0 - {: v2:n :} v1 v2 < if v1 else v2 then ;
: READ-CHUNK ( n n n -- n )
   {: v0:n v1:n v2:n :} 
   v0 v1 < if 1 negate else v0 v1 - {: v3:n :} v2 v3 < if v2 else v3 then {: v4:n :} v4 v2 < if v0 4048 = if v4 else 1 negate then else v4 then then ;
: NEXT-TOKEN ( n -- n )
   {: v0:n :} 
   v0 9223372036854775807 < if v0 1 + else 0 then ;
: WORTHWHILE ( n n -- n )
   {: v0:n v1:n :} 
   v0 v1 - {: v2:n :} v2 512 < if 0 else v0 2 over 0 < if swap invert swap rshift invert else rshift then v2 <= if 1 else 0 then then ;
: MANAGED ( n n n n n -- n n )
   {: v0:n v1:n v2:n v3:n v4:n :} 
   v0 0 = if 0 v4 < if v3 9223372036854775807 = if 1 negate 0 else 1 1 then else 0 0 then else v0 1 = if 0 v1 v2 WORTHWHILE < if 2 2 else 4 3 then else v0 2 = if 3 3 else v0 3 = if 0 3 else 2 negate v0 then then then then ;
: SAME-STAMP ( n n n n n n -- bool )
   {: v0:n v1:n v2:n v3:n v4:n v5:n :} 
   v0 v3 = if v1 v4 = if v2 v5 = else false then else false then ;
;package
