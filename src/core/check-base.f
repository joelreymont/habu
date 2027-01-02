\ check-base.f - CHECK-BASE owns the term tags and the checker arenas.
\ A tag read at the wrong width would name another term kind.

package CHECK-BASE
global
0 constant T-CON
private
1 constant T-VAR
global
2 constant T-PTR
private
3 constant S-ROW
global
4 constant S-PUSH
5 constant T-QUOT  6 constant T-ATOM  7 constant T-PARAM
\ T-STALE wraps the type a cell had before a caught throw path may have overwritten it.
\ Fourteen tags need a four-bit field, whose width only TAG-SHIFT and TAG-MASK write.
8 constant T-STALE
private
9 constant T-FORALL  10 constant T-BVAR  11 constant T-SCOPE
\ An own term's place for a type or a row (MK-PLACE).
12 constant T-PLACE  13 constant R-PLACE
global
4 constant TAG-SHIFT
private
$F constant TAG-MASK
EXPORT ARENA-PAGES:ARENA-ALLOC-BYTES-FOR
EXPORT ARENA-PAGES:ARENA-BYTES-GROW
\ Trusted checker internals below are confined to typed views and nulls over
\ checker arenas and one raw effect query.
: REG-GROW1 ( ^^a n n -- ) {: pv:^ ob:n nb:n :}
   pv @ ob nb ARENA-BYTES-GROW pv ! ;

;package

package CHECK-BASE

\ Whether need fits in the capacity cell. The common ENSURE call finds room
\ already, so the compare runs without a locals group.
: ROOM? ( ^n n -- bool ) swap @ <= ;

\ The common call finds room already: compare without a locals group, which
\ a sparql --check enters more than a million times.
: ARENA-ENTRIES-ENSURE ( ^^a ^n n n -- )
   >r over over ROOM? r> swap IF drop 2drop drop EXIT THEN
   {: pv:^ capv:^ need:n width:n :}
   need capv @ 2 * max 8 max {: nc:n :}
   pv capv @ width * cells nc width * cells REG-GROW1
   nc capv ! ;

\ Room for need bytes in the scratch store pv points at, its cap in bytes at
\ capv. The common call finds room already: compare without a locals group.
: ARENA-BYTES-ENSURE ( ^^a ^n n -- )
   over over ROOM? IF 2drop drop EXIT THEN
   {: pv:^ capv:^ need:n :}
   need capv @ 2 * max 64 max {: nc:n :}
   pv capv @ nc REG-GROW1
   nc capv ! ;

: ARENA-ENTRIES-RELEASE ( ^^n ^n n -- )
   {: pv:^ capv:^ width:n :}
   pv @ capv @ width * cells ARENA-UNMAP
   0 capv ! ;

\ --- scratch spans -----------------------------------------------------------
EXPORT POINTER-STORAGE:OPTION-CELL
OPTION-CELL SCRATCH-OPEN   \ the open span's start, none outside one

;package
