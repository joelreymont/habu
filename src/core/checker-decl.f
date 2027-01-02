\ checker-decl.f - CHECKER-DECL owns a declaration outcome: kept, quiet,
\ or rejected. Treating quiet as kept would store a type the signature
\ has not resolved.

\ A declaration's outcome: stored, left unstored with its type unresolved and
\ no record, or rejected with its record written.
package CHECKER-DECL
public
0 constant KEPT
1 constant QUIET
2 constant REJECTED
;package
