\ mark.f - declares its own FIRST, then count.f's SPARE, then its own SECOND, so
\ the build's cell entries hold an earlier file's cell between two of this
\ file's: a warm build's program must not depend on the order cells were marked.
\ RUN, the entry of build.f's second program, runs the xts in all three. pad.f
\ also defines a FIRST. NOW is immediate and the file seals its package, so the
\ object carries both flags. Loaded after count.f.

package FILE-OBJECTS-MARK
private
EXPORT BOOT:xt!
CAST: XT ( n -- [ -- ] )
: NOTHING ( -- ) ;
: NOW ( -- ) ; immediate
defer FIRST ( -- )
' NOTHING FILE-OBJECTS-COUNT:SPARE xt!
defer SECOND ( -- )
: KEEP ( -- ) ['] NOTHING is FIRST  ['] NOTHING is SECOND ;
KEEP
public
: RUN ( -- ) FIRST  FILE-OBJECTS-COUNT:SPARE @ XT execute  SECOND  ." marked" cr ;
seal-package
;package
