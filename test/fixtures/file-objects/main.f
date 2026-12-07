\ main.f - the program's entry, RUN. Its top level stores a quotation into its
\ own cell and 5 into count.f's counter; RUN bumps twice, to 7, prints Hi when
\ the count is 7 and ok when DOUBLE agrees. AT-EDGE answers shape.f's EDGE,
\ which build.f's cell parts from main.f's data. The top level also lays a data
\ cell naming its own OWN, one naming count.f's TALLY, a scratch cell and a data
\ cell holding 0, through pointer-storage.f's definers, which build.f loads
\ before it; COLORS holds three strings. HI-TEXT's literal has the bytes of a
\ facts text the build's first file lays, so it names that text in that file's
\ span.

package FILE-OBJECTS-MAIN
private
defer Q ( -- )
: SET-Q ( -- ) [: FILE-OBJECTS-COUNT:BUMP ;] is Q ;
SET-Q
5 FILE-OBJECTS-COUNT:TALLY !
variable OWN
PERSISTED-PTR-VARIABLE TO-OWN  OWN TO-OWN !
PERSISTED-PTR-VARIABLE TO-TALLY  FILE-OBJECTS-COUNT:TALLY TO-TALLY !
SCRATCH-VARIABLE SCRATCH  7 SCRATCH !
PERSISTED-PTR-VARIABLE NOWHERE
: COLORS ( -- ) s" red" type  s" green" type  s" blue" type ;
: AT-EDGE ( -- ^u8 ) FILE-OBJECTS-SHAPE:EDGE ;
public
: HI-TEXT ( -- str ) s" ( -- ) " ;
: RUN ( -- )
   FILE-OBJECTS-SHAPE:BUMP  Q
   FILE-OBJECTS-COUNT:TALLY @ 7 = if FILE-OBJECTS-COUNT:HI then
   21 FILE-OBJECTS-SHAPE:DOUBLE 42 = if ." ok" cr then ;
;package
