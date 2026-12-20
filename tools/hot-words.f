\ hot-words.f - makes src/habu/hot-words.txt, the words an engine link lays
\ first, from the engine's map and tools/build-profile.f JSON reports.
\ Run: bin/hb --load tools/hot-words.f -- <engine>.map <out> <report.json>...
\ A report row names an engine word when a named word or alias row of the map
\ whose code lies in a source file (the link cannot lay the kernel's) has the
\ name the profiler gives it: PKG:NAME for a word in a package's public or
\ private wordlist, PKG the first namespace row holding that wid (a
\ part's row is named with its parent, CHECK:CAST-ERROR:DECLARE), else the
\ bare name; a row of code the profiled build compiled itself has none. For
\ each report the rows of one name are one word, their exclusive samples summed;
\ ranked by samples, most first, then by name, the fewest words from the top
\ holding SHARE percent of the report's engine-word samples are kept. <out>
\ is the union over the reports, one name per line in byte order, so a word
\ of no package is its bare name and a word with no sample is never in it.
\ The list serves the Zen load, so it is made from a profile of building Zen
\ alone: one with a self-build's profile added lowered the Zen load's cycles
\ less on every pad layout. Remade from the tree's root with its own engine,
\ the profile a cold build under a fresh HABU_OUT:
\   (in a Zen checkout) <tree>/bin/hb --load <tree>/tools/build-profile.f \
\     -- src/server/server.f <out> <text> <zen.json>
\   bin/hb --load tools/hot-words.f -- bin/hb.map src/habu/hot-words.txt \
\     <zen.json>
require src/lib/string.f
require src/lib/adt/option.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/map-core.f
require src/lib/map.f
require src/lib/sort.f
require src/lib/json.f
require src/lib/json/value.f
require src/core/exit-status.f
require tools/image-names.f

package HOT-WORDS
private

99 constant SHARE      \ percent of a report's engine-word samples kept

STRUCTURE named DERIVE addr FIELD name str ;STRUCTURE
STRUCTURE row DERIVE addr FIELD name str FIELD excl n ;STRUCTURE

TYPED-VARIABLE AR ^ARENA:arena       \ holds every vector, map and name
TYPED-VARIABLE ENGINE ^n             \ the profiler's names of engine words
TYPED-VARIABLE SEEN ^n               \ a report's names, each its ROWS index
TYPED-VARIABLE ROWS ^VEC:vector<row>
TYPED-VARIABLE ORDER ^VEC:vector<n>
TYPED-VARIABLE CHOSEN ^n             \ the list's names
TYPED-VARIABLE LIST ^VEC:vector<named>
variable TOTAL                       \ a report's engine-word samples

: USAGE ( -- )
   s" usage: bin/hb --load tools/hot-words.f -- <engine>.map <out> <report.json>..."
   EXIT-STATUS:USAGE die ;

: BAD-MAP ( -- )
   s" hot-words: the map is not a habu-names 1 map" EXIT-STATUS:DATAERR die ;

: NO-FILE ( str -- )
   2 s" hot-words: no file " write drop  EXIT-STATUS:NOINPUT die ;

: ALLOCATOR ( -- ^ALLOC:allocator ) AR @ ARENA:ALLOCATOR ;

\ A file's bytes, which the arena holds.
: READ ( str -- str )
   {: path:str :}
   ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   path v FS:READ-FILE+ 0= if path NO-FILE then
   v VEC:BYTES ;

\ The name the profiler gives a word of package pkg, empty for none.
: KEY ( str str -- str )
   {: pkg:str name:str :}
   pkg STR:LEN 0= if name exit then
   SB-RESET pkg SB-APPEND s" :" SB-APPEND name SB-APPEND
   SB$ AR @ ARENA:COPY ;

: WORD+ ( str str str -- )
   {: pkg:str name:str src:str :}
   src s" -" STR:= if exit then
   pkg name KEY {: k:str :}
   ENGINE ALLOCATOR MAP:ROOM
   0 ENGINE @ k MAP:SET ;

\ The engine's path: the map's, less its .map.
: ENGINE$ ( str -- str )
   {: map:str :}
   map s" .map" STR:ENDS-WITH? 0= if USAGE then
   map STR:DATA  map STR:LEN 4 - >str ;

: LOAD-MAP ( str -- )
   {: map:str :}
   map FS:FILE? 0= if map NO-FILE then
   map ENGINE$ IMAGE-NAMES:LOAD
   IMAGE-NAMES:IMAGE-HASH$ STR:LEN 0= if BAD-MAP then
   [: WORD+ ;] IMAGE-NAMES:EACH-NAMED
   ENGINE @ NULL-PTR = if BAD-MAP then ;

: ROW ( n -- ^row ) ROWS @ swap VEC:AT ;

\ A report name's ROWS index, -1 for none yet.
: SEEN-AT ( str -- n )
   {: name:str :}
   SEEN @ NULL-PTR = if -1 exit then
   SEEN @ name MAP:GET MATCH option none OF -1 ENDOF some OF ENDOF ;MATCH ;

: NEW-ROW ( n str -- )
   {: excl:n name:str :}
   ROWS @ VEC:COUNT {: k:n :}
   name AR @ ARENA:COPY {: kept:str :}
   ROWS @ VEC:PUSH {: r:^ :}
   kept r ROW-NAME !  excl r ROW-EXCL !
   SEEN ALLOCATOR MAP:ROOM
   k SEEN @ kept MAP:SET ;

\ A report row's samples, added to its name's word when it is the engine's.
: TAKE ( n str -- )
   {: excl:n name:str :}
   excl 0=  ENGINE @ name MAP:HAS? 0=  or if exit then
   excl TOTAL +!
   name SEEN-AT {: k:n :}
   k 0 < if excl name NEW-ROW exit then
   excl k ROW ROW-EXCL +! ;

: ROW+ ( JSON:value -- )
   {: r :}
   r s" excl" JSON:GET JSON:>N {: excl:n :}
   r s" word" JSON:GET [: excl swap TAKE ;] JSON:WITH-STRING ;

: BEFORE? ( n n -- bool )
   {: i:n j:n :}
   i ROW ROW-EXCL @  j ROW ROW-EXCL @ {: x:n y:n :}
   x y <> if x y > exit then
   i ROW ROW-NAME @  j ROW ROW-NAME @  STR:< ;

: RANK ( -- )
   ALLOCATOR 0 [type] n VEC:NEW ORDER !
   ROWS @ VEC:COUNT {: k:n :}
   k 0 ?do i ORDER @ VEC:PUSH ! loop
   k 0 > if ORDER @ 0 VEC:AT k [: BEFORE? ;] SORT:SORT! then ;

: KEEP ( str -- )
   {: name:str :}
   CHOSEN @ NULL-PTR <> if CHOSEN @ name MAP:HAS? if exit then then
   CHOSEN ALLOCATOR MAP:ROOM
   0 CHOSEN @ name MAP:SET
   name LIST @ VEC:PUSH NAMED-NAME ! ;

\ The fewest words from the top holding SHARE percent of TOTAL.
: SELECT ( -- )
   0 ORDER @ VEC:COUNT 0 ?do
      dup 100 * TOTAL @ SHARE * >= if leave then
      ORDER @ i VEC:AT @ ROW {: r:^ :}
      r ROW-NAME @ KEEP
      r ROW-EXCL @ +
   loop drop ;

: REPORT ( str -- )
   READ JSON:PARSE {: doc :}
   0 TOTAL !
   NULL-PTR SEEN !
   ALLOCATOR 0 [type] row VEC:NEW ROWS !
   doc s" rows" JSON:GET [: ROW+ ;] JSON:EACH
   RANK SELECT ;

: LIST-NAME ( n -- str ) LIST @ swap VEC:AT NAMED-NAME @ ;

: NAME-BEFORE? ( n n -- bool ) LIST-NAME swap LIST-NAME swap STR:< ;

\ The list's names in byte order, one per line.
: TEXT ( -- str )
   ALLOCATOR 0 [type] n VEC:NEW {: order:^ :}
   LIST @ VEC:COUNT {: k:n :}
   k 0 ?do i order VEC:PUSH ! loop
   k 0 > if
      order 0 VEC:AT k [: NAME-BEFORE? ;] SORT:SORT!
   then
   ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   k 0 ?do
      order i VEC:AT @ LIST-NAME out VEC:APPEND
      s\" \n" out VEC:APPEND
   loop
   out VEC:BYTES ;

public
: MAIN ( -- )
   SCRIPT-ARGC 3 < if USAGE then
   ARENA:NEW AR !
   ALLOCATOR 0 [type] named VEC:NEW LIST !
   0 SCRIPT-ARGV$ LOAD-MAP
   SCRIPT-ARGC 2 ?do i SCRIPT-ARGV$ REPORT loop
   1 SCRIPT-ARGV$ TEXT FS:ATOMIC-WRITE-FILE
   AR @ ARENA:RELEASE ;
;package

HOT-WORDS:MAIN
