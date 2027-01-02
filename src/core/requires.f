\ requires.f - the require check: a file calls its own words, the words of
\ the files it requires directly and the words of no file. A file read by a
\ require or as an entry has an id from a counter that only goes up (MINT);
\ text it includes is its own. Id 0 is no file: the records of the boot prefix
\ (the files src/habu/boot-files.f lists and those they load), the REPL's and a
\ kernel primitive's, callable from anywhere. Text a word evaluates is no
\ file's: its calls are not checked, nor is a call read while no file or id 0 is
\ current, and a require it makes grants nothing, so a verdict rests on a
\ file's own text. A record such text makes is the file's being read.
\ Under the design seal (POLICY-NDICT-CELL) a record older than the seal is the
\ seal's alone to judge, and a sealed file's own words follow the rule above.
\ A file under the policy's open root can require no file outside it, so it
\ calls those files' words with no require.
\ The image's records carry their files' ids, 1 to IMAGE-N, which the
\ build's end file states (SPAN, PERSIST); MINT goes on above them.
\
\ A record's file is the run it lies in: a run is a first record and a file id,
\ and holds the records up to the next run's first. The loader names the file
\ being read as a frame opens (CURRENT!) and closes (CLOSE-READER); STAMP
\ appends a run for the records made since the last change where the file
\ differs from the last run's, and a record at or above the stamped count is
\ the current file's. FILE-OF finds a record's run by bisection; a record below
\ every run is id 0's. Where the engine lowered its count (a build's end, a
\ replay) the stamped count and the runs follow it down.
\ The runs are one table, which the first RUN-ROOM seeds from the image's spans.
\ An out-of-memory unwind closes frames, so a close must not map: the table
\ always has room for one more run for each open reader.
\ A task reads a record's file and its path (FILE$, for the memory profiler's
\ hook) with no lock: FILE-OF acquires READING, then STAMPED, then the run
\ count, each stored by release, then reads the runs' table, which holds as many;
\ a run, an id's path entries and bytes are written once; and a table of runs or
\ paths grows into a fresh mapping and never unmaps the old.
\
\ A diagnostic spells the missing require for its reader: an engine root's file
\ by its name there where the reader has no root or its require of that name
\ selects the file the engine root's own require of it does; another file as
\ the reader's require of the file nearest it is spelled, where that spelling
\ names a directory above both and, read under the root the reader's next
\ require resolves under, still names that file, as one a SOURCE-ROOT:WITH body
\ made under another root does not, else by its canonical path where the reader
\ has no root; else either by its path from the reader's root, the one its next
\ require resolves under, through `..` where it is not below it, unless the
\ reader's root lies outside the engine root, else the working directory, and
\ the loader's search for the file's path below that directory, from the
\ reader's root, selects the file: a climb from a root inside it stays inside
\ it and holds wherever it moves. `require` reads one token, so a path with a
\ blank is spelled for `required`.
\
\ The edges, (requirer, required) pairs, are an open-addressed set of cells
\ at most half full: each pair is one key, the requirer's id above bit 32. An
\ entry per edge holds its key and, in EDGE-TEXTS, the require's spelling.
\
\ CHECK records each record it judges, with ASKS, the requires files made so
\ far, as a compile read, so a link can judge the part's calls again.
\ A type's name is judged as a call of a word of its file (CHECK-TYPE).

package REQUIRES
private

EXPORT ARENA-PAGES:ARENA-BYTES-GROW
EXPORT ARENA-PAGES:ARENA-ROOM
EXPORT BOOT:data-base
EXPORT POINTER-STORAGE:TABLE-BASE
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT POINTER-STORAGE:PERSISTED-OPTION-CELL
\ Per run, its first record above bit 32 and its file id below: records stay
\ below 2^32, as the name index's u32 slots need, and ids below 2^32, as an
\ edge's key needs (EDGE-KEY).
TABLE-BASE FILE-RUNS
SCRATCH-VARIABLE RUNS-CAP            \ in cells
SCRATCH-VARIABLE RUN-N               \ runs FILE-RUNS holds
SCRATCH-VARIABLE OPEN-N              \ readers open: OPEN-READER
SCRATCH-VARIABLE STAMPED             \ records the runs hold
SCRATCH-VARIABLE READING             \ the reader: CURRENT@
SCRATCH-VARIABLE MINTED              \ the newest id
TABLE-BASE EDGE-SET                  \ 0 for an empty cell
SCRATCH-VARIABLE EDGE-CAP            \ in cells, a power of 2
SCRATCH-VARIABLE EDGE-N
TABLE-BASE EDGE-KEYS                 \ per edge, its key
SCRATCH-VARIABLE EDGE-KEYS-CAP       \ in cells
TABLE-BASE EDGE-TEXTS                \ per edge, its spelling's, as PATHS
SCRATCH-VARIABLE EDGE-TEXTS-CAP      \ in cells
SCRATCH-VARIABLE ASKED               \ the requires files made so far (EDGE)
TABLE-BASE PATHS                     \ per id, its path's offset and length
SCRATCH-VARIABLE PATHS-CAP           \ in cells
TABLE-BASE ROOTS                     \ per id, its root's, as PATHS
SCRATCH-VARIABLE ROOTS-CAP           \ in cells
TABLE-BASE HOMES                     \ per id, its home root's, as PATHS
SCRATCH-VARIABLE HOMES-CAP           \ in cells
TABLE-BASE PATH-TEXT                 \ the paths', roots' and spellings' bytes
SCRATCH-VARIABLE PATH-TEXT-CAP       \ in cells
SCRATCH-VARIABLE PATH-TEXT-U         \ in bytes
PERSISTED-OPTION-CELL CWD-BYTES      \ the working directory (CWD!)
PERSISTED-OPTION-CELL CWD-LEN
PERSISTED-OPTION-CELL ENGINE-BYTES   \ the engine root (ENGINE!)
PERSISTED-OPTION-CELL ENGINE-LEN
PERSISTED-OPTION-CELL POLICY-BYTES   \ the policy's root (POLICY-ROOT!)
PERSISTED-OPTION-CELL POLICY-LEN
TABLE-BASE JOINED                    \ the bytes of UNDER
SCRATCH-VARIABLE JOINED-CAP          \ in bytes
TABLE-BASE NAMED-D                   \ the bytes of UNREQUIRED's d
SCRATCH-VARIABLE NAMED-D-CAP         \ in bytes
TABLE-BASE NAMED-F                   \ the bytes of UNREQUIRED's f
SCRATCH-VARIABLE NAMED-F-CAP         \ in bytes
TABLE-BASE KEPT                      \ the bytes of KEPT$
SCRATCH-VARIABLE KEPT-CAP            \ in bytes
\ The image's: PATHS for ids to IMAGE-N, then their path bytes; and SPAN-N
\ spans of records, each its first, its end and their file's id.
PERSISTED-TABLE-BASE IMAGE-PATHS
variable IMAGE-N
PERSISTED-TABLE-BASE IMAGE-SPANS
variable SPAN-N
TABLE-BASE SPANS                     \ the spans an end file states
SCRATCH-VARIABLE SPANS-CAP           \ in cells

: UNMAP-CELLS ( ^n n -- ) {: t:^ n:n :}
   t n cells ARENA-UNMAP ;

\ Grows the table at pv, capv cells, to hold need cells; it keeps its cells.
: GROW-CELLS ( ^^n ^n n -- ) {: pv:^ capv:^ need:n :}
   need capv @ <= if exit then
   need capv @ 2 * max 64 max {: cap:n :}
   pv @ capv @ cells cap cells ARENA-BYTES-GROW pv !  cap capv ! ;

\ Grows the table at pv, capv cells, to hold need cells in a fresh mapping, the
\ old one kept: a task, or the hook in this grow, reads entries written once.
: GROW-KEPT ( ^^n ^n n -- ) {: pv:^ capv:^ need:n :}
   need capv @ <= if exit then
   need capv @ 2 * max 64 max {: cap:n :}
   cap cells ARENA-ALLOC {: t:^ :}
   pv @ t capv @ ARENA-CELLS-COPY
   t pv atomic!  cap capv ! ;

: RUN-FIRST ( n -- n ) 32 rshift ;
: RUN-ID ( n -- n ) $FFFFFFFF and ;

\ How many of the first k runs in t start at or below record idx.
: RUNS-TO ( ^n n n -- n ) {: t:^ k:n idx:n :}
   0 k
   begin 2dup < while
      2dup + 1 + 1 rshift
      dup 1 - cells t + @ RUN-FIRST idx <= if rot drop swap else nip 1 - then
   repeat drop ;

\ Records from first on are file id's, unless they are already: id is the last
\ run's file, or 0 before any run.
: RUN+ ( ^n n n -- ) {: t:^ first:n id:n :}
   RUN-N @ {: k:n :}
   k 0 > if t k 1 - cells + @ RUN-ID id = if exit then then
   k 0= id 0= and if exit then
   first 32 lshift id or  t k cells + !
   k 1 + RUN-N atomic! ;

\ A task's count is the one it started with, and no rollback lowers the
\ count while a task is live: only the main thread follows a lowered count.
: STAMP-SYNC ( -- )
   data-base TASK-TCB-CELL + @ 0<> if exit then
   ndict@ {: n:n :}
   n STAMPED @ >= if exit then
   n STAMPED !
   FILE-RUNS @ RUN-N @ n 1 - RUNS-TO RUN-N ! ;

: SPAN-AT ( n -- ^n ) {: k:n :}
   IMAGE-SPANS @ k 3 * cells + ;

\ Gives span k's records, after records to end0, their runs in table t; answers
\ the end of the records they hold. A gap before the span is id 0's.
: SPAN-RUN ( ^n n n -- n ) {: t:^ k:n end0:n :}
   k SPAN-AT {: s:^ :}
   s @ {: first:n :}
   s CELL + @ {: end:n :}
   s 2 cells + @ {: id:n :}
   first end >= if end0 exit then
   first end0 > if t end0 0 RUN+ then
   t first id RUN+
   end ;

\ Seeds the fresh table with the image's spans, which ascend, at most two runs
\ each; the stamped count starts past them.
: IMAGE-RUNS ( -- )
   FILE-RUNS @ {: t:^ :}
   0 SPAN-N @ 0 ?do t i rot SPAN-RUN loop
   ndict@ min {: top:n :}
   t RUN-N @ top 1 - RUNS-TO RUN-N atomic!
   top STAMPED atomic! ;

\ Takes room for more runs, above 0, past the one each open reader's close may
\ add; the first seeds the table.
: RUN-ROOM ( n -- ) {: more:n :}
   RUNS-CAP @ 0= {: fresh:bool :}
   fresh if SPAN-N @ 2 * else RUN-N @ then {: k:n :}
   FILE-RUNS RUNS-CAP  k OPEN-N @ + more +  GROW-KEPT
   fresh if IMAGE-RUNS then ;

public

\ The id of the file that records made now are; 0 for none.
: FILE@ ( -- n ) READING atomic@ {: n:n :} n n negate max ;

private

: STAMP ( -- )
   STAMP-SYNC
   ndict@ {: n:n :}
   n STAMPED @ > if FILE-RUNS @ STAMPED @ FILE@ RUN+ then
   n STAMPED atomic! ;

\ The file of record idx in the runs; the count is read before the table that
\ holds as many.
: RUN-FILE ( n -- n ) {: idx:n :}
   RUN-N atomic@ {: n:n :}
   FILE-RUNS @ {: t:^ :}
   t n idx RUNS-TO {: k:n :}
   k 0= if 0 exit then
   t k 1 - cells + @ RUN-ID ;

\ The id of the file record idx came from.
: FILE-OF ( n -- n ) {: idx:n :}
   FILE@ {: cur:n :}
   idx STAMPED atomic@ >= if cur exit then
   idx RUN-FILE ;

: EDGE-KEY ( n n -- n ) {: from:n to:n :}
   from 32 lshift to or ;

\ Fibonacci hashing: the product's high bits pick the first cell.
: EDGE-HOME ( n n -- n ) {: key:n cap:n :}
   key $9E3779B97F4A7C15 * 32 rshift cap 1 - and ;

: EDGE-ENDS? ( ^n n n -- bool ) {: t:^ i:n key:n :}
   t i cells + @ {: v:n :}
   v 0=  v key =  or ;

\ The cell of key in the set t of cap cells, else the empty cell after its run.
: EDGE-PROBE ( ^n n n -- n ) {: t:^ cap:n key:n :}
   key cap EDGE-HOME
   begin t over key EDGE-ENDS? 0= while 1 + cap 1 - and repeat ;

: EDGE-PUT ( n ^n n -- ) {: key:n t:^ cap:n :}
   key  t  t cap key EDGE-PROBE cells +  ! ;

: EDGE-REHASH ( n -- ) {: cap:n :}
   cap cells ARENA-ALLOC {: fresh:^ :}
   EDGE-SET @ {: old:^ :}
   EDGE-CAP @ 0 ?do
      old i cells + @ dup 0 = if drop else fresh cap EDGE-PUT then
   loop
   old EDGE-CAP @ UNMAP-CELLS
   fresh EDGE-SET !  cap EDGE-CAP ! ;

: EDGE? ( n n -- bool ) {: from:n to:n :}
   EDGE-CAP @ 0= if 0 0= 0= exit then
   from to EDGE-KEY {: key:n :}
   EDGE-SET @ {: t:^ :}
   t  t EDGE-CAP @ key EDGE-PROBE cells +  @ key = ;

: TEXT! ( str n ^^n ^n -- ) {: s:str id:n t:^ cap:^ :}
   t cap id 1 + 2 * GROW-KEPT
   PATH-TEXT PATH-TEXT-CAP PATH-TEXT-U @ s STR:LEN + CELL / 1 + GROW-KEPT
   PATH-TEXT-U @ {: off:n :}
   s STR:DATA  PATH-TEXT @ BYTE-VIEW off +  s STR:LEN >span ARENA-COPY
   off t @ id 2 * cells + !
   s STR:LEN t @ id 2 * 1 + cells + !
   off s STR:LEN + PATH-TEXT-U ! ;

: IMAGE-PATH$ ( n -- str ) {: id:n :}
   IMAGE-PATHS @ {: t:^ :}
   t id 2 * cells + @ {: off:n :}
   t IMAGE-N @ 1 + 2 * cells + BYTE-VIEW off +
   t id 2 * 1 + cells + @ >str ;

: TEXT$ ( n ^n -- str ) {: id:n t:^ :}
   t id 2 * cells + @ {: off:n :}
   PATH-TEXT @ BYTE-VIEW off +  t id 2 * 1 + cells + @ >str ;

: PATH$ ( n -- str ) {: id:n :}
   id IMAGE-N @ <= if id IMAGE-PATH$ exit then
   id PATHS @ TEXT$ ;

: ROOT$ ( n -- str ) {: id:n :}
   id IMAGE-N @ <= if s" " exit then
   id ROOTS @ TEXT$ ;

: SLASH? ( n str -- bool ) {: k:n s:str :}
   k s STR:LEN >= if 0 0= 0= exit then
   s STR:DATA k + c@ PATH-SEP? ;

\ The bytes of p before its last separator past its root, else its root's bytes
\ but the last: `/a` gives none, `C:/a` gives `C:`.
: DIR$ ( str -- str ) {: p:str :}
   p PATH-ROOT-END 1 max {: low:n :}
   p STR:LEN begin 1 - dup low < over p SLASH? or until 0 max {: k:n :}
   p STR:DATA k >str ;

: PORTABLE? ( str -- bool ) {: s:str :} s PATH-ROOT-END 0= ;

: SAME-AT? ( n str str -- bool ) {: k:n a:str b:str :}
   k a STR:LEN >=  k b STR:LEN >=  or if 0 0= 0= exit then
   a STR:DATA k + c@  b STR:DATA k + c@ = ;

\ The bytes of path p, its last `/` one, that name directory r or one above it;
\ none where their roots differ.
: SHARED ( str str -- n ) {: p:str r:str :}
   0 begin dup p r SAME-AT? while 1 + repeat {: k:n :}
   k r STR:LEN =  k p SLASH?  and if k 1 + exit then
   p PATH-ROOT-END r PATH-ROOT-END max {: low:n :}
   k low < if 0 exit then
   k begin dup low > over 1 - p SLASH? 0= and while 1 - repeat ;

\ The directories of r past its first k bytes.
: UPS ( str n -- n ) {: r:str k:n :}
   k r STR:LEN >= if 0 exit then
   1  r STR:LEN k ?do i r SLASH? if 1 + then loop ;

: PAST ( str n -- str ) {: s:str k:n :}
   s STR:DATA k +  s STR:LEN k - >str ;

\ A root's cell, which include.f sets as it loads, in the boot prefix: only a
\ file it reads has an id, and only text of such a file reads a root.
: ROOT@ ( ^nullable<a> -- ^a )
   @ MATCH nullable
      none OF s" requires.f: a root is read before the loader set it" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

: CWD$ ( -- str ) CWD-BYTES ROOT@ BYTE-VIEW  CWD-LEN ROOT@ @ >str ;

\ Path t past directory d, or nothing where t is not below d.
: BELOW$ ( str str -- str ) {: t:str d:str :}
   d STR:LEN 0= if s" " exit then
   t d SHARED {: k:n :}
   d k UPS 0 > if s" " exit then
   t k PAST ;

: ENGINE$ ( -- str )
   ENGINE-LEN ROOT@ @ {: u:n :}
   u 0= if CWD$ exit then
   ENGINE-BYTES ROOT@ BYTE-VIEW u >str ;

\ The root file id's relative path is below: the engine root's own for a
\ built-in file, else the root it was minted under.
: HOME$ ( n -- str ) {: id:n :}
   id IMAGE-N @ <= if ENGINE$ exit then
   id HOMES @ TEXT$ {: h:str :}
   h STR:LEN 0= if ENGINE$ exit then
   h ;

\ Path p in directory d, a NUL after it, in the bytes of arena pair pv capv
\ until their next use.
: UNDER-IN ( str str ^^a ^n -- str ) {: d:str p:str pv:^ capv:^ :}
   d STR:LEN 1 + {: at:n :}
   at p STR:LEN + {: u:n :}
   pv capv u 1 + u 1 + ARENA-ROOM
   pv @ BYTE-VIEW {: b:^ :}
   d STR:DATA b d STR:LEN >span ARENA-COPY
   47 b d STR:LEN + c!
   p STR:DATA  b at +  p STR:LEN >span  ARENA-COPY
   0 b u + c!
   b u >str ;

: UNDER ( str str -- str ) JOINED JOINED-CAP UNDER-IN ;

\ The name a record gives file id. A portable path whose home root is the
\ engine root is itself; another, joined to its home root in the bytes of
\ arena pair pv capv, and an absolute one are named below the working
\ directory, else whole.
: NAME$ ( n ^^a ^n -- str ) {: id:n pv:^ capv:^ :}
   id PATH$ {: p:str :}
   id HOME$ {: h:str :}
   p PORTABLE? if
      h ENGINE$ STR:= if p exit then
      h p pv capv UNDER-IN
   else p then {: q:str :}
   q CWD$ BELOW$ {: b:str :}
   b STR:LEN 0= if q exit then
   b ;

: POLICY$ ( -- str ) POLICY-BYTES ROOT@ BYTE-VIEW  POLICY-LEN ROOT@ @ >str ;

create REAL-BUF PATH-CAP 1 + SCRATCH-ALLOT

\ File id's path p, a portable p's canonical under its home root where it
\ resolves.
: REAL$ ( n -- str ) {: id:n :}
   id PATH$ {: p:str :}
   p PORTABLE? 0= if p exit then
   id HOME$ p UNDER {: q:str :}
   q STR:DATA REAL-BUF PATH-CAP 1 + >span realpath {: n:n :}
   n 0 > if REAL-BUF n >str else q then ;

: OUTSIDE? ( n -- bool )
   REAL$ {: q:str :}
   POLICY$ {: r:str :}
   r  q r SHARED  UPS 0 > ;

: HOSTED? ( n n -- bool ) {: cur:n id:n :}
   data-base POLICY-REQUIRE-CELL + @ 0= if 0 0= 0= exit then
   id OUTSIDE? 0= if 0 0= 0= exit then
   cur OUTSIDE? 0= ;

EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
SRCLOC:SOURCE-CELL RESERVED-PTR-U8-CELL LOADER

\ The root a require in file id's text resolves under now.
: BASE$ ( n -- str ) {: id:n :}
   LOADER @ {: rec:^ :}
   rec NULL-PTR = if id ROOT$ exit then
   rec SRCLOC:REC-ROOTLEN + CELL-VIEW @ {: u:n :}
   u 0= if id ROOT$ exit then
   rec SRCLOC:REC-ROOT + 0 ptr-field @  u >str ;

: ENDS? ( str str -- bool ) {: s:str e:str :}
   s STR:LEN e STR:LEN - {: h:n :}
   h 0 < if 0 0= 0= exit then
   e STR:LEN 0 ?do
      i  s h PAST  e SAME-AT? 0= if 0 0= 0= unloop exit then
   loop
   0 0= ;

: EDGE-FROM ( n -- n ) cells EDGE-KEYS @ + @ 32 rshift ;
: EDGE-PATH$ ( n -- str ) cells EDGE-KEYS @ + @ $FFFFFFFF and PATH$ ;
: EDGE-TEXT$ ( n -- str ) EDGE-TEXTS @ TEXT$ ;

create NAMED-BUF PATH-CAP 1 + SCRATCH-ALLOT

\ Whether edge i's spelling, read under its requirer's root now, names its
\ file: one read under another root, as a SOURCE-ROOT:WITH body's, does not.
: NAMES? ( n -- bool ) {: i:n :}
   i EDGE-TEXT$ {: s:str :}
   s PORTABLE? 0= if 0 0= exit then
   i EDGE-FROM BASE$ {: r:str :}
   r STR:LEN 0= if 0 0= 0= exit then
   r s UNDER {: q:str :}
   q STR:DATA NAMED-BUF PATH-CAP 1 + >span realpath {: n:n :}
   n 0 > 0= if 0 0= 0= exit then
   NAMED-BUF n >str  i EDGE-PATH$  STR:= ;

\ The bytes of edge i's path that name a directory holding path t too, where
\ its spelling holds the rest and names its file now; 0 where it does not.
: COMMON ( str n -- n ) {: t:str i:n :}
   i EDGE-PATH$ {: p:str :}
   p PORTABLE? if 0 exit then
   i NAMES? 0= if 0 exit then
   p  t DIR$  SHARED {: k:n :}
   i EDGE-TEXT$  p k PAST  ENDS? if k else 0 then ;

\ The edge of file from with the most bytes in common with path t, and those.
: NEAREST ( str n -- n n ) {: t:str from:n :}
   0 0  EDGE-N @ 0 ?do
      i EDGE-FROM from = if
         t i COMMON  2dup < if nip nip i swap else drop then
      then
   loop ;

\ Path t spelled as file from's require nearest it, or nothing.
: ALIKE ( str n -- str ) {: t:str from:n :}
   t PORTABLE? if s" " exit then
   t from NEAREST {: i:n k:n :}
   k 0= if s" " exit then
   i EDGE-TEXT$ {: s:str :}
   s STR:LEN  i EDGE-PATH$ k PAST STR:LEN  - {: h:n :}
   h 0= if t k PAST exit then
   s STR:DATA h 1 - >str  t k PAST  UNDER ;

public

\ The loader's search, loaded later: the file a require of spelling s under root
\ r selects, and whether one was, until the loader next resolves a path.
defer SELECTED ( str str -- str bool )

private

\ Whether a require of spelling s, made under root r, selects file t.
: FINDS? ( str str str -- bool ) {: t:str s:str r:str :}
   r s SELECTED {: f:str found:bool :}
   found  f t STR:=  and ;

\ A copy of s, until the next.
: KEPT$ ( str -- str ) {: s:str :}
   s STR:LEN 1 + {: u:n :}
   KEPT KEPT-CAP u u ARENA-ROOM
   KEPT @ BYTE-VIEW {: b:^ :}
   s STR:DATA b s STR:LEN >span ARENA-COPY
   b s STR:LEN >str ;

\ File id's path p; for a portable p, p under its home root unless a require of
\ p under root r selects what its home root's own does, both answers canonical.
: FROM-ROOT ( n str -- str ) {: id:n r:str :}
   id PATH$ {: p:str :}
   p PORTABLE? 0= if p exit then
   id HOME$ p SELECTED {: e:str found:bool :}
   \ Kept, as the second search reuses the bytes of the first's answer.
   found if e KEPT$ p r FINDS? if p exit then then
   id HOME$ p UNDER ;

\ Whether directory r is directory d or below it.
: WITHIN? ( str str -- bool ) {: r:str d:str :}
   r d STR:=  r d BELOW$ STR:LEN 0 >  or ;

\ Path t past directory d, where root r lies outside d and a require of that
\ spelling under r finds t; nothing otherwise.
: LATER-IN$ ( str str str -- str ) {: t:str d:str r:str :}
   r d WITHIN? if s" " exit then
   t d BELOW$ {: b:str :}
   b STR:LEN 0= if b exit then
   t b r FINDS? if b exit then
   s" " ;

: LATER$ ( str str -- str ) {: t:str r:str :}
   t ENGINE$ r LATER-IN$ {: e:str :}
   e STR:LEN 0 > if e exit then
   t CWD$ r LATER-IN$ ;

\ The path by which file from requires file to: `..` n times, then the rest;
\ where n is not 0, LATER$'s spelling of to, where it has one.
: SPELLED ( n n -- n str ) {: to:n from:n :}
   to PATH$ {: t:str :}
   t from ALIKE {: s:str :}
   s STR:LEN 0 > if 0 s exit then
   from BASE$ {: r:str :}
   r STR:LEN 0= if 0 t exit then
   to r FROM-ROOT {: p:str :}
   p PORTABLE? if 0 p exit then
   p r SHARED {: k:n :}
   r k UPS {: ups:n :}
   ups 0 > if p r LATER$ else s" " then {: l:str :}
   l STR:LEN 0 > if 0 l exit then
   ups  p k PAST ;

: BLANK? ( str -- bool ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ 33 < if 0 0= unloop exit then
   loop
   0 0= 0= ;

: TICKS ( str -- )
   96 REJECTION:EMIT1  REJECTION:EMIT-STR  96 REJECTION:EMIT1 ;

: EMIT-UPS ( n -- )
   0 ?do s" ../" REJECTION:EMIT-STR loop ;

\ s as the text of an escaped string literal.
: EMIT-ESCAPED ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@
      dup 34 = over 92 = or if 92 REJECTION:EMIT1 then
      dup 34 = if drop 113 >U8 then REJECTION:EMIT1
   loop ;

\ Writes the require of SPELLED's answer: n `..`, then s.
: REQUIRE-LINE ( n str -- ) {: ups:n s:str :}
   96 REJECTION:EMIT1
   s BLANK? if
      s\" s\\\q " REJECTION:EMIT-STR  ups EMIT-UPS  s EMIT-ESCAPED
      s\" \q required" REJECTION:EMIT-STR
   else
      s" require " REJECTION:EMIT-STR  ups EMIT-UPS  s REJECTION:EMIT-STR
   then
   96 REJECTION:EMIT1 ;

\ The token t calls a word of file id, which the current file does not
\ require.
: UNREQUIRED ( str n -- ) {: t:str id:n :}
   READING @ {: cur:n :}
   id NAMED-D NAMED-D-CAP NAME$ {: d:str :}
   cur NAMED-F NAMED-F-CAP NAME$ {: f:str :}
   \ Spelled before OPEN, as SPELLED's search may build a record; the REJECTION
   \ words after it move neither the paths nor UNDER's bytes it is in.
   id cur SPELLED {: ups:n s:str :}
   s" E-UNREQUIRED" REJECTION:OPEN
   t TICKS  s"  is defined in " REJECTION:EMIT-STR  d TICKS
   s" , which " REJECTION:EMIT-STR  f TICKS
   s"  does not require" REJECTION:EMIT-STR
   t REJECTION:AT  s" defined in " REJECTION:EMIT-STR  d TICKS
   s" expected" REJECTION:NOTE
   ups s REQUIRE-LINE  s"  in " REJECTION:EMIT-STR  f TICKS
   s" found" REJECTION:NOTE
   s" no such require; one made by another file does not count" REJECTION:EMIT-STR
   REJECTION:HELP
   s" add " REJECTION:EMIT-STR  ups s REQUIRE-LINE
   s"  to " REJECTION:EMIT-STR  f TICKS
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Whether the current file may call a word of file id.
: CALLABLE? ( n -- bool ) {: id:n :}
   READING @ {: cur:n :}
   cur 0 <=  id 0=  or  id cur =  or if 0 0= exit then
   cur id EDGE? if 0 0= exit then
   cur id HOSTED? ;

public

\ A new file id. Its file is at canonical path p. An absolute p's own
\ requires resolve under root; a portable p, with no root, is below
\ root, and its own requires resolve under the engine root's.
: MINT ( str str -- n ) {: p:str root:str :}
   MINTED @ IMAGE-N @ max 1 + {: id:n :}
   p id PATHS PATHS-CAP TEXT!
   p PORTABLE? if
      s" " id ROOTS ROOTS-CAP TEXT!
      root id HOMES HOMES-CAP TEXT!
   else
      root id ROOTS ROOTS-CAP TEXT!
      s" " id HOMES HOMES-CAP TEXT!
   then
   id MINTED !
   id ;

\ The working directory is the u@ bytes at a, none until the loader asks for it.
: CWD! ( ^u8 ^n -- ) {: a:^ u:^ :}
   a CELL-VIEW NULLABLE:SOME CWD-BYTES !  u NULLABLE:SOME CWD-LEN ! ;

\ The engine root is the u@ bytes at a, or the working directory while u@ is 0.
: ENGINE! ( ^u8 ^n -- ) {: a:^ u:^ :}
   a CELL-VIEW NULLABLE:SOME ENGINE-BYTES !  u NULLABLE:SOME ENGINE-LEN ! ;

\ The policy's root, while one is open, is the u@ bytes at a.
: POLICY-ROOT! ( ^u8 ^n -- ) {: a:^ u:^ :}
   a CELL-VIEW NULLABLE:SOME POLICY-BYTES !  u NULLABLE:SOME POLICY-LEN ! ;

\ The reader: the id of the file whose text is read, negated while the text is
\ what a word of it evaluates; 0 for no file.
: CURRENT@ ( -- n ) READING @ ;

\ The reader is now n: the records made so far are the last one's file's.
: CURRENT! ( n -- ) 1 RUN-ROOM STAMP READING atomic! ;

private

\ Opens a reader: the one its close makes current again, with room for a run
\ CURRENT! adds and the one the close may.
: OPEN-READER ( -- n )
   2 RUN-ROOM  OPEN-N @ 1 + OPEN-N !  READING @ ;

\ Closes the newest reader OPEN-READER opened, which answered n; maps nothing.
: CLOSE-READER ( n -- )
   STAMP READING atomic!  OPEN-N @ 1 - OPEN-N ! ;

public

\ Runs q, which reads text a word evaluates, then the reader it found, on a
\ throw too.
: AS-TEXT ( [ -- ] -- ) {: q :}
   READING @ {: was:n :}
   FILE@ negate READING !
   q catch {: rc:n :}
   was READING !  rc 0 <> if rc throw then ;

\ Runs q with reader n current, then the one it found, on a throw too: text an
\ `include` in q reads is n's.
: WITH-FILE ( n [ -- ] -- ) {: id:n q :}
   OPEN-READER {: was:n :}
   id CURRENT!
   q catch {: rc:n :}
   was CLOSE-READER  rc 0 <> if rc throw then ;

\ The requires the text of any file made so far.
: ASKS ( -- n ) ASKED @ ;

\ The current file's text requires, as it spells it, file id; text of no file
\ grants nothing.
: EDGE ( str n -- ) {: s:str to:n :}
   READING @ {: from:n :}
   from 0 <= if exit then
   ASKED @ 1 + ASKED !
   to 0=  from to = or if exit then
   from to EDGE-KEY {: key:n :}
   EDGE-N @ 1 + 2 * EDGE-CAP @ > if EDGE-CAP @ 2 * 1024 max EDGE-REHASH then
   EDGE-SET @ {: t:^ :}
   t  t EDGE-CAP @ key EDGE-PROBE cells +  {: at:^ :}
   at @ key = if exit then
   key at !
   EDGE-N @ {: n:n :}
   EDGE-KEYS EDGE-KEYS-CAP n 1 + GROW-CELLS
   key  EDGE-KEYS @ n cells + !
   s n EDGE-TEXTS EDGE-TEXTS-CAP TEXT!
   n 1 + EDGE-N ! ;

\ The id of the file dictionary record idx came from.
: RECORD-FILE ( n -- n )
   STAMP-SYNC FILE-OF ;

private

\ Record ord's file: the root to join it to, if any, and the path; both empty
\ for a record of the image or of no file.
: FILE$ ( n -- str str ) {: ord:n :}
   ord RECORD-FILE {: id:n :}
   id IMAGE-N @ <= if s" " s" " exit then
   id PATH$ {: p:str :}
   p PORTABLE? 0= if s" " p exit then
   id HOME$ {: h:str :}
   h ENGINE$ STR:= if s" " p exit then
   h p ;

public

\ The design seal: 0 while unsealed, else the record count when it sealed.
: SEAL@ ( -- n ) data-base POLICY-NDICT-CELL + @ ;

\ Whether the current file may call the record at dictionary index idx; a
\ negative idx is no record's, and is below the seal's count.
: ALLOWED? ( n -- bool ) {: idx:n :}
   idx SEAL@ < if 0 0= exit then
   idx RECORD-FILE CALLABLE? ;

\ Rejects the token t, bound to the record at dictionary index idx, unless
\ the current file may call it.
: CHECK ( str n -- ) {: t:str idx:n :}
   READING @ 0 <= if exit then
   idx ASKED @ COMPILE-READS:CALL+
   idx ALLOWED? if exit then
   t idx RECORD-FILE UNREQUIRED ;

\ Rejects the token t, bound to a declaration of file id n, unless the current
\ file may call it.
: CHECK-FILE ( str n -- ) {: t:str id:n :}
   id CALLABLE? if exit then
   t id UNREQUIRED ;

\ Rejects type name t unless this file may call its file's words, by entry
\ e - 1 (a link judges the read again) or file id; 0 0 and a pre-seal stamp pass.
: CHECK-TYPE ( str n n n -- ) {: t:str e:n id:n seal:n :}
   e 0 <> if t e 1 - CHECK exit then
   SEAL@ {: now:n :}
   now 0 <>  seal now <> and if exit then
   t id CHECK-FILE ;

\ The image's records [first, end) are file id's: a build's end file states
\ each run of one file's records.
: SPAN ( n n n -- ) {: first:n end:n id:n :}
   SPANS SPANS-CAP SPAN-N @ 1 + 3 * GROW-CELLS
   SPAN-N @ 3 * cells SPANS @ + {: s:^ :}
   first s !  end s CELL + !  id s 2 cells + !
   SPAN-N @ 1 + SPAN-N ! ;

\ A build's end file keeps the ids it minted, with their paths, and the spans
\ it stated where the image keeps DATA.
: PERSIST ( -- )
   MINTED @ 1 + 2 * {: ps:n :}
   align here CELL-VIEW {: t:^ :}
   ps cells PATH-TEXT-U @ + allot
   PATHS @ t ps ARENA-CELLS-COPY
   PATH-TEXT @ BYTE-VIEW
   t ps cells + BYTE-VIEW  PATH-TEXT-U @ >span  ARENA-COPY
   t IMAGE-PATHS !  MINTED @ IMAGE-N !
   align here CELL-VIEW {: s:^ :}
   SPAN-N @ 3 * {: cs:n :}
   cs cells allot
   SPANS @ s cs ARENA-CELLS-COPY
   s IMAGE-SPANS ! ;

;package
