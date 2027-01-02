\ include.f: checked source loading. SOURCE-ROOT resolves paths against the owner
\ root, REQUIRE-REG records loaded files, the event log feeds a discovery pass,
\ and the frames hold each open file. `include` only composes source; package
\ reopening owns shared namespace.
\
\ The engine's own source root: the working directory when it carries the
\ engine's first entry; else the executable's tree when that does (`%`, two
\ levels above <tree>/bin/hb); else the working directory. The working
\ directory comes first because a stdin session's requires search it before
\ the root and only the root's physical copy of an entry is frozen: with `%`
\ first, a copied tree there would load as application source.
\ Derived on first need from the executable's path and realpath, not through
\ SOURCE-INPUT: it is a fact of this process. Deriving touches only JOIN, WORK,
\ Z and CANON scratch, so NORMAL-BUF and CANDIDATE-BUF survive.

package LOADER

private

create INCLUDE-PATH PATH-CAP 1 + allot

;package

package REQUIRE-REG
private
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT POINTER-STORAGE:PTR-TABLE-BASE
EXPORT POINTER-STORAGE:TABLE-BASE

\ A DATA block of (offset, length, file id) triples followed by path bytes,
\ read only below PREFIX-N.
PERSISTED-TABLE-BASE FROZEN
\ One movable mapping: entry i's path pointer, ENTRY-CAP cells on (ENTRY-LENS) its
\ length, ENTRY-CAP further (ENTRY-IDS) its file id; path chunks never move.
PTR-TABLE-BASE ENTRIES
TABLE-BASE ENTRY-LENS
TABLE-BASE ENTRY-IDS
variable ENTRY-CAP
\ The newest path chunk, none before the first.
TYPED-VARIABLE CHUNK nullable<n>
variable PREFIX-N

;package

package LOADER

variable INCLUDE-PATH-U

: INCLUDE-FALSE ( -- bool )
   0 0= 0= ;

: INCLUDE-TRUE ( -- bool )
   0 0= ;

;package

package REQUIRE-REG
EXPORT LOADER:INCLUDE-FALSE
EXPORT LOADER:INCLUDE-TRUE

variable REQUIRE-N
variable REQUIRE-BOOT-N
variable REQUIRE-BOOT-V
variable REQUIRE-BASE
variable REQUIRE-SAVE-N
variable REQUIRE-SAVE-BASE

-1 REQUIRE-SAVE-N !                                \ no snapshot in effect

public

\ An end.f written by an hb older than this include.f calls this; nothing reads what it sets.
: BOOT-OPEN ( -- )
   INCLUDE-TRUE REQUIRE-BOOT-V ! ;

private

\ The engine's entries are the first PREFIX-N, the block PERSIST lays from its
\ build's end file; every later entry is one this process loaded.
: REQUIRE-BOOT-LIMIT ( -- n )
   PREFIX-N @ ;

;package

\ An invocation that owns source bytes supplies both filesystem answers through
\ this loader-local pair. A newly source-loaded target gets its own pair, so its
\ require registry and source frames remain independent of the retained host.
package SOURCE-INPUT
private
EXPORT ARENA-PAGES:ARENA-ROOM
EXPORT CHECK:CHAIN-ADD
EXPORT CHECK:CHAIN-AT
EXPORT CHECK:CHAIN-CLEAR
EXPORT CHECK:CHAIN-FIRST
EXPORT CHECK:CHAIN-HASH
EXPORT CHECK:CHAIN-NEXT
EXPORT LOADER:INCLUDE-FALSE
EXPORT LOADER:INCLUDE-TRUE
EXPORT POINTER-STORAGE:TABLE-BASE

TYPED-VARIABLE CANON-XT [ str -- str bool ]
TYPED-VARIABLE READ-XT [ str -- str ]

\ realpath's found answer for a request under a root, until the canon is replaced:
\ a chained entry each, its root, request and path bytes in turn in KEPT at its offset.
TABLE-BASE FOUND-P  SCRATCH-VARIABLE FOUND-CAP  SCRATCH-VARIABLE FOUND-N
TABLE-BASE KEPT-P   SCRATCH-VARIABLE KEPT-CAP   SCRATCH-VARIABLE KEPT-N
7 constant FOUND-WIDTH
: FOUND ( -- ^^n ^n ^n n ) FOUND-P FOUND-CAP FOUND-N FOUND-WIDTH ;
: FOUND-CELL ( n n -- ^n ) swap FOUND-P FOUND-WIDTH CHAIN-AT swap cells + ;
: FOUND-OFF ( n -- ^n ) 3 FOUND-CELL ;
: FOUND-ROOT-U ( n -- ^n ) 4 FOUND-CELL ;
: FOUND-REQ-U ( n -- ^n ) 5 FOUND-CELL ;
: FOUND-PATH-U ( n -- ^n ) 6 FOUND-CELL ;
: KEPT ( -- ^u8 ) KEPT-P @ ;

: FOUND-HASH ( str str -- n ) {: root:str req:str :}
   FNV:BASIS root FNV:BYTES 0 FNV:STEP req FNV:BYTES ;

: FOUND-ROOT$ ( n -- str ) {: e:n :}
   KEPT e FOUND-OFF @ +  e FOUND-ROOT-U @ >str ;

: FOUND-REQ$ ( n -- str ) {: e:n :}
   KEPT e FOUND-OFF @ + e FOUND-ROOT-U @ +  e FOUND-REQ-U @ >str ;

: FOUND-PATH$ ( n -- str ) {: e:n :}
   KEPT e FOUND-OFF @ + e FOUND-ROOT-U @ + e FOUND-REQ-U @ +  e FOUND-PATH-U @ >str ;

: FOUND-SAME? ( n n str str -- bool ) {: e:n h:n root:str req:str :}
   e CHAIN-HASH FOUND-CELL @ h = 0= if INCLUDE-FALSE exit then
   e FOUND-ROOT$ root STR:= 0= if INCLUDE-FALSE exit then
   e FOUND-REQ$ req STR:= ;

\ The path kept for req under root and true, else false; it lasts until the
\ next FOUND-KEEP or FOUND-CLEAR.
: FOUND-FIND ( str str -- str bool ) {: root:str req:str :}
   FOUND-N @ 0= if s" " INCLUDE-FALSE exit then
   root req FOUND-HASH {: h:n :}
   h FOUND CHAIN-FIRST
   begin dup 0 <> while
      1 -
      dup h root req FOUND-SAME? if FOUND-PATH$ INCLUDE-TRUE exit then
      CHAIN-NEXT FOUND-CELL @
   repeat
   drop s" " INCLUDE-FALSE ;

: FOUND-KEEP ( str str str -- ) {: root:str req:str path:str :}
   KEPT-N @ {: at:n :}
   root STR:LEN req STR:LEN + path STR:LEN + {: u:n :}
   KEPT-P KEPT-CAP $1000 at u + ARENA-ROOM
   root STR:DATA  KEPT at +  root STR:LEN BYTE-COPY
   req STR:DATA  KEPT at + root STR:LEN +  req STR:LEN BYTE-COPY
   path STR:DATA  KEPT at + root STR:LEN + req STR:LEN +  path STR:LEN BYTE-COPY
   at u + KEPT-N !
   root req FOUND-HASH FOUND CHAIN-ADD {: e:n :}
   at e FOUND-OFF !
   root STR:LEN e FOUND-ROOT-U !
   req STR:LEN e FOUND-REQ-U !
   path STR:LEN e FOUND-PATH-U ! ;

\ The length of the identity bytes that start a SOURCE-ROOT:REAL! record's
\ answer, before its fd.
12 constant ID-BYTES

\ Drops every entry, closing each held directory: a SOURCE-ROOT:REAL! record,
\ the empty request with an id of ID-BYTES identity bytes and its fd, while it
\ is the one FOUND-FIND answers; one shadowed had its fd closed when it was
\ dropped.
: FOUND-CLEAR ( -- )
   FOUND-N @ 0 ?do
      i FOUND-REQ-U @ 0=  i FOUND-PATH-U @ ID-BYTES CELL + =  and if
         i FOUND-ROOT$ s" " FOUND-FIND drop STR:DATA  i FOUND-PATH$ STR:DATA = if
            i FOUND-PATH$ STR:DATA ID-BYTES + cell-view @ close
         then
      then
   loop
   FOUND CHAIN-CLEAR  0 KEPT-N ! ;

public

: CANON ( str -- str bool ) CANON-XT @ execute ;
: READ ( str -- str ) READ-XT @ execute ;

: USE ( [ str -- str bool ] [ str -- str ] -- )
   {: canon read :}
   FOUND-CLEAR
   canon CANON-XT !
   read READ-XT ! ;

: WITH ( [ str -- str bool ] [ str -- str ] [ -- ] -- )
   {: canon read action :}
   CANON-XT @ READ-XT @ {: old-canon old-read :}
   canon read USE
   action catch {: rc:n :}
   old-canon old-read USE
   rc 0 <> if rc throw then ;

;package

package LOADER

: TOKEN-SPELLS? ( str -- bool )
   INCLUDE-FALSE SRCLOC:SPELLED nip ;

\ The place of a record of loader word w, given the path a u: the source a u
\ stands for, else the token the engine read last where it spells w, which it
\ does only when source calls w directly: called from a definition at run
\ time, that token is another word. Else no place, empty.
: LOADER-PLACE$ ( str str -- str ) {: w:str s:str :}
   s SRCLOC:ORIGIN$ {: t:str :}
   t STR:LEN 0<> if t exit then
   w TOKEN-SPELLS? if SRCLOC:TOKEN$ >str exit then
   s" " ;

\ Places the record of word w, given the path a u, and opens its label, true;
\ the caller writes the rest, which reads after the path or after "that". With
\ no place the record has no label, false.
: LOADER-PATH-AT ( str str -- bool ) {: w:str s:str :}
   w s LOADER-PLACE$ {: t:str :}
   t STR:LEN 0= if 0 0= 0= exit then
   t REJECTION:AT
   s SRCLOC:ORIGIN$ STR:LEN 0= if
      s" passes a path that " REJECTION:EMIT-STR
   then
   0 0= ;

\ Word w's record for the path a u, kind E-PATH-NUL or E-PATH-RANGE: len is the
\ length given, unread when resolved is set because only the path a u resolves
\ to is over cap. Empty w names no word.
: LOADER-PATH-RECORD ( str str n n bool n -- )
   {: w:str s:str kind:n len:n resolved:bool cap:n :}
   w INCLUDE-FALSE SRCLOC:SPELLED drop {: name:str :}
   kind E-PATH-NUL = if
      s" E-PATH-NUL" REJECTION:OPEN
      w STR:LEN 0= if
         s" a path holds a NUL byte" REJECTION:EMIT-STR
      else
         96 REJECTION:EMIT1  name REJECTION:EMIT-STR
         s" ` got a path with a NUL byte" REJECTION:EMIT-STR
      then
      s" , which no file name holds" REJECTION:EMIT-STR
   else
      resolved if
         name cap REJECTION:PATH-RESOLVED-RANGE
      else
         name len cap REJECTION:PATH-RANGE
      then
   then
   w s LOADER-PATH-AT if
      kind E-PATH-NUL = if
         s" holds a NUL byte"
      else
         resolved if
            s" is too long once resolved"
         else
            len 0= if s" is empty" else s" is too long" then
         then
      then REJECTION:EMIT-STR
   then
   REJECTION:HELP
   kind E-PATH-NUL = if
      s" remove the NUL byte from the path" REJECTION:EMIT-STR
   else
      s" pass a path of 1 to " REJECTION:EMIT-STR
      cap REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
   then ;

\ Stops with word w's record for the path a u it cannot take.
: LOADER-PATH-STOP ( str str n n bool -- )
   PATH-CAP LOADER-PATH-RECORD  EXIT-STATUS:REJECTED REJECTION:STOP ;

public

\ Whether a loader or ROOT! can take the path a u before resolving it: 0 0, else
\ the kind and len LOADER-PATH-STOP takes. Length is the resolver's to judge.
: PATH-FAULT ( str -- n n ) {: s:str :}
   s STR:LEN 0 = if E-PATH-RANGE s STR:LEN exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ 0= if drop E-PATH-NUL 0 exit then
      1 +
   repeat
   drop 0 0 ;

private

\ Word w's path a u, placed at p pu: one no file name holds stops with w's record.
: LOADER-PATH-CHECK ( str str str -- ) {: w:str p:str s:str :}
   s PATH-FAULT {: kind:n len:n :}
   kind 0 <> if w p kind len INCLUDE-FALSE LOADER-PATH-STOP then ;

public

\ The path a u that loader w takes, found by q, which is given a u and the
\ place of w's record; one it cannot take stops with that record. An empty w
\ is a command-line entry, whose record has no place.
: RESOLVE ( str str [ str str -- str bool ] -- str bool )
   {: w:str s:str q :}
   w STR:LEN 0= if s" " else s then {: p:str :}
   w STR:LEN 0= if s" " else w s LOADER-PLACE$ then {: t:str :}
   w p s LOADER-PATH-CHECK
   [: s t q execute ;] catch {: rc:n :}
   rc E-PATH-RANGE = if w p E-PATH-RANGE 0 INCLUDE-TRUE LOADER-PATH-STOP then
   rc 0= if exit then
   rc throw ;

;package

\ Canonical source paths and a dynamically scoped owner root. This bootstrap
\ layer uses only core bytes, mappings and the realpath, readlink, lstat64,
\ access, open-dir, open-nowait, fstat64 and close OS primitives.
package SOURCE-ROOT
EXPORT REJECTION:STEP-AT$
EXPORT ARENA-PAGES:ARENA-ROOM
EXPORT BOOT:data-base
EXPORT BOOT:ptr-cell!
EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:xt!
EXPORT CHECK:ROOT-MOVER
EXPORT LOADER:INCLUDE-FALSE
EXPORT LOADER:INCLUDE-TRUE
EXPORT LOADER:LOADER-PATH-AT
EXPORT POINTER-STORAGE:PTR-TABLE-BASE
EXPORT POINTER-STORAGE:TABLE-BASE
EXPORT LOADER:LOADER-PATH-CHECK
EXPORT LOADER:LOADER-PATH-RECORD
EXPORT LOADER:LOADER-PATH-STOP
EXPORT REQUIRE-REG:REQUIRE-BASE
private
EXPORT SOURCE-INPUT:CANON-XT
EXPORT SOURCE-INPUT:FOUND-FIND
EXPORT SOURCE-INPUT:FOUND-KEEP
EXPORT SOURCE-INPUT:ID-BYTES
EXPORT ARENA-PAGES:ARENA-ALLOC-BYTES-FOR
EXPORT ARENA-PAGES:ARENA-BYTES-GROW-FOR

\ Word w's path a u, judged as spelled: one no file name holds, or one longer
\ than PATH-CAP, stops with w's record.
: GIVEN-CHECK ( str str -- ) {: w:str s:str :}
   w s s LOADER-PATH-CHECK
   s STR:LEN PATH-CAP > if w s E-PATH-RANGE s STR:LEN INCLUDE-FALSE LOADER-PATH-STOP then ;

PATH-CAP 1+ constant PATH-BYTES
create CWD-BUF PATH-BYTES allot
create CANON-BUF PATH-BYTES allot
create CANDIDATE-BUF PATH-BYTES allot
create OWNER-BUF PATH-BYTES allot
create OWNER-SAVE PATH-BYTES allot
create POLICY-ROOT-BUF PATH-BYTES allot
variable POLICY-ROOT-U
POLICY-ROOT-BUF POLICY-ROOT-U REQUIRES:POLICY-ROOT!
create POLICY-LF 10 c,
\ A path as written has no length limit, so these buffers are mappings each FIT
\ grows before a write; no address into one is kept across its FIT.
TABLE-BASE NORMAL-P   SCRATCH-VARIABLE NORMAL-CAP
TABLE-BASE JOIN-P     SCRATCH-VARIABLE JOIN-CAP
TABLE-BASE WORK-P     SCRATCH-VARIABLE WORK-CAP
TABLE-BASE Z-P        SCRATCH-VARIABLE Z-CAP
TABLE-BASE DENIED-P   SCRATCH-VARIABLE DENIED-CAP
TABLE-BASE REQUEST-P  SCRATCH-VARIABLE REQUEST-CAP
\ The real path a walk below a kept root has reached, REAL-U bytes, and a byte
\ after it for readlink's answer, which only tells whether it read a symlink.
TABLE-BASE REAL-P     SCRATCH-VARIABLE REAL-CAP  SCRATCH-VARIABLE REAL-U
: NORMAL-BUF ( -- ^u8 ) NORMAL-P @ ;
: JOIN-BUF ( -- ^u8 ) JOIN-P @ ;
: WORK-BUF ( -- ^u8 ) WORK-P @ ;
: ZBUF ( -- ^u8 ) Z-P @ ;
: DENIED-PATH ( -- ^u8 ) DENIED-P @ ;
: REQUEST-BUF ( -- ^u8 ) REQUEST-P @ ;
: PATH-FIT ( ^^a ^n n -- ) PATH-BYTES swap ARENA-ROOM ;
: NORMAL-FIT ( n -- ) NORMAL-P NORMAL-CAP rot PATH-FIT ;
: JOIN-FIT ( n -- ) JOIN-P JOIN-CAP rot PATH-FIT ;
: WORK-FIT ( n -- ) WORK-P WORK-CAP rot PATH-FIT ;
: Z-FIT ( n -- ) Z-P Z-CAP rot PATH-FIT ;
: DENIED-FIT ( n -- ) DENIED-P DENIED-CAP rot PATH-FIT ;
: REQUEST-FIT ( n -- ) REQUEST-P REQUEST-CAP rot PATH-FIT ;
: REAL-BUF ( -- ^u8 ) REAL-P @ ;
: REAL-FIT ( n -- ) REAL-P REAL-CAP rot PATH-FIT ;
: REAL$ ( -- str ) REAL-BUF REAL-U @ >str ;
\ The u-byte path a as a C path in ZBUF.
: ZPATH-OF ( str -- ^u8 ) {: s:str :}
   s STR:LEN 1+ Z-FIT  s ZBUF s STR:LEN 1+ PATHZ  ZBUF ;
variable REQUEST-U
variable CWD-U
variable CANON-U
variable NORMAL-U
variable CANDIDATE-U
variable JOIN-U
variable OWNER-U
\ Readers reach the loader's record by SRCLOC:SOURCE-CELL, the running hb's
\ in a build.
SRCLOC:REC-TOP constant REC-TOP
SRCLOC:REC-ROOT constant REC-ROOT
SRCLOC:REC-ROOTLEN constant REC-ROOTLEN
\ The stack PUSHPATH fills follows the current root in the record, so a build's
\ copy of the words that push, pop and scope it uses hb's stack, as it uses hb's
\ root, and no piece's end clears it: each saved path's mapped copy and length,
\ 0 for the top-level root, in two columns of SLOT-CAP cells that double
\ together when full, then how many are saved and SLOT-N when the open scope
\ began, 0 at the top level. A saved program starts with none.
3 cells constant REC-SLOT-A
4 cells constant REC-SLOT-U
5 cells constant REC-SLOT-CAP
6 cells constant REC-SLOT-N
7 cells constant REC-SLOT-BASE
8 cells constant REC-BYTES
create LOADER-REC REC-BYTES SCRATCH-ALLOT
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
SRCLOC:SOURCE-CELL RESERVED-PTR-U8-CELL LOADER-CELL
LOADER-REC LOADER-CELL ptr-cell!            \ a build's store goes to its image
CAST: REC-CELLS ( ^u8 -- ^^u8 )
: LOADER ( -- ^u8 ) LOADER-CELL @ ;
: TOP ( -- ^^u8 ) LOADER REC-CELLS REC-TOP CELL / ptr-field ;
: CURRENT-A ( -- ^^u8 ) LOADER REC-CELLS REC-ROOT CELL / ptr-field ;
: CURRENT-U ( -- ^n ) LOADER REC-ROOTLEN + CELL-VIEW ;
CAST: REC-SLOTS ( ^u8 -- ^^^u8 )
CAST: REC-LENS ( ^u8 -- ^^n )
: SLOT-A ( -- ^^^u8 ) LOADER REC-SLOT-A + REC-SLOTS ;
: SLOT-U ( -- ^^n ) LOADER REC-SLOT-U + REC-LENS ;
: SLOT-CAP ( -- ^n ) LOADER REC-SLOT-CAP + CELL-VIEW ;
: SLOT-N ( -- ^n ) LOADER REC-SLOT-N + CELL-VIEW ;
: SLOT-BASE ( -- ^n ) LOADER REC-SLOT-BASE + CELL-VIEW ;
create ENGINE-BUF PATH-BYTES allot
variable ENGINE-U
variable ENGINE-READ
8 constant SLOT-FIRST

: CURRENT-PTR ( -- ^u8 ) CURRENT-A @ ;


: CURRENT! ( str -- )
   dup STR:LEN CURRENT-U !  STR:DATA CURRENT-A ! ;

\ The current path as set, empty for the top-level root, which a scope saves
\ and restores: CURRENT$ would hand back CWD-BUF, which no top-level path may
\ hold (CD and POPPATH release the path they replace).
: CURRENT@ ( -- str )
   CURRENT-PTR CURRENT-U @ >str ;

\ Throws kind, E-PATH-RANGE or E-PATH-NUL, carrying the record of the path a
\ u, which names no word, since its callers serve many public words: len,
\ resolved and cap as LOADER-PATH-RECORD takes them. Callers catch either code
\ and go on.
: PATH-PASS ( str n n bool n -- )
   {: s:str kind:n len:n resolved:bool cap:n :}
   s" " s kind len resolved cap LOADER-PATH-RECORD
   REJECTION:SAVE  kind REJECTION:PASS ;

: CHECK ( str -- )
   {: s:str :}
   s STR:LEN 0 = if s E-PATH-RANGE s STR:LEN INCLUDE-FALSE PATH-CAP PATH-PASS then ;

create REAL-STAT FS-ABI:STAT-BYTES SCRATCH-ALLOT
create REAL-KEY ID-BYTES CELL + SCRATCH-ALLOT
\ The length of the longest d REAL! has kept since the process started, where
\ REAL-ROOT's scan starts.
SCRATCH-VARIABLE REAL-MAX

\ REAL-KEY's first ID-BYTES bytes take the id of the file REAL-STAT holds: the
\ low half of its st_dev, all of it the stat primitives leave, then its st_ino.
: STAT>KEY ( -- )
   REAL-STAT REAL-KEY 4 BYTE-COPY
   REAL-STAT 8 + REAL-KEY 4 + 8 BYTE-COPY ;

\ lstat64, not stat64: a kept d is a realpath answer, whose last segment is no
\ symlink, so a symlink put in its place is never d, though it may link to d's
\ moved directory.
: REAL-ID ( str -- str bool ) {: d:str :}
   d ZPATH-OF REAL-STAT lstat64 0 < if REAL-KEY 0 >str INCLUDE-FALSE exit then
   REAL-STAT FS-ABI:STAT-MODE-OFF + {: m:^ :}
   m c@  m 1 + c@ 256 * or  FS-ABI:S-IFMT and  FS-ABI:S-IFDIR <> if
      REAL-KEY 0 >str INCLUDE-FALSE exit
   then
   STAT>KEY  REAL-KEY ID-BYTES >str INCLUDE-TRUE ;

\ Whether realpath answered d with its own bytes since the canon was replaced:
\ kept as the found answer for the empty request, which no require spells, under
\ d, that answer being the id fstat64 read of the fd that holds d open, then
\ that fd. A kept d is used only while its REAL-ID matches the id's first
\ ID-BYTES bytes.
\ Only d itself is checked: an ancestor replaced by a link to a directory that
\ now holds d's directory leaves d's old spelling answered for the same files,
\ so a file also reached by its new spelling loads twice.
: REAL? ( str -- bool ) {: d:str :}
   d s" " FOUND-FIND 0= if drop INCLUDE-FALSE exit then {: id:str :}
   id STR:LEN 0= if INCLUDE-FALSE exit then
   d REAL-ID if id STR:DATA ID-BYTES >str STR:= if INCLUDE-TRUE exit then else drop then
   id STR:DATA ID-BYTES + cell-view @ {: old:n :}
   d s" " s" " FOUND-KEEP  old close  INCLUDE-FALSE ;

\ Whether d is kept with an id and its fd, which REAL? has yet to check.
: REAL-KEPT? ( str -- bool ) s" " FOUND-FIND swap STR:LEN 0 > and ;

\ The record goes before its fd closes: a keep that throws leaves it naming an
\ open fd.
: REAL-DROP ( str str n -- ) {: d:str was:str old:n :}
   was STR:LEN 0 > if d s" " s" " FOUND-KEEP  old close then ;

\ Keeps d, which realpath answered with its own bytes, as REAL? reads it, and
\ holds it open, close-on-exec, until REAL? drops it or FOUND-CLEAR: a held
\ root keeps its inode from reuse, so the id fstat64 reads from its fd stays its
\ own. open-dir fails at once on anything but a directory, so nothing put in
\ d's place blocks the open or is held under another file's id. On Windows a
\ held root whose removal leaves it delete-pending, as on FAT, stays until hb
\ closes it or exits.
: REAL! ( str -- ) {: d:str :}
   d s" " FOUND-FIND 0= if drop s" " then {: was:str :}
   was STR:LEN 0 > if
      d REAL-ID if was STR:DATA ID-BYTES >str STR:= if exit then else drop then
   then
   was STR:LEN 0 > if was STR:DATA ID-BYTES + cell-view @ else -1 then {: old:n :}
   d ZPATH-OF open-dir {: fd:n :}
   fd 0 < if d was old REAL-DROP exit then
   fd REAL-STAT fstat64 0 < if fd close  d was old REAL-DROP exit then
   STAT>KEY
   fd REAL-KEY ID-BYTES + cell-view !
   [: d s" " REAL-KEY ID-BYTES CELL + >str FOUND-KEEP ;] catch {: rc:n :}
   rc 0= 0= if fd close  rc throw then
   d STR:LEN REAL-MAX @ max REAL-MAX !
   was STR:LEN 0 > if old close then ;

\ d, realpath's answer, in CANON-BUF with its NUL as realpath leaves it: its length.
: REAL-ANSWER ( str -- n ) {: d:str :}
   d STR:DATA CANON-BUF d STR:LEN BYTE-COPY
   0 CANON-BUF d STR:LEN + c!
   d STR:LEN ;

HB-TARGET-LINUX? [if]
: SLASH? ( str n -- bool ) {: s:str i:n :}
   i s STR:DATA + c@ 47 = ;

\ The first index at or after i of s that holds a separator, else s's length.
: SLASH-AT ( str n -- n ) {: s:str i:n :}
   i begin dup s STR:LEN < while
      s over SLASH? if exit then
      1+
   repeat ;

: REAL-C+ ( u8 -- ) {: c:u8 :}
   REAL-U @ 2 + REAL-FIT
   c REAL-BUF REAL-U @ + c!  1 REAL-U +! ;

\ The walk's path with segment g after it, and room for readlink's byte.
: REAL-PUT ( str -- ) {: g:str :}
   REAL-U @ 1 > if 47 REAL-C+ then
   REAL-U @ g STR:LEN + 2 + REAL-FIT
   g STR:DATA REAL-BUF REAL-U @ + g STR:LEN BYTE-COPY
   g STR:LEN REAL-U +! ;

\ Whether readlink reads the walk's path as a symlink.
: REAL-LINK? ( -- bool )
   REAL$ ZPATH-OF  REAL-BUF REAL-U @ + 1 >span readlink 0 >= ;

\ Segment g put on the walk's path: 1 to go on, 0 where realpath fails, -1 at a
\ symlink. readlink fails with EINVAL (22) on a path no symlink.
: REAL-SEG ( str -- n ) {: g:str :}
   g REAL-PUT
   REAL-LINK? if -1 exit then
   data-base FS-ABI:ERRNO-OFF + @ 22 = if 1 else 0 then ;

\ The segment of s after the separator at index i, its end and REAL-SEG's
\ answer for it; s has no empty segment, so one follows that separator.
: REAL-NEXT ( str n -- n n ) {: s:str i:n :}
   i 1+ {: d:n :}
   s d SLASH-AT {: e:n :}
   s STR:DATA d +  e d - >str {: g:str :}
   e  g REAL-SEG ;

\ realpath of s into CANON-BUF, each segment after its first r, a prefix REAL?
\ checked, read by readlink only: its length, -1 where realpath fails, -2 at a
\ symlink. s has no empty, `.` or `..` segment, so realpath checks no directory.
: REAL-WALK ( str n -- n ) {: s:str r:n :}
   r 2 + REAL-FIT  s STR:DATA REAL-BUF r BYTE-COPY  r REAL-U !
   r begin dup s STR:LEN < while
      s swap REAL-NEXT {: e:n go:n :}
      go 1 <> if go 1- exit then
      e
   repeat drop REAL$ REAL-ANSWER ;

\ The length of the longest prefix of s kept with an id that ends before a
\ separator, 0 if none; none is longer than REAL-MAX.
: REAL-ROOT ( str -- n ) {: s:str :}
   s STR:LEN REAL-MAX @ 1+ min begin dup 1 > while
      1-
      s over SLASH? if
         s STR:DATA over >str REAL-KEPT? if exit then
      then
   repeat drop 0 ;

\ REAL-WALK of s from the longest prefix kept with an id; -2 when there is none
\ or REAL? finds it no longer names the directory it named.
: REAL-BELOW ( str -- n ) {: s:str :}
   s REAL-ROOT {: r:n :}
   r 0= if -2 exit then
   s STR:DATA r >str REAL? 0= if -2 exit then
   s r REAL-WALK ;
[then]

\ macOS and Windows realpath read more than each segment's link: a name's
\ case, a firmlink, a drive's letter.
HB-TARGET-LINUX? 0= [if]
: REAL-BELOW ( str -- n ) drop -2 ;
[then]

: SEG-END ( str n -- n ) {: s:str start:n :}
   start
   begin dup s STR:LEN < while
      dup s STR:DATA + c@ PATH-SEP? if exit then
      1+
   repeat ;

\ Whether the segment g is empty or `.`.
: DOT-SEG? ( str -- bool ) {: g:str :}
   g STR:LEN 0= if INCLUDE-TRUE exit then
   g STR:LEN 1 =  g STR:DATA c@ 46 =  and ;

\ Whether s has an empty, `.` or `..` segment after its root; an absolute s's
\ root ends in a separator unless it is all of s, and a trailing separator ends
\ an empty one.
: DOT-SEGMENT? ( str -- bool ) {: s:str :}
   s PATH-ROOT-END {: r:n :}
   r s STR:LEN = if INCLUDE-FALSE exit then
   r begin dup s STR:LEN <= while
      dup s swap SEG-END {: start:n end:n :}
      s STR:DATA start +  end start - >str {: g:str :}
      g DOT-SEG?  g s" .." STR:= or if INCLUDE-TRUE exit then
      end 1+
   repeat drop INCLUDE-FALSE ;

\ realpath of a path of any written length into CANON-BUF: a kept one's own, and
\ one below a kept prefix from it, unless it has an empty, `.` or `..` segment;
\ its length, below 0 if it does not resolve or CANON-BUF is short.
: CANON-N ( str -- n )
   {: s:str :}
   s CHECK
   s LOADER:PATH-FAULT {: kind:n len:n :}
   kind 0 <> if s kind len INCLUDE-FALSE PATH-CAP PATH-PASS then
   s DOT-SEGMENT? 0= if
      s REAL? if s REAL-ANSWER exit then
      s REAL-BELOW dup -2 <> if exit then drop
   then
   s ZPATH-OF CANON-BUF PATH-BYTES >span realpath ;

public

: CANON-OS ( str -- str bool )
   {: s:str :}
   s CANON-N {: n:n :}
   n 0 < if CANON-BUF 0 >str INCLUDE-FALSE exit then
   CANON-BUF n >str INCLUDE-TRUE ;

private

CAST: XT>N ( [ str -- str bool ] -- n )

\ Whether the canon is realpath, which answers an existing directory's canonical
\ path with its own bytes; a supplied canon need not.
: OS-CANON? ( -- bool ) CANON-XT @ XT>N ['] CANON-OS XT>N = ;

\ Opens word w's record of the path it got: w is a word the program called or
\ SOURCE-INPUT:CANON, for the canon it supplied; why follows "which".
: PATH-REJECT ( str str str -- )
   {: w:str path:str why:str :}
   s" E-SOURCE-ROOT" REJECTION:OPEN
   96 REJECTION:EMIT1  w REJECTION:EMIT-STR  s" ` got `" REJECTION:EMIT-STR
   path REJECTION:EMIT-STR  s" `, which " REJECTION:EMIT-STR
   why REJECTION:EMIT-STR ;

\ Word w got the path a u, shown as p pu: why reads after "which" and "that";
\ help says what the program should pass, or its canon answer.
: PATH-DIE ( str str str str str -- )
   {: w:str s:str p:str why:str help:str :}
   w INCLUDE-FALSE SRCLOC:SPELLED drop p why PATH-REJECT
   w s LOADER-PATH-AT if why REJECTION:EMIT-STR then
   REJECTION:HELP  help REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Why the canon's found answer c is not canonical, read after "which"; empty
\ when it is. c is kept byte for byte, so a canon must spell each file one way.
: CANON-FAULT ( str -- str ) {: c:str :}
   c LOADER:PATH-FAULT drop {: kind:n :}
   kind E-PATH-NUL = if s" it answered with a path holding a NUL byte" exit then
   kind 0 <> if s" it answered with a relative path" exit then
   c PATH-ABSOLUTE? 0= if s" it answered with a relative path" exit then
   c DOT-SEGMENT? if
      s" it answered with a path holding an empty, `.` or `..` segment" exit
   then
   s" " ;

: TRY-CANON ( str -- bool )
   {: p:str :}
   p SOURCE-INPUT:CANON {: c:str found:bool :}
   c STR:LEN PATH-BYTES >= if
      p E-PATH-RANGE 0 INCLUDE-TRUE PATH-BYTES 1- PATH-PASS
   then
   found if
      c CANON-FAULT {: why:str :}
      why STR:LEN 0 > if
         s" SOURCE-INPUT:CANON" p p why
         s" have the canon given to `SOURCE-INPUT:USE` or `SOURCE-INPUT:WITH` answer an absolute path with no NUL byte and no empty, `.` or `..` segment"
         PATH-DIE
      then
   then
   c STR:DATA CANON-BUF <> if c STR:DATA CANON-BUF c STR:LEN BYTE-COPY then
   c STR:LEN CANON-U !
   found ;


: CANON$ ( -- str ) CANON-BUF CANON-U @ >str ;


\ The working directory must fit PATH-CAP as every root does; every path below
\ a longer one is longer still, so the engine rejects it rather than resolve
\ without it. realpath does not say why it fails, so the record names what a
\ removed, unsearchable or long directory all are not. realpath fails on a
\ longer one; a supplied canon's longer answer is rejected by TRY-CANON with
\ E-PATH-RANGE, which CWD-INIT turns into this record.
: CWD-DIE ( -- )
   s" E-SOURCE-ROOT" REJECTION:OPEN
   s" the working directory does not resolve to a searchable directory" REJECTION:EMIT-STR
   PATH-CAP s" bytes" REJECTION:LIMIT
   REJECTION:HELP
   s" run hb from a directory that exists, that you may search, and whose path fits the limit"
   REJECTION:EMIT-STR
   EXIT-STATUS:IOERR REJECTION:STOP ;


: CWD-READ ( -- )
   s" ." TRY-CANON 0= if CWD-DIE then
   CANON-BUF CWD-BUF CANON-U @ 1+ BYTE-COPY
   CANON-U @ CWD-U ! ;


: CWD-INIT ( -- )
   CWD-U @ 0= 0= if exit then
   [: CWD-READ ;] catch {: rc:n :}
   rc E-PATH-RANGE = if CWD-DIE then
   rc 0= 0= if rc throw then ;

: CWD-RECORD ( -- )
   CWD-INIT
   s" ." CWD-BUF CWD-U @ >str COMPILE-READS:ROOT+ ;

\ The working directory with no read recorded, for an answer that records itself.
: CWD-BARE$ ( -- str ) CWD-INIT CWD-BUF CWD-U @ >str ;

public

: CWD$ ( -- str ) CWD-RECORD CWD-BUF CWD-U @ >str ;


private

\ The bytes before s's last separator, never fewer than its root's or 1.
: PARENT-U ( str -- n ) {: s:str :}
   s PATH-ROOT-END 1 max {: low:n :}
   s STR:LEN
   begin dup low > while
      1- dup s STR:DATA + c@ PATH-SEP? if exit then
   repeat ;


\ The program file `hb prog.f` runs. No registry entry names it: one appended on
\ first use would vanish as a failed require or a discovery pass rolls back.
PROGRAM-FILE-CELL RESERVED-PTR-U8-CELL PROGRAM-ARG
create PROGRAM-BUF PATH-BYTES allot
variable PROGRAM-U
SCRATCH-VARIABLE PROGRAM-ID

\ Keeps the program file's canonical path: RUN-PROGRAM's of the command line's.
: PROGRAM! ( str -- ) {: path:str :}
   PROGRAM-ARG @ 0=  PROGRAM-U @ 0= 0=  or if exit then
   path STR:DATA PROGRAM-BUF path STR:LEN BYTE-COPY
   path STR:LEN PROGRAM-U ! ;

\ Whether a canonical path is the program file. A fresh discovery registry
\ (REQUIRE-REG:SNAPSHOT) hides it, as it hides every entry recorded before it.
: PROGRAM? ( str -- bool ) {: s:str :}
   REQUIRE-BASE @ 0= 0= if INCLUDE-FALSE exit then
   PROGRAM-U @ 0= if INCLUDE-FALSE exit then
   s PROGRAM-BUF PROGRAM-U @ >str STR:= ;

\ The working directory, the engine root, the program file and the resolver's
\ work belong to the process that derived them, so their cells are scratch: a
\ saved program, a cross-built one included, starts with none and derives its
\ own instead of resolving against its builder's directory.
: SCRATCH-BYTES ( ^a n -- ) {: a:^ u:n :}
   u 0 ?do a i + scratch-cell-mark 1 cells +loop ;

CWD-BUF PATH-BYTES SCRATCH-BYTES        CWD-U scratch-cell-mark
CWD-BUF CWD-U REQUIRES:CWD!
CANON-BUF PATH-BYTES SCRATCH-BYTES      CANON-U scratch-cell-mark
NORMAL-U scratch-cell-mark
CANDIDATE-BUF PATH-BYTES SCRATCH-BYTES  CANDIDATE-U scratch-cell-mark
JOIN-U scratch-cell-mark
OWNER-BUF PATH-BYTES SCRATCH-BYTES      OWNER-U scratch-cell-mark
OWNER-SAVE PATH-BYTES SCRATCH-BYTES
REQUEST-U scratch-cell-mark
ENGINE-BUF PATH-BYTES SCRATCH-BYTES     ENGINE-U scratch-cell-mark
ENGINE-READ scratch-cell-mark
ENGINE-BUF ENGINE-U REQUIRES:ENGINE!
PROGRAM-BUF PATH-BYTES SCRATCH-BYTES    PROGRAM-U scratch-cell-mark

public

: CURRENT$ ( -- str )
   CURRENT-U @ 0 > if CURRENT-PTR CURRENT-U @ >str exit then
   PROGRAM-U @ 0= if CWD$ exit then
   PROGRAM-BUF PROGRAM-BUF PROGRAM-U @ >str PARENT-U >str ;

private

\ Built in WORK-BUF, so a root or name in JOIN-BUF is read first.
: JOIN! ( str str -- ) {: root:str s:str :}
   root STR:LEN s STR:LEN + 1+ {: n:n :}
   n WORK-FIT
   root STR:DATA WORK-BUF root STR:LEN BYTE-COPY
   47 WORK-BUF root STR:LEN + c!
   s STR:DATA WORK-BUF root STR:LEN 1+ + s STR:LEN BYTE-COPY
   n JOIN-FIT
   n JOIN-U !
   WORK-BUF JOIN-BUF n BYTE-COPY ;


: ABSOLUTE! ( str -- ) {: s:str :}
   s CHECK
   s PATH-ROOT-END 0 > if
      s STR:LEN JOIN-FIT  s STR:DATA JOIN-BUF s STR:LEN BYTE-COPY s STR:LEN JOIN-U ! exit
   then
   CWD$ s JOIN! ;


\ p pu is the path being normalized.
: NORMAL-ROOM ( str n n -- )
   {: p:str n:n limit:n :}
   NORMAL-U @ n + limit > if p E-PATH-RANGE 0 INCLUDE-TRUE limit PATH-PASS then
   NORMAL-U @ n + NORMAL-FIT ;


\ Whether a segment put next needs a `/` before it: not after a separator, which
\ only a root ends in, nor after a bare drive `C:`.
: NORMAL-SEP? ( -- bool )
   NORMAL-BUF NORMAL-U @ >str {: b:str :}
   b STR:DATA b STR:LEN 1- + c@ PATH-SEP? if INCLUDE-FALSE exit then
   b STR:LEN 2 =  b PATH-ROOT-END 2 =  and 0= ;

: NORMAL-PUT ( str str n -- )
   {: p:str s:str limit:n :}
   NORMAL-SEP? if
      p 1 limit NORMAL-ROOM
      47 NORMAL-BUF NORMAL-U @ + c!
      1 NORMAL-U +!
   then
   p s STR:LEN limit NORMAL-ROOM
   s STR:DATA NORMAL-BUF NORMAL-U @ + s STR:LEN BYTE-COPY
   s STR:LEN NORMAL-U +! ;


: NORMAL-SEG ( str str n -- )
   {: p:str s:str limit:n :}
   s STR:LEN 0= if exit then
   s s" ." STR:= if exit then
   s s" .." STR:= if
      NORMAL-BUF NORMAL-U @ >str PARENT-U NORMAL-U ! exit
   then
   p s limit NORMAL-PUT ;


\ The root's bytes stay as written and `..` never climbs above them; a path
\ with no root is read below `/`.
: NORMALIZE-LIMIT ( str n -- )
   {: s:str limit:n :}
   s PATH-ROOT-END {: r:n :}
   0 NORMAL-U !
   r 0= if
      1 NORMAL-FIT  47 NORMAL-BUF c! 1 NORMAL-U !
   else
      s r limit NORMAL-ROOM
      s STR:DATA NORMAL-BUF r BYTE-COPY  r NORMAL-U !
   then
   r begin dup s STR:LEN < while
      dup s rot SEG-END {: start:n end:n :}
      s  s STR:DATA start +  end start - >str  limit NORMAL-SEG
      end 1+
   repeat drop ;


: NORMALIZE ( str -- ) PATH-CAP NORMALIZE-LIMIT ;

\ A build compiles a second copy of this file into the program it builds, and
\ there LOADER answers hb's record: the copy's loading words would run its own
\ registry, buffers and frames over hb's. The build's loader does every load,
\ at a file's top level, so in a build the copy's loads reject (BUILD-REJECT).
: OWN-LOADER? ( -- bool ) LOADER LOADER-REC = ;

public

\ The resolver does not reject: RESOLVE loads nothing, and in a build it
\ searches the process's current root, so a word may ask where a file lies.
\ Each loading word rejects before it writes an entry: an entry a caught rejection
\ left would lie outside the build's space. Public for provided, which this
\ file defines outside SOURCE-ROOT. w is the word the program called.
: BUILD-REJECT ( str str -- ) {: w:str path:str :}
   OWN-LOADER? if exit then
   w path path
   s" a word may not load or provide while a build runs"
   s" load or provide the file at a file's top level, which the build's loader runs"
   PATH-DIE ;

private

\ The end of the run of empty and `.` segments of a u after end e; e if none.
: DOT-RUN-END ( str n -- n ) {: s:str e:n :}
   e begin dup s STR:LEN < while
      dup s rot 1+ SEG-END {: d:n f:n :}
      s STR:DATA d 1+ +  f d 1+ - >str DOT-SEG? 0= if d exit then
      f
   repeat ;

\ The real path in CANON-BUF, `/` and the segment p u, in WORK-BUF: its length.
: SEG-PATH ( str -- n ) {: s:str :}
   CANON-U @ {: r:n :}
   r s STR:LEN + 1+ WORK-FIT
   CANON-BUF WORK-BUF r BYTE-COPY
   CANON-BUF r + 1- c@ 47 = if r else 47 WORK-BUF r + c!  r 1+ then {: h:n :}
   s STR:DATA WORK-BUF h + s STR:LEN BYTE-COPY
   h s STR:LEN + ;

\ The end of the segment of a u after end e, or of the run of empty and `.` ones
\ there, if the canon resolves it under CANON-BUF's real path; else e.
: CANON-STEP ( str n -- n ) {: s:str e:n :}
   s e DOT-RUN-END {: d:n :}
   CANON-U @ {: r:n :}
   d e > if
      d  s" ."
   else
      s e 1+ SEG-END  s STR:DATA e 1+ +  over e - 1- >str
   then {: g:n seg:str :}
   seg SEG-PATH {: tu:n :}
   WORK-BUF tu >str TRY-CANON if g exit then
   WORK-BUF CANON-BUF r BYTE-COPY  r CANON-U !  e ;

\ Whether s's first n bytes end at a separator and realpath answers them as they
\ are, so every prefix of them resolves to itself; they are then in CANON-BUF, kept.
: VERIFIED-ROOT? ( str n -- bool ) {: s:str n:n :}
   n 0 > 0= if INCLUDE-FALSE exit then
   n s STR:LEN > if INCLUDE-FALSE exit then
   n s STR:LEN < if s STR:DATA n + c@ PATH-SEP? 0= if INCLUDE-FALSE exit then then
   OS-CANON? 0= if INCLUDE-FALSE exit then
   s STR:DATA n >str TRY-CANON 0= if INCLUDE-FALSE exit then
   CANON$ s STR:DATA n >str STR:= 0= if INCLUDE-FALSE exit then
   CANON$ REAL!  INCLUDE-TRUE ;

\ The length of the longest prefix of the absolute a u, cut at a segment end,
\ the canon resolves segment by segment, its real path in CANON-BUF; 0 if none.
\ The walk starts after the first n bytes when VERIFIED-ROOT?, else at the root.
: CANON-PREFIX ( str n -- n )
   {: s:str n:n :}
   s PATH-ROOT-END {: r:n :}
   s n VERIFIED-ROOT? if
      n
   else
      s STR:DATA r >str TRY-CANON 0= if 0 exit then
      r 1-
   then
   begin dup s STR:LEN < while
      dup s rot CANON-STEP
      2dup = if drop r max exit then
      nip
   repeat ;

\ A path's root always resolves through realpath; only a supplied canon
\ (SOURCE-INPUT:USE) can answer that no directory above a path does.
: EXISTING-PARENT ( n -- n )
   {: n:n :}
   JOIN-BUF  JOIN-BUF JOIN-U @ >str PARENT-U >str  n CANON-PREFIX
   dup 0= if
      s" SOURCE-INPUT:CANON" JOIN-BUF JOIN-U @ >str JOIN-BUF JOIN-U @ >str
      s" has no directory above it that the supplied canon resolves"
      s" have the canon given to `SOURCE-INPUT:USE` or `SOURCE-INPUT:WITH` answer true for the path's root"
      PATH-DIE
   then ;


: MISSING-NORMALIZE ( n -- )
   EXISTING-PARENT {: cut:n :}
   CANON-U @ JOIN-U @ cut - + {: total:n :}
   total WORK-FIT
   CANON-BUF WORK-BUF CANON-U @ BYTE-COPY
   JOIN-BUF cut + WORK-BUF CANON-U @ + JOIN-U @ cut - BYTE-COPY
   WORK-BUF CANON-U @ >str NORMALIZE
   NORMAL-U @ {: base:n :}
   \ The unresolved rest drops only empty and `.` segments: each `..` there
   \ follows a segment no lookup resolved, or a file, so it climbs from nothing.
   CANON-U @ begin dup total < while
      dup WORK-BUF total >str rot SEG-END {: start:n end:n :}
      WORK-BUF start +  end start - >str {: seg:str :}
      seg DOT-SEG? 0= if
         WORK-BUF total >str  seg  PATH-CAP NORMAL-PUT
      then
      end 1+
   repeat drop
   \ A rest of only empty and `.` segments follows a file the lookup cannot
   \ enter: one `.` stays, so the answer is never that file's own path.
   NORMAL-U @ base = if WORK-BUF total >str s" ." PATH-CAP NORMAL-PUT then ;

: NORMAL-SET ( str -- str ) {: p:str :}
   p STR:LEN NORMAL-FIT  p STR:DATA NORMAL-BUF p STR:LEN BYTE-COPY
   p STR:LEN NORMAL-U !
   NORMAL-BUF NORMAL-U @ >str ;

\ CANONICAL of the path in JOIN-BUF; a missing one's walk may start after its
\ first n bytes (CANON-PREFIX).
: JOIN-CANONICAL ( n -- str bool )
   {: n:n :}
   JOIN-BUF JOIN-U @ >str TRY-CANON if CANON$ NORMAL-SET INCLUDE-TRUE exit then
   n MISSING-NORMALIZE
   NORMAL-BUF NORMAL-U @ >str INCLUDE-FALSE ;

public

\ The canonical path and whether it exists, until the next CANONICAL call; a
\ missing path's resolves only its longest existing prefix.
: CANONICAL ( str -- str bool ) ABSOLUTE! 0 JOIN-CANONICAL ;


\ A name with no slash lies in the current directory, so its directory is `.`;
\ PARENT-U alone would keep its first byte.
: DIRNAME ( str -- str ) {: s:str :}
   s 0 SEG-END s STR:LEN = if s" ." exit then
   s STR:DATA s PARENT-U >str ;


: JOIN ( str str -- str ) {: s:str :}
   s CHECK
   s PATH-ROOT-END 0 > if drop s exit then
   s JOIN!
   JOIN-BUF JOIN-U @ >str ;


\ Whether root is only a root that ends in a separator, as `/` and `C:/` are.
: BARE-ROOT? ( str -- bool ) {: root:str :}
   root PATH-ROOT-END root STR:LEN = 0= if INCLUDE-FALSE exit then
   root STR:LEN 0 > 0= if INCLUDE-FALSE exit then
   root STR:DATA root STR:LEN 1- + c@ PATH-SEP? ;


: BELOW? ( str str -- bool ) {: s:str root:str :}
   s STR:LEN root STR:LEN < if INCLUDE-FALSE exit then
   s STR:DATA root STR:LEN >str root STR:= 0= if INCLUDE-FALSE exit then
   s STR:LEN root STR:LEN = if INCLUDE-TRUE exit then
   root BARE-ROOT? if INCLUDE-TRUE exit then
   s STR:DATA root STR:LEN + c@ 47 = ;


: RELATIVE ( str str -- str ) {: s:str root:str :}
   s root BELOW? 0= if s exit then
   s STR:LEN root STR:LEN = if s" ." exit then
   root BARE-ROOT? if s STR:DATA root STR:LEN + s STR:LEN root STR:LEN - >str exit then
   s STR:DATA root STR:LEN 1+ + s STR:LEN root STR:LEN 1+ - >str ;


: RESOLVED-ROOT$ ( -- str ) OWNER-BUF OWNER-U @ >str ;

private

: OWNER! ( str -- ) {: s:str :}
   s STR:LEN PATH-CAP > if E-PATH-RANGE throw then
   s STR:DATA OWNER-BUF s STR:LEN BYTE-COPY s STR:LEN OWNER-U ! ;


\ Whether the n canonical bytes in CANON-BUF name a directory this process can
\ search, which is all a root needs: the files below a directory resolve without
\ read permission on it. macOS realpath answers a file's own path for
\ `<file>/.`, so the kernel's lookup of `<path>/.` decides, and it passes only
\ through a searchable directory. It opens nothing, so a FIFO cannot make it
\ wait.
: ENGINE-DIR? ( n -- bool )
   {: n:n :}
   n 2 + WORK-FIT
   CANON-BUF WORK-BUF n BYTE-COPY
   47 WORK-BUF n + c!
   46 WORK-BUF n 1+ + c!
   WORK-BUF n 2 + >str ZPATH-OF 0 access 0= ;

\ A root's lookup: the canonical length in CANON-BUF of the spelling, -1 when it
\ does not resolve, -3 when ENGINE-DIR? rejects it.
: ROOT-N ( str -- n )
   CANON-N {: n:n :}
   n 0 < if -1 exit then
   n ENGINE-DIR? 0= if -3 exit then
   n ;

\ ENGINE-DIR? decides a root on every platform; the canon of a path does not.
\ Neither says why a path fails, so the rejection names the absolute spelling
\ tried and what a missing, unsearchable or long directory and a file all are
\ not. w is the word the program called.
: ROOT-DIE ( str -- )
   JOIN-BUF JOIN-U @ >str JOIN-BUF JOIN-U @ >str
   s" does not resolve to a searchable directory within PATH-CAP bytes"
   s" name an existing directory this process can search"
   PATH-DIE ;

\ A spelling realpath answers with its own bytes is kept (REAL!), so the
\ root it names, entered again while it names the same directory, is not
\ resolved again.
: ROOT-CANON ( str str -- ) {: w:str s:str :}
   w s GIVEN-CHECK
   s ABSOLUTE!
   JOIN-BUF JOIN-U @ >str ROOT-N {: n:n :}
   n 0 < if w ROOT-DIE then
   n CANON-U !
   CANON$ JOIN-BUF JOIN-U @ >str STR:= if CANON$ REAL! then ;

\ The place of a load's rejection: the request's token t, else the running
\ step's, whose word's run asked for the file. Empty for a command line's own.
: ASKED-AT ( str -- str ) {: t:str :}
   t STR:LEN 0 <> if t exit then
   STEP-AT$ ;

\ Whether p, the place of request s, is the running step's word and not the
\ path a loader word read after itself.
: STEPPED? ( str str -- bool ) {: p:str s:str :}
   p STR:LEN 0 <>  p STR:DATA SRCLOC:TOKEN$ drop =  and  p s STR:= 0=  and ;

: RUN-LOOKED ( -- )
   s" this word's run looked for the file" REJECTION:EMIT-STR ;

: OUTSIDE-ROOT ( str str -- ) {: s:str p:str :}
   s" E-POLICY" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` lies outside the source root" REJECTION:EMIT-STR
   p STR:LEN 0 <> if
      p REJECTION:AT
      p s STEPPED? if RUN-LOOKED else s" outside the root" REJECTION:EMIT-STR then
   then
   s" root" REJECTION:NOTE
   POLICY-ROOT-BUF POLICY-ROOT-U @ >str REJECTION:EMIT-STR
   REJECTION:HELP
   s" load only files under the source root, which this " REJECTION:EMIT-STR
   s" program's policy set with `POLICY-ROOT`" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ CONFINE of a path a program asked for as req, which a rejection names and
\ places at p, or nowhere when pu is 0.
: CONFINE-AS ( str str str -- str )
   {: s:str req:str p:str :}
   data-base POLICY-REQUIRE-CELL + @ 0= if s exit then
   s CANONICAL drop {: path:str :}
   path POLICY-ROOT-BUF POLICY-ROOT-U @ >str BELOW? if path exit then
   req p OUTSIDE-ROOT ;

public

\ ROOT-N's lookup, `.` being the working directory: the canonical directory and
\ true; false too for an empty spelling. Lasts until the next canon.
: ROOT? ( str -- str bool )
   {: s:str :}
   s STR:LEN 1 < if CANON-BUF 0 >str INCLUDE-FALSE exit then
   s ROOT-N {: n:n :}
   n 0 < if CANON-BUF 0 >str INCLUDE-FALSE exit then
   CANON-BUF n >str INCLUDE-TRUE ;

: CONFINE ( str -- str ) {: s:str :}
   s s s" " CONFINE-AS ;

private

: MAP-COPY ( str -- ^u8 )
   {: s:str :}
   s STR:LEN 1+ map-anon 0= 0= if drop s STR:LEN 1+ s" a path copy" s" " REJECTION:MAP-PASS-FILE then
   {: fresh:^ :}
   s STR:DATA fresh s STR:LEN 1+ BYTE-COPY
   fresh ;

: SLOT-FIELD ( n -- ^^u8 )
   SLOT-A @ swap ptr-field ;

: SLOT-LENS ( -- ^n ) SLOT-U @ ;

: SLOT-U! ( n n -- )
   cells SLOT-LENS + ! ;

: SLOT-U@ ( n -- n )
   cells SLOT-LENS + @ ;

: SLOT-RELEASE ( n -- ) {: ix:n :}
   ix SLOT-U@ {: u:n :}
   u 0 > if
      ix SLOT-FIELD @ u 1+ munmap 0 < if
         s" source root: cannot release a saved path" EXIT-STATUS:IOERR die
      then
   then
   s" " STR:DATA ix SLOT-FIELD !
   0 ix SLOT-U! ;

: ROOT-ENTER ( str str -- str n )
   ROOT-CANON
   CANON-U @ {: u:n :}
   CANON-BUF u >str MAP-COPY {: fresh:^ :}
   CURRENT@
   SLOT-BASE @  SLOT-N @ SLOT-BASE !
   fresh u >str CURRENT! ;

\ The scope's current path at exit (its own, or one ROOT!, CD or POPPATH set) and
\ each path PUSHPATH saved in the scope are released once the caller's root is back.
: ROOT-LEAVE ( str n -- )
   {: old:str base:n :}
   CURRENT@ {: cur:str :}
   old CURRENT!
   cur STR:DATA cur STR:LEN 1+ munmap 0 < if
      s" source root: cannot release a root mapping" EXIT-STATUS:IOERR die
   then
   SLOT-N @ SLOT-BASE @ ?do i SLOT-RELEASE loop
   SLOT-BASE @ SLOT-N !
   base SLOT-BASE ! ;

\ Clears the token read last and answers it, so no record a scope's callback
\ makes stands at the call that opened the scope.
: TOKEN-CLEAR ( -- str )
   SRCLOC:TOKEN$ >str {: t:str :}
   NULL-PTR 0 SRCLOC:TOKEN!
   t ;

public

\ The caller's root is back before the scope's is released, on a throw too.
: WITH ( str [ -- ] -- ) {: s:str q :}
   s" SOURCE-ROOT:WITH" s ROOT-ENTER {: old:str base:n :}
   JOIN-BUF JOIN-U @ >str CURRENT$ COMPILE-READS:ROOT+
   TOKEN-CLEAR {: t:str :}
   q catch {: rc:n :}
   t STR:DATA t STR:LEN SRCLOC:TOKEN!
   old base ROOT-LEAVE
   rc 0= 0= if rc throw then ;

private

\ A current path is ROOT!'s mapping or POPPATH's, inside a scope also the scope's.
: RELEASE-CURRENT ( -- )
   CURRENT-U @ 0 > if
      CURRENT-PTR CURRENT-U @ 1+ munmap 0 < if
         s" source root: cannot release the current path" EXIT-STATUS:IOERR die
      then
   then
   s" " CURRENT! ;

CAST: >SLOTS ( ^u8 -- ^^u8 )

: SLOTS-NAME ( -- str ) s" the directory stack of `SOURCE-ROOT:PUSHPATH`" ;

: SLOT-GROW ( -- )
   SLOT-CAP @ {: oc:n :}
   oc 0= if
      SLOT-FIRST cells SLOTS-NAME ARENA-ALLOC-BYTES-FOR >SLOTS SLOT-A !
      SLOT-FIRST cells SLOTS-NAME ARENA-ALLOC-BYTES-FOR CELL-VIEW SLOT-U !
      SLOT-FIRST SLOT-CAP ! exit
   then
   SLOT-A @ oc cells oc 2 * cells SLOTS-NAME ARENA-BYTES-GROW-FOR SLOT-A !
   SLOT-U @ oc cells oc 2 * cells SLOTS-NAME ARENA-BYTES-GROW-FOR SLOT-U !
   oc 2 * SLOT-CAP ! ;

EXPORT SRCLOC:CURSOR
EXPORT SRCLOC:INPUT-END

\ The tokenizer reads a newline as a blank and a piped stdin session is one
\ buffer, so a bare CD would otherwise take the next line's first word as its
\ directory.
: LINE-BLANK? ( -- bool )
   CURSOR @  INPUT-END @ {: e:^ :}
   begin dup e < while
      dup c@ 10 = if drop INCLUDE-TRUE exit then
      dup c@ 32 > if drop INCLUDE-FALSE exit then
      1 +
   repeat
   drop INCLUDE-TRUE ;

\ Word w got the path a u that, alone or joined to the current root, is len bytes,
\ more than PATH-CAP.
: ROOT-LONG ( str str n -- ) {: w:str s:str len:n :}
   w INCLUDE-FALSE SRCLOC:SPELLED drop len PATH-CAP REJECTION:PATH-RANGE
   w s LOADER-PATH-AT if
      len s STR:LEN = if
         s" is too long"
      else
         s" is too long once joined to the current root"
      then REJECTION:EMIT-STR
   then
   REJECTION:HELP
   s" name a directory whose full path is at most " REJECTION:EMIT-STR
   PATH-CAP REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The directory ROOT! for word w, the one the program called, makes of the path
\ s against the root base: its spelling joined to base and its canonical path,
\ which lasts until the next canon. A path ROOT! rejects is rejected here.
: ROOT-CHECK ( str str str -- str str ) {: w:str s:str base:str :}
   w s s LOADER-PATH-CHECK
   s STR:LEN PATH-CAP > if w s s STR:LEN ROOT-LONG then
   base s JOIN {: p:str :}
   p STR:LEN PATH-CAP > if w s p STR:LEN ROOT-LONG then
   p ROOT-N {: n:n :}
   n -1 = if
      w s p s" does not resolve to a directory"
      s" name an existing directory" PATH-DIE
   then
   n -3 = if
      w s p s" is not a directory this process can search"
      s" name a directory, one this process may search" PATH-DIE
   then
   p CANON-BUF n >str ;

\ ROOT! for word w, the one the program called, against the root base.
: ROOT-SET ( str str str -- ) {: w:str s:str base:str :}
   w s base ROOT-CHECK {: p:str c:str :}
   p c COMPILE-READS:ROOT+
   c MAP-COPY {: fresh:^ :}
   RELEASE-CURRENT
   fresh c STR:LEN >str CURRENT! ;

public

\ The directory is the current root, searched first by a relative require, until
\ the load or WITH body it runs in ends. hb's directory and engine root stay.
: ROOT! ( str -- ) {: s:str :}
   s" SOURCE-ROOT:ROOT!" s CURRENT$ ROOT-SET ;
ROOT-MOVER

: CD ( -- )
   s" SOURCE-ROOT:CD" INCLUDE-FALSE SRCLOC:SPELLED drop {: w:str :}
   LINE-BLANK? if CURRENT$ type cr exit then
   w parse-name CURRENT$ ROOT-SET ;
ROOT-MOVER

\ An empty slot is the top-level root.
: PUSHPATH ( -- )
   SLOT-N @ SLOT-CAP @ >= if SLOT-GROW then
   SLOT-N @ {: ix:n :}
   CURRENT-U @ {: u:n :}
   u 0 > if CURRENT-PTR u >str MAP-COPY ix SLOT-FIELD ! then
   u ix SLOT-U!
   ix 1+ SLOT-N ! ;

: POPPATH ( -- )
   s" SOURCE-ROOT:POPPATH" INCLUDE-FALSE SRCLOC:SPELLED drop
   {: w:str :}
   SLOT-N @ SLOT-BASE @ = if
      s" E-SOURCE-ROOT" REJECTION:OPEN
      96 REJECTION:EMIT1  w REJECTION:EMIT-STR
      s" ` runs with no directory saved" REJECTION:EMIT-STR
      REJECTION:HELP
      s" save the current directory with `SOURCE-ROOT:PUSHPATH` first; " REJECTION:EMIT-STR
      s" a load or `SOURCE-ROOT:WITH` body pops only what it saved" REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   SLOT-N @ 1- {: ix:n :}
   RELEASE-CURRENT
   ix SLOT-U@ {: u:n :}
   u 0 > if ix SLOT-FIELD @ u >str CURRENT! then
   s" " STR:DATA ix SLOT-FIELD !
   0 ix SLOT-U!
   ix SLOT-N ! ;
ROOT-MOVER

;package

using SOURCE-ROOT

package LOADER

: INCLUDE-DIE ( str -- )
   EXIT-STATUS:IOERR die ;

public

\ The loader word, the source token t tu, has no path after it. It is written
\ through its help, and the caller stops it.
: NO-PATH ( str -- ) {: t:str :}
   t s" a path" t s" no path follows"
   REJECTION:MISSING-OPERAND
   s" write the file's path after the word, as " REJECTION:EMIT-STR
   s" `require src/lib/fs.f`" REJECTION:EMIT-STR ;

private

\ A loader word's parsed path of length u: a missing one is rejected at the word.
: INCLUDE-CHECK-PATH ( n -- ) {: u:n :}
   u 0 <= if
      SRCLOC:TOKEN$ >str NO-PATH  EXIT-STATUS:REJECTED REJECTION:STOP
   then ;

;package

package REQUIRE-REG
private
EXPORT ARENA-PAGES:ARENA-BYTES-GROW-FOR
EXPORT BOOT:data-base
EXPORT CHECK:CHAIN-ADD
EXPORT CHECK:CHAIN-AT
EXPORT CHECK:CHAIN-CUT
EXPORT CHECK:CHAIN-FIRST
EXPORT CHECK:CHAIN-HASH
EXPORT CHECK:CHAIN-NEXT
EXPORT LOADER:INCLUDE-DIE

$7FFFFFFFFFFFFFFF constant MAX-BYTES
$7FFFFFFFFFFFFFFF 3 cells / constant ENTRY-LIMIT
\ A mapped chunk's head is the previous chunk's address, its room and its used
\ count; its path bytes follow.
3 cells constant CHUNK-HEAD
MAX-BYTES CHUNK-HEAD - constant CHUNK-LIMIT

: FROZEN-REC ( n -- ^n )
   3 * cells FROZEN @ swap + ;

: FROZEN-LEN ( n -- n )
   FROZEN-REC CELL + @ ;

: FROZEN-SLOT ( n -- ^u8 ) {: idx:n :}
   FROZEN @ idx FROZEN-REC @ + ;

: ENTRY-PTR ( n -- ^^u8 )
   ENTRIES @ swap ptr-field ;

: ENTRY-PTR@ ( n -- ^u8 )
   ENTRY-PTR @ ;

: ENTRY-LEN-ADDR ( n -- ^n )
   ENTRY-LENS @ swap cells + ;

: ENTRY-LEN@ ( n -- n )
   ENTRY-LEN-ADDR @ ;

: ENTRY-ID-ADDR ( n -- ^n )
   ENTRY-IDS @ swap cells + ;

: FROZEN-BYTES ( n -- n )
   3 * cells ;

: ENTRY-NEW-CAP ( n -- n ) {: need:n :}
   need $40 max
   ENTRY-CAP @ ENTRY-LIMIT 2 / <= if ENTRY-CAP @ 2 * max then ;

\ Moves n cells of t from cell from up to cell to, the last cell first, so a
\ run that overlaps its old place keeps its cells.
: RUN-UP ( ^n n n n -- ) {: t:^ from:n to:n n:n :}
   n begin dup 0 > while
      1 - dup from + cells t + @  over to + cells t + !
   repeat drop ;

\ The mapping grows, then the ids and lens runs move up to their columns, ids
\ first, as the lens run may land on the ids' old cells; the old cells no run
\ holds now are cleared.
: ENTRY-GROW ( n -- ) {: need:n :}
   need ENTRY-NEW-CAP {: cap:n :}
   ENTRY-CAP @ {: oc:n :}
   ENTRIES @ oc 3 * cells cap 3 * cells s" the loader's entry table"
   ARENA-BYTES-GROW-FOR {: base:^ :}
   base BYTE-VIEW CELL-VIEW {: t:^ :}
   t oc 2 * cap 2 * oc RUN-UP
   t oc cap oc RUN-UP
   t oc cap oc 3 * min ARENA-CELLS-ZERO
   t cap oc + cap 2 * oc 3 * min ARENA-CELLS-ZERO
   base ENTRIES !
   base BYTE-VIEW cap cells + CELL-VIEW ENTRY-LENS !
   base BYTE-VIEW cap 2 * cells + CELL-VIEW ENTRY-IDS !
   cap ENTRY-CAP ! ;

: ENTRY-ENSURE ( n -- ) {: need:n :}
   need ENTRY-CAP @ > if need ENTRY-GROW then ;

: ENTRIES-RELEASE ( -- )
   ENTRY-CAP @ 0= if exit then
   ENTRIES @ ENTRY-CAP @ 3 * cells ARENA-UNMAP
   0 ENTRY-CAP ! ;

CAST: CHUNK-LINK ( ^n -- ^nullable<n> )

: CHUNK-PREV@ ( ^n -- nullable<n> )
   CHUNK-LINK @ ;

: CHUNK-PREV! ( nullable<n> ^n -- )
   CHUNK-LINK ! ;

: CHUNK-ROOM@ ( ^n -- n )
   CELL + @ ;

: CHUNK-USED@ ( ^n -- n )
   2 cells + @ ;

: CHUNK-USED! ( n ^n -- )
   2 cells + ! ;

: CHUNK-DATA ( ^n -- ^u8 )
   byte-view CHUNK-HEAD + ;

: CHUNK-BYTES ( ^n -- n )
   CHUNK-ROOM@ CHUNK-HEAD + ;

: CHUNK-NEW-ROOM ( n -- n ) {: u:n :}
   CHUNK @ MATCH nullable
      none OF u $1000 max ENDOF
      some OF CHUNK-ROOM@ {: old:n :}
         old CHUNK-LIMIT 2 / <= if old 2 * u max else u then ENDOF
   ;MATCH ;

: CHUNK-NEW ( n -- ^n )
   CHUNK-NEW-ROOM {: room:n :}
   room CHUNK-HEAD + map-anon 0 <> if
      drop room CHUNK-HEAD + s" a path chunk" s" " REJECTION:MAP-PASS-FILE
   then
   CELL-VIEW {: fresh:^ :}
   CHUNK @ fresh CHUNK-PREV!
   room fresh CELL + !
   0 fresh CHUNK-USED!
   fresh NULLABLE:SOME CHUNK !
   fresh ;

\ The chunk u more bytes go in: the newest if they fit, else a new one.
: CHUNK-FOR ( n -- ^n ) {: u:n :}
   CHUNK @ MATCH nullable
      none OF u CHUNK-NEW ENDOF
      some OF {: c:^ :}
         u c CHUNK-ROOM@ c CHUNK-USED@ - > if u CHUNK-NEW else c then ENDOF
   ;MATCH ;

: CHUNK-SPACE ( n -- ^u8 ) {: u:n :}
   u CHUNK-FOR {: chunk:^ :}
   chunk CHUNK-USED@ {: used:n :}
   used u + chunk CHUNK-USED!
   chunk CHUNK-DATA used + ;

: CHUNK-UNMAP ( ^n -- )
   dup CHUNK-BYTES munmap 0 < if
      s" require: cannot release a path chunk" INCLUDE-DIE
   then ;

\ Unmaps chunk c and every chunk before it.
: CHUNKS-UNMAP ( nullable<n> -- )
   MATCH nullable
      none OF ENDOF
      some OF dup CHUNK-PREV@ swap CHUNK-UNMAP RECURSE ENDOF
   ;MATCH ;

: CHUNKS-RELEASE ( -- )
   CHUNK @ CHUNKS-UNMAP
   NULLABLE:NONE CHUNK ! ;

: CHUNK-CONTAINS? ( ^n ^u8 -- bool ) {: chunk:^ path:^ :}
   path chunk CHUNK-DATA - {: off:n :}
   off 0 >= off chunk CHUNK-ROOM@ < and ;

: CHUNK-TRIM-TO ( ^n str -- ) {: chunk:^ path:str :}
   path STR:DATA chunk CHUNK-DATA - path STR:LEN + chunk CHUNK-USED!
   chunk NULLABLE:SOME CHUNK ! ;

\ Trims to the chunk from c back that holds path, unmapping the newer ones.
: CHUNKS-TRIM-FROM ( nullable<n> str -- ) {: c path:str :}
   c MATCH nullable
      none OF ENDOF
      some OF {: k:^ :}
         k path STR:DATA CHUNK-CONTAINS? if
            k path CHUNK-TRIM-TO
         else
            k CHUNK-PREV@  k CHUNK-UNMAP  path RECURSE
         then ENDOF
   ;MATCH ;

: CHUNKS-TRIM ( str -- ) CHUNK @ swap CHUNKS-TRIM-FROM ;

: ROUND-CELL ( n -- n ) {: bytes:n :}
   bytes CELL mod {: rem:n :}
   rem 0= if bytes exit then
   bytes CELL rem - + ;

: CLAMP ( -- )
   PREFIX-N @ REQUIRE-N @ > if REQUIRE-N @ PREFIX-N ! then ;

\ Chained entry i is entry i, keyed by its path's hash, for the first INDEX-N
\ entries; scratch, so a started image indexes them at its first lookup.
TABLE-BASE INDEX-P  SCRATCH-VARIABLE INDEX-CAP  SCRATCH-VARIABLE INDEX-N
3 constant INDEX-WIDTH
: INDEX ( -- ^^n ^n ^n n ) INDEX-P INDEX-CAP INDEX-N INDEX-WIDTH ;
: INDEX-CELL ( n n -- ^n ) swap INDEX-P INDEX-WIDTH CHAIN-AT swap cells + ;

\ Runs before entry n or a later one is dropped or moved, else a lookup misses it.
: INDEX-CUT ( n -- ) {: keep:n :}
   keep INDEX-N @ < if keep INDEX CHAIN-CUT then ;

: LIVE-BYTES ( -- n )
   0 REQUIRE-N @ 0 ?do
      i PREFIX-N @ < if i FROZEN-LEN else i ENTRY-LEN@ then +
   loop ;

: PACK-BYTES ( n -- n ) REQUIRE-N @ FROZEN-BYTES + ;

: PAD-BYTES ( ^u8 -- n )
   data-base - negate CELL 1- and ;

: TOTAL-BYTES ( n n -- n ) + ROUND-CELL ;

public

: SLOT ( n -- ^u8 ) {: idx:n :}
   idx PREFIX-N @ < if idx FROZEN-SLOT else idx ENTRY-PTR@ then ;

: LEN ( n -- n ) {: idx:n :}
   idx PREFIX-N @ < if idx FROZEN-LEN else idx ENTRY-LEN@ then ;

\ Entry idx's file id: 0 for an entry no require or end file minted one for.
: ID ( n -- n ) {: idx:n :}
   idx PREFIX-N @ < if idx FROZEN-REC 2 cells + @ exit then
   idx ENTRY-ID-ADDR @ ;

: APPEND ( str -- ) {: s:str :}
   REQUIRE-N @ {: idx:n :}
   idx 1+ ENTRY-ENSURE
   s STR:LEN CHUNK-SPACE {: path:^ :}
   s STR:DATA path s STR:LEN BYTE-COPY
   path idx ENTRY-PTR !
   s STR:LEN idx ENTRY-LEN-ADDR !
   0 idx ENTRY-ID-ADDR !
   idx 1+ REQUIRE-N ! ;

\ APPEND of a file the image carries, which a build's end file mints its id
\ for: the entries' order is their ids'.
: APPEND-FILE ( str -- ) {: s:str :}
   s APPEND
   s s" " REQUIRES:MINT  REQUIRE-N @ 1- ENTRY-ID-ADDR ! ;

: REWIND ( n -- ) {: keep:n :}
   keep INDEX-CUT
   keep PREFIX-N @ <= if
      CHUNKS-RELEASE
   else
      keep 1- dup ENTRY-PTR@ swap ENTRY-LEN@ >str CHUNKS-TRIM
   then
   keep REQUIRE-N !
   CLAMP ;

\ Four other cells are cursors into the entries; a bare REQUIRE-N ! would leave them
\ past the new end.
: TRUNCATE ( n -- )
   {: keep:n :}
   keep 0 < keep REQUIRE-N @ > or if
      s" require: truncate outside the registry" EXIT-STATUS:INTERNAL die
   then
   keep REWIND
   REQUIRE-BASE @ keep > if keep REQUIRE-BASE ! then
   REQUIRE-SAVE-N @ keep > if keep REQUIRE-SAVE-N ! then
   REQUIRE-SAVE-BASE @ keep > if keep REQUIRE-SAVE-BASE ! then ;

: MARK ( -- n ) REQUIRE-N @ ;

\ A failed require may have loaded a child in a reader or unit callback before
\ entering evaluation. Those child definitions survive that failure; remove
\ only the parent's provisional entry and keep later entries in order.
: REMOVE ( n -- )
   {: idx:n :}
   idx REQUIRE-N @ 1- = if
      idx REWIND
   else
      idx INDEX-CUT
      REQUIRE-N @ idx 1+ ?do
         i ENTRY-PTR@ i 1- ENTRY-PTR !
         i ENTRY-LEN@ i 1- ENTRY-LEN-ADDR !
         i ENTRY-ID-ADDR @ i 1- ENTRY-ID-ADDR !
      loop
      -1 REQUIRE-N +!
   then
   REQUIRE-BASE @ idx > if -1 REQUIRE-BASE +! then
   REQUIRE-SAVE-N @ idx > if -1 REQUIRE-SAVE-N +! then
   REQUIRE-SAVE-BASE @ idx > if -1 REQUIRE-SAVE-BASE +! then ;

\ Capture packs the live entries once; no process pointer enters the DATA block.
\ An unchanged or discarded suffix keeps the prior block and DATA extent.
: PERSIST ( -- )
   REQUIRE-N @ PREFIX-N @ <= if
      CHUNKS-RELEASE
      ENTRIES-RELEASE
      CLAMP
      exit
   then
   LIVE-BYTES PACK-BYTES {: bytes:n :}
   here {: start:^ :}
   start PAD-BYTES {: pad:n :}
   bytes pad TOTAL-BYTES {: total:n :}
   total allot
   start pad + {: fresh:^ :}
   REQUIRE-N @ FROZEN-BYTES
   REQUIRE-N @ 0 ?do
      {: cursor:n :}
      i LEN {: u:n :}
      i SLOT fresh cursor + u BYTE-COPY
      cursor fresh i 3 * cells + CELL-VIEW !
      u fresh i 3 * 1+ cells + CELL-VIEW !
      i ID fresh i 3 * 2 + cells + CELL-VIEW !
      cursor u +
   loop drop
   CHUNKS-RELEASE
   ENTRIES-RELEASE
   fresh FROZEN !
   REQUIRE-N @ PREFIX-N ! ;

private

: REQUIRE-BYTE= ( ^u8 n n -- bool ) {: a:^ idx:n i:n :}
   a i ZBYTE@ idx SLOT i ZBYTE@ = ;

: REQUIRE-PATH= ( str n -- bool ) {: s:str idx:n :}
   idx LEN s STR:LEN <> if INCLUDE-FALSE exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA idx rot REQUIRE-BYTE= 0= if drop INCLUDE-FALSE exit then
      1+
   repeat drop INCLUDE-TRUE ;

: INDEX-SYNC ( -- )
   begin INDEX-N @ REQUIRE-N @ < while
      FNV:BASIS  INDEX-N @ dup SLOT swap LEN >str  FNV:BYTES  INDEX CHAIN-ADD drop
   repeat ;

: INDEX-SAME? ( n n str -- bool ) {: e:n h:n s:str :}
   e CHAIN-HASH INDEX-CELL @ h = 0= if INCLUDE-FALSE exit then
   s e REQUIRE-PATH= ;

\ The first entry from lo below hi holding path s, or -1. A chain lists its
\ entries newest first, so the walk keeps the last match and stops below lo.
: ENTRY-IN ( str n n -- n ) {: s:str lo:n hi:n :}
   INDEX-SYNC
   INDEX-N @ 0= if -1 exit then
   FNV:BASIS s FNV:BYTES {: h:n :}
   -1  h INDEX CHAIN-FIRST
   begin dup 0 <> while
      1 -
      dup lo < if drop exit then
      dup hi < if dup h s INDEX-SAME? if nip dup then then
      CHAIN-NEXT INDEX-CELL @
   repeat drop ;

public

\ The known entry holding path a u, or -1. An entry is its canonical path, which is
\ absolute where a portable name below the engine root never is, so the two never meet.
: ENTRY-OF ( str -- n ) {: s:str :}
   s REQUIRE-BASE @ REQUIRE-N @ ENTRY-IN ;

private

: REQUIRE-KNOWN? ( str -- bool ) ENTRY-OF 0 >= ;

;package

\ Who hears of each loader act: the log below, a check's facts, or neither.
package SOURCE-EVENT
private

\ Bits: KEPT, each event is recorded; WATCHED, each is told to WATCHER.
1 constant KEPT
2 constant WATCHED
variable EVENT-ON-V
TYPED-VARIABLE WATCHER [ str str n n -- ] SCRATCH-ONLY
\ States only WATCHER hears, each of a path a rejection names.
2 constant STATE-MISSING
3 constant STATE-UNREAD

\ From here on q takes each event: the request, its path, its kind and state.
: OBSERVE ( [ str str n n -- ] -- )
   WATCHER !  EVENT-ON-V @ WATCHED or EVENT-ON-V ! ;

\ Tells WATCHER of an event; that of a path a rejection names has kind 0.
: TELL ( str str n n -- ) {: s:str path:str kd:n st:n :}
   EVENT-ON-V @ WATCHED and 0<> if s path kd st WATCHER @ execute then ;

;package

package SOURCE-ROOT
EXPORT REQUIRE-REG:ENTRY-IN
EXPORT SOURCE-EVENT:STATE-MISSING
EXPORT SOURCE-EVENT:STATE-UNREAD
EXPORT SOURCE-EVENT:TELL
EXPORT REQUIRE-REG:REQUIRE-BOOT-LIMIT
EXPORT REQUIRE-REG:REQUIRE-KNOWN?
private

: LOADED? ( str -- bool ) {: s:str :}
   s PROGRAM? if INCLUDE-TRUE exit then
   s REQUIRE-KNOWN? ;

\ The running engine's path: on macOS the one execve received, in the
\ executable_path= string the kernel lays past envp's terminator; on Windows
\ its current one, in the same string the boot lays there; on Linux
\ /proc/self/exe. Each names the engine, not the script, for a `#!` program
\ file. proc_pidpath needs FUNCTION:, which this layer cannot use.
: ENVP-END ( -- n )
   0 begin dup ENVP 0= 0= while 1+ repeat 1+ ;

\ The strings past envp's terminator can be empty, so the scan ends at the
\ null pointer.
: EXE-PATH$ ( -- str )
   ENVP-BASE 0= if s" " exit then
   ENVP-END begin dup ENVP 0= 0= while
      dup ENVP s" executable_path" env-match dup 0< 0= if
         swap ENVP swap ENV-STR exit
      then
      drop 1+
   repeat drop s" " ;

\ `%` in CANON-BUF, as a length. 0 when there is no path, it is longer than
\ PATH-CAP or realpath rejects it; never a throw: the length is checked before
\ CANON-N, and neither path holds a NUL.
: EXE-ROOT ( str -- n ) {: s:str :}
   s STR:LEN 0= s STR:LEN PATH-CAP > or if 0 exit then
   s CANON-N {: n:n :}
   n 0 <= if 0 exit then
   CANON-BUF CANON-BUF n >str PARENT-U >str PARENT-U ;

: TREE? ( str -- bool )
   0 REQUIRE-REG:SLOT 0 REQUIRE-REG:LEN >str JOIN ZPATH-OF 0 access 0= ;

\ The type of the file at a NUL-terminated path, as FS-ABI:S-IFREG names one;
\ 0 when it is missing.
: FILE-TYPE ( ^u8 -- n ) COMPILE-READS:STAMP drop nip 32 rshift ;

: SHEBANG? ( str -- bool ) {: s:str :}
   s STR:LEN 2 < if INCLUDE-FALSE exit then
   s STR:DATA c@ $23 =  s STR:DATA 1 + c@ $21 =  and ;

\ Whether src, the bytes the loader read of `hb prog.f`'s file, start `#!`.
: COMMAND? ( str -- bool ) {: src:str :}
   PROGRAM-ARG @ 0= if INCLUDE-FALSE exit then
   src SHEBANG? ;

\ Whether the program file is a command, as ENGINE-INIT found it; the working
\ directory is never a command's root.
TYPED-VARIABLE ENGINE-CMD bool SCRATCH-ONLY

\ The root's length in CANON-BUF, 0 for the working directory; a command
\ skips the working directory's tree, whose libraries need not match hb.
: ENGINE-FIND-FOR ( str bool -- n )
   {: exe:str cmd:bool :}
   cmd ENGINE-CMD !
   REQUIRE-BOOT-LIMIT 0= if 0 exit then
   cmd 0= if CWD-BARE$ TREE? if 0 exit then then
   exe EXE-ROOT {: n:n :}
   n 0= if 0 exit then
   CANON-BUF n >str TREE? 0= if 0 exit then
   n ;

\ A target with no executable path, as Wasm, loads no source.
: ENGINE-FIND ( bool -- n ) {: cmd:bool :}
   HB-TARGET-MACOS? HB-TARGET-WINDOWS? or if
      EXE-PATH$ cmd ENGINE-FIND-FOR exit
   then
   HB-TARGET-LINUX? if
      s" /proc/self/exe" cmd ENGINE-FIND-FOR exit
   then
   s" include: no engine path on this target" EXIT-STATUS:INTERNAL die ;

\ Every program reads the working directory, which requires.f names files
\ below; first, as CWD-READ reuses the CANON-BUF ENGINE-FIND answers in.
: ENGINE-INIT ( bool -- ) {: cmd:bool :}
   ENGINE-READ @ 0= 0= if exit then
   CWD-INIT
   cmd ENGINE-FIND {: n:n :}
   CANON-BUF ENGINE-BUF n BYTE-COPY
   n ENGINE-U !
   1 ENGINE-READ ! ;

public

\ The working directory if it is a Habu tree and the program file does not
\ start `#!`, or if hb lies in no tree, else hb's tree; derived once.
: ENGINE$ ( -- str )
   INCLUDE-FALSE ENGINE-INIT
   ENGINE-U @ 0= if CWD-BARE$ else ENGINE-BUF ENGINE-U @ >str then {: s:str :}
   s COMPILE-READS:ENGINE+  s ;

\ Override the fallback root; the caller restores the old one after its load.
: ENGINE! ( str -- ) {: s:str :}
   s" SOURCE-ROOT:ENGINE!" s ROOT-CANON
   CANON-BUF ENGINE-BUF CANON-U @ BYTE-COPY
   CANON-U @ ENGINE-U !
   1 ENGINE-READ ! ;
ROOT-MOVER

private

\ A new id for the file at path a u, whose requires resolve under root.
: FILE-ID ( str str -- n ) {: s:str root:str :}
   root ENGINE$ STR:= if s ENGINE$ RELATIVE else s then {: p:str :}
   p PATH-ROOT-END 0 > if root else ENGINE$ then {: r:str :}
   p r REQUIRES:MINT ;

: REQUEST! ( str -- ) {: s:str :}
   s CHECK
   s STR:LEN REQUEST-FIT  s STR:DATA REQUEST-BUF s STR:LEN BYTE-COPY s STR:LEN REQUEST-U ! ;

: REQUEST$ ( -- str ) REQUEST-BUF REQUEST-U @ >str ;

\ The boot entry from `first` on holding a u, or -1; a boot entry is its portable
\ name, so this reads the registry itself.
: BOOT-ENTRY-OF ( str n -- n ) {: s:str first:n :}
   s first REQUIRE-BOOT-LIMIT ENTRY-IN ;

: CANDIDATE$ ( -- str ) CANDIDATE-BUF CANDIDATE-U @ >str ;

\ A request spelled under a root, normalized but not resolved, in NORMAL-BUF: no
\ longer than the join and a leading `/`, which may outrun PATH-CAP.
: UNDER ( str str -- str )
   JOIN {: j:str :}
   j j STR:LEN 1+ NORMALIZE-LIMIT
   NORMAL-BUF NORMAL-U @ >str ;

\ CANONICAL of req under root; a missing path's walk may start after the root of
\ a relative req, unless the root is bare, as `/` ends in its own separator.
: ROOT-CANONICAL ( str str -- str bool ) {: root:str req:str :}
   root req JOIN ABSOLUTE!
   req PATH-ROOT-END 0 =  root BARE-ROOT? 0=  and if root STR:LEN else 0 then
   JOIN-CANONICAL ;

: KEPT-CANONICAL ( str str -- str bool ) {: root:str req:str :}
   OS-CANON? 0= if root req ROOT-CANONICAL exit then
   root req FOUND-FIND if NORMAL-SET INCLUDE-TRUE exit then drop
   root req ROOT-CANONICAL {: path:str exists:bool :}
   exists if root req path FOUND-KEEP then
   path exists ;

\ The frozen entry from `first` on whose engine-root copy the candidate is, or -1;
\ the request spelled under the root counts only if it resolves to the candidate.
: BOOT-MATCH ( str str str n -- str n )
   {: s:str root:str req:str first:n :}
   first REQUIRE-BOOT-LIMIT >= if s -1 exit then
   s root RELATIVE first BOOT-ENTRY-OF {: entry:n :}
   entry 0 >= if s entry exit then
   s STR:LEN CANDIDATE-U ! s STR:DATA CANDIDATE-BUF s STR:LEN BYTE-COPY
   root req UNDER root BELOW? if
      NORMAL-BUF NORMAL-U @ >str root RELATIVE first BOOT-ENTRY-OF {: under:n :}
      under 0 >= if
         NORMAL-BUF NORMAL-U @ >str root RELATIVE req STR:= if
            root req KEPT-CANONICAL drop
         else
            NORMAL-BUF NORMAL-U @ >str CANONICAL drop
         then
         CANDIDATE$ STR:= if CANDIDATE$ under exit then
         CANDIDATE$ -1 exit
      then
   then
   CANDIDATE$ -1 ;

\ Whether a candidate under any root is the engine root's copy of a frozen entry: one
\ reached through a parent directory or a symlinked working directory still is.
: BOOT-CANDIDATE ( str str str n -- str bool )
   BOOT-MATCH 0 >= ;

\ REQUEST$ under root: its path, whether it is known, whether a search stops there.
\ realpath's found path is reused until the canon changes; a miss is asked again.
: CANDIDATE ( str n -- str bool bool )
   {: first:n :}
   dup OWNER!
   REQUEST$ KEPT-CANONICAL {: exists:bool :}
   dup LOADED? {: known:bool :}
   known 0= if
      ENGINE$ REQUEST$ first BOOT-CANDIDATE
   else known then
   dup exists or ;

: ENGINE-SEARCHED? ( -- bool ) ENGINE$ CURRENT$ STR:= 0= ;
: CWD-SEARCHED? ( -- bool )
   CWD$ CURRENT$ STR:= CWD$ ENGINE$ STR:= or 0=
   ENGINE-CMD @ 0= and ;

\ A relative request's roots in order, each once: its owner, the engine root,
\ then the working directory. The first root whose candidate stops the search
\ answers, found; when none does, the owner's answer, not found, names the
\ missing file. So a library the owner lacks is the engine's whatever the
\ working directory holds, and the working directory answers only what neither
\ holds: an application's entry below its tree, run from the tree, requires the
\ tree's files by their tree-relative names.
: SEARCH-ROOTS ( n -- str bool bool )
   {: first:n :}
   CURRENT$ first CANDIDATE dup if exit then 2drop drop
   ENGINE-SEARCHED? if
      ENGINE$ first CANDIDATE dup if exit then 2drop drop
   then
   CWD-SEARCHED? if
      CWD$ first CANDIDATE dup if exit then 2drop drop
   then
   CURRENT$ first CANDIDATE ;

\ A missing file's directory need not be a root at all (missing, a file,
\ unsearchable), so its answer keeps the current root.
: ABS-OWNER ( str bool -- )
   {: s:str exists:bool :}
   s CURRENT$ BELOW? if CURRENT$ OWNER! exit then
   s ENGINE$ BELOW? if ENGINE$ OWNER! exit then
   s CWD$ BELOW?  ENGINE-CMD @ 0=  and if CWD$ OWNER! exit then
   exists 0= if CURRENT$ OWNER! exit then
   s DIRNAME OWNER! ;

\ The file a require of REQUEST$ selects, with frozen entries counted from entry
\ `first`, whether it is known and whether it was found.
: SELECT ( n -- str bool bool )
   {: first:n :}
   REQUEST$ PATH-ROOT-END 0 > if
      REQUEST$ CANONICAL {: exists:bool :}
      dup exists ABS-OWNER
      dup LOADED? {: known:bool :}
      known 0= if
         ENGINE$ REQUEST$ first BOOT-CANDIDATE
      else known then
      dup exists or exit
   then
   first SEARCH-ROOTS ;

\ Frozen entries count from REQUIRE-BASE, as a require's do; a spelling too long
\ once resolved, or one a supplied canon answers badly, selects nothing.
: SELECT-UNDER ( str str -- str bool ) {: r:str s:str :}
   CURRENT@ {: cur:str :}
   REJECTION:QUIET@ 1 + REJECTION:QUIET!
   [: r CURRENT!  s REQUEST!  REQUIRE-BASE @ SEARCH-ROOTS ;]
   catch {: rc:n :}
   REJECTION:QUIET@ 1 - REJECTION:QUIET!
   cur CURRENT!
   rc 0= if nip exit then
   drop drop drop
   rc E-PATH-RANGE =  rc EXIT-STATUS:REJECTED =  or
   0= if rc throw then
   s" " INCLUDE-FALSE ;

: SELECTED-INSTALL ( -- ) [: SELECT-UNDER ;] is REQUIRES:SELECTED ;
SELECTED-INSTALL

\ The source token an open that fails stands at: LOAD-RUN binds its caller's
\ request token, or the running step's for one no frame holds; RUN-PROGRAM, WITH-BYTES and
\ WITH-SUPPLIED bind it empty. Each binds it for its load and puts the
\ previous one back when the load ends.
TYPED-VARIABLE REQUEST-AT str SCRATCH-ONLY

public

\ The label of errno e, and the os error its record names: e where the label
\ does not name e, else 0.
: ERRNO-WHY$ ( n -- str n ) {: e:n :}
   e 2 = if s" no such file" 0 exit then
   e 13 = if s" permission denied" 0 exit then
   e 20 = if s" a directory in the path is a file" 0 exit then
   e 21 = if s" is a directory" 0 exit then
   e 5 = if s" input/output error" 0 exit then
   e 23 = e 24 = or if s" too many open files" 0 exit then
   e 12 = if s" out of memory" 0 exit then
   s" the system call failed" e ;

\ Writes why, then os error e unless e is 0, as Rust names an OS error.
: UNREAD-WHY ( str n -- ) {: why:str e:n :}
   why REJECTION:EMIT-STR
   e 0= if exit then
   s"  (os error " REJECTION:EMIT-STR  e REJECTION:EMIT-N  41 REJECTION:EMIT1 ;

private

\ Writes a u as one single-quoted shell word: each `'` in it closes the quote,
\ is written escaped and reopens it, so no path byte acts in a shell.
: SH-QUOTED ( str -- ) {: s:str :}
   39 REJECTION:EMIT1
   s STR:LEN 0 ?do
      s STR:DATA i + c@ dup 39 = if drop s" '\''" REJECTION:EMIT-STR else REJECTION:EMIT1 then
   loop
   39 REJECTION:EMIT1 ;

\ The help for path, whose open or read failed with errno e. EACCES's names no
\ owner: Habu looks none up, and the reader knows whose file it is.
: OPEN-HELP ( str n -- ) {: path:str e:n :}
   e 2 = if s" create the file or correct the path" REJECTION:EMIT-STR exit then
   e 13 = if
      s" if the file is yours, make it readable with `chmod u+r " REJECTION:EMIT-STR
      path SH-QUOTED
      s" `; else ask its owner to let you read it" REJECTION:EMIT-STR exit
   then
   e 20 = if
      s" correct the path, so that each name in it before the last is a directory"
      REJECTION:EMIT-STR exit
   then
   e 21 = if s" name a source file, not a directory" REJECTION:EMIT-STR exit then
   e 23 = if
      s" close files other processes hold, or raise the system's open-file limit " REJECTION:EMIT-STR
      s" (fs.file-max on Linux, kern.maxfiles on macOS)" REJECTION:EMIT-STR exit
   then
   e 24 = if
      s" raise the hard open-file limit (`ulimit -Hn`, which needs privilege), " REJECTION:EMIT-STR
      s" or close files this process holds open" REJECTION:EMIT-STR exit
   then
   e 12 = if s" free memory, then load it again" REJECTION:EMIT-STR exit then
   s" check that the file exists and is readable" REJECTION:EMIT-STR ;

\ The record of path, not read to its end, labelled why and os error e; at t tu
\ with path in a note labelled note, or at the running step; else unplaced;
\ written through its help.
: UNREAD-OS-RECORD ( str str str n str -- )
   {: t:str path:str why:str e:n note:str :}
   t path 0 STATE-UNREAD TELL
   s" E-UNREADABLE-SOURCE" REJECTION:OPEN
   s" cannot read `" REJECTION:EMIT-STR
   t STR:LEN 0=  t REQUEST$ STEPPED?  or if
      path REJECTION:EMIT-STR  s" `: " REJECTION:EMIT-STR
      why e UNREAD-WHY
      t STR:LEN 0 <> if t REJECTION:AT  RUN-LOOKED then
      REJECTION:HELP exit
   then
   t REJECTION:EMIT-STR  96 REJECTION:EMIT1
   t REJECTION:AT  why e UNREAD-WHY
   note REJECTION:NOTE  path REJECTION:EMIT-STR
   REJECTION:HELP ;

: UNREAD-RECORD ( str str str -- ) 0 s" resolved" UNREAD-OS-RECORD ;

\ EISDIR for a path that names a directory, else e: an open of a directory
\ without read permission fails EACCES, but a stat of it succeeds.
: SOURCE-ERRNO ( str n -- n )
   {: path:str e:n :}
   path ZPATH-OF FILE-TYPE FS-ABI:S-IFDIR = if 21 exit then e ;

public

\ Rejects path, found but failing its open or a read with errno e, at t tu, else
\ unplaced. Public so a walk that reads a found file rejects it with its record.
: UNREADABLE-SOURCE ( str str n -- )
   {: t:str path:str e:n :}
   path e SOURCE-ERRNO {: why:n :}
   t path why ERRNO-WHY$ s" resolved" UNREAD-OS-RECORD
   path why OPEN-HELP
   EXIT-STATUS:IOERR REJECTION:STOP ;

\ The file path changed while it was read, so its bytes may be no single
\ version of it. Placed as UNREADABLE-SOURCE places its record.
: CHANGED-SOURCE ( str str -- )
   s" changed while it was read" UNREAD-RECORD
   s" load it again once nothing is writing it" REJECTION:EMIT-STR
   EXIT-STATUS:IOERR REJECTION:STOP ;

\ The file path is a stream, not a regular file, so a reader that stamps what
\ it reads cannot stamp it. Placed as UNREADABLE-SOURCE places its record.
: UNSTAMPED-SOURCE ( str str -- )
   s" is not a regular file" UNREAD-RECORD
   s" load a regular file, whose bytes a stamp can name" REJECTION:EMIT-STR
   EXIT-STATUS:IOERR REJECTION:STOP ;

\ READ-STAMPED rejects a stream put at path after this stamp.
: STAMP-SOURCE ( str str -- n n n )
   {: t:str path:str :}
   path ZPATH-OF COMPILE-READS:STAMP {: sec:n ns:n size:n :}
   sec ns size COMPILE-READS:STABLE? 0= if t path UNSTAMPED-SOURCE then
   sec ns size ;

private

: INCLUDE-ERRNO ( -- n )   data-base FS-ABI:ERRNO-OFF + @ ;

create OPEN-STAT FS-ABI:STAT-BYTES SCRATCH-ALLOT

\ 21 is EISDIR, the errno a read of a directory answers.
: REGULAR-ONLY ( str str n -- ) {: t:str path:str fd:n :}
   fd OPEN-STAT fstat64 0 < if INCLUDE-ERRNO fd close t path rot UNREADABLE-SOURCE then
   OPEN-STAT FS-ABI:STAT-MODE-OFF + {: m:^ :}
   m c@  m 1 + c@ 256 * or  FS-ABI:S-IFMT and {: k:n :}
   k FS-ABI:S-IFREG = if exit then
   fd close
   k FS-ABI:S-IFDIR = if t path 21 UNREADABLE-SOURCE then
   t path UNSTAMPED-SOURCE ;

create PAST-BYTE 1 allot

: CLOSE-CHANGED ( str str n -- ) close CHANGED-SOURCE ;

: READ-SOME ( str str n ^u8 n -- n )
   {: t:str path:str fd:n dst:^ n:n :}
   fd dst n >span read {: got:n :}
   got 0 < if INCLUDE-ERRNO fd close t path rot UNREADABLE-SOURCE then
   got ;

: FILL-STEP ( n str str n ^u8 n -- n )
   {: done:n t:str path:str fd:n dst:^ size:n :}
   t path fd dst done + size done - READ-SOME {: got:n :}
   got 0= if t path fd CLOSE-CHANGED then
   done got + ;

public

\ Reads path's size bytes into dst; a file whose bytes or stamp are not the
\ ones sec ns size names is rejected at t as changed while it was read. A FIFO
\ or a device put at path since its stamp blocks no open; O_NONBLOCK changes no
\ read of a regular file.
: READ-STAMPED ( str str ^u8 n n n -- )
   {: t:str path:str dst:^ sec:n ns:n size:n :}
   path ZPATH-OF open-nowait {: fd:n :}
   fd 0 < if t path INCLUDE-ERRNO UNREADABLE-SOURCE then
   t path fd REGULAR-ONLY
   0 begin dup size < while t path fd dst size FILL-STEP repeat drop
   t path fd PAST-BYTE 1 READ-SOME 0 > if t path fd CLOSE-CHANGED then
   fd close
   path ZPATH-OF COMPILE-READS:STAMP {: sec2:n ns2:n size2:n :}
   sec sec2 = ns ns2 = and size size2 = and 0= if t path CHANGED-SOURCE then ;

private

: RESOLVED-U ( n -- n ) DENIED-PATH swap >str 0 CANON-PREFIX ;

HB-TARGET-WINDOWS? 0= [if]
: SLASHES-END ( n n -- n ) {: w:n i:n :}
   i begin dup w < while
      dup DENIED-PATH + c@ 47 = 0= if exit then
      1+
   repeat ;

\ The w-byte DENIED-PATH with the link after its k-byte prefix, real path in
\ CANON-BUF, followed: the length, 0 for no link or a target past PATH-CAP.
: LINK-NEXT ( n n -- n )
   {: w:n k:n :}
   w k SLASHES-END {: c:n :}
   c w >= if 0 exit then
   DENIED-PATH w >str c SEG-END {: e:n :}
   CANON-U @ {: r:n :}
   DENIED-PATH c + e c - >str SEG-PATH {: lu:n :}
   WORK-BUF lu >str ZPATH-OF  PATH-BYTES WORK-FIT
   WORK-BUF PATH-BYTES >span readlink {: t:n :}
   t 1 <  t PATH-BYTES >=  or if 0 exit then
   WORK-BUF c@ 47 = if 0 else lu e c - - then {: head:n :}
   head t + w e - + {: total:n :}
   t w e - + WORK-FIT
   DENIED-PATH e + WORK-BUF t + w e - BYTE-COPY
   total DENIED-FIT
   head 0 > if
      CANON-BUF DENIED-PATH r BYTE-COPY
      head r > if 47 DENIED-PATH r + c! then
   then
   WORK-BUF DENIED-PATH head + total head - BYTE-COPY  total ;
[then]

HB-TARGET-WINDOWS? [if]
\ The Windows kernel has no readlink: the walk ends at the prefix the canon
\ resolves.
: LINK-NEXT ( n n -- n ) 2drop 0 ;
[then]

\ The walk of the w-byte DENIED-PATH after links links: the longest prefix the
\ canon resolves either denies search or is followed by the link to replace.
: DENIED-FROM ( n n -- str ) {: w:n links:n :}
   w RESOLVED-U {: k:n :}
   k 0= if DENIED-PATH 0 >str exit then
   CANON-U @ {: r:n :}
   r ENGINE-DIR? 0= INCLUDE-ERRNO 13 = and if
      r DENIED-FIT  CANON-BUF DENIED-PATH r BYTE-COPY  DENIED-PATH r >str exit
   then
   links 40 >= if DENIED-PATH 0 >str exit then
   w k LINK-NEXT {: next:n :}
   next 0= if DENIED-PATH 0 >str exit then
   next links 1+ RECURSE ;

\ The real directory whose search denied a lookup of path, symlinks followed;
\ 0 when no lookup is denied or the walk cannot reach that directory.
: SEARCH-DENIED ( str -- str ) {: s:str :}
   s STR:LEN DENIED-FIT  s STR:DATA DENIED-PATH s STR:LEN BYTE-COPY
   s STR:LEN 0 DENIED-FROM ;

\ Rejects the joined path a denied lookup searched, at t tu, else unplaced, by
\ its CANONICAL name; the help names dir, in DENIED-PATH, that CANONICAL spares.
: UNSEARCHABLE-SOURCE ( str str -- ) {: t:str path:str :}
   path SEARCH-DENIED {: dir:str :}
   dir STR:LEN 0= if exit then
   t path CANONICAL drop 13 ERRNO-WHY$ s" searched" UNREAD-OS-RECORD
   s" if the directory `" REJECTION:EMIT-STR  dir REJECTION:EMIT-STR
   s" ` is yours, make it searchable with `chmod u+x " REJECTION:EMIT-STR
   dir SH-QUOTED
   s" `; else ask its owner to let you search it" REJECTION:EMIT-STR
   EXIT-STATUS:IOERR REJECTION:STOP ;

\ Names path, where the request at place p was looked for.
: SEARCHED ( str str -- ) {: p:str path:str :}
   p path 0 STATE-MISSING TELL  path REJECTION:EMIT-STR ;

\ The record of request s, which no root holds, at place p, unplaced when p is
\ empty, through its help; as unreadable where a denied lookup hides it. An
\ entry is searched for and helped as a command-line path.
: MISSING-RECORD ( str str bool -- )
   {: s:str p:str entry:bool :}
   entry  s PATH-ABSOLUTE?  or if
      p CWD$ s JOIN UNSEARCHABLE-SOURCE
   else
      p CURRENT$ s JOIN UNSEARCHABLE-SOURCE
      ENGINE-SEARCHED? if p ENGINE$ s JOIN UNSEARCHABLE-SOURCE then
      CWD-SEARCHED? if p CWD$ s JOIN UNSEARCHABLE-SOURCE then
   then
   s" E-MISSING-SOURCE" REJECTION:OPEN
   s" cannot open `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   96 REJECTION:EMIT1
   p STR:LEN 0 <> if
      p REJECTION:AT
      p s STEPPED? if RUN-LOOKED else s" not found" REJECTION:EMIT-STR then
   then
   s" searched" REJECTION:NOTE
   entry  s PATH-ABSOLUTE?  or if
      p CWD$ s JOIN CANONICAL drop SEARCHED
   else
      p CURRENT$ s JOIN CANONICAL drop SEARCHED
      ENGINE-SEARCHED? if
         s" , " REJECTION:EMIT-STR
         p ENGINE$ s JOIN CANONICAL drop SEARCHED
      then
      CWD-SEARCHED? if
         s" , " REJECTION:EMIT-STR
         p CWD$ s JOIN CANONICAL drop SEARCHED
      then
   then
   REJECTION:HELP
   entry if
      s" a path given on the command line is looked up from the " REJECTION:EMIT-STR
      s" directory hb runs in" REJECTION:EMIT-STR
   else
      s" check the path: a relative path is looked up under the root "
      REJECTION:EMIT-STR
      s" the including file was found under, then Habu's source root"
      REJECTION:EMIT-STR
      ENGINE-CMD @ 0= if
         s" , then the directory hb runs in" REJECTION:EMIT-STR
      then
   then ;

\ A missing command-line entry spelled as a flag is likely an argument for the
\ program, given before the `--` that starts them.
: FLAG-HINT ( str -- ) {: s:str :}
   s STR:LEN 0= if exit then
   s STR:DATA c@ 45 <> if exit then
   s" ; to pass `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` to the program, give it after `--`" REJECTION:EMIT-STR ;

public

\ Rejects request s with MISSING-RECORD's record. Public for the
\ verifier's walk.
: MISSING-SOURCE ( str str bool -- )
   MISSING-RECORD  EXIT-STATUS:REJECTED REJECTION:STOP ;

\ RESOLVE of a u whose rejection stands at t tu, unplaced when tu is 0. SELECT
\ and CANONICAL may reuse the buffer a u lies in, so a rejection names
\ REQUEST$, the request's copy.
: RESOLVE-AT ( str str -- str bool ) {: s:str t:str :}
   s REQUEST! REQUIRE-BASE @ SELECT drop
   >r REQUEST$ t CONFINE-AS r> ;

\ A rejection stands at the source a u stands for, else nowhere.
: RESOLVE ( str -- str bool )
   dup SRCLOC:ORIGIN$ RESOLVE-AT ;

private

: LOAD-RESOLVE ( str str -- str bool ) ASKED-AT {: s:str t:str :}
   s REQUEST! REQUIRE-BASE @ SELECT {: found:bool :}
   found 0= if REQUEST$ t INCLUDE-FALSE MISSING-SOURCE then
   >r REQUEST$ t CONFINE-AS r> ;

public

\ Command-line entries are relative to the invocation directory only;
\ dependencies beneath them inherit the entry directory as their primary root.
: ENTRY-RESOLVE ( str -- str bool ) {: s:str :}
   s REQUEST!
   CWD$ REQUIRE-BASE @ CANDIDATE
   {: path:str known:bool found:bool :}
   found 0= if
      s s" " INCLUDE-TRUE MISSING-RECORD  s FLAG-HINT
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   path DIRNAME OWNER!
   path CONFINE known ;

\ The selection counts every frozen entry whatever REQUIRE-BASE is, so a frozen
\ entry is the engine's even where its file is missing. RESOLVED-ROOT$ stays as
\ the caller's own RESOLVE left it, and an engine root not yet derived stays so.
: ENGINE-KNOWN? ( str -- bool )
   ENGINE-READ @ {: derived:n :}
   OWNER-BUF OWNER-SAVE OWNER-U @ BYTE-COPY
   OWNER-U @ {: owner:n :}
   REQUEST! 0 SELECT 2drop
   ENGINE$ REQUEST$ 0 BOOT-CANDIDATE nip
   OWNER-SAVE OWNER-BUF owner BYTE-COPY
   owner OWNER-U !
   derived ENGINE-READ ! ;

;package

package REQUIRE-REG
EXPORT SOURCE-ROOT:FILE-ID
public

\ Mints entry idx's file id, its requires resolved under root; the id leaves with
\ its entry.
: MINT ( n str -- n ) {: idx:n root:str :}
   idx SLOT idx LEN >str root FILE-ID {: id:n :}
   id idx ENTRY-ID-ADDR !
   id ;

;package

package LOADER

: INCLUDE-PATH0 ( str -- ^u8 )
   {: s:str :}
   s INCLUDE-PATH PATH-CAP 1+ PATHZ
   s STR:LEN INCLUDE-PATH-U !
   INCLUDE-PATH ;

;package

\ Every source load runs through the bound runner. The ordinary one keeps the
\ frame and scope behavior; a build binds its own once the loader has loaded.
package SOURCE-UNIT
private

TYPED-VARIABLE LOAD-XT [ str str str [ n n -- nominal ] -- renders nominal roots ]

: ORDINARY ( str str str [ n n -- ] -- )
   {: path:str root:str source:str q :}
   0 source STR:LEN q execute ;

public

: LOAD ( str str str [ n n -- nominal ] -- ) LOAD-XT @ execute ;
\ A runner calls the file's quotation as `0 sourceu q execute` with nothing of
\ its own beneath it; the quotation throws for a rejected file.
: USE ( [ str str str [ n n -- nominal ] -- renders nominal roots ] -- ) LOAD-XT ! ;
: CURRENT ( -- [ str str str [ n n -- nominal ] -- renders nominal roots ] ) LOAD-XT @ ;
: RESET ( -- ) ['] ORDINARY LOAD-XT ! ;

;package

SOURCE-UNIT:RESET

package LOADER
EXPORT BOOT:data-base
EXPORT BOOT:xt!

: LOADER-TOK-A ( -- n )   data-base TKA-CELL + @ ;
: LOADER-TOK-U ( -- n )   data-base TKL-CELL + @ ;
: LOADER-TOKEN-SPAN ( -- n n )  LOADER-TOK-A LOADER-TOK-U ;

;package

\ One event per loader act: the request as spelled and the path it resolved to,
\ which a discovery pass replays in order and a build's linker carries per file.
package SOURCE-EVENT
EXPORT LOADER:INCLUDE-DIE
EXPORT LOADER:LOADER-TOKEN-SPAN
EXPORT POINTER-STORAGE:TABLE-BASE

13 constant EVENT-FIELDS
EVENT-FIELDS cells constant EVENT-BYTES
$1000 constant EVENT-ROOM-MIN                    \ a first mapping's bytes

public

0 constant KIND-INCLUDED
1 constant KIND-REQUIRED
2 constant KIND-PROVIDED
3 constant KIND-TEXT-REQUIRED        \ by text a word evaluated: it grants no file
0 constant STATE-FRESH
1 constant STATE-KNOWN

private

\ Mappings that grow as events arrive; the pool holds each event's paths and
\ roots, a root stored once. Each CAP counts its mapping's bytes, 0 unmapped.
TABLE-BASE EVENT-RECS
TABLE-BASE EVENT-POOL
variable EVENT-RECS-CAP
variable EVENT-POOL-CAP
variable EVENT-N
variable EVENT-POOL-N
variable EVENT-DISC-V

: EVENT-ON? ( -- bool )   EVENT-ON-V @ 0= 0= ;
: DISCOVERY? ( -- bool )  EVENT-DISC-V @ 0= 0= ;

public

: ON ( -- )               EVENT-ON-V @ KEPT or EVENT-ON-V ! ;
: OFF ( -- )              EVENT-ON-V @ KEPT invert and EVENT-ON-V ! ;
: DISCOVERY-ON ( -- )     1 EVENT-DISC-V ! ;
: DISCOVERY-OFF ( -- )    0 EVENT-DISC-V ! ;

private

: EVENT-RECS@ ( -- ^u8 ) EVENT-RECS @ ;
: EVENT-POOL@ ( -- ^u8 ) EVENT-POOL @ ;

: EVENT-UNMAP ( ^a n -- ) {: a:^ u:n :}
   u 0= if exit then
   a u munmap 0 < if s" events: cannot release an event table" INCLUDE-DIE then ;

\ The caller publishes the answer and CAP once this returns, so a rejection
\ throws while OLD is still the one published.
: EVENT-REMAP ( ^u8 n n n -- ^u8 )
   {: old:^ oldcap:n used:n cap:n :}
   cap map-anon 0= 0= if drop cap s" an event table" s" " REJECTION:MAP-PASS-FILE then
   {: fresh:^ :}
   old fresh used BYTE-COPY
   old oldcap EVENT-UNMAP
   fresh ;

public

\ Reset releases both mappings, so snapshot preparation leaves a captured image
\ no path of the machine that recorded them and no address of a mapping.
: RESET ( -- )
   EVENT-RECS@ EVENT-RECS-CAP @ EVENT-UNMAP
   0 EVENT-RECS-CAP !  0 EVENT-N !
   EVENT-POOL@ EVENT-POOL-CAP @ EVENT-UNMAP
   0 EVENT-POOL-CAP !  0 EVENT-POOL-N ! ;

private

: EVENT-SLOT ( n n -- ^n )
   swap EVENT-FIELDS * + cells EVENT-RECS@ + CELL-VIEW ;

: EVENT-FIELD@ ( n n -- n )  EVENT-SLOT @ ;
: EVENT-FIELD! ( n n n -- )  EVENT-SLOT ! ;

: EVENT-POOL-AT ( n -- ^u8 )  EVENT-POOL@ + ;

: EVENT-GROWN ( n n -- n ) {: need:n cap:n :}
   cap 2 * need max EVENT-ROOM-MIN max ;

: EVENT-RECS-ROOM ( -- )
   EVENT-N @ 1 + EVENT-BYTES * {: need:n :}
   need EVENT-RECS-CAP @ <= if exit then
   need EVENT-RECS-CAP @ EVENT-GROWN {: cap:n :}
   EVENT-RECS@ EVENT-RECS-CAP @ EVENT-N @ EVENT-BYTES * cap EVENT-REMAP
   EVENT-RECS !
   cap EVENT-RECS-CAP ! ;

: EVENT-POOL-ROOM ( n -- ) {: u:n :}
   EVENT-POOL-N @ u + {: need:n :}
   need EVENT-POOL-CAP @ <= if exit then
   need EVENT-POOL-CAP @ EVENT-GROWN {: cap:n :}
   EVENT-POOL@ EVENT-POOL-CAP @ EVENT-POOL-N @ cap EVENT-REMAP
   EVENT-POOL !
   cap EVENT-POOL-CAP ! ;

: EVENT-COPY-PATH ( str -- n n ) {: s:str :}
   s STR:LEN EVENT-POOL-ROOM
   EVENT-POOL-N @ {: off:n :}
   s STR:DATA off EVENT-POOL-AT s STR:LEN BYTE-COPY
   off s STR:LEN + EVENT-POOL-N !
   off s STR:LEN ;

public

: ROOT@ ( n -- str ) {: ix:n :}
   ix 6 EVENT-FIELD@ EVENT-POOL-AT ix 7 EVENT-FIELD@ >str ;

\ The current root when the event was recorded.
: CURRENT@ ( n -- str ) {: ix:n :}
   ix 11 EVENT-FIELD@ EVENT-POOL-AT ix 12 EVENT-FIELD@ >str ;

private

: COPY-SHARED ( str -- n n ) {: s:str :}
   0 begin dup EVENT-N @ < while
      dup ROOT@ s STR:= if
         dup 6 EVENT-FIELD@ swap 7 EVENT-FIELD@ exit
      then
      dup CURRENT@ s STR:= if
         dup 11 EVENT-FIELD@ swap 12 EVENT-FIELD@ exit
      then
      1+
   repeat drop
   s EVENT-COPY-PATH ;

public

: STORE-ROOT ( n -- ) {: ix:n :}
   RESOLVED-ROOT$ COPY-SHARED {: off:n len:n :}
   off ix 6 EVENT-FIELD!
   len ix 7 EVENT-FIELD!
   SOURCE-ROOT:CURRENT$ COPY-SHARED {: coff:n clen:n :}
   coff ix 11 EVENT-FIELD!
   clen ix 12 EVENT-FIELD! ;

private

: EVENT-RECORD ( str str n n -- )
   {: s:str path:str kd:n st:n :}
   EVENT-ON? 0= if exit then
   s path kd st TELL
   EVENT-ON-V @ KEPT and 0= if exit then
   EVENT-RECS-ROOM
   EVENT-N @ {: ix:n :}
   LOADER-TOKEN-SPAN {: toka:n toku:n :}
   path EVENT-COPY-PATH {: off:n len:n :}
   s EVENT-COPY-PATH {: soff:n slen:n :}
   kd    ix 0 EVENT-FIELD!
   off   ix 1 EVENT-FIELD!
   len   ix 2 EVENT-FIELD!
   toka  ix 3 EVENT-FIELD!
   toku  ix 4 EVENT-FIELD!
   st    ix 5 EVENT-FIELD!
   soff  ix 8 EVENT-FIELD!
   slen  ix 9 EVENT-FIELD!
   depth ix 10 EVENT-FIELD!     \ the callers hold their arguments in locals: the requester's depth
   ix STORE-ROOT
   ix 1 + EVENT-N ! ;

public

: COUNT ( -- n )             EVENT-N @ ;
: KIND@ ( n -- n )           0 EVENT-FIELD@ ;

\ Whether event n is a require, of a file's text or of one a word evaluated.
: REQUIRE? ( n -- bool )
   KIND@ {: kind:n :}
   kind KIND-REQUIRED =  kind KIND-TEXT-REQUIRED =  or ;

: STATE@ ( n -- n )          5 EVENT-FIELD@ ;
: PATH@ ( n -- str ) {: ix:n :}
   ix 1 EVENT-FIELD@ EVENT-POOL-AT
   ix 2 EVENT-FIELD@ >str ;

private

: EVENT-SPELLED@ ( n -- str ) {: ix:n :}
   ix 8 EVENT-FIELD@ EVENT-POOL-AT
   ix 9 EVENT-FIELD@ >str ;
: EVENT-TOK@ ( n -- n n ) {: ix:n :}
   ix 3 EVENT-FIELD@ ix 4 EVENT-FIELD@ ;
: EVENT-DEPTH@ ( n -- n )    10 EVENT-FIELD@ ;

;package

package REQUIRE-REG

: REQUIRE-STATE ( bool -- n )
   if SOURCE-EVENT:STATE-KNOWN exit then SOURCE-EVENT:STATE-FRESH ;

;package

package SOURCE-ROOT
EXPORT SCHEMA-REG:TRANSIENT-MARK
EXPORT SCHEMA-REG:TRANSIENT-RELEASE
EXPORT LOADER:INCLUDE-DIE
EXPORT LOADER:INCLUDE-PATH
EXPORT LOADER:INCLUDE-PATH-U
EXPORT LOADER:INCLUDE-PATH0
EXPORT REQUIRES:OPEN-READER
EXPORT REQUIRES:CLOSE-READER
private

\ A frame carries its own resolved path: a nested include overwrites
\ INCLUDE-PATH before the inner file is read, so only the frame names the outer
\ file to an inner rejection or a POP. Its mapping is sized to the file:
\ FR-ROOM counts the source bytes it can hold, FR-SIZE the file's.
SRCLOC:FR-PREV constant FR-PREV
SRCLOC:FR-PATHLEN constant FR-PATHLEN
1 cells constant FR-ROOM
SRCLOC:FR-SIZE constant FR-SIZE
3 cells constant FR-ROOTLEN
SRCLOC:FR-EXEC-COPY constant FR-EXEC-COPY
5 cells constant FR-EVAL-OK
7 cells constant FR-EVAL-PTR
8 cells constant FR-EVAL-SIZE
9 cells constant FR-EVAL-FIRST
10 cells constant FR-EVAL-END
\ How many root programs are being read while this frame is the top.
11 cells constant FR-ROOT-RUNS
\ The file's stamp: change time seconds, nanoseconds and size.
12 cells constant FR-CTIME-SEC
13 cells constant FR-CTIME-NS
14 cells constant FR-STAMP-SIZE
\ The transient schema mark the file's load took (SCHEMA-REG:TRANSIENT-MARK).
15 cells constant FR-T-NODES
16 cells constant FR-T-ROOTS
17 cells constant FR-T-PARAMS
\ The reader its text is read by (REQUIRES:CURRENT@).
18 cells constant FR-FILE
\ The file id current when it opened, current again once it closes.
19 cells constant FR-WAS
SRCLOC:FR-BYTES constant FR-BYTES
SRCLOC:FR-PATH constant FR-PATH
$1000 constant ROOM-MIN
\ A frame's FR-PREV, FR-EXEC-COPY and FR-EVAL-PTR cells hold addresses; its
\ other header cells hold counts, flags and stamps, and its bytes follow them.
CAST: FRAME-CELLS ( ^u8 -- ^^u8 )
\ FR-EXEC-COPY: the copy of the file a shebang line made, none for no copy.
CAST: >COPY-CELL ( ^u8 -- ^nullable<u8> )
: FRAME-PREV ( ^u8 -- ^^u8 ) FRAME-CELLS FR-PREV CELL / ptr-field ;
: FRAME-EXEC-COPY ( ^u8 -- ^nullable<u8> )
   FR-EXEC-COPY + >COPY-CELL ;
: FRAME-EVAL-PTR ( ^u8 -- ^^u8 )
   FRAME-CELLS FR-EVAL-PTR CELL / ptr-field ;

: TOP@ ( -- ^u8 ) TOP @ ;
: TOP! ( ^u8 -- ) TOP ! ;

\ w is the word the program called.
: CHECK-ACTIVE ( str -- ) {: w:str :}
   TOP@ 0= 0= if exit then
   s" E-SOURCE-ROOT" REJECTION:OPEN
   96 REJECTION:EMIT1  w REJECTION:EMIT-STR
   s" ` runs with no file loading" REJECTION:EMIT-STR
   REJECTION:HELP  s" call it from code a load runs" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: HEADER ( ^u8 -- n ) FR-BYTES + CELL-VIEW @ ;

: FRAME-ROOT$ ( ^u8 -- str ) {: frame:^ :}
   frame FR-PATH + frame FR-PATHLEN + CELL-VIEW @ +
   frame FR-ROOTLEN + CELL-VIEW @ >str ;

: FRAME-EXEC-SOURCE ( ^u8 -- ^u8 )
   {: frame:^ :}
   frame FRAME-EXEC-COPY @ MATCH nullable
      none OF frame dup HEADER + ENDOF
      some OF ENDOF
   ;MATCH ;

\ Rejections are placed by these four cells alone: PUBLISH-LOCATION sets them to
\ the top frame's file, or none and 0 for none (the REPL, stdin, boot prefix,
\ root runs).
CAST: >LOCATION ( ^u8 -- ^nullable<u8> )
: LOCATION ( n -- ^nullable<u8> ) data-base swap + >LOCATION ;

: PUBLISH-NONE ( -- )
   NULLABLE:NONE SRCLOC:PATH-CELL LOCATION !
   0 data-base SRCLOC:PATHLEN-CELL + !
   NULLABLE:NONE SRCLOC:OWNED-CELL LOCATION !
   0 data-base SRCLOC:OWNEDLEN-CELL + ! ;

: PUBLISH-FRAME ( ^u8 -- ) {: frame:^ :}
   frame 0= if PUBLISH-NONE exit then
   frame FR-ROOT-RUNS + CELL-VIEW @ 0 > if PUBLISH-NONE exit then
   frame FR-PATH + NULLABLE:SOME SRCLOC:PATH-CELL LOCATION !
   frame FR-PATHLEN + CELL-VIEW @ data-base SRCLOC:PATHLEN-CELL + !
   frame FR-SIZE + CELL-VIEW @ dup 0 < if
      drop NULLABLE:NONE SRCLOC:OWNED-CELL LOCATION !
      0 data-base SRCLOC:OWNEDLEN-CELL + !
      exit
   then
   data-base SRCLOC:OWNEDLEN-CELL + !
   frame FRAME-EXEC-SOURCE NULLABLE:SOME SRCLOC:OWNED-CELL LOCATION ! ;

: PUBLISH-LOCATION ( -- ) TOP@ PUBLISH-FRAME ;

: MAPPED ( ^u8 -- n ) dup FR-ROOM + CELL-VIEW @ swap HEADER + ;

: ROOM ( -- n ) TOP@ FR-ROOM + CELL-VIEW @ ;

: TOP-PATH$ ( -- str )
   TOP@ {: frame:^ :}
   frame FR-PATH + frame FR-PATHLEN + CELL-VIEW @ >str ;

: FRAME-FILE ( ^u8 -- n ) {: frame:^ :}
   frame 0= if 0 exit then
   frame FR-FILE + CELL-VIEW @ ;

public

\ The reader of the frame the newest one opened in (REQUIRES); 0 for an entry.
: OUTER-FILE ( -- n ) TOP@ FRAME-PREV @ FRAME-FILE ;

private

\ Opens a frame awaiting its bytes, with no reader until FILE! names one; POP
\ makes current again the reader current here.
: PUSH-UNREAD ( -- )
   CURRENT$ {: root:str :}
   FR-PATH INCLUDE-PATH-U @ + root STR:LEN + CELL 1- + CELL negate and {: head:n :}
   head ROOM-MIN + {: bytes:n :}
   OPEN-READER {: was:n :}
   bytes map-anon 0= 0= if
      drop was CLOSE-READER
      bytes s" a source frame" INCLUDE-PATH INCLUDE-PATH-U @ >str
      REJECTION:MAP-PASS-FILE
   then
   {: frame:^ :}
   TOP@ frame FRAME-PREV !
   INCLUDE-PATH-U @ frame FR-PATHLEN + CELL-VIEW !
   ROOM-MIN frame FR-ROOM + CELL-VIEW !
   -1 frame FR-SIZE + CELL-VIEW !
   head frame FR-BYTES + CELL-VIEW !
   NULLABLE:NONE frame FRAME-EXEC-COPY !
   0 frame FR-EVAL-OK + CELL-VIEW !
   0 frame FR-ROOT-RUNS + CELL-VIEW !
   0 frame FR-CTIME-SEC + CELL-VIEW !
   0 frame FR-CTIME-NS + CELL-VIEW !
   -1 frame FR-STAMP-SIZE + CELL-VIEW !
   0 frame FR-FILE + CELL-VIEW !
   TRANSIENT-MARK {: nodes:n roots:n params:n :}
   nodes frame FR-T-NODES + CELL-VIEW !
   roots frame FR-T-ROOTS + CELL-VIEW !
   params frame FR-T-PARAMS + CELL-VIEW !
   INCLUDE-PATH frame FR-PATH + INCLUDE-PATH-U @ BYTE-COPY
   root STR:LEN frame FR-ROOTLEN + CELL-VIEW !
   root STR:DATA frame FR-PATH + INCLUDE-PATH-U @ + root STR:LEN BYTE-COPY
   was frame FR-WAS + CELL-VIEW !
   frame TOP!
   PUBLISH-LOCATION ;

\ Makes id (REQUIRES) the reader of the top frame and the current reader.
: FILE! ( n -- ) {: id:n :}
   id TOP@ FR-FILE + CELL-VIEW !
   id REQUIRES:CURRENT! ;

\ Opens a frame whose text is read by reader id.
: PUSH ( n -- ) PUSH-UNREAD FILE! ;

: POP ( -- )
   s" SOURCE-ROOT:POP" CHECK-ACTIVE
   TOP@ {: frame:^ :}
   frame FRAME-EXEC-COPY @ {: copy :}
   frame FR-SIZE + CELL-VIEW @ 1 max {: copyu:n :}
   frame FRAME-PREV @ TOP!
   frame FR-WAS + CELL-VIEW @ CLOSE-READER
   PUBLISH-LOCATION
   copy MATCH nullable
      none OF 0 ENDOF
      some OF copyu munmap ENDOF
   ;MATCH {: copyrc:n :}
   frame dup MAPPED munmap 0 < copyrc 0 < or if
      s" include: cannot release a source frame" INCLUDE-DIE then ;

: SOURCE ( -- ^u8 ) s" SOURCE-ROOT:SOURCE" CHECK-ACTIVE TOP@ dup HEADER + ;

\ TOP and the published location, the only pointers into a filling frame, move
\ only once the fresh mapping is made: a rejection leaves the old one published.
: GROW ( n n -- )
   {: want:n keep:n :}
   TOP@ {: frame:^ :}
   ROOM 2 * want max {: room:n :}
   frame HEADER {: head:n :}
   head room + map-anon 0= 0= if
      drop head room + s" a source frame" TOP-PATH$ REJECTION:MAP-PASS-FILE
   then
   {: fresh:^ :}
   frame fresh head keep + BYTE-COPY
   room fresh FR-ROOM + CELL-VIEW !
   frame dup MAPPED munmap 0 < if s" include: cannot release a source frame" INCLUDE-DIE then
   fresh TOP!
   PUBLISH-LOCATION ;

\ The open frame's stamp, from a stat of the path taken before the file is
\ opened, so a change during the read leaves a stamp no later load matches.
: STAMP! ( n n n -- ) {: sec:n ns:n size:n :}
   TOP@ {: frame:^ :}
   sec frame FR-CTIME-SEC + CELL-VIEW !
   ns frame FR-CTIME-NS + CELL-VIEW !
   size frame FR-STAMP-SIZE + CELL-VIEW ! ;

\ Rejects PATH unless the top frame awaits bytes, FR-SIZE -1 from PUSH-UNREAD
\ to HOLD: a word's read finds its file's frame held, or none; in a build, hb's.
: READ-REJECT ( str -- ) {: path:str :}
   TOP@ 0= 0= if TOP@ FR-SIZE + CELL-VIEW @ -1 = if exit then then
   s" SOURCE-ROOT:READ-OS" path path
   s" is not the file a load is opening"
   s" call it only from a reader installed with `SOURCE-INPUT:USE`, for the path the loader passes"
   PATH-DIE ;

\ Where a rejection of the file being opened stands: at the request in the file
\ that asked for it, whose frame it publishes; an entry's has no place.
: ASKED-AT$ ( -- str )
   TOP@ FRAME-PREV @ {: prev:^ :}
   prev 0= if s" " else prev PUBLISH-FRAME REQUEST-AT @ then ;

\ GROW publishes the top frame, so the read takes ASKED-AT$ after it; the top is
\ published again once the bytes are in.
: INCLUDE-READ-ALL ( str -- str ) {: s:str :}
   ASKED-AT$ s STAMP-SOURCE {: sec:n ns:n size:n :}
   sec ns size STAMP!
   size 0 max {: n:n :}
   n ROOM > if n 0 GROW then
   ASKED-AT$ s SOURCE sec ns size READ-STAMPED
   PUBLISH-LOCATION
   SOURCE n >str ;

public

: ACTIVE-SOURCE ( -- str str str )
   s" SOURCE-ROOT:ACTIVE-SOURCE" CHECK-ACTIVE
   TOP@ {: frame:^ :}
   frame FR-PATH + frame FR-PATHLEN + CELL-VIEW @ >str
   frame FRAME-ROOT$
   SOURCE frame FR-SIZE + CELL-VIEW @ >str ;

\ ROOT! of a directory relative to that of the file the innermost load reads.
: FILE-ROOT! ( str -- ) {: s:str :}
   s" SOURCE-ROOT:FILE-ROOT!" {: w:str :}
   w CHECK-ACTIVE
   w s TOP-PATH$ DIRNAME ROOT-SET ;
ROOT-MOVER

\ The active file's COMPILE-READS:STAMP as STAMP! took it; 0 0 -1 for bytes
\ READ-OS did not read, as WITH-SUPPLIED's are.
: ACTIVE-STAMP ( -- n n n )
   s" SOURCE-ROOT:ACTIVE-STAMP" CHECK-ACTIVE
   TOP@ {: frame:^ :}
   frame FR-CTIME-SEC + CELL-VIEW @
   frame FR-CTIME-NS + CELL-VIEW @
   frame FR-STAMP-SIZE + CELL-VIEW @ ;

\ Ends the transient schema nodes the active file's load made, keeping its
\ loader's.
: END-TYPES ( -- )
   s" SOURCE-ROOT:END-TYPES" CHECK-ACTIVE
   TOP@ {: frame:^ :}
   frame FR-T-NODES + CELL-VIEW @
   frame FR-T-ROOTS + CELL-VIEW @
   frame FR-T-PARAMS + CELL-VIEW @
   TRANSIENT-RELEASE ;

\ The loader's reader, public so a reader installed with SOURCE-INPUT:USE may
\ call it from READ-SOURCE; it fills the top frame only while that awaits its bytes.
: READ-OS ( str -- str )
   s" SOURCE-ROOT:READ-OS" over GIVEN-CHECK dup READ-REJECT INCLUDE-READ-ALL ;

private

\ The loop LOAD-UNIT runs a loaded file's bytes through; USE-INTERPRETER swaps it.
TYPED-VARIABLE INTERPRET-XT [ str n n -- nominal ]
: INCLUDE-INTERPRET ( str n n -- ) INTERPRET-XT @ execute ;

\ Once the seal is set a file is read by `evaluate-range`, which reads the seal,
\ whatever INTERPRET-XT holds.
: POLICY-SEALED? ( -- bool )
   data-base POLICY-NDICT-CELL + @ 0<> ;

\ The OS reader has filled the frame already, learning the size as it read;
\ another reader's bytes come with their length, and the frame grows to fit
\ them before they are copied in.
: HOLD ( str -- str )
   {: s:str :}
   s STR:DATA SOURCE <> if
      s STR:LEN ROOM > if s STR:LEN 0 GROW then
      s STR:DATA SOURCE s STR:LEN BYTE-COPY
   then
   s STR:LEN TOP@ FR-SIZE + CELL-VIEW !
   PUBLISH-LOCATION
   SOURCE s STR:LEN >str ;

: READ-SOURCE ( -- str )
   INCLUDE-PATH INCLUDE-PATH-U @ >str SOURCE-INPUT:READ HOLD ;

\ The original bytes remain in the frame while a shebang is rewritten in a
\ private execution copy. Range positions continue to name the full source.
: EXEC-SOURCE ( -- ^u8 )
   TOP@ FRAME-EXEC-SOURCE ;

EXPORT CHECK:FILE-END
EXPORT CHECK:FILE-MARK
EXPORT CHECK:HELD-FACTS
EXPORT CHECK:CHECKER-SPLIT-STR
EXPORT CHECK:RESIDUE-AT
EXPORT CHECK:RESIDUE-NOTE
EXPORT CHECK:SPLIT-STR-FILE?
\ Every range of a file starts marked when the file's source is, whatever part
\ ran before it, so the marker is read from byte 0.
: RUN-SAVED-RANGE ( -- )
   TOP@ {: frame:^ :}
   frame FRAME-EVAL-PTR @
   frame FR-EVAL-SIZE + CELL-VIEW @ >str
   dup SPLIT-STR-FILE? CHECKER-SPLIT-STR !
   frame FR-EVAL-FIRST + CELL-VIEW @
   frame FR-EVAL-END + CELL-VIEW @
   POLICY-SEALED? if evaluate-range else INCLUDE-INTERPRET then ;

\ A file's range runs on an empty data stack, so an underflow cannot reach the
\ loader's cells; the loader's marker comes back as the range returns or throws.
: INTERPRET-SAVED-RANGE ( -- )
   CHECKER-SPLIT-STR @ {: split:n :}
   [: RUN-SAVED-RANGE ;] catch {: rc:n :}
   split CHECKER-SPLIT-STR !
   rc 0 <> if rc throw then ;

: INTERPRET-INSTALL ( -- ) ['] evaluate-range INTERPRET-XT ! ;
INTERPRET-INSTALL

public

: USE-INTERPRETER ( [ str n n -- nominal ] -- ) INTERPRET-XT ! ;

private

\ Counts k root streams on the open file's frame, which publishes no location
\ while one runs.
: ROOT-RUNS+ ( n -- ) {: k:n :}
   TOP@ 0= if exit then
   TOP@ {: frame:^ :}
   frame FR-ROOT-RUNS + CELL-VIEW @ k + frame FR-ROOT-RUNS + CELL-VIEW !
   PUBLISH-LOCATION ;

: ROOT-INTERPRET ( str n n -- )
   HELD-FACTS {: held:n :}
   INCLUDE-INTERPRET
   held -1 0 0 0 0 0 FILE-END ;

\ Runs the root stream (stdin, or the `--load` stream), no file's, open as the
\ engine's loop does; own: the program wrote it, as on stdin.
: RUN-ROOT ( str bool -- ) {: s:str own:bool :}
   REJECTION:ROOT-TEXT$ REJECTION:ROOT-OWN? {: was:str was-own:bool :}
   s own REJECTION:ROOT-TEXT!
   1 ROOT-RUNS+
   s 0 s STR:LEN [: ROOT-INTERPRET ;]
   [: -1 ROOT-RUNS+  was was-own REJECTION:ROOT-TEXT! ;] finally ;

\ A leading `#!` line reads as a comment: its two bytes become `\ `, so every
\ line and column stays the file's own.
: LOAD-BYTES ( str -- ) {: s:str :}
   s SHEBANG? 0= if exit then
   s STR:DATA {: a:^ :}  s STR:LEN {: u:n :}
   u map-anon 0= 0= if
      drop u s" a copy of the source" TOP-PATH$ REJECTION:MAP-PASS-FILE
   then
   {: copy:^ :}
   a copy u BYTE-COPY
   $5c copy c!  $20 copy 1 + c!
   copy NULLABLE:SOME TOP@ FRAME-EXEC-COPY !
   PUBLISH-LOCATION ;

\ A failed fragment rolls back the require entries it added whichever loop read
\ it; the residue check stays outside, on the unit's stack.
: RUN-RANGE ( n n -- ) {: first:n end:n :}
   TOP@ {: frame:^ :}
   frame FR-SIZE + CELL-VIEW @ {: size:n :}
   EXEC-SOURCE frame FRAME-EVAL-PTR !
   size frame FR-EVAL-SIZE + CELL-VIEW !
   first frame FR-EVAL-FIRST + CELL-VIEW !
   end frame FR-EVAL-END + CELL-VIEW !
   REQUIRE-REG:MARK {: mark:n :}
   HELD-FACTS {: held:n :}
   FILE-MARK {: uend:n nend:n pend:n dend:n symn:n symu:n :}
   [: INTERPRET-SAVED-RANGE ;] catch {: rc:n :}
   rc 0 <> if mark REQUIRE-REG:TRUNCATE rc throw then
   -1 frame FR-EVAL-OK + CELL-VIEW !
   held uend nend pend dend symn symu FILE-END ;

: RESIDUE-COUNT ( n -- ) {: n:n :}
   n REJECTION:EMIT-U
   n 1 = if s"  cell" else s"  cells" then REJECTION:EMIT-STR ;

\ A nested file's rejection throws out of its loader's run before the loader
\ reaches its own check, so only the innermost file is named.
: RESIDUE-LEFT ( n -- ) {: n:n :}
   s" E-EVAL-RESIDUE" REJECTION:OPEN
   s" this file leaves " REJECTION:EMIT-STR  n RESIDUE-COUNT
   s"  on the stack" REJECTION:EMIT-STR
   RESIDUE-AT {: r:str :}
   r STR:LEN 0 > if
      r REJECTION:AT  s" the cells left start here" REJECTION:EMIT-STR
   then
   n RESIDUE-NOTE
   REJECTION:HELP
   s" drop or consume them before the file ends: " REJECTION:EMIT-STR
   s" a value crosses a load only through a word or a variable"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: RESIDUE-TAKEN ( n -- ) {: n:n :}
   s" E-EVAL-RESIDUE" REJECTION:OPEN
   s" this file takes " REJECTION:EMIT-STR  n RESIDUE-COUNT
   s"  it did not push" REJECTION:EMIT-STR
   REJECTION:HELP
   s" a file starts on an empty stack: " REJECTION:EMIT-STR
   s" pass values through a word or a variable" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Run at the end of the unit, where depth is what the file left.
: RESIDUE-CHECK ( -- )
   depth {: n:n :}
   n 0 > if n RESIDUE-LEFT then
   n 0 < if n negate RESIDUE-TAKEN then ;

\ The declaration open in the running source, as its declarer records it: the
\ source token that opened it, its closer's spelling and the action that
\ abandons it. CLOSER is empty while none is open.
TYPED-VARIABLE OPENER str SCRATCH-ONLY
TYPED-VARIABLE CLOSER str SCRATCH-ONLY
TYPED-VARIABLE ABANDON-XT [ -- ]
\ Counts the declarations OPENED records: the open one is always the newest.
variable DECL-SERIAL

: DECL-OPEN? ( -- bool ) CLOSER @ STR:LEN 0 <> ;

\ A declaration is open that the text whose mark is n opened.
: OPEN-SINCE? ( n -- bool )
   DECL-SERIAL @ <  DECL-OPEN? and ;

: TICKED ( str -- )
   96 REJECTION:EMIT1  REJECTION:EMIT-STR  96 REJECTION:EMIT1 ;

\ Opens the E-UNCLOSED record of the declaration t tu opened, through "is still
\ open ".
: UNCLOSED-HEAD ( str -- ) {: t:str :}
   s" E-UNCLOSED" REJECTION:OPEN
   t TICKED  s"  is still open " REJECTION:EMIT-STR ;

\ Places the record at t tu and opens its help, through "close it with `c` ".
: UNCLOSED-HELP ( str str -- ) {: t:str c:str :}
   t REJECTION:AT  s" opened here" REJECTION:EMIT-STR
   REJECTION:HELP  s" close it with " REJECTION:EMIT-STR
   c TICKED  32 REJECTION:EMIT1 ;

public

\ The record of the declaration t tu opened, which c cu closes, still open at the
\ token o ou, which may not come inside it, or, with ou 0, when its source ends;
\ not stopped.
: UNCLOSED ( str str str -- ) {: t:str c:str o:str :}
   t UNCLOSED-HEAD
   o STR:LEN 0= if
      s" when the source ends" REJECTION:EMIT-STR
   else
      s" at " REJECTION:EMIT-STR  o TICKED
   then
   t c UNCLOSED-HELP
   o STR:LEN 0= if
      s" before the source ends" REJECTION:EMIT-STR
   else
      s" before " REJECTION:EMIT-STR  o TICKED
   then ;

\ The record of the declaration t tu opened, which c cu closes, still open when
\ the load word w wu loads a file; not stopped.
: UNCLOSED-LOAD ( str str str -- ) {: t:str c:str w:str :}
   t UNCLOSED-HEAD
   s" when " REJECTION:EMIT-STR  w TICKED  s"  loads a file" REJECTION:EMIT-STR
   t c UNCLOSED-HELP
   s" before " REJECTION:EMIT-STR  w TICKED ;

private

: CLOSED ( -- )
   s" " CLOSER ! ;

\ A declaration opening while another is open rejects the open one and
\ abandons both.
: NESTED-REJECT ( str [ -- ] -- ) {: t:str q :}
   DECL-OPEN? if
      OPENER @ CLOSER @ t UNCLOSED
      ABANDON-XT @ execute  q execute  CLOSED
      EXIT-STATUS:REJECTED REJECTION:STOP
   then ;

\ Registers the declaration t tu opens, which c cu closes and q abandons.
: OPENED ( str str [ -- ] -- ) {: t:str c:str q :}
   t q NESTED-REJECT
   t OPENER !  c CLOSER !  q ABANDON-XT !
   1 DECL-SERIAL +! ;

public

\ The open declaration's opener token; empty when none is open.
: OPENER$ ( -- str )
   DECL-OPEN? 0= if s" " exit then
   OPENER @ ;

private

\ The mark a text takes as it starts, for TEXT-END and TEXT-UNWOUND.
: TEXT-MARK ( -- n )
   DECL-SERIAL @ ;

\ A text ending with a declaration it opened still open rejects it.
: TEXT-END ( n -- )
   OPEN-SINCE? 0= if exit then
   OPENER @ CLOSER @ s" " UNCLOSED
   ABANDON-XT @ execute  CLOSED
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Load word w wu begins a load: a declaration still open is rejected at its
\ opener, so none spans a load.
: LOAD-BEGINS ( str -- ) {: w:str :}
   DECL-OPEN? 0= if exit then
   OPENER @ CLOSER @
   w INCLUDE-FALSE SRCLOC:SPELLED drop
   UNCLOSED-LOAD
   ABANDON-XT @ execute  CLOSED
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A text a throw left abandons the declaration it opened, with no record.
: TEXT-UNWOUND ( n -- )
   OPEN-SINCE? 0= if exit then
   ABANDON-XT @ execute  CLOSED ;

CAST: CLOSE-ACTION ( n -- [ -- ] )

\ A file that ends with no definition open ends the transient schema nodes its
\ definers built definitions from; a build ends them at the file's last piece.
: TRANSIENT-END ( -- )
   data-base BOOT:IMAGE-BASE-CELL + @ 0 <> if exit then
   data-base PEND-CELL + @ 0 <> if exit then
   END-TYPES ;

\ The residue check runs inside the unit, so a runner's call returns only for
\ an accepted file; each compiled part starts in host.
: CALL-UNIT ( -- )
   TOP@ {: frame:^ :}
   frame FR-PATH + frame FR-PATHLEN + CELL-VIEW @ >str
   frame FRAME-ROOT$
   EXEC-SOURCE frame FR-SIZE + CELL-VIEW @ >str
   [: 0 data-base SECTION-CELL + !  RUN-RANGE RESIDUE-CHECK
      TRANSIENT-END ;]
   SOURCE-UNIT:LOAD ;

\ A loaded file's DATA starts and ends on a cell, so its bytes are a function
\ of its own source and a stored object installs whatever earlier files
\ allotted. A throw skips the end align, which does not matter: a load that
\ threw rejects the parent's object, so no stored segment continues the
\ parent's data from there.
: LOAD-UNIT ( str -- )
   LOAD-BYTES
   align
   [: CALL-UNIT ;] source-file-run
   align ;

\ No registry entry to remove.
-1 constant NO-ENTRY

\ Loads the frame read by reader id. A throw before its source range completes
\ removes the registry entry, unless it is NO-ENTRY, so a later require loads the
\ file again.
: LOAD-CURRENT ( n n -- )
   {: id:n entry:n :}
   data-base SECTION-CELL + @ {: sec:n :}
   id PUSH
   [: READ-SOURCE LOAD-UNIT ;] catch {: rc:n :}
   sec data-base SECTION-CELL + !
   rc 0 <> if
      TOP@ FR-EVAL-OK + CELL-VIEW @ 0=  entry NO-ENTRY <>  and if
         entry REQUIRE-REG:REMOVE
      then
   then
   POP
   rc 0= 0= if rc throw then ;

\ A verifier can traverse the loader's resolved file frames without invoking
\ the interpreter. The callback receives bytes owned by the frame and its
\ canonical path; both remain valid throughout the callback, including nested
\ loads.
: READ-FOR ( [ str str -- ] -- )
   {: q :}
   READ-SOURCE TOP-PATH$ q execute ;

: COPY-FOR ( str [ str str -- ] -- )
   {: s:str q :}
   s HOLD TOP-PATH$ q execute ;

\ The frame is read by reader id (REQUIRES).
: WITH-BYTES-CURRENT ( n [ str str -- ] -- ) {: id:n q :}
   id PUSH
   [: q READ-FOR ;] catch {: rc:n :}
   POP
   rc 0= 0= if rc throw then ;

: WITH-SUPPLIED-CURRENT ( str n [ str str -- ] -- )
   {: s:str id:n q :}
   id PUSH
   [: s q COPY-FOR ;] catch {: rc:n :}
   POP
   rc 0= 0= if rc throw then ;

\ A load ends a build's part, and a linked part's top level never runs, so a
\ directory the part saved would be missing for a POPPATH after the load: a load
\ made with one saved misses the recording (COMPILE-READS:MISS), and the part
\ always compiles.
: SAVED-MISS ( -- )
   SLOT-N @ SLOT-BASE @ > if COMPILE-READS:MISS then ;

: LOAD-RAW ( str str n n -- ) {: w:str s:str id:n entry:n :}
   s CONFINE
   INCLUDE-PATH0 drop
   SAVED-MISS
   w RESOLVED-ROOT$ ROOT-ENTER {: old:str base:n :}
   [: id entry LOAD-CURRENT ;] catch {: rc:n :}
   old base ROOT-LEAVE
   rc 0= 0= if rc throw then ;

\ Reads the program once, as on macOS opens of /dev/fd/N share fd N's position;
\ its `#!` sets the engine root, so nothing before this may leave it derived.
: PROGRAM-UNIT ( -- )
   READ-SOURCE {: src:str :}
   src COMMAND? ENGINE-INIT
   TOP-PATH$ CURRENT$ FILE-ID {: id:n :}
   TOP-PATH$ PROGRAM? if id PROGRAM-ID ! then
   id FILE!
   src LOAD-UNIT ;

public

\ No WITH scope opens, so the frame's root is CURRENT$, at the top level the
\ program's directory.
: RUN-PROGRAM ( str -- ) {: s:str :}
   s" SOURCE-ROOT:RUN-PROGRAM" s BUILD-REJECT
   PROGRAM-ID @ {: was:n :}
   s" " s [: drop CANONICAL ;] LOADER:RESOLVE {: path:str exists:bool :}
   path s s" " CONFINE-AS INCLUDE-PATH0 drop
   exists 0= if s s" " INCLUDE-TRUE MISSING-SOURCE then
   INCLUDE-PATH INCLUDE-PATH-U @ >str PROGRAM!
   PUSH-UNREAD
   REQUEST-AT @ {: ra:str :}  s" " REQUEST-AT !
   [: PROGRAM-UNIT ;] catch {: rc:n :}
   ra REQUEST-AT !
   POP
   was 0 <> if was PROGRAM-ID ! then  \ an outermost run's id stays, for an exit hook
   rc 0= 0= if rc throw then ;

private

\ Loads a u, read by reader id, for w, the word the program called; an open of a
\ u that fails stands where ASKED-AT of the request token t tu says; entry
\ is the one a load that throws before it commits removes, or NO-ENTRY.
: LOAD-RUN ( str str str n n -- )
   {: t:str w:str s:str id:n entry:n :}
   REQUEST-AT @ {: ra:str :}  t ASKED-AT REQUEST-AT !
   [: w s id entry LOAD-RAW ;] catch {: rc:n :}
   ra REQUEST-AT !
   rc 0 <> if rc throw then ;

public

\ PATH has already been resolved by the loader's resolver, under ROOT. This
\ opens a source frame read by reader id and makes ROOT current until the
\ callback returns.
: WITH-BYTES ( str str n [ str str -- ] -- )
   {: root:str path:str id:n q :}
   s" SOURCE-ROOT:WITH-BYTES" path GIVEN-CHECK
   s" SOURCE-ROOT:WITH-BYTES" path BUILD-REJECT
   path CONFINE INCLUDE-PATH0 drop
   s" SOURCE-ROOT:WITH-BYTES" root ROOT-ENTER {: old:str base:n :}
   REQUEST-AT @ {: ra:str :}  s" " REQUEST-AT !
   TOKEN-CLEAR {: t:str :}
   [: id q WITH-BYTES-CURRENT ;] catch {: rc:n :}
   t STR:DATA t STR:LEN SRCLOC:TOKEN!
   ra REQUEST-AT !
   old base ROOT-LEAVE
   rc 0= 0= if rc throw then ;

\ WITH-BYTES from bytes the caller owns, read by reader id, in place of a disk
\ copy.
: WITH-SUPPLIED ( str str str n [ str str -- ] -- )
   {: root:str path:str src:str id:n q :}
   s" SOURCE-ROOT:WITH-SUPPLIED" path GIVEN-CHECK
   s" SOURCE-ROOT:WITH-SUPPLIED" path BUILD-REJECT
   path CONFINE INCLUDE-PATH0 drop
   s" SOURCE-ROOT:WITH-SUPPLIED" root ROOT-ENTER {: old:str base:n :}
   REQUEST-AT @ {: ra:str :}  s" " REQUEST-AT !
   TOKEN-CLEAR {: t:str :}
   [: src id q WITH-SUPPLIED-CURRENT ;] catch {: rc:n :}
   t STR:DATA t STR:LEN SRCLOC:TOKEN!
   ra REQUEST-AT !
   old base ROOT-LEAVE
   rc 0= 0= if rc throw then ;

;package

package SOURCE-INPUT
public

: RESET ( -- )
   FOUND-CLEAR
   ['] SOURCE-ROOT:CANON-OS CANON-XT !
   ['] SOURCE-ROOT:READ-OS READ-XT ! ;

;package

package SOURCE-ROOT
EXPORT SOURCE-EVENT:DISCOVERY?
EXPORT SOURCE-EVENT:EVENT-RECORD
EXPORT REQUIRE-REG:REQUIRE-STATE
private

\ A discovery pass reads source and opens no file, so it records a missing
\ file's request like any other; the reader that opens the file rejects it.
: LOADER-FIND ( str str -- str bool )
   DISCOVERY? if RESOLVE-AT exit then
   LOAD-RESOLVE ;

public

\ The file id of the program file, or of the registry entry or the frozen entry, a
\ require of a u selected as path; 0 for none of them.
: REQUIRED-ID ( str str -- n ) {: s:str path:str :}
   path PROGRAM? if PROGRAM-ID @ exit then
   path REQUIRE-REG:ENTRY-OF {: entry:n :}
   entry 0 >= if entry REQUIRE-REG:ID exit then
   s REQUEST!
   path ENGINE$ REQUEST$ REQUIRE-BASE @ BOOT-MATCH nip {: boot:n :}
   boot 0 < if 0 exit then
   boot REQUIRE-REG:ID ;

\ The current text requires path, which a require of a u selected and the
\ registry holds.
: REQUIRE-HELD ( str str -- )
   {: s:str path:str :}
   s  s path REQUIRED-ID  REQUIRES:EDGE ;

\ Entry, which a require of a u just stored, gets a new file id, its requires
\ resolved under root, and the current text requires it; answers the id.
: REQUIRE-STORED ( str n str -- n )
   REQUIRE-REG:MINT {: s:str id:n :}
   s id REQUIRES:EDGE
   id ;

private

\ The kind of a require the current text makes. A discovery reports what a file
\ asks for, not who runs it.
: REQUIRED-KIND ( -- n )
   DISCOVERY? 0=  REQUIRES:CURRENT@ 0 <  and if SOURCE-EVENT:KIND-TEXT-REQUIRED exit then
   SOURCE-EVENT:KIND-REQUIRED ;

\ A known path is skipped; either way the current text requires its file. w is
\ the word the program called; the resolver left RESOLVED-ROOT$.
: REQUIRE-BODY ( str str str bool -- )
   {: w:str s:str path:str known:bool :}
   s path REQUIRED-KIND known REQUIRE-STATE EVENT-RECORD
   known if s path REQUIRE-HELD exit then
   w path BUILD-REJECT
   REQUIRE-REG:MARK {: entry:n :}
   path REQUIRE-REG:APPEND
   DISCOVERY? if exit then
   s entry RESOLVED-ROOT$ REQUIRE-STORED {: id:n :}
   s SRCLOC:ORIGIN$ w path id entry LOAD-RUN ;

public

\ `included` of a u for loader word w, the word the program called. Its text is
\ its includer's, even when a program provided the file. A path new to the
\ registry gets an entry with no id, so a later require of the file loads nothing.
: INCLUDED-AS ( str str -- )
   {: w:str s:str :}
   w s [: LOADER-FIND ;] LOADER:RESOLVE {: path:str known:bool :}
   w path BUILD-REJECT
   s path SOURCE-EVENT:KIND-INCLUDED SOURCE-EVENT:STATE-FRESH EVENT-RECORD
   DISCOVERY? if exit then
   s SRCLOC:ORIGIN$ {: t:str :}
   known if t w path REQUIRES:CURRENT@ NO-ENTRY LOAD-RUN exit then
   REQUIRE-REG:MARK {: entry:n :}
   path REQUIRE-REG:APPEND
   t w path REQUIRES:CURRENT@ entry LOAD-RUN ;

\ `required` of a u for loader word w, the word the program called.
: REQUIRED-AS ( str str -- )
   {: w:str s:str :}
   w s  w s [: LOADER-FIND ;] LOADER:RESOLVE
   REQUIRE-BODY ;

: ENTRY-REQUIRED ( str -- )
   {: s:str :}
   s" script-required" LOAD-BEGINS
   s" script-required" s
   s" " s [: drop ENTRY-RESOLVE ;] LOADER:RESOLVE  REQUIRE-BODY ;

;package

package LOADER
EXPORT SOURCE-EVENT:EVENT-RECORD
EXPORT REQUIRE-REG:REQUIRE-STATE
EXPORT SOURCE-ROOT:LOAD-BEGINS

global

: included ( str -- )
   {: s:str :}
   s" included" LOAD-BEGINS
   s" included" s INCLUDED-AS ;

: required ( str -- )
   {: s:str :}
   s" required" LOAD-BEGINS
   s" required" s REQUIRED-AS ;

\ The `--load` argument.
: script-required ( str -- ) ENTRY-REQUIRED ;

: provided ( str -- )
   {: s:str :}
   s" provided" s [: RESOLVE-AT ;] RESOLVE {: path:str known:bool :}
   s" provided" path SOURCE-ROOT:BUILD-REJECT
   s path SOURCE-EVENT:KIND-PROVIDED known REQUIRE-STATE EVENT-RECORD
   known if exit then
   path REQUIRE-REG:APPEND ;

private

create SOURCE-ORIGINAL-INCLUDED-ENTRY 0 ,
' included SOURCE-ORIGINAL-INCLUDED-ENTRY xt!

create SOURCE-ORIGINAL-REQUIRED-ENTRY 0 ,
' required SOURCE-ORIGINAL-REQUIRED-ENTRY xt!

;package

\ Defined in CHECK's global section, as operand-rows.f defines `parses:`, so
\ INTRINSIC and the loader ids, which are CHECK's, tag them.
package CHECK
EXPORT LOADER:INCLUDE-CHECK-PATH
EXPORT LOADER:INCLUDE-FALSE
EXPORT SOURCE-ROOT:LOAD-BEGINS
global
: include ( -- )
   s" include" LOAD-BEGINS
   s" include" INCLUDE-FALSE SRCLOC:SPELLED drop {: w:str :}
   parse-name {: s:str :}
   s STR:LEN INCLUDE-CHECK-PATH
   w s INCLUDED-AS ;
immediate
INTRINSIC-INCLUDE INTRINSIC

create SOURCE-ORIGINAL-INCLUDE-ENTRY 0 ,
' include SOURCE-ORIGINAL-INCLUDE-ENTRY xt!

: require ( -- )
   s" require" LOAD-BEGINS
   s" require" INCLUDE-FALSE SRCLOC:SPELLED drop {: w:str :}
   parse-name {: s:str :}
   s STR:LEN INCLUDE-CHECK-PATH
   w s REQUIRED-AS ;
immediate
INTRINSIC-REQUIRE INTRINSIC

create SOURCE-ORIGINAL-REQUIRE-ENTRY 0 ,
' require SOURCE-ORIGINAL-REQUIRE-ENTRY xt!
;package

package SOURCE-UNIT
EXPORT LOADER:SOURCE-ORIGINAL-INCLUDED-ENTRY
EXPORT LOADER:SOURCE-ORIGINAL-REQUIRED-ENTRY
public
0 constant LOAD-INCLUDE
1 constant LOAD-REQUIRE
0 constant NONE
1 constant PARSED-PATH
2 constant STACK-PATH

: LOADER-KIND ( n -- n ) {: entry:n :}
   entry SOURCE-ORIGINAL-INCLUDE-ENTRY @ =
   entry SOURCE-ORIGINAL-REQUIRE-ENTRY @ = or if PARSED-PATH exit then
   entry SOURCE-ORIGINAL-INCLUDED-ENTRY @ =
   entry SOURCE-ORIGINAL-REQUIRED-ENTRY @ = or if STACK-PATH exit then
   NONE ;

: LOAD-PATH ( n str -- ) {: mode:n path:str :}
   SOURCE-ROOT:ACTIVE-SOURCE drop drop drop
   mode LOAD-INCLUDE = if path included exit then
   mode LOAD-REQUIRE = if path required exit then
   EXIT-STATUS:REJECTED throw ;
;package

package SOURCE-ROOT
private

: POLICY-SEALED ( -- )
   s" E-POLICY" REJECTION:OPEN
   s" the source policy is already sealed" REJECTION:EMIT-STR
   SRCLOC:TOKEN$ >str REJECTION:AT  s" sealed" REJECTION:EMIT-STR
   REJECTION:HELP
   s" call `POLICY-ROOT` before the policy seals the dictionary" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: POLICY-ROOT-SET ( [ -- renders parses nominal roots ] -- )
   data-base POLICY-REQUIRE-CELL + xt!
   CANON-BUF POLICY-ROOT-BUF CANON-U @ BYTE-COPY
   CANON-U @ POLICY-ROOT-U ! ;

: POLICY-ROOT-RELEASE ( ^u8 n -- )
   1+ munmap 0 < if s" policy: cannot release a root copy" EXIT-STATUS:IOERR die then ;

public

\ Configure confinement before checking or sealing. The policy library passes
\ the ordinary require xt it captured when loaded.
: POLICY-ROOT ( str [ -- renders parses nominal roots ] -- )
   {: path:str require-xt :}
   data-base POLICY-NDICT-CELL + @ 0 <> if POLICY-SEALED then
   s" SOURCE-ROOT:POLICY-ROOT" path ROOT-CANON
   require-xt POLICY-ROOT-SET ;

\ The root's bytes, valid until the root next changes.
: POLICY-ROOT@ ( -- str ) POLICY-ROOT-BUF POLICY-ROOT-U @ >str ;

\ Puts back a root POLICY-ROOT@ gave, as it is: no canonicalizing, no seal
\ check, the require cell untouched.
: POLICY-ROOT! ( str -- ) {: s:str :}
   s STR:DATA POLICY-ROOT-BUF s STR:LEN BYTE-COPY
   s STR:LEN POLICY-ROOT-U ! ;

\ Scope a root and require owner for reusable source checks. A callback that
\ seals leaves the new policy root and rejects the attempted return to the old.
: POLICY-WITH-ROOT ( str [ -- ] [ -- renders parses nominal roots ]
   -- )
   {: path:str q require-xt :}
   data-base POLICY-NDICT-CELL + @ 0 <> if POLICY-SEALED then
   data-base POLICY-REQUIRE-CELL + @ 0= 0= {: had:bool :}
   POLICY-ROOT-U @ {: old-u:n :}
   POLICY-ROOT-BUF old-u >str MAP-COPY {: old:^ :}
   s" SOURCE-ROOT:POLICY-WITH-ROOT" {: w:str :}
   [: w path ROOT-ENTER ;] catch
   {: p pbase rc:n :}
   rc 0= if p pbase else old old-u POLICY-ROOT-RELEASE rc throw then
   {: prior:str prior-base:n :}
   require-xt POLICY-ROOT-SET
   TOKEN-CLEAR {: t:str :}
   q catch {: rc:n :}
   t STR:DATA t STR:LEN SRCLOC:TOKEN!
   data-base POLICY-NDICT-CELL + @ 0 <> if
      prior prior-base ROOT-LEAVE
      old old-u POLICY-ROOT-RELEASE POLICY-SEALED
   then
   had if
      old old-u >str POLICY-ROOT!
   else
      0 POLICY-ROOT-U !
      0 data-base POLICY-REQUIRE-CELL + xt!
   then
   old old-u POLICY-ROOT-RELEASE
   prior prior-base ROOT-LEAVE
   rc 0= 0= if rc throw then ;

\ ---- named roots ----------------------------------------------------------------

private

\ The roots `hb --root NAME=DIR` named, by SRCLOC:ROOTS-CELL (the running hb's
\ in a build, so an entry a cross-build compiles reads hb's roots): the address
\ of a vector of their NUL-terminated `NAME=DIR` strings, the first slots of
\ the process's argument vector, which it holds for its life, then their
\ count. A saved program starts with none.
0 constant NAMED-VEC
1 cells constant NAMED-N
2 cells constant NAMED-BYTES
create NAMED-REC NAMED-BYTES SCRATCH-ALLOT
SRCLOC:ROOTS-CELL RESERVED-PTR-U8-CELL ROOTS-CELL
NAMED-REC ROOTS-CELL ptr-cell!            \ a build's store goes to its image
CAST: >NAMED-VEC ( ^u8 -- ^^^u8 )
: NAMED-ARGS ( -- ^^^u8 ) ROOTS-CELL @ NAMED-VEC + >NAMED-VEC ;
: NAMED-COUNT ( -- ^n ) ROOTS-CELL @ NAMED-N + CELL-VIEW ;

\ The bytes of z before its first `=` and those after it.
: NAMED-SPLIT ( ^u8 -- str str ) {: z:^ :}
   z ZLEN {: len:n :}
   0 begin dup len < if z over + c@ $3D <> else false then while 1+ repeat
   {: at:n :}
   z at >str  z at + 1+  len at - 1- 0 max >str ;

: NAMED-FIND ( str -- str bool ) {: name:str :}
   NAMED-ARGS @ {: v:^ :}
   NAMED-COUNT @ 0 ?do
      v i ptr-field @ NAMED-SPLIT {: k:str d:str :}
      k name STR:= if d true unloop exit then
   loop
   s" " false ;

public

\ The directory `hb --root NAME=DIR` gave the name, as given, and true; an
\ empty text and false for a name no `--root` gave, as in a built program,
\ which takes no roots. A compile records the read (COMPILE-READS:NAMED+), so a
\ warm build compiles the part that read it again once its root changes.
: NAMED ( str -- str bool ) {: name:str :}
   name name NAMED-FIND COMPILE-READS:NAMED+ {: n:str d:str set:bool :}
   d set ;

private

\ Keeps the n `NAME=DIR` strings at v that hb's command line took
\ (src/habu/main.f), each name once.
: NAMED! ( ^^u8 n -- ) {: v:^ n:n :}
   v NAMED-ARGS !  n NAMED-COUNT ! ;

;package

\ A restricted discovery pass sees a fresh require/provided registry, so a tool's
\ preloaded paths cannot dedup-hide a later user require. One snapshot is in
\ effect at a time, since one pair is saved: a second would lose the first.
package REQUIRE-REG
public

: SNAPSHOT ( -- )
   REQUIRE-N @ REQUIRE-SAVE-N !
   REQUIRE-BASE @ REQUIRE-SAVE-BASE !
   REQUIRE-N @ REQUIRE-BASE ! ;

: RESTORE ( -- )
   REQUIRE-SAVE-BASE @ REQUIRE-BASE !
   REQUIRE-SAVE-N @ REWIND
   -1 REQUIRE-SAVE-N ! ;

: COUNT ( -- n )
   REQUIRE-N @ ;

\ The first entry the registry counts as known; SNAPSHOT sets it to the count.
: BASE ( -- n )
   REQUIRE-BASE @ ;

\ An end.f written by an hb older than this include.f calls this; nothing reads what it sets.
: BOOT-FREEZE ( -- )
   REQUIRE-N @ REQUIRE-BOOT-N !
   INCLUDE-FALSE REQUIRE-BOOT-V ! ;

: ENGINE-PROVIDES? ( str -- bool )
   ENGINE-KNOWN? ;

;package

package LOADER

\ The target's name as `--target` spells it; Wasm has no OS name.
: SAY-TARGET ( -- )
   HB-TARGET-OS$ {: os:str :}
   os STR:LEN 0 > if os REJECTION:EMIT-STR  s" -" REJECTION:EMIT-STR then
   HB-TARGET-ARCH$ REJECTION:EMIT-STR ;

global

\ A file that builds for some targets only states them on its first code line,
\ before its requires; on another target its load stops there.
: ?TARGET ( bool -- )
   if exit then
   s" E-TARGET" REJECTION:OPEN
   s" this file does not build for " REJECTION:EMIT-STR  SAY-TARGET
   s" ?TARGET" TOKEN-SPELLS? if
      SRCLOC:TOKEN$ >str REJECTION:AT  s" the target test fails here" REJECTION:EMIT-STR
   then
   REJECTION:HELP
   s" build this file only for a target its test admits, or widen the test"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

;package

;using
