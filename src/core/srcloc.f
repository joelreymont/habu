\ srcloc.f - SRCLOC owns the source cells and the last token. A diagnostic
\ that read a stale token would name the wrong place.
\
\ Loads before rejection.f. ORIGIN$, SAME-WORD? and SPELLED call words that
\ load later, so src/core/srcloc/late.f defines them after checker.f.

\ PATH-CELL / PATHLEN-CELL: the innermost open include frame's path, 0/0 with
\ no include frame open: the root source stream's own text (stdin, tty or
\ piped, or the `--load` stream) and the boot prefix. The program file of a
\ plain `hb <file>` has a frame of its own. The address is the frame's, not
\ INCLUDE-PATH's, because a nested include overwrites that buffer.
\ INB-CELL: the start of the buffer INP walks. It is not beside INP/INE: $36C8
\ is INDEX-CELL.
\ All three sit in the $2800..$3000 free header band, below $7FF8 for a
\ `DATA <off> LDR` and below DATA-START.
package SRCLOC
private
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
\ INPUT-END: the byte address after the input the scanner reads.
INE-CELL RESERVED-PTR-U8-CELL INPUT-END
\ CURSOR: the byte address the scanner reads next.
INP-CELL RESERVED-PTR-U8-CELL CURSOR
public
$2800 constant PATH-CELL
$2808 constant PATHLEN-CELL
$2810 constant INB-CELL
\ The loader alone publishes the execution bytes owned by the active file.
\ An inner evaluate changes INB, but never changes this file span.
$2D68 constant OWNED-CELL
$2D70 constant OWNEDLEN-CELL
\ SOURCE-CELL: the address of the process's loader record, its top frame and
\ current root. include.f stores it with `ptr-cell!` as it loads, so a
\ cross-build's copy of include.f routes the store to the image it writes while
\ its code reads the running hb's record.
$2C48 constant SOURCE-CELL
\ The record's first cell is its top frame, the innermost open file's; the next
\ two are the current root's address and length, 0 at the top level. A
\ frame's shared cells: the frame of the file it interrupted, 0 for none, the
\ file's path, its size, -1 until read, its execution copy, 0 when it runs the
\ bytes at FR-BYTES, and FR-BYTES, the bytes' offset from the frame's start.
\ The path sits at FR-PATH, the root right after it, and the bytes at the first
\ cell boundary after the root. No offset depends on PATH-CAP: a cross build's
\ copy of the readers takes the target's PATH-CAP while it reads hb's frames.
0 constant REC-TOP
1 cells constant REC-ROOT
2 cells constant REC-ROOTLEN
0 constant FR-PREV
2 cells constant FR-PATHLEN
4 cells constant FR-SIZE
6 cells constant FR-EXEC-COPY
20 cells constant FR-BYTES
21 cells constant FR-PATH
\ READS-CELL: the process's compile-reads record (src/core/compile-reads.f), as
\ SOURCE-CELL holds its own: a cross-build's copy of that file uses hb's record.
$2C50 constant READS-CELL
7 cells constant READS-PROBE-MAP
8 cells constant READS-PROBE-CAP
9 cells constant READS-PROBE-N
10 cells constant READS-PROBE-XT
11 cells constant READS-PROBE-SUSPENDED
\ ROOTS-CELL: the process's named roots, `hb --root NAME=DIR`
\ (src/core/include.f SOURCE-ROOT:NAMED), as SOURCE-CELL holds its record: an
\ entry a cross-build compiles reads hb's roots as it compiles.
$2C58 constant ROOTS-CELL
;package

package SRCLOC
EXPORT BOOT:data-base
private
TKA-CELL RESERVED-PTR-U8-CELL LAST-TOKEN
\ The last string literal copied out of its source: the copy, and the literal's
\ bytes between its quotes as written. Only the main thread reads source.
PTR-VARIABLE COPY-A   variable COPY-U
PTR-VARIABLE TEXT-A   variable TEXT-U
\ The engine's buffer and its count of tokens read as the literal was recorded.
variable REC-INB   variable REC-TOKENS
public

\ The token the engine read last.
: TOKEN$ ( -- ^u8 n ) LAST-TOKEN @ data-base TKL-CELL + @ ;

\ Restates the token read last, so a record placed at it names another token.
: TOKEN! ( ^u8 n -- ) data-base TKL-CELL + ! LAST-TOKEN ! ;

\ Records the copy c of a string literal whose text in the source is t; an
\ empty copy matches nothing, so it drops the record.
: LITERAL! ( str str -- ) {: c:str t:str :}
   c STR:DATA COPY-A !  c STR:LEN COPY-U !  t STR:DATA TEXT-A !  t STR:LEN TEXT-U !
   data-base INB-CELL + @ REC-INB !  data-base TOKENS-CELL + @ REC-TOKENS ! ;

private
\ A literal's record holds while the engine reads the text it was recorded in
\ and has read at most one token since, the loader it is passed to.
: HELD? ( -- bool )
   data-base INB-CELL + @ REC-INB @ <> IF 0 0= 0= EXIT THEN
   data-base TOKENS-CELL + @ REC-TOKENS @ - {: k:n :}
   k 0 =  k 1 =  or ;

\ The source text of the last string literal when s is exactly its copy and
\ its record holds, else empty.
: LITERAL$ ( str -- str ) {: s:str :}
   s STR:DATA COPY-A @ =  s STR:LEN COPY-U @ =  and IF
      HELD? IF TEXT-A @ TEXT-U @ >str EXIT THEN
   THEN
   s" " ;
;package
