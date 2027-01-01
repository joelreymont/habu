\ build.f - test/file-objects.f's child, which builds the fixtures here in the out root HABU_OUT names.
\ Its arguments: a file of the bytes of the kernel object every build links, then the mode, if any (MODE$).

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/build-out.f
require src/habu/layout.f
require src/habu/address-cells.f
require src/habu/xref.f
require src/habu/intern.f
require src/compiler/native/shadow.f
require src/compiler/target/model.f
require src/habu/linker.f
require src/habu/link-data.f
require src/os/script-argv.f
require src/core/rejection.f
require test/dictionary-fixture.f

package FILE-OBJECTS-BUILD

PATH-CAP BUFFER: PROG-BUF

: OUT$ ( str -- str )
   {: name:str :}
   BUILD-OUT:BASE$ name PROG-BUF FS:JOIN-PATH {: u:n :}
   PROG-BUF u >str ;

: PROG$ ( -- str ) s" prog" OUT$ ;

: PAD ( -- ) s" test/fixtures/file-objects/pad.f" included ;
: RESIDUE ( -- ) s" test/fixtures/file-objects/residue.f" included ;
: LOAD-AGAIN ( -- ) s" test/fixtures/file-objects/again.f" included ;
: SHAPE ( -- ) s" test/fixtures/file-objects/shape.f" included ;
: MARK ( -- ) s" test/fixtures/file-objects/mark.f" included ;
: DEFER-UNSET ( -- ) s" test/fixtures/defer-unset.f" included ;
: COUNT-FILE ( -- ) DEFER-UNSET s" test/fixtures/file-objects/count.f" included ;

: ROLLBACK ( -- ) s" test/fixtures/file-objects/rollback.f" included ;
: FLAG ( -- ) s" test/fixtures/file-objects/flag.f" included ;
: GAP ( -- ) s" test/fixtures/file-objects/gap.f" included ;
: NEW-WORDLIST ( -- ) s" test/fixtures/file-objects/wordlist.f" included ;

\ The second argument, second, shifted, stop or facts, or none; any other is a usage error.
: MODE$ ( -- str )
   SCRIPT-ARGC 1 = if s" " exit then
   SCRIPT-ARGC 2 = if
      1 SCRIPT-ARGV$ s" second" STR:= if s" second" exit then
      1 SCRIPT-ARGV$ s" shifted" STR:= if s" shifted" exit then
      1 SCRIPT-ARGV$ s" stop" STR:= if s" stop" exit then
      1 SCRIPT-ARGV$ s" facts" STR:= if s" facts" exit then
   then
   s" build: unknown argument" EXIT-STATUS:USAGE die ;

: SECOND? ( -- bool ) MODE$ s" second" STR:= ;
: SHIFTED? ( -- bool ) MODE$ s" shifted" STR:= ;
: STOP? ( -- bool ) MODE$ s" stop" STR:= ;
: FACTS? ( -- bool ) MODE$ s" facts" STR:= ;

\ The case's code is the one wanted, or the build ends rc 1 with the message.
: EXPECT ( n n str -- )
   {: rc:n want:n msg:str :}
   rc want <> if msg EXIT-STATUS:FAILURE die then ;

: STOP-FILE ( -- )
   COUNT-FILE
   ['] RESIDUE catch 70 s" build: STOP-FILE: residue.f not rejected" EXPECT
   ['] RESIDUE catch LINKER:E-FAILED s" build: STOP-FILE: a load after a rejected file ran" EXPECT
   [: PROG$ LINKER:WRITE ;] catch LINKER:E-FAILED
   s" build: STOP-FILE: a write after a rejected file ran" EXPECT ;

: STOP-BODY ( -- )
   [: s" 16 allot : FOB-BAD ( -- n ) dup ;" evaluate-closed ;] catch
   70 s" build: STOP-BODY: the definition was not rejected" EXPECT
   [: PROG$ LINKER:WRITE ;] catch LINKER:E-FAILED s" build: STOP-BODY: a write after a caught failed text ran" EXPECT
   ['] RESIDUE catch LINKER:E-FAILED s" build: STOP-BODY: a load after a caught failed text ran" EXPECT ;

: STOP-INSIDE ( -- )
   ['] ROLLBACK catch LINKER:E-FAILED
   s" build: STOP-INSIDE: a file's caught failed text was not rejected" EXPECT
   [: PROG$ LINKER:WRITE ;] catch LINKER:E-FAILED s" build: STOP-INSIDE: a write after a file's caught failed text ran" EXPECT ;

: STOP-STORE ( -- )
   ['] FLAG catch LINKER:E-STORE
   s" build: STOP-STORE: a flag set on hb's newest record was not rejected" EXPECT ;

: STOP-GAP ( -- )
   8 allot
   ['] GAP catch LINKER:E-STORE
   s" build: STOP-GAP: a store into a cell no file holds was not rejected" EXPECT ;

: STOP-WORDLIST ( -- )
   ['] NEW-WORDLIST catch LINKER:E-WORDLIST
   s" build: STOP-WORDLIST: a file that made a wordlist was not rejected" EXPECT ;

\ ---- the build's state, printed so a cold and a warm build compare as text ----
variable STRINGS                      \ the bodies INTERN:EACH-STRING visited

CAST: >DOUBLE ( n -- [ n -- n ] )
CAST: >CELL ( n -- [ -- ^n ] )
CAST: >RUN ( n -- [ -- ] )
CAST: >ANSWER ( n -- [ -- n ] )
CAST: >SPACE ( n -- ^u8 )

\ The host entry of the build's word named by the string.
: ENTRY ( str -- n )
   XREF-FIND MATCH nullable
      none OF s" file-objects build: a word the build defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

\ The build's word named by the string becomes its program's entry.
: ENTRY! ( str -- ) ENTRY >RUN APP-ENTRY:XT-CELL! ;

\ The record's name, then its fields.
: RECORD. ( n -- )
   XREF-REC {: rec:^ :}
   rec XREF-NAME$ type cr
   rec XREF-FLAGS FMT:.INT space  rec XREF-WORDLIST FMT:.INT space  rec XREF-LEN FMT:.INT cr ;

\ Each record from the first, then the counts of emissions and interned
\ strings.
: STATE. ( n -- )
   {: first:n :}
   ndict@ first ?do i RECORD. loop
   NSHADOW:EMISSIONS .
   0 STRINGS !  [: drop 1 STRINGS +! ;] INTERN:EACH-STRING  STRINGS @ . ;

\ Three of the build's words, called through their host entries.
: RUN-WORDS ( -- )
   21 s" FILE-OBJECTS-SHAPE:DOUBLE" ENTRY >DOUBLE execute .
   s" FILE-OBJECTS-COUNT:TALLY" ENTRY >CELL execute @ .
   s" FILE-OBJECTS-COUNT:HI" ENTRY >RUN execute ;

\ Defines the build's word answering its space's start, which only a package importing BOOT's data-base reads.
: SPACE-WORD ( -- )
   SB-RESET
   s" package FILE-OBJECTS-SPACE private EXPORT BOOT:data-base public : START ( -- n ) data-base " SB-APPEND
   BOOT:IMAGE-BASE-CELL FMT:SB-INT
   s"  + @ ; ;package" SB-APPEND
   SB$ evaluate-closed ;

: SPACE-START ( -- n ) s" FILE-OBJECTS-SPACE:START" ENTRY >ANSWER execute ;

\ The build's cell entries, after SPACE-WORD.
: CELL-ENTRIES ( -- ^n n )
   SPACE-START >SPACE {: at:^ :}
   at  here NULL-PTR - SPACE-START - >str ADDRESS-CELLS:DATA-SPAN ;

\ What the entry of the named variable's cell declares it to hold.
: HOLDS$ ( str -- str )
   ENTRY >CELL execute NULL-PTR - SPACE-START - {: off:n :}
   CELL-ENTRIES {: entries:^ count:n :}
   count 0 ?do
      entries i cells + @ {: entry:n :}
      entry RELOC:XTCELL-OFF-MASK and off = if
         entry RELOC:XTCELL-DATA-TAG and 0<> if s" data" else s" xt" then
         unloop exit
      then
   loop
   s" nothing" ;

\ The entries later files gave count.f's cells.
: LATE-CELLS. ( -- )
   s" SPARE holds " type  s" FILE-OBJECTS-COUNT:SPARE" HOLDS$ type
   s" , MARKED " type  s" FILE-OBJECTS-COUNT:MARKED" HOLDS$ type cr ;

: BODY ( -- )
   ndict@ {: first:n :}
   SECOND? if PAD then
   s" src/core/pointer-storage.f" included   \ main.f's definers: a kernel build defines no require
   SHIFTED? if                     \ moves later files' records, emissions, wordlist ids and data
      s" package FILE-OBJECTS-SHIFT public : ONE ( -- n ) 1 ; ;package" evaluate-closed
      24 allot
   then
   COUNT-FILE
   SHAPE
   s" : FILE-OBJECTS-BODY-SUM ( n n -- n ) + ;" evaluate-closed
   8 allot
   s" test/fixtures/file-objects/main.f" included
   s" FILE-OBJECTS-MAIN:RUN" ENTRY!
   s" test/fixtures/file-objects/reopen.f" included
   MARK
   LOAD-AGAIN LOAD-AGAIN
   PROG$ LINKER:WRITE
   s" FILE-OBJECTS-MARK:RUN" ENTRY!  s" marked" OUT$ LINKER:WRITE
   first STATE.  RUN-WORDS  SPACE-WORD LATE-CELLS. ;

\ ---- stop mode's caught text that declares an older cell ----
: ENTRIES-N ( -- n ) CELL-ENTRIES nip ;
\ The offset of entry i's cell from the space's start.
: CELL-OFF ( n -- n )
   cells CELL-ENTRIES drop + @ RELOC:XTCELL-OFF-MASK and ;

: STOP-OLDER ( -- )
   s" src/core/pointer-storage.f" included
   DEFER-UNSET
   SPACE-WORD
   s" package FILE-OBJECTS-OLDER private EXPORT BOOT:xt! public variable OLDER : DECLARE ( -- ) 0 OLDER xt! ; ;package"
   evaluate-closed
   ENTRIES-N {: before:n :}
   [: s" PERSISTED-PTR-VARIABLE FOB-FAILED FILE-OBJECTS-OLDER:DECLARE 12345 throw" evaluate-closed ;] catch
   12345 s" build: STOP-OLDER: the text did not throw its code" EXPECT
   ENTRIES-N before 2 +
   s" build: STOP-OLDER: a failed text's late declaration of an older cell did not stay" EXPECT
   s" FILE-OBJECTS-OLDER:DECLARE" ENTRY >RUN execute
   ENTRIES-N before 2 + s" build: STOP-OLDER: declaring the older cell again added an entry" EXPECT
   s" defer FOB-AFTER-OLDER ( -- n ) : FOB-INSTALL ( -- ) [: 42 ;] is FOB-AFTER-OLDER ; FOB-INSTALL" evaluate-closed
   ENTRIES-N before 3 + s" build: STOP-OLDER: a later declaration did not add one entry" EXPECT
   before 2 + CELL-OFF  before CELL-OFF  > bool>n -1
   s" build: STOP-OLDER: the later cell does not lie past the failed one" EXPECT
   s" FOB-AFTER-OLDER" ENTRY >ANSWER execute
   42 s" build: STOP-OLDER: the later defer does not run its quotation" EXPECT ;

\ ---- stop mode's later builds: a compile after a link, edit sequences, the twins ----
PATH-CAP BUFFER: DIR-BUF
PATH-CAP BUFFER: FIRST-BUF
PATH-CAP BUFFER: SECOND-BUF
PATH-CAP BUFFER: THIRD-BUF
PATH-CAP BUFFER: FOURTH-BUF
PATH-CAP BUFFER: FIFTH-BUF

: DIR$ ( str -- str )
   {: d:str :}
   BUILD-OUT:BASE$ d DIR-BUF FS:JOIN-PATH {: u:n :}
   DIR-BUF u >str ;

\ The named file in the directory under the out root, joined into the buffer.
: FILE-IN ( str str ^u8 -- str )
   {: d:str name:str dst:^ :}
   d DIR$ name dst FS:JOIN-PATH {: u:n :}
   dst u >str ;

: EDIT-A$ ( -- str ) s" edit" s" a.f" FIRST-BUF FILE-IN ;
: SHARE-P$ ( -- str ) s" share" s" p.f" FIRST-BUF FILE-IN ;
: SHARE-Q$ ( -- str ) s" share" s" q.f" SECOND-BUF FILE-IN ;
: LAID-R$ ( -- str ) s" laid" s" r.f" FIRST-BUF FILE-IN ;
: LAID-S$ ( -- str ) s" laid" s" s.f" SECOND-BUF FILE-IN ;
: PARTS-A$ ( -- str ) s" parts" s" a.f" FIRST-BUF FILE-IN ;
: PARTS-B$ ( -- str ) s" parts" s" b.f" SECOND-BUF FILE-IN ;
: PARTS-C$ ( -- str ) s" parts" s" c.f" THIRD-BUF FILE-IN ;
: TWIN-X$ ( -- str ) s" twin-x" s" a.f" FIRST-BUF FILE-IN ;
: TWIN-Y$ ( -- str ) s" twin-y" s" a.f" SECOND-BUF FILE-IN ;
: NONE-K$ ( -- str ) s" none" s" k.f" FIRST-BUF FILE-IN ;
: NONE-PROG$ ( -- str ) s" none" s" prog" SECOND-BUF FILE-IN ;

\ Given a build's caught code: that code, or its LINKER:COMPILED when it threw none.
: RESULT ( n -- n ) dup 0= if drop LINKER:COMPILED then ;

\ The text, then three builds' results; the caller ends the line.
: RESULTS. ( str n n n -- )
   {: s:str one:n two:n three:n :}
   s type  one FMT:.INT space  two FMT:.INT space  three FMT:.INT ;

: MIXED-BUILD ( -- n )
   [: s" app" RTARGET:HOST-TARGET [: COUNT-FILE  SHAPE ;] LINKER:WITH ;]
   catch RESULT ;

\ count.f alone, then count.f and shape.f twice: shape.f compiles after count.f links.
: MIXED ( -- )
   [: s" app" RTARGET:HOST-TARGET [: COUNT-FILE ;] LINKER:WITH ;]
   catch RESULT {: one:n :}
   MIXED-BUILD {: two:n :}
   MIXED-BUILD {: three:n :}
   s" mixed: compiled " one two three RESULTS. cr ;

: EDIT-BUILD ( -- n )
   [: s" app" RTARGET:HOST-TARGET [: EDIT-A$ included  s" test/fixtures/file-objects/edit-b.f" included ;]
      LINKER:WITH ;]
   catch RESULT ;

\ a.f, the earlier file, grows its variable.
: EDITS ( -- )
   s" edit" DIR$ FS:MAKE-DIR
   EDIT-A$ s\" package FILE-OBJECTS-EDIT-A public variable V ;package\n" FS:WRITE-ALL
   EDIT-BUILD {: one:n :}
   EDIT-A$ s\" package FILE-OBJECTS-EDIT-A public variable V 8 allot ;package\n"
   FS:WRITE-ALL
   EDIT-BUILD {: two:n :}
   EDIT-BUILD {: three:n :}
   s" edit: compiled " one two three RESULTS. cr ;

\ ---- a later file that spells an earlier file's name ----
\ The case's directory, kept here: LINKER:WITH's body reading a local is E-LOCAL-ESCAPE.
PATH-CAP BUFFER: LEAD-BUF  variable LEAD-U

: LEAD-FILE$ ( str ^u8 -- str )
   {: name:str dst:^ :}
   LEAD-BUF LEAD-U @ >str name dst FS:JOIN-PATH {: u:n :}
   dst u >str ;
: LEAD-C$ ( -- str ) s" c.f" FIRST-BUF LEAD-FILE$ ;
: LEAD-D$ ( -- str ) s" d.f" SECOND-BUF LEAD-FILE$ ;

: LEAD-BUILD ( -- n )
   [: s" app" RTARGET:HOST-TARGET [: LEAD-C$ included  LEAD-D$ included ;] LINKER:WITH ;] catch RESULT ;

\ d.f's public V with the spelling in a comment, after a variable W when the flag is true.
: LEAD-D! ( str bool -- )
   {: spell:str grown:bool :}
   LEAD-D$ s" package FILE-OBJECTS-LEAD-D public " FS:WRITE-ALL
   grown if LEAD-D$ s" variable W " FS:APPEND-FILE then
   LEAD-D$ s" variable V ( " FS:APPEND-FILE
   LEAD-D$ spell FS:APPEND-FILE
   LEAD-D$ s\"  ) ;package\n" FS:APPEND-FILE ;

\ c.f, then d.f, which spells c.f's name in a comment and gains a variable before its first in the second build. The
\ fourth build loads d.f alone, which compiles only when d.f's object names c.f.
: LEAD-TAILS ( str str str -- )
   {: dir:str c:str spell:str :}
   BUILD-OUT:BASE$ dir LEAD-BUF FS:JOIN-PATH LEAD-U !
   LEAD-BUF LEAD-U @ >str FS:MAKE-DIR
   LEAD-C$ c FS:WRITE-ALL
   spell false LEAD-D!
   LEAD-BUILD {: one:n :}
   spell true LEAD-D!
   LEAD-BUILD {: two:n :}
   LEAD-BUILD {: three:n :}
   [: s" app" RTARGET:HOST-TARGET [: LEAD-D$ included ;] LINKER:WITH ;] catch RESULT {: four:n :}
   dir type  s" : compiled " one two three RESULTS.  space four FMT:.INT cr ;

: TAILS ( -- )
   s" tail" s\" package FILE-OBJECTS-LEAD-C public variable V ;package\n" s" FILE-OBJECTS-LEAD-C:V" LEAD-TAILS ;

: HATS ( -- )
   s" hat" s\" package FILE-OBJECTS-LEAD-C public variable V ;package\n" s" ^FILE-OBJECTS-LEAD-C:V" LEAD-TAILS ;

: LENTS ( -- )
   s" lent" s\" package FILE-OBJECTS-LEAD-C public variable V ;package\n" s" &FILE-OBJECTS-LEAD-C:V" LEAD-TAILS ;

: GLOBAL-HATS ( -- )
   s" global-hat" s\" variable FILE-OBJECTS-LEAD-G\n" s" ^FILE-OBJECTS-LEAD-G" LEAD-TAILS ;

: SHARE-BUILD ( -- n )
   [: s" app" RTARGET:HOST-TARGET [: SHARE-P$ included  SHARE-Q$ included ;] LINKER:WITH ;] catch RESULT ;

\ p.f, the earlier file, comes to declare q.f's package too, as q.f's object does: q.f
\ spells no other name of p.f's.
: SHARES ( -- )
   s" share" DIR$ FS:MAKE-DIR
   SHARE-P$ s\" package FILE-OBJECTS-SHARE-P public variable V ;package\n" FS:WRITE-ALL
   SHARE-Q$ s\" package FILE-OBJECTS-SHARE-Q public variable U ;package\n" FS:WRITE-ALL
   SHARE-BUILD {: one:n :}
   SHARE-P$ s\" package FILE-OBJECTS-SHARE-Q public variable W ;package\n" FS:APPEND-FILE
   SHARE-BUILD {: two:n :}
   SHARE-BUILD {: three:n :}
   s" share: compiled " one two three RESULTS. cr ;

: LAID-BUILD ( -- n )
   [: s" app" RTARGET:HOST-TARGET [: LAID-R$ included  LAID-S$ included ;] LINKER:WITH ;] catch RESULT ;

\ r.f, the earlier file, comes to lay the string s.f's object lays, and spells none of s.f's
\ names.
: LAIDS ( -- )
   s" laid" DIR$ FS:MAKE-DIR
   LAID-R$ s\" package FILE-OBJECTS-LAID-R public variable V ;package\n" FS:WRITE-ALL
   LAID-S$ s\" package FILE-OBJECTS-LAID-S public : SAY ( -- str ) s\" late\" ; ;package\n"
   FS:WRITE-ALL
   LAID-BUILD {: one:n :}
   LAID-R$ s\" package FILE-OBJECTS-LAID-R : WORDS ( -- ) s\" late\" type ; ;package\n"
   FS:APPEND-FILE
   LAID-BUILD {: two:n :}
   LAID-BUILD {: three:n :}
   s" laid: compiled " one two three RESULTS. cr ;

: PARTS-BUILD ( -- n )
   [: s" app" RTARGET:HOST-TARGET [: PARTS-A$ included  PARTS-B$ included  PARTS-C$ included ;] LINKER:WITH ;]
   catch RESULT ;

\ b.f, a part of a.f's package, changes its private constant K, which c.f spells before it reopens
\ the package and again to store it into its own V: only the spelling after the open compiles c.f.
: PARTS ( -- )
   s" parts" DIR$ FS:MAKE-DIR
   PARTS-A$ s\" package FILE-OBJECTS-PARTS public : ONE ( -- n ) 1 ; ;package\n" FS:WRITE-ALL
   PARTS-B$ s\" package FILE-OBJECTS-PARTS 5 constant K ;package\n" FS:WRITE-ALL
   PARTS-C$ s\" package FILE-OBJECTS-PARTS-C public variable V ( K ) ;package\n" FS:WRITE-ALL
   PARTS-C$ s\" package FILE-OBJECTS-PARTS K FILE-OBJECTS-PARTS-C:V ! ;package\n" FS:APPEND-FILE
   PARTS-BUILD {: one:n :}
   PARTS-B$ s\" package FILE-OBJECTS-PARTS 6 constant K ;package\n" FS:WRITE-ALL
   PARTS-BUILD {: two:n :}
   PARTS-BUILD {: three:n :}
   s" parts: compiled " one two three RESULTS. cr ;

: TWIN-X-BUILD ( -- n ) [: s" app" RTARGET:HOST-TARGET [: TWIN-X$ included ;] LINKER:WITH ;] catch RESULT ;
: TWIN-Y-BUILD ( -- n ) [: s" app" RTARGET:HOST-TARGET [: TWIN-Y$ included ;] LINKER:WITH ;] catch RESULT ;

\ Two files of one name, each built alone in turn: each keeps an object of its own.
: TWINS ( -- )
   s" twin-x" DIR$ FS:MAKE-DIR  s" twin-y" DIR$ FS:MAKE-DIR
   TWIN-X$ s\" package FILE-OBJECTS-TWIN-X public variable V ;package\n" FS:WRITE-ALL
   TWIN-Y$ s\" package FILE-OBJECTS-TWIN-Y public variable V ;package\n" FS:WRITE-ALL
   TWIN-X-BUILD {: one:n :}
   TWIN-Y-BUILD {: two:n :}
   TWIN-X-BUILD {: three:n :}
   TWIN-Y-BUILD {: four:n :}
   s" twins: compiled " one two three RESULTS.  space four FMT:.INT cr ;

\ The body's caught text leaves a record before any file loads, allotting
\ nothing: k.f's load then answers E-FAILED and nothing is written.
: NONE-WRITTEN ( -- n )
   [: s" app" RTARGET:HOST-TARGET [:
         [: s" : FOB-GONE ( -- ) ; 12345 throw" evaluate-closed ;] catch
         12345 s" build: NONES: the text's throw was not caught" EXPECT
         NONE-K$ included  s" FOB-K" ENTRY!  NONE-PROG$ LINKER:WRITE ;]
      LINKER:WITH ;]
   catch RESULT ;

: NONES ( -- )
   s" none" DIR$ FS:MAKE-DIR
   NONE-K$ s\" : FOB-K ( -- ) ;\n" FS:WRITE-ALL
   s" none: compiled " type  NONE-WRITTEN FMT:.INT cr ;

\ ---- the full-dictionary case's source directory ----
PATH-CAP BUFFER: SEQ-DIR  variable SEQ-DIR-U   \ the directory the build loads from: LINKER:WITH keeps its quotation

: SEQ-DIR! ( str -- )
   {: d:str :}
   d STR:DATA SEQ-DIR d STR:LEN BYTE-COPY  d STR:LEN SEQ-DIR-U ! ;
: SEQ-DIR$ ( -- str ) SEQ-DIR SEQ-DIR-U @ >str ;

\ ---- a warm build at a full dictionary ----
1024 constant RECORD-CAP
RECORD-CAP BUFFER: WARM-RECORD   variable WARM-RECORD-U

: FULL-A$ ( str -- str ) s" a.f" FIRST-BUF FILE-IN ;
: FULL-FREE$ ( str -- str ) s" free.f" THIRD-BUF FILE-IN ;
: FULL-B$ ( str -- str ) s" b.f" SECOND-BUF FILE-IN ;

\ The directory's a.f, whose FILL creates words named from a number until the number of records it is given is free,
\ counted from DICT-CAP, which a.f cannot spell, as a literal. a.f leaves 64 records free.
: FULL-A! ( str -- )
   {: d:str :}
   d FULL-A$ s\" package FILE-OBJECTS-FULL\ncreate NB 15000 allot\n: ENTRY ( n n -- ) {: k:n at:n :}\n" FS:WRITE-ALL
   d FULL-A$ s\"    15 0 do  s\" create F000000 \" str> drop i + c@  NB at 15 * + i + c!  loop\n" FS:APPEND-FILE
   d FULL-A$ s\"    k  6 0 do  dup 10 mod s\" 0123456789\" str> drop + c@  NB at 15 * 13 + i - + c!  10 /  loop drop ;\n" FS:APPEND-FILE
   d FULL-A$ s\" : CHUNK ( n n -- ) {: first:n k:n :}\n   k 0 ?do  first i +  i ENTRY  loop\n" FS:APPEND-FILE
   d FULL-A$ s\"    NB k 15 * >str evaluate-closed ;\npublic\n: FILL ( n n -- ) {: free:n first:n :}\n   " FS:APPEND-FILE
   d FULL-A$ DICT-CAP FMT:INT$ FS:APPEND-FILE
   d FULL-A$ s\"  ndict@ - free - {: t:n :}\n   t 0 ?do  first i +  t i - 1000 min  CHUNK  1000 +loop ;\n" FS:APPEND-FILE
   d FULL-A$ s\" 64 0 FILL\n;package\n" FS:APPEND-FILE ;

\ The directory's free.f, which takes a.f's free records until the number the text spells is free, its words named
\ past a.f's.
: FULL-FREE! ( str str -- )
   {: d:str free:str :}
   d FULL-FREE$ free FS:WRITE-ALL
   d FULL-FREE$ s\"  900000 FILE-OBJECTS-FULL:FILL\n" FS:APPEND-FILE ;

\ The directory's b.f, three words spelling no name of a.f's.
: FULL-B! ( str -- )
   {: d:str :}
   d FULL-B$ s\" : FILE-OBJECTS-FULL-ONE ( -- n ) 1 ;\n: FILE-OBJECTS-FULL-TWO ( -- n ) 2 ;\n" FS:WRITE-ALL
   d FULL-B$ s\" : FILE-OBJECTS-FULL-THREE ( -- n ) 3 ;\n" FS:APPEND-FILE ;

\ A build of the directory's a.f, free.f and b.f, the records it prints captured.
variable TARGET-FIRST
variable TARGET-A-RECS
variable TARGET-FREE
: FULL-PARTS ( -- )
   ndict@ TARGET-FIRST !
   SEQ-DIR$ FULL-A$ included
   ndict@ TARGET-FIRST @ - TARGET-A-RECS !
   SEQ-DIR$ FULL-FREE$ included
   DICT-CAP ndict@ - TARGET-FREE !
   SEQ-DIR$ FULL-B$ included
   s" FILE-OBJECTS-FULL-THREE" ENTRY >ANSWER execute 3 s" full dictionary: linked word returned wrong value" EXPECT ;

: FULL-BUILD ( str -- n )
   SEQ-DIR!
   REJECTION:QUIET@ {: q:n :}
   0 REJECTION:QUIET!  REJECTION:CAPTURE
   [: s" app" RTARGET:HOST-TARGET ['] FULL-PARTS LINKER:WITH ;]
   catch RESULT
   REJECTION:BUFFER-OFF  q REJECTION:QUIET! ;

\ Whether WARM-RECORD is the cold build's record, whose path names full-cold where the warm one's names full.
: SAME-RECORD? ( -- bool )
   REJECTION:BUFFER$ {: cs:str :}
   cs STR:DATA cs STR:LEN {: c:^ cu:n :}
   WARM-RECORD WARM-RECORD-U @ {: w:^ wu:n :}
   s" full-cold" DIR$ {: d:str :}
   d STR:LEN {: du:n :}
   cs d STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N du + 5 - ENDOF
   ;MATCH {: k:n :}
   k 0< if false exit then
   wu cu 5 - <> if false exit then
   w k >str c k >str STR:= 0= if false exit then
   w k + wu k - >str c k + 5 + wu k - >str STR:= ;

\ free.f leaves eight records free, b.f links, and then two, fewer than b.f's three: b.f's object must not link past
\ the dictionary's end, so b.f compiles and is rejected as a cold build of the same sources is. a.f, unchanged, links
\ warm. A fourth build, after that caught rejection, links a.f and is rejected the same way. full-cold holds them.
\ The bound is on ndict@ (host and target records), not the size of a cached
\ target object. Fill the real host before the five full cases so their
\ unrelated prefix need not be written to and read from the target cache.
\ Measure the linker's own records; reserve 128 additional slots, enough for
\ FULL-A's helper and 64 free slots. The actual bound still comes from DICT-CAP.
variable OPEN-NDICT
: OPEN-COUNT ( -- ) ndict@ OPEN-NDICT ! ;
: FULL-PREPARE ( -- )
   s" app" RTARGET:HOST-TARGET ['] OPEN-COUNT LINKER:WITH
   OPEN-NDICT @ ndict@ - 128 + DICTIONARY-FIXTURE:LEAVE-FREE ;

: BY-FULL ( -- )
   s" full" DIR$ FS:MAKE-DIR  s" full-cold" DIR$ FS:MAKE-DIR
   s" full" FULL-A!  s" full" s" 8" FULL-FREE!  s" full" FULL-B!
   s" full" FULL-BUILD {: one:n :}
   TARGET-FREE @ 8 s" full dictionary: cold B has wrong free slots" EXPECT
   s" full" FULL-BUILD {: two:n :}
   TARGET-FREE @ 8 s" full dictionary: warm B has wrong free slots" EXPECT
   s" full" s" 2" FULL-FREE!
   s" full" FULL-BUILD {: three:n :}
   TARGET-FREE @ 2 s" full dictionary: cached B does not face two free slots" EXPECT
   REJECTION:BUFFER$ {: r:str :}
   r STR:LEN RECORD-CAP min {: u:n :}
   r STR:DATA WARM-RECORD u BYTE-COPY  u WARM-RECORD-U !
   s" full" FULL-BUILD {: four:n :}
   TARGET-FREE @ 2 s" full dictionary: repeated failure has wrong free slots" EXPECT
   s" full-cold" FULL-A!  s" full-cold" s" 2" FULL-FREE!  s" full-cold" FULL-B!
   s" full-cold" FULL-BUILD {: cold:n :}
   TARGET-FREE @ 2 s" full dictionary: fresh B has wrong free slots" EXPECT
   s" full: compiled " one two three RESULTS.  space four FMT:.INT  s"  cold " type cold FMT:.INT
   s"  same record " type  SAME-RECORD? bool>n FMT:.INT cr ;

\ Preserve the independent large-target-object boundary: Maki reaches more than
\ 65,536 records in a real source. Serialize that many actual target records
\ once and reload the same object able to run a reached word. The separate
\ capacity sequence needs no large serialized prefix after this witness.
: LARGE-TARGET ( -- )
   s" large-target" DIR$ FS:MAKE-DIR
   s" large-target" FULL-A! s" large-target" s" 8" FULL-FREE! s" large-target" FULL-B!
   s" large-target" FULL-BUILD 3 s" large target: cold build" EXPECT
   TARGET-A-RECS @ 65536 > bool>n -1 s" large target: fewer than 65,537 real target records" EXPECT
   s" large-target" FULL-BUILD 0 s" large target: warm build links the saved object" EXPECT
   TARGET-A-RECS @ 65536 > bool>n -1 s" large target: warm record count below boundary" EXPECT ;

\ A saved object records names even when a definer derives them. These
\ checks concern cache placement, not startup, the registry or CLI policy:
\ run the actual linker with the same explicit load order. The cold and
\ warm rejection must be byte-identical, and the independent cold object
\ must really have compiled. No application image is needed.
: NAME-H$ ( -- str ) SEQ-DIR$ s" h.f" FIRST-BUF FILE-IN ;
: NAME-W$ ( -- str ) SEQ-DIR$ s" w.f" SECOND-BUF FILE-IN ;
: NAME-H ( -- ) NAME-H$ included ;
: NAME-WH ( -- ) NAME-W$ included NAME-H ;
: NAME-SOLO ( -- ) s" app" RTARGET:HOST-TARGET ['] NAME-H LINKER:WITH ;
: NAME-CLASH ( -- ) s" app" RTARGET:HOST-TARGET ['] NAME-WH LINKER:WITH ;
: NAME-RECORD ( -- n ) REJECTION:QUIET@ {: q:n :} 0 REJECTION:QUIET! REJECTION:CAPTURE ['] NAME-CLASH catch REJECTION:BUFFER-OFF q REJECTION:QUIET! ;
: NAME-CASES ( str str -- ) {: name:str place:str :}
   NAME-RECORD 70 s" name clash: cold rejection" EXPECT
   REJECTION:BUFFER$ {: record:str :}
   record name STR:CONTAINS? bool>n -1 s" name clash: diagnostic name" EXPECT
   record place STR:CONTAINS? bool>n -1 s" name clash: diagnostic source" EXPECT
   record STR:LEN RECORD-CAP <= bool>n -1 s" name clash: diagnostic fits" EXPECT
   record STR:DATA WARM-RECORD record STR:LEN BYTE-COPY
   record STR:LEN WARM-RECORD-U !
   NAME-SOLO
   LINKER:COMPILED 1 s" name clash: initial uncontested definition compiled" EXPECT
   NAME-RECORD 70 s" name clash: cached definition rejected" EXPECT
   LINKER:LINKED 1 s" name clash: prior name really linked" EXPECT
   REJECTION:BUFFER$ WARM-RECORD WARM-RECORD-U @ >str STR:= bool>n -1
   s" name clash: warm diagnostic differs" EXPECT ;

: NAME-CLAUSE ( -- )
   s" clause" SEQ-DIR! SEQ-DIR$ DIR$ FS:MAKE-DIR
   NAME-H$ s\" : FILE-OBJECTS-CL ( -- ) create does> ( -- ) drop ;\n" FS:WRITE-ALL
   NAME-W$ s\" : FILE-OBJECTS-CL;does ( -- ) ;\n" FS:WRITE-ALL
   s" error[E-DUPLICATE-DEFINITION]: `FILE-OBJECTS-CL;does`" s" /h.f:1:3" NAME-CASES ;
\ The inherited divisor fact propagates through H2's unchanged source.
\ Explicit predecessor loads are the real linker cache boundary; the
\ application loader and process exit are covered elsewhere.
: DZ-C$ ( -- str ) SEQ-DIR$ s" dz-callee.f" FIRST-BUF FILE-IN ;
: DZ-M$ ( -- str ) SEQ-DIR$ s" dz-mid.f" SECOND-BUF FILE-IN ;
: DZ-R$ ( -- str ) SEQ-DIR$ s" dz-main.f" THIRD-BUF FILE-IN ;
: DZ-HALVE ( bool -- ) {: div:bool :}
   DZ-C$ s\" package FILE-OBJECTS-DIVISOR\npublic\n: HALVE ( n n -- n ) " FS:WRITE-ALL
   DZ-C$ div if s" /" else s" drop" then FS:APPEND-FILE
   DZ-C$ s\"  ;\n;package\n" FS:APPEND-FILE ;
: DZ-MAIN! ( str -- ) {: d:str :}
   DZ-R$ s\" \\ predecessor loaded first\n: MAIN ( -- ) 7 " FS:WRITE-ALL
   DZ-R$ d FS:APPEND-FILE DZ-R$ s\"  H2 . ;\n" FS:APPEND-FILE ;
: DZ-BODY ( -- ) DZ-C$ included DZ-M$ included DZ-R$ included ;
: DZ-BUILD ( -- ) s" app" RTARGET:HOST-TARGET ['] DZ-BODY LINKER:WITH ;
: DZ-REJECT ( -- )
   REJECTION:CAPTURE ['] DZ-BUILD catch REJECTION:BUFFER-OFF
   70 s" divisor: real cached/cold rejection" EXPECT
   REJECTION:BUFFER$ {: r:str :}
   r s" error[E-DIV-ZERO]: zero divisor: a literal 0 divisor has no quotient" STR:CONTAINS? bool>n -1
   s" divisor: zero divisor reason" EXPECT
   r s" 2 | : MAIN ( -- ) 7 0 H2 . ;" STR:CONTAINS? bool>n -1
   s" divisor: rejects MAIN" EXPECT
   r DZ-R$ STR:CONTAINS? bool>n -1 s" divisor: source path" EXPECT ;
: DZ-CASE ( -- )
   s" divisor" SEQ-DIR! SEQ-DIR$ DIR$ FS:MAKE-DIR
   true DZ-HALVE
   DZ-M$ s\" \\ predecessor loaded first\n: H2 ( n n -- n ) FILE-OBJECTS-DIVISOR:HALVE ;\n" FS:WRITE-ALL
   s" 0" DZ-MAIN!
   DZ-REJECT
   false DZ-HALVE DZ-BUILD
   true DZ-HALVE DZ-REJECT
   s" 1" DZ-MAIN! DZ-BUILD
   s" 0" DZ-MAIN! DZ-REJECT ;

: STOPS ( -- )
   s" app" RTARGET:HOST-TARGET [: STOP-FILE ;] LINKER:WITH
   s" app" RTARGET:HOST-TARGET [: STOP-BODY ;] LINKER:WITH
   s" app" RTARGET:HOST-TARGET [: STOP-INSIDE ;] LINKER:WITH
   s" app" RTARGET:HOST-TARGET [: STOP-STORE ;] LINKER:WITH
   s" app" RTARGET:HOST-TARGET [: STOP-GAP ;] LINKER:WITH
   s" app" RTARGET:HOST-TARGET [: STOP-WORDLIST ;] LINKER:WITH
   MIXED EDITS TAILS HATS LENTS GLOBAL-HATS SHARES LAIDS PARTS TWINS NONES
   s" app" RTARGET:HOST-TARGET [: STOP-OLDER ;] LINKER:WITH
   NAME-CLAUSE DZ-CASE
   LARGE-TARGET FULL-PREPARE BY-FULL
   s" stopped" type cr ;

\ ---- facts mode: a body compiled against the words count.f and facts.f define ----

\ The label, then a case's caught code, on a line of its own.
: CODE. ( n str -- ) {: rc:n s:str :}  s type  rc FMT:.INT cr ;

: FACTS-AFTER ( -- n )
   [: s" : FOB-AFTER ( -- ) FILE-OBJECTS-COUNT:BUMP FILE-OBJECTS-COUNT:HI FILE-OBJECTS-COUNT:TALLY @ drop FILE-OBJECTS-LATE:ONE drop ;" evaluate-closed ;]
   catch dup s" after: " CODE. ;

\ Never run: creating through a does> definer in a build ends the process.
: FACTS-WRAP ( -- )
   [: s" : FOB-WRAP ( n -- ) FILE-OBJECTS-FACTS:BOX ;" evaluate-closed ;]
   catch s" wrap: " CODE. ;

: FACTS-MISUSE ( -- )
   [: s\" : FOB-MISUSE ( -- ) s\" x\" FILE-OBJECTS-FACTS:TAKE ;" evaluate-closed ;]
   catch s" misuse: " CODE. ;

: FACTS-DEAD ( -- )
   [: s" : FOB-DEAD ( -- ) FILE-OBJECTS-FACTS:FAIL 2 drop ;" evaluate-closed ;]
   catch s" dead: " CODE. ;

\ An import of ptr-cell! keeps its cell-width rule, called bare or qualified; its effect alone, ( a ^a -- ), admits a ^u8.
: FACTS-IMPORT ( -- )
   [: s" package FILE-OBJECTS-IMPORT public EXPORT BOOT:ptr-cell! ;package : FOB-CELL ( n ^n -- ) FILE-OBJECTS-IMPORT:ptr-cell! ;" evaluate-closed ;]
   catch s" import: " CODE.
   [: s" package FILE-OBJECTS-IMPORT private : PUT ( u8 ^u8 -- ) ptr-cell! ; ;package" evaluate-closed ;]
   catch s" bare: " CODE.
   [: s" : FOB-QUALIFIED ( u8 ^u8 -- ) FILE-OBJECTS-IMPORT:ptr-cell! ;" evaluate-closed ;]
   catch s" qualified: " CODE. ;

\ FOB-AFTER, once it compiles, is the program's entry.
\ The rejections come after the write: a rejected definition fails the build (STOP-BODY).
: FACTS-BODY ( -- )
   COUNT-FILE
   s" test/fixtures/file-objects/facts.f" included
   FACTS-AFTER {: after:n :}
   FACTS-WRAP
   after 0= if
      s" FOB-AFTER" ENTRY!
      s" FOB-AFTER" ENTRY >RUN execute
      s" after ran" type cr
   then
   PROG$ LINKER:WRITE
   FACTS-MISUSE FACTS-DEAD FACTS-IMPORT ;

: FACTS ( -- )
   s" app" RTARGET:HOST-TARGET [: FACTS-BODY ;] LINKER:WITH
   s" facts: compiled " type  LINKER:COMPILED FMT:.INT cr ;

\ The kernel object's bytes in the file at the path, to LINKER:KERNEL.
: KERNEL-READ ( str -- )
   {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: path v FS:READ-FILE+ 0= if s" build: no kernel object file" EXIT-STATUS:FAILURE die then
      v VEC:BYTES LINKER:KERNEL ;]
   [: v VEC:DELETE ;] finally ;

public

: RUN ( -- )
   SCRIPT-ARGC 0 = if s" build: the first argument is a file of the kernel object's bytes" EXIT-STATUS:USAGE die then
   0 SCRIPT-ARGV$ KERNEL-READ
   STOP? if STOPS exit then
   FACTS? if FACTS exit then
   s" app" RTARGET:HOST-TARGET [: BODY ;] LINKER:WITH
   s" test/fixtures/file-objects/host.f" included
   s" compiled " type LINKER:COMPILED . ;

;package

FILE-OBJECTS-BUILD:RUN
