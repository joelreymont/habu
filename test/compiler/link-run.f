\ link-run.f - LINKER:WRITE's stripped programs, run, their kernel the
\ tree's kernel object. One build stores each of four entries and writes a
\ program for it: LR-HI prints `Hi` and exits 0; LR-THROW prints nothing and
\ exits 3, its uncaught throw code; LR-XT installs a quotation in a `defer` at
\ run time, which the program's MARK declares nowhere, and prints `Hi`; LR-DEEP
\ overflows the machine stack and exits 102 through
\ the crash path the start-up installs. Each file's text load is under 128 KiB,
\ which the whole kernel alone exceeds: only the kernel code the program reaches is
\ written, and no message it never prints: control never passes from a message's
\ text into what follows it. Each program runs in its own process:
\ the boundary under test is the written file and its start-up.
\ Fixture words are LR- and defined once per process: the host checker keeps a
\ symbol for each name a build defines.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/le.f
require src/lib/process-command.f
require src/core/sha256.f
require src/habu/layout.f
require src/habu/xref.f
require src/compiler/target/model.f
require src/habu/linker.f
require src/habu/link-data.f
require test/kernel-bytes.f
require src/lib/process.f
require src/lib/time.f

package LINK-RUN

CAST: ENTRY-XT ( n -- [ -- ] )

TYPED-VARIABLE KERNEL str       \ the kernel object BODY adopts, made before its build opens

create ROOT-BUF PATH-CAP allot variable ROOT-U
create PROG-BUF PATH-CAP allot

: ROOT$ ( -- str ) ROOT-BUF ROOT-U @ >str ;

: PROG$ ( str -- str )
   {: name:str :}
   ROOT$ name PROG-BUF FS:JOIN-PATH {: u:n :}
   PROG-BUF u >str ;


: FIXTURE ( -- )
   s" test/fixtures/defer-unset.f" included
   s" : LR-HI ( -- ) 72 emit 105 emit cr ;" evaluate-closed
   s" : LR-THROW ( -- ) 3 throw ;" evaluate-closed
   s" defer LR-V ( -- )" evaluate-closed
   s" : LR-XT ( -- ) [: ;] is LR-V  LR-HI ;" evaluate-closed
   s" : LR-REC ( n -- n ) 1 + recurse 1 + ;" evaluate-closed
   s" : LR-DEEP ( -- ) 0 LR-REC drop ;" evaluate-closed ;


: STORE-ENTRY ( str -- )
   XREF-FIND MATCH nullable
      none OF s" link-run: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ENTRY-XT
   APP-ENTRY:XT-CELL! ;


: WRITE-PROG ( str str -- )
   {: word:str file:str :}
   word STORE-ENTRY
   file PROG$ LINKER:WRITE ;


: BODY ( -- )
   KERNEL @ LINKER:KERNEL
   FIXTURE
   s" LR-HI" s" hi" WRITE-PROG
   s" LR-THROW" s" throw" WRITE-PROG
   s" LR-XT" s" xt" WRITE-PROG
   s" LR-DEEP" s" deep" WRITE-PROG ;


: RUN-PROG ( CMD:command str str n -- CMD:command )
   {: file:str out:str want:n :}
   file PROG$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:OUT$ out STR:=  rc want =  and 0= if
      s" link-run: " type file type s"  exited " type rc .
      s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr
   then
   file T-LABEL  CMD:OUT$ out T$=
   file T-LABEL  rc want T= ;

: RUN-HI ( CMD:command -- CMD:command ) s" hi" s\" Hi\n" 0 RUN-PROG ;
: RUN-THROW ( CMD:command -- CMD:command ) s" throw" s" " 3 RUN-PROG ;
: RUN-XT ( CMD:command -- CMD:command ) s" xt" s\" Hi\n" 0 RUN-PROG ;
: RUN-DEEP ( CMD:command -- CMD:command ) s" deep" s" " 102 RUN-PROG
   s" deep" T-LABEL
   CMD:ERR$ S\" error[E-STACK-BOUNDS]: the machine stack ran past its bounds\n"
   STR:STARTS-WITH? TTRUE ;


8 BUFFER: TEXT-LOAD

\ The text load's size, the header field at IMAGE-TEXT-SIZE-OFF. An ELF file
\ is larger: past the text come the read-write load and the carrier.
: SMALLER ( str -- )
   {: file:str :}
   file PROG$ IMAGE-TEXT-SIZE-OFF TEXT-LOAD 8 FS:READ-AT
   TEXT-LOAD LE:U64@ {: size:n :}
   size $20000 < 0= if
      s" link-run: " type file type s"  has a text load of bytes: " type size .
   then
   s" the text load is under 128 KiB: only the kernel code the program reaches is written"
      T-LABEL
   size $20000 < TTRUE ;

$20000 BUFFER: HI-BYTES

\ hi's first 128 KiB.
: HI$ ( -- str )
   s" hi" PROG$ {: file:str :}
   file FS:FILE-SIZE $20000 min {: size:n :}
   file 0 HI-BYTES size FS:READ-AT
   HI-BYTES size >str ;

\ A text hi never prints: the profiler's report.
: NO-PROFILER ( -- )
   s" hi keeps no profiler code" T-LABEL
   HI$ s" profiler not armed" STR:CONTAINS? TFALSE ;

\ hi passes C no callback: no callback thunk's records.
: NO-CALLBACK ( -- )
   s" hi keeps no callback code" T-LABEL
   HI$ s" E-CALLBACK" STR:CONTAINS? TFALSE ;


HB-TARGET-LINUX? [if]
\ ---- the GNU build id -------------------------------------------------------------
\ Read at the ELF64 format's own offsets, not through elf.f's reader.
DYNAMIC-BUFFER ELF-LR u8
variable ELF-LR-U
SHA256-CTX-BYTES BUFFER: SHA-LR
32 BUFFER: SUM-LR
20 BUFFER: ID-LR

: READ-ELF ( str -- )
   PROG$ {: path:str :}
   path FS:FILE-SIZE ELF-LR-U !
   ELF-LR-U @ ELF-LR-RESERVE
   path 0 0 ELF-LR ELF-LR-U @ FS:READ-AT ;

\ The file offset the first PT_NOTE gives, 0 for none.
: NOTE-AT ( -- n )
   32 ELF-LR LE:U64@ {: headers:n :}
   56 ELF-LR LE:U16@ 0 ?do
      headers i 56 * + {: h:n :}
      h ELF-LR LE:U32@ 4 = if h 8 + ELF-LR LE:U64@ unloop exit then
   loop 0 ;

: SHDR-LR ( n -- n ) 64 * 40 ELF-LR LE:U64@ + ;

\ Section i's name, from the table e_shstrndx gives.
: SECTION$ ( n -- str )
   62 ELF-LR LE:U16@ SHDR-LR 24 + ELF-LR LE:U64@
   swap SHDR-LR ELF-LR LE:U32@ + {: at:n :}
   at ELF-LR  ELF-LR-U @ at - >str  0 STR:CUT drop drop ;

\ The file offset and the size of the section so named, zeros for none.
: SECTION ( str -- n n )
   {: name:str :}
   60 ELF-LR LE:U16@ 0 ?do
      i SECTION$ name STR:= if
         i SHDR-LR {: h:n :}
         h 24 + ELF-LR LE:U64@  h 32 + ELF-LR LE:U64@ unloop exit
      then
   loop 0 0 ;

\ Zeroes the file's id in ELF-LR once ID-LR holds it, then sums the file.
: SUM-ELF ( n -- )
   {: at:n :}
   at ELF-LR ID-LR 20 BYTE-COPY
   20 0 ?do 0 at i + ELF-LR c! loop
   SHA-LR 0 ELF-LR ELF-LR-U @ >str SUM-LR SHA256-IN ;

: BUILD-ID ( -- )
   s" hi" READ-ELF  NOTE-AT {: at:n :}
   s" a note of owner GNU and type 3 holds 20 bytes" T-LABEL
   at ELF-LR 16 >str  s\" \x04\z\z\z\x14\z\z\z\x03\z\z\zGNU\z" T$=
   s" the section .note.gnu.build-id is that note" T-LABEL
   s" .note.gnu.build-id" SECTION 36 T= at T=
   at 16 + SUM-ELF
   s" the id opens the SHA-256 of the file with the id zero" T-LABEL
   ID-LR 20 >str  SUM-LR 20 >str  T$=
   ELF-LR-RELEASE ;

[then]
HB-TARGET-LINUX? 0= [if]
: BUILD-ID ( -- ) ;
[then]


public

: RUN ( -- )
   T-RESET
   s" write outside a build is E-COMP-STATE" T-LABEL
   [: s" x" LINKER:WRITE ;] E-COMP-STATE TTHROWSQ
   s" habu-link-run" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT-BUF d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   KERNEL-BYTES:PROGRAM$ KERNEL !
   s" app" RTARGET:HOST-TARGET [: BODY ;] LINKER:WITH
   [: RUN-HI ;] CMD:WITH-COMMAND
   [: RUN-THROW ;] CMD:WITH-COMMAND
   [: RUN-XT ;] CMD:WITH-COMMAND
   [: RUN-DEEP ;] CMD:WITH-COMMAND
   s" hi" SMALLER  s" throw" SMALLER  s" xt" SMALLER  s" deep" SMALLER
   NO-PROFILER  NO-CALLBACK
   BUILD-ID
   ROOT$ FS:REMOVE-TREE
   T-REPORT ;

;package

LINK-RUN:RUN
