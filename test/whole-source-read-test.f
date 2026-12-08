\ whole-source-read-test.f - a whole-source read (src/lib/source.f
\ READ-WHOLE-SAMPLED, which READ-WHOLE-FILE and every reader that takes a size
\ itself call) rejects a file that yields more bytes than a short size sample,
\ as when the file grew after its size was taken, and reads the file to its end
\ short of a long one, as when it shrank. The language server counts a file it
\ cannot read as empty (test/whole-source-read-child.f, run in a child).

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/source.f
require src/lib/test/subject.f
require src/lib/time.f

package WHOLE-SOURCE-READ-TEST
private

100000 constant TEXT-LEN

create ROOT PATH-CAP allot      variable ROOT-U
create SUBJECT PATH-CAP allot   variable SUBJECT-U
create MISSING PATH-CAP allot   variable MISSING-U
create TEXT TEXT-LEN allot
DYNAMIC-BUFFER READ-BUF u8

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: SUBJECT$ ( -- str ) SUBJECT SUBJECT-U @ >str ;
: MISSING$ ( -- str ) MISSING MISSING-U @ >str ;

: READ-ROOM ( n -- ^u8 )
   READ-BUF-RESERVE 0 READ-BUF ;


\ The subject is TEXT, lines of 63 letters; missing.f beside it is never
\ written.
: SETUP ( -- )
   FS:CLEANUP-RESET
   s" habu-whole-source-read" FS:MKTEMP-DIR {: s:str :}
   s STR:DATA ROOT s STR:LEN BYTE-COPY  s STR:LEN ROOT-U !
   ROOT$ FS:CLEANUP-TREE+
   ROOT$ s" subject.f" SUBJECT FS:JOIN-PATH SUBJECT-U !
   ROOT$ s" missing.f" MISSING FS:JOIN-PATH MISSING-U !
   TEXT-LEN 0 ?do
      i 64 mod 63 = if $0a else i 26 mod [char] a + then >U8 TEXT i + c!
   loop
   SUBJECT$ TEXT TEXT-LEN >str FS:WRITE-ALL ;


\ The bytes are taken after the read, which may move the buffer.
: SAMPLE-CASE ( n str -- )
   {: first:n label:str :}
   SUBJECT$ first [: READ-ROOM ;] SOURCE:READ-WHOLE-SAMPLED {: u:n :}
   label T-LABEL
   0 READ-BUF u >str TEXT TEXT-LEN >str STR:= TTRUE ;

: SHORT-READ ( -- )
   SUBJECT$ 1 [: READ-ROOM ;] SOURCE:READ-WHOLE-SAMPLED drop ;


: CHILD$ ( -- str )
   SB-RESET s\" require test/whole-source-read-child.f\ns\" " SB-APPEND
   SUBJECT$ SB-APPEND s\" \" s\" " SB-APPEND MISSING$ SB-APPEND
   s\" \" WHOLE-SOURCE-READ-CHILD:MAIN" SB-APPEND SB$ ;

\ The server publishes a packet about a file that does not exist, its first
\ read of it: the file is named on standard error and its text counts as empty.
: LSP-MISSING-CASE ( -- )
   CHILD$ TIME:FOREVER SUBJECT:RUN
   PROCESS:ENDING>RC RC>N
   {: out:str err:str rc:n :}
   s" the language server counts a file it cannot read as empty" T-LABEL
   rc 0 T=
   err s" missing.f: not read: throw " STR:CONTAINS? TTRUE
   s" ... and still publishes the packet, ranged at the start" T-LABEL
   out S\" \"range\":{\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":0,\"character\":0}}" STR:CONTAINS? TTRUE ;

public

: WHOLE-SOURCE-READ-TEST-MAIN ( -- )
   T-RESET
   SETUP
   s" a whole-source read rejects a file longer than a short size sample" T-LABEL
   [: SHORT-READ ;] E-FS-CHANGED TTHROWSQ
   TEXT-LEN 2 * s" ... and reads to the file's end short of a long one" SAMPLE-CASE
   LSP-MISSING-CASE
   READ-BUF-RELEASE
   FS:CLEANUP-RUN
   T-REPORT
   s" whole-source-read-test: ok" type cr ;

;package

WHOLE-SOURCE-READ-TEST:WHOLE-SOURCE-READ-TEST-MAIN
