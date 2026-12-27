\ zip-test.f - public lifecycle, edit sessions against a model and
\ independent archive-preservation checks.
require src/lib/string.f
require src/lib/zip.f
require src/lib/zip-test-fixture.f
require src/lib/zip-framing-fixture.f
require src/lib/zip-count-fixture.f
require src/lib/zip-boundary-fixture.f
require src/lib/zip-name-fixture.f
require src/lib/zip-kind-fixture.f
require src/lib/zip-split-fixture.f
require src/lib/zip-stamp-fixture.f
require src/lib/test/assert.f
require src/lib/zip-types.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-identity.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/property.f
require src/lib/zlib.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/reason.f

package ZIP-TEST
using ZIP
using MEM

$10000 constant RAW-CAP
77 constant CALLER-CODE
create RAW RAW-CAP allot
create BASE PATH-CAP allot
variable BASE-LEN
create PATH-BUF PATH-CAP allot
create STREAM-BUF $200 allot
create TASK-PATH-A PATH-CAP allot
create TASK-PATH-B PATH-CAP allot
variable TASK-PATH-A-LEN
variable TASK-PATH-B-LEN
TASK:MIN-STACK TASK:TASK ZIP-READER-A
TASK:MIN-STACK TASK:TASK ZIP-READER-B
TASK:SEMAPHORE ZIP-START
1000 constant ZIP-TASK-ROUNDS

: BASE$ ( -- str ) BASE BASE-LEN @ >str ;
: PATH$ ( str -- str )
   BASE$ swap PATH-BUF FS:JOIN-PATH PATH-BUF swap >str ;
: INPUT$ ( -- str ) s" input.zip" PATH$ ;
: OTHER$ ( -- str ) s" other.zip" PATH$ ;
: MOVED$ ( -- str ) s" moved" PATH$ ;
: OLD-DIR$ ( -- str ) s" gone" PATH$ ;
: FAIL-PATH$ ( -- str ) s" gone/edit.zip" PATH$ ;

: SETUP ( -- )
   s" habu-zip" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA BASE dir STR:LEN BYTE-COPY dir STR:LEN BASE-LEN !
   BASE$ FS:CLEANUP-TREE+ INPUT$ ORIGINAL$ FS:WRITE-ALL
   OTHER$ ORIGINAL$ FS:WRITE-ALL ;

: MEMBER= ( ZIP:archive n str -- ) {: archive:ZIP:archive idx:n want:str :}
   archive idx ENTRY {: member:ZIP:entry :}
   archive member ZIP:READ want T$= ;

: NEGATIVE-INDEX ( ZIP:archive -- ZIP:archive ) dup -1 ENTRY drop ;
: LARGE-INDEX ( ZIP:archive -- ZIP:archive ) dup 5 ENTRY drop ;
: STALE-COUNT ( ZIP:archive -- ZIP:archive ) dup ZIP:COUNT drop ;
: CLOSE-AGAIN ( ZIP:archive -- ZIP:archive ) dup ZIP:CLOSE ;
: WRONG-READ ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup ZIP:READ drop ;
: WRONG-NAME ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup NAME$ drop ;
: TRY-REPLACE ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup s" replacement" REPLACE ;
: READONLY-FILL ( n SPAN:span<u8> -- ) 2drop ;
: TRY-REPLACE-WITH ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup 11 0 [: READONLY-FILL ;] ZIP:REPLACE-WITH ;
: TRY-COMMIT ( ZIP:archive -- ZIP:archive ) dup COMMIT ;

: REJECT-INDICES ( -- )
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive [: NEGATIVE-INDEX ;] catch E-ENTRY T= drop
   archive [: LARGE-INDEX ;] catch E-ENTRY T= drop
   archive ZIP:CLOSE ;

: REJECT-HANDLES ( -- )
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 ENTRY {: member:ZIP:entry :}
   OTHER$ ZIP:OPEN {: other:ZIP:archive :}
   other member [: WRONG-READ ;] catch E-ENTRY T= 2drop
   other member [: WRONG-NAME ;] catch E-ENTRY T= 2drop
   archive member [: TRY-REPLACE ;] catch E-READONLY T= 2drop
   archive ZIP:CLOSE
   archive [: STALE-COUNT ;] catch E-HANDLE T= drop
   archive [: CLOSE-AGAIN ;] catch E-HANDLE T= drop
   archive member [: WRONG-READ ;] catch E-HANDLE T= 2drop
   other member [: WRONG-READ ;] catch E-ENTRY T= 2drop
   other ZIP:CLOSE ;

: MALFORMED ( -- ) s" invalid.zip" PATH$ ZIP:OPEN drop ;
: ABSENT ( -- ) s" absent.zip" PATH$ ZIP:OPEN drop ;
: DIR-OPEN ( -- ) BASE$ ZIP:OPEN drop ;
: EMPTY-PATH ( -- ) s" " ZIP:OPEN drop ;
: NUL-PATH ( -- ) S\" a\x00b" ZIP:OPEN drop ;
: BAD-PATHS ( -- )
   s" invalid.zip" PATH$ s" temporarily unavailable" FS:WRITE-ALL
   [: MALFORMED ;] E-OPEN TTHROWSQ
   [: ABSENT ;] E-FS-OPEN TTHROWSQ
   E-FS-OPEN REASON:TEXT$ s" cannot open " STR:STARTS-WITH? TTRUE
   [: DIR-OPEN ;] E-FS-IO TTHROWSQ
   [: EMPTY-PATH ;] E-PATH TTHROWSQ
   [: NUL-PATH ;] E-FFI-NUL TTHROWSQ ;

: CORRUPT-FIXTURE ( -- )
   ORIGINAL$ {: src:str :}
   src STR:DATA RAW src STR:LEN BYTE-COPY $58 RAW STORED-DATA-OFF + c!
   s" corrupt.zip" PATH$ RAW src STR:LEN >str FS:WRITE-ALL ;

: READ-CORRUPT ( ZIP:archive -- ZIP:archive )
   dup 0 ENTRY over swap ZIP:READ drop ;

: CRC-FAILURE ( -- )
   CORRUPT-FIXTURE s" corrupt.zip" PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive [: READ-CORRUPT ;] catch E-READ T= drop
   archive ZIP:CLOSE ;

: READ-REPLACED ( -- )
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 s" replacement" MEMBER=
   archive 3 s" first" MEMBER=
   archive 4 s" " MEMBER=
   archive ZIP:CLOSE ;

: RAW-HAS ( str -- ) {: expected:str :}
   INPUT$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str expected STR:CONTAINS? TTRUE ;

: PRESERVED ( -- )
   KEEP-LOCAL$ RAW-HAS
   KEEP-CENTRAL-HEAD$ RAW-HAS
   KEEP-CENTRAL-TAIL$ RAW-HAS
   s" archive comment" RAW-HAS ;

\ A removed member's bytes leave the file.
: REMOVED-LEAVES-FILE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:EDIT {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:REMOVE archive COMMIT
   INPUT$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str s" stored value" STR:CONTAINS? TFALSE ;

: MOVE-DIRECTORY ( -- )
   OLD-DIR$ PATH-CAP MEM-ALLOC-BYTES {: old:str buf:^ cap:n :}
   old STR:DATA buf old STR:LEN BYTE-COPY
   buf old STR:LEN >str MOVED$ FS:RENAME-FILE
   buf cap BYTES-ALLOC-LEN RELEASE-BYTES ;

: COMMIT-FAILURE ( -- )
   OLD-DIR$ FS:MAKE-DIR FAIL-PATH$ ORIGINAL$ FS:WRITE-ALL
   FAIL-PATH$ EDIT {: archive:ZIP:archive :}
   archive 0 ENTRY {: member:ZIP:entry :}
   archive member s" changed" REPLACE MOVE-DIRECTORY
   archive [: TRY-COMMIT ;] catch E-COMMIT T= drop
   archive ZIP:COUNT 5 T=
   archive member ZIP:READ s" changed" T$=
   archive ZIP:CLOSE ;

: SAVE-INPUT ( -- )
   INPUT$ {: path:str :}
   path STR:DATA RAW path STR:LEN BYTE-COPY RAW path STR:LEN >str s" saved.zip" PATH$ FS:RENAME-FILE
   INPUT$ FS:MAKE-DIR ;

: RESTORE-INPUT ( -- )
   INPUT$ FS:REMOVE-DIR s" saved.zip" PATH$ {: path:str :}
   path STR:DATA RAW path STR:LEN BYTE-COPY RAW path STR:LEN >str INPUT$ FS:RENAME-FILE ;

: NO-TEMP ( str -- )
   FS:BASENAME s" .tmp-" STR:STARTS-WITH? TFALSE ;

: INSTALL-FAILURE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL INPUT$ EDIT {: archive:ZIP:archive :}
   archive 0 ENTRY archive swap s" pending" REPLACE SAVE-INPUT
   archive [: TRY-COMMIT ;] catch E-COMMIT T= drop
   archive 0 s" pending" MEMBER= archive 3 s" first" MEMBER=
   BASE$ [: NO-TEMP ;] FS:WALK-FILES
   RESTORE-INPUT archive COMMIT
   INPUT$ ZIP:OPEN {: result:ZIP:archive :}
   result 0 s" pending" MEMBER= result ZIP:CLOSE ;

: READONLY-COMMIT ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL INPUT$ ZIP:OPEN COMMIT
   INPUT$ RAW RAW-CAP FS:READ-ALL RAW swap >str ORIGINAL$ T$=
   INPUT$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive 0 ENTRY {: member:ZIP:entry :}
   archive member [: TRY-REPLACE ;] catch E-READONLY T= 2drop
   archive member [: TRY-REPLACE-WITH ;] catch E-READONLY T= 2drop
   archive 0 s" stored value" MEMBER=
   archive COMMIT
   INPUT$ RAW RAW-CAP FS:READ-ALL RAW swap >str ORIGINAL$ T$= ;

\ COMMIT-AS's named file.
: OUT$ ( -- str ) s" out.zip" PATH$ ;
: FILE$ ( str -- str ) RAW RAW-CAP FS:READ-ALL RAW swap >str ;
: AS-EDIT ( str -- ZIP:archive )
   EDIT dup dup 0 ENTRY s" changed" REPLACE ;

\ The named file, written in place, ends holding what COMMIT writes though it
\ held more before; the archive's own file keeps its bytes.
: COMMIT-AS-EDITED ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL OTHER$ ORIGINAL$ FS:WRITE-ALL
   OUT$ ORIGINAL$ FS:WRITE-ALL OUT$ ORIGINAL$ FS:APPEND-FILE
   OUT$ FS:PATH-IDENTITY {: device:n inode:n :}
   INPUT$ AS-EDIT OUT$ COMMIT-AS
   OUT$ FS:PATH-IDENTITY inode T= device T=
   INPUT$ FILE$ ORIGINAL$ T$=
   OTHER$ AS-EDIT COMMIT
   OUT$ ZIP:OPEN {: result:ZIP:archive :}
   OTHER$ FILE$ result SOURCE$ T$=
   result 0 s" changed" MEMBER= result ZIP:CLOSE ;

\ An edit with no changes writes a copy of the archive.
: COMMIT-AS-COPY ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL OUT$ s" " FS:WRITE-ALL
   INPUT$ EDIT OUT$ COMMIT-AS
   OUT$ FILE$ ORIGINAL$ T$= ;

: MISSING$ ( -- str ) s" missing.zip" PATH$ ;
: COMMIT-MISSING ( ZIP:archive -- ZIP:archive ) dup MISSING$ COMMIT-AS ;
: COMMIT-OUT ( ZIP:archive -- ZIP:archive ) dup OUT$ COMMIT-AS ;

\ A missing file is E-COMMIT, the handle open to a COMMIT-AS that retires it;
\ an OPEN handle is E-READONLY.
: COMMIT-AS-FAILURE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL OUT$ s" " FS:WRITE-ALL
   INPUT$ AS-EDIT {: archive:ZIP:archive :}
   archive [: COMMIT-MISSING ;] catch E-COMMIT T= drop
   archive 0 s" changed" MEMBER=
   archive OUT$ COMMIT-AS
   archive [: STALE-COUNT ;] catch E-HANDLE T= drop
   INPUT$ ZIP:OPEN {: plain:ZIP:archive :}
   plain [: COMMIT-OUT ;] catch E-READONLY T= drop
   plain ZIP:CLOSE ;

: STALE-SOURCE ( ZIP:archive -- ZIP:archive ) dup SOURCE$ drop ;

: ORIGINAL-SOURCE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL INPUT$ EDIT {: archive:ZIP:archive :}
   archive SOURCE$ {: data:str :}
   data ORIGINAL$ T$=
   archive 0 ENTRY archive swap s" pending" REPLACE
   archive SOURCE$ ORIGINAL$ T$= data ORIGINAL$ T$=
   archive ZIP:CLOSE
   archive [: STALE-SOURCE ;] catch E-HANDLE T= drop ;

: MANY-HANDLES ( -- )
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 ENTRY {: first:ZIP:entry :}
   archive first NAME$ {: name:str :}
   768 0 ?do archive 1 ENTRY archive swap NAME$ drop loop
   name s" stored.txt" T$=
   archive first ZIP:READ s" stored value" T$=
   archive ZIP:CLOSE
   archive first [: WRONG-READ ;] catch E-HANDLE T= 2drop ;

: REPLACE-FIRST ( -- )
   INPUT$ EDIT {: archive:ZIP:archive :}
   archive 1 ENTRY archive swap NAME$ s" é.txt" T$=
   archive 0 ENTRY archive swap s" replacement text" REPLACE archive COMMIT ;

\ NAMES$ offset of the matching member's central Unicode Path name.
366 constant NAMES-PATH-OFF

: NAME= ( ZIP:archive n str -- ) {: archive:ZIP:archive idx:n want:str :}
   archive idx ENTRY archive swap NAME$ want T$= ;

: NAMES-OPEN ( -- ) INPUT$ ZIP:OPEN drop ;

: PAGE-NAME= ( ZIP:archive n ZIP:code-page str -- )
   {: archive:ZIP:archive idx:n page:ZIP:code-page want:str :}
   archive idx ENTRY archive swap page NAME-IN$ want T$= ;

\ An undeclared name is read in the code page the caller names; a flagged
\ one is UTF-8 whatever it names.
: CODE-PAGES ( -- )
   INPUT$ CODE-PAGE$ FS:WRITE-ALL INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 ZIP-CODE--PAGE:CP775 s" Juodupės.txt" PAGE-NAME=
   archive 0 ZIP-CODE--PAGE:CP437 s" Juodup╙s.txt" PAGE-NAME=
   archive 0 s" Juodup╙s.txt" NAME=
   archive 1 ZIP-CODE--PAGE:CP775 s" Juodupės.txt" PAGE-NAME=
   archive 1 ZIP-CODE--PAGE:CP437 s" Juodupės.txt" PAGE-NAME=
   archive ZIP:CLOSE
   INPUT$ CP852$ FS:WRITE-ALL INPUT$ ZIP:OPEN {: dos:ZIP:archive :}
   dos 0 ZIP-CODE--PAGE:CP852 s" műszaki leírás zażółć příloha.txt" PAGE-NAME=
   dos 0 s" m√szaki leírás za╛óêå p²íloha.txt" NAME=
   dos ZIP:CLOSE ;

\ The field's CRC-32 covers the raw name, so it still matches.
: BAD-PATH-NAME ( -- )
   NAMES$ {: src:str :}
   src STR:DATA RAW src STR:LEN BYTE-COPY $FF RAW NAMES-PATH-OFF + c!
   INPUT$ RAW src STR:LEN >str FS:WRITE-ALL
   [: NAMES-OPEN ;] E-OPEN TTHROWSQ ;

: NAME-DECODING ( -- )
   INPUT$ NAMES$ FS:WRITE-ALL INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 s" naïve.txt" NAME=
   archive 1 s" été.txt" NAME=
   archive 2 s" über.txt" NAME=
   archive 3 s" ä" NAME=
   archive 4 s" été.txt" NAME=
   archive ZIP:CLOSE
   INPUT$ SEPARATORS$ FS:WRITE-ALL INPUT$ ZIP:OPEN {: made:ZIP:archive :}
   made 0 s" dir/a.txt" NAME=
   made 1 S\" x\\y.txt" NAME=
   made ZIP:CLOSE BAD-PATH-NAME CODE-PAGES ;

: KIND-OPEN ( ZIP:archive -- ZIP:archive )
   dup dup 0 ENTRY ZIP:OPEN-ENTRY drop ;

: KIND-CASE ( str n -- ) {: src:str want:n :}
   INPUT$ src FS:WRITE-ALL INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive [: KIND-OPEN ;] catch want T= drop
   archive ZIP:CLOSE ;

: MEMBER-KINDS ( -- )
   s" an encrypted member is E-LOCKED" T-LABEL LOCKED$ E-LOCKED KIND-CASE
   s" a bzip2 member is E-METHOD" T-LABEL BZIP2$ E-METHOD KIND-CASE
   T-LABEL-CLEAR ;

: FRAMING-CASE ( str str -- )
   {: before:str after:str :}
   INPUT$ before FS:WRITE-ALL REPLACE-FIRST
   INPUT$ RAW RAW-CAP FS:READ-ALL {: len:n :}
   RAW len >str after T$=
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 s" replacement text" MEMBER= archive 1 s" keep" MEMBER=
   archive ZIP:CLOSE ;

: RAW-FRAMING ( -- )
   FRAMED-BEFORE$ FRAMED-AFTER$ FRAMING-CASE
   WIDE-BEFORE$ WIDE-AFTER$ FRAMING-CASE
   FAKE-END-BEFORE$ FAKE-END-AFTER$ FRAMING-CASE
   PREFIX-BEFORE$ PREFIX-AFTER$ FRAMING-CASE ;

$10000 constant WIDE-COUNT

: COUNT-OFFSET! ( n ^u8 -- ) {: value:n data:^ :}
   4 0 ?do value i 8 * rshift >U8 data i + c! loop ;

: COUNT-FIXTURE ( ^u8 -- n ) {: data:^ :}
   COUNT-LOCAL$ {: local:str :}
   COUNT-CENTRAL$ {: central:str :}
   WIDE-COUNT 0 ?do local STR:DATA data i local STR:LEN * + local STR:LEN BYTE-COPY loop
   data WIDE-COUNT local STR:LEN * + {: directory:^ :}
   WIDE-COUNT 0 ?do
      directory i central STR:LEN * + {: dest:^ :}
      central STR:DATA dest central STR:LEN BYTE-COPY i local STR:LEN * dest $2A + COUNT-OFFSET!
   loop
   WIDE-COUNT local STR:LEN central STR:LEN + * {: end-off:n :}
   COUNT-END-BEFORE$ {: tail:str :}
   tail STR:DATA data end-off + tail STR:LEN BYTE-COPY end-off tail STR:LEN + ;

: COUNT-CONTENT ( -- )
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT WIDE-COUNT T=
   archive 0 s" replacement text" MEMBER=
   archive WIDE-COUNT 1- s" " MEMBER= archive ZIP:CLOSE ;

: ZIP64-COUNT ( -- )
   COUNT-LOCAL$ STR:LEN COUNT-CENTRAL$ STR:LEN + WIDE-COUNT * $100 +
   MEM-ALLOC-BYTES {: data:^ cap:n :}
   INPUT$ data data COUNT-FIXTURE >str FS:WRITE-ALL
   INPUT$ EDIT {: archive:ZIP:archive :}
   archive ZIP:COUNT WIDE-COUNT T=
   archive 0 ENTRY archive swap s" replacement text" REPLACE archive COMMIT
   INPUT$ data cap FS:READ-ALL {: len:n :}
   COUNT-END-AFTER$ {: expected:str :}
   data len expected STR:LEN - + expected STR:LEN >str expected T$=
   data cap BYTES-ALLOC-LEN RELEASE-BYTES COUNT-CONTENT
   INPUT$ ZIP:OPEN-FILE {: file:ZIP:archive :}
   file ZIP:COUNT WIDE-COUNT T=
   file WIDE-COUNT 1- s" " MEMBER=
   file ZIP:CLOSE
   INPUT$ ZIP:EDIT {: edit:ZIP:archive :}
   edit edit WIDE-COUNT 1- ENTRY ZIP:REMOVE edit ZIP:COMMIT
   INPUT$ ZIP:OPEN-FILE {: kept:ZIP:archive :}
   kept ZIP:COUNT WIDE-COUNT 1- T=
   kept 0 s" replacement text" MEMBER=
   kept WIDE-COUNT 2 - s" " MEMBER=
   kept ZIP:CLOSE ;

: TYPE-REJECTIONS ( -- )
   s" WRONG-HANDLE ( ZIP:entry -- n ) ZIP:COUNT" CHECK! 0 T=
   s" WRONG-ENTRY ( ZIP:archive ZIP:archive -- str ) ZIP:READ" CHECK! 0 T=
   s" WRONG-INPUT ( ZIP:archive SPAN:span<u8> -- n ) ZIP:READ-IN" CHECK! 0 T=
   s" WRONG-SOURCE ( ZIP:entry -- ZIP:input ) ZIP:OPEN-SOURCE" CHECK! 0 T=
   s" FORGED-HANDLE ( n -- ZIP:archive )" CHECK! 0 T= ;

: FILE-MEMBERS ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive ZIP:COUNT 5 T=
   archive 0 s" stored value" MEMBER=
   archive 1 ENTRY archive swap ZIP:READ STR:LEN 340 T=
   archive 2 s" " MEMBER=
   archive ZIP:CLOSE ;

: FILE-STREAM-ONE ( ZIP:archive n str -- )
   {: archive:ZIP:archive idx:n want:str :}
   archive archive idx ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   0 begin dup want STR:LEN < while
      dup {: off:n :}
      want STR:LEN off - 7 min {: cap:n :}
      input STREAM-BUF off + cap SPAN:MAKE ZIP:READ-IN
      dup 0= if E-READ throw then +
   repeat drop
   input STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 0 T=
   input STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 0 T=
   input ZIP:CLOSE-ENTRY
   STREAM-BUF want STR:LEN >str want T$= ;

: FILE-STREAMS ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive 0 s" stored value" FILE-STREAM-ONE
   archive 1 archive archive 1 ENTRY ZIP:READ FILE-STREAM-ONE
   archive 2 s" " FILE-STREAM-ONE
   archive 3 s" first" FILE-STREAM-ONE
   archive 4 s" second" FILE-STREAM-ONE
   archive ZIP:CLOSE ;

: FILE-SOURCE-STREAM ( ZIP:archive -- ) {: archive:ZIP:archive :}
   archive ZIP:OPEN-SOURCE {: input:ZIP:input :}
   ORIGINAL$ {: expected:str :}
   0 begin dup expected STR:LEN < while
      dup {: off:n :}
      input RAW off + expected STR:LEN off - 7 min SPAN:MAKE ZIP:READ-IN
      dup 0= if E-READ throw then +
   repeat drop
   input RAW 1 SPAN:MAKE ZIP:READ-IN 0 T=
   input ZIP:CLOSE-ENTRY
   RAW expected STR:LEN >str expected T$= ;

: FILE-SNAPSHOT ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   INPUT$ s" changed at original path" FS:WRITE-ALL
   archive 0 s" stored value" MEMBER=
   archive FILE-SOURCE-STREAM
   archive ZIP:OPEN-SOURCE {: early:ZIP:input :}
   early RAW 1 SPAN:MAKE ZIP:READ-IN 1 T=
   early ZIP:CLOSE-ENTRY
   archive ZIP:CLOSE ;


\ A span one byte past INT_MAX, the count macOS read rejects, reads the source.
: FILE-SOURCE-WIDE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive ZIP:OPEN-SOURCE {: input:ZIP:input :}
   $80000000 MEM-ALLOC-BYTES {: wide:^ cap:n :}
   input wide cap SPAN:MAKE ZIP:READ-IN ORIGINAL$ STR:LEN T=
   input wide cap SPAN:MAKE ZIP:READ-IN 0 T=
   input ZIP:CLOSE-ENTRY
   wide cap BYTES-ALLOC-LEN RELEASE-BYTES
   archive ZIP:CLOSE ;


: FILL-BYTE ( n SPAN:span<u8> -- ) {: byte:n dst :}
   dst SPAN:LEN 0 ?do byte >U8 dst i SPAN:U8! loop ;

: FAIL-FILL ( n SPAN:span<u8> -- )
   2drop CALLER-CODE throw ;

: TRY-FILL ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup 11 0 [: FAIL-FILL ;] ZIP:REPLACE-WITH ;

: FILE-REPLACE-WITH ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:EDIT-FILE {: archive:ZIP:archive :}
   archive 0 ENTRY {: member:ZIP:entry :}
   archive member [: TRY-FILL ;] catch CALLER-CODE T= 2drop
   archive 0 s" stored value" MEMBER=
   archive member 31 65 [: FILL-BYTE ;] ZIP:REPLACE-WITH
   archive 2 ENTRY archive swap ZIP:READ STR:LEN 0 T=
   archive COMMIT
   INPUT$ ZIP:OPEN-FILE {: result:ZIP:archive :}
   result 0 ENTRY result swap ZIP:READ {: data:str :}
   data STR:LEN 31 T=
   data STR:LEN 0 ?do data STR:DATA i + c@ 65 T= loop
   result ZIP:CLOSE ;

: LARGE-FILE-COPY ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:EDIT-FILE {: first:ZIP:archive :}
   first first 0 ENTRY 888832 65 [: FILL-BYTE ;] ZIP:REPLACE-WITH
   first COMMIT
   INPUT$ ZIP:EDIT-FILE {: second:ZIP:archive :}
   second 1 ENTRY second swap s" changed" REPLACE second COMMIT
   INPUT$ ZIP:OPEN-FILE {: result:ZIP:archive :}
   result result 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   0 begin input STREAM-BUF $200 SPAN:MAKE ZIP:READ-IN dup 0<> while
      +
   repeat drop
   888832 T=
   input ZIP:CLOSE-ENTRY
   result 1 s" changed" MEMBER=
   result ZIP:CLOSE ;

: FILE-INSTALL-FAILURE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:EDIT-FILE {: archive:ZIP:archive :}
   archive 0 ENTRY archive swap s" pending" REPLACE SAVE-INPUT
   archive [: TRY-COMMIT ;] catch E-COMMIT T= drop
   archive 0 s" pending" MEMBER=
   archive ZIP:COUNT 5 T=
   BASE$ [: NO-TEMP ;] FS:WALK-FILES
   RESTORE-INPUT archive COMMIT
   INPUT$ ZIP:OPEN-FILE {: result:ZIP:archive :}
   result 0 s" pending" MEMBER= result ZIP:CLOSE ;

: FILE-CRC-CLOSE ( -- )
   CORRUPT-FIXTURE
   s" corrupt.zip" PATH$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   input [: dup ZIP:CLOSE-ENTRY ;] catch E-READ T= drop
   archive ZIP:CLOSE ;

: DRAIN-BAD ( ZIP:input -- ZIP:input ) {: input:ZIP:input :}
   begin input STREAM-BUF 7 SPAN:MAKE ZIP:READ-IN 0= until
   input ;

: STALE-INPUT ( ZIP:input SPAN:span<u8> -- ZIP:input SPAN:span<u8> )
   2dup ZIP:READ-IN drop ;

: FILE-CRC-READ ( -- )
   CORRUPT-FIXTURE
   s" corrupt.zip" PATH$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   input [: DRAIN-BAD ;] catch E-READ T= drop
   input STREAM-BUF 1 SPAN:MAKE [: STALE-INPUT ;] catch
      >r 2drop r> E-HANDLE T=
   archive ZIP:CLOSE ;

: SIZE-CASE ( u8 -- ) {: declared:u8 :}
   ORIGINAL$ {: data:str :}
   data STR:DATA RAW data STR:LEN BYTE-COPY
   declared RAW $128 + c!
   s" size.zip" PATH$ RAW data STR:LEN >str FS:WRITE-ALL
   s" size.zip" PATH$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   input [: dup ZIP:CLOSE-ENTRY ;] catch E-READ T= drop
   archive ZIP:CLOSE ;

: FILE-SIZE-ERRORS ( -- ) 11 SIZE-CASE 13 SIZE-CASE ;

: FILE-INPUT-RETIRE ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ ZIP:OPEN-FILE {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   archive ZIP:CLOSE
   input RAW 1 SPAN:MAKE [: STALE-INPUT ;] catch
   >r 2drop r> E-HANDLE T= ;

: FILE-REPLACE ( -- )
   INPUT$ ZIP:EDIT-FILE {: archive:ZIP:archive :}
   archive 0 ENTRY archive swap s" replacement" REPLACE
   archive 4 ENTRY archive swap s" " REPLACE
   archive COMMIT
   READ-REPLACED PRESERVED ;

: BOUNDARY-PATH$ ( -- str ) s" boundary.zip" PATH$ ;
: BOUNDARY-BASE ( -- n )
   BOUNDARY-STORE$ {: data:str :}
   data STR:DATA RAW data STR:LEN BYTE-COPY data STR:LEN ;
: BOUNDARY-EFS ( -- n )
   BOUNDARY-EFS$ {: data:str :}
   data STR:DATA RAW data STR:LEN BYTE-COPY data STR:LEN ;
: BOUNDARY-BYTE ( n n -- ) {: off:n value:n :} value >U8 RAW off + c! ;
: BOUNDARY-SAVE ( n -- ) {: len:n :} BOUNDARY-PATH$ RAW len >str FS:WRITE-ALL ;
: BOUNDARY-OPEN ( -- ) BOUNDARY-PATH$ ZIP:OPEN drop ;
: BOUNDARY-GOOD ( -- )
   BOUNDARY-PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT 1 T=
   archive 0 s" 0123456789abcdefghijklmnopqrstuv" MEMBER=
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   input STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 1 T=
   input ZIP:CLOSE-ENTRY archive ZIP:CLOSE ;
: BOUNDARY-BAD-CLOSE ( -- )
   BOUNDARY-PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   input [: dup ZIP:CLOSE-ENTRY ;] catch E-READ T= drop
   archive ZIP:CLOSE ;
: BOUNDARY-READ-CODE ( n -- ) {: want:n :}
   BOUNDARY-PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive [: READ-CORRUPT ;] catch want T= drop
   archive ZIP:CLOSE ;
: BOUNDARY-BAD-READ ( -- ) E-READ BOUNDARY-READ-CODE ;
: BOUNDARY-OPEN-ERRORS ( -- )
   BOUNDARY-BASE 134 3 BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   BOUNDARY-EFS 31 $FF BOUNDARY-BYTE 121 $FF BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   BOUNDARY-EFS 133 $FF BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   BOUNDARY-BASE 150 0 BOUNDARY-BYTE 152 0 BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   BOUNDARY-BASE 150 2 BOUNDARY-BYTE 152 2 BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   BOUNDARY-BASE 8 $FF BOUNDARY-BYTE 9 $FF BOUNDARY-BYTE
      87 $FF BOUNDARY-BYTE 88 $FF BOUNDARY-BYTE BOUNDARY-SAVE
   E-METHOD BOUNDARY-READ-CODE
   BOUNDARY-BASE 6 1 BOUNDARY-BYTE 85 1 BOUNDARY-BYTE BOUNDARY-SAVE
   E-LOCKED BOUNDARY-READ-CODE
   BOUNDARY-BASE 8 99 BOUNDARY-BYTE 87 99 BOUNDARY-BYTE BOUNDARY-SAVE
   E-METHOD BOUNDARY-READ-CODE ;
: BOUNDARY-READ-ERRORS ( -- )
   BOUNDARY-BASE 93 $52 BOUNDARY-BYTE BOUNDARY-SAVE
   BOUNDARY-BAD-READ BOUNDARY-BAD-CLOSE
   BOUNDARY-BASE 97 $1F BOUNDARY-BYTE BOUNDARY-SAVE
   BOUNDARY-BAD-READ BOUNDARY-BAD-CLOSE
   BOUNDARY-BASE 101 $1F BOUNDARY-BYTE BOUNDARY-SAVE
   BOUNDARY-BAD-READ BOUNDARY-BAD-CLOSE
   BOUNDARY-BASE drop
   BOUNDARY-STORE$ {: data:str :}
   data STR:DATA 77 + RAW 76 + data STR:LEN 77 - BYTE-COPY
   157 76 BOUNDARY-BYTE 175 BOUNDARY-SAVE
   BOUNDARY-BAD-READ BOUNDARY-BAD-CLOSE ;
: BOUNDARY-DISAGREEMENT ( -- )
   BOUNDARY-BASE 36 $58 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 129 $58 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 8 8 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 7 8 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 86 8 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 14 $52 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 18 $1F BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 22 $1F BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD
   BOUNDARY-BASE 41 3 BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-GOOD ;
: BOUNDARY-CURSORS ( -- )
   BOUNDARY-BASE BOUNDARY-SAVE
   BOUNDARY-PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: first:ZIP:input :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: second:ZIP:input :}
   first STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 1 T=
   second STREAM-BUF 2 SPAN:MAKE ZIP:READ-IN 2 T=
   first STREAM-BUF 2 SPAN:MAKE ZIP:READ-IN 2 T=
   STREAM-BUF 2 >str s" 12" T$=
   second STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 1 T=
   STREAM-BUF 1 >str s" 2" T$=
   first ZIP:CLOSE-ENTRY second ZIP:CLOSE-ENTRY archive ZIP:CLOSE ;

: BOUNDARY-NUM! ( n n n -- ) {: value:n off:n width:n :}
   width 0 ?do off i + value i 8 * rshift BOUNDARY-BYTE loop ;

\ Replace the central extra with ZIP64 data; the local header stays intact.
: BOUNDARY-ZIP64 ( n bool -- n ) {: size:n wide:bool :}
   BOUNDARY-STORE$ {: data:str :}
   data STR:DATA RAW 132 BYTE-COPY
   data STR:DATA 138 + RAW 136 size + + data STR:LEN 138 - BYTE-COPY
   1 132 2 BOUNDARY-NUM! size 134 2 BOUNDARY-NUM!
   size 4 + 107 2 BOUNDARY-NUM!
   size 0 ?do 136 i + 0 BOUNDARY-BYTE loop
   32 136 8 BOUNDARY-NUM!
   size 24 >= if 32 144 8 BOUNDARY-NUM! then
   wide if $FFFFFFFF 101 4 BOUNDARY-NUM! then
   63 size + 152 size + 4 BOUNDARY-NUM!
   data STR:LEN size 2 - + ;

: BOUNDARY-ZIP64-CASES ( -- )
   8 true BOUNDARY-ZIP64 BOUNDARY-SAVE BOUNDARY-GOOD
   9 true BOUNDARY-ZIP64 BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   24 true BOUNDARY-ZIP64 BOUNDARY-SAVE BOUNDARY-GOOD
   24 true BOUNDARY-ZIP64 144 33 BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   28 true BOUNDARY-ZIP64 BOUNDARY-SAVE BOUNDARY-GOOD
   28 true BOUNDARY-ZIP64 160 1 BOUNDARY-BYTE BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ
   9 false BOUNDARY-ZIP64 BOUNDARY-SAVE BOUNDARY-GOOD ;

: WRONG-SIZE ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup ZIP:COMPRESSED-SIZE drop ;

: RUN$ ( -- str )
   s" ================================================================" ;

: SIZE-OF ( ZIP:archive n -- n ) {: archive:ZIP:archive idx:n :}
   archive archive idx ENTRY ZIP:COMPRESSED-SIZE ;

\ Stored, deflated, pending and ZIP64 entries; what replaces a deflated member
\ is deflated, a stored one's stored. The ZIP64 case marks only the
\ central compressed field (offset 97) U32-MAX; its extra field holds 32. The
\ last case's local header says 31 where the central directory says 32.
: COMPRESSED-SIZES ( -- )
   s" sizes.zip" PATH$ ORIGINAL$ FS:WRITE-ALL
   s" sizes.zip" PATH$ ZIP:EDIT {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:COMPRESSED-SIZE 12 T=
   archive 1 ENTRY {: member:ZIP:entry :}
   archive member ZIP:COMPRESSED-SIZE 24 T=
   archive member RUN$ REPLACE
   archive member ZIP:COMPRESSED-SIZE {: packed:n :}
   packed RUN$ STR:LEN < TTRUE
   archive archive 0 ENTRY RUN$ REPLACE archive 0 SIZE-OF RUN$ STR:LEN T=
   OTHER$ ZIP:OPEN {: other:ZIP:archive :}
   other member [: WRONG-SIZE ;] catch E-ENTRY T= 2drop
   other ZIP:CLOSE archive COMMIT
   archive member [: WRONG-SIZE ;] catch E-HANDLE T= 2drop
   s" sizes.zip" PATH$ ZIP:OPEN {: result:ZIP:archive :}
   result 0 RUN$ MEMBER= result 0 SIZE-OF RUN$ STR:LEN T=
   result 1 RUN$ MEMBER= result 1 SIZE-OF packed T=
   result ZIP:CLOSE
   8 false BOUNDARY-ZIP64 $FFFFFFFF 97 4 BOUNDARY-NUM! BOUNDARY-SAVE
   BOUNDARY-PATH$ ZIP:OPEN {: big:ZIP:archive :}
   big big 0 ENTRY ZIP:COMPRESSED-SIZE 32 T=
   big ZIP:CLOSE
   BOUNDARY-BASE 18 $1F BOUNDARY-BYTE BOUNDARY-SAVE
   BOUNDARY-PATH$ ZIP:OPEN {: skew:ZIP:archive :}
   skew skew 0 ENTRY ZIP:COMPRESSED-SIZE 32 T=
   skew ZIP:CLOSE ;

: WIDE-BOUNDARY-BASE ( -- n )
   WIDE-BEFORE$ {: data:str :}
   data STR:DATA RAW data STR:LEN BYTE-COPY data STR:LEN ;
: WIDE-BOUNDARY-GOOD ( -- )
   BOUNDARY-PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT 3 T= archive ZIP:CLOSE ;
: WIDE-BOUNDARY-BAD ( -- )
   [: BOUNDARY-OPEN ;] E-OPEN TTHROWSQ ;
: WIDE-EOCD-CASES ( -- )
   WIDE-BOUNDARY-BASE BOUNDARY-SAVE WIDE-BOUNDARY-GOOD
   WIDE-BOUNDARY-BASE $FFFF $35E 2 BOUNDARY-NUM!
      $FFFF $360 2 BOUNDARY-NUM!
      $FFFF $362 2 BOUNDARY-NUM!
      $FFFF $364 2 BOUNDARY-NUM!
      $FFFFFFFF $366 4 BOUNDARY-NUM!
      $FFFFFFFF $36A 4 BOUNDARY-NUM!
      BOUNDARY-SAVE WIDE-BOUNDARY-GOOD
   WIDE-BOUNDARY-BASE 1 $34A 4 BOUNDARY-NUM! BOUNDARY-SAVE WIDE-BOUNDARY-BAD
   WIDE-BOUNDARY-BASE 2 $356 4 BOUNDARY-NUM! BOUNDARY-SAVE
   [: BOUNDARY-OPEN ;] E-PARTS TTHROWSQ
   WIDE-BOUNDARY-BASE 1 $35E 2 BOUNDARY-NUM! BOUNDARY-SAVE WIDE-BOUNDARY-BAD
   WIDE-BOUNDARY-BASE 2 $362 2 BOUNDARY-NUM! BOUNDARY-SAVE WIDE-BOUNDARY-BAD
   WIDE-BOUNDARY-BASE 2 $364 2 BOUNDARY-NUM! BOUNDARY-SAVE WIDE-BOUNDARY-BAD
   WIDE-BOUNDARY-BASE 1 $366 4 BOUNDARY-NUM! BOUNDARY-SAVE WIDE-BOUNDARY-BAD ;

\ A deflated member whose packed stream spans more than one 16 KiB refill:
\ the high bytes of a 32-bit LCG, which deflate cannot shrink.
$5000 constant INFLATED-LEN
INFLATED-LEN $100 + constant INFLATED-ROOM
create INFLATED-PLAIN INFLATED-LEN allot
create INFLATED-OUT INFLATED-LEN allot
create INFLATED-PACKED INFLATED-ROOM allot
variable INFLATED-PACKED-LEN
variable INFLATED-CRC

: INFLATED-PLAIN$ ( -- str ) INFLATED-PLAIN INFLATED-LEN >str ;
: INFLATED-NAME$ ( -- str ) s" big.bin" ;

: INFLATED-SETUP ( -- )
   1 INFLATED-LEN 0 ?do
      1103515245 * 12345 + $FFFFFFFF and
      dup 16 rshift >U8 INFLATED-PLAIN i + c!
   loop drop
   0 INFLATED-PLAIN$ ZLIB:CRC32-FEED INFLATED-CRC !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: packed:^ :}
   INFLATED-PLAIN$ packed ZLIB:DEFLATE-RAW
   packed VEC:BYTES {: bytes:str :}
   bytes STR:LEN $4000 > TTRUE
   bytes STR:LEN INFLATED-ROOM min {: len:n :}
   bytes STR:DATA INFLATED-PACKED len BYTE-COPY len INFLATED-PACKED-LEN !
   packed VEC:DELETE ;

\ Method, CRC-32, both sizes and name length: the fields a local and a central
\ header share, placed from the CRC at off.
: INFLATED-FIELDS ( n n -- ) {: off:n size:n :}
   8 off 6 - 2 BOUNDARY-NUM!
   INFLATED-CRC @ off 4 BOUNDARY-NUM!
   size off 4 + 4 BOUNDARY-NUM!
   INFLATED-LEN off 8 + 4 BOUNDARY-NUM!
   INFLATED-NAME$ STR:LEN off 12 + 2 BOUNDARY-NUM! ;

\ The one-member archive in RAW whose records give packed size n, the bytes
\ past the stream zero; answers its length.
: INFLATED-ARCHIVE ( n -- n ) {: size:n :}
   INFLATED-NAME$ {: name:str :}
   30 name STR:LEN + {: data-at:n :}
   data-at size + {: central:n :}
   central 46 + name STR:LEN + {: end:n :}
   end 22 + 0 ?do i 0 BOUNDARY-BYTE loop
   $04034B50 0 4 BOUNDARY-NUM! 20 4 2 BOUNDARY-NUM!
   14 size INFLATED-FIELDS
   name STR:DATA RAW 30 + name STR:LEN BYTE-COPY
   INFLATED-PACKED RAW data-at + INFLATED-PACKED-LEN @ size min BYTE-COPY
   $02014B50 central 4 BOUNDARY-NUM! $314 central 4 + 2 BOUNDARY-NUM!
   20 central 6 + 2 BOUNDARY-NUM!
   central 16 + size INFLATED-FIELDS
   name STR:DATA RAW central + 46 + name STR:LEN BYTE-COPY
   $06054B50 end 4 BOUNDARY-NUM! 1 end 8 + 2 BOUNDARY-NUM!
   1 end 10 + 2 BOUNDARY-NUM! 46 name STR:LEN + end 12 + 4 BOUNDARY-NUM!
   central end 16 + 4 BOUNDARY-NUM!
   end 22 + ;

: INFLATED-PIECES ( ZIP:archive -- ) {: archive:ZIP:archive :}
   archive archive 0 ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   0 begin dup INFLATED-LEN < while
      dup {: off:n :}
      input INFLATED-OUT off + INFLATED-LEN off - 7 min SPAN:MAKE ZIP:READ-IN
      dup 0= if E-READ throw then +
   repeat drop
   input STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 0 T=
   input ZIP:CLOSE-ENTRY
   INFLATED-OUT INFLATED-LEN >str INFLATED-PLAIN$ T$= ;

\ A throw is caught so that it fails under the case's label.
: INFLATED-READS ( ZIP:archive -- ZIP:archive )
   dup 0 INFLATED-PLAIN$ MEMBER= dup INFLATED-PIECES ;

\ Block type 3, set by OR $06 on the first packed byte, is reserved.
: INFLATED-MEMBER ( -- )
   s" a deflated member past one refill reads whole and in 7-byte pieces"
   T-LABEL
   INFLATED-SETUP
   INFLATED-PACKED-LEN @ INFLATED-ARCHIVE BOUNDARY-SAVE
   BOUNDARY-PATH$ ZIP:OPEN {: archive:ZIP:archive :}
   archive [: INFLATED-READS ;] catch 0 T= drop
   archive ZIP:CLOSE
   s" a deflated member truncated, padded or corrupt is E-READ" T-LABEL
   INFLATED-PACKED-LEN @ 1- INFLATED-ARCHIVE BOUNDARY-SAVE BOUNDARY-BAD-READ
   INFLATED-PACKED-LEN @ 1+ INFLATED-ARCHIVE BOUNDARY-SAVE BOUNDARY-BAD-READ
   INFLATED-PACKED-LEN @ INFLATED-ARCHIVE
   30 INFLATED-NAME$ STR:LEN + {: first:n :}
   first RAW first + c@ $06 or BOUNDARY-BYTE BOUNDARY-SAVE BOUNDARY-BAD-READ
   T-LABEL-CLEAR ;

\ Two tasks read a stored and a deflated member at once through no shared scratch.
: TASK-READ-ONE ( str n str str -- )
   {: path:str idx:n name:str data:str :}
   path ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT 5 <> if E-READ throw then
   archive idx ENTRY {: member:ZIP:entry :}
   archive member NAME$ name STR:= 0= if E-READ throw then
   archive member ZIP:READ data STR:= 0= if E-READ throw then
   archive ZIP:CLOSE ;

: TASK-PATH-A$ ( -- str ) TASK-PATH-A TASK-PATH-A-LEN @ >str ;
: TASK-PATH-B$ ( -- str ) TASK-PATH-B TASK-PATH-B-LEN @ >str ;

: TASK-READ-A ( -- )
   ZIP-START TASK:WAIT-SEM
   ZIP-TASK-ROUNDS 0 ?do
      TASK-PATH-A$ 0 s" stored.txt" s" stored value" TASK-READ-ONE
      TASK:PAUSE
   loop
   1 TASK:RETURN ;

: TASK-READ-B ( -- )
   ZIP-START TASK:WAIT-SEM
   ZIP-TASK-ROUNDS 0 ?do
      TASK-PATH-B$ 4 s" dup" s" second" TASK-READ-ONE
      TASK:PAUSE
   loop
   1 TASK:RETURN ;

: TASK-JOIN-OK ( result<n,n> -- )
   MATCH result ok OF 1 T= ENDOF err OF 0 T= ENDOF ;MATCH ;

: TASK-READERS ( -- )
   INPUT$ ORIGINAL$ FS:WRITE-ALL OTHER$ ORIGINAL$ FS:WRITE-ALL
   INPUT$ {: path-a:str :}
   path-a STR:DATA TASK-PATH-A path-a STR:LEN BYTE-COPY path-a STR:LEN TASK-PATH-A-LEN !
   OTHER$ {: path-b:str :}
   path-b STR:DATA TASK-PATH-B path-b STR:LEN BYTE-COPY path-b STR:LEN TASK-PATH-B-LEN !
   0 ZIP-START TASK:SEMAPHORE-INIT
   ['] TASK-READ-A ZIP-READER-A TASK:ACTIVATE
   ['] TASK-READ-B ZIP-READER-B TASK:ACTIVATE
   ZIP-START TASK:SIGNAL-SEM ZIP-START TASK:SIGNAL-SEM
   ZIP-READER-A TASK:JOIN TASK-JOIN-OK
   ZIP-READER-B TASK:JOIN TASK-JOIN-OK
   ZIP-START TASK:SEMAPHORE-DESTROY ;

\ The edit property: READ, streamed reads, REPLACE and REMOVE sessions, each
\ ended by COMMIT or CLOSE, agree with a list of members, read back by OPEN.
5 constant ORIGINAL-COUNT
8 constant MOST-EDITS
3 constant MOST-SESSIONS
40 constant MOST-DATA
100 constant EDIT-CASES
$800 constant POOL-CAP
create POOL POOL-CAP allot               \ every member's bytes in a case
variable POOL-LEN
create DRAWN MOST-DATA allot
create NAME-OF ORIGINAL-COUNT cells allot  \ an index in ORIGINAL$
create DATA-OFF ORIGINAL-COUNT cells allot
create DATA-LEN ORIGINAL-COUNT cells allot
create NEW-OFF ORIGINAL-COUNT cells allot  \ -1 when none is pending
create NEW-LEN ORIGINAL-COUNT cells allot
create GONE ORIGINAL-COUNT cells allot     \ a pending removal
\ The session's READ answers and the bytes each held, checked again just
\ before its COMMIT or CLOSE.
MOST-EDITS TYPED-BUFFER GOT-AT ^u8
MOST-EDITS TYPED-BUFFER WANT-AT ^u8
create GOT-LEN MOST-EDITS cells allot
create WANT-LEN MOST-EDITS cells allot
variable READS
variable MEMBERS
variable EDITS
variable SESSIONS
TYPED-VARIABLE EDIT-RUN PROP:config

: EDITS$ ( -- str ) s" edits.zip" PATH$ ;
: CELL@ ( ^n n -- n ) cells + @ ;
: CELL! ( n ^n n -- ) cells + ! ;

: POOL+ ( str -- n )
   {: s:str :}
   POOL-LEN @ {: at:n :}
   s STR:DATA POOL at + s STR:LEN BYTE-COPY
   s STR:LEN POOL-LEN +!  at ;

: POOL$ ( n n -- str ) {: off:n len:n :} POOL off + len >str ;

: ORIGINAL-NAME ( n -- str )
   {: k:n :}
   k 0= if s" stored.txt" exit then
   k 1 = if s" deflated.txt" exit then
   k 2 = if s" empty" exit then
   s" dup" ;

: ORIGINAL-FILL ( n -- )
   {: k:n :}
   k 0= if s" stored value" POOL+ drop exit then
   k 1 = if 20 0 do s" compressed value " POOL+ drop loop exit then
   k 3 = if s" first" POOL+ drop exit then
   k 4 = if s" second" POOL+ drop then ;

: ORIGINAL ( n -- )
   {: k:n :}
   POOL-LEN @ {: at:n :}
   k ORIGINAL-FILL
   k NAME-OF k CELL!  at DATA-OFF k CELL!
   POOL-LEN @ at - DATA-LEN k CELL! ;

: MODEL-RESET ( -- )
   0 POOL-LEN !  ORIGINAL-COUNT MEMBERS !
   ORIGINAL-COUNT 0 do i ORIGINAL loop ;

: PENDING-RESET ( -- )
   MEMBERS @ 0 ?do -1 NEW-OFF i CELL!  0 GONE i CELL! loop ;

\ What READ answers in a session: a pending replacement, else the
\ bytes the session opened.
: VIEW$ ( n -- str )
   {: k:n :}
   NEW-OFF k CELL@ 0 >= if
      NEW-OFF k CELL@ NEW-LEN k CELL@ POOL$ exit
   then
   DATA-OFF k CELL@ DATA-LEN k CELL@ POOL$ ;

: MEMBER-OK ( ZIP:archive n -- str )
   {: archive:ZIP:archive k:n :}
   archive k ENTRY {: e:ZIP:entry :}
   archive e NAME$ NAME-OF k CELL@ ORIGINAL-NAME s" NAME$" PROP:AGREE$
   archive e ZIP:READ {: got:str :}
   got k VIEW$ s" READ" PROP:AGREE$
   got ;

: SAVE-READ ( str str -- )
   {: got:str want:str :}
   READS @ {: r:n :}
   got STR:DATA r GOT-AT !  got STR:LEN GOT-LEN r CELL!
   want STR:DATA r WANT-AT !  want STR:LEN WANT-LEN r CELL!
   1 READS +! ;

: READS-OK ( -- )
   READS @ 0 ?do
      i GOT-AT @ GOT-LEN i CELL@ >str  i WANT-AT @ WANT-LEN i CELL@ >str
      s" an earlier READ's bytes" PROP:AGREE$
   loop ;

\ The same bytes through an input, in pieces of a drawn size, then EOF.
: STREAM-OK ( ZIP:archive n -- )
   {: archive:ZIP:archive k:n :}
   k VIEW$ {: want:str :}
   7 PROP:RND% 1+ {: piece:n :}
   archive archive k ENTRY ZIP:OPEN-ENTRY {: input:ZIP:input :}
   0 begin dup want STR:LEN < while
      dup {: off:n :}
      want STR:LEN off - piece min {: cap:n :}
      input STREAM-BUF off + cap SPAN:MAKE ZIP:READ-IN
      dup 0= if s" READ-IN ended before the bytes" PROP:FAIL then +
   repeat drop
   input STREAM-BUF 1 SPAN:MAKE ZIP:READ-IN 0 s" READ-IN at the end"
   PROP:AGREE
   input ZIP:CLOSE-ENTRY
   STREAM-BUF want STR:LEN >str want s" streamed bytes" PROP:AGREE$ ;

: DRAW-DATA ( -- str )
   0 begin dup MOST-DATA <  24 PROP:MORE?  and while
      256 PROP:RND% >U8 over DRAWN + c!  1+
   repeat {: len:n :}
   DRAWN len >str ;

\ REPLACE copies its bytes at once: the drawn ones are written over.
: DO-REPLACE ( ZIP:archive n -- )
   {: archive:ZIP:archive k:n :}
   archive k ENTRY {: e:ZIP:entry :}
   GONE k CELL@ 0<> if
      archive e [: TRY-REPLACE ;] catch
      E-ENTRY s" REPLACE of a removed member" PROP:AGREE 2drop exit
   then
   DRAW-DATA {: s:str :}
   archive e s REPLACE
   s POOL+ NEW-OFF k CELL!  s STR:LEN NEW-LEN k CELL!
   MOST-DATA 0 do $58 DRAWN i + c! loop ;

: DO-REMOVE ( ZIP:archive n -- )
   {: archive:ZIP:archive k:n :}
   archive archive k ENTRY ZIP:REMOVE
   1 GONE k CELL! ;

: OP-NOTE ( str n -- )
   {: s:str k:n :}
   s PROP:NOTE  [char] 0 k + >U8 DRAWN c!  DRAWN 1 >str PROP:NOTE
   s" ; " PROP:NOTE ;

: EDIT-OP ( ZIP:archive -- )
   {: archive:ZIP:archive :}
   MEMBERS @ 0= if exit then
   MEMBERS @ PROP:RND% {: k:n :}
   4 PROP:RND% {: op:n :}
   op 0= if
      s" read " k OP-NOTE  archive k MEMBER-OK k VIEW$ SAVE-READ exit
   then
   op 3 = if s" stream " k OP-NOTE archive k STREAM-OK exit then
   op 1 = if s" replace " k OP-NOTE archive k DO-REPLACE exit then
   s" remove " k OP-NOTE archive k DO-REMOVE ;

: KEEP ( n n -- )
   {: from:n to:n :}
   NAME-OF from CELL@ NAME-OF to CELL!
   NEW-OFF from CELL@ 0 >= if
      NEW-OFF from CELL@ DATA-OFF to CELL!
      NEW-LEN from CELL@ DATA-LEN to CELL!
      exit
   then
   DATA-OFF from CELL@ DATA-OFF to CELL!
   DATA-LEN from CELL@ DATA-LEN to CELL! ;

: APPLY ( -- )
   0 MEMBERS @ 0 ?do GONE i CELL@ 0= if i over KEEP 1+ then loop
   MEMBERS ! ;

: EDIT-OPS ( ZIP:archive -- )
   {: archive:ZIP:archive :}
   begin EDITS @ MOST-EDITS <  24 PROP:MORE?  and while
      archive EDIT-OP  1 EDITS +!
   repeat
   archive ZIP:COUNT MEMBERS @ s" COUNT" PROP:AGREE
   READS-OK ;

\ A failed check closes the archive on its way out of the case.
: SESSION ( -- )
   EDITS$ EDIT {: archive:ZIP:archive :}
   PENDING-RESET  0 EDITS !  0 READS !
   [: archive EDIT-OPS ;] catch
   dup 0<> if archive ZIP:CLOSE throw then drop
   2 PROP:RND% 0<> if
      s" close; " PROP:NOTE archive ZIP:CLOSE exit
   then
   s" commit; " PROP:NOTE
   archive COMMIT  APPLY
   archive [: STALE-COUNT ;] catch
   E-HANDLE s" COUNT after COMMIT" PROP:AGREE drop ;

: READ-BACK-OPS ( ZIP:archive -- )
   {: archive:ZIP:archive :}
   PENDING-RESET
   archive ZIP:COUNT MEMBERS @ s" COUNT after OPEN" PROP:AGREE
   MEMBERS @ 0 ?do archive i MEMBER-OK drop loop ;

: READ-BACK ( -- )
   EDITS$ ZIP:OPEN {: archive:ZIP:archive :}
   [: archive READ-BACK-OPS ;] [: archive ZIP:CLOSE ;] finally ;

: EDITS-OK? ( -- bool )
   MODEL-RESET
   EDITS$ ORIGINAL$ FS:WRITE-ALL
   0 SESSIONS !
   begin SESSIONS @ MOST-SESSIONS <  24 PROP:MORE?  and while
      SESSION  1 SESSIONS +!
   repeat
   READ-BACK
   true ;

: EDIT-PROPERTY ( -- )
   s" edit sessions against a list of members" T-LABEL
   EDIT-CASES EDIT-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED EDIT-RUN PROP-CONFIG:SEED !
   EDIT-RUN [: EDITS-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

\ big.bin's bytes: the high bytes of a 32-bit LCG, which zip stores as they
\ are.
: SPLIT-BIG ( ^VEC:vector<u8> -- ) {: big:^ :}
   1 SPLIT-BIG-LEN 0 ?do
      1103515245 * 12345 + $FFFFFFFF and
      dup 16 rshift >U8 big VEC:PUSH c!
   loop drop ;

create SPLIT-FIRST PATH-CAP allot
create SPLIT-LAST PATH-CAP allot
: SPLIT-FIRST$ ( -- str )
   BASE$ s" split.z01" SPLIT-FIRST FS:JOIN-PATH SPLIT-FIRST swap >str ;
: SPLIT-LAST$ ( -- str )
   BASE$ s" split.zip" SPLIT-LAST FS:JOIN-PATH SPLIT-LAST swap >str ;

\ The two parts written, big.bin cut where the first part reaches 64 KiB.
: SPLIT-WRITE ( str str ^VEC:vector<u8> -- ) {: head:str tail:str big:^ :}
   big VEC:BYTES {: data:str :}
   $10000 head STR:LEN - {: cut:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: part:^ :}
   head part VEC:APPEND  data STR:DATA cut >str part VEC:APPEND
   SPLIT-FIRST$ part VEC:BYTES FS:WRITE-ALL
   part 0 VEC:RESIZE
   data STR:DATA cut + data STR:LEN cut - >str part VEC:APPEND
   tail part VEC:APPEND
   SPLIT-LAST$ part VEC:BYTES FS:WRITE-ALL
   part VEC:DELETE ;

: SPLIT-OPEN ( ^VEC:vector<str> -- ) ZIP:OPEN-PARTS ZIP:CLOSE ;
: SPLIT-ALONE ( -- ) SPLIT-LAST$ ZIP:OPEN ZIP:CLOSE ;

\ Both members read through the parts, small.txt's from the second part's
\ own offsets; the last part alone, too few parts or too many are E-PARTS.
: SPLIT-READ ( ^VEC:vector<u8> -- ) {: big:^ :}
   HEAP:ALLOCATOR 0 [type] str VEC:NEW {: parts:^ :}
   [: parts SPLIT-OPEN ;] ZIP:E-PARTS TTHROWSQ
   SPLIT-FIRST$ parts VEC:PUSH !  SPLIT-LAST$ parts VEC:PUSH !
   parts ZIP:OPEN-PARTS {: archive:ZIP:archive :}
   archive ZIP:COUNT 2 T=
   archive 0 s" big.bin" NAME=  archive 0 big VEC:BYTES MEMBER=
   archive 1 s" small.txt" NAME=
   archive 1 S\" second part\n" MEMBER=
   archive ZIP:CLOSE
   [: SPLIT-ALONE ;] ZIP:E-PARTS TTHROWSQ
   SPLIT-LAST$ parts VEC:PUSH !
   [: parts SPLIT-OPEN ;] ZIP:E-PARTS TTHROWSQ
   parts VEC:DELETE ;

: SPLIT-PARTS ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: big:^ :}
   big SPLIT-BIG
   SPLIT-HEAD$ SPLIT-TAIL$ big SPLIT-WRITE  big SPLIT-READ
   SPLIT-WIDE-HEAD$ SPLIT-WIDE-TAIL$ big SPLIT-WRITE  big SPLIT-READ
   big VEC:DELETE ;

$00210000 constant FIRST-STAMP   \ 1980-01-01 00:00
$504320A3 constant LATER-STAMP   \ 2020-02-03 04:05:06
$1000 constant STAMP-CAP
create STAMP-BUF STAMP-CAP allot

: STAMP$ ( -- str ) s" stamp.zip" PATH$ ;
: STAMP-OTHER$ ( -- str ) s" stamp-other.zip" PATH$ ;

\ The little-endian number of width bytes at data, read apart from ZIP.
: LE-AT ( ^u8 n -- n ) {: data:^ width:n :}
   0 width 0 ?do data i + c@ i 8 * lshift or loop ;

: NO-TIME-FIELD ( str -- ) {: data:str :}
   0 begin dup data STR:LEN < while
      data STR:DATA over + {: field:^ :}
      field 2 LE-AT {: tag:n :}
      tag $5455 = tag $000A = or TFALSE
      field 2 + 2 LE-AT 4 + +
   repeat drop ;

\ Every entry of the archive in data, found by its records' own offsets,
\ carries time n in its local and central records and no field with a time.
: STAMPED-RECORDS ( str n -- ) {: data:str stamp:n :}
   data STR:DATA {: base:^ :}
   base data STR:LEN + 22 - {: end:^ :}
   end 4 LE-AT $06054B50 T=
   end $10 + 4 LE-AT
   end 10 + 2 LE-AT 0 ?do
      base over + {: central:^ :}
      central 4 LE-AT $02014B50 T=
      central $C + 4 LE-AT stamp T=
      central $1C + 2 LE-AT central $1E + 2 LE-AT central $20 + 2 LE-AT
      {: name:n extra:n note:n :}
      central 46 + name + extra >str NO-TIME-FIELD
      base central $2A + 4 LE-AT + {: local:^ :}
      local 4 LE-AT $04034B50 T=
      local $A + 4 LE-AT stamp T=
      local 30 + local $1A + 2 LE-AT + local $1C + 2 LE-AT >str NO-TIME-FIELD
      46 name + extra + note + +
   loop drop ;

\ READ checks each member against its record's CRC-32, so equal bytes show
\ the CRC-32 kept too.
: STAMPED-MEMBERS ( str -- ) ZIP:OPEN {: archive:ZIP:archive :}
   archive 0 s" a.txt" NAME= archive 0 STAMP-A$ MEMBER=
   archive 1 s" b.txt" NAME= archive 1 STAMP-B$ MEMBER=
   archive ZIP:CLOSE ;

\ Kept entries take the stamp in both records and lose their time fields.
: STAMP-KEPT ( -- )
   STAMP$ STAMP-ONE$ FS:WRITE-ALL
   STAMP$ EDIT {: archive:ZIP:archive :}
   archive FIRST-STAMP STAMP archive COMMIT
   STAMP$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str FIRST-STAMP STAMPED-RECORDS
   STAMP$ STAMPED-MEMBERS ;

: STAMP-COMMIT ( str str -- ) {: path:str fixture:str :}
   path fixture FS:WRITE-ALL
   path EDIT {: archive:ZIP:archive :}
   archive LATER-STAMP STAMP
   archive archive 1 ENTRY s" replaced" REPLACE
   archive s" c.txt" s" added" ADD
   archive COMMIT ;

\ The same members at other times, with other time fields, one replaced and
\ one added in each, commit stamped alike to the same bytes.
: STAMP-ALIKE ( -- )
   STAMP$ STAMP-ONE$ STAMP-COMMIT
   STAMP-OTHER$ STAMP-TWO$ STAMP-COMMIT
   STAMP$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   STAMP-OTHER$ STAMP-BUF STAMP-CAP FS:READ-ALL {: other:n :}
   RAW size >str STAMP-BUF other >str T$=
   RAW size >str LATER-STAMP STAMPED-RECORDS
   STAMP$ ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT 3 T=
   archive 0 STAMP-A$ MEMBER= archive 1 s" replaced" MEMBER=
   archive 2 s" c.txt" NAME= archive 2 s" added" MEMBER=
   archive ZIP:CLOSE ;

: TRY-STAMP ( ZIP:archive -- ZIP:archive ) dup FIRST-STAMP STAMP ;

: STAMP-READONLY ( -- )
   STAMP$ STAMP-ONE$ FS:WRITE-ALL
   STAMP$ ZIP:OPEN {: archive:ZIP:archive :}
   archive [: TRY-STAMP ;] catch E-READONLY T= drop
   archive ZIP:CLOSE ;

\ A kept entry's other fields, data descriptor, ZIP64 fields and comment are
\ copied under STAMP, and its offset lands in its ZIP64 field though a time
\ field ahead of it leaves.
: STAMP-WIDE-KEPT ( -- )
   INPUT$ WIDE-STAMP-BEFORE$ FS:WRITE-ALL
   INPUT$ EDIT {: archive:ZIP:archive :}
   archive LATER-STAMP STAMP
   archive archive 0 ENTRY s" replacement text" REPLACE archive COMMIT
   INPUT$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str WIDE-STAMP-AFTER$ T$=
   INPUT$ ZIP:OPEN {: result:ZIP:archive :}
   result 0 s" replacement text" MEMBER= result 1 s" keep" MEMBER=
   result ZIP:CLOSE ;

\ A kept member encrypted with a data descriptor fails its password once its
\ time changes, so a stamped commit is E-LOCKED and leaves the file; an
\ unstamped one still commits.
: STAMP-LOCKED ( -- )
   STAMP$ LOCKED-STREAM$ FS:WRITE-ALL
   STAMP$ EDIT {: archive:ZIP:archive :}
   archive FIRST-STAMP STAMP
   archive [: TRY-COMMIT ;] catch E-LOCKED T= drop
   archive ZIP:CLOSE
   STAMP$ RAW RAW-CAP FS:READ-ALL RAW swap >str LOCKED-STREAM$ T$=
   STAMP$ EDIT {: plain:ZIP:archive :}
   plain s" b.txt" s" added" ADD plain COMMIT
   STAMP$ ZIP:OPEN {: result:ZIP:archive :}
   result ZIP:COUNT 2 T= result 1 s" added" MEMBER=
   result ZIP:CLOSE ;

\ A descriptor of 4-byte sizes is taken where the local record declares 8.
: NARROW-DESCRIPTOR ( -- )
   INPUT$ NARROW-DESCRIPTOR$ FS:WRITE-ALL
   INPUT$ ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT 1 T=
   archive 0 s" x" MEMBER=
   archive ZIP:CLOSE ;

: RUN ( -- )
   T-RESET FS:CLEANUP-RESET SETUP
   REJECT-INDICES REJECT-HANDLES BAD-PATHS
   EDIT-PROPERTY REMOVED-LEAVES-FILE
   COMMIT-FAILURE INSTALL-FAILURE READONLY-COMMIT
   COMMIT-AS-EDITED COMMIT-AS-COPY COMMIT-AS-FAILURE CRC-FAILURE MANY-HANDLES ORIGINAL-SOURCE RAW-FRAMING ZIP64-COUNT TYPE-REJECTIONS
   FILE-MEMBERS FILE-STREAMS FILE-SNAPSHOT FILE-SOURCE-WIDE FILE-REPLACE-WITH LARGE-FILE-COPY
   FILE-CRC-CLOSE FILE-CRC-READ FILE-SIZE-ERRORS
   FILE-INPUT-RETIRE FILE-INSTALL-FAILURE
   BOUNDARY-OPEN-ERRORS BOUNDARY-READ-ERRORS BOUNDARY-DISAGREEMENT BOUNDARY-CURSORS
   BOUNDARY-ZIP64-CASES COMPRESSED-SIZES WIDE-EOCD-CASES INFLATED-MEMBER
   FILE-REPLACE TASK-READERS NAME-DECODING MEMBER-KINDS SPLIT-PARTS
   STAMP-KEPT STAMP-ALIKE STAMP-READONLY STAMP-WIDE-KEPT STAMP-LOCKED
   NARROW-DESCRIPTOR
   FS:CLEANUP-RUN T-REPORT ;

RUN
;using
;using
;package

require src/lib/zip-offset-test.f
