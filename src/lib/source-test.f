\ source-test.f - focused tests for checked source materialization helpers.
\ Run: bin/hb --load src/lib/source-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/reason.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/source.f

package SOURCE-TEST
using SOURCE

2048 constant ST-CAP
92 constant ST-BACKSLASH

variable ST-APPEND-LEN
variable ST-QP-U

create ST-BUF ST-CAP allot
create ST-QP-BUF ST-CAP allot
create ST-PATH PATH-CAP allot

: TEST-SOURCE-APPEND-NEG-LEN ( -- )
   -1 ST-APPEND-LEN !
   s" x" ST-BUF 4 >LEN ST-APPEND-LEN SOURCE-APPEND-BYTES ;

: TEST-SOURCE-APPEND-HIGH-LEN ( -- )
   5 ST-APPEND-LEN !
   s" x" ST-BUF 4 >LEN ST-APPEND-LEN SOURCE-APPEND-BYTES ;

: ST-QP$ ( -- str )
   ST-QP-BUF ST-QP-U @ LEN>N >str ;

: ST-QPATH ( str -- ) {: s:str :}
   0 >LEN ST-QP-U !
   s ST-QP-BUF ST-CAP >LEN ST-QP-U SOURCE-APPEND-QPATH ;

: ST-QPATH-WANT$ ( str -- str ) {: s:str :}
   SB-RESET
   s" s" SB-APPEND
   34 SB-APPEND-C
   32 SB-APPEND-C
   s SB-APPEND
   34 SB-APPEND-C
   SB$ ;

: ST-QP-UNSAFE! ( n -- ) {: c:n :}
   SB-RESET
   s" a" SB-APPEND
   c SB-APPEND-C
   s" b.f" SB-APPEND
   SB$ ST-QPATH ;

: TEST-QPATH-SAFE ( -- )
   s" src/lib/foo.f" ST-QPATH
   ST-QP$ s" src/lib/foo.f" ST-QPATH-WANT$ T$= ;

: TEST-QPATH-SPACE ( -- )
   s" a dir/b.f" ST-QPATH
   ST-QP$ s" a dir/b.f" ST-QPATH-WANT$ T$= ;

: TEST-QPATH-DQ ( -- )
   [: 34 ST-QP-UNSAFE! ;] E-FS-PATH-UNSAFE TTHROWSQ ;

: TEST-QPATH-BS ( -- )
   [: ST-BACKSLASH ST-QP-UNSAFE! ;] E-FS-PATH-UNSAFE TTHROWSQ ;

: TEST-QPATH-LF ( -- )
   [: 10 ST-QP-UNSAFE! ;] E-FS-PATH-UNSAFE TTHROWSQ ;

: TEST-QPATH-CR ( -- )
   [: 13 ST-QP-UNSAFE! ;] E-FS-PATH-UNSAFE TTHROWSQ ;

: TEST-QPATH-NUL ( -- )
   [: 0 ST-QP-UNSAFE! ;] E-FS-PATH-UNSAFE TTHROWSQ ;

: ST-READ ( str -- )
   [: drop ST-BUF ;] READ-WHOLE-FILE drop ;

\ A missing file's E-FS-OPEN text names its path and the host's reason.
: ST-MISSING ( str -- ) {: dir:str :}
   dir s" missing.f" ST-PATH FS:JOIN-PATH {: u:n :}
   ST-PATH u >str {: path:str :}
   [: path ST-READ ;] E-FS-OPEN TTHROWSQ
   E-FS-OPEN REASON:TEXT$ {: t:str :}
   t path STR:CONTAINS? TTRUE
   t FS:ENOENT FS:ERRNO$ STR:CONTAINS? TTRUE ;

: TEST-MISSING-OPEN ( -- )
   s" hb-source-test" FS:MKTEMP-DIR {: dir:str :}
   dir ST-MISSING
   dir FS:REMOVE-DIR ;

: ST-MAIN ( -- )
   T-RESET
   TEST-QPATH-SAFE
   TEST-QPATH-SPACE
   TEST-QPATH-DQ
   TEST-QPATH-BS
   TEST-QPATH-LF
   TEST-QPATH-CR
   TEST-QPATH-NUL
   TEST-MISSING-OPEN
   [: TEST-SOURCE-APPEND-NEG-LEN ;] E-FS-CAPACITY TTHROWSQ
   [: TEST-SOURCE-APPEND-HIGH-LEN ;] E-FS-CAPACITY TTHROWSQ
   T-REPORT
   s" source-test: ok" type cr ;

ST-MAIN

;using
;package
