\ fs-exchange-test.f - FS:EXCHANGE-SYNCED swaps two directories holding files,
\ and a file with a directory, whole. A missing name, a path under the other
\ and two file systems (Linux, where /dev/shm is not TMPDIR's) are each E-FS-IO
\ with the host's cause, both names left as they were, as every exchange is on
\ Windows, which has none.
\ Run: hb --load src/lib/fs-exchange-test.f

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package FS-EXCHANGE-TEST
private
create ROOT PATH-CAP allot   variable ROOT-U
create SHM PATH-CAP allot    variable SHM-U
create PATHS 4 PATH-CAP * allot
create TEXT 64 allot

: KEEP ( str ^u8 ^n -- ) {: s:str at:^ len:^ :}
   s STR:DATA at s STR:LEN BYTE-COPY  s STR:LEN len ! ;
: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: SHM$ ( -- str ) SHM SHM-U @ >str ;
\ name in dir, kept in slot idx.
: IN ( n str str -- str ) {: idx:n dir:str name:str :}
   PATHS idx PATH-CAP * + {: out:^ :}
   out dir name out FS:JOIN-PATH >str ;
: A ( -- str ) 0 ROOT$ s" a" IN ;
: B ( -- str ) 1 ROOT$ s" b" IN ;
: HOLDS ( str str str -- ) {: dir:str name:str want:str :}
   3 dir name IN TEXT 64 FS:READ-ALL {: got:n :}
   TEXT got >str want T$= ;
: FILE-IN ( str str str -- ) {: dir:str name:str bytes:str :}
   3 dir name IN bytes FS:WRITE-ALL ;
: AS-MADE ( -- ) A s" one" s" of a" HOLDS  B s" two" s" of b" HOLDS ;
: FAILS ( n -- ) {: cause:n :}
   FS:ERRNO {: got:n :} HB-TARGET-WINDOWS? 0= if got cause T= then ;

: MAKE ( -- )
   A FS:MAKE-DIR  A s" one" s" of a" FILE-IN
   B FS:MAKE-DIR  B s" two" s" of b" FILE-IN ;
: SWAP-CASE ( -- )
   s" two directories exchange with their files, and back" T-LABEL
   A B FS:EXCHANGE-SYNCED
   A s" two" s" of b" HOLDS  B s" one" s" of a" HOLDS
   3 A s" one" IN FS:EXISTS? TFALSE  3 B s" two" IN FS:EXISTS? TFALSE
   A B FS:EXCHANGE-SYNCED  AS-MADE ;
: FILE-CASE ( -- )
   s" a file and a directory exchange" T-LABEL
   ROOT$ s" plain" s" alone" FILE-IN
   A 2 ROOT$ s" plain" IN FS:EXCHANGE-SYNCED
   ROOT$ s" a" s" alone" HOLDS  2 ROOT$ s" plain" IN s" one" s" of a" HOLDS
   A 2 ROOT$ s" plain" IN FS:EXCHANGE-SYNCED  AS-MADE ;
: NONE-CASE ( -- )
   s" Windows has no exchange" T-LABEL
   [: A B FS:EXCHANGE-SYNCED ;] E-FS-IO TTHROWSQ  AS-MADE ;
: MISSING-CASE ( -- )
   s" a missing name, first or second, is refused and none is made" T-LABEL
   [: A 2 ROOT$ s" gone" IN FS:EXCHANGE-SYNCED ;] E-FS-IO TTHROWSQ FS:ENOENT FAILS
   [: 2 ROOT$ s" gone" IN B FS:EXCHANGE-SYNCED ;] E-FS-IO TTHROWSQ FS:ENOENT FAILS
   2 ROOT$ s" gone" IN FS:EXISTS? TFALSE  AS-MADE ;
: UNDER-CASE ( -- )
   s" a path under the other is refused" T-LABEL
   [: A 2 A s" one" IN FS:EXCHANGE-SYNCED ;] E-FS-IO TTHROWSQ FS:EINVAL FAILS  AS-MADE ;
: DEVICE ( str -- n ) FS:TRY-LSTAT if FS:STAT-DEV@ else -1 then ;
: APART ( -- )
   s" names in two file systems are refused" T-LABEL
   s" /dev/shm" s" habu-exchange" FS:MKTEMP-DIR-IN SHM SHM-U KEEP
   [: SHM$ s" two" s" apart" FILE-IN
      [: A SHM$ FS:EXCHANGE-SYNCED ;] E-FS-IO TTHROWSQ FS:EXDEV FAILS
      AS-MADE  SHM$ s" two" s" apart" HOLDS ;]
   [: SHM$ FS:REMOVE-TREE ;] finally ;
: APART-CASE ( -- )
   HB-TARGET-LINUX? if
      s" /dev/shm" FS:DIR? if
         s" /dev/shm" DEVICE ROOT$ DEVICE <> if APART then
      then
   then ;
: CASES ( -- )
   MAKE
   HB-TARGET-WINDOWS? if NONE-CASE else SWAP-CASE FILE-CASE MISSING-CASE UNDER-CASE APART-CASE then ;
: RUN ( -- )
   T-RESET
   s" habu-exchange" FS:MKTEMP-DIR ROOT ROOT-U KEEP
   ['] CASES [: ROOT$ FS:REMOVE-TREE ;] finally
   T-REPORT ;
RUN
;package
