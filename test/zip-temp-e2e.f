\ End-to-end ZIP:OPEN under a TMPDIR of the child's own. A child engine runs
\ test/zip-temp-source.f with TMPDIR naming a regular file, so the source
\ snapshot cannot be made and OPEN throws FS:TEMP-FILE's E-FS-DIR with no
\ memory fallback. Another runs test/zip-killed-source.f, which is killed with
\ an archive open: its snapshot leaves no entry in its TMPDIR.
\ Each child reads its archive path from argv, so it runs spawned and stays
\ unregistered. The process removes the temporary tree at exit.
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require test/pcap-result.f
require src/lib/process.f
require src/lib/time.f

package ZIP-TEMP-E2E

$4000 constant CAP
create ROOT PATH-CAP allot variable ROOT-U
create BAD PATH-CAP allot variable BAD-U
create KILLED PATH-CAP allot variable KILLED-U
create ARCHIVE PATH-CAP allot variable ARCHIVE-U
create OUT CAP allot variable OUT-U
create ERR CAP allot variable ERR-U
variable RC
variable LEFT

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: BAD$ ( -- str ) BAD BAD-U @ >str ;
: KILLED$ ( -- str ) KILLED KILLED-U @ >str ;
: ARCHIVE$ ( -- str ) ARCHIVE ARCHIVE-U @ >str ;

\ BAD is a regular file, so FS:TEMP-FILE rejects a TMPDIR naming it (E-FS-DIR)
\ and OPEN passes that code on.
: SETUP ( -- )
   s" zip-temp" FS:MKTEMP-DIR {: s:str :}
   s FS:CLEANUP-TREE+
   s STR:DATA ROOT s STR:LEN BYTE-COPY s STR:LEN ROOT-U !
   ROOT$ s" not-a-dir" BAD FS:JOIN-PATH BAD-U !
   ROOT$ s" temp.zip" ARCHIVE FS:JOIN-PATH ARCHIVE-U !
   ROOT$ s" killed-tmp" KILLED FS:JOIN-PATH KILLED-U !
   BAD$ s" x" FS:WRITE-ALL
   KILLED$ FS:MAKE-DIR ;

\ TMPDIR is staged before the parent's variables are inherited, and inheriting
\ skips a name already staged, so the child sees exactly the TMPDIR given.
: SPAWN ( str str -- ) {: tmp:str script:str :}
   PROC-ARGV-ENV-RESET
   s" TMPDIR" tmp PROC-ENV+
   PROC-ENV-INHERIT-MISSING
   s" --load" PROC-ARGV+
   script PROC-ARGV+
   s" --" PROC-ARGV+
   ARCHIVE$ PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE PCAP-RESULT:>N RC ! ERR-U ! OUT-U ! ;

: RUN-CHILD ( -- )
   BAD$ s" test/zip-temp-source.f" SPAWN
   RC @ 0<> if OUT OUT-U @ >str type ERR ERR-U @ >str type then
   RC @ 0 T=
   OUT OUT-U @ >str s" test: ok" STR:CONTAINS? TTRUE ;


: SNAPSHOT-NAME ( str -- )
   s" habu-zip-source" STR:STARTS-WITH? if 1 LEFT +! then ;

\ SIGKILL ends the child, so 137; a child whose OPEN threw exits otherwise.
: RUN-KILLED ( -- )
   KILLED$ s" test/zip-killed-source.f" SPAWN
   RC @ 137 <> if OUT OUT-U @ >str type ERR ERR-U @ >str type then
   s" the child was killed with its archive open" T-LABEL
   RC @ 137 T=
   s" the killed child's snapshot left no entry in its TMPDIR" T-LABEL
   0 LEFT !  KILLED$ [: SNAPSHOT-NAME ;] FS-LIST:EACH  LEFT @ 0 T= ;

public

: RUN ( -- )
   T-RESET
   SETUP
   RUN-CHILD
   RUN-KILLED
   T-REPORT ;

;package

ZIP-TEMP-E2E:RUN
