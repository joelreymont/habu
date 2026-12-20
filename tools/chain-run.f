\ chain-run.f - the checked generation-chain driver.
\ Run: bin/hb --load tools/chain-run-build.f -- host gen1 gen2 gen3 TMPDIR
\ Each child inherits only the caller's environment plus the private TMPDIR and
\ the engine override naming the engine that runs that build. The host builds
\ generation 1 into gen1, and each generation builds the next while the last two
\ differ: even generations into gen2, odd ones from 3 into gen3, so both hold
\ the converged image when the chain passes.
\ A build lays each run word from the hb building it, with that hb's facts text
\ (src/habu/linker.f PROVIDED+), and code that EXPORTs PROVIDED-XT's copy derives
\ its facts from that text. A facts change through k copied run words reaches
\ its fixpoint at generation k+2. The deepest chain is two, VARIABLE-RUN reaching
\ CHILD-RUN's copy through LBUF:TYPED-VARIABLE-NODE, so a chain still differing
\ at generation 4 does not converge.
\ tools/chain-run-build.f states the exit statuses.

require src/lib/error.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/codesign.f
require src/core/exit-status.f
require src/lib/adt/result.f

package CHAIN-RUN

private

\ An engine build takes 5 minutes at most.
300000 constant BUILD-MS
\ The last generation a chain builds: the deepest copied run word chain plus 2.
4 constant GEN-CAP
DYNAMIC-BUFFER FILES u8

: ARG ( n -- str ) SCRIPT-ARGV$ ;

: NEED-ARGS ( -- )
   SCRIPT-ARGC 5 <> if
      s" chain-run: host gen1 gen2 gen3 TMPDIR required" EXIT-STATUS:USAGE die
   then ;

\ A build that failed; its stderr names the file it was loading. A build past
\ BUILD-MS is killed, and CMD:RUN-RC throws E-PROC-TIMEOUT for it.
: BUILD-FAILED ( CMD:command n -- CMD:command )
   drop
   s" chain-run: hb-build stderr: " type CMD:ERR$ type cr
   E-BUILD-STATUS throw ;

\ The output goes first: generations share two paths, so a build that writes
\ nothing must not pass on an earlier generation's image.
: BUILD-IN ( str str str CMD:command -- CMD:command )
   >r {: host:str out:str tmp:str :} r>
   out FS:EXISTS? if out FS:REMOVE-FILE then
   s" --load" CMD:ARG+
   s" tools/hb-build.f" CMD:ARG+
   s" --" CMD:ARG+
   s" --engine" CMD:ARG+
   s" -o" CMD:ARG+
   out CMD:ARG+
   s" TMPDIR" tmp CMD:ENV+
   s" HABU_UNDER_TEST" host CMD:ENV+
   host BUILD-MS >MS CMD:RUN-RC MATCH result
      ok OF drop ENDOF
      err OF BUILD-FAILED ENDOF
   ;MATCH
   out FS:EXISTS? 0= if E-BUILD-PATH throw then ;

: BUILD ( str str str -- )
   [: BUILD-IN ;] CMD:WITH-COMMAND ;

\ Both files, A's bytes then B's. The byte reserved past them keeps B's start
\ inside the reserve when B is empty.
: READ-FILES ( str str -- str str ) {: a:str b:str :}
   a FS:FILE-SIZE {: as:n :}
   b FS:FILE-SIZE {: bs:n :}
   as bs + 1 + FILES-RESERVE
   a 0 FILES as FS:READ-ALL as <> if E-FS-IO throw then
   b as FILES bs FS:READ-ALL bs <> if E-FS-IO throw then
   0 FILES as >str  as FILES bs >str ;


public

\ Two files hold the same image: CODESIGN:SAME-IMAGE? of their whole bytes.
: SAME-FILES? ( str str -- bool )
   [: READ-FILES CODESIGN:SAME-IMAGE? ;] [: FILES-RELEASE ;] finally ;

private

: REPORT ( n -- )
   s" chain-run: fixpoint at generation " type . cr ;

\ Generation n's path: gen1 for 1, gen2 for an even n, gen3 for an odd one.
: GEN-PATH ( n -- str )
   dup 1 = if drop 1 ARG exit then
   2 mod 0= if 2 ARG else 3 ARG then ;

public

: MAIN ( -- )
   NEED-ARGS
   0 ARG 1 ARG 4 ARG BUILD
   GEN-CAP 1 + 2 ?do
      i 1 - GEN-PATH  i GEN-PATH  4 ARG BUILD
      i 1 - GEN-PATH  i GEN-PATH  SAME-FILES? if i REPORT unloop exit then
   loop
   s" chain-run: no fixpoint by generation " type GEN-CAP . cr
   s" chain-run: the chain does not converge" EXIT-STATUS:FAILURE die ;

;package
