\ Build-only DATA extent checks; runtime images need only layout.f.
require src/core/exit-status.f
require src/habu/boot-cells.f
require src/habu/layout.f
require src/habu/address-cells.f
require src/habu/prof-abi.f
require src/habu/code.f

\ Every claim on DATA states its extent. CLAIMS-ASSERT rejects an overlapping
\ pair at engine build time, naming both, when an engine builder
\ (src/habu/habu1.f, src/habu/kernel-x64.f) loads this file.
\
\ The map holds every claim with a declared extent, the profiler band among
\ them: the top PROF-CNT-BYTES of DATA, as src/habu/prof-abi.f PROF-BAND-AT
\ places it for the global DATA-SIZE. On a macOS host that is not an x86-64
\ build's FIXED-LAYOUT:DATA-SIZE, so kernel-x64.f places the band again through
\ BAND-ASSERT.
\
\ Deliberate aliases are one claim: VVAL-STACK of VSMAX cells, inside which
\ DEF-TKA-CELL and DEF-TKL-CELL live at $250/$258 because they are live only while the virtual stack is empty (the
\ note at CMM-CELL). Separate claims would assert a conflict the engine takes on
\ purpose.
package DATA-CLAIMS
private
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL
EXPORT REASON-ABI:HOLDS-CELL
EXPORT REASON-ABI:LEVELS-CELL

: NO-NAME ( n n -- ) {: off:n len:n :}
   s" E-DATA-CLAIM" REJECTION:OPEN
   s" the CLAIM is missing its display name" REJECTION:EMIT-STR
   s" offset" REJECTION:NOTE  off REJECTION:EMIT-U
   s" length" REJECTION:NOTE  len REJECTION:EMIT-U
   REJECTION:HELP  s" name the claim after `CLAIM`" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

public
\ Each claim is one line, `<offset> <length> CLAIM <display name>`. A claim in
\ TAB is the offset, the length and the name's byte count, then the name,
\ padded to a cell. A claim is named by its byte offset from TAB.
: CLAIM ( n n -- ) {: off len :}
   parse-name {: name:str :}
   name STR:LEN {: u:n :}
   u 0 = if off len NO-NAME then
   off , len , u ,
   u 0 ?do name STR:DATA i + c@ c, loop  align ;
parses: CLAIM 1

create TAB
   DP-CELL                            1 cells                 CLAIM DP-CELL
   HND-CELL                           1 cells                 CLAIM HND-CELL
   LOCN-CELL                          1 cells                 CLAIM LOCN-CELL
   ADDRESS-CELLS:LOCK-CELL            1 cells                 CLAIM ADDRESS-CELLS-LOCK
   BODYLEN-CELL                       1 cells                 CLAIM BODYLEN-CELL
   RBASE-CELL                         1 cells                 CLAIM RBASE-CELL
   CUR-CELL                           1 cells                 CLAIM CUR-CELL
   WIDN-CELL                          1 cells                 CLAIM WIDN-CELL
   HOOK-CELL                          1 cells                 CLAIM HOOK-CELL
   LOOPSP-CELL                        1 cells                 CLAIM LOOPSP-CELL
   TSIG-U-CELL                        1 cells                 CLAIM TSIG-U-CELL
   TCSIG-A-CELL                       1 cells                 CLAIM TCSIG-A-CELL
   TCSIG-U-CELL                       1 cells                 CLAIM TCSIG-U-CELL
   CRSIG-A-CELL                       1 cells                 CLAIM CRSIG-A-CELL
   CRSIG-U-CELL                       1 cells                 CLAIM CRSIG-U-CELL
   PKG-PUB-CELL                       1 cells                 CLAIM PKG-PUB-CELL
   PKG-PRI-CELL                       1 cells                 CLAIM PKG-PRI-CELL
   PKG-PARENT-CELL                    1 cells                 CLAIM PKG-PARENT-CELL
   PKG-REC-CELL                       1 cells                 CLAIM PKG-REC-CELL
   SEAL-NDICT-CELL                    1 cells                 CLAIM SEAL-NDICT-CELL
   TSIG-A-CELL                        1 cells                 CLAIM TSIG-A-CELL
   STACK-ABI:BASE-CELL                1 cells                 CLAIM STACK-ABI-BASE-CELL
   SSCR-CELL                          1 cells                 CLAIM SSCR-CELL
   GTOD-SCRATCH                       2 cells                 CLAIM GTOD-SCRATCH
   VSP-CELL                           1 cells                 CLAIM VSP-CELL
   CREATEP-CELL                       1 cells                 CLAIM CREATEP-CELL
   VVAL-OFF                           VSMAX cells             CLAIM VVAL-STACK
   NCOMP-DISPATCH:COMP-CELL           1 cells                 CLAIM NCOMP-COMP-CELL
   NCOMP-DISPATCH:FIXED-COMP-CELL     1 cells                 CLAIM NCOMP-FIXED-COMP-CELL
   NCOMP-DISPATCH:DECL-CELL           1 cells                 CLAIM NCOMP-DECL-CELL
   NCOMP-DISPATCH:TARGET-DECL-CELL    1 cells                 CLAIM NCOMP-TARGET-DECL-CELL
   NCOMP-DISPATCH:COMP-LATCH-CELL     1 cells                 CLAIM NCOMP-COMP-LATCH-CELL
   LASTC-CELL                         1 cells                 CLAIM LASTC-CELL
   RSP-CELL                           1 cells                 CLAIM RSP-CELL
   EXITH-CELL                         1 cells                 CLAIM EXITH-CELL
   GENIO-ABI:OUT-CELL                 GENIO-ABI:END GENIO-ABI:OUT-CELL -  CLAIM GENIO-ABI
   SIGNAL-ABI:FD-CELL                 3 cells                 CLAIM SIGNAL-ABI-WORDS
   SIGNAL-ABI:STUB-CELL               2 cells                 CLAIM SIGNAL-ABI
   COMMA-RUN-CELL                     1 cells                 CLAIM COMMA-RUN-CELL
   COMMA-END-CELL                     1 cells                 CLAIM COMMA-END-CELL
   COMMA-BASE-CELL                    1 cells                 CLAIM COMMA-BASE-CELL
   BODY-TEXT:BASE-CELL                4 cells                 CLAIM BODY-TEXT
   BODY-ITEMS:BASE-CELL               5 cells                 CLAIM BODY-ITEMS
   CMM-CELL                           1 cells                 CLAIM CMM-CELL
   DOESB-CELL                         1 cells                 CLAIM DOESB-CELL
   TRUSTED-CELL                       1 cells                 CLAIM TRUSTED-CELL
   SRCLOC:PATH-CELL                   1 cells                 CLAIM SRCLOC-PATH
   SRCLOC:PATHLEN-CELL                1 cells                 CLAIM SRCLOC-PATHLEN
   SRCLOC:INB-CELL                    1 cells                 CLAIM SRCLOC-INB
   SRCLOC:OWNED-CELL                  1 cells                 CLAIM SRCLOC-OWNED
   SRCLOC:OWNEDLEN-CELL               1 cells                 CLAIM SRCLOC-OWNEDLEN
   SRCLOC:SOURCE-CELL                 1 cells                 CLAIM SRCLOC-SOURCE
   SRCLOC:READS-CELL                  1 cells                 CLAIM SRCLOC-READS
   SRCLOC:ROOTS-CELL                  1 cells                 CLAIM SRCLOC-ROOTS
   TOKBODY-CELL                       1 cells                 CLAIM TOKBODY-CELL
   TOKLOCN-CELL                       1 cells                 CLAIM TOKLOCN-CELL
   TOKCP-CELL                         1 cells                 CLAIM TOKCP-CELL
   TOKVSP-CELL                        1 cells                 CLAIM TOKVSP-CELL
   PENDTKA-CELL                       1 cells                 CLAIM PENDTKA-CELL
   NCOMP-DISPATCH:DOES-SHADOW-CELL    1 cells                 CLAIM NCOMP-DOES-SHADOW-CELL
   TASK-CHAIN-CELL                    1 cells                 CLAIM TASK-CHAIN-CELL
   HIDX:CLAIMS                        1 cells                 CLAIM HIDX-CLAIMS
   COMPILE-PREFLIGHT-CELL             1 cells                 CLAIM COMPILE-PREFLIGHT-CELL
   THROWS-CELL                        1 cells                 CLAIM THROWS-CELL
   PLACE-STAMP-CELL                   1 cells                 CLAIM PLACE-STAMP-CELL
   CHAIN-N-CELL                       1 cells                 CLAIM CHAIN-N-CELL
   CHAIN-CELL                         CHAIN-SLOTS cells       CLAIM CHAIN-CELL
   STAMP-CELL                         1 cells                 CLAIM STAMP-CELL
   TEXT-STAMP-CELL                    1 cells                 CLAIM TEXT-STAMP-CELL
   TEXT-ORIGIN-CELL                   1 cells                 CLAIM TEXT-ORIGIN-CELL
   HOLDS-CELL                         1 cells                 CLAIM REASON-ABI:HOLDS-CELL
   LEVELS-CELL                        1 cells                 CLAIM REASON-ABI:LEVELS-CELL
   EXIT-HOOK-CELL                     1 cells                 CLAIM EXIT-HOOK-CELL
   EXIT-OWNER-CELL                    1 cells                 CLAIM EXIT-OWNER-CELL
   EXIT-CODE-CELL                     1 cells                 CLAIM EXIT-CODE-CELL
   FLOORREC-CELL                      1 cells                 CLAIM FLOORREC-CELL
   FAULT-MARK-CELL                    1 cells                 CLAIM FAULT-MARK-CELL
   FAULT-THROW-CELL                   1 cells                 CLAIM FAULT-THROW-CELL
   FAULT-ADDRESS-CELL                 1 cells                 CLAIM FAULT-ADDRESS-CELL
   FAULT-AT-CELL                      1 cells                 CLAIM FAULT-AT-CELL
   FAULT-OWNER-CELL                   1 cells                 CLAIM FAULT-OWNER-CELL
   DBASE-CELL                         1 cells                 CLAIM DBASE-CELL
   REJECTION-JSON-CELL                1 cells                 CLAIM REJECTION-JSON-CELL
   REJECTION-SENT-CELL                1 cells                 CLAIM REJECTION-SENT-CELL
   REJECTION-CARRY-A-CELL             1 cells                 CLAIM REJECTION-CARRY-A-CELL
   REJECTION-CARRY-U-CELL             1 cells                 CLAIM REJECTION-CARRY-U-CELL
   REJECTION-ENDED-CELL               1 cells                 CLAIM REJECTION-ENDED-CELL
   MAIN-STACK-TOP-CELL                1 cells                 CLAIM MAIN-STACK-TOP-CELL
   MAIN-THREAD-CELL                   1 cells                 CLAIM MAIN-THREAD-CELL
   CLOSED-FREE-CELL                   1 cells                 CLAIM CLOSED-FREE-CELL
   CODE-END-CELL                      1 cells                 CLAIM CODE-END-CELL
   SHA256-CELL                        1 cells                 CLAIM SHA256-CELL
   PAGE-BYTES-CELL                    1 cells                 CLAIM PAGE-BYTES-CELL
   PRIM-TABLE-CELL                    1 cells                 CLAIM PRIM-TABLE-CELL
   TEXT-SIZE-CELL                     1 cells                 CLAIM TEXT-SIZE-CELL
   START-CELL                         1 cells                 CLAIM CODE:START-CELL
   END-CELL                           1 cells                 CLAIM CODE:END-CELL
   DPHW-CELL                          1 cells                 CLAIM DPHW-CELL
   NDICT-HW-CELL                      1 cells                 CLAIM NDICT-HW-CELL
   DATA-FLOOR-CELL                    1 cells                 CLAIM DATA-FLOOR-CELL
   DEF-OCC:PTR-CELL                   1 cells                 CLAIM DEF-OCC:PTR-CELL
   CAPDEPTH-CELL                      1 cells                 CLAIM CAPDEPTH-CELL
   TOKDEPTH-CELL                      1 cells                 CLAIM TOKDEPTH-CELL
   RAWNEXT-CELL                       1 cells                 CLAIM RAWNEXT-CELL
   TOKRAW-CELL                        1 cells                 CLAIM TOKRAW-CELL
   ARGC-CELL                          1 cells                 CLAIM ARGC-CELL
   ARGV-CELL                          1 cells                 CLAIM ARGV-CELL
   ENVP-CELL                          1 cells                 CLAIM ENVP-CELL
   PROGRAM-FILE-CELL                  1 cells                 CLAIM PROGRAM-FILE-CELL
   PEND-CELL                          1 cells                 CLAIM PEND-CELL
   TKA-CELL                           1 cells                 CLAIM TKA-CELL
   TKL-CELL                           1 cells                 CLAIM TKL-CELL
   TOKENS-CELL                        1 cells                 CLAIM TOKENS-CELL
   INP-CELL                           1 cells                 CLAIM INP-CELL
   INE-CELL                           1 cells                 CLAIM INE-CELL
   BPTRAMP-CELL                       1 cells                 CLAIM BPTRAMP-CELL
   ADDRESS-CELLS:INDEX-CELL           1 cells                 CLAIM ADDRESS-CELLS-INDEX
   BPTAB-OFF                          EVALD-CELL BPTAB-OFF -  CLAIM BPTAB
   EVALD-CELL                         1 cells                 CLAIM EVALD-CELL
   BPWBASE-CELL                       1 cells                 CLAIM BPWBASE-CELL
   BPWN-CELL                          1 cells                 CLAIM BPWN-CELL
   ENGINE-MAIN:XT-CELL                1 cells                 CLAIM ENGINE-MAIN-XT-CELL
   NCOMP-DISPATCH:CALLBACK-STUB-CELL  1 cells                 CLAIM NCOMP-DISPATCH:CALLBACK-STUB-CELL
   NCOMP-DISPATCH:CALLBACK-ENTRY-CELL  1 cells                 CLAIM NCOMP-DISPATCH:CALLBACK-ENTRY-CELL
   POINTER-STORAGE:DATUM-CELL         1 cells                 CLAIM DATUM-CELL
   NCOMP-DISPATCH:BODY-HOOK-CELL      1 cells                 CLAIM NCOMP-DISPATCH:BODY-HOOK-CELL
   PROVIDED-XT:EVALUATE-CELL          1 cells                 CLAIM PROVIDED-XT-EVALUATE-CELL
   PROVIDED-XT:EVALUATE-CLOSED-CELL   1 cells                 CLAIM PROVIDED-XT-EVALUATE-CLOSED-CELL
   PROVIDED-XT:EVALUATE-RANGE-CELL    1 cells                 CLAIM PROVIDED-XT-EVALUATE-RANGE-CELL
   PROVIDED-XT:POLICY-ADMIT-CELL      1 cells                 CLAIM PROVIDED-XT-POLICY-ADMIT-CELL
   PROVIDED-XT:POLICY-SEAL-CELL       1 cells                 CLAIM PROVIDED-XT-POLICY-SEAL-CELL
   PROVIDED-XT:COMPILE-CELL           1 cells                 CLAIM PROVIDED-XT-COMPILE-CELL
   PROVIDED-XT:END-CELL               1 cells                 CLAIM PROVIDED-XT-END-CELL
   PROVIDED-XT:LITERAL-CELL           1 cells                 CLAIM PROVIDED-XT-LITERAL-CELL
   PROVIDED-XT:SAMPLE-CELL            1 cells                 CLAIM PROVIDED-XT-SAMPLE-CELL
   PROVIDED-XT:LIMIT-CELL             1 cells                 CLAIM PROVIDED-XT-LIMIT-CELL
   PROVIDED-XT:REWIND-CELL            1 cells                 CLAIM PROVIDED-XT-REWIND-CELL
   PROVIDED-XT:MEMORY-CELL            1 cells                 CLAIM PROVIDED-XT-MEMORY-CELL
   HALT-UNWIND-CELL                   1 cells                 CLAIM HALT-UNWIND-CELL
   FFI-ABI:START                      FFI-ABI:BYTES           CLAIM FFI-ABI
   TASK-TCB-CELL                      1 cells                 CLAIM TASK-TCB-CELL
   TASKS-LIVE-CELL                    1 cells                 CLAIM TASKS-LIVE-CELL
   HIDXP-CELL                         1 cells                 CLAIM HIDXP-CELL
   BLOCK-HEAP-ABI:RECORDS-CELL        1 cells                 CLAIM BLOCK-HEAP-RECORDS-CELL
   BLOCK-HEAP-ABI:HEAP-OFF            1 cells                 CLAIM BLOCK-HEAP-OWN-CELL
   BLOCK-HEAP-ABI:LAST-OFF            1 cells                 CLAIM BLOCK-HEAP-LAST-CELL
   REMAP-LOCK-CELL                    1 cells                 CLAIM REMAP-LOCK-CELL
   USER-BAND:AREA-CELL                1 cells                 CLAIM USER-AREA-CELL
   UNCGH-CELL                         1 cells                 CLAIM UNCGH-CELL
   CB-XDS                             CB-BAND-BYTES           CLAIM CALLBACK-BAND
   CB-TLS-GET                         2 cells                 CLAIM CALLBACK-TLS
   APP-ENTRY:XT-CELL                  1 cells                 CLAIM APP-ENTRY-XT-CELL
   REGION-ALIAS:DELTA-CELL            1 cells                 CLAIM REGION-ALIAS-DELTA
   EVAL-TOP-CELL                      1 cells                 CLAIM EVAL-TOP-CELL
   BOOT:HEAP-START-CELL               1 cells                 CLAIM BOOT-HEAP-START
   BOOT:DP-FLOOR-CELL                 1 cells                 CLAIM BOOT-DP-FLOOR
   BOOT:DP-CEILING-CELL               1 cells                 CLAIM BOOT-DP-CEILING
   BOOT:GLOBAL-WL-CELL                1 cells                 CLAIM BOOT-GLOBAL-WL
   BOOT:NAMESPACE-WL-CELL             1 cells                 CLAIM BOOT-NAMESPACE-WL
   BOOT:TYPES-WL-CELL                 1 cells                 CLAIM BOOT-TYPES-WL
   BOOT:IMAGE-BASE-CELL               1 cells                 CLAIM BOOT-IMAGE-BASE
   STACK-ABI:CAP-CELL                 1 cells                 CLAIM STACK-ABI-CAP
   STACK-ABI:RETURN-BASE-CELL         1 cells                 CLAIM STACK-ABI-RETURN-BASE
   STACK-ABI:LOOP-BASE-CELL           1 cells                 CLAIM STACK-ABI-LOOP-BASE
   USER-BAND:START                    USER-BAND:END USER-BAND:START -  CLAIM USER-BAND
   MEM-ABI:START                      MEM-ABI:BYTES           CLAIM MEM-ABI
   FS-ABI:START                       FS-ABI:BYTES            CLAIM FS-ABI
   REASON-ABI:START                   REASON-ABI:BYTES        CLAIM REASON-ABI
   OS-TASK-ABI:START                  OS-TASK-ABI:BYTES       CLAIM OS-TASK-ABI
   BLOCK-HEAP-ABI:START               BLOCK-HEAP-ABI:BYTES    CLAIM BLOCK-HEAP-ABI
   ARENA-SPARE-CELL                   1 cells                 CLAIM ARENA-SPARE-CELL
   FMT-ABI:START                      FMT-ABI:BYTES           CLAIM FMT-ABI
   STRING-ABI:START                   STRING-ABI:BYTES        CLAIM STRING-ABI
   PD-TABLE-OFF                       PD-TABLE-END PD-TABLE-OFF -  CLAIM PD-TABLE
   USE-BAND-OFF                       USE-BAND-END USE-BAND-OFF -  CLAIM USE-BAND
   USER-BAND:NEXT-CELL                1 cells                 CLAIM USER-NEXT-CELL
   RELOC:XTCELL-N-CELL           RELOC:XTCELL-END RELOC:XTCELL-N-CELL -  CLAIM XTCELL
   REPLAY-SCOPE:LATCH                 REPLAY-SCOPE:END REPLAY-SCOPE:LATCH -  CLAIM REPLAY-SCOPE
   DICT-CHANGES-CELL                  1 cells                 CLAIM DICT-CHANGES-CELL
   ENCLOSING:PUB                      ENCLOSING:END ENCLOSING:PUB -  CLAIM ENCLOSING
   REPLAY-SCOPE:ENCLOSING             ENCLOSING:END ENCLOSING:PUB -  CLAIM REPLAY-SCOPE:ENCLOSING
   REPLAY-SCOPE:PEND                  1 cells                 CLAIM REPLAY-SCOPE:PEND
   REPLAY-SCOPE:PEND-REC              DREC                    CLAIM REPLAY-SCOPE:PEND-REC
   POLICY-NDICT-CELL                  1 cells                 CLAIM POLICY-NDICT-CELL
   POLICY-ADMITTED-CELL               1 cells                 CLAIM POLICY-ADMITTED-CELL
   POLICY-REQUIRE-CELL                1 cells                 CLAIM POLICY-REQUIRE-CELL
   CLAUSE-CELL                        1 cells                 CLAIM CLAUSE-CELL
   PKG-OUTSIDE-CELL                   1 cells                 CLAIM PKG-OUTSIDE-CELL
   SECTION-CELL                       1 cells                 CLAIM SECTION-CELL
   \ The profiler band stays the last claim, where BAND-ASSERT places it again.
   0 DATA-SIZE PROF-ABI:PROF-BAND-AT  PROF-CNT-BYTES          CLAIM PROF-BAND
   0 ,  0 ,  0 ,

: CLAIM-OFF ( n -- n )
   TAB + @ ;

: CLAIM-LEN ( n -- n )
   TAB + 1 cells + @ ;

: NAME-AT ( n -- str ) {: off :}
   TAB off + 3 cells +  TAB off + 2 cells + @ >str ;

private
: NEXT-CLAIM ( n -- n ) {: off :}
   TAB off + 2 cells + @  1 cells 1- +  1 cells / cells
   off 3 cells + + ;

: END-CLAIM? ( n -- bool )
   CLAIM-LEN 0 = ;

: LAST-CLAIM ( -- n )
   0 begin dup NEXT-CLAIM END-CLAIM? 0= while NEXT-CLAIM repeat ;

: EXTENT ( n -- ) {: off :}
   off NAME-AT REJECTION:NOTE
   s" offset " REJECTION:EMIT-STR  off CLAIM-OFF REJECTION:EMIT-U
   s" , length " REJECTION:EMIT-STR  off CLAIM-LEN REJECTION:EMIT-U ;

public
\ Half-open [off, off+len) intersection. A zero-length claim cannot exist: the
\ walk stops on one, so a claim declared with no extent ends the table early
\ instead of being silently skipped - which is why every claim states `1 cells`
\ rather than nothing.
: OVERLAP? ( n n -- bool ) {: a b :}
   a CLAIM-OFF b CLAIM-OFF b CLAIM-LEN + < 
   b CLAIM-OFF a CLAIM-OFF a CLAIM-LEN + < and ;

: OVERLAP-REJECT ( n n -- ) {: a b :}
   s" E-DATA-CLAIM" REJECTION:OPEN
   s" the DATA claims `" REJECTION:EMIT-STR  a NAME-AT REJECTION:EMIT-STR
   s" ` and `" REJECTION:EMIT-STR  b NAME-AT REJECTION:EMIT-STR
   s" ` overlap" REJECTION:EMIT-STR
   a EXTENT  b EXTENT
   REJECTION:HELP
   s" move one so the extents do not overlap" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: CLAIMS-ASSERT ( -- )
   0 begin dup END-CLAIM? 0= while
      dup NEXT-CLAIM begin dup END-CLAIM? 0= while
         2dup OVERLAP? if 2dup OVERLAP-REJECT then
         NEXT-CLAIM
      repeat drop
      NEXT-CLAIM
   repeat drop ;

LAST-CLAIM constant PROF-CLAIM

\ The last claim is the band PROF-BAND-AT placed for the global DATA-SIZE; a
\ claim added after it would be the one BAND-ASSERT moves instead.
: PROF-CLAIM-ASSERT ( -- )
   PROF-CLAIM CLAIM-OFF 0 DATA-SIZE PROF-ABI:PROF-BAND-AT <> if
      s" E-DATA-CLAIM" REJECTION:OPEN
      s" the last claim is not `PROF-BAND`" REJECTION:EMIT-STR
      PROF-CLAIM EXTENT
      REJECTION:HELP  s" keep `PROF-BAND` the last claim" REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then ;
PROF-CLAIM-ASSERT

\ Place the profiler band for a target whose DATA is n bytes and check the
\ table again, for a build whose target's DATA-SIZE is not the global one.
: BAND-ASSERT ( n -- )
   {: size :}
   0 size PROF-ABI:PROF-BAND-AT  TAB PROF-CLAIM + !
   CLAIMS-ASSERT ;

CLAIMS-ASSERT
;package
