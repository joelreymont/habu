\ diag-position-test.f - a rejection's record locates its token in the file it
\ stands in, with LF ending a line; one in a required file names and locates
\ there. A check is `hb --check --json`, which loads the program and reads on
\ past a rejected definition. Programs run on HABU_UNDER_TEST when set, else on
\ this engine.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/runner.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/json.f
require tools/gate-json-assert-core.f
require src/lib/json/value.f
require src/lib/json/read.f
require src/lib/ffi-abi.f
require src/lib/time.f

package DIAG-POSITION-TEST

PATH-CAP 1+ 4 * constant CAP
\ bytes: a fixture holds a value record one field too deep, 6 bytes a field
EFFECT-DEPTH-MAX 1 + 6 * 64 + CAP max constant FX-CAP

create FX FX-CAP allot
create EMPTY 1 allot
create BASE PATH-CAP allot
create FX-P CAP allot
create DEP-P PATH-CAP allot
create DIR-P PATH-CAP allot
create CANON FS:PATHZ-CAP allot
4200 constant LONG-NAME-BYTES
create LONG-NAME LONG-NAME-BYTES allot

variable BASE-U
variable FX-U
variable FX-PU
variable DEP-PU
variable RC

PROCESS-SYMBOLS
FUNCTION: MKFIFO-CALL mkfifo ( ^u8 n -- i32 ) ;FUNCTION

: BASE$ ( -- str )
   BASE BASE-U @ >str ;

: FX$ ( -- str )
   FX FX-U @ >str ;

: FX-PATH$ ( -- str )
   FX-P FX-PU @ >str ;

: DEP-PATH$ ( -- str )
   DEP-P DEP-PU @ >str ;

: ROOT! ( -- )
   FS:CLEANUP-RESET
   s" habu-diag-position" FS:MKTEMP-DIR SOURCE-ROOT:CANONICAL drop
   {: root:str :}
   root STR:DATA BASE root STR:LEN BYTE-COPY
   root STR:LEN BASE-U !
   BASE$ FS:CLEANUP-TREE+ ;

: LF+ ( -- ) 10 SB-APPEND-C ;
: CR+ ( -- ) 13 SB-APPEND-C ;
: TAB+ ( -- ) 9 SB-APPEND-C ;

\ Writes the string builder's text as fixture NAME and keeps a copy for the
\ packets' byte spans.
: FIXTURE! ( str -- )
   {: name:str :}
   BASE$ name FX-P FS:JOIN-PATH FX-PU !
   SB$
   {: text:str :}
   text STR:LEN FX-CAP > IF E-STR-CAPACITY throw THEN
   text STR:DATA FX text STR:LEN BYTE-COPY
   text STR:LEN FX-U !
   FX-PATH$ FX$ FS:WRITE-ALL ;

\ PATH with every link resolved: the checker names a required file so.
: CANON$ ( str -- str )
   FS:>PATHZ CANON FS:PATHZ-CAP SPAN:MAKE realpath {: n:n :}
   n 0 <= IF E-FS-PATH throw THEN
   CANON n >str ;

\ The fixture becomes the required file later packets name.
: DEP! ( -- )
   FX-PATH$ CANON$ {: path:str :}
   path STR:DATA DEP-P path STR:LEN BYTE-COPY
   path STR:LEN DEP-PU ! ;

: STORE! ( str len len PROCESS:ending -- )
   {: src:str outu:len erru:len oc :}
   outu LEN>N GT-OUT-U !
   erru LEN>N GT-ERR-U !
   oc MATCH PROCESS:ending
     exited OF RC ! ENDOF
     signaled OF drop -1 RC ! ENDOF
     timeout OF src GT-OUT$ GT-ERR$ T-TIMED-OUT ENDOF
   ;MATCH ;

\ hb, run on the arguments added and IN as its stdin, exits WANT.
: STREAMED ( str n -- )
   {: in:str want:n :}
   FX-PATH$
   PROC-ENV-RESET PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$  in  [: GT-OUT-ROOM ;] [: GT-ERR-ROOM ;]
   TIME:FOREVER RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME
   STORE!
   RC @ want T= ;

\ STREAMED, with TEXT in its stderr, or with an empty stderr when TEXT is empty.
: PIPED ( str str n -- )
   {: in:str text:str want:n :}
   in want STREAMED
   text STR:LEN 0= IF GT-ERR-U @ 0 T= EXIT THEN
   GT-ERR$ text STR:CONTAINS? TTRUE ;

: LAUNCHED ( str n -- )
   {: text:str want:n :}
   EMPTY 0 >str text want PIPED ;

: LOADED ( str n -- )
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+
   FX-PATH$ PROC-ARGV+
   LAUNCHED ;

\ The load exits RC after its record for CODE, placed at AT after the fixture's
\ path (`:line:column`, or nothing for a record with no place).
: LOADED-AT ( str str n -- )
   {: c:str at:str rc:n :}
   SB-RESET s" error[" SB-APPEND c SB-APPEND s" ]" SB-APPEND
   SB$ rc LOADED
   SB-RESET s" --> " SB-APPEND FX-PATH$ SB-APPEND at SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

\ The arguments start a check, whose records are JSON.
: CHECK-ARGV ( -- )
   PROC-ARGV-RESET  s" --check" PROC-ARGV+  s" --json" PROC-ARGV+ ;

\ Leaves out of the lines the facts a check writes beside its records.
: RECORDS-KEPT ( -- )
   0 GJA-LINE# @ 0 ?do
      i GJA-LINE$ {: line:str :}
      line S\" {\"fact\":" STR:STARTS-WITH? 0= IF line over GJA-LINE! 1+ THEN
   loop GJA-LINE# ! ;

\ The check of the arguments added, with IN as its stdin, exits WANT; its
\ records are split for FIELD=.
: CHECKED ( str n -- )
   STREAMED  GT-ERR$ GJA-SPLIT-LINES  RECORDS-KEPT ;

: CHECK-EXIT ( n -- )
   {: want:n :}
   CHECK-ARGV  FX-PATH$ PROC-ARGV+
   EMPTY 0 >str want CHECKED ;

\ The check accepts the fixture and writes no record.
: CERTIFIED ( -- )
   0 CHECK-EXIT
   GJA-LINE# @ 0<> IF GT-ERR$ type THEN
   GJA-LINE# @ 0 T= ;

: FIELD-MISSING ( str -- )
   {: key:str :}
   T-NEXT
   T-FAIL
   s" assert: missing JSON field " type key type cr ;

: FIELD-NOT ( str str -- )
   {: key:str kind:str :}
   T-NEXT
   T-FAIL
   s" assert: JSON field " type key type s"  is not " type kind type cr ;

: STR-FIELD= ( JSON:value str str -- )
   {: root:JSON:value key:str want:str :}
   root key GJA-FIELD? 0= IF drop key FIELD-MISSING EXIT THEN
   {: v:JSON:value :}
   v JSON:STRING? 0= IF key s" a string" FIELD-NOT EXIT THEN
   v GJA-STRING$ want T$= ;

: INT-FIELD= ( JSON:value str n -- )
   {: root:JSON:value key:str want:n :}
   root key GJA-FIELD? 0= IF drop key FIELD-MISSING EXIT THEN
   {: v:JSON:value :}
   v JSON:INTEGER? 0= IF key s" an integer" FIELD-NOT EXIT THEN
   v JSON:>N want T= ;

: FIELD-ABSENT ( JSON:value str -- )
   {: root:JSON:value key:str :}
   root key GJA-FIELD? 0= IF drop T-NEXT EXIT THEN
   drop
   T-NEXT
   T-FAIL
   s" assert: unexpected JSON field " type key type cr ;

: FIELD= ( n str str -- )
   {: k:n key:str want:str :}
   GJA-LINE# @ k > dup TTRUE 0= IF EXIT THEN
   k GJA-LINE$ GJA-PARSE key want STR-FIELD= ;

\ Leaves out of the records the one that counts them, E-CHECK-REJECTED, which
\ ends a check unless the rejection's own throw did.
: COUNTED ( -- )
   GJA-LINE# @ 1 - {: k:n :}
   k 0 < IF EXIT THEN
   k GJA-LINE$ GJA-PARSE s" code" GJA-REQ s" E-CHECK-REJECTED" JSON:STRING= IF
      k GJA-LINE# !
   THEN ;

: CHECK ( -- )
   70 CHECK-EXIT COUNTED ;

: FIELD-HAS ( n str str -- )
   {: k:n key:str want:str :}
   GJA-LINE# @ k > dup TTRUE 0= IF EXIT THEN
   k GJA-LINE$ GJA-PARSE key GJA-FIELD? 0= IF drop key FIELD-MISSING EXIT THEN
   {: v:JSON:value :}
   v JSON:STRING? 0= IF key s" a string" FIELD-NOT EXIT THEN
   v GJA-STRING$ want STR:CONTAINS? TTRUE ;

: NOTE= ( n str str -- )
   {: k:n key:str want:str :}
   GJA-LINE# @ k > dup TTRUE 0= IF EXIT THEN
   k GJA-LINE$ GJA-PARSE s" notes" GJA-FIELD? 0= IF drop s" notes" FIELD-MISSING EXIT THEN
   key want STR-FIELD= ;

: NOTE-ABSENT ( n str -- )
   {: k:n key:str :}
   GJA-LINE# @ k > dup TTRUE 0= IF EXIT THEN
   k GJA-LINE$ GJA-PARSE s" notes" GJA-FIELD? 0= IF drop s" notes" FIELD-MISSING EXIT THEN
   key FIELD-ABSENT ;

: PLACED-IN ( n str n n n n str -- )
   {: k:n sp:str line:n col:n bs:n be:n path:str :}
   GJA-LINE# @ k > dup TTRUE 0= IF EXIT THEN
   k GJA-LINE$ GJA-PARSE
   {: root:JSON:value :}
   root s" file" path STR-FIELD=
   root s" line" line INT-FIELD=
   root s" column" col INT-FIELD=
   root s" byte_start" bs INT-FIELD=
   root s" byte_end" be INT-FIELD= ;

: AT-IN ( n str n n n n str -- )
   {: k:n tok:str line:n col:n bs:n be:n path:str :}
   k tok line col bs be path PLACED-IN
   k s" token" tok FIELD= ;

: AT ( n str n n n n -- )
   FX-PATH$ AT-IN ;

: DEP-AT ( n str n n n n -- )
   DEP-PATH$ AT-IN ;

: TEST-LINES ( -- )
   s" a body on the line after its name" T-LABEL
   SB-RESET
   s" : H5 ( n -- n )" SB-APPEND LF+
   s"    drop ;" SB-APPEND LF+
   s" lines.f" FIXTURE!
   CHECK
   0 s" drop" 2 4 19 23 AT ;

: TEST-TAB ( -- )
   s" a tab counts one column" T-LABEL
   SB-RESET
   s" : T1 ( n -- n )" SB-APPEND LF+
   TAB+ s"   drop ;" SB-APPEND LF+
   s" tab.f" FIXTURE!
   CHECK
   0 s" drop" 2 4 19 23 AT ;

: TEST-CRLF ( -- )
   s" CR LF ends a line at its LF" T-LABEL
   SB-RESET
   s" : C1 ( n -- n )" SB-APPEND CR+ LF+
   s"    drop ;" SB-APPEND CR+ LF+
   s" crlf.f" FIXTURE!
   CHECK
   0 s" drop" 2 4 20 24 AT ;

: TEST-SPACES ( -- )
   s" runs of spaces between tokens" T-LABEL
   SB-RESET
   s" :   W1    ( -- )      1     NOPE-W1   drop ;" SB-APPEND LF+
   s" spaces.f" FIXTURE!
   CHECK
   0 s" NOPE-W1" 1 29 28 35 AT ;

: TEST-COMMENTS ( -- )
   s" paren and backslash comments in the body" T-LABEL
   SB-RESET
   s" : K1 ( n -- n ) ( a comment ) " SB-APPEND
   92 SB-APPEND-C s"  line comment" SB-APPEND LF+
   s"   1 + " SB-APPEND 92 SB-APPEND-C s"  another" SB-APPEND LF+
   s"   ( more ) NOPE-K1 ;" SB-APPEND LF+
   s" comments.f" FIXTURE!
   CHECK
   0 s" NOPE-K1" 3 12 72 79 AT ;

: TEST-STRING ( -- )
   s" a string with runs of spaces before the token" T-LABEL
   SB-RESET
   s" : Q1 ( -- ) s" SB-APPEND 34 SB-APPEND-C
   s"   two  spaces " SB-APPEND 34 SB-APPEND-C s"  2drop" SB-APPEND LF+
   s"    NOPE-Q1 ;" SB-APPEND LF+
   s" string.f" FIXTURE!
   CHECK
   0 s" NOPE-Q1" 2 4 39 46 AT ;

: TEST-EMOJI-STRING ( -- )
   s" a multibyte character inside a string" T-LABEL
   SB-RESET
   s" : H4 ( n -- n ) s" SB-APPEND 34 SB-APPEND-C
   s"  " SB-APPEND $F0 SB-APPEND-C $9F SB-APPEND-C $98 SB-APPEND-C $80 SB-APPEND-C
   34 SB-APPEND-C s"  2drop drop ;" SB-APPEND LF+
   s" emoji.f" FIXTURE!
   CHECK
   0 s" drop" 1 32 31 35 AT ;

\ Line 1 is a comment holding two- and four-byte characters; line 2 has a
\ two-byte character in a string and in the rejected token itself.
: TEST-UTF8 ( -- )
   s" multibyte characters before and inside the token" T-LABEL
   SB-RESET
   92 SB-APPEND-C s"  caf" SB-APPEND $C3 SB-APPEND-C $A9 SB-APPEND-C
   s"  " SB-APPEND $F0 SB-APPEND-C $9F SB-APPEND-C $98 SB-APPEND-C $80 SB-APPEND-C LF+
   s" : U8 ( -- ) s" SB-APPEND 34 SB-APPEND-C
   s"  " SB-APPEND $C3 SB-APPEND-C $A9 SB-APPEND-C s" t" SB-APPEND
   $C3 SB-APPEND-C $A9 SB-APPEND-C 34 SB-APPEND-C
   s"  2drop NOPE-" SB-APPEND $C3 SB-APPEND-C $A9 SB-APPEND-C s"  ;" SB-APPEND LF+
   s" utf8.f" FIXTURE!
   CHECK
   SB-RESET s" NOPE-" SB-APPEND $C3 SB-APPEND-C $A9 SB-APPEND-C
   0 SB$ 2 29 41 48 AT ;

: TEST-PAREN-EMOJI ( -- )
   s" a multibyte character in a comment before the name" T-LABEL
   SB-RESET
   s" ( " SB-APPEND $F0 SB-APPEND-C $9F SB-APPEND-C $98 SB-APPEND-C $80 SB-APPEND-C
   s"  ) : H ( n -- n ) drop ;" SB-APPEND LF+
   s" paren-emoji.f" FIXTURE!
   CHECK
   0 s" drop" 1 25 24 28 AT ;

: TEST-SIGNATURE-LINE ( -- )
   s" a signature on the line after its name" T-LABEL
   SB-RESET
   s" : S3" SB-APPEND LF+
   s"    ( n -- mystery ) ;" SB-APPEND LF+
   s" signature.f" FIXTURE!
   CHECK
   0 s" mystery" 2 11 15 22 AT ;

: TEST-LATER ( -- )
   s" a definition after two that certify" T-LABEL
   SB-RESET
   s" : OK1 ( n -- n ) 1 + ;" SB-APPEND LF+ LF+
   s" : OK2 ( n -- n )" SB-APPEND LF+
   s"    2 * ;" SB-APPEND LF+
   s" : LATE ( -- )" SB-APPEND LF+
   s"    s" SB-APPEND 34 SB-APPEND-C s"  a b" SB-APPEND 34 SB-APPEND-C
   s"  2drop" SB-APPEND LF+
   s"    NOPE-LATE ;" SB-APPEND LF+
   s" later.f" FIXTURE!
   CHECK
   0 s" NOPE-LATE" 7 4 84 93 AT ;

\ Record 0 of the last check is a top-level rejection CODE, placed at its
\ token in the file that holds it as a definition's is.
: TOP-AT ( str str n n n n str -- )
   {: c:str tok:str line:n col:n bs:n be:n path:str :}
   0 s" code" c FIELD=
   0 tok line col bs be path AT-IN ;

: TEST-TOP-LINE ( -- )
   s" a top-level rejection after a definition is placed at its token" T-LABEL
   SB-RESET
   s" variable V" SB-APPEND LF+
   s" : F ( -- ) ;" SB-APPEND LF+ LF+ LF+
   s" here V !" SB-APPEND LF+
   s" top-line.f" FIXTURE!
   CHECK
   s" E-RAW-CELL-PTR" s" !" 5 8 33 34 FX-PATH$ TOP-AT ;

\ A top-level rejection in a file the subject requires names the required file
\ and its own place.
: TEST-TOP-DEP ( -- )
   s" a top-level rejection in a required file names that file" T-LABEL
   SB-RESET
   s" variable DV" SB-APPEND LF+
   s" 1 drop" SB-APPEND LF+ LF+ LF+ LF+ LF+
   s" here DV !" SB-APPEND LF+
   s" top-dep.f" FIXTURE!
   DEP!
   SB-RESET
   s" require top-dep.f" SB-APPEND LF+
   s" : F ( -- ) ;" SB-APPEND LF+
   s" top-subject.f" FIXTURE!
   CHECK
   s" E-RAW-CELL-PTR" s" !" 7 9 31 32 DEP-PATH$ TOP-AT ;

: TEST-TOP-MISMATCH ( -- )
   s" a top-level mismatch has a null word" T-LABEL
   SB-RESET
   s" 1 0= 1 +" SB-APPEND LF+
   s" top-mismatch.f" FIXTURE!
   CHECK
   s" E-MISMATCH" s" +" 1 8 7 8 FX-PATH$ TOP-AT ;

: TEST-TOP-PRIVATE ( -- )
   s" a top-level call of a primitive whose entries are private is undefined" T-LABEL
   SB-RESET
   s" 0 execute-floor drop" SB-APPEND LF+
   s" top-private.f" FIXTURE!
   CHECK
   s" E-UNDEFINED" s" execute-floor" 1 3 2 15
   FX-PATH$ TOP-AT
   0 s" message" s" cannot find word `execute-floor`" FIELD= ;

: TEST-TOP-PRIVATE-TICK ( -- )
   s" a top-level tick of a primitive whose entries are private is undefined" T-LABEL
   SB-RESET
   s" ' patch32 drop" SB-APPEND LF+
   s" top-private-tick.f" FIXTURE!
   CHECK
   s" E-UNDEFINED" s" patch32" 1 3 2 9
   FX-PATH$ TOP-AT ;

: SHADOW-FIXTURE ( str str -- )
   {: decl:str body:str :}
   SB-RESET
   s" package P" SB-APPEND LF+
   s" public" SB-APPEND LF+
   decl SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   decl SB-APPEND LF+
   s" using P" SB-APPEND LF+
   s" : USE-IT ( -- )" SB-APPEND LF+
   body SB-APPEND LF+
   s" ;using" SB-APPEND LF+ ;

\ The checker resolves the token's lowercase fold; the packet names the file's
\ spelling where it lies.
: TEST-SHADOW ( -- )
   s" a bare name a global and a used public share" T-LABEL
   s" : SHADE ( -- ) ;" s"    SHADE ;" SHADOW-FIXTURE
   s" shadow.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" SHADE" 8 4 87 92 AT ;

\ `[']` and `is` read their target themselves, past the body walk's own token.
: TEST-TICK-SHADOW ( -- )
   s" that name as a ['] target" T-LABEL
   s" : SHADE ( -- ) ;" s"    ['] SHADE drop ;" SHADOW-FIXTURE
   s" tick-shadow.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" SHADE" 8 8 91 96 AT ;

: TEST-IS-SHADOW ( -- )
   s" that name as an is target" T-LABEL
   s" defer SHADE ( -- )" s"    [: ;] is SHADE ;" SHADOW-FIXTURE
   s" is-shadow.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" SHADE" 8 13 100 105 AT ;

\ A public F beside a private F: the rejection names the private section, at the
\ public definition's name.
: TEST-SHADOWED-TWIN ( -- )
   s" a public of a private word's name" T-LABEL
   SB-RESET
   s" package SAT-A" SB-APPEND LF+
   s" : F ( n n -- n ) + ;" SB-APPEND LF+
   s" public" SB-APPEND LF+ LF+
   s" :   F ( n -- n )" SB-APPEND LF+
   s"    1 + ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" shadowed.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" code" s" E-DUPLICATE-DEFINITION" FIELD=
   0 s" message" s" `F` is already defined in this package's private section" FIELD=
   0 s" F" 5 5 47 48 AT ;

\ A sumtype of open width is one term on the row and two cells of the frame:
\ the -rot that reads one cell below it reaches under the declared inputs. The
\ inferred effect ends in the row -rot met, over the declared inputs.
: TEST-WIDE-ROT-UNDERFLOW ( -- )
   s" a -rot over a sumtype of open width that reaches under its inputs" T-LABEL
   SB-RESET
   s" SUMTYPE wrot<a,b>" SB-APPEND LF+
   s"   VARIANT ok  a ;VARIANT" SB-APPEND LF+
   s"   VARIANT err b ;VARIANT" SB-APPEND LF+
   s" ;SUMTYPE" SB-APPEND LF+
   s" : WROT-SAME ( a a -- a ) drop ;" SB-APPEND LF+
   s" : WROT-T ( n n -- ) WROT:OK -rot WROT-SAME ;" SB-APPEND LF+
   s" wide-rot.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" code" s" E-INPUT-UNDERFLOW" FIELD=
   0 s" message" s" (needs 4, has 3)" FIELD-HAS
   0 s" inferred" s" n n -- n wrot<n,a>" NOTE=
   0 s" -rot" 6 29 137 141 AT ;

\ A retired loader word is undefined, and its record follows the records before
\ it.
: TEST-ALL-ORDER ( -- )
   s" an undefined word, then a retired loader word" T-LABEL
   SB-RESET
   s" : RT-ONE ( -- ) nosuchword ;" SB-APPEND LF+
   s" undefine required" SB-APPEND LF+
   S\" s\" absent.f\" required" SB-APPEND LF+
   s" all-retire.f" FIXTURE!
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-UNDEFINED" FIELD=
   0 s" nosuchword" 1 17 16 26 AT
   1 s" code" s" E-UNDEFINED" FIELD=
   1 s" required" 3 14 60 68 AT ;

\ WIDE's inferred effect holds a stale cell, which no effect text can say: the
\ checker certifies it and warns once, at its name, that the effect is not
\ recorded.
: TEST-NOT-RECORDED ( -- )
   s" an inferred effect not recorded" T-LABEL
   SB-RESET
   s" defer V-T ( -- n )" SB-APPEND LF+
   s" :   WIDE [: V-T ;] catch ;" SB-APPEND LF+
   s" not-recorded.f" FIXTURE!
   0 CHECK-EXIT
   GJA-LINE# @ 1 T=
   0 s" code" s" W-EFFECT-NOT-RECORDED" FIELD=
   0 s" message" s" `WIDE`" FIELD-HAS
   0 s" WIDE" 2 5 23 27 AT ;

\ A stored type reads on across lines while a `<` or `[` is open.
: TEST-STORED-SPAN ( -- )
   s" a stored type spelled across lines" T-LABEL
   SB-RESET
   s" NEWTYPE span-pair option<" SB-APPEND LF+
   s"   n>" SB-APPEND LF+
   s" TYPED-VARIABLE SPAN-SLOT [ n --" SB-APPEND LF+
   s"   n ]" SB-APPEND LF+
   s" stored-span.f" FIXTURE!
   CERTIFIED ;

\ The rejection's notes: an immediate in a body has the effect ( -- ), and
\ this one's is ( n -- ).
: IMM-EFFECT-NOTES ( -- )
   0 s" expected" s" ( -- )" NOTE=
   0 s" found" s" ( n -- )" NOTE= ;

\ A body that calls a source word made immediate is rejected at the call.
: TEST-SOURCE-IMMEDIATE ( -- )
   s" a source word made immediate" T-LABEL
   SB-RESET
   s" : W1 ( n -- ) drop ; immediate" SB-APPEND LF+
   s" : USE ( -- n ) W1 73 ;" SB-APPEND LF+
   s" source-immediate.f" FIXTURE!
   CHECK
   0 s" code" s" E-UNMODELED-IMMEDIATE" FIELD=
   0 s" W1" 2 16 46 48 AT
   IMM-EFFECT-NOTES
   \ An `immediate` after a SUMTYPE marks nothing: W0 stays an ordinary call.
   s" an immediate after a SUMTYPE" T-LABEL
   SB-RESET
   s" : W0 ( -- ) ;" SB-APPEND LF+
   s" SUMTYPE fold VARIANT plain ;VARIANT ;SUMTYPE" SB-APPEND LF+
   s" immediate" SB-APPEND LF+
   s" : USE ( -- n ) W0 73 ;" SB-APPEND LF+
   s" sum-immediate.f" FIXTURE!
   CERTIFIED
   \ An `immediate` after `undefine W` marks nothing, so the new W is ordinary.
   s" an immediate after an undefine" T-LABEL
   SB-RESET
   s" : W ( -- n ) 5 ;" SB-APPEND LF+
   s" undefine W" SB-APPEND LF+
   s" immediate" SB-APPEND LF+
   s" : W ( -- n ) 6 ;" SB-APPEND LF+
   s" : USE ( -- n ) W ;" SB-APPEND LF+
   s" USE ." SB-APPEND LF+
   s" undefine-immediate.f" FIXTURE!
   CERTIFIED
   \ `undefine` ends the immediacy of the word it retires.
   s" a word made immediate, then undefined" T-LABEL
   SB-RESET
   s" : W ( -- ) 7 . ;" SB-APPEND LF+
   s" immediate" SB-APPEND LF+
   s" undefine W" SB-APPEND LF+
   s" : W ( -- n ) 6 ;" SB-APPEND LF+
   s" : USE ( -- n ) W ;" SB-APPEND LF+
   s" USE ." SB-APPEND LF+
   s" undefined-immediate.f" FIXTURE!
   CERTIFIED ;

\ An `undefine` of a word the package scope does not define is rejected.
: TEST-UNDEFINE-ABSENT ( -- )
   s" an undefine of a word outside the package scope" T-LABEL
   SB-RESET
   s" : W ( -- n ) 1 ;" SB-APPEND LF+
   s" package P" SB-APPEND LF+
   s" undefine W" SB-APPEND LF+
   s" : G ( -- n ) W ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" undefine-absent.f" FIXTURE!
   CHECK
   0 s" code" s" E-UNDEFINED" FIELD=
   0 s" message" s" is not defined here, so `undefine` cannot retire it" FIELD-HAS
   0 s" W" 3 10 36 37 AT ;

\ A stored quotation that reads a local differs from its slot only in the
\ locals it reads, which no row or effect shows: E-LOCAL-ESCAPE writes none.
: TEST-LOCAL-ESCAPE-ROWS ( -- )
   s" a stored quotation that reads a local" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE V [ -- ]" SB-APPEND LF+
   s" : RUN ( [ -- ] -- ) V ! ;" SB-APPEND LF+
   s" : PUT ( n -- ) {: s :} [: s drop ;] RUN ;" SB-APPEND LF+
   s" local-escape-rows.f" FIXTURE!
   CHECK
   0 s" code" s" E-LOCAL-ESCAPE" FIELD=
   0 s" RUN" 3 37 86 89 AT
   GJA-LINE# @ 0 > dup TTRUE 0= IF EXIT THEN
   0 GJA-LINE$ GJA-PARSE s" notes" GJA-FIELD? 0= IF drop EXIT THEN
   {: notes:JSON:value :}
   notes s" expected" FIELD-ABSENT
   notes s" found" FIELD-ABSENT
   notes s" declared" FIELD-ABSENT
   notes s" inferred" FIELD-ABSENT ;

\ A tick of a word only trusted code may call is rejected at the word, after an
\ immediate too.
: TEST-TICK-TRUSTED ( -- )
   s" a trusted-only tick after an immediate" T-LABEL
   SB-RESET
   s" : IM ( -- ) ; immediate" SB-APPEND LF+
   s" : F ( -- ) IM ['] ffi-call drop ;" SB-APPEND LF+
   s" tick-stopped.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" code" s" E-CAP-TRUSTED" FIELD=
   0 s" ffi-call" 2 19 42 50 AT ;

\ The fixture's one record is E-PARSES-DECL at TOK.
: DECL-REJECTED ( str n n n n -- )
   {: tok:str line:n col:n bs:n be:n :}
   CHECK
   GJA-LINE# @ 1 T=
   0 s" code" s" E-PARSES-DECL" FIELD=
   0 tok line col bs be AT ;

: TEST-PARSES-REJECT ( -- )
   s" a parses: declaration naming an undefined word" T-LABEL
   SB-RESET
   s" parses: NOPE 1" SB-APPEND LF+
   s" parses-undefined.f" FIXTURE!
   s" NOPE" 1 9 8 12 DECL-REJECTED
   s" a parses: declaration with a negative count" T-LABEL
   SB-RESET
   s" parses: W -1" SB-APPEND LF+
   s" parses-count.f" FIXTURE!
   s" W" 1 9 8 9 DECL-REJECTED ;

\ A rejected `generates:` declaration is placed at the name it gives.
: TEST-GENERATES ( -- )
   s" a generates: declaration naming no word" T-LABEL
   SB-RESET
   s" : OK1 ( n -- n )" SB-APPEND LF+
   s"    1 + ;" SB-APPEND LF+
   92 SB-APPEND-C s"  a declaration for a word nothing defines" SB-APPEND LF+
   s" generates:  NOWHERE ( -- n )" SB-APPEND LF+
   s" generates.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" NOWHERE" 4 13 81 88 AT ;

\ A declaration on a word that reads no name after it is rejected: kept, it
\ would take the token after the call of GEN as the made word.
: TEST-GENERATES-READS-NONE ( -- )
   s" a generates: declaration on a word that reads no name" T-LABEL
   SB-RESET
   s" : GEN ( -- ) s" SB-APPEND 34 SB-APPEND-C
   s"  : MADE ( -- ) ;" SB-APPEND 34 SB-APPEND-C s"  evaluate-closed ;" SB-APPEND LF+
   s" generates: GEN ( -- )" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" MADE" SB-APPEND LF+
   s" generates-reads-none.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" code" s" E-GENERATES-DECL" FIELD=
   0 s" GEN" 2 12 62 65 AT ;

\ The declaration's registrar resolves its name as a use does.
: TEST-GENERATES-SHADOW ( -- )
   s" a generates: declaration naming that shared name" T-LABEL
   SB-RESET
   s" : SHADE ( -- ) ;" SB-APPEND LF+
   s" package P" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : SHADE ( -- ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" using P" SB-APPEND LF+
   s" generates: SHADE ( -- n )" SB-APPEND LF+
   s" ;using" SB-APPEND LF+
   s" generates-shadow.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" SHADE" 7 12 79 84 AT ;

\ compose-base.f certifies. It is longer than the files that require it and its
\ lines are short, so a packet located in its bytes by mistake lands on another
\ line and column than its own.
: BASE-FIXTURE ( -- )
   SB-RESET
   s" : BASE-ONE ( n -- n )" SB-APPEND LF+
   7 0 ?do s"    1 +" SB-APPEND LF+ loop
   s"    1 + ;" SB-APPEND LF+
   s" compose-base.f" FIXTURE! ;

: COMPOSE-FIXTURE ( -- )
   BASE-FIXTURE
   SB-RESET
   s" require compose-base.f" SB-APPEND LF+ LF+
   s" : DEP-BAD ( n -- n )" SB-APPEND LF+
   s"    drop ;" SB-APPEND LF+
   s" compose-dep.f" FIXTURE!
   DEP!
   SB-RESET
   s" require compose-dep.f" SB-APPEND LF+
   s" : PARENT-BAD ( n -- n )" SB-APPEND LF+
   s"    drop ;" SB-APPEND LF+
   s" compose.f" FIXTURE! ;

: TEST-COMPOSE-ALL ( -- )
   s" past a required file's rejection to the subject's" T-LABEL
   COMPOSE-FIXTURE
   CHECK
   GJA-LINE# @ 2 T=
   0 s" drop" 4 4 48 52 DEP-AT
   1 s" drop" 3 4 49 53 AT ;

: TEST-DECLARATION ( -- )
   s" a declaration packet" T-LABEL
   SB-RESET
   s" SUMTYPE bad-sum" SB-APPEND LF+
   s"    VARIANT Up" SB-APPEND LF+
   s" ;SUMTYPE" SB-APPEND LF+
   s" declaration.f" FIXTURE!
   CHECK
   0 s" Up" 2 12 27 29 AT ;

\ A SUMTYPE in a private section defines HUE-RED for its variant red.
: HUE-FIXTURE ( str -- )
   {: tail:str :}
   SB-RESET
   s" package HUES" SB-APPEND LF+
   s" : HUE-RED ( -- n ) 1 ;" SB-APPEND LF+
   s" SUMTYPE hue VARIANT red ;VARIANT VARIANT blue ;VARIANT ;SUMTYPE"
   SB-APPEND LF+
   tail SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" sum-generated.f" FIXTURE! ;

\ A STRUCTURE in a private section defines CKDPROD-MAKE.
: CKDPROD-FIXTURE ( str -- )
   {: tail:str :}
   SB-RESET
   s" package CKDPRODS" SB-APPEND LF+
   s" : CKDPROD-MAKE ( n -- n ) 1 + ;" SB-APPEND LF+
   s" STRUCTURE ckdprod FIELD x n ;STRUCTURE" SB-APPEND LF+
   tail SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" prod-generated.f" FIXTURE! ;

\ The generated name lies in no source text: the record is placed at the
\ family's name and names the word in its `word` note.
: GENERATED-AT ( str -- )
   {: ws:str :}
   0 s" code" s" E-BAD-DECLARATION" FIELD=
   0 s" label" s" generated declaration already defined" FIELD=
   0 s" word" ws NOTE= ;

\ The rejected family registers no type for a later use.
: TEST-GENERATED-NAME ( -- )
   s" a generated name already defined" T-LABEL
   s" : HUE-USE ( hue -- ) drop ;" HUE-FIXTURE
   CHECK
   GJA-LINE# @ 2 T=  s" HUE-RED" GENERATED-AT  0 s" hue" 3 9 44 47 AT
   1 s" code" s" E-UNKNOWN-SIGNATURE-TYPE" FIELD=
   1 s" hue" 4 13 112 115 AT
   s" a structure's generated name already defined" T-LABEL
   s" : CKDPROD-USE ( ckdprod -- ) drop ;" CKDPROD-FIXTURE
   CHECK
   GJA-LINE# @ 2 T=  s" CKDPROD-MAKE" GENERATED-AT  0 s" ckdprod" 3 11 59 66 AT
   1 s" code" s" E-UNKNOWN-SIGNATURE-TYPE" FIELD=
   1 s" ckdprod" 4 17 104 111 AT ;

\ A malformed parameter list is reported at its complete header.
: TEST-NEWTYPE ( -- )
   s" a NEWTYPE packet at its family name" T-LABEL
   SB-RESET
   s" : N1 ( -- ) ;" SB-APPEND LF+
   s" NEWTYPE plain<>" SB-APPEND LF+
   s" newtype.f" FIXTURE!
   CHECK
   0 s" plain<>" 2 9 22 29 AT ;

: TEST-ENUM ( -- )
   s" an ENUM declaration packet" T-LABEL
   SB-RESET
   s" ENUM colour" SB-APPEND LF+
   s"    red red ;ENUM" SB-APPEND LF+
   s" enum.f" FIXTURE!
   CHECK
   0 s" red" 2 8 19 22 AT ;

\ A close-stage fault names the family, read before the body.
: TEST-ENUM-CLOSE ( -- )
   s" an ENUM packet at its family name" T-LABEL
   SB-RESET
   s" ENUM shade light dark ;ENUM" SB-APPEND LF+
   s" ENUM colour" SB-APPEND LF+
   s" ;ENUM" SB-APPEND LF+
   s" enum-close.f" FIXTURE!
   CHECK
   0 s" colour" 2 6 33 39 AT ;

: TEST-STRUCTURE ( -- )
   s" a STRUCTURE declaration packet" T-LABEL
   SB-RESET
   s" STRUCTURE pair" SB-APPEND LF+
   s"    FIELD size n" SB-APPEND LF+
   s"    FIELD size n" SB-APPEND LF+
   s" ;STRUCTURE" SB-APPEND LF+
   s" structure.f" FIXTURE!
   CHECK
   0 s" size" 3 10 40 44 AT ;

: LINE-FIXTURE ( str str -- )
   {: text:str name:str :}
   SB-RESET
   text SB-APPEND LF+
   name FIXTURE! ;

: REJECTED-AS ( str -- )
   {: c:str :}
   GJA-LINE# @ 1 T=
   0 s" code" c FIELD= ;

\ The check's one record before its count is CODE at TOK.
: REJECTED-AT ( str str n n n n -- )
   {: c:str tok:str line:n col:n bs:n be:n :}
   CHECK
   c REJECTED-AS
   0 tok line col bs be AT ;

\ The check's first record is CODE at TOK.
: FIRST-AT ( str str n n n n -- )
   {: c:str tok:str line:n col:n bs:n be:n :}
   CHECK
   0 s" code" c FIELD=
   0 tok line col bs be AT ;

\ Runs q while the file DEP! kept will not open.
: LOCKED ( [ -- ] -- ) {: q :}
   DEP-PATH$ 0 FS:CHMOD-MODE
   q [: DEP-PATH$ $1A4 FS:CHMOD-MODE ;] finally ;

\ No suite host is Wasm, so these arms are skipped and a check meets nothing in
\ them, as the load does.
: TEST-ALL-DEAD-ARM ( -- )
   s" a missing file only a skipped arm requires" T-LABEL
   SB-RESET
   s" : DA-ONE ( -- ) nosuchone ;" SB-APPEND LF+
   s" HB-TARGET-WASM? [if] require deadarm-absent.f [then]" SB-APPEND LF+
   s" : DA-TWO ( -- ) nosuchtwo ;" SB-APPEND LF+
   s" all-dead-arm.f" FIXTURE!
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-UNDEFINED" FIELD=
   0 s" nosuchone" 1 17 16 25 AT
   1 s" code" s" E-UNDEFINED" FIELD=
   1 s" nosuchtwo" 3 17 97 106 AT
   SB-RESET  s" 1 drop" SB-APPEND LF+
   s" dead-locked.f" FIXTURE!
   DEP!
   s" a skipped arm's missing file before an unreadable one" T-LABEL
   SB-RESET
   s" : R1 ( -- ) nosuchone ;" SB-APPEND LF+
   s" HB-TARGET-WASM? [if] require dead-io-absent.f [then]" SB-APPEND LF+
   s" require dead-locked.f" SB-APPEND LF+
   s" : R2 ( -- ) nosuchtwo ;" SB-APPEND LF+
   s" dead-io.f" FIXTURE!
   [: CHECK ;] LOCKED
   GJA-LINE# @ 2 T=
   0 s" code" s" E-UNDEFINED" FIELD=
   0 s" nosuchone" 1 13 12 21 AT
   1 s" code" s" E-UNREADABLE-SOURCE" FIELD=
   1 s" dead-locked.f" 3 9 85 98 AT
   s" an unclosed locals group in a skipped arm" T-LABEL
   SB-RESET
   s" : G1 ( -- ) nosuchone ;" SB-APPEND LF+
   s" HB-TARGET-WASM? [if] : G3 ( -- ) {: a:n [then]" SB-APPEND LF+
   s" : G2 ( -- ) nosuchtwo ;" SB-APPEND LF+
   s" dead-locals.f" FIXTURE!
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-UNDEFINED" FIELD=
   0 s" nosuchone" 1 13 12 21 AT
   1 s" code" s" E-UNDEFINED" FIELD=
   1 s" nosuchtwo" 3 13 83 92 AT ;

\ A word ARENA derives that is taken in the other section is the duplicate,
\ rejected at the declared name.
: TEST-ARENA ( -- )
   s" an ARENA whose word is taken in the private section" T-LABEL
   SB-RESET
   s" package P" SB-APPEND LF+
   s" : X-NEW-DISPOSE ( -- ) ;" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" ARENA X n" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" arena-taken.f" FIXTURE!
   s" E-DUPLICATE-DEFINITION" s" X" 4 7 48 49 REJECTED-AT
   s" an ARENA whose element type may hold a linear value" T-LABEL
   SB-RESET
   s" package P" SB-APPEND LF+
   s" DEFLINEAR lin" SB-APPEND LF+
   s" ARENA X [ lin -- ]" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" arena-linear.f" FIXTURE!
   s" E-BAD-STORAGE" s" [ lin -- ]" 3 9 32 42 REJECTED-AT
   s" an ARENA whose element type hands out an atom" T-LABEL
   SB-RESET
   s" package P" SB-APPEND LF+
   s" ARENA X [ -- xt ]" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" arena-atom.f" FIXTURE!
   s" E-BAD-STORAGE" s" [ -- xt ]" 2 9 18 27 REJECTED-AT ;

\ A storage type that does not parse is rejected at the token the parse stopped
\ on, or on the type where the parse ran off its end; one that leaves a bracket
\ open, at that bracket, whether the source ends on its line or later.
: TEST-STORAGE-MALFORMED ( -- )
   s" a storage type that does not parse is rejected at the token the parse stopped on" T-LABEL
   SB-RESET
   s" package P" SB-APPEND LF+
   s" TYPED-VARIABLE XB [ n n ]" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" typed-var-malformed.f" FIXTURE!
   s" E-BAD-STORAGE" s" ]" 2 25 34 35 REJECTED-AT
   0 s" label" s" the type does not parse here" FIELD=
   s" a bare `^` storage type is rejected at the `^`" T-LABEL
   SB-RESET
   s" package P" SB-APPEND LF+
   s" TYPED-VARIABLE XB ^" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" typed-var-bare-ptr.f" FIXTURE!
   s" E-BAD-STORAGE" s" ^" 2 19 28 29 REJECTED-AT
   0 s" label" s" `^` with no element type" FIELD=
   s" an unclosed storage type on the last line is rejected at its `[`" T-LABEL
   s" TYPED-VARIABLE XB [ n -- n" s" typed-var-open-last.f" LINE-FIXTURE
   s" E-BAD-STORAGE" s" [" 1 19 18 19 REJECTED-AT
   s" an unclosed storage type before more source is rejected at its `[`" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XB [ n -- n" SB-APPEND LF+
   s" : X ( -- ) ;" SB-APPEND LF+
   s" typed-var-open-more.f" FIXTURE!
   s" E-BAD-STORAGE" s" [" 1 19 18 19 REJECTED-AT
   0 s" help" s" close `[` with `]` where the type of `XB` ends" FIELD= ;

\ REJECTED-AT, and the record's label says WHY.
: LABELLED-AT ( str str str n n n n -- )
   {: c:str why:str tok:str line:n col:n bs:n be:n :}
   c tok line col bs be REJECTED-AT
   0 s" label" why FIELD= ;

: TEST-STORAGE-COUNT ( -- )
   s" a constant count of 0" T-LABEL
   SB-RESET
   s" 0 constant XZ" SB-APPEND LF+
   s" XZ TYPED-BUFFER XZB n" SB-APPEND LF+
   s" typed-buffer-named-zero.f" FIXTURE!
   s" E-BAD-STORAGE" s" count outside the buffer's extent" s" XZB" 2 17 30 33
   LABELLED-AT
   0 s" message" s" the count of `XZB` is 0, outside the buffer's extent" FIELD=
   s" a literal count of 0" T-LABEL
   s" 0 TYPED-BUFFER XLB n" s" typed-buffer-literal-zero.f" LINE-FIXTURE
   s" E-BAD-STORAGE" s" count outside the buffer's extent" s" XLB" 1 16 15 18
   LABELLED-AT
   0 s" message" s" the count of `XLB` is 0, outside the buffer's extent" FIELD= ;

: TEST-NOMINAL ( -- )
   s" a reserved DEFLINEAR name" T-LABEL
   s" DEFLINEAR n" s" deflinear-reserved.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" already a type or reserved" s" n" 1 11 10 11 LABELLED-AT
   s" a keyword DEFLINEAR name" T-LABEL
   s" DEFLINEAR if" s" deflinear-keyword.f" LINE-FIXTURE
   s" E-RESERVED-DEFINITION" s" reserved keyword" s" if" 1 11 10 12 LABELLED-AT
   s" VALUE-RECORD if x n END-VALUE-RECORD" s" vrec-keyword.f" LINE-FIXTURE
   s" E-RESERVED-DEFINITION" s" reserved keyword" s" if" 1 14 13 15 LABELLED-AT
   s" a reserved DEFTYPE name, at the name it folds" T-LABEL
   s" DEFTYPE N" s" deftype-reserved.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" reserved name" s" N" 1 9 8 9 LABELLED-AT
   0 s" message" s" `n`" FIELD-HAS
   s" a DEFTYPE name with parameters, and no converters after it" T-LABEL
   s" DEFTYPE PTR<a>" s" deftype-ptr-params.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" reserved name" s" PTR" 1 9 8 11 LABELLED-AT
   s" an upper-case NEWTYPE name with parameters, at its bare name" T-LABEL
   s" NEWTYPE Foo<a>" s" newtype-case-params.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" Foo" 1 9 8 11 REJECTED-AT
   s" a NEWTYPE header with parameters and no name, at the header" T-LABEL
   s" NEWTYPE <a>" s" newtype-params-no-name.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" <a>" 1 9 8 11 REJECTED-AT
   s" a duplicate VALUE-RECORD field" T-LABEL
   s" VALUE-RECORD vr x n x n END-VALUE-RECORD" s" value-record-dup.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" declared again" s" x" 1 21 20 21 LABELLED-AT ;

\ Field i is ` abc n`, its name i in base 26 as three letters.
: VREC-FIELD+ ( n -- ) {: i:n :}
   32 SB-APPEND-C
   i 676 / 26 mod 97 + SB-APPEND-C  i 26 / 26 mod 97 + SB-APPEND-C
   i 26 mod 97 + SB-APPEND-C  s"  n" SB-APPEND ;

\ The effect taking k fields of `n` is k + 1 levels deep, each field a
\ field<vr,name,n>, so field EFFECT-DEPTH-MAX is the first past the limit.
: TEST-VALUE-RECORD-DEEP ( -- )
   s" a VALUE-RECORD too deep to record" T-LABEL
   SB-RESET  s" VALUE-RECORD vr" SB-APPEND
   EFFECT-DEPTH-MAX 1 + 0 ?do i VREC-FIELD+ loop
   S\"  END-VALUE-RECORD\n" SB-APPEND  s" vrec-deep.f" FIXTURE!
   EFFECT-DEPTH-MAX 1 - 6 * 16 + {: bs:n :}
   CHECK
   s" E-BAD-DECLARATION" REJECTED-AS
   SB-RESET  s" past " SB-APPEND  EFFECT-DEPTH-MAX FMT:SB-U  s"  levels" SB-APPEND
   0 s" label" SB$ FIELD=
   0 FX bs + 3 >str 1 bs 1 + bs bs 3 + AT ;

: TEST-DECL-OPEN ( -- )
   s" an unclosed VALUE-RECORD" T-LABEL
   s" VALUE-RECORD vr x n" s" vrec-open.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" source ends first" s" vr" 1 14 13 15 LABELLED-AT
   s" an unclosed SUMTYPE" T-LABEL
   s" SUMTYPE shape" s" sum-open.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" missing ;SUMTYPE" s" shape" 1 9 8 13 LABELLED-AT
   s" an unclosed ENUM" T-LABEL
   s" ENUM color red green" s" enum-open.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" missing ;ENUM" s" color" 1 6 5 10 LABELLED-AT
   s" an unclosed STRUCTURE" T-LABEL
   s" STRUCTURE rec FIELD id n" s" struct-open.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" missing ;STRUCTURE" s" rec" 1 11 10 13 LABELLED-AT ;

\ A SUMTYPE payload's unknown parameter is rejected inside its token.
: TEST-SUM-PAYLOAD ( -- )
   s" a SUMTYPE payload's unknown type at the parameter inside its token" T-LABEL
   SB-RESET
   s" : GEN ( -- ) s" SB-APPEND 34 SB-APPEND-C
   s"  : MADE ( -- ) ;" SB-APPEND 34 SB-APPEND-C s"  evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" SUMTYPE boxy<x> VARIANT full x ;VARIANT ;SUMTYPE" SB-APPEND LF+
   s" SUMTYPE s15" SB-APPEND LF+
   s"   VARIANT one n ;VARIANT" SB-APPEND LF+
   s"   VARIANT two boxy<widget> ;VARIANT" SB-APPEND LF+
   s" ;SUMTYPE" SB-APPEND LF+
   s" sum-payload-defer.f" FIXTURE!
   s" E-BAD-DECLARATION" s" widget" 6 20 160 166 REJECTED-AT ;

: TWO-LINE-FIXTURE ( str str str -- )
   {: one:str two:str name:str :}
   SB-RESET
   one SB-APPEND LF+
   two SB-APPEND LF+
   name FIXTURE! ;

\ A VALUE-RECORD reads its fields with `parse-name`, so a `\` or `(` there is the token it rejects.
: TEST-DECL-COMMENT ( -- )
   s" a comment holding a SUMTYPE's terminator" T-LABEL
   \ A commented `;SUMTYPE` closes nothing: the sum runs to the input's end.
   s" SUMTYPE shape VARIANT dot ;VARIANT \ ;SUMTYPE" s" sum-comment-end.f" LINE-FIXTURE
   s" E-BAD-DECLARATION" s" shape" 1 9 8 13 REJECTED-AT
   0 s" label" s" missing ;SUMTYPE" FIELD=
   s" a comment in a closed VALUE-RECORD" T-LABEL
   s" VALUE-RECORD vr x n \ note" s" END-VALUE-RECORD" s" vrec-comment.f"
      TWO-LINE-FIXTURE
   s" E-BAD-DECLARATION" s" \" 1 21 20 21 REJECTED-AT
   0 s" label" s" a comment, not a name" FIELD=
   s" a closed paren comment in a VALUE-RECORD" T-LABEL
   s" VALUE-RECORD vr x n ( note )" s" END-VALUE-RECORD" s" vrec-paren.f"
      TWO-LINE-FIXTURE
   s" E-BAD-DECLARATION" s" (" 1 21 20 21 REJECTED-AT
   0 s" label" s" a signature, not a name" FIELD= ;

: TEST-NAME-COMMENT ( -- )
   s" a comment before an ENUM's name" T-LABEL
   s" ENUM \ note" s" colr red green ;ENUM" s" enum-name-comment.f"
      TWO-LINE-FIXTURE
   s" E-BAD-DECLARATION" s" \" 1 6 5 6 REJECTED-AT
   0 s" label" s" name must be a lowercase family tail" FIELD=
   s" a comment as a typed variable's name" T-LABEL
   s" TYPED-VARIABLE \ n" s" tvar-name-comment.f" LINE-FIXTURE
   s" E-MISSING-NAME" s" \" 1 16 15 16 REJECTED-AT
   0 s" label" s" a comment, not a name" FIELD= ;

\ The load compiles a body before it checks the definition at `;`, so a body
\ word it cannot compile, undefined or a local it cannot bind, rejects a
\ definition whose signature does not parse, at that word; any other error in
\ the body leaves the rejection to the signature, at its type.
: TEST-BAD-SIGNATURE ( -- )
   s" a signature that does not parse and an undefined word" T-LABEL
   s" : X ( n -- zz ) NOPE ;" s" badsig-undefined.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 17 16 20 REJECTED-AT
   s" that signature alone" T-LABEL
   s" : X ( n -- zz ) 1 ;" s" badsig.f" LINE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 1 12 11 13 REJECTED-AT
   s" that undefined word alone" T-LABEL
   s" : X ( n -- n ) NOPE ;" s" undefined.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 16 15 19 REJECTED-AT
   s" that signature and an unsafe word" T-LABEL
   s" : X ( n -- zz ) evaluate ;" s" badsig-unsafe.f" LINE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 1 12 11 13 REJECTED-AT
   s" that signature and a quotation local" T-LABEL
   s" : X ( n -- zz ) [: {: y:n :} ;] drop 1 ;" s" badsig-local.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" {:" 1 20 19 21 REJECTED-AT ;

\ The load binds `--` and `|` in a locals group as locals; the checker rejects
\ the definition at that token with the reason, and a body reference to it
\ keeps that rejection rather than naming an undefined word.
: TEST-LOCAL-GROUP ( -- )
   s" -- in a locals group" T-LABEL
   s" : X ( n -- n ) {: a -- b :} a ;" s" local-dash.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" --" 1 21 20 22 REJECTED-AT
   0 s" message" s" a locals group names only locals; the signature declares the outputs" FIELD=
   s" | in a locals group" T-LABEL
   s" : X ( n n -- n ) {: a | :} a ;" s" local-bar.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" |" 1 23 22 23 REJECTED-AT
   0 s" message" s" a locals group names only locals; Habu has no uninitialised locals" FIELD=
   s" a body reference to -- from a locals group" T-LABEL
   s" : X ( n -- n ) {: a -- b :} -- ;" s" local-dash-ref.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" --" 1 21 20 22 REJECTED-AT
   s" a body reference to | from a locals group" T-LABEL
   s" : X ( n n -- n ) {: a | :} | ;" s" local-bar-ref.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" |" 1 23 22 23 REJECTED-AT ;

: RECORD-PLACED ( n str str str n n n n str -- )
   {: k:n code:str tok:str sp:str line:n col:n bs:n be:n path:str :}
   k s" code" code FIELD=
   k s" token" tok FIELD=
   k sp line col bs be path PLACED-IN ;

: STORED-PLACED ( str str n n n n str -- )
   {: word:str tok:str line:n col:n bs:n be:n path:str :}
   0 s" E-BAD-STORED-SIGNATURE" tok tok line col bs be path RECORD-PLACED
   0 s" message" word FIELD-HAS ;

\ The check's one record is STORED-PLACED's: the rejection alone, never followed
\ by its statement's throw.
: STORED-AT ( str str n n n n -- )
   {: word:str tok:str line:n col:n bs:n be:n :}
   CHECK
   GJA-LINE# @ 1 T=
   word tok line col bs be FX-PATH$ STORED-PLACED ;

\ A stored signature that does not parse is rejected at the type it cannot
\ read, or at the name its declaration reads when the signature holds no type,
\ and the record names the word as written.
: TEST-STORED-SIGNATURE ( -- )
   s" a TRUSTED: definition" T-LABEL
   s" TRUSTED: X ( n -- zz ) 1 ;" s" stored-trusted.f" LINE-FIXTURE
   s" `X`" s" zz" 1 19 18 20 STORED-AT
   s" a defer" T-LABEL
   s" defer W ( n -- zz )" s" stored-defer.f" LINE-FIXTURE
   s" `W`" s" zz" 1 16 15 17 STORED-AT
   s" a defer after a definition with the same signature text" T-LABEL
   SB-RESET
   s" package A" SB-APPEND LF+
   s" DEFTYPE zz" SB-APPEND LF+
   s" : X ( zz -- zz ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" defer W ( zz -- zz )" SB-APPEND LF+
   s" stored-same-text.f" FIXTURE!
   s" `W`" s" zz" 5 11 59 61 STORED-AT
   s" a cast" T-LABEL
   s" cast: >X ( ^ -- n )" s" stored-cast.f" LINE-FIXTURE
   s" `>X`" s" ^" 1 12 11 12 STORED-AT ;

: TEST-REPLACED-SIGNATURE ( -- )
   s" a TRUSTED: definition replacing an undefined word" T-LABEL
   SB-RESET
   s" : X ( -- ) ;" SB-APPEND LF+
   s" undefine X" SB-APPEND LF+
   s" TRUSTED: X ( -- zz ) ;" SB-APPEND LF+
   s" replaced-trusted.f" FIXTURE!
   s" `X`" s" zz" 3 17 40 42 STORED-AT
   s" a defer replacing an undefined word" T-LABEL
   SB-RESET
   s" : X ( -- ) ;" SB-APPEND LF+
   s" undefine X" SB-APPEND LF+
   s" defer X ( -- zz )" SB-APPEND LF+
   s" replaced-defer.f" FIXTURE!
   s" `X`" s" zz" 3 14 37 39 STORED-AT
   s" a TRUSTED: definition in a package, under a global's tail" T-LABEL
   SB-RESET
   s" : X ( -- ) ;" SB-APPEND LF+
   s" package Q public" SB-APPEND LF+
   s" TRUSTED: X ( -- zz ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" replaced-same-tail.f" FIXTURE!
   s" `X`" s" zz" 3 17 46 48 STORED-AT ;

\ A `:` definition whose effect binds a callback scope certifies, and a rejected
\ one leaves the next rejection its own record.
: TEST-DEFINITION-BINDER ( -- )
   s" a binder in a definition that calls an evaluated word" T-LABEL
   SB-RESET
   s\" s\" : HELPER-B ( -- ) ;\" evaluate-closed" SB-APPEND LF+
   s" : SCHEME-B ( forall<p,[ n -- n ]> -- ) drop HELPER-B ;" SB-APPEND LF+
   s" : CALL-B ( -- ) [: 1 + ;] SCHEME-B ;" SB-APPEND LF+
   s" binder-deferred.f" FIXTURE!
   CERTIFIED
   s" a binder in a rejected definition, then another rejection" T-LABEL
   SB-RESET
   s" : SCHEME-C ( forall<p,[ n -- n ]> -- ) drop drop ;" SB-APPEND LF+
   s" : OTHER-C ( -- ) drop ;" SB-APPEND LF+
   s" binder-rejected.f" FIXTURE!
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-INPUT-UNDERFLOW" FIELD=
   0 s" drop" 1 45 44 48 AT
   1 s" code" s" E-INPUT-UNDERFLOW" FIELD=
   1 s" drop" 2 18 68 72 AT ;

\ A made word may not bind a callback scope: no check verifies its effect.
: TEST-GENERATES-BINDER ( -- )
   s" a generates: declaration whose effect binds a callback scope" T-LABEL
   SB-RESET
   s" : MK ( -- ) create ;" SB-APPEND LF+
   s" generates: MK ( forall<p,[ a -- ]> -- )" SB-APPEND LF+
   s" MK X" SB-APPEND LF+
   s" generates-binder.f" FIXTURE!
   s" E-BAD-SIGNATURE" s" forall<" 2 17 37 44 REJECTED-AT ;

: RECORD-AT ( str str str n n n n -- )
   {: code:str tok:str sp:str line:n col:n bs:n be:n :}
   CHECK
   GJA-LINE# @ 1 T=
   0 code tok sp line col bs be FX-PATH$ RECORD-PLACED ;

\ RECORD-AT for E-BAD-QUALIFIED-RECORD: the record alone, at the name as
\ written.
: MALFORMED-AT ( str n n n n -- )
   {: tok:str line:n col:n bs:n be:n :}
   s" E-BAD-QUALIFIED-RECORD" tok tok line col bs be RECORD-AT ;

\ A record asked for a malformed qualified name is rejected at the name its
\ declaration reads, whether the record is keyed by that name's fold (a `defer`,
\ a `variable`), by the name as read (`undefine`) or by the name CHECK copied (a
\ colon definition, whose body is not compiled first).
: TEST-MALFORMED-RECORD ( -- )
   s" a malformed defer" T-LABEL
   s" defer DIAG:MAL:NAME ( -- )" s" malformed-defer.f" LINE-FIXTURE
   s" DIAG:MAL:NAME" 1 7 6 19 MALFORMED-AT
   s" a malformed variable" T-LABEL
   s" variable P:Q:R" s" malformed-variable.f" LINE-FIXTURE
   s" P:Q:R" 1 10 9 14 MALFORMED-AT
   s" a malformed undefine" T-LABEL
   SB-RESET
   s" : R ( -- ) ;" SB-APPEND LF+
   s" undefine P:Q:R" SB-APPEND LF+
   s" malformed-undefine.f" FIXTURE!
   s" P:Q:R" 2 10 22 27 MALFORMED-AT
   s" a malformed colon definition before an undefined word" T-LABEL
   s" : P:Q:R ( -- ) NOPE ;" s" malformed-undefined.f" LINE-FIXTURE
   s" P:Q:R" 1 3 2 7 MALFORMED-AT
   s" a malformed colon definition that calls an evaluated word" T-LABEL
   SB-RESET
   s\" s\" : MADE ( -- ) ;\" evaluate" SB-APPEND LF+
   s" : P:Q:R ( -- ) MADE ;" SB-APPEND LF+
   s" malformed-deferred.f" FIXTURE!
   s" E-BAD-QUALIFIED-RECORD" s" P:Q:R" s" P:Q:R" 2 3 31 36 RECORD-AT ;

\ The same order without a signature fault: a body word the load cannot
\ compile rejects the definition at that word before any check made at `;`, and
\ otherwise the first token whose check fails does, its verdict included.
: TEST-REJECTION-ORDER ( -- )
   s" an undefined word before a trust-boundary word" T-LABEL
   s" : X ( n -- n ) NOPE evaluate ;" s" undef-unsafe.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 16 15 19 REJECTED-AT
   s" an undefined word after a trust-boundary word" T-LABEL
   s" : X ( n -- n ) evaluate NOPE ;" s" unsafe-undef.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 25 24 28 REJECTED-AT
   s" a malformed qualified call after a trust-boundary word" T-LABEL
   s" : X ( n -- n ) evaluate A:B:C ;" s" unsafe-qual.f" LINE-FIXTURE
   s" E-BAD-QUALIFIED" s" A:B:C" 1 25 24 29 REJECTED-AT
   s" an unknown construct variant after a trust-boundary word" T-LABEL
   s" SUMTYPE rf VARIANT ok n ;VARIANT ;SUMTYPE : X ( n -- rf ) evaluate construct rf nope ;"
      s" unsafe-variant.f" LINE-FIXTURE
   s" E-CONSTRUCT-UNKNOWN-VARIANT" s" nope" 1 81 80 84 REJECTED-AT
   s" a mismatch before a rejected locals group token" T-LABEL
   s" : X ( n -- n ) dup c@ {: a -- b :} a ;" s" mismatch-local.f" LINE-FIXTURE
   s" E-MISMATCH" s" c@" 1 20 19 21 REJECTED-AT
   s" a mismatch before a quotation local" T-LABEL
   s" : X ( n -- n ) dup c@ [: {: y:n :} ;] drop 1 ;" s" mismatch-qlocal.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" {:" 1 26 25 27 REJECTED-AT ;

\ A read below the return-stack cells pushed here is the return row's to repair,
\ and its record says so.
: READS-BELOW ( bool -- ) {: quoted:bool :}
   quoted IF
      0 s" message" s" return stack: the quotation reads below the return-stack cells it pushed" FIELD=
   ELSE
      0 s" message" s" return stack: this reads below the return-stack cells pushed here" FIELD=
   THEN ;

\ A read below the return-stack cells pushed here is rejected at the read, not
\ at the last token walked: the measure is taken before the read's unify binds
\ the open return base.
: TEST-REPAIR-FOLLOWS ( -- )
   s" a mismatch before an unbalanced return row" T-LABEL
   s" : X ( n -- ) >r 1 c@ ;" s" mismatch-rstack.f" LINE-FIXTURE
   s" E-MISMATCH" s" c@" 1 19 18 20 REJECTED-AT
   s" a >r of an open cell, called with a wider one" T-LABEL
   SB-RESET
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE" SB-APPEND LF+
   s" : X ( rvbox<a> -- ) >r r> drop ;" SB-APPEND LF+
   s" : Y ( rvbox<pr2> -- ) X ;" SB-APPEND LF+
   s" rvbox-tor.f" FIXTURE!
   s" E-MISMATCH" s" X" 4 23 140 141 REJECTED-AT
   0 s" expected" s" rvbox<a>" NOTE=
   0 s" found" s" rvbox<pr2>" NOTE=
   0 s" family" s" rvbox" NOTE=
   s" a 2>r of a pair with an open cell, called with a wider one" T-LABEL
   SB-RESET
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE" SB-APPEND LF+
   s" : X ( n rvbox<a> -- ) 2>r 2r> 2drop ;" SB-APPEND LF+
   s" : Y ( n rvbox<pr2> -- ) X ;" SB-APPEND LF+
   s" rvbox-2tor.f" FIXTURE!
   s" E-MISMATCH" s" X" 4 25 147 148 REJECTED-AT
   0 s" expected" s" n rvbox<a>" NOTE=
   0 s" family" s" rvbox" NOTE=
   s" that unbalanced return row alone" T-LABEL
   s" : X ( n -- ) >r ;" s" rstack.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" >r" 1 14 13 15 REJECTED-AT
   0 s" message" s" return stack: the return row does not balance at exit" FIELD=
   s" an r> below the return cells pushed here" T-LABEL
   s" : X ( -- ) r> drop ;" s" rread.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r>" 1 12 11 13 REJECTED-AT  false READS-BELOW
   s" an r@ below them" T-LABEL
   s" : X ( -- ) r@ drop ;" s" rfetch.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r@" 1 12 11 13 REJECTED-AT  false READS-BELOW
   s" a 2r> below them" T-LABEL
   s" : X ( -- ) 2r> 2drop ;" s" r2read.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" 2r>" 1 12 11 14 REJECTED-AT  false READS-BELOW
   s" a 2r@ below them" T-LABEL
   s" : X ( -- ) 2r@ 2drop ;" s" r2fetch.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" 2r@" 1 12 11 14 REJECTED-AT  false READS-BELOW
   s" an r> whose cell goes back with >r" T-LABEL
   s" : X ( -- ) r> >r ;" s" rround.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r>" 1 12 11 13 REJECTED-AT  false READS-BELOW
   s" an r> in the else arm, whose if arm pushed its own" T-LABEL
   s" : X ( bool -- ) if 1 >r r> drop else r> drop then ;" s" relse.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r>" 1 38 37 39 REJECTED-AT  false READS-BELOW
   s" an r> in a quotation literal" T-LABEL
   s" : X ( -- ) [: r> drop ;] drop ;" s" rquot.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r>" 1 15 14 16 REJECTED-AT  true READS-BELOW
   s" an r@ in a do loop, whose cells are not on the return row" T-LABEL
   s" : X ( n n -- ) do r@ drop loop ;" s" rloopf.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r@" 1 19 18 20 REJECTED-AT  false READS-BELOW
   s" an r> in a do loop" T-LABEL
   s" : X ( n n -- ) do r> drop loop ;" s" rloopr.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r>" 1 19 18 20 REJECTED-AT  false READS-BELOW
   s" an r> below a return row the signature names" T-LABEL
   s" : X ( | U -- | U ) r> drop ;" s" rnamed.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" r>" 1 20 19 21 REJECTED-AT  false READS-BELOW
   s" a 2r> that moves a record whole, one cell short" T-LABEL
   SB-RESET
   s" STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE" SB-APPEND LF+
   s" : X ( pr2 -- ) >r 2r> drop drop ;" SB-APPEND LF+
   s" rwide.f" FIXTURE!
   s" E-RETURN-STACK" s" 2r>" 2 19 63 66 REJECTED-AT  false READS-BELOW ;

\ No letter in a rejection names two variables, and a declared variable that is
\ still a variable of its own keeps its declared letter.
: TEST-OWN-NAMES ( -- )
   s" a definition's own variable where the called word's takes its letter" T-LABEL
   SB-RESET
   s" require src/lib/adt/result.f" SB-APPEND LF+
   s" require src/lib/adt/option.f" SB-APPEND LF+
   s" : X ( -- result<n,option<a>> ) OPTION:NONE ;" SB-APPEND LF+
   s" own-names-end.f" FIXTURE!
   s" E-MISMATCH" s" OPTION:NONE" 3 32 89 100 REJECTED-AT
   0 s" message" s" X ends with option<b> on the stack; its signature promises result<n,option<a>>" FIELD=
   0 s" expected" s" result<n,option<a>>" NOTE=
   0 s" found" s" option<b>" NOTE=
   0 s" inferred" s" -- option<b>" NOTE=
   s" a definition's own variable at a call whose word's takes its letter" T-LABEL
   SB-RESET
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE box2<a> FIELD w a ;STRUCTURE" SB-APPEND LF+
   s" : K ( ^box<a> -- ) drop ;" SB-APPEND LF+
   s" : X9 ( ^box2<a> -- ) K ;" SB-APPEND LF+
   s" own-names-call.f" FIXTURE!
   s" E-MISMATCH" s" K" 4 22 124 125 REJECTED-AT
   0 s" message" s" `K` takes ^box<b>; the stack holds ^box2<a>" FIELD=
   0 s" expected" s" ^box<b>" NOTE=
   0 s" found" s" ^box2<a>" NOTE=
   0 s" inferred" s" ^box2<a> --" NOTE=
   s" a call whose word's variables collide with none" T-LABEL
   SB-RESET
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE box2<a> FIELD w a ;STRUCTURE" SB-APPEND LF+
   s" : K2 ( ^box<x> -- ) drop ;" SB-APPEND LF+
   s" : X8 ( ^box2<a> -- ) K2 ;" SB-APPEND LF+
   s" own-names-apart.f" FIXTURE!
   s" E-MISMATCH" s" K2" 4 22 125 127 REJECTED-AT
   0 s" message" s" `K2` takes ^box<x>; the stack holds ^box2<a>" FIELD=
   0 s" expected" s" ^box<x>" NOTE=
   0 s" found" s" ^box2<a>" NOTE=
   0 s" inferred" s" ^box2<a> --" NOTE=
   s" a definition's own variable passed through a rejected call" T-LABEL
   SB-RESET
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE box2<a> FIELD w a ;STRUCTURE" SB-APPEND LF+
   s" : K ( a ^box<a> -- a ) drop ;" SB-APPEND LF+
   s" : X ( c ^box2<c> bool -- c ) IF drop ELSE K THEN ;" SB-APPEND LF+
   s" own-names-passed.f" FIXTURE!
   s" E-MISMATCH" s" K" 4 43 149 150 REJECTED-AT
   0 s" message" s" `K` takes a ^box<a>; the stack holds c ^box2<c>" FIELD=
   0 s" expected" s" a ^box<a>" NOTE=
   0 s" found" s" c ^box2<c>" NOTE=
   0 s" inferred" s" c ^box2<c> bool -- c" NOTE=
   s" a definition's own variable bound to a called word's after the pin" T-LABEL
   SB-RESET
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE box2<a> FIELD w a ;STRUCTURE" SB-APPEND LF+
   s" defer KO ( ^box<a> -- a )" SB-APPEND LF+
   s" : X ( c ^box2<c> bool -- c ) IF drop ELSE nip KO THEN ;" SB-APPEND LF+
   s" own-names-bound.f" FIXTURE!
   s" E-MISMATCH" s" KO" 4 47 149 151 REJECTED-AT
   0 s" message" s" `KO` takes ^box<a>; the stack holds ^box2<c>" FIELD=
   0 s" expected" s" ^box<a>" NOTE=
   0 s" found" s" ^box2<c>" NOTE=
   0 s" inferred" s" c ^box2<c> bool -- c" NOTE=
   s" a declared variable whose root is no variable" T-LABEL
   SB-RESET
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE box2<a> FIELD w a ;STRUCTURE" SB-APPEND LF+
   s" : K ( ^box<a> -- ) drop ;" SB-APPEND LF+
   s" : X ( a ^box2<n> -- ) swap 1 + drop K ;" SB-APPEND LF+
   s" own-names-bound-type.f" FIXTURE!
   s" E-MISMATCH" s" K" 4 37 139 140 REJECTED-AT
   0 s" message" s" `K` takes ^box<b>; the stack holds ^box2<n>" FIELD=
   0 s" expected" s" ^box<b>" NOTE=
   0 s" found" s" ^box2<n>" NOTE=
   0 s" inferred" s" n ^box2<n> --" NOTE=
   s" a declared variable an earlier claim named" T-LABEL
   SB-RESET
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE box2<a> FIELD w a ;STRUCTURE" SB-APPEND LF+
   s" : SAME ( a a -- a a ) ;" SB-APPEND LF+
   s" : K ( b a ^box<b> -- ) drop drop drop ;" SB-APPEND LF+
   s" : X ( a b ^box2<a> -- ) >r SAME r> K ;" SB-APPEND LF+
   s" own-names-claimed.f" FIXTURE!
   s" E-MISMATCH" s" K" 5 36 176 177 REJECTED-AT
   0 s" found" s" a a ^box2<a>" NOTE=
   0 s" expected" s" c d ^box<c>" NOTE=
   s" a definition's own variable in a row escape" T-LABEL
   SB-RESET
   s" : TQ ( R a [ a -- S ] -- S ) execute ;" SB-APPEND LF+
   s" : X ( R a [ R a -- B ] -- B ) TQ ;" SB-APPEND LF+
   s" own-names-escape.f" FIXTURE!
   s" E-MISMATCH" s" TQ" 2 31 69 71 REJECTED-AT
   0 s" message" s" callable row escape: a callable declared with an implicit input row cannot keep or name the stack it runs on; held row A would escape into R" FIELD=
   0 s" expected" s" [ A b -- C ]" NOTE=
   0 s" found" s" [ R a -- B ]" NOTE=
   0 s" held" s" A would escape into R" NOTE=
   0 s" inferred" s" R a [ R a -- B ] -- R a [ R a -- B ]" NOTE= ;

\ A return cell whose type changes on one path is rejected where the paths
\ meet, naming both return rows as they stood before they met.
: RETURN-MEET ( str str -- ) {: exp:str act:str :}
   0 s" expected" exp NOTE=
   0 s" found" act NOTE= ;
: TEST-RETURN-MEET ( -- )
   s" an until pass that changes a return cell's type" T-LABEL
   s" : W ( n -- ) 0 >r begin r> drop true >r 1 - dup 0= until drop r> drop ;"
      s" rmeet-until.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" until" 1 52 51 56 REJECTED-AT
   0 s" message" s" return stack: the loop's back edge changes the return cells from n to bool" FIELD=
   0 s" help" s" keep each return cell's type on every pass, or take it back with `r>` before the loop ends" FIELD=
   s" n" s" bool" RETURN-MEET
   s" an again pass that changes it" T-LABEL
   s" : W ( n -- ) 0 >r begin r> drop true >r again ;" s" rmeet-again.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" again" 1 41 40 45 REJECTED-AT
   0 s" message" s" return stack: the loop's back edge changes the return cells from n to bool" FIELD=
   s" n" s" bool" RETURN-MEET
   s" a while repeat pass that changes it" T-LABEL
   s" : W ( n -- ) 0 >r begin r> drop true >r 1 - dup 0= while repeat drop r> drop ;"
      s" rmeet-repeat.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" repeat" 1 58 57 63 REJECTED-AT
   0 s" message" s" return stack: the loop's back edge changes the return cells from n to bool" FIELD=
   s" n" s" bool" RETURN-MEET
   s" a ?do loop pass that changes it" T-LABEL
   s" : W ( n -- ) 0 >r 3 0 ?do r> drop true >r loop drop r> drop ;" s" rmeet-loop.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" loop" 1 43 42 46 REJECTED-AT
   0 s" message" s" return stack: the loop's back edge changes the return cells from n to bool" FIELD=
   s" n" s" bool" RETURN-MEET
   s" an if arm that changes it" T-LABEL
   s" : W ( n -- ) 0 >r 0= if r> drop true >r then r> drop ;" s" rmeet-then.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" then" 1 41 40 44 REJECTED-AT
   0 s" message" s" return stack: the paths that meet here leave different return cells, bool and n" FIELD=
   s" bool" s" n" RETURN-MEET
   s" an exit that leaves a changed return cell" T-LABEL
   s" : W ( n -- ) 0 >r 0= if r> drop true >r exit then r> drop ;" s" rmeet-exit.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" ;" 1 59 58 59 REJECTED-AT
   0 s" message" s" return stack: the paths that meet here leave different return cells, nothing and bool" FIELD=
   s" (nothing)" s" bool" RETURN-MEET
   s" an exit from a definer's head that leaves a changed return cell" T-LABEL
   s" : D ( n -- ) create 0 >r 0= if r> drop true >r exit then r> drop does> ( -- ) drop ;"
      s" rmeet-exit-does.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" does>" 1 66 65 70 REJECTED-AT
   0 s" message" s" return stack: the paths that meet here leave different return cells, nothing and bool" FIELD=
   s" (nothing)" s" bool" RETURN-MEET
   s" a body that leaves a return cell the signature does not declare" T-LABEL
   s" : X ( n | U -- | U ) >r ;" s" rmeet-decl.f" LINE-FIXTURE
   s" E-RETURN-STACK" s" >r" 1 22 21 23 REJECTED-AT
   0 s" message" s" return stack: the signature declares nothing on the return stack at exit; the body leaves n" FIELD=
   s" (nothing)" s" n" RETURN-MEET ;

\ A body that ends short of its signature shows its rows as they stood before
\ the end check: the binds that check made before it failed are taken back.
: END-SHORT ( str str str str str -- ) {: msg:str exp:str act:str inf:str help:str :}
   0 s" message" msg FIELD=
   0 s" expected" exp NOTE=
   0 s" found" act NOTE=
   0 s" inferred" inf NOTE=
   0 s" help" help FIELD= ;
: TEST-END-PINNED ( -- )
   s" a body one cell short of a new type variable" T-LABEL
   s" : Y ( a -- a a b ) dup ;" s" end-pin-var.f" LINE-FIXTURE
   s" E-MISMATCH" s" dup" 1 20 19 22 REJECTED-AT
   s" Y ends with a a on the stack; its signature promises a a b"
   s" a a b" s" a a" s" a -- a a"
   s" leave a a b after `dup`, or declare ( a -- a a )" END-SHORT
   s" a body one cell short of an integer" T-LABEL
   s" : Y ( a -- a a n ) dup ;" s" end-pin-int.f" LINE-FIXTURE
   s" E-MISMATCH" s" dup" 1 20 19 22 REJECTED-AT
   s" Y ends with a a on the stack; its signature promises a a n"
   s" a a n" s" a a" s" a -- a a"
   s" leave a a n after `dup`, or declare ( a -- a a )" END-SHORT
   s" a body short of a cell below its own and one above" T-LABEL
   s" : Y ( a -- c a a b ) dup ;" s" end-pin-both.f" LINE-FIXTURE
   s" E-MISMATCH" s" dup" 1 22 21 24 REJECTED-AT
   s" Y ends with a a on the stack; its signature promises c a a b"
   s" c a a b" s" a a" s" a -- a a"
   s" leave c a a b after `dup`, or declare ( a -- a a )" END-SHORT ;

\ The help is one line: its leave part letters a row the declaration or the
\ rejection's rows hold; one quotation shown twice is one holder of its row.
: TEST-END-HELP-ROWS ( -- )
   s" a help whose declaration holds the row its leave part holds" T-LABEL
   s" : Y ( [ R -- R ] -- [ R -- R ] n ) ;" s" end-help-rows.f" LINE-FIXTURE
   s" E-MISMATCH" s" ;" 1 36 35 36 REJECTED-AT
   0 s" help" s" leave [ R -- R ] n in the body, or declare ( [ R -- R ] -- [ R -- R ] )" FIELD=
   s" a help whose declaration is cut" T-LABEL
   s" defer T-NEST7 ( -- [ -- [ -- [ -- [ -- [ -- [ -- [ -- ] ] ] ] ] ] ] ) : Y ( [ R -- R ] -- [ R -- R ] n ) T-NEST7 ;"
      s" end-help-cut.f" LINE-FIXTURE
   s" E-MISMATCH" s" T-NEST7" 1 106 105 112 REJECTED-AT
   0 s" help" s" leave [ R -- R ] n after `T-NEST7`" FIELD=
   s" a quotation shown twice" T-LABEL
   s" : Z ( n -- n ) drop [: ;] dup ;" s" end-help-twice.f" LINE-FIXTURE
   s" E-MISMATCH" s" dup" 1 27 26 29 REJECTED-AT
   0 s" found" s" [ -- ] [ -- ]" NOTE=
   0 s" help" s" leave n after `dup`, or declare ( n -- [ -- ] [ -- ] )" FIELD= ;

\ A quotation's row that a quotation inside it also holds is lettered in both, and a
\ quotation is lettered alike however often its line shows it.
: TEST-FOUND-SHARED-ROW ( -- )
   s" an inferred callable whose quotations share one row" T-LABEL
   s" defer T-QR ( R [ R -- R ] -- R ) : Y ( -- n ) ['] T-QR ;"
      s" found-shared-row.f" LINE-FIXTURE
   s" E-MISMATCH" s" T-QR" 1 51 50 54 REJECTED-AT
   0 s" found" s" [ A [ A -- A ] -- A ]" NOTE=
   s" a quotation shown twice, cut at its first showing" T-LABEL
   s" defer W ( a -- [ -- a ] ) : Y ( [ R [ R -- R ] -- R ] -- n ) dup W W W W W swap ;"
      s" found-shared-cut.f" LINE-FIXTURE
   s" E-MISMATCH" s" swap" 1 76 75 79 REJECTED-AT
   0 s" found" s" [ -- [ -- [ -- [ -- [ -- [ R ? -- R ] ] ] ] ] ] [ R [ R -- R ] -- R ]" NOTE=
   s" a quotation with a stale side shown once" T-LABEL
   s" : APP ( R [ R -- S ] -- S ) execute ; : Y ( R [ R -- R ] [ S -- R ] -- R n ) {: g :} catch drop g dup >r APP r> ;"
      s" found-stale-once.f" LINE-FIXTURE
   s" E-MISMATCH" s" r>" 1 110 109 111 REJECTED-AT
   0 s" found" s" [ stale<R> -- R ]" NOTE= ;

\ A callable that runs on a row below another value is found with that value:
\ `[ -- ]` alone would read as the expected callable.
: TEST-RUN-ROW-SHOWN ( -- )
   s" a callable behind a pointer found over a value between it and its row" T-LABEL
   s" : X ( R ^[ R -- R ] -- R ) @ execute ; : Y ( R ^[ R -- R ] -- R ) 5 swap X drop ;"
      s" run-row-ptr.f" LINE-FIXTURE
   s" E-MISMATCH" s" X" 1 74 73 74 REJECTED-AT
   0 s" expected" s" ^[ R -- R ]" NOTE=
   0 s" found" s" n ^[ R -- R ]" NOTE= ;

\ A stack word moves or drops an open layout whatever else is among its
\ operands, a proof or an expanded layout included; the layout is one cell, so
\ a call that binds it wider is rejected at the call.
: TEST-OPEN-LAYOUT-XPORT ( -- )
   s" an open layout under swap, called with a wider one" T-LABEL
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE : X ( rvbox<a> n -- n rvbox<a> ) swap ; : Y ( rvbox<pr2> n -- n rvbox<pr2> ) X ;"
      s" open-layout.f" LINE-FIXTURE
   s" E-MISMATCH" s" X" 1 163 162 163 REJECTED-AT
   s" an open layout beside a proof under swap, called with a wider one" T-LABEL
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE : X ( rvbox<a> -- n rvbox<a> ) [: ;] catch swap ; : Y ( rvbox<pr2> -- n rvbox<pr2> ) X ;"
      s" open-layout-proof.f" LINE-FIXTURE
   s" E-MISMATCH" s" X" 1 171 170 171 REJECTED-AT
   s" an open layout beside an expanded layout under swap, called with a wider one" T-LABEL
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE : X ( rvbox<a> pr2 -- pr2 rvbox<a> ) swap ; : Y ( rvbox<pr2> pr2 -- pr2 rvbox<pr2> ) X ;"
      s" open-layout-pr2.f" LINE-FIXTURE
   s" E-MISMATCH" s" X" 1 171 170 171 REJECTED-AT
   s" a stale open layout under drop, a non-linear family first, called with a wider one" T-LABEL
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE : ID ( rvbox<a> -- rvbox<a> ) ; : X ( pr2 rvbox<a> bool -- pr2 ) [: ( rvbox<a> bool -- rvbox<a> bool ) >r ID r> dup if 1 throw then ;] catch drop drop drop ; : Y ( pr2 rvbox<pr2> bool -- pr2 ) X ;"
      s" open-layout-stale-pr2.f" LINE-FIXTURE
   s" E-MISMATCH" s" X" 1 279 278 279 REJECTED-AT
   0 s" family" s" rvbox" NOTE=
   s" a stale open layout in a locals capture" T-LABEL
   s" STRUCTURE rvbox<a> FIELD v a ;STRUCTURE : X ( rvbox<a> rvbox<a> bool -- rvbox<a> ) [: ( rvbox<a> rvbox<a> bool -- rvbox<a> rvbox<a> bool ) >r swap r> dup if 1 throw then ;] catch drop drop {: x :} ;"
      s" open-layout-stale-local.f" LINE-FIXTURE
   s" E-STALE-READ" s" :}" 1 195 194 196 REJECTED-AT ;

\ A found top value wider than the expected one shows the values below it, as
\ many values as expected shows.
: TEST-WIDE-FOUND ( -- )
   s" a call whose found top value is wider than expected's" T-LABEL
   s" STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE STRUCTURE box<a> FIELD v a ;STRUCTURE : T ( n box<n> -- ) 2drop ; : X ( n box<pr2> -- ) T ;"
      s" wide-found.f" LINE-FIXTURE
   s" E-MISMATCH" s" T" 1 134 133 134 REJECTED-AT
   0 s" expected" s" n box<n>" NOTE=
   0 s" found" s" n box<pr2>" NOTE= ;

variable PROGRAMS
8 constant PRELUDE-LINES                 \ LIT-LINES's lines

\ The prelude the literal programs share.
: LIT-LINES ( -- )
   0 PROGRAMS !
   SB-RESET
   s" : U8C ( u8 -- ) drop ;" SB-APPEND LF+
   s" : U16C ( u16 -- ) drop ;" SB-APPEND LF+
   s" : U32C ( u32 -- ) drop ;" SB-APPEND LF+
   s" : I64C ( i64 -- ) drop ;" SB-APPEND LF+
   s" : NC ( n -- ) drop ;" SB-APPEND LF+
   s" : EQ2 ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : PT ( t ^t -- ) 2drop ;" SB-APPEND LF+
   s" : K ( a b [ a b -- ] -- ) execute ;" SB-APPEND LF+ ;

\ Adds the program TEXT on a line of its own, in a package of its own: one check
\ judges them all.
: LIT+ ( str -- )
   {: text:str :}
   s" package LIT" SB-APPEND  PROGRAMS @ FMT:SB-U  s"  " SB-APPEND
   text SB-APPEND  s"  ;package" SB-APPEND LF+
   PROGRAMS @ 1 + PROGRAMS ! ;

\ The next program's one record is E-MISMATCH, on its line, for WHY.
: LIT-REJECTED ( str str -- )
   {: text:str why:str :}
   text T-LABEL
   PROGRAMS @ {: k:n :}
   GJA-LINE# @ k > dup TTRUE 0= IF EXIT THEN
   k s" code" s" E-MISMATCH" FIELD=
   k s" message" why FIELD=
   k GJA-LINE$ GJA-PARSE s" line" PRELUDE-LINES k + 1 + INT-FIELD=
   k 1 + PROGRAMS ! ;

\ A number literal in a body passes into a fixed-width input or output only when
\ it fits; its fact rides stack words, the return stack, a local and equal joins.
\ A constant's value counts as a literal's, here and at top level.
\ Hands each program and the message of its rejection to q.
: LIT-PROGRAMS ( [ str str -- ] -- ) {: q :}
   s" : X ( -- ) -1 U8C ;" s" literal `-1` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( -- ) 256 U8C ;" s" literal `256` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( -- ) 65536 U16C ;"
   s" literal `65536` does not fit `u16` (`0`..`65535`)" q execute
   s" : X ( -- ) 4294967296 U32C ;"
   s" literal `4294967296` does not fit `u32` (`0`..`4294967295`)" q execute
   s" : X ( -- ) 300 dup U8C drop ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( -- ) 0 300 swap drop U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( -- ) 300 >r r> U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( bool -- ) if 300 else 300 then U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( ^u16 -- ) 70000 swap ! ;"
   s" literal `70000` does not fit `u16` (`0`..`65535`)" q execute
   \ The callable's variable takes `u16` from the pointee, which is demanded; a
   \ rule that treats every link between variables as provided accepts this.
   s" : X ( ^u16 -- ) 70000 swap [: PT ;] K ;"
   s" literal `70000` does not fit `u16` (`0`..`65535`)" q execute
   s" : X ( -- ) 300 {: c :} c U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" 300 constant K300 : X ( -- ) K300 U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   \ A literal's variable climbs to the lowest type above `u8` that the literal
   \ fits, whichever argument binds it first.
   s" : PICK-A ( a a -- a ) drop ; : X ( u8 -- bool ) 300 swap PICK-A ;"
   s" X ends with u16 on the stack; its signature promises bool" q execute
   s" : PICK-A ( a a -- a ) drop ; : X ( u8 -- bool ) 300 PICK-A ;"
   s" X ends with u16 on the stack; its signature promises bool" q execute
   s" : PICK-A ( a a -- a ) drop ; : X ( u8 -- bool ) 5 swap PICK-A ;"
   s" X ends with u8 on the stack; its signature promises bool" q execute
   s" : PICK-A ( a a -- a ) drop ; : X ( u8 -- bool ) 5 PICK-A ;"
   s" X ends with u8 on the stack; its signature promises bool" q execute
   \ A quotation's literal keeps its value in the quotation's type and through a
   \ run of it.
   s" : X ( -- [ -- u8 ] ) [: 300 ;] ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : Q8 ( [ -- u8 ] -- ) drop ; : X ( -- ) [: 300 ;] Q8 ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( -- u8 ) [: 300 ;] execute ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( -- ) [: 1 300 ;] execute U8C U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   s" : X ( bool -- ) if [: 300 ;] else [: 300 ;] then execute U8C ;"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute
   \ A native cell after arithmetic, or a merge holding a number that does not
   \ fit, is not proof of a byte.
   s" : X ( -- ) 300 1 - U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( bool -- ) if 5 else 300 then U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( -- ) 300 begin dup U8C 1+ dup 310 = until drop ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( u8 -- u8 ) [: 1 + ;] execute ;"
   s" X ends with n on the stack; its signature promises u8" q execute
   s" : X ( bool -- ) if [: 300 ;] else [: 3 ;] then execute U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( bool -- ) if [: 3 ;] else [: 300 ;] then execute U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( bool -- ) if [: [: 300 ;] ;] else [: [: 3 ;] ;] then execute execute U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( -- ) [: 300 ;] 2 0 ?do drop [: 3 ;] loop execute U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( -- ) [: 3 ;] 2 0 ?do drop [: 300 ;] loop execute U8C ;"
   s" `U8C` takes u8; the stack holds n" q execute
   s" : X ( n -- u8 ) 0 > if 1 else 300 then ;"
   s" X ends with n on the stack; its signature promises u8" q execute
   s" : X ( n -- u8 ) 0 > if -1 else 5 then ;"
   s" X ends with n on the stack; its signature promises u8" q execute
   s" : X ( u8 n -- u8 ) 0 > if drop 300 then ;"
   s" X ends with n on the stack; its signature promises u8" q execute
   \ A rejection at top level ends the source, so this program is the last.
   s" 300 constant K300 K300 U8C"
   s" literal `300` does not fit `u8` (`0`..`255`)" q execute ;

: TEST-LITERAL-REJECTED ( -- )
   LIT-LINES  [: drop LIT+ ;] LIT-PROGRAMS
   s" literal-rejected.f" FIXTURE!
   CHECK
   GJA-LINE# @ PROGRAMS @ T=
   0 PROGRAMS !  [: LIT-REJECTED ;] LIT-PROGRAMS ;

: TEST-LITERAL-ACCEPTED ( -- )
   s" number literals that fit their use" T-LABEL
   LIT-LINES
   s" : X ( -- ) 255 U8C ;" LIT+
   s" : X ( -- ) 0 U8C ;" LIT+
   s" : X ( -- ) -1 I64C ;" LIT+
   s" : X ( -- ) -1 NC ;" LIT+
   s" : X ( -- ) 300 1 - >U8 U8C ;" LIT+
   s" : X ( ^u16 -- ) 65 swap ! ;" LIT+
   s" : X ( bool -- ) if 5 else 300 then >U8 U8C ;" LIT+
   \ A carried native cell needs an explicit conversion at its byte use.
   s" : X ( -- ) 300 begin dup >U8 U8C 1+ dup 310 = until drop ;" LIT+
   s" : X ( -- ) 0 begin drop 5 dup 3 = until drop ;" LIT+
   s" : X ( -- ) 300 0 swap drop U8C ;" LIT+
   \ Numbers that meet at a join or an exit, each fitting, pass into a declared
   \ output, as does one that meets a value of that output's type.
   s" : X ( n -- u8 ) 0 > if 1 else 65 then ;" LIT+
   s" : X ( n -- u8 ) 0 > if 1 exit then 65 ;" LIT+
   s" : X ( u8 n -- u8 ) 0 > if drop 65 then ;" LIT+
   \ Such a join keeps its own type, which a loop that carries it holds.
   s" : X ( u8 n -- n ) 0 > if drop 65 then begin 1+ dup 100 > until ;" LIT+
   \ A variable the stack's own cell binds climbs to the lowest type above `u8`
   \ that the literal fits, whichever argument binds it first.
   s" : X ( u8 -- ) 300 EQ2 ;" LIT+
   s" : X ( u8 -- ) 300 swap EQ2 ;" LIT+
   \ Through a callable's shared variable the `u8` still comes from the stack's
   \ cell: the chain is provided as its last variable is.
   s" : X ( u8 -- ) 300 [: EQ2 ;] K ;" LIT+
   s" : X ( u8 -- ) 300 swap [: EQ2 ;] K ;" LIT+
   \ A chain the pointee demands still admits a literal that fits.
   s" : X ( ^u16 -- ) 65 swap [: PT ;] K ;" LIT+
   s" 255 constant K255 : X ( -- ) K255 U8C ;" LIT+
   s" 255 constant K255 K255 U8C" LIT+
   s" : X ( -- [ -- u8 ] ) [: 255 ;] ;" LIT+
   s" : X ( -- [ -- u16 ] ) [: 300 ;] ;" LIT+
   s" : X ( -- ) [: 255 ;] execute U8C ;" LIT+
   s" : X ( u8 -- u8 ) [: 1 + >U8 ;] execute ;" LIT+
   \ Across paths, only the explicit conversion makes the resulting cell a byte.
   s" : X ( bool -- ) if [: 300 ;] else [: 3 ;] then execute >U8 U8C ;" LIT+
   s" : X ( bool -- ) if [: 3 ;] else [: 300 ;] then execute >U8 U8C ;" LIT+
   s" : X ( bool -- ) if [: [: 300 ;] ;] else [: [: 3 ;] ;] then execute execute >U8 U8C ;"
   LIT+
   s" : X ( -- ) [: 300 ;] 2 0 ?do drop [: 3 ;] loop execute >U8 U8C ;" LIT+
   s" : X ( -- ) [: 3 ;] 2 0 ?do drop [: 300 ;] loop execute >U8 U8C ;" LIT+
   s" literal-accepted.f" FIXTURE!
   CERTIFIED ;

: TEST-LITERAL-FIT ( -- )
   TEST-LITERAL-REJECTED
   TEST-LITERAL-ACCEPTED ;

\ A word compiled once that moves a cell through `^t`, or a literal's `@` or `!`
\ through its input, is rejected where a call binds `t` to a sub-cell type the
\ cell would overrun.
: NARROW-FIXTURE ( str -- )
   {: text:str :}
   SB-RESET
   s" : G ( ^t -- t ) @ ;" SB-APPEND LF+
   s" : S ( t ^t -- ) ! ;" SB-APPEND LF+
   s" : M ( t -- t ) dup drop ;" SB-APPEND LF+
   text SB-APPEND LF+
   s" narrow.f" FIXTURE! ;

: NARROW-REJECTED ( str str -- )
   {: text:str why:str :}
   text T-LABEL
   text NARROW-FIXTURE
   CHECK
   s" E-MISMATCH" REJECTED-AS
   0 s" message" why FIELD= ;

: NARROW-ACCEPTED ( str -- )
   {: text:str :}
   text T-LABEL
   text NARROW-FIXTURE
   CERTIFIED ;

: TEST-NARROW-CALL ( -- )
   s" : C ( ^u8 -- u8 ) G ;"
   s" `t` in `G`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u8` takes 1 byte"
   NARROW-REJECTED
   s" : C ( ^u16 -- u16 ) G ;"
   s" `t` in `G`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u16` takes 2 bytes"
   NARROW-REJECTED
   0 s" help" s" call it with a type one cell wide in place of `u16`, such as `n`" FIELD=
   s" : C ( ^u32 -- u32 ) G ;"
   s" `t` in `G`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u32` takes 4 bytes"
   NARROW-REJECTED
   s" : C ( ^bool -- bool ) G ;"
   s" `t` in `G`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `bool` takes 1 byte"
   NARROW-REJECTED
   s" : C ( ^char -- char ) G ;"
   s" `t` in `G`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `char` takes 1 byte"
   NARROW-REJECTED
   s" : C ( u16 ^u16 -- ) S ;"
   s" `t` in `S`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u16` takes 2 bytes"
   NARROW-REJECTED ;

\ An undeclared cell's address at a narrow pointer is rejected at the word it
\ reaches, with the declaration or the `byte-view` that fixes it.
: TEST-NARROW-RAW ( -- )
   s" variable F : SET16 ( ^u16 -- ) 5 swap ! ; : C ( -- ) F SET16 ;"
   s" `SET16` gives an undeclared cell, whose `@` and `!` move the whole cell, a narrower type; `u16` takes 2 bytes"
   NARROW-REJECTED
   0 s" SET16" 4 56 121 126 AT
   0 s" help" s" declare the cell with its type, as `TYPED-VARIABLE NAME u16`" FIELD=
   s" create B 8 allot : S8 ( ^u8 -- ) 65 swap c! ; : C ( -- ) B dup @ drop S8 ;"
   s" `S8` gives an undeclared cell, whose `@` and `!` move the whole cell, a narrower type; `u8` takes 1 byte"
   NARROW-REJECTED
   0 s" S8" 4 71 136 138 AT
   0 s" help" s" convert the cell's address with `byte-view` before its byte use, as `NAME byte-view c@`" FIELD= ;

\ A quotation literal's declared effect binds its pointee before `execute`
\ meets the cell.
: TEST-NARROW-RAW-QUOT ( -- )
   s" variable F : C ( -- ) F [: ( ^u16 -- ) 5 swap ! ;] execute ;"
   s" `execute` gives an undeclared cell, whose `@` and `!` move the whole cell, a narrower type; `u16` takes 2 bytes"
   NARROW-REJECTED ;

: TEST-NARROW-LITERAL ( -- )
   s" : R ( ^u32 [ ^u32 -- u32 ] -- u32 ) execute ; : B ( ^u32 -- u32 ) [: @ ;] R ;"
   s" `a` is stored as one cell, because the word moves it through memory or places a member by its width; `u32` takes 4 bytes"
   NARROW-REJECTED ;

\ `0=` makes its operand one cell and a mover only moves it: neither moves a
\ cell through memory.
: TEST-NARROW-ACCEPTED ( -- )
   s" : C ( u16 -- bool ) 0= ;" NARROW-ACCEPTED
   s" : C ( u16 -- u16 ) M ;" NARROW-ACCEPTED
   s" : C ( ^n -- n ) G ;" NARROW-ACCEPTED ;

\ `atomic@`, `atomic-cas` and the one-cell stores move a whole cell, so a
\ sub-cell pointee is rejected at the token.
: TEST-NARROW-ATOMIC ( -- )
   s" : C ( ^u16 -- u16 ) atomic@ ;"
   s" `atomic@` moves a whole cell at a time; `u16` takes 2 bytes"
   NARROW-REJECTED
   s" : C ( ^bool -- bool ) atomic@ ;"
   s" `atomic@` moves a whole cell at a time; `bool` takes 1 byte"
   NARROW-REJECTED
   0 s" help" s" give `atomic@` a pointer to a cell-wide type, as `^n`, in place of `^bool`" FIELD=
   s" : C ( u16 ^u16 -- ) atomic! ;"
   s" `atomic!` moves a whole cell at a time; `u16` takes 2 bytes"
   NARROW-REJECTED
   0 s" help" s" give `atomic!` a pointer to a cell-wide type, as `^n`, in place of `^u16`" FIELD=
   s" create SRC 1 allot : C SRC c@ swap atomic! ;"
   s" `atomic!` moves a whole cell at a time; `u8` takes 1 byte"
   NARROW-REJECTED
   s" : C ( u16 u16 ^u16 -- u16 ) atomic-cas ;"
   s" `atomic-cas` moves a whole cell at a time; `u16` takes 2 bytes"
   NARROW-REJECTED
   s" : C ( ^n -- n ) atomic@ ;" NARROW-ACCEPTED ;

\ A word compiled once over an open receiver places a member at the offset that
\ counts `a` as one cell of storage, so a call binding `a` narrower is rejected.
: MEMBER-NARROW-FIXTURE ( str -- )
   {: text:str :}
   SB-RESET
   s" STRUCTURE bx<t> DERIVE addr FIELD c u8 FIELD d t FIELD e n ;STRUCTURE" SB-APPEND LF+
   s" : GET-E ( ^bx<a> -- n ) BX:E @ ;" SB-APPEND LF+
   s" : D-ADDR ( ^bx<a> -- ^a ) BX:D ;" SB-APPEND LF+
   text SB-APPEND LF+
   s" member-narrow.f" FIXTURE! ;

: MEMBER-NARROW-REJECTED ( str str -- )
   {: text:str why:str :}
   text T-LABEL
   text MEMBER-NARROW-FIXTURE
   CHECK
   s" E-MISMATCH" REJECTED-AS
   0 s" message" why FIELD= ;

: TEST-NARROW-MEMBER ( -- )
   s" : C ( ^bx<u32> -- n ) GET-E ;"
   s" `a` in `GET-E`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u32` takes 4 bytes"
   MEMBER-NARROW-REJECTED
   0 s" help" s" call it with a type one cell wide in place of `u32`, such as `n`" FIELD=
   s" : C ( ^bx<u32> -- ^u32 ) D-ADDR ;"
   s" `a` in `D-ADDR`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u32` takes 4 bytes"
   MEMBER-NARROW-REJECTED
   s" : C ( ^bx<u8> -- n ) GET-E ;"
   s" `a` in `GET-E`'s effect is stored as one cell, because the word moves it through memory or places a member by its width; `u8` takes 1 byte"
   MEMBER-NARROW-REJECTED
   s" : C ( ^bx<n> -- n ) GET-E ;" T-LABEL
   s" : C ( ^bx<n> -- n ) GET-E ;" MEMBER-NARROW-FIXTURE
   CERTIFIED ;

\ zth keeps its declared stride from u32 up, so a word compiled once over an
\ open receiver stores `a` in at least 4 bytes.
: STRIDE-NARROW-FIXTURE ( str -- )
   {: text:str :}
   SB-RESET
   s" STRUCTURE zth<t> DERIVE addr FIELD p n FIELD a t FIELD b u16 FIELD c u16 FIELD d u16 ;STRUCTURE" SB-APPEND LF+
   s" : G ( ^zth<a> n -- ^zth<a> ) ZTH:AT ;" SB-APPEND LF+
   text SB-APPEND LF+
   s" stride-narrow.f" FIXTURE! ;

: TEST-NARROW-STRIDE ( -- )
   s" : C ( ^zth<u16> n -- ^zth<u16> ) G ;" T-LABEL
   s" : C ( ^zth<u16> n -- ^zth<u16> ) G ;" STRIDE-NARROW-FIXTURE
   CHECK
   s" E-MISMATCH" REJECTED-AS
   0 s" message" s" `a` in `G`'s effect is stored in at least 4 bytes, because the word places a member by its width; `u16` takes 2 bytes" FIELD=
   0 s" help" s" call it with a type at least 4 bytes wide in place of `u16`" FIELD= ;

: TEST-NARROW-POINTEE ( -- )
   TEST-NARROW-CALL
   TEST-NARROW-RAW
   TEST-NARROW-RAW-QUOT
   TEST-NARROW-LITERAL
   TEST-NARROW-ACCEPTED
   TEST-NARROW-ATOMIC
   TEST-NARROW-MEMBER
   TEST-NARROW-STRIDE ;

\ A match whose scrutinee does not fit, and a match or case one of whose
\ branches fails, still has live words that the load compiles.
: TEST-LIVE-BRANCHES ( -- )
   s" an undefined word in a match whose scrutinee does not fit" T-LABEL
   s" SUMTYPE mres VARIANT ok n ;VARIANT ;SUMTYPE : X ( n -- n ) MATCH mres ok OF FIRST ENDOF ;MATCH SECOND ;"
      s" scrutinee-first.f" LINE-FIXTURE
   s" E-UNDEFINED" s" FIRST" 1 77 76 81 REJECTED-AT
   s" an undefined word after that match" T-LABEL
   s" SUMTYPE mres VARIANT ok n ;VARIANT ;SUMTYPE : X ( n -- n ) MATCH mres ok OF 1 ENDOF ;MATCH SECOND ;"
      s" scrutinee-after.f" LINE-FIXTURE
   s" E-UNDEFINED" s" SECOND" 1 92 91 97 REJECTED-AT
   s" an undefined word after a match branch that fails" T-LABEL
   s" SUMTYPE mres VARIANT ok n ;VARIANT ;SUMTYPE : X ( mres -- n ) MATCH mres ok OF 1 c@ ENDOF ;MATCH NOPE ;"
      s" match-branch-after.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 98 97 101 REJECTED-AT
   s" an undefined word after a case branch that fails" T-LABEL
   s" : X ( n -- n ) CASE 1 OF 1 c@ ENDOF ENDCASE NOPE ;" s" case-branch-after.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 45 44 48 REJECTED-AT ;

\ A `( … )` straight after `[:` binds the literal's body at `;]` and its caller,
\ shares the enclosing letters and ends its own at `;]`; any other stays a comment.
: TEST-QUOT-DECL ( -- )
   s" a declared literal that ends short of its outputs" T-LABEL
   s" : C 7 [: ( ^u16 ^u16 -- n n n ) drop ;] execute ;" s" qdecl-end.f" LINE-FIXTURE
   s" E-MISMATCH" s" ;]" 1 38 37 39 REJECTED-AT
   0 s" message" s" the quotation literal ends with ^u16 on the stack; its signature promises n n n" FIELD=
   s" a declared literal in a does> clause, as in a body" T-LABEL
   s" : MK ( -- ) create 0 , does> ( -- n ) @ 7 [: ( ^u16 ^u16 -- n n n ) drop ;] execute ;" s" qdecl-does.f" LINE-FIXTURE
   s" E-MISMATCH" s" ;]" 1 74 73 75 REJECTED-AT
   0 s" message" s" the quotation literal ends with ^u16 on the stack; its signature promises n n n" FIELD=
   s" a declared literal that reaches below its inputs" T-LABEL
   s" : C ( -- ) 7 [: ( -- ) drop ;] execute ;" s" qdecl-under.f" LINE-FIXTURE
   s" E-INPUT-UNDERFLOW" s" drop" 1 24 23 27 REJECTED-AT
   0 s" message" s" input underflow: the call takes more cells than the quotation literal's declared inputs leave (needs 1, has 0)" FIELD=
   0 s" label" s" reaches below the quotation literal's inputs" FIELD=
   0 s" help" s" push the missing inputs before the call, or declare them in the quotation literal's signature" FIELD=
   s" a declared literal's C2 entry that reaches below its inputs" T-LABEL
   s" require src/lib/c2-memory.f : C ( -- ) [: ( -- ) C2-MEM:WITH-READ ;] drop ;" s" qdecl-c2-under.f" LINE-FIXTURE
   s" E-INPUT-UNDERFLOW" s" C2-MEM:WITH-READ" 1 50 49 65 REJECTED-AT
   0 s" message" s" input underflow: the call takes more cells than the quotation literal's declared inputs leave (needs 3, has 0)" FIELD=
   0 s" label" s" reaches below the quotation literal's inputs" FIELD=
   0 s" help" s" push the missing inputs before the call, or declare them in the quotation literal's signature" FIELD=
   s" an undeclared literal's C2 entry that reaches below its inputs" T-LABEL
   s" require src/lib/c2-memory.f : C ( -- ) [: C2-MEM:WITH-READ ;] drop ;" s" qundecl-c2-under.f" LINE-FIXTURE
   s" E-INPUT-UNDERFLOW" s" C2-MEM:WITH-READ" 1 43 42 58 REJECTED-AT
   0 s" message" s" input underflow: the call takes more cells than the quotation literal's inputs leave (needs 3, has 0)" FIELD=
   0 s" label" s" reaches below the quotation literal's inputs" FIELD=
   0 s" help" s" push the missing inputs before the call, or declare them in a signature after `[:`" FIELD=
   s" a step rejected in a declared literal notes the literal's effects" T-LABEL
   s" : C ( n -- n ) [: ( n -- ) c@ drop ;] drop ;" s" qdecl-notes.f" LINE-FIXTURE
   s" E-MISMATCH" s" c@" 1 28 27 29 REJECTED-AT
   0 s" declared" s" n --" NOTE=
   0 s" inferred" s" n -- n" NOTE=
   s" a step rejected in an undeclared literal notes no declaration" T-LABEL
   s" : C ( n -- n ) [: 1 c@ drop ;] drop ;" s" qundecl-notes.f" LINE-FIXTURE
   s" E-MISMATCH" s" c@" 1 21 20 22 REJECTED-AT
   0 s" declared" NOTE-ABSENT
   0 s" inferred" s" -- n" NOTE=
   s" a declared literal's caller" T-LABEL
   s" : C ( -- ) 7 [: ( ^u16 -- ) drop ;] execute ;" s" qdecl-caller.f" LINE-FIXTURE
   s" E-MISMATCH" s" execute" 1 37 36 43 REJECTED-AT
   s" a declared literal over an enclosing letter" T-LABEL
   s" : F ( a -- ) {: x:a :} [: ( -- a ) x ;] execute drop ;" s" qdecl-outer.f" LINE-FIXTURE
   CERTIFIED
   s" a declared literal's output family over an enclosing letter mints nothing" T-LABEL
   s" NEWTYPE key<a> : F ( key<a> -- key<a> ) {: x:key<a> :} [: ( -- key<a> ) x ;] execute ;" s" qdecl-outer-fam.f" LINE-FIXTURE
   CERTIFIED
   s" a declared literal's own letter minted into a family" T-LABEL
   s" NEWTYPE key<a> : F ( -- ) [: ( -- key<b> ) 1 throw ;] drop ;" s" qdecl-own-fam.f" LINE-FIXTURE
   s" E-NONPARAMETRIC-EFFECT" s" ;]" 1 52 51 53 REJECTED-AT
   0 s" message" s" declared type variable `b` is minted into family `key` but is unbound in the inputs; a quotation literal cannot mint a phantom of input-unrelated type" FIELD=
   s" a definition's own mint after a declared literal" T-LABEL
   s" NEWTYPE key<a> : F ( -- key<b> ) [: ( -- ) ;] drop 1 throw ;" s" qdef-mint-after-qdecl.f" LINE-FIXTURE
   s" E-NONPARAMETRIC-EFFECT" s" throw" 1 54 53 58 REJECTED-AT
   0 s" message" s" declared type variable `b` is minted into family `key` but is unbound in the inputs; a checked definition cannot mint a phantom of input-unrelated type" FIELD=
   s" a declared literal's letter the definition binds is the definition's" T-LABEL
   s" : G ( a -- a ) {: x:a :} x [: ( a -- a ) drop x ;] execute ;" s" qdecl-shared.f" LINE-FIXTURE
   CERTIFIED
   s" a declared literal's own letter made the definition's" T-LABEL
   s" : G ( a -- a ) {: x:a :} x [: ( b -- b ) drop x ;] execute ;" s" qdecl-alias.f" LINE-FIXTURE
   s" E-NONPARAMETRIC-EFFECT" s" ;]" 1 49 48 50 REJECTED-AT
   0 s" message" s" declared type variables `b` and `a` are unified; each declared quantifier must stay a distinct variable" FIELD=
   s" a declared literal that stays parametric" T-LABEL
   s" : C ( -- ) [: ( a b -- b a ) swap ;] drop ;" s" qdecl-param.f" LINE-FIXTURE
   CERTIFIED
   s" a declared literal's own row letter" T-LABEL
   s" : G ( -- ) [: ( R n -- R ) drop ;] drop ;" s" qdecl-row.f" LINE-FIXTURE
   CERTIFIED
   s" a declared literal that unifies its row letters" T-LABEL
   s" : G ( -- ) [: ( R n -- S ) drop ;] drop ;" s" qdecl-row-alias.f" LINE-FIXTURE
   s" E-NONPARAMETRIC-EFFECT" s" ;]" 1 33 32 34 REJECTED-AT
   0 s" message" s" declared row variable `R` and row `S` are unified; each declared row must stay a distinct row variable" FIELD=
   s" a declared literal that specializes its letter" T-LABEL
   s" : C ( -- ) [: ( a -- a ) 1 + ;] drop ;" s" qdecl-nonparam.f" LINE-FIXTURE
   s" E-NONPARAMETRIC-EFFECT" s" ;]" 1 30 29 31 REJECTED-AT
   0 s" message" s" declared type variable `a` is specialized to a concrete type; a declared effect must stay parametric over its quantifier" FIELD=
   s" a declared literal's u16 read, run" T-LABEL
   s" STRUCTURE pr16 DERIVE addr FIELD lo u16 FIELD hi u16 ;STRUCTURE TYPED-VARIABLE P pr16 : C ( ^u16 -- u16 ) [: ( ^u16 -- u16 ) @ ;] execute ; : RUN ( -- ) $1111 P PR16:LO ! $2222 P PR16:HI ! P PR16:LO C $1111 <> if 1 throw then ; RUN"
      s" qdecl-u16.f" LINE-FIXTURE
   CERTIFIED
   s" a declared literal's seeded input after catch" T-LABEL
   s" : R ( ^u8 -- n ) [: ( ^u8 -- ^u8 ) dup c@ 65 = if 7 throw then ;] catch drop c@ ;" s" qdecl-catch.f" LINE-FIXTURE
   CERTIFIED
   s" an undeclared literal and a comment mid-body" T-LABEL
   s" : C ( n -- n ) [: dup ( n n n -- ) drop ;] execute ;" s" qdecl-mid.f" LINE-FIXTURE
   CERTIFIED
   s" a nested declared literal after a mid-body comment" T-LABEL
   s" : C ( n -- n ) [: ( n -- n ) dup ( mid ) drop [: ( n -- n n ) dup ;] execute drop ;] execute ;" s" qdecl-nest.f" LINE-FIXTURE
   CERTIFIED
   s" : C ( n -- n ) [: ( n -- n ) dup ( mid ) drop [: ( n -- n ) dup ;] execute drop ;] execute ;" s" qdecl-nest-bad.f" LINE-FIXTURE
   s" E-MISMATCH" s" ;]" 1 65 64 66 REJECTED-AT
   0 s" help" s" leave n after `;]`, or declare ( n -- n n )" FIELD=
   s" the definition's letters in [type] after a declared literal" T-LABEL
   s" STRUCTURE ph<a> DERIVE addr FIELD n n ;STRUCTURE : G ( ph<a> ph<c> -- ph<a> ph<c> width-in<c,ph<c>> ) [: ( b -- b ) ;] drop [type] ph<c> ;"
      s" qdecl-scope.f" LINE-FIXTURE
   CERTIFIED
   s" STRUCTURE ph<a> DERIVE addr FIELD n n ;STRUCTURE : G ( ph<a> -- ph<a> width-in<a,ph<a>> ) [: ( b -- b ) ;] drop [type] ph<b> ;"
      s" qdecl-scope-own.f" LINE-FIXTURE
   CERTIFIED
   s" a fresh name in a literal's declaration" T-LABEL
   s" : H ( -- ) [: ( -- ALLOC:region<fresh-region-q> ) 0 ;] drop ;" s" qdecl-fresh.f" LINE-FIXTURE
   s" E-BAD-SIGNATURE" s" fresh-region-q" 1 33 32 46 REJECTED-AT
   0 s" message" s" fresh name `fresh-region-q` in a quotation literal's declaration" FIELD=
   s" a literal's declaration that does not parse" T-LABEL
   s" : C ( n -- n ) [: ( n -- -- n ) ;] drop ;" s" qdecl-bad.f" LINE-FIXTURE
   s" E-BAD-SIGNATURE" s" --" 1 26 25 27 REJECTED-AT
   s" an unknown type in a literal's declaration" T-LABEL
   s" : C ( n -- n ) [: ( nosuchtype -- ) drop ;] drop ;" s" qdecl-unknown.f" LINE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" nosuchtype" 1 21 20 30 REJECTED-AT ;

\ A word `[']` ticks that does not exist rejects the definition at that word
\ before a signature that does not parse and before an earlier failing check.
: TEST-TICK-TARGET ( -- )
   s" a signature that does not parse and an undefined ticked word" T-LABEL
   s" : X ( n -- zz ) ['] NOPE ;" s" badsig-tick.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 21 20 24 REJECTED-AT
   s" an undefined ticked word after a trust-boundary word" T-LABEL
   s" : X ( n -- n ) evaluate ['] NOPE ;" s" unsafe-tick.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 29 28 32 REJECTED-AT
   s" an undefined ticked word alone" T-LABEL
   s" : X ( -- n ) ['] NOPE ;" s" tick-undefined.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 18 17 21 REJECTED-AT
   s" a defined ticked word" T-LABEL
   s" : X ( -- ) ['] dup drop ;" s" tick-defined.f" LINE-FIXTURE
   CERTIFIED ;

: MK-FIXTURE ( str str str -- )
   {: def:str text:str name:str :}
   SB-RESET
   def SB-APPEND LF+
   s" MK MADE" SB-APPEND LF+
   text SB-APPEND LF+
   name FIXTURE! ;

\ MK-FIXTURE whose parses: declaration counts the name MK's call reads.
: MADE-FIXTURE ( str str -- )
   {: text:str name:str :}
   s" : MK ( -- ) create ; parses: MK 1" text name MK-FIXTURE ;

: NARROW-TOP-FIXTURE ( str -- )
   {: text:str :}
   SB-RESET
   s" package NTOP" SB-APPEND LF+
   s" CAST: >GEN ( ^n -- ^t )" SB-APPEND LF+
   s" TYPED-VARIABLE CV n" SB-APPEND LF+
   s" : MARKP ( b ^a b -- ^a ) drop nip dup @ drop ;" SB-APPEND LF+
   s" : SET-FALSE ( ^bool -- ) false swap ! ;" SB-APPEND LF+
   text SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" narrow-top.f" FIXTURE! ;

\ At top level as in a word, the message names the word whose effect made the
\ variable, though each token's step saves the stack's types for the next.
: TEST-NARROW-TOP ( -- )
   s" 5 CV >GEN 6 MARKP SET-FALSE" T-LABEL
   s" 5 CV >GEN 6 MARKP SET-FALSE" NARROW-TOP-FIXTURE
   s" error[E-MISMATCH]: `a` in `MARKP`'s effect is stored as one cell" 70 LOADED ;

\ The load rejects the fixture's second NAME at AT, the first being private.
: LOADED-TWIN ( str str -- )
   {: name:str at:str :}
   s" E-DUPLICATE-DEFINITION" at 70 LOADED-AT
   SB-RESET s" `" SB-APPEND name SB-APPEND
   s" ` is already defined in this package's private section" SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

: PARSES-ONE-READER ( -- ) SB-RESET  s" : W ( -- ) parse-name drop ;" SB-APPEND LF+ ;

\ A body that reads one token bounds its declaration: `parses: W 1`, and the
\ count form reads at least one token.
: TEST-PARSES-BODY-BOUND ( -- )
   s" a parses: declaration counting no token" T-LABEL
   SB-RESET
   s" : V ( -- ) parse-name drop ; immediate" SB-APPEND LF+
   s" parses: V 0" SB-APPEND LF+
   s" : F ( -- n ) 1 V \ 2" SB-APPEND LF+
   s" ;" SB-APPEND LF+
   s" parses-zero.f" FIXTURE!
   s" V" 2 9 47 48 DECL-REJECTED
   s" a parses: count past a one-token reader" T-LABEL
   PARSES-ONE-READER
   s" parses: W 10" SB-APPEND LF+
   s" W X : Q ( -- n ) 1 2 ;" SB-APPEND LF+
   s" parses-past-one.f" FIXTURE!
   s" W" 2 9 37 38 DECL-REJECTED
   s" a parses-through: declaration on a one-token reader" T-LABEL
   PARSES-ONE-READER
   s" parses-through: W 0 ( ;W )" SB-APPEND LF+
   s" W a b ;W" SB-APPEND LF+
   s" parses-through-one.f" FIXTURE!
   s" W" 2 17 45 46 DECL-REJECTED
   s" a one-token reader declared again with a larger count" T-LABEL
   PARSES-ONE-READER
   s" parses: W 1" SB-APPEND LF+
   s" parses: W 10" SB-APPEND LF+
   s" parses-redeclared.f" FIXTURE!
   s" W" 3 9 49 50 DECL-REJECTED ;

: PARSES-TWO-READER ( -- )
   SB-RESET  s" : W ( -- ) parse-name drop parse-name drop ;" SB-APPEND LF+ ;

\ A body that reads the same count on every path bounds its declaration to that count; a
\ branch around a read or a TRUSTED: body leaves it open.
: TEST-PARSES-BODY-COUNT ( -- )
   s" a parses: count other than the two tokens the body reads" T-LABEL
   PARSES-TWO-READER
   s" parses: W 11" SB-APPEND LF+
   s" W a b" SB-APPEND LF+
   s" : X ( -- n ) ;" SB-APPEND LF+
   s" parses-past-two.f" FIXTURE!
   s" W" 2 9 53 54 DECL-REJECTED
   s" a parses: count of the two tokens the body reads" T-LABEL
   PARSES-TWO-READER
   s" parses: W 2" SB-APPEND LF+
   s" W a b" SB-APPEND LF+
   s" : X ( -- n ) 1 ;" SB-APPEND LF+
   s" parses-two.f" FIXTURE!
   s" " 0 LOADED
   s" a parses: count on a body that reads inside a branch" T-LABEL
   SB-RESET
   s" : W ( -- ) parse-name drop true IF parse-name drop THEN ;" SB-APPEND LF+
   s" parses: W 11" SB-APPEND LF+
   s" parses-branch.f" FIXTURE!
   s" " 0 LOADED
   s" parses: W 1 on a body that reads a token on the line, then one" T-LABEL
   SB-RESET
   s" : W ( -- ) LBUF:STORAGE-LINE-TOKEN drop parse-name drop ;" SB-APPEND LF+
   s" parses: W 1" SB-APPEND LF+
   s" W" SB-APPEND LF+
   s" a" SB-APPEND LF+
   s" : X ( -- n ) 7 ;" SB-APPEND LF+
   s" X drop" SB-APPEND LF+
   s" parses-line-token.f" FIXTURE!
   s" " 0 LOADED
   s" a parses: count on a TRUSTED: body" T-LABEL
   SB-RESET
   s" TRUSTED: W ( -- ) parse-name drop parse-name drop ;" SB-APPEND LF+
   s" parses: W 3" SB-APPEND LF+
   s" parses-trusted.f" FIXTURE!
   s" " 0 LOADED
   s" a parses: count on a word that calls a TRUSTED: body" T-LABEL
   SB-RESET
   s" TRUSTED: R2 ( -- ) parse-name drop parse-name drop ;" SB-APPEND LF+
   s" : W ( -- ) R2 ;" SB-APPEND LF+
   s" parses: W 3" SB-APPEND LF+
   s" parses-trusted-call.f" FIXTURE!
   s" " 0 LOADED ;

\ The word `;FUNCTION` builds is placed at its name in `FUNCTION:`.
: TEST-SHADOWED-FUNCTION ( -- )
   s" a FUNCTION: word of a private word's name" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" package SFN" SB-APPEND LF+
   s" : GP ( -- ) ;" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: GP getpid ( -- n )" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" shadowed-fn.f" FIXTURE!
   s" E-DUPLICATE-DEFINITION" s" GP" 6 11 85 87 REJECTED-AT
   0 s" message" s" `GP` is already defined in this package's private section" FIELD= ;

: TEST-SHADOWED-CALLBACK ( -- )
   s" a CALLBACK: word of a private word's name" T-LABEL
   SB-RESET
   s" require src/lib/ffi-callback.f" SB-APPEND LF+
   s" package SCB" SB-APPEND LF+
   s" : CMP ( -- ) ;" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" CALLBACK: CMP ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" shadowed-cb.f" FIXTURE!
   s" E-DUPLICATE-DEFINITION" s" CMP" 5 11 75 78 REJECTED-AT
   0 s" message" s" `CMP` is already defined in this package's private section" FIELD= ;

\ FIRST on the private section's line 2, SECOND on the public section's line 4.
: LOADED-PAIR ( str str str str -- )
   {: first:str second:str name:str at:str :}
   SB-RESET
   s" package SPR" SB-APPEND LF+
   first SB-APPEND LF+
   s" public" SB-APPEND LF+
   second SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" shadowed-pair.f" FIXTURE!
   name at LOADED-TWIN ;

: TEST-SHADOWED-LOAD ( -- )
   s" a load's BUFFER: of a private word's name" T-LABEL
   s" : V ( -- n ) 1 ;" s" 16 BUFFER: V" s" V" s" :4:12" LOADED-PAIR
   s" a load's defer of a private word's name" T-LABEL
   s" : V ( -- n ) 1 ;" s" defer V ( -- n )" s" V" s" :4:7" LOADED-PAIR
   s" a load's does>-made word of a private word's name" T-LABEL
   s" : MK ( n -- ) create , does> ( -- n ) @ ; 5 MK V" s" 6 MK V"
   s" V" s" :4:6" LOADED-PAIR
   s" a load's word of a private definer's clause name" T-LABEL
   s" : MK ( n -- ) create , does> ( -- n ) @ ;" s" : MK;does ( -- n ) 1 ;"
   s" MK;does" s" :4:3" LOADED-PAIR ;

: MADE-LINES ( -- )
   SB-RESET
   s" : MK ( -- ) create ; parses: MK 1" SB-APPEND LF+
   s" MK MADE" SB-APPEND LF+ ;

\ A quotation handed to a body that calls MADE, which a definer made: one that
\ reads a local is accepted where the body only runs it and rejected where it
\ keeps it.
: TEST-QUOT-HANDED ( -- )
   s" a quotation that reads a local, handed to a body that runs it" T-LABEL
   MADE-LINES
   s" : RUN ( [ -- n ] -- n ) MADE drop execute ;" SB-APPEND LF+
   s" : USE ( n -- n ) {: a:n :} [: a ;] RUN ;" SB-APPEND LF+
   s" : VIA ( [ -- n ] -- n ) RUN ;" SB-APPEND LF+
   s" : USE-VIA ( n -- n ) {: a:n :} [: a ;] VIA ;" SB-APPEND LF+
   s" : MKC ( -- ) create does> ( n -- n ) drop {: a:n :} [: a ;] RUN ;" SB-APPEND LF+
   s" package P public : PRUN ( [ -- n ] -- n ) MADE drop execute ; ;package" SB-APPEND LF+
   s" : USE-PKG ( n -- n ) {: a:n :} [: a ;] P:PRUN ;" SB-APPEND LF+
   s" : USE-PLAIN ( -- n ) [: 5 ;] RUN ;" SB-APPEND LF+
   s" : ONLY ( [ -- n ] -- n ) execute ;" SB-APPEND LF+
   s" : USE-ONLY ( n -- n ) {: a:n :} [: a ;] ONLY ;" SB-APPEND LF+
   s" quot-made.f" FIXTURE!
   CERTIFIED
   s" a quotation that reads a local, kept by a body" T-LABEL
   MADE-LINES
   s" TYPED-VARIABLE KEPT [ -- n ]" SB-APPEND LF+
   s" : RUN ( [ -- n ] -- n ) MADE drop KEPT ! 0 ;" SB-APPEND LF+
   s" : USE ( n -- n ) {: a:n :} [: a ;] RUN ;" SB-APPEND LF+
   s" : GETQ ( -- [ -- n ] ) MADE drop KEPT @ ;" SB-APPEND LF+
   s" : JOIN2 ( n bool -- n ) {: a:n f:bool :} f if GETQ else [: a ;] then execute ;" SB-APPEND LF+
   s" quot-made-kept.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" RUN" 5 36 151 154 REJECTED-AT
   s" a quotation that recurses, kept" T-LABEL
   MADE-LINES
   s" TYPED-VARIABLE XV [ n -- ]" SB-APPEND LF+
   s" : W ( -- ) MADE drop ;" SB-APPEND LF+
   s" : GT: ( n -- ) drop [: recurse ;] XV ! W ;" SB-APPEND LF+
   s" quot-made-recurse.f" FIXTURE!
   CERTIFIED
   s" one whose own facts do not fit is rejected" T-LABEL
   MADE-LINES
   s" defer NP ( a -- ^a )" SB-APPEND LF+
   s" : WP ( ^[ n -- ] -- ) drop ;" SB-APPEND LF+
   s" : W ( -- ) MADE drop ;" SB-APPEND LF+
   s" : GT: ( n -- ) drop [: create 0 , recurse ;] NP WP W ;" SB-APPEND LF+
   s" quot-made-recurse-own.f" FIXTURE!
   s" E-MISMATCH" s" WP" 6 49 163 165 REJECTED-AT
   s" a quotation that reads a local and leaves the wrong row" T-LABEL
   MADE-LINES
   s" : RUN ( [ -- n ] -- n ) MADE drop execute ;" SB-APPEND LF+
   s" : U7 ( n -- n ) {: a:n :} [: a a ;] RUN ;" SB-APPEND LF+
   s" quot-made-row.f" FIXTURE!
   s" E-MISMATCH" s" RUN" 4 37 122 125 REJECTED-AT
   s" a quotation that reads a local and binds the row it is handed" T-LABEL
   MADE-LINES
   s" : ONCE ( R [ -- S ] -- S ) MADE drop execute ;" SB-APPEND LF+
   s" : U ( n -- n ) {: a:n :} [: a ;] ONCE ;" SB-APPEND LF+
   s" quot-made-tail.f" FIXTURE!
   s" E-MISMATCH" s" ONCE" 4 34 122 126 REJECTED-AT
   s" a quotation that reads a local, handed to a body that runs it over a record" T-LABEL
   MADE-LINES
   s" STRUCTURE pt FIELD x n FIELD y n ;STRUCTURE" SB-APPEND LF+
   s" : EACH ( ^t [ ^t -- ] -- ) MADE drop execute ;" SB-APPEND LF+
   s" TYPED-VARIABLE P pt" SB-APPEND LF+
   s" : SHOW ( n ^pt -- ) drop . ;" SB-APPEND LF+
   s" : USE ( n -- ) {: a:n :} P [: a swap SHOW ;] EACH ;" SB-APPEND LF+
   s" 7 USE" SB-APPEND LF+
   s" quot-made-stored.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that reads a local, handed to a declared signature" T-LABEL
   SB-RESET
   s" defer RUN ( [ -- n ] -- n )" SB-APPEND LF+
   s" : USE ( n -- n ) {: a:n :} [: a ;] RUN ;" SB-APPEND LF+
   s" quot-declared.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" RUN" 2 36 63 66 REJECTED-AT ;

: RECORD-LINES ( -- )
   MADE-LINES
   s" STRUCTURE pt FIELD x n FIELD y n ;STRUCTURE" SB-APPEND LF+
   s" STRUCTURE one FIELD x n ;STRUCTURE" SB-APPEND LF+
   s" TYPED-VARIABLE P pt" SB-APPEND LF+
   s" TYPED-VARIABLE N n" SB-APPEND LF+ ;

: EACH-LINES ( -- )
   RECORD-LINES
   s" : EACH ( ^t [ ^t -- ] -- ) MADE drop swap @ drop drop ;" SB-APPEND LF+ ;

\ A body that moves a cell through its type variable's pointer takes a scalar
\ there and no record, quotation or atom.
: TEST-TYPE-MADE ( -- )
   s" a record behind the pointer of a body that calls a made word" T-LABEL
   EACH-LINES
   s" : SHOW ( ^pt -- ) drop ;" SB-APPEND LF+
   s" : U ( -- ) P [: SHOW ;] EACH ;" SB-APPEND LF+
   s" type-made.f" FIXTURE!
   s" E-MISMATCH" s" EACH" 9 25 265 269 REJECTED-AT
   s" a record of one cell, behind that pointer" T-LABEL
   EACH-LINES
   s" TYPED-VARIABLE O one" SB-APPEND LF+
   s" : SHOW ( ^one -- ) drop ;" SB-APPEND LF+
   s" : U ( -- ) O [: SHOW ;] EACH ;" SB-APPEND LF+
   s" type-made-one.f" FIXTURE!
   s" E-MISMATCH" s" EACH" 10 25 287 291 REJECTED-AT
   s" a quotation behind the pointer of a body that calls a made word" T-LABEL
   MADE-LINES
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : W ( ^t -- ) MADE drop NULL-PTR = drop ;" SB-APPEND LF+
   s" : U ( -- ) KV W ;" SB-APPEND LF+
   s" type-made-quot.f" FIXTURE!
   s" E-RAW-CELL-PTR" s" W" 5 15 123 124 REJECTED-AT
   s" an atom behind the pointer of a body that calls a made word" T-LABEL
   MADE-LINES
   s" package Q" SB-APPEND LF+
   s" private" SB-APPEND LF+
   s" cast: PN ( ^t -- ^n )" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : PNN ( ^t -- ) PN drop ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" : W ( ^t -- ) MADE drop Q:PNN ;" SB-APPEND LF+
   s" : U ( ^xt -- ) W ;" SB-APPEND LF+
   s" type-made-atom.f" FIXTURE!
   s" E-CAST-CLASS" s" W" 10 16 171 172 REJECTED-AT
   s" a number behind that pointer" T-LABEL
   EACH-LINES
   s" : SHOW ( ^n -- ) drop ;" SB-APPEND LF+
   s" : U ( -- ) N [: SHOW ;] EACH ;" SB-APPEND LF+
   s" type-made-scalar.f" FIXTURE!
   s" " 0 LOADED
   s" a generic caller of a body that calls a made word, and its callers" T-LABEL
   RECORD-LINES
   s" : W ( ^t -- ) MADE drop @ drop ;" SB-APPEND LF+
   s" : VIA ( ^u -- ) W ;" SB-APPEND LF+
   s" : UN ( -- ) N VIA ;" SB-APPEND LF+
   s" type-made-scalar-via.f" FIXTURE!
   s" " 0 LOADED
   RECORD-LINES
   s" : W ( ^t -- ) MADE drop @ drop ;" SB-APPEND LF+
   s" : VIA ( ^u -- ) W ;" SB-APPEND LF+
   s" : UN ( -- ) N VIA ;" SB-APPEND LF+
   s" : U ( -- ) P VIA ;" SB-APPEND LF+
   s" type-made-via.f" FIXTURE!
   s" E-MISMATCH" s" :10:14" 70 LOADED-AT
   s" a tick of a body that calls a made word" T-LABEL
   RECORD-LINES
   s" : W ( ^t -- ) MADE drop @ drop ;" SB-APPEND LF+
   s" : UN ( -- ) N ['] W execute ;" SB-APPEND LF+
   s" type-made-tick-scalar.f" FIXTURE!
   s" " 0 LOADED
   RECORD-LINES
   s" : W ( ^t -- ) MADE drop @ drop ;" SB-APPEND LF+
   s" : U ( -- ) P ['] W execute ;" SB-APPEND LF+
   s" type-made-tick.f" FIXTURE!
   s" E-MISMATCH" s" execute" 8 20 212 219 REJECTED-AT
   s" a caller that hands its parameter over in a quotation it never runs" T-LABEL
   RECORD-LINES
   s" : W ( ^t -- ) MADE drop @ drop ;" SB-APPEND LF+
   s" : VIA ( ^u -- ) {: p:^ :} [: p W ;] drop ;" SB-APPEND LF+
   s" : U ( -- ) P VIA ;" SB-APPEND LF+
   s" type-made-literal.f" FIXTURE!
   s" E-MISMATCH" s" :9:14" 70 LOADED-AT ;

: RUN-LINES ( -- )
   MADE-LINES
   s" : RUN ( [ -- n ] -- n ) MADE drop execute ;" SB-APPEND LF+ ;

\ A call that hands over a quotation that reads a local hides no other judgement
\ of its body.
: TEST-QUOT-JUDGED ( -- )
   s" a made word after a call that keeps such a quotation" T-LABEL
   MADE-LINES
   s" TYPED-VARIABLE KEPT [ -- n ]" SB-APPEND LF+
   s" : RUN ( [ -- n ] -- n ) MADE drop KEPT ! 5 ;" SB-APPEND LF+
   s" : U ( n -- n ) {: a:n :} [: a ;] RUN MADE drop ;" SB-APPEND LF+
   s" made-twice.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" :5:34" 70 LOADED-AT
   s" a rejection after such a call" T-LABEL
   RUN-LINES
   s" : PUT ( n -- n ) {: a:n :} [: a ;] RUN true + ;" SB-APPEND LF+
   s" made-later.f" FIXTURE!
   s" E-MISMATCH" s" +" 4 45 130 131 REJECTED-AT
   s" another input of such a call" T-LABEL
   MADE-LINES
   s" : RUN2 ( n [ -- n ] -- n ) MADE drop execute + ;" SB-APPEND LF+
   s" : U8 ( n -- n ) {: a:n :} true [: a ;] RUN2 ;" SB-APPEND LF+
   s" made-input.f" FIXTURE!
   s" E-MISMATCH" s" RUN2" 4 40 130 134 REJECTED-AT
   MADE-LINES
   s" : RUN2 ( n [ -- n ] -- n ) MADE drop execute + ;" SB-APPEND LF+
   s" : U8 ( n -- n ) {: a:n :} 1 [: a ;] RUN2 ;" SB-APPEND LF+
   s" made-input-right.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that reads a local, handed to RECURSE" T-LABEL
   RUN-LINES
   s" : REC ( [ -- n ] n -- n ) {: q n :} n 0 > if q RUN drop [: n ;] n 1 - RECURSE else n then ;" SB-APPEND LF+
   s" made-recurse.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" RECURSE" 4 71 156 163 REJECTED-AT
   s" a stored quotation after such a call" T-LABEL
   RUN-LINES
   s" TYPED-VARIABLE KEPT [ -- n ]" SB-APPEND LF+
   s" : U ( n -- n ) {: a:n :} [: a ;] dup RUN swap KEPT ! ;" SB-APPEND LF+
   s" made-stored.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" !" 5 52 166 167 REJECTED-AT
   s" a trusted-only tick after such a call" T-LABEL
   RUN-LINES
   s" : IM ( -- ) ; immediate" SB-APPEND LF+
   s" : PUT ( n -- ) {: a:n :} [: a ;] RUN drop IM ['] ffi-call drop ;" SB-APPEND LF+
   s" made-stopped.f" FIXTURE!
   s" E-CAP-TRUSTED" s" ffi-call" 5 50 159 167 REJECTED-AT
   s" a name no word can have, after such a call" T-LABEL
   RUN-LINES
   s" : U ( n -- n ) {: a:n :} [: a ;] RUN P:X:Y ;" SB-APPEND LF+
   s" call-name.f" FIXTURE!
   s" E-BAD-QUALIFIED" s" P:X:Y" 4 38 123 128 REJECTED-AT
   s" a name no word can have, after a made word" T-LABEL
   MADE-LINES
   s" : U ( -- n ) MADE P:X:Y ;" SB-APPEND LF+
   s" made-name.f" FIXTURE!
   s" E-BAD-QUALIFIED" s" :3:19" 70 LOADED-AT
   s" such calls in an arm, in a quotation, twice in one body and in a trial taken back" T-LABEL
   RUN-LINES
   s" : ONCE ( [ -- n ] -- n ) MADE drop execute ;" SB-APPEND LF+
   s" : ARM ( n -- n ) {: a:n :} a 0 > if [: a ;] RUN exit then a ;" SB-APPEND LF+
   s" : TWO ( n -- n ) {: a:n :} [: a ;] RUN [: a ;] ONCE + ;" SB-APPEND LF+
   s" : LIT ( n -- n ) {: a:n :} [: a [: a ;] RUN + ;] execute ;" SB-APPEND LF+
   s" TYPED-VARIABLE KEPT [ -- n ]" SB-APPEND LF+
   s" : GETQ ( -- [ -- n ] ) MADE drop KEPT @ ;" SB-APPEND LF+
   s" : TRY ( n -- ) {: a:n :} [: a ;] [: drop 1 GETQ ;] catch drop drop drop ;" SB-APPEND LF+
   s" made-calls.f" FIXTURE!
   s" " 0 LOADED ;

\ REG, whose body calls LATE, which calls a made word, is recorded whole, so its
\ callers are judged by it.
: LATE-LINES ( -- )
   MADE-LINES
   s" : LATE ( -- ) MADE drop ;" SB-APPEND LF+
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+ ;

: REG-LINES ( -- )
   LATE-LINES
   s" : REG ( -- ) [: LATE ;] KV ! ;" SB-APPEND LF+ ;

: TEST-QUOT-RECORD ( -- )
   s" a parameter kept by a body that also keeps a call of a made word" T-LABEL
   LATE-LINES
   s" TYPED-VARIABLE KN [ -- n ]" SB-APPEND LF+
   s" : REG ( [ -- n ] -- ) KN !  [: LATE ;] KV ! ;" SB-APPEND LF+
   s" : U ( n -- ) {: a:n :} [: a ;] REG ;" SB-APPEND LF+
   s" record-local.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" REG" 7 32 197 200 REJECTED-AT
   s" a parameter's facts, kept by a body that also keeps a call of a made word" T-LABEL
   LATE-LINES
   s" : REG ( [ -- ] -- ) KV !  [: LATE ;] KV ! ;" SB-APPEND LF+
   s" : U ( -- ) [: parse-name drop ;] REG ;" SB-APPEND LF+
   s" record-fact.f" FIXTURE!
   s" E-MISMATCH" s" REG" 6 34 170 173 REJECTED-AT
   s" an inferred effect of such a body" T-LABEL
   LATE-LINES
   s" : REG [: LATE ;] KV ! 5 ;" SB-APPEND LF+
   s" : U ( -- ) REG true + drop ;" SB-APPEND LF+
   s" record-inferred.f" FIXTURE!
   s" E-MISMATCH" s" +" 6 21 139 140 REJECTED-AT
   s" a parameter only run by a body that also keeps a call of a made word" T-LABEL
   LATE-LINES
   s" : REG ( [ -- n ] -- n ) execute  [: LATE ;] KV ! ;" SB-APPEND LF+
   s" : U ( n -- n ) {: a:n :} [: a ;] REG ;" SB-APPEND LF+
   s" record-run.f" FIXTURE!
   s" " 0 LOADED
   s" a declaration for such a body" T-LABEL
   REG-LINES
   s" parses: REG 1" SB-APPEND LF+
   s" record-parses-decl.f" FIXTURE!
   s" E-PARSES-DECL" s" REG" 6 9 132 135 REJECTED-AT
   REG-LINES
   s" generates: REG ( -- )" SB-APPEND LF+
   s" record-generates-decl.f" FIXTURE!
   s" E-GENERATES-DECL" s" REG" 6 12 135 138 REJECTED-AT
   s" quotations that call such a body" T-LABEL
   REG-LINES
   s" TYPED-VARIABLE K2 [ -- ]" SB-APPEND LF+
   s" : INST ( -- ) [: REG ;] K2 ! ;" SB-APPEND LF+
   s" : INST2 ( -- ) [: INST ;] K2 ! ;" SB-APPEND LF+
   s" record-called.f" FIXTURE!
   s" " 0 LOADED
   s" a wrapper of a definer that keeps such a call" T-LABEL
   LATE-LINES
   s" TYPED-VARIABLE KP [ -- parses ]" SB-APPEND LF+
   s" : DF ( n -- ) create , does> ( -- n ) @ ;" SB-APPEND LF+
   s" : DF2 ( -- ) 5 DF ['] LATE KP ! ;" SB-APPEND LF+
   s" DF2 W1" SB-APPEND LF+
   s" : USE ( -- n ) W1 1 + ;" SB-APPEND LF+
   s" record-wrapper.f" FIXTURE!
   s" " 0 LOADED
   s" a made word whose clause parses, kept where nothing may" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : DF ( -- ) create does> ( -- ) drop parse-name drop ;" SB-APPEND LF+
   s" DF W1" SB-APPEND LF+
   s" : USE ( -- ) [: W1 ;] KV ! ;" SB-APPEND LF+
   s" record-made-parses.f" FIXTURE!
   s" E-MISMATCH" s" !" 4 26 111 112 REJECTED-AT ;

\ LATE calls a word only rendered text defines, which parses.
: RENDERED-LATE-LINES ( -- )
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( -- ) parse-name drop ;\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" : LATE ( -- ) MADE ;" SB-APPEND LF+ ;

: STORE-LINE ( -- )
   s" : W2 ( ^a a -- ) {: p:^ v :} v p ! ;" SB-APPEND LF+ ;

: STORE-USE ( -- )
   STORE-LINE
   s" : USE ( -- ) KV [: LATE ;] W2 ;" SB-APPEND LF+ ;

\ A quotation with a fact its parameter's type lacks is accepted where the callee
\ only runs it, and rejected where the callee keeps it.
: PARSE-USE ( -- )
   s" : USE ( -- ) [: parse-name drop ;] RUN ;" SB-APPEND LF+ ;

\ RUN, which calls a made word, keeps its quotation in a cell that states no
\ fact.
: LEFT-KEEPER ( -- )
   MADE-LINES
   s" TYPED-VARIABLE KEPT [ -- ]" SB-APPEND LF+
   s" : RUN ( [ -- ] -- ) MADE drop KEPT ! ;" SB-APPEND LF+ ;

\ USE keeps what GETQ's line returns in a cell that states no fact.
: GETQ-KEPT ( str -- ) {: getq:str :}
   RENDERED-LATE-LINES
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   getq SB-APPEND LF+
   s" : USE ( -- ) GETQ KV ! ;" SB-APPEND LF+
   s" fact-returned-lacks.f" FIXTURE!
   s" E-MISMATCH" s" :6:22" 70 LOADED-AT ;

\ STOQ's line keeps a quotation in a cell that states `parses`.
: STOQ-KEPT ( str -- ) {: stoq:str :}
   RENDERED-LATE-LINES
   s" TYPED-VARIABLE KP [ -- parses ]" SB-APPEND LF+
   stoq SB-APPEND LF+
   s" : USE ( -- ) [: parse-name drop ;] 0 STOQ ;" SB-APPEND LF+
   s" fact-joined.f" FIXTURE!
   s" " 0 LOADED ;

: TEST-QUOT-FACT ( -- )
   s" a quotation that parses, handed to a body that runs it" T-LABEL
   MADE-LINES
   s" : RUN ( [ -- ] -- ) MADE drop execute ;" SB-APPEND LF+
   PARSE-USE
   s" fact-made.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that parses, kept by a body" T-LABEL
   LEFT-KEEPER
   PARSE-USE
   s" fact-made-kept.f" FIXTURE!
   s" error[E-MISMATCH]" 70 LOADED
   s" a quotation that parses, kept by a body two calls down" T-LABEL
   LEFT-KEEPER
   s" : Q ( [ -- ] -- ) RUN ;" SB-APPEND LF+
   s" : P ( [ -- ] -- ) Q ;" SB-APPEND LF+
   s" : USE ( -- ) [: parse-name drop ;] P ;" SB-APPEND LF+
   s" fact-made-hops.f" FIXTURE!
   s" E-MISMATCH" s" :7:36" 70 LOADED-AT
   s" an input that states `parses`, kept by a body" T-LABEL
   LEFT-KEEPER
   s" : P ( [ -- parses ] -- ) RUN ;" SB-APPEND LF+
   s" fact-made-input.f" FIXTURE!
   s" E-MISMATCH" s" :5:26" 70 LOADED-AT
   s" an input that states `parses`, joined and kept by a body" T-LABEL
   LEFT-KEEPER
   s" : P ( [ -- parses ] n -- ) 0= if drop [: ;] then RUN ;" SB-APPEND LF+
   s" fact-made-joined.f" FIXTURE!
   s" E-MISMATCH" s" :5:50" 70 LOADED-AT
   s" an input that states `parses`, kept through a literal by a body" T-LABEL
   LEFT-KEEPER
   s" : P ( [ -- parses ] -- ) [: RUN ;] execute ;" SB-APPEND LF+
   s" fact-made-literal.f" FIXTURE!
   s" E-MISMATCH" s" :5:36" 70 LOADED-AT
   \ MADE takes `parse-name` as its operand, so P does not parse.
   s" a kept quotation whose body only names a parsing word" T-LABEL
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( -- ) parse-name drop ; immediate parses: MADE 1\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" : P ( -- ) MADE parse-name ;" SB-APPEND LF+
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : USE ( -- ) [: P ;] KV ! ;" SB-APPEND LF+
   s" fact-made-misread.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation of a parsing word, handed to a word that runs it" T-LABEL
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( -- ) ;\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" : P ( -- ) MADE parse-name drop ;" SB-APPEND LF+
   s" : RUN ( [ -- ] -- ) MADE execute ;" SB-APPEND LF+
   s" : C ( -- ) [: P ;] RUN ;" SB-APPEND LF+
   s\" C \\ : BAD ( -- n ) s\" x\" ;" SB-APPEND LF+
   s" fact-made-handed.f" FIXTURE!
   s" E-MISMATCH" s\" s\"" 6 20 168 170 REJECTED-AT
   s" a quotation that calls a body, kept" T-LABEL
   MADE-LINES
   s" TYPED-VARIABLE KEPT [ -- ]" SB-APPEND LF+
   s" : LATE ( -- ) MADE drop ;" SB-APPEND LF+
   s" : USE ( -- ) [: LATE ;] KEPT ! ;" SB-APPEND LF+
   s" fact-calls-made.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that parses through a body, kept" T-LABEL
   RENDERED-LATE-LINES
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : USE ( -- ) [: LATE ;] KV ! ;" SB-APPEND LF+
   s" fact-parses-made.f" FIXTURE!
   s" E-MISMATCH" s" :5:28" 70 LOADED-AT
   s" a quotation that calls a parsing body, and the type of a cell" T-LABEL
   RENDERED-LATE-LINES
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   STORE-USE
   s" fact-cell-lacks.f" FIXTURE!
   s" E-MISMATCH" s" :6:28" 70 LOADED-AT
   RENDERED-LATE-LINES
   s" TYPED-VARIABLE KV [ -- parses ]" SB-APPEND LF+
   STORE-USE
   s" fact-cell-states.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that calls a parsing body, returned by an unsigned body" T-LABEL
   s" : GETQ [: LATE ;] ;" GETQ-KEPT
   s" : GETQ ['] LATE ;" GETQ-KEPT
   RENDERED-LATE-LINES
   s" TYPED-VARIABLE KP [ -- parses ]" SB-APPEND LF+
   STORE-LINE
   s" : GETQ [: LATE ;] ;" SB-APPEND LF+
   s" : USE ( -- ) KP GETQ W2 ;" SB-APPEND LF+
   s" fact-returned-states.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that parses, kept with one that calls a parsing body" T-LABEL
   s" : STOQ {: q n :} n 0= if [: LATE ;] else q then KP ! ;" STOQ-KEPT
   s" : STOQ 0= if drop [: LATE ;] then KP ! ;" STOQ-KEPT
   s" a quotation that calls a body whose immediate takes a parsing word, kept" T-LABEL
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( -- ) parse-name drop ; immediate parses: MADE 1\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" : LATE ( -- ) MADE parse-name ;" SB-APPEND LF+
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : USE ( -- ) [: LATE ;] KV ! ;" SB-APPEND LF+
   s" fact-after-made.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that parses, kept by a checked body" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KEPT [ -- ]" SB-APPEND LF+
   s" : RUN ( [ -- ] -- ) KEPT ! ;" SB-APPEND LF+
   PARSE-USE
   s" fact-judged.f" FIXTURE!
   s" E-MISMATCH" s" RUN" 3 36 91 94 REJECTED-AT
   0 s" message" s" this quotation does more than the type that keeps it states" FIELD-HAS ;

: PAYLOAD-LINES ( -- )
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" ENUM act VARIANT idle ;VARIANT VARIANT fire FIELD q [ [ -- ] -- [ -- ] ] ;VARIANT ;ENUM" SB-APPEND LF+ ;

\ A quotation type inside a matched payload's quotation type counts as kept.
: TEST-PAYLOAD-QUOT ( -- )
   s" a quotation that parses, taken by a matched payload's quotation" T-LABEL
   PAYLOAD-LINES
   s" : RUN ( act -- ) MATCH act idle OF ENDOF fire OF [: parse-name type ;] swap execute KV ! ENDOF ;MATCH ;" SB-APPEND LF+
   s" payload-parses.f" FIXTURE!
   s" E-MISMATCH" s" execute" 3 77 189 196 REJECTED-AT
   s" a quotation that reads a local, taken by a matched payload's quotation" T-LABEL
   PAYLOAD-LINES
   s" : RUN ( act n -- ) {: x:n :} MATCH act idle OF ENDOF fire OF [: x . ;] swap execute KV ! ENDOF ;MATCH ;" SB-APPEND LF+
   s" payload-local.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" execute" 3 77 189 196 REJECTED-AT ;

\ A quotation that reads a local, met by another through a move in a row cell, escapes at
\ the store, not at the second PICK.
: TEST-MOVE-HELD-PAIR ( -- )
   s" a quotation that reads a local, met by another through a move" T-LABEL
   SB-RESET
   s" : PICK ( a a -- a ) drop ;" SB-APPEND LF+
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" SB-APPEND LF+
   s" TYPED-VARIABLE XP [ [ -- parses ] -- ]" SB-APPEND LF+
   s" TYPED-VARIABLE XB [ [ -- renders parses ] -- parses ]" SB-APPEND LF+
   s" : H {: x:n :} [: x . drop ;] XB @ PICK over XP ! swap PICK X0 ! ;" SB-APPEND LF+
   s" move-held-pair.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" !" 5 63 214 215 REJECTED-AT ;

\ A quotation type that fills a field's type parameter sits where the field puts
\ it: here inside the field's quotation type, so it counts as kept.
: TEST-FIELD-PARAM-QUOT ( -- )
   s" a quotation that parses, taken by a field quotation through its family's parameter" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" STRUCTURE eat<a> FIELD f [ a -- ] ;STRUCTURE" SB-APPEND LF+
   s" : K ( eat<[ -- ]> -- ) EAT:UNMAKE [: parse-name type ;] swap execute ;" SB-APPEND LF+
   s" : G ( -- ) [: KV ! ;] EAT:MAKE K ;" SB-APPEND LF+
   s" field-param-parses.f" FIXTURE!
   s" E-MISMATCH" s" execute" 3 62 131 138 REJECTED-AT
   s" the same through an OPAQUE family's field" T-LABEL
   SB-RESET
   s" package OP" SB-APPEND LF+
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" STRUCTURE eat<a> OPAQUE FIELD f [ a -- ] ;STRUCTURE" SB-APPEND LF+
   s" private" SB-APPEND LF+
   s" : K ( eat<[ -- ]> -- ) EAT-UNMAKE [: parse-name type ;] swap execute ;" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : G ( -- ) [: KV ! ;] EAT-MAKE K ;" SB-APPEND LF+
   s" : USE ( -- ) KV @ execute ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" field-param-opaque.f" FIXTURE!
   s" E-MISMATCH" s" execute" 6 62 164 171 REJECTED-AT ;

: PASS-LINES ( -- )
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : PASSQ ( [ -- ] -- [ -- ] ) ;" SB-APPEND LF+ ;

\ A parameter the word returns is kept, whichever argument comes first.
: TEST-RETURNED-QUOT ( -- )
   s" a quotation that parses, returned and stored" T-LABEL
   PASS-LINES
   s" : USE ( -- ) [: parse-name drop ;] PASSQ KV ! ;" SB-APPEND LF+
   s" returned-stored.f" FIXTURE!
   s" E-MISMATCH" s" PASSQ" 3 36 91 96 REJECTED-AT
   s" a quotation that parses, returned and run" T-LABEL
   PASS-LINES
   s" : USE ( -- ) [: parse-name drop ;] PASSQ execute ;" SB-APPEND LF+
   s" returned-run.f" FIXTURE!
   s" E-MISMATCH" s" PASSQ" 3 36 91 96 REJECTED-AT
   s" a quotation that parses, returned by a join in either place" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : TIE ( [ -- ] [ -- ] n -- [ -- ] ) 0= IF drop ELSE nip THEN ;" SB-APPEND LF+
   s" : USE ( -- ) KV @ [: parse-name drop ;] 0 TIE execute ;" SB-APPEND LF+
   s" : USE2 ( -- ) [: parse-name drop ;] KV @ 0 TIE execute ;" SB-APPEND LF+
   s" returned-joined.f" FIXTURE!
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-MISMATCH" FIELD=
   0 s" TIE" 3 43 130 133 AT
   1 s" code" s" E-MISMATCH" FIELD=
   1 s" TIE" 4 44 187 190 AT
   s" a quotation that reads a local, joined with a parameter and returned" T-LABEL
   SB-RESET
   s" : P2 ( [ -- ] [ -- ] n -- [ -- ] ) 0 > IF drop ELSE nip THEN ;" SB-APPEND LF+
   s" : W ( [ -- ] n -- [ -- ] ) {: c x:n :} [: x drop ;] c 0 P2 ;" SB-APPEND LF+
   s" returned-reader-joined.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" P2" 2 57 119 121 REJECTED-AT
   s" the same with the reader as the second input" T-LABEL
   SB-RESET
   s" : P2 ( [ -- ] [ -- ] n -- [ -- ] ) 0 > IF drop ELSE nip THEN ;" SB-APPEND LF+
   s" : W ( [ -- ] n -- [ -- ] ) {: c x:n :} c [: x drop ;] 0 P2 ;" SB-APPEND LF+
   s" returned-reader-second.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" P2" 2 57 119 121 REJECTED-AT
   s" a reader handed to a word that returns its parameter through a join" T-LABEL
   SB-RESET
   s" : P2 ( [ -- ] [ -- ] n -- [ -- ] ) 0 > IF drop ELSE nip THEN ;" SB-APPEND LF+
   s" : W ( [ -- ] -- [ -- ] ) [: ;] swap 0 P2 ;" SB-APPEND LF+
   s" : V ( n -- [ -- ] ) {: x:n :} [: x drop ;] W ;" SB-APPEND LF+
   s" returned-param-joined.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" W" 3 44 149 150 REJECTED-AT
   s" a reader a RECURSE hand returns through a join" T-LABEL
   SB-RESET
   s" : H ( [ -- ] [ -- ] n -- [ -- ] ) {: a b n:n :} n 0 > IF b a n 1 - RECURSE ELSE a THEN ;" SB-APPEND LF+
   s" : V ( n -- [ -- ] ) {: x:n :} [: x drop ;] [: ;] 1 H ;" SB-APPEND LF+
   s" returned-recurse-joined.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" H" 2 52 140 141 REJECTED-AT
   s" a reader returned through a callee that joins its RECURSE output" T-LABEL
   SB-RESET
   s" : H ( [ -- ] [ -- ] n -- [ -- ] [ -- ] ) {: a b n:n :} n 0 > IF b a n 1 - RECURSE drop ELSE a THEN a ;" SB-APPEND LF+
   s" : W2 ( [ -- ] n -- [ -- ] ) {: q n:n :} [: ;] q n H drop ;" SB-APPEND LF+
   s" : V ( n -- [ -- ] ) {: x:n :} [: x drop ;] 1 W2 ;" SB-APPEND LF+
   s" returned-recurse-kept.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" W2" 3 46 207 209 REJECTED-AT
   s" the same calls where each type states that it parses" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- parses ]" SB-APPEND LF+
   s" : PASSQ ( [ -- parses ] -- [ -- parses ] ) ;" SB-APPEND LF+
   s" : TIE ( [ -- parses ] [ -- parses ] n -- [ -- parses ] ) 0= IF drop ELSE nip THEN ;" SB-APPEND LF+
   s" : STO ( -- ) [: parse-name drop ;] PASSQ KV ! ;" SB-APPEND LF+
   s" : RUN ( -- ) [: parse-name drop ;] PASSQ execute ;" SB-APPEND LF+
   s" : USE ( -- ) KV @ [: parse-name drop ;] 0 TIE execute ;" SB-APPEND LF+
   s" : USE2 ( -- ) [: parse-name drop ;] KV @ 0 TIE execute ;" SB-APPEND LF+
   s" returned-states.f" FIXTURE!
   s" " 0 LOADED ;

\ The check's one record rejects the quotation kept at TOK.
: KEPT-AT ( str n n n n -- )
   {: tok:str line:n col:n bs:n be:n :}
   s" E-MISMATCH" tok line col bs be REJECTED-AT
   0 s" message" s" this quotation does more than the type that keeps it states" FIELD-HAS ;

: KV-LINE ( -- )
   SB-RESET  s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+ ;

\ A recursive call that hands a parameter the body keeps in a later arm is
\ rejected at the call, as it is with the keeping arm first.
: TEST-RECURSE-KEPT ( -- )
   s" a quotation that parses, handed by RECURSE to a parameter kept later" T-LABEL
   KV-LINE
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE KV ! THEN ;" SB-APPEND LF+
   s" rec-kept.f" FIXTURE!
   s" recurse" 2 56 80 87 KEPT-AT
   s" the same, the argument moved to another parameter" T-LABEL
   KV-LINE
   s" : R ( n [ -- ] [ -- ] -- ) {: a p q :} a 0 > if a 1- [: parse-name drop ;] p RECURSE else q KV ! then ;" SB-APPEND LF+
   s" rec-kept-moved.f" FIXTURE!
   s" RECURSE" 2 78 102 109 KEPT-AT
   s" the same over two calls" T-LABEL
   KV-LINE
   s" : R ( n [ -- ] [ -- ] -- ) {: a p q :} a 2 = if 1 p p RECURSE else a 3 = if 2 [: parse-name drop ;] [: ;] RECURSE else q KV ! then then ;" SB-APPEND LF+
   s" rec-kept-twice.f" FIXTURE!
   s" RECURSE" 2 107 131 138 KEPT-AT
   s" the same with a join before the call" T-LABEL
   KV-LINE
   s" : R ( n [ -- ] -- ) {: a q :} a 5 > if [: ;] else q then {: p :} a 0 > if a 1- [: parse-name drop ;] RECURSE else p KV ! then ;" SB-APPEND LF+
   s" rec-kept-joined.f" FIXTURE!
   s" RECURSE" 2 102 126 133 KEPT-AT
   s" the same with RECURSE in a quotation that is run" T-LABEL
   KV-LINE
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 [: RECURSE ;] execute ELSE KV ! THEN ;" SB-APPEND LF+
   s" rec-kept-run.f" FIXTURE!
   s" execute" 2 70 94 101 KEPT-AT
   s" the same where another callee typed the input first" T-LABEL
   KV-LINE
   s" : RUN1 ( [ -- ] -- ) execute ;" SB-APPEND LF+
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 [: over RUN1 RECURSE ;] execute ELSE KV ! THEN ;" SB-APPEND LF+
   s" rec-kept-typed.f" FIXTURE!
   s" execute" 3 80 135 142 KEPT-AT
   s" the same with RECURSE in one arm of a join" T-LABEL
   KV-LINE
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+
   s" : RUNN ( [ -- ] n -- ) drop execute ;" SB-APPEND LF+
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 FL @ IF [: RUNN ;] ELSE [: RECURSE ;] THEN execute ELSE KV ! THEN ;" SB-APPEND LF+
   s" rec-kept-arm.f" FIXTURE!
   s" execute" 4 99 184 191 KEPT-AT
   s" the same with the parameter returned through the call" T-LABEL
   KV-LINE
   s" : P ( [ -- ] n -- [ -- ] ) 0= IF EXIT THEN drop [: parse-name drop ;] 0 recurse ;" SB-APPEND LF+
   s" : USE ( -- ) [: ;] 1 P KV ! ;" SB-APPEND LF+
   s" rec-kept-returned.f" FIXTURE!
   s" recurse" 2 73 97 104 KEPT-AT
   KV-LINE
   s" : P ( [ -- ] n -- [ -- ] ) 0= IF drop [: parse-name drop ;] 1 recurse THEN ;" SB-APPEND LF+
   s" : USE ( -- ) [: ;] 1 P KV ! ;" SB-APPEND LF+
   s" rec-kept-returned2.f" FIXTURE!
   s" recurse" 2 63 87 94 KEPT-AT
   s" the same with the parameter returned past the call's dropped result" T-LABEL
   KV-LINE
   s" : P ( [ -- ] n -- [ -- ] ) dup 0= IF [: parse-name drop ;] 1 recurse drop THEN drop ;" SB-APPEND LF+
   s" : USE ( -- ) [: ;] 1 P KV ! ;" SB-APPEND LF+
   s" rec-kept-returned3.f" FIXTURE!
   s" recurse" 2 62 86 93 KEPT-AT
   0 s" expected" s" [ A -- A ]" NOTE=
   0 s" found" s" [ A -- A parses ]" NOTE=
   KV-LINE
   s" : P ( [ -- ] n -- [ -- ] ) 0= IF [: parse-name drop ;] 1 recurse drop THEN ;" SB-APPEND LF+
   s" : USE ( -- ) [: ;] 1 P KV ! ;" SB-APPEND LF+
   s" rec-kept-returned4.f" FIXTURE!
   s" recurse" 2 58 82 89 KEPT-AT
   0 s" expected" s" [ A -- A ]" NOTE=
   0 s" found" s" [ A -- A parses ]" NOTE=
   s" the same with RECURSE in the else arm" T-LABEL
   KV-LINE
   s" : P ( [ -- ] n -- [ -- ] ) 0<> IF ELSE drop [: parse-name drop ;] 1 recurse THEN ;" SB-APPEND LF+
   s" rec-kept-returned-else.f" FIXTURE!
   s" recurse" 2 69 93 100 KEPT-AT
   s" the same with an empty else arm" T-LABEL
   KV-LINE
   s" : P ( [ -- ] n -- [ -- ] ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE THEN ;" SB-APPEND LF+
   s" rec-kept-returned-empty.f" FIXTURE!
   s" recurse" 2 63 87 94 KEPT-AT
   s" a quotation that runs one its keeper hands it, handed by RECURSE" T-LABEL
   SB-RESET
   s" : RUN ( [ -- ] -- ) execute ;" SB-APPEND LF+
   s" TYPED-VARIABLE XC [ [ -- parses ] -- ]" SB-APPEND LF+
   s" : P ( [ [ -- parses ] -- ] n -- ) 0= IF drop [: RUN ;] 1 recurse ELSE XC ! THEN ;" SB-APPEND LF+
   s" rec-kept-hands.f" FIXTURE!
   s" recurse" 3 58 126 133 KEPT-AT
   0 s" note" s" it may run the `[ -- parses ]` the type that keeps it hands it" NOTE=
   s" a quotation that parses, handed by RECURSE after an arm that calls a made word" T-LABEL
   MADE-LINES
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : RUNL ( [ -- ] -- ) MADE drop KV ! ;" SB-APPEND LF+
   s" : P ( [ -- ] n -- ) dup 1 = IF drop RUNL ELSE dup 2 = IF drop drop [: parse-name drop ;] 1 recurse ELSE drop KV ! THEN THEN ;" SB-APPEND LF+
   s" rec-kept-made.f" FIXTURE!
   s" recurse" 5 92 196 203 KEPT-AT ;

\ A callee that joins its two quotations and only runs them: a caller may keep
\ one and not the other. One it may keep through a type's argument is kept.
: TEST-RUN-APART ( -- )
   s" two quotations a callee joins and runs, one of them kept by the caller" T-LABEL
   KV-LINE
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+
   s" : RUN2 ( [ -- ] [ -- ] -- ) FL @ IF swap THEN execute execute ;" SB-APPEND LF+
   s" : B ( [ -- ] -- ) {: own :} [: parse-name drop ;] own RUN2 own KV ! ;" SB-APPEND LF+
   s" : C ( [ -- ] -- ) {: own :} own KV ! [: parse-name drop ;] own RUN2 ;" SB-APPEND LF+
   s" : D ( [ -- ] n -- ) {: own x :} [: x . ;] own RUN2 own KV ! ;" SB-APPEND LF+
   s" run-apart.f" FIXTURE!
   s" " 0 LOADED
   s" the same with the callee's effect inferred" T-LABEL
   KV-LINE
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+
   s" : RUN1 ( [ -- ] -- ) execute ;" SB-APPEND LF+
   s" : RUN2 FL @ IF swap THEN RUN1 RUN1 ;" SB-APPEND LF+
   s" : B ( [ -- ] -- ) {: own :} [: parse-name drop ;] own RUN2 own KV ! ;" SB-APPEND LF+
   s" : C ( [ -- ] -- ) {: own :} own KV ! [: parse-name drop ;] own RUN2 ;" SB-APPEND LF+
   s" : D ( [ -- ] n -- ) {: own x :} [: x . ;] own RUN2 own KV ! ;" SB-APPEND LF+
   s" run-apart-inferred.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that reads a local, kept through a type's argument" T-LABEL
   KV-LINE
   s" STRUCTURE slot<a> FIELD id n ;STRUCTURE" SB-APPEND LF+
   s" TYPED-VARIABLE SV slot<[ -- ]>" SB-APPEND LF+
   s" TRUSTED: PUT ( a slot<a> -- ) SLOT:UNMAKE drop KV ! ;" SB-APPEND LF+
   s" : ADDQ ( [ -- ] slot<[ -- ]> -- ) PUT ;" SB-APPEND LF+
   s" : KEEPQ ( n -- ) {: x :} [: x . ;] SV @ ADDQ ;" SB-APPEND LF+
   s" run-slot-local.f" FIXTURE!
   s" E-LOCAL-ESCAPE" s" ADDQ" 6 41 230 234 REJECTED-AT
   s" a quotation that parses, kept the same way" T-LABEL
   KV-LINE
   s" STRUCTURE slot<a> FIELD id n ;STRUCTURE" SB-APPEND LF+
   s" TYPED-VARIABLE SV slot<[ -- ]>" SB-APPEND LF+
   s" TRUSTED: PUT ( a slot<a> -- ) SLOT:UNMAKE drop KV ! ;" SB-APPEND LF+
   s" : ADDQ ( [ -- ] slot<[ -- ]> -- ) PUT ;" SB-APPEND LF+
   s" : KEEPQ ( -- ) [: parse-name drop ;] SV @ ADDQ ;" SB-APPEND LF+
   s" run-slot-parses.f" FIXTURE!
   s" ADDQ" 6 43 232 236 KEPT-AT ;

\ A parameter's record or enum holds the quotation the recursive call hands it.
: TEST-RECURSE-RECORD ( -- )
   s" a record of a quotation that parses, handed by RECURSE to a parameter kept later" T-LABEL
   KV-LINE
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" : B ( box<[ -- ]> n -- ) 0= IF drop [: parse-name type ;] BOX:MAKE 1 RECURSE ELSE BOX:UNMAKE KV ! THEN ;" SB-APPEND LF+
   s" rec-box-kept.f" FIXTURE!
   s" RECURSE" 3 70 132 139 KEPT-AT
   s" the same with the record returned through the call" T-LABEL
   KV-LINE
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" : B ( box<[ -- ]> n -- box<[ -- ]> ) 0= IF drop [: parse-name type ;] BOX:MAKE 1 RECURSE THEN ;" SB-APPEND LF+
   s" rec-box-returned.f" FIXTURE!
   s" RECURSE" 3 82 144 151 KEPT-AT
   s" the same with an enum" T-LABEL
   KV-LINE
   s" ENUM opt<a> VARIANT none ;VARIANT VARIANT some FIELD v a ;VARIANT ;ENUM" SB-APPEND LF+
   s" : B ( opt<[ -- ]> n -- ) 0= IF drop [: parse-name drop ;] OPT:SOME 1 RECURSE ELSE MATCH opt none OF ENDOF some OF KV ! ENDOF ;MATCH THEN ;" SB-APPEND LF+
   s" rec-enum-kept.f" FIXTURE!
   s" RECURSE" 3 70 166 173 KEPT-AT
   s" the same record where the body only runs its quotation" T-LABEL
   KV-LINE
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" : B ( box<[ -- ]> n -- ) 0= IF drop [: parse-name type ;] BOX:MAKE 1 RECURSE ELSE BOX:UNMAKE execute THEN ;" SB-APPEND LF+
   s" rec-box-run.f" FIXTURE!
   s" " 0 LOADED ;

\ A parameter's record joined with a record of a quotation that parses, which is
\ dropped, keeps its own type.
: TEST-RECORD-DROPPED ( -- )
   s" a record of a quotation that parses dropped beside a parameter's record kept later" T-LABEL
   KV-LINE
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" : DROPS ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : K ( box<[ -- ]> -- ) {: x :} [: parse-name drop ;] BOX:MAKE x DROPS x BOX:UNMAKE KV ! ;" SB-APPEND LF+
   s" box-dropped.f" FIXTURE!
   s" " 0 LOADED
   s" the same with the parameter's record handed to RECURSE" T-LABEL
   KV-LINE
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" : DROPS ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : B ( box<[ -- ]> n -- ) {: x k:n :} [: parse-name drop ;] BOX:MAKE x DROPS k 0 > IF x k 1 - RECURSE ELSE x BOX:UNMAKE KV ! THEN ;" SB-APPEND LF+
   s" box-dropped-rec.f" FIXTURE!
   s" " 0 LOADED
   s" the same where the record of the quotation that parses is kept" T-LABEL
   KV-LINE
   s" STRUCTURE box<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" : DROPS ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : K ( box<[ -- ]> -- ) {: x :} [: parse-name drop ;] BOX:MAKE dup x DROPS BOX:UNMAKE KV ! ;" SB-APPEND LF+
   s" box-dropped-kept.f" FIXTURE!
   s" !" 4 89 178 179 KEPT-AT ;

\ A join widens copies, so the cell or loop start a quotation came from keeps its
\ own facts, and the place that stores or carries the joined one is named.
: TEST-JOINED-QUOT ( -- )
   s" a `leave` arm leaves the loop's start as it was" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" SB-APPEND LF+
   s" : L ( n -- ) [: drop ;] swap 0 ?do dup XV ! i 3 = if drop [: create , ;] leave then drop [: create , ;] loop drop ;" SB-APPEND LF+
   s" joined-leave.f" FIXTURE!
   s" E-LOOP-CARRIED" s" loop" 2 105 131 135 REJECTED-AT
   s" a join in a loop leaves the loop's start as it was" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" SB-APPEND LF+
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+
   s" : GT: ( n -- ) [: drop ;] begin FL @ if dup XV ! drop [: create 0 , drop ;] then over 0 > until 2drop ;" SB-APPEND LF+
   s" joined-loop.f" FIXTURE!
   s" E-LOOP-CARRIED" s" until" 3 91 140 145 REJECTED-AT
   s" a join leaves the type of the cell it read a quotation from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+
   s" : G ( -- ) KV dup @ FL @ if drop [: parse-name drop ;] then swap ! ;" SB-APPEND LF+
   s" joined-cell.f" FIXTURE!
   s" E-MISMATCH" s" !" 3 66 113 114 REJECTED-AT
   s" a join leaves the type a later store goes through" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+
   s" : H ( -- ) KV {: p :} p @ FL @ if drop [: parse-name drop ;] then drop [: parse-name drop ;] p ! ;" SB-APPEND LF+
   s" joined-local.f" FIXTURE!
   s" E-MISMATCH" s" !" 3 96 143 144 REJECTED-AT
   s" two arguments of one type leave the type of the cell one came from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : SAME2 ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : S ( -- ) KV {: p :} p @ [: parse-name drop ;] SAME2 [: parse-name drop ;] p ! ;" SB-APPEND LF+
   s" joined-args.f" FIXTURE!
   s" E-MISMATCH" s" !" 3 79 130 131 REJECTED-AT
   s" an unsigned word's input keeps the facts of the cell that kept it" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" SB-APPEND LF+
   s" : SAME ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : U dup KV ! [: EVC ;] SAME ;" SB-APPEND LF+
   s" : GO ( -- ) ['] EVC U ;" SB-APPEND LF+
   s" joined-unsigned.f" FIXTURE!
   s" E-MISMATCH" s" U" 5 21 143 144 REJECTED-AT ;

\ Lines 1-3: YRR0 keeps a quotation whose input renders, which Y0PR's type does not allow.
: RENDER-OPEN-LINES ( -- )
   SB-RESET
   s" TYPED-VARIABLE KP [ -- parses ]" SB-APPEND LF+
   s" TYPED-VARIABLE Y0PR [ [ [ -- ] -- parses ] -- renders ]" SB-APPEND LF+
   s" TYPED-VARIABLE YRR0 [ [ [ -- renders ] -- renders ] -- ]" SB-APPEND LF+ ;

\ Storing YRR0's quotation into Y0PR at byte b of line 4, column col.
: RENDER-OPEN-NOTES ( n n -- ) {: col:n b:n :}
   s" E-MISMATCH" s" !" 4 col b b 1 + REJECTED-AT
   0 s" expected" s" [ [ [ -- ] -- parses ] -- renders ] ^[ [ [ -- ] -- parses ] -- renders ]" NOTE=
   0 s" found" s" [ [ [ -- renders ] -- renders ] -- ] ^[ [ [ -- ] -- parses ] -- renders ]" NOTE=
   0 s" help" s" state `parses` in the input `[ [ -- renders ] -- renders ]` of the quotation's type, or keep it in a type whose input states no `parses`" FIELD= ;

\ A copy the rejection's rendering opens still holds the facts of its origin's flows.
: TEST-RENDER-OPEN ( -- )
   s" a cell's copy kept where its input states another effect" T-LABEL
   RENDER-OPEN-LINES
   s" : X ( -- ) YRR0 @ KP @ swap Y0PR ! ;" SB-APPEND LF+
   s" render-open.f" FIXTURE!
   34 178 RENDER-OPEN-NOTES ;

\ Y0RB hands the quotation a runner whose input `[ -- ]` does not admit the `[: RW RP ;]` the
\ quotation hands that runner: the break lies two inputs down, and the head names the hand.
: TEST-HAND-DEEP ( -- )
   s" a keeper hands a runner whose input does not admit what the quotation hands it" T-LABEL
   SB-RESET
   s" defer RW ( -- renders )" SB-APPEND LF+
   s" defer RP ( -- parses )" SB-APPEND LF+
   s" TYPED-VARIABLE Y0RB [ [ [ -- ] -- renders ] -- renders parses ]" SB-APPEND LF+
   s" : RUN-XBB ( [ [ -- renders parses ] -- renders parses ] -- ) [: RW RP ;] swap execute ;" SB-APPEND LF+
   s" : Z ( -- ) [: RUN-XBB ;] Y0RB ! ;" SB-APPEND LF+
   s" hand-deep.f" FIXTURE!
   s" E-MISMATCH" s" !" 5 31 229 230 REJECTED-AT
   0 s" message" s" the type that keeps this quotation hands it a quotation its input type does not allow" FIELD=
   0 s" help" s" state `renders parses` in the input `[ -- ]` of the type that keeps it, or keep a quotation that hands that input no `renders parses`" FIELD= ;

\ W's type hands the quotation a runner whose input `[ -- ]` does not admit the `[: RW ;]` RUN
\ hands it. W keeps nothing, so the head says passed as even where RUN keeps its runner.
: HAND-PASSED ( bool -- ) {: keeps:bool :}
   SB-RESET
   s" defer RW ( -- renders )" SB-APPEND LF+
   keeps IF
      s" TYPED-VARIABLE V [ [ -- renders ] -- ]" SB-APPEND LF+
      s" : RUN ( [ [ -- renders ] -- ] -- ) dup V ! [: RW ;] swap execute ;" SB-APPEND LF+
   ELSE s" : RUN ( [ [ -- renders ] -- ] -- ) [: RW ;] swap execute ;" SB-APPEND LF+ THEN
   s" : W ( [ [ [ -- ] -- ] -- ] -- ) drop ;" SB-APPEND LF+
   s" : Z ( -- ) [: RUN ;] W ;" SB-APPEND LF+
   s" hand-passed.f" FIXTURE!
   s" E-MISMATCH" s" W"  keeps IF 5 22 190 191 ELSE 4 22 143 144 THEN  REJECTED-AT
   0 s" message" s" the type this quotation is passed as hands it a quotation its input type does not allow" FIELD=
   0 s" label" s" passed here" FIELD=
   0 s" help" s" state `renders` in the input `[ -- ]` of the type it is passed as, or pass a quotation that hands that input no `renders`" FIELD= ;
: TEST-HAND-PASSED ( -- )
   s" a quotation passed with a runner whose input does not admit what it hands that runner" T-LABEL
   false HAND-PASSED
   s" the same where the quotation's word keeps its runner" T-LABEL
   true HAND-PASSED ;

\ The loop's start value is kept in YP0B, whose runner is handed a `[ -- parses ]`; the pass
\ carries a quotation that hands its runner a `[ -- renders ]`, two inputs down. The next pass
\ keeps that quotation in YP0B, so the head names the keeper at the back edge.
: TEST-HAND-BACK ( -- )
   s" a loop's back edge carries a quotation the type keeping its start does not admit" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE GO bool" SB-APPEND LF+
   s" TYPED-VARIABLE YP0B [ [ [ -- parses ] -- ] -- renders parses ]" SB-APPEND LF+
   s" TYPED-VARIABLE YRRP [ [ [ -- renders ] -- renders ] -- parses ]" SB-APPEND LF+
   s" : Z ( -- ) [: drop ;] begin GO @ while dup YP0B ! drop YRRP @ repeat drop ;" SB-APPEND LF+
   s" hand-back.f" FIXTURE!
   s" E-MISMATCH" s" repeat" 4 63 212 218 REJECTED-AT
   0 s" message" s" the type that keeps this quotation hands it a quotation its input type does not allow" FIELD=
   0 s" label" s" kept here" FIELD= ;

\ The next pass runs the loop's start value as its start type, handing it a runner; the pass
\ carries a quotation no type keeps, so the head names that start type, not a type it is passed as.
\ back: the carried quotation's input lies in the start type and hands it a `[ -- renders ]`.
: HAND-LOOP ( bool -- ) {: back:bool :}
   SB-RESET
   back IF s" defer RW ( -- renders )" SB-APPEND LF+ THEN
   s" TYPED-VARIABLE GO bool" SB-APPEND LF+
   s" TYPED-VARIABLE K0 [ -- ]" SB-APPEND LF+
   back IF
      s" : RUN ( [ [ -- renders ] -- ] -- ) [: RW ;] swap execute ;" SB-APPEND LF+
      s" : Z ( [ [ [ -- ] -- ] -- ] -- ) begin [: K0 ! ;] over execute drop [: RUN ;] GO @ until drop ;" SB-APPEND LF+
   ELSE
      s" TYPED-VARIABLE KR [ -- renders ]" SB-APPEND LF+
      s" : Z ( [ [ -- renders ] -- ] -- ) begin dup KR @ swap execute drop [: K0 ! ;] GO @ until drop ;" SB-APPEND LF+
   THEN
   s" hand-loop.f" FIXTURE!
   s" E-MISMATCH" s" until"  back IF 5 83 213 218 ELSE 4 83 163 168 THEN  REJECTED-AT
   0 s" message" s" the type the loop started with hands this quotation a quotation its input type does not allow" FIELD=
   0 s" label" s" the next pass takes it as the loop's start type" FIELD=
   0 s" help"  back IF
      s" state `renders` in the input `[ -- ]` of the type the loop started with, or carry a quotation that hands that input no `renders`"
   ELSE
      s" state `renders` in the input `[ -- ]` of the quotation's type, or start the loop with a type whose input states no `renders`"
   THEN FIELD= ;
: TEST-HAND-LOOP ( -- )
   s" a loop's back edge carries a quotation its start type hands a runner its input does not admit" T-LABEL
   false HAND-LOOP
   s" the same where the carried quotation hands back what the start type's input does not admit" T-LABEL
   true HAND-LOOP ;

\ A copy an open in the failing step makes held its origin's facts before that step, only
\ not yet opened, so the found type shows them.
: TEST-STEP-OPEN ( -- )
   s" a copy opened in the failing step shows the facts it held before that step" T-LABEL
   SB-RESET
   s" STRUCTURE qfbox<a> FIELD v a ;STRUCTURE" SB-APPEND LF+
   s" TYPED-VARIABLE QF-KP [ -- parses ]" SB-APPEND LF+
   s" TYPED-VARIABLE QF-XP0 [ [ -- parses ] -- ]" SB-APPEND LF+
   s" : H ( qfbox<[ [ [ -- renders parses ] -- parses ] -- parses ]> [ [ [ -- renders parses ] -- parses ] -- parses ] -- ) drop QFBOX:UNMAKE [: dup QF-XP0 ! QF-KP @ swap execute ;] QFBOX:MAKE swap RECURSE ;" SB-APPEND LF+
   s" step-open.f" FIXTURE!
   s" E-MISMATCH" s" RECURSE" 4 193 310 317 REJECTED-AT
   0 s" found" s" qfbox<[ [ [ -- parses ] -- ] -- ]> [ [ [ -- renders parses ] -- parses ] -- ]" NOTE= ;

\ An own copy in an input holds only what reached it, so the found type shows what it
\ admits, as it shows the uncopied cell's stated facts.
: TEST-RENDER-PATH ( -- )
   s" a kept quotation's found type does not depend on the stack words it passed" T-LABEL
   RENDER-OPEN-LINES
   s" : X ( -- ) YRR0 @ Y0PR ! 0 ;" SB-APPEND LF+
   s" render-direct.f" FIXTURE!
   24 168 RENDER-OPEN-NOTES
   RENDER-OPEN-LINES
   s" : X ( -- ) YRR0 @ dup drop Y0PR ! ;" SB-APPEND LF+
   s" render-dup.f" FIXTURE!
   33 177 RENDER-OPEN-NOTES ;

\ Lines 1-4: the entry is MAIN while the fixture loads, and pr<a,b> holds two values.
: VAR-ENTRY-LINES ( -- )
   SB-RESET
   S\" : SET-ENTRY ( -- ) s\" MAIN\" CHECK:ENTRY! ;" SB-APPEND LF+
   s" SET-ENTRY" SB-APPEND LF+
   S\" : MAIN ( -- ) .\q x\q ;" SB-APPEND LF+
   s" STRUCTURE pr<a,b> FIELD x a FIELD y b ;STRUCTURE" SB-APPEND LF+ ;

\ Lines 5-6: RUN executes a quotation and FL picks a branch.
: VAR-FLAG-LINES ( -- )
   s" : RUN ( [ -- ] -- ) execute ;" SB-APPEND LF+
   s" TYPED-VARIABLE FL bool" SB-APPEND LF+ ;

: VAR-ENTRY-END ( -- )
   S\" s\" \" CHECK:ENTRY!" SB-APPEND LF+ ;

\ A record whose field takes a quotation, and two words whose inputs take different facts.
: VAR-QUOT-RECORD-LINES ( -- )
   SB-RESET
   s" STRUCTURE qv<a> FIELD f [ a -- ] ;STRUCTURE" SB-APPEND LF+
   s" TYPED-VARIABLE K1 [ -- ]" SB-APPEND LF+
   s" defer RW ( -- renders )" SB-APPEND LF+
   s" : T1 ( [ -- ] -- ) K1 ! ;" SB-APPEND LF+
   s" : T2 ( [ -- renders ] -- ) drop ;" SB-APPEND LF+ ;

\ Line 4 is R2 running BODY, with PUT storing into a pointer what a call hands it.
: PUT-LINES ( str -- ) {: body:str :}
   SB-RESET
   s" : ORD ( str str str [ n n -- ] -- ) {: p:str r:str s:str q :} 0 s STR:LEN q execute ;" SB-APPEND LF+
   s" TYPED-VARIABLE LX [ str str str [ n n -- nominal ] -- renders nominal roots ]" SB-APPEND LF+
   s" : PUT ( ^a a -- ) swap ! ;" SB-APPEND LF+
   s" : R2 ( -- ) " SB-APPEND body SB-APPEND s"  ;" SB-APPEND LF+ ;

\ A call that passes on or drops a record of quotations is charged with none of
\ them; a quotation taken out of it charges the entry where it is executed.
: TEST-VAR-QUOT ( -- )
   s" a call that passes on a record of quotations runs none of them" T-LABEL
   VAR-ENTRY-LINES
   s" : PID ( pr<a,b> -- pr<a,b> ) ;" SB-APPEND LF+
   s" : R ( -- ) [: ;] [: MAIN ;] PR:MAKE PID drop ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-id.f" FIXTURE!
   s" " 0 LOADED
   s" a call that drops a record of quotations runs none of them" T-LABEL
   VAR-ENTRY-LINES
   s" : PDROP ( pr<a,b> -- ) drop ;" SB-APPEND LF+
   s" : R ( -- ) [: ;] [: MAIN ;] PR:MAKE PDROP ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-drop.f" FIXTURE!
   s" " 0 LOADED
   s" an execute of a quotation a record held runs the entry at the execute" T-LABEL
   VAR-ENTRY-LINES
   s" : Q [: ;] [: MAIN ;] PR:MAKE ;" SB-APPEND LF+
   s" Q PR:UNMAKE execute drop" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-exec.f" FIXTURE!
   s" E-ENTRY-AT-LOAD" s" :6:13" 70 LOADED-AT
   s" a quotation a literal's own join knows runs the entry where the literal runs it" T-LABEL
   VAR-ENTRY-LINES  VAR-FLAG-LINES
   s" : OUTERP ( [ b -- ] pr<a,b> -- ) PR:UNMAKE nip swap execute ;" SB-APPEND LF+
   s" : R ( -- ) [: FL @ IF drop [: ;] THEN RUN ;] [: ;] [: MAIN ;] PR:MAKE OUTERP ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-own-rec.f" FIXTURE!
   s" E-ENTRY-AT-LOAD" s" :9:1" 70 LOADED-AT
   s" a quotation handed straight to such a literal runs the entry there too" T-LABEL
   VAR-ENTRY-LINES  VAR-FLAG-LINES
   s" : OUTER2 ( [ a -- ] a -- ) swap execute ;" SB-APPEND LF+
   s" : R ( -- ) [: FL @ IF drop [: ;] THEN RUN ;] [: MAIN ;] OUTER2 ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-own.f" FIXTURE!
   s" E-ENTRY-AT-LOAD" s" :9:1" 70 LOADED-AT
   s" such a literal storing a parsing quotation into a [ -- ] cell is rejected" T-LABEL
   VAR-ENTRY-LINES  VAR-FLAG-LINES
   s" TYPED-VARIABLE KV [ -- ]" SB-APPEND LF+
   s" : R ( -- ) [: parse-name drop ;] [: FL @ IF drop [: ;] THEN KV ! ;] execute ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-own-keep.f" FIXTURE!
   s" E-MISMATCH" s" :8:69" 70 LOADED-AT
   s" a branch joining such literals loads: their inputs meet" T-LABEL
   VAR-ENTRY-LINES  VAR-FLAG-LINES
   s" TYPED-VARIABLE FM bool" SB-APPEND LF+
   s" : R ( -- ) FL @ IF [: FM @ IF drop [: ;] THEN drop ;] ELSE [: FM @ IF drop [: parse-name drop ;] THEN drop ;] THEN [: ;] swap execute ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-own-meet.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation the meet of their inputs lacks runs the entry where the join runs it" T-LABEL
   VAR-ENTRY-LINES  VAR-FLAG-LINES
   s" TYPED-VARIABLE FM bool" SB-APPEND LF+
   s" : R ( -- ) FL @ IF [: FM @ IF drop [: ;] THEN RUN ;] ELSE [: FM @ IF drop [: MAIN ;] THEN drop ;] THEN [: MAIN ;] swap execute ;" SB-APPEND LF+
   s" R" SB-APPEND LF+
   VAR-ENTRY-END
   s" var-quot-own-join.f" FIXTURE!
   s" E-ENTRY-AT-LOAD" s" :9:1" 70 LOADED-AT
   s" two quotations whose inputs take different facts join, as one variable takes them" T-LABEL
   SB-RESET
   s" : T1 ( [ -- ] -- ) drop ;" SB-APPEND LF+
   s" : T2 ( [ -- renders ] -- ) drop ;" SB-APPEND LF+
   s" : SAME ( a a -- ) 2drop ;" SB-APPEND LF+
   s" : R ( -- ) [: T1 ;] [: T2 ;] SAME ;" SB-APPEND LF+
   s" : B ( n -- ) 0 = IF [: T1 ;] ELSE [: T2 ;] THEN drop ;" SB-APPEND LF+
   s" var-quot-facts.f" FIXTURE!
   s" " 0 LOADED
   s" the joined quotation takes only an input both take: a rendering one is rejected" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE K1 [ -- ]" SB-APPEND LF+
   s" TYPED-VARIABLE K2 [ -- renders ]" SB-APPEND LF+
   s" : T1 ( [ -- ] -- ) K1 ! ;" SB-APPEND LF+
   s" : T2 ( [ -- renders ] -- ) K2 ! ;" SB-APPEND LF+
   s" defer RW ( -- renders )" SB-APPEND LF+
   s" : R ( n -- ) 0 = IF [: T1 ;] ELSE [: T2 ;] THEN ['] RW swap execute ;" SB-APPEND LF+
   s" var-quot-meet-kept.f" FIXTURE!
   s" E-MISMATCH" s" :6:61" 70 LOADED-AT
   s" a record's quotation field joined from both arms takes only an input both take" T-LABEL
   VAR-QUOT-RECORD-LINES
   s" : R ( n -- ) 0 = IF [: T1 ;] QV:MAKE ELSE [: T2 ;] QV:MAKE THEN QV:UNMAKE ['] RW swap execute ;" SB-APPEND LF+
   s" var-quot-meet-record.f" FIXTURE!
   s" E-MISMATCH" s" :6:87" 70 LOADED-AT
   s" the joined field takes a quotation both inputs take" T-LABEL
   VAR-QUOT-RECORD-LINES
   s" : NOP ( -- ) ;" SB-APPEND LF+
   s" : R ( n -- ) 0 = IF [: T1 ;] QV:MAKE ELSE [: T2 ;] QV:MAKE THEN QV:UNMAKE ['] NOP swap execute ;" SB-APPEND LF+
   s" var-quot-meet-record-ok.f" FIXTURE!
   s" " 0 LOADED
   s" a call storing a quotation through its cell's pointer judges it by the cell's type" T-LABEL
   s" LX [: ORD ;] PUT" PUT-LINES
   s" var-quot-put.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that fits the cell's type is stored through the call" T-LABEL
   s" LX [: 2drop 2drop ;] PUT" PUT-LINES
   s" var-quot-put-fit.f" FIXTURE!
   s" " 0 LOADED
   s" a quotation that does not fit the cell's type is rejected through the call" T-LABEL
   s" LX [: 2drop drop ;] PUT" PUT-LINES
   s" var-quot-put-unfit.f" FIXTURE!
   s" E-MISMATCH" s" :4:33" 70 LOADED-AT
   s" a call storing a cell through a byte field's pointer names its variable" T-LABEL
   SB-RESET
   s" STRUCTURE nb DERIVE addr FIELD v u8 FIELD w u32 ;STRUCTURE" SB-APPEND LF+
   s" : PUT ( ^a a -- ) swap ! ;" SB-APPEND LF+
   s" : S ( ^nb bool -- ) swap NB:V swap PUT ;" SB-APPEND LF+
   s" var-put-narrow.f" FIXTURE!
   s" E-MISMATCH" s" :3:36" 70 LOADED-AT
   GT-ERR$ s" error[E-MISMATCH]: `a` in `PUT`'s effect is stored as one cell" STR:CONTAINS? TTRUE ;

\ LATE calls MADE, made while the file loads, whose body is BODY under a test;
\ DD dies after it; U and the fixture's last lines catch such calls.
: CATCH-LINES ( str -- ) {: body:str :}
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( n -- n ) dup 0 > if " SB-APPEND  body SB-APPEND
   s\"  then ;\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" : LATE ( n -- n ) MADE ;" SB-APPEND LF+
   s\" : DD ( n -- ) LATE drop s\" x\" 1 die ;" SB-APPEND LF+
   s" : U ( n -- n ) [: LATE ;] catch drop ;" SB-APPEND LF+ ;

: TEST-CATCH-MADE ( -- )
   s" a read of what a throw caught from DD left" T-LABEL
   s" drop 7 throw" CATCH-LINES
   s" : D ( n -- ) [: DD ;] catch 2drop ;" SB-APPEND LF+
   s" catch-made-throws.f" FIXTURE!
   s" E-STALE-READ" s" :5:33" 70 LOADED-AT
   \ A fault in DD returns to the catch as a throw does, so the catch leaves DD's
   \ input and its code.
   s" a catch of a body that dies leaves its code on the stack" T-LABEL
   s" drop 7" CATCH-LINES
   s" : D ( n -- ) [: DD ;] catch ;" SB-APPEND LF+
   s" catch-made-returns.f" FIXTURE!
   s" E-MISMATCH" s" catch" 6 23 206 211 REJECTED-AT
   s" a catch of a literal that runs a made word only by a later RECURSE" T-LABEL
   MADE-LINES
   s" : X ( -- ) MADE drop ;" SB-APPEND LF+
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop [: [: X ;] 0 recurse ;] catch drop THEN ;" SB-APPEND LF+
   s" catch-made-recurse.f" FIXTURE!
   CERTIFIED
   s" a catch whose quotation takes another input is rejected at the catch" T-LABEL
   s" drop 7" CATCH-LINES
   s" : S ( str -- n ) [: DD ;] catch ;" SB-APPEND LF+
   s" catch-made-mismatch.f" FIXTURE!
   s" E-MISMATCH" s" catch" 6 27 210 215 REJECTED-AT ;

\ NK's catch leaves its cell stale; the other path into V's join keeps it.
: STALE-JOIN-LINES ( -- )
   SB-RESET
   s" : NK ( n -- n ) drop 5 9 = if 5 throw then 7 ;" SB-APPEND LF+ ;

: TEST-STALE-JOIN ( -- )
   s" a stale cell joined with one the other path keeps, then dropped" T-LABEL
   STALE-JOIN-LINES
   s" : V ( n bool -- ) if [: NK ;] catch drop then drop ;" SB-APPEND LF+
   s" stale-join-if.f" FIXTURE!
   s" " 0 LOADED
   s" the same with the arms swapped" T-LABEL
   STALE-JOIN-LINES
   s" : V ( n bool -- ) if else [: NK ;] catch drop then drop ;" SB-APPEND LF+
   s" stale-join-else.f" FIXTURE!
   s" " 0 LOADED
   s" a read after the join is rejected at the read" T-LABEL
   STALE-JOIN-LINES
   s" : V ( n bool -- n ) if [: NK ;] catch drop else then 1 + ;" SB-APPEND LF+
   s" stale-join-read.f" FIXTURE!
   s" E-STALE-READ" s" :2:56" 70 LOADED-AT
   s" the same with the arms swapped" T-LABEL
   STALE-JOIN-LINES
   s" : V ( n bool -- n ) if else [: NK ;] catch drop then 1 + ;" SB-APPEND LF+
   s" stale-join-read-if.f" FIXTURE!
   s" E-STALE-READ" s" :2:56" 70 LOADED-AT
   s" a recursive word's stale read is named, not its join" T-LABEL
   STALE-JOIN-LINES
   s" : Q8 ( n -- n ) dup 0= if [: NK ;] catch drop else [: recurse ;] catch drop then drop 5 dup 7 = if 9 throw then [: recurse ;] catch drop 1 + ;" SB-APPEND LF+
   s" stale-join-recurse.f" FIXTURE!
   s" E-STALE-READ" s" :2:140" 70 LOADED-AT ;

\ An undeclared V, one of whose arms FIRST and SECOND catches over the inputs the other gives
\ their types; DROPS drops them.
: STALE-INFER ( str str str str -- ) {: first:str second:str drops:str name:str :}
   SB-RESET
   s" require src/lib/adt/option.f" SB-APPEND LF+
   s" : RS ( str -- str ) dup type ;" SB-APPEND LF+
   s" : RO ( option<n> -- option<n> ) ;" SB-APPEND LF+
   s" : RP ( ^n -- ^n ) ;" SB-APPEND LF+
   s" variable HELD" SB-APPEND LF+
   s" : V {: b:bool :} b if " SB-APPEND  first SB-APPEND  s"  else " SB-APPEND
   second SB-APPEND  s"  then " SB-APPEND  drops SB-APPEND  s"  ;" SB-APPEND LF+
   name FIXTURE!
   s" " 0 LOADED ;

: STALE-INFER-BOTH ( str str str str -- ) {: caught:str typed:str drops:str name:str :}
   caught typed drops name STALE-INFER
   typed caught drops name STALE-INFER ;

: TEST-STALE-JOIN-INFER ( -- )
   s" a stale input joined with a string, in either order" T-LABEL
   s\" [: drop s\" x\" 9 throw ;] catch drop" s" RS" s" drop" s" stale-join-str.f" STALE-INFER-BOTH
   s" the same of an option" T-LABEL
   s" [: drop 5 OPTION:SOME 9 throw ;] catch drop" s" RO" s" drop" s" stale-join-option.f" STALE-INFER-BOTH
   s" the same of a pointer" T-LABEL
   s" [: drop HELD 9 throw ;] catch drop" s" RP" s" drop" s" stale-join-ptr.f" STALE-INFER-BOTH
   s" two stale inputs joined with two strings" T-LABEL
   s" [: swap 9 throw ;] catch drop" s\" 2drop s\" x\" s\" y\"" s" 2drop" s" stale-join-two.f" STALE-INFER-BOTH ;

\ LATE dies after a call of MADE, which an evaluated text defines: a call of LATE
\ may end a body, an arm, an exit's path or a loop's pass whatever rows it leaves,
\ and a token after it is dead code.
: MADE-THEN-DIES ( -- )
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( n -- n ) dup drop ;\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+ ;

: TEST-MAYDIE ( -- )
   s" calls that never return at the end of a body, an arm and a loop" T-LABEL
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( n -- n ) ;\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s\" : LATE ( -- ) 0 MADE drop s\" x\" 1 die ;" SB-APPEND LF+
   s" : V ( -- n ) LATE ;" SB-APPEND LF+
   s" : JN ( bool -- n ) if LATE else 5 then ;" SB-APPEND LF+
   s" : JT ( n bool -- n ) if drop LATE then ;" SB-APPEND LF+
   s" : A ( -- n ) 0 MADE ;" SB-APPEND LF+
   s" : F ( bool -- n ) if A else LATE then ;" SB-APPEND LF+
   s" : G ( bool -- n ) F 1 + ;" SB-APPEND LF+
   s" : FX ( bool -- n ) if 5 exit then LATE ;" SB-APPEND LF+
   s" : VP ( ^a -- ^n ) LATE ;" SB-APPEND LF+
   s" : K1 ( n -- n ) case 1 of LATE endof 2 of 5 endof 7 swap endcase ;" SB-APPEND LF+
   s" require src/lib/adt/nullable.f" SB-APPEND LF+
   s" : M1 ( nullable<u8> -- n ) MATCH nullable none OF LATE ENDOF some OF c@ ENDOF ;MATCH ;"
   SB-APPEND LF+
   s" : L1 ( n -- n ) begin drop LATE again ;" SB-APPEND LF+
   s" : L2 ( n -- ) 3 0 do drop LATE loop ;" SB-APPEND LF+
   s" : L4 ( n -- n ) begin dup 0 > while drop LATE repeat ;" SB-APPEND LF+
   s" maydie-end.f" FIXTURE!
   s" " 0 LOADED
   s" a token after a call that never returns" T-LABEL
   MADE-THEN-DIES
   s\" : LATE ( n -- n ) MADE drop s\" x\" 1 die ;" SB-APPEND LF+
   s" : E ( n -- n ) LATE 1 + ;" SB-APPEND LF+
   s" maydie-token.f" FIXTURE!
   s" E-DEAD-CODE" s" :4:21" 70 LOADED-AT
   \ A catch returns even when its body never does, so the token after C9 runs.
   s" a token after a call of a catch whose body never returns" T-LABEL
   MADE-THEN-DIES
   s" : LATE ( n -- n ) MADE ;" SB-APPEND LF+
   s\" : DD ( n -- ) LATE drop s\" x\" 1 die ;" SB-APPEND LF+
   s" : C9 ( n -- n n ) [: DD ;] catch ;" SB-APPEND LF+
   s" : E ( n -- n ) C9 drop ;" SB-APPEND LF+
   s" maydie-catch.f" FIXTURE!
   s" " 0 LOADED ;

\ A literal 0 reaches DV's divisor through V, past a call of a made word.
: TEST-ZERO-PASSED ( -- )
   s" a literal 0 passed on to a divisor" T-LABEL
   SB-RESET
   s\" : GEN ( -- ) s\" : MADE ( -- ) ;\" evaluate-closed ;" SB-APPEND LF+
   s" GEN" SB-APPEND LF+
   s" : DV ( n n -- n ) MADE / ;" SB-APPEND LF+
   s" : V ( n n -- n ) DV ;" SB-APPEND LF+
   s" : U ( -- n ) 1 0 V ;" SB-APPEND LF+
   s" : ID ( t -- t ) MADE ;" SB-APPEND LF+
   s" : W ( -- n ) 0 ID ;" SB-APPEND LF+
   s" variable HELD  : ST ( n -- ) HELD ! MADE ;" SB-APPEND LF+
   s" : SU ( -- ) 0 ST ;" SB-APPEND LF+
   s" zero-made.f" FIXTURE!
   s" E-DIV-ZERO" s" :5:18" 70 LOADED-AT ;

\ A mixed-case public word beside a private one is named as its definition spells
\ it, never folded.
: CASE-MSG$ ( -- str )
   s" `EE` is already defined in this package's private section" ;

: TEST-SHADOWED-CASE ( -- )
   s" a mixed-case public of a private word's name" T-LABEL
   SB-RESET
   s" package Pk" SB-APPEND LF+
   s" : Ee ( -- ) ;" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : EE ( -- n ) 1 ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" shadowed-case.f" FIXTURE!
   SB-RESET  s" error[E-DUPLICATE-DEFINITION]: " SB-APPEND  CASE-MSG$ SB-APPEND
   SB$ 70 LOADED ;

: GEN-CASE-MSG ( str -- ) {: w:str :}
   s" `" SB-APPEND  w SB-APPEND
   s" ` is already defined in this package's private section" SB-APPEND ;

\ The load names a public W beside the private word declaration DECL generates.
: GEN-CASE ( str str str -- )
   {: decl:str name:str w:str :}
   SB-RESET
   s" package Q" SB-APPEND LF+
   decl SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : " SB-APPEND  w SB-APPEND  s"  ( -- ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   name FIXTURE!
   SB-RESET  s" error[E-DUPLICATE-DEFINITION]: " SB-APPEND  w GEN-CASE-MSG
   SB$ 70 LOADED ;

: TEST-GENERATED-CASE ( -- )
   s" a public of a generated private word's name" T-LABEL
   s" STRUCTURE sq FIELD x n ;STRUCTURE" s" generated-case-sq.f" s" SQ-MAKE" GEN-CASE
   s" SUMTYPE shp VARIANT circ n ;VARIANT ;SUMTYPE" s" generated-case-shp.f"
   s" SHP-CIRC" GEN-CASE ;

\ A definition named across a package boundary is spelled without the qualifier
\ its declaration wrote.
: QUAL-MSG$ ( -- str )
   s" `t` in `Yy`'s effect is one cell; `thing2` is 2 cells" ;

: TEST-QUALIFIED-CASE ( -- )
   s" a call of a mixed-case word defined under a qualifier" T-LABEL
   SB-RESET
   s" STRUCTURE thing2 FIELD x n FIELD y n ;STRUCTURE" SB-APPEND LF+
   s" package P" SB-APPEND LF+
   s" : Q:Yy ( ^t -- n ) @ drop 0 ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" : USE ( ^thing2 -- n ) Q:Yy ;" SB-APPEND LF+
   s" qualified-case.f" FIXTURE!
   SB-RESET  s" error[E-MISMATCH]: " SB-APPEND  QUAL-MSG$ SB-APPEND
   SB$ 70 LOADED ;

\ The fixture path names NAME under the test's root, without making it.
: NAMED! ( str -- ) {: name:str :}
   BASE$ name FX-P CAP SPAN:MAKE FS:JOIN-PATH-INTO FX-PU ! ;

\ The check's only record stands in no source: it names no file and no word.
: UNPLACED ( -- )
   GJA-LINE# @ 1 T=
   GJA-LINE# @ 0 > 0= IF EXIT THEN
   0 GJA-LINE$ GJA-PARSE {: root:JSON:value :}
   root s" file" FIELD-ABSENT
   root s" notes" GJA-FIELD? IF s" word" FIELD-ABSENT ELSE drop THEN ;

\ NAME under the test's root, the root spelled with every link resolved.
: CANON-NAMED ( str -- str ) {: name:str :}
   BASE$ CANON$ name DIR-P FS:JOIN-PATH {: u:n :}
   DIR-P u >str ;

\ The fixture path, a named input that does not exist, gets the load's record
\ and status, searched at WANT.
: NAMED-MISSING ( str -- ) {: want:str :}
   SB-RESET  s" error[E-MISSING-SOURCE]: cannot open `" SB-APPEND  FX-PATH$ SB-APPEND
   S\" `\n  = searched: " SB-APPEND  want SB-APPEND
   S\" \n  = help: a path given on the command line is looked up from the" SB-APPEND
   S\"  directory hb runs in\n\n" SB-APPEND
   SB$ 70 LOADED  GT-ERR$ SB$ T$= ;

: TEST-NAMED-MISSING ( -- )
   s" a named input that does not exist" T-LABEL
   s" named-missing.f" NAMED!
   s" named-missing.f" CANON-NAMED NAMED-MISSING ;

\ The search resolves `..` after a link from the link's target, and the record
\ names the path it looked up.
: TEST-NAMED-LINK-UP ( -- )
   s" a missing named input whose `..` follows a link" T-LABEL
   s" named-up" NAMED!  FX-PATH$ FS:MAKE-DIR
   s" named-up/other" NAMED!  FX-PATH$ FS:MAKE-DIR
   s" named-up/other/sub" NAMED!  FX-PATH$ FS:MAKE-DIR
   s" named-up/lnk" NAMED!  s" other/sub" FX-PATH$ FS:MAKE-SYMLINK
   s" named-up/lnk/../gone.f" NAMED!
   s" named-up/other/gone.f" CANON-NAMED NAMED-MISSING ;

\ `..` after a dangling link cancels nothing, though `named-dangle/x.f` exists.
: TEST-NAMED-DANGLING-UP ( -- )
   s" a missing named input whose `..` follows a dangling link" T-LABEL
   s" named-dangle" NAMED!  FX-PATH$ FS:MAKE-DIR
   SB-RESET  s" 1 drop" SB-APPEND LF+
   s" named-dangle/x.f" FIXTURE!
   s" named-dangle/dg" NAMED!  s" nowhere/sub" FX-PATH$ FS:MAKE-SYMLINK
   s" named-dangle/dg/../x.f" NAMED!
   s" named-dangle/dg/../x.f" CANON-NAMED NAMED-MISSING ;

\ A trailing `/` after a file searches the file's `.`, never the file itself.
: TEST-NAMED-FILE-DOT ( -- )
   s" a missing named input whose trailing `/` follows a file" T-LABEL
   s" named-file" NAMED!  FX-PATH$ FS:MAKE-DIR
   SB-RESET  s" 1 drop" SB-APPEND LF+
   s" named-file/x.f" FIXTURE!
   s" named-file/x.f/" NAMED!
   s" named-file/x.f/." CANON-NAMED NAMED-MISSING ;

\ hb runs the fixture path as a program, exiting WANT with TEXT in its stderr.
: RAN ( str n -- )
   PROC-ARGV-RESET  FX-PATH$ PROC-ARGV+  LAUNCHED ;

\ The string builder holds the resolver's unplaced record of a command-line
\ path, its message appended by MSG.
: RANGE-RECORD ( [ -- ] -- ) {: msg :}
   SB-RESET  s" error[E-PATH-RANGE]: " SB-APPEND  msg execute
   S\" \n  = help: pass a path of 1 to " SB-APPEND
   PATH-CAP FMT:SB-U  S\"  bytes\n\n" SB-APPEND ;

\ The fixture path gets that record and status 70 from the program run and the
\ load alike.
: RANGE-REJECTED ( [ -- ] -- ) {: msg :}
   msg RANGE-RECORD
   SB$ 70 RAN  GT-ERR$ SB$ T$=
   SB$ 70 LOADED  GT-ERR$ SB$ T$= ;

: TOO-LONG-MSG ( -- )
   s" a path resolves to more than the " SB-APPEND  PATH-CAP FMT:SB-U
   s"  bytes a path may have" SB-APPEND ;

: EMPTY-MSG ( -- )
   s" a path is empty" SB-APPEND ;

\ The fixture path names a file under the test's root, its name past the cap.
: LONG-NAMED! ( -- )
   LONG-NAME-BYTES 0 ?do 97 LONG-NAME i + c! loop
   LONG-NAME LONG-NAME-BYTES >str NAMED! ;

\ A named input whose path resolves past the cap, or is empty, is judged by the
\ resolver alone.
: TEST-NAMED-TOO-LONG ( -- )
   s" a named input whose path is over the cap" T-LABEL
   LONG-NAMED!
   [: TOO-LONG-MSG ;] RANGE-REJECTED
   s" a named input whose path is empty" T-LABEL
   0 FX-PU !
   [: EMPTY-MSG ;] RANGE-REJECTED ;

\ A declaration an `evaluate` reads from stdin's own bytes is placed at the
\ `evaluate`, its token named in the text evaluated.
: TEST-STDIN-CAST ( -- )
   s" a cast evaluated from stdin's bytes, at its evaluate in <input>" T-LABEL
   s" parse-name x str> drop 31 + 32 evaluate \ cast: LRD-WIDE ( n -- ptr u8 n )"
   {: src:str :}
   CHECK-ARGV
   src 70 CHECKED  COUNTED
   s" E-CAST-FAM" REJECTED-AS
   0 s" evaluate" 1 32 31 39 s" <input>" AT-IN
   GJA-LINE# @ 0 > dup TTRUE 0= IF EXIT THEN
   0 GJA-LINE$ GJA-PARSE s" evaluated" GJA-FIELD? 0= IF drop s" evaluated" FIELD-MISSING EXIT THEN
   {: text:JSON:value :}
   text s" source_line" s" cast: LRD-WIDE ( n -- ptr u8 n )" STR-FIELD=
   text s" column" 23 INT-FIELD=
   text s" token" s" ptr" STR-FIELD= ;

\ CALLBACK builds the duplicate's name in its own buffer, so the record is
\ placed at the `;CALLBACK` that ran it.
: TEST-CALLBACK-DUPLICATE ( -- )
   s" a duplicate a definer builds is placed at the token that ran it" T-LABEL
   SB-RESET
   s" require src/lib/ffi-callback.f" SB-APPEND LF+
   s" CALLBACK: CB ( -- )" SB-APPEND LF+
   s" : CB-BODY ( -- n ) 1 ;" SB-APPEND LF+
   s" ;CALLBACK" SB-APPEND LF+
   s" callback-duplicate.f" FIXTURE!
   s" E-DUPLICATE-DEFINITION" s" ;CALLBACK" 4 1 74 83 REJECTED-AT ;

\ The fixture's path spelled BASE/./.../NAME, past the cap.
: DOTTED! ( str -- ) {: name:str :}
   BASE$ {: b:str :}
   b STR:DATA FX-P b STR:LEN BYTE-COPY
   47 FX-P b STR:LEN + c!  b STR:LEN 1+ FX-PU !
   begin FX-PU @ name STR:LEN + PATH-CAP <= while
      46 FX-P FX-PU @ + c!  47 FX-P FX-PU @ 1+ + c!
      FX-PU @ 2 + FX-PU !
   repeat
   name STR:DATA FX-P FX-PU @ + name STR:LEN BYTE-COPY
   FX-PU @ name STR:LEN + FX-PU ! ;

\ Fixture NAME's one line includes the fixture path.
: INCLUDER! ( str -- ) {: name:str :}
   SB-RESET  s" include " SB-APPEND  FX-PATH$ SB-APPEND LF+
   name FIXTURE! ;

\ A named input written past the cap that resolves within it runs and is
\ loaded, and so is a file that includes it so written.
: TEST-NAMED-DOTTED ( -- )
   s" a named input written past the cap that resolves within it" T-LABEL
   s\" s\" ran\" type cr" s" dotted.f" LINE-FIXTURE
   s" dotted.f" DOTTED!
   s" " 0 RAN  GT-OUT$ S\" ran\n" T$=
   s" " 0 LOADED  GT-OUT$ S\" ran\n" T$=
   s" dotted-includer.f" INCLUDER!
   s" " 0 LOADED  GT-OUT$ S\" ran\n" T$= ;

\ A program's script-required of an empty path is the entry's record: unplaced.
: TEST-SCRIPT-REQUIRED-EMPTY ( -- )
   s" script-required of an empty path" T-LABEL
   s\" s\" \" script-required" s" script-empty.f" LINE-FIXTURE
   [: EMPTY-MSG ;] RANGE-RECORD
   SB$ 70 LOADED  GT-ERR$ SB$ T$= ;

\ The run places the record for CODE at line L, column C of the fixture.
: RAN-AT ( str n n -- ) {: c:str l:n col:n :}
   SB-RESET  s" error[" SB-APPEND  c SB-APPEND
   SB$ 70 RAN
   SB-RESET  s" --> " SB-APPEND  FX-PATH$ SB-APPEND  s" :" SB-APPEND
   l FMT:SB-U  s" :" SB-APPEND  col FMT:SB-U  LF+
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

\ The record for CODE is placed at the fixture's bytes BS to BE on line 1.
: LITERAL-PLACED ( str n n -- ) {: c:str bs:n be:n :}
   CHECK
   c REJECTED-AS
   0 FX bs + be bs - >str  1 bs 1+ bs be FX-PATH$ PLACED-IN ;

\ Fixture NAME's one line passes `included` an escaped literal, LONG-NAME-BYTES
\ `x` then `\x41.f`, past the cap.
: LONG-ESCAPED! ( str -- ) {: name:str :}
   SB-RESET  s\" s\\\" " SB-APPEND
   LONG-NAME-BYTES 0 ?do 120 SB-APPEND-C loop
   s\" \\x41.f\" included\n" SB-APPEND
   name FIXTURE! ;

\ A top-level literal's path the loader rejects is placed at the literal, an
\ escaped one's copy included; an empty one, with no bytes, at the loader word.
: TEST-LITERAL-PATH-PLACE ( -- )
   s" an escaped top-level literal past the cap" T-LABEL
   s" literal-long.f" LONG-ESCAPED!
   s" E-PATH-RANGE" 4 LONG-NAME-BYTES 10 + LITERAL-PLACED
   s" a top-level literal naming a missing file" T-LABEL
   s\" s\" literal-absent.f\" INCLUDED" s" literal-missing.f" LINE-FIXTURE
   s" E-MISSING-SOURCE" 3 19 LITERAL-PLACED
   s" an empty top-level literal" T-LABEL
   s\" s\" \" included" s" literal-empty.f" LINE-FIXTURE
   s" E-PATH-RANGE" 5 13 LITERAL-PLACED ;

\ A literal's record lasts only the next token of its own text: a path a
\ loader is given later, in bytes its copy matches, is not placed at the
\ literal but at the loader where source read it last, else nowhere, and names
\ no word.
: TEST-LITERAL-SPENT ( -- )
   s" a literal's copy rewritten and passed later" T-LABEL
   SB-RESET  s" : Z ( ^u8 -- ) 8 0 ?do 122 over i + c! loop drop ;" SB-APPEND LF+
   s\" s\" nofile.f\" drop -8 allot" SB-APPEND LF+
   s" here 8 allot dup Z 8 >str included" SB-APPEND LF+
   s" spent-rewritten.f" FIXTURE!
   s" E-MISSING-SOURCE" 3 27 RAN-AT
   s" a literal in an evaluated buffer rewritten before the load" T-LABEL
   SB-RESET  s" create B 64 allot" SB-APPEND LF+
   s" : Q ( -- ) 64 0 ?do 81 B i + c! loop ;" SB-APPEND LF+
   s" : PUT ( str -- ^u8 n ) str> dup 0 ?do over i + c@ B i + c! loop nip B swap ;" SB-APPEND LF+
   s\" s\\\" s\\\" nofile.f\\\"\" PUT evaluate" SB-APPEND LF+
   s" Q" SB-APPEND LF+  s" included" SB-APPEND LF+
   s" spent-evaluated.f" FIXTURE!
   s" E-MISSING-SOURCE" 6 1 RAN-AT
   GT-ERR$ s" = word:" STR:CONTAINS? TFALSE
   s" a buffer evaluated again at its address, its literal's copy held" T-LABEL
   SB-RESET  s" create B 64 allot" SB-APPEND LF+
   s" : PUT ( str -- ^u8 n ) str> dup 0 ?do over i + c@ B i + c! loop nip B swap ;" SB-APPEND LF+
   s\" : S2 ( -- str ) s\" 1 2 2drop included\" ;" SB-APPEND LF+
   s\" s\\\" s\\\" nofile.f\\\"\" PUT evaluate" SB-APPEND LF+
   s" S2 PUT evaluate" SB-APPEND LF+
   s" spent-reevaluated.f" FIXTURE!
   s" E-MISSING-SOURCE" 5 8 RAN-AT
   GT-ERR$ s" = word:" STR:CONTAINS? TFALSE
   s" a buffer evaluated closed twice in one word, its literal's copy passed later" T-LABEL
   SB-RESET  s" create B 64 allot" SB-APPEND LF+
   s" PTR-VARIABLE H0" SB-APPEND LF+
   s" : PUT ( str -- str ) str> dup 0 ?do over i + c@ B i + c! loop nip B swap >str ;" SB-APPEND LF+
   s" : LOADX ( -- ) H0 @ 8 >str included ;" SB-APPEND LF+
   s" : TWICE ( -- )" SB-APPEND LF+
   s"    here H0 !" SB-APPEND LF+
   s\"    [: s\\\" s\\\" nofile.f\\\"\" PUT evaluate-closed ;] catch drop" SB-APPEND LF+
   s\"    s\" LOADX       \" PUT evaluate-closed ;" SB-APPEND LF+
   s" TWICE" SB-APPEND LF+
   s" spent-closed-twice.f" FIXTURE!
   s" error[E-MISSING-SOURCE]" 70 RAN
   GT-ERR$ s"  --> " STR:CONTAINS? TFALSE
   GT-ERR$ s" = word:" STR:CONTAINS? TFALSE
   s" a literal a definition passes to `included` at run time" T-LABEL
   SB-RESET  s\" : GO ( -- ) s\" nofile.f\" included ;" SB-APPEND LF+
   s" GO" SB-APPEND LF+
   s" spent-run-time.f" FIXTURE!
   s" error[E-MISSING-SOURCE]" 70 RAN
   GT-ERR$ s"  --> " STR:CONTAINS? TFALSE
   GT-ERR$ s" = word:" STR:CONTAINS? TFALSE ;

\ A check of the fixture and the file DEP-PATH$ names, listed in that order.
: LISTED-CHECK ( -- )
   CHECK-ARGV
   s" --load" PROC-ARGV+  FX-PATH$ PROC-ARGV+  DEP-PATH$ PROC-ARGV+
   EMPTY 0 >str 70 CHECKED  COUNTED ;

\ The named directory gets the load's record of a read that fails with EISDIR,
\ and its status.
: DIR-REJECTED ( -- )
   SB-RESET  s" error[E-UNREADABLE-SOURCE]: cannot read `" SB-APPEND  FX-PATH$ SB-APPEND
   S\" `: is a directory\n  = help: name a source file, not a directory\n\n" SB-APPEND
   SB$ 74 LOADED  GT-ERR$ SB$ T$= ;

\ A named directory, readable or not, gets that record.
: TEST-NAMED-DIR ( -- )
   s" a named input that is a directory" T-LABEL
   s" named-dir" NAMED!  FX-PATH$ FS:MAKE-DIR
   DIR-REJECTED
   s" a named input that is a directory it cannot read" T-LABEL
   s" named-locked-dir" NAMED!  FX-PATH$ FS:MAKE-DIR
   FX-PATH$ 0 FS:CHMOD-MODE
   [: DIR-REJECTED ;] [: FX-PATH$ $1ED FS:CHMOD-MODE ;] finally ;

\ A required directory gets the load's record of a read that fails with EISDIR,
\ placed at the request.
: TEST-REQUIRED-DIR ( -- )
   s" a required path that is a directory" T-LABEL
   s" required-dir.f" NAMED!  FX-PATH$ FS:MAKE-DIR
   s" require required-dir.f" s" require-dir.f" LINE-FIXTURE
   SB-RESET  S\" error[E-UNREADABLE-SOURCE]: cannot read `required-dir.f`\n --> " SB-APPEND
   FX-PATH$ SB-APPEND  s" :1:9" SB-APPEND
   SB$ 74 LOADED ;

\ The fixture path names a FIFO, which a load's open would wait on.
: FIFO! ( -- )
   FX-PATH$ FS:>PATHZ $180 MKFIFO-CALL 0 T= ;

\ A named FIFO gets the load's record of a source no stamp names, and its
\ status, from hb and the load alike, before any open waits on it.
: TEST-NAMED-FIFO ( -- )
   s" a named input that is a FIFO" T-LABEL
   s" named-fifo" NAMED!  FIFO!
   SB-RESET  s" error[E-UNREADABLE-SOURCE]: cannot read `" SB-APPEND  FX-PATH$ SB-APPEND
   S\" `: is not a regular file\n  = help: load a regular file, whose bytes a stamp" SB-APPEND
   S\"  can name\n\n" SB-APPEND
   SB$ 74 RAN  GT-ERR$ SB$ T$=
   SB$ 74 LOADED  GT-ERR$ SB$ T$= ;

\ procfs states /proc/version as a regular file of size 0 that yields bytes: hb
\ and the load alike reject it once it passes its size.
HB-TARGET-LINUX? [if]
: TEST-NAMED-PROCFS ( -- )
   s" a named input that outruns its size" T-LABEL
   s" named-procfs" NAMED!  s" /proc/version" FX-PATH$ FS:MAKE-SYMLINK
   SB-RESET  s" error[E-UNREADABLE-SOURCE]: cannot read `/proc/version`" SB-APPEND
   S\" : changed while it was read\n  = help: load it again once nothing" SB-APPEND
   S\"  is writing it\n\n" SB-APPEND
   SB$ 74 RAN  GT-ERR$ SB$ T$=
   SB$ 74 LOADED  GT-ERR$ SB$ T$= ;

\ sysfs states /sys/devices/system/cpu/online as a regular file of size 4096 that
\ ends after a few bytes: hb and the load alike reject the short read.
: TEST-NAMED-SYSFS ( -- )
   s" a named input that ends before its size" T-LABEL
   s" named-sysfs" NAMED!  s" /sys/devices/system/cpu/online" FX-PATH$ FS:MAKE-SYMLINK
   SB-RESET  s" error[E-UNREADABLE-SOURCE]: cannot read `/sys/devices/system/cpu/online`" SB-APPEND
   S\" : changed while it was read\n  = help: load it again once nothing" SB-APPEND
   S\"  is writing it\n\n" SB-APPEND
   SB$ 74 RAN  GT-ERR$ SB$ T$=
   SB$ 74 LOADED  GT-ERR$ SB$ T$= ;

\ A missing required file ends the check before a later listed file is read, as
\ it ends the load.
: TEST-LISTED-PROCFS ( -- )
   s" a missing required file before a listed input that outruns its size" T-LABEL
   BASE$ s" listed-procfs" DEP-P PATH-CAP SPAN:MAKE FS:JOIN-PATH-INTO DEP-PU !
   s" /proc/version" DEP-PATH$ FS:MAKE-SYMLINK
   SB-RESET
   s" require listed-absent.f" SB-APPEND LF+
   s" : LP1 ( -- ) ;" SB-APPEND LF+
   s" listed-first.f" FIXTURE!
   LISTED-CHECK
   s" E-MISSING-SOURCE" REJECTED-AS
   0 s" listed-absent.f" 1 9 8 23 AT ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEST-NAMED-PROCFS ( -- ) ;
: TEST-NAMED-SYSFS ( -- ) ;
: TEST-LISTED-PROCFS ( -- ) ;
[then]

\ A required FIFO is rejected at the request, before any open waits on it.
: TEST-REQUIRED-FIFO ( -- )
   s" a required path that is a FIFO" T-LABEL
   s" required-fifo.f" NAMED!  FIFO!
   s" require required-fifo.f" s" require-fifo.f" LINE-FIXTURE
   SB-RESET  S\" error[E-UNREADABLE-SOURCE]: cannot read `required-fifo.f`\n --> " SB-APPEND
   FX-PATH$ SB-APPEND  s" :1:9" SB-APPEND
   SB$ 74 LOADED ;

\ The fixture directory TEST-REQUIRED-UNSEARCHABLE makes unsearchable.
: UNSEARCHABLE$ ( -- str )
   BASE$ s" unsearchable" DIR-P FS:JOIN-PATH {: u:n :}
   DIR-P u >str ;

\ The load's help names UNSEARCHABLE$, not a directory below it.
: UNSEARCHABLE-LOADED ( -- )
   SB-RESET  s" = help: if the directory `" SB-APPEND  UNSEARCHABLE$ SB-APPEND
   s" ` is" SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

\ The load's record of the request under UNSEARCHABLE$: an unreadable file's,
\ placed at the request, its help naming the directory.
: UNSEARCHABLE-REJECTED ( -- )
   SB-RESET  S\" error[E-UNREADABLE-SOURCE]: cannot read `unsearchable/x.f`\n --> " SB-APPEND
   FX-PATH$ SB-APPEND  s" :1:9" SB-APPEND
   SB$ 74 LOADED
   UNSEARCHABLE-LOADED ;

\ A request of 4096 bytes or more, `./` repeated before `lnk/x.f`, gets the help
\ and searched note of the request `lnk/x.f`.
: LONG-REJECTED ( -- )
   SB-RESET  s" require " SB-APPEND
   4096 2 / 0 ?do s" ./" SB-APPEND loop
   S\" lnk/x.f\n" SB-APPEND  s" require-long.f" FIXTURE!
   s" error[E-UNREADABLE-SOURCE]" 74 LOADED
   UNSEARCHABLE-LOADED
   SB-RESET  s" = searched: " SB-APPEND  BASE$ SB-APPEND  s" /lnk/x.f" SB-APPEND  LF+
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

\ A request through `lnk`, a link into UNSEARCHABLE$, names UNSEARCHABLE$,
\ not the searchable directory holding the link.
: LINKED-REJECTED ( -- )
   s" require lnk/x.f" s" require-lnk.f" LINE-FIXTURE
   s" error[E-UNREADABLE-SOURCE]" 74 LOADED
   UNSEARCHABLE-LOADED ;

\ `..` after `alnk`, a link with an absolute target, leaves through it into
\ UNSEARCHABLE$, which the load names; the searched note keeps that `..`.
: PARENT-LINK-REJECTED ( -- )
   s" require alnk/../x.f" s" require-lnk-up.f" LINE-FIXTURE
   s" error[E-UNREADABLE-SOURCE]" 74 LOADED
   UNSEARCHABLE-LOADED
   SB-RESET  s" = searched: " SB-APPEND  BASE$ SB-APPEND  s" /alnk/../x.f" SB-APPEND  LF+
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

\ A required file a directory without search permission hides is unreadable, not
\ missing; its mode goes back to $1ED so the tree can be deleted.
: TEST-REQUIRED-UNSEARCHABLE ( -- )
   s" a required file under a directory that cannot be searched" T-LABEL
   UNSEARCHABLE$ FS:MAKE-DIR
   s" unsearchable/sub" NAMED!  FX-PATH$ FS:MAKE-DIR
   SB-RESET  s" 1 drop" SB-APPEND LF+
   s" unsearchable/x.f" FIXTURE!
   s" unsearchable/sub/x.f" FIXTURE!
   s" lnk" NAMED!  s" unsearchable/sub" FX-PATH$ FS:MAKE-SYMLINK
   s" alnk" NAMED!
   BASE$ s" unsearchable/sub" DIR-P FS:JOIN-PATH {: au:n :}
   DIR-P au >str FX-PATH$ FS:MAKE-SYMLINK
   s" require unsearchable/x.f" s" require-unsearchable.f" LINE-FIXTURE
   UNSEARCHABLE$ 0 FS:CHMOD-MODE
   [: UNSEARCHABLE-REJECTED LONG-REJECTED LINKED-REJECTED
      PARENT-LINK-REJECTED ;]
   [: UNSEARCHABLE$ $1ED FS:CHMOD-MODE ;] finally ;

\ The load meets the undefined word before the require.
: TEST-UNDEFINED-MISSING ( -- )
   s" an undefined word before a require of a missing file" T-LABEL
   SB-RESET
   s" nosuchword require undefined-missing-absent.f" SB-APPEND LF+
   s" undefined-missing.f" FIXTURE!
   s" E-UNDEFINED" s" nosuchword" 1 1 0 10 REJECTED-AT ;

\ A listed file that does not exist is reported before any file is loaded, so
\ the undefined word in the file listed before it is never reached.
: TEST-UNDEFINED-LISTED-MISSING ( -- )
   s" a missing file listed after one with an undefined word" T-LABEL
   s" nosuchword" s" undefined-listed.f" LINE-FIXTURE
   BASE$ s" undefined-listed-absent.f" DEP-P PATH-CAP SPAN:MAKE FS:JOIN-PATH-INTO DEP-PU !
   LISTED-CHECK
   s" E-MISSING-SOURCE" REJECTED-AS
   SB-RESET  s" cannot open `" SB-APPEND  DEP-PATH$ SB-APPEND  s" `" SB-APPEND
   0 s" message" SB$ FIELD=
   UNPLACED ;

\ The load rejects a malformed qualified name at its name.
: TEST-MALFORMED-LOAD ( -- )
   s" a malformed colon definition the load rejects at its `:`" T-LABEL
   s" : P:Q:R ( -- ) ;" s" malformed-colon.f" LINE-FIXTURE
   s" error[E-BAD-QUALIFIED-RECORD]" 70 LOADED
   SB-RESET
   S\" error[E-BAD-QUALIFIED-RECORD]: the record name `P:Q:R` has more than one `:`\n --> "
   SB-APPEND  FX-PATH$ SB-APPEND
   S\" :1:3\n  |\n1 | : P:Q:R ( -- ) ;\n  |   ^^^^^ malformed qualified name\n" SB-APPEND
   s"   = rule: one `:` not at an edge selects a package," SB-APPEND
   S\"  and a second `:` names no word\n" SB-APPEND
   s"   = help: write `P:Q:R` with one `:` between the package and the word," SB-APPEND
   S\"  as `PKG:WORD`\n\n" SB-APPEND
   GT-ERR$ SB$ T$= ;

\ A bad escape is rejected at the literal's opener, before an unclosed string
\ after it. An earlier definition's E-UNDEFINED comes first.
: TEST-BAD-ESCAPE ( -- )
   s" a bad escape" T-LABEL
   s\" s\\\" A\\yB\" 2drop" s" escaped-bad.f" LINE-FIXTURE
   s" E-UNTERMINATED-STRING" s\" s\\\"" 1 1 0 3 REJECTED-AT
   s" a bad escape before a string that never closes" T-LABEL
   SB-RESET
   s\" s\\\" A\\yB\" 2drop" SB-APPEND LF+
   s\" s\" abc" SB-APPEND LF+
   s" escaped-bad-unterminated.f" FIXTURE!
   s" E-UNTERMINATED-STRING" s\" s\\\"" 1 1 0 3 REJECTED-AT
   s" a bad escape in a body before a string that never closes" T-LABEL
   SB-RESET
   s\" : L ( -- ) s\\\" A\\yB\" 2drop ;" SB-APPEND LF+
   s\" s\" abc" SB-APPEND LF+
   s" escaped-bad-body-unterminated.f" FIXTURE!
   s" E-UNTERMINATED-STRING" s\" s\\\"" 1 12 11 14 FIRST-AT
   GJA-LINE# @ 2 T=
   1 s" code" s" E-UNTERMINATED-STRING" FIELD=
   1 S\" s\"" 2 1 29 31 AT
   s" a definition that does not check before a string that never closes" T-LABEL
   SB-RESET
   s" : X ( -- ) NO-SUCH ;" SB-APPEND LF+
   s\" s\" abc" SB-APPEND LF+
   s" undefined-unterminated.f" FIXTURE!
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-UNDEFINED" FIELD=
   0 s" NO-SUCH" 1 12 11 18 AT
   1 s" code" s" E-UNTERMINATED-STRING" FIELD=
   1 S\" s\"" 2 1 21 23 AT ;

\ The load knows no `EPRIM:`, so it rejects the fixture at it: p is the
\ record's place after the path, through its marked source line.
: ENTRY-LOADED ( str -- ) {: p:str :}
   s" error[E-UNDEFINED]" 70 LOADED
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `EPRIM:`\n --> " SB-APPEND
   FX-PATH$ SB-APPEND  p SB-APPEND
   S\"   = help: define `EPRIM:` before this point, or check its spelling\n\n"
   SB-APPEND
   GT-ERR$ SB$ T$= ;

\ The load rejects a program's well-formed primitive entry at its opener.
: TEST-PRIM-ENTRY ( -- )
   s" a primitive entry in a program file, at its opener" T-LABEL
   SB-RESET
   s" \ an entry" SB-APPEND LF+
   s"   EPRIM: FOO PE-N EPRIM;" SB-APPEND LF+
   s" program-entry.f" FIXTURE!
   S\" :2:3\n  |\n2 |   EPRIM: FOO PE-N EPRIM;\n  |   ^^^^^^ not found\n" ENTRY-LOADED ;

\ A declaration piped to hb with no file argument is rejected at its token in
\ `<input>`, as the file's bytes place it, naming no word.
: TEST-STDIN-DECLARATION ( -- )
   s" a declaration read from stdin, at its token in <input>" T-LABEL
   PROC-ARGV-RESET
   s" STRUCTURE a11x<q> FIELD next ^a11x<n> FIELD w read-view<q,q,n> ;STRUCTURE"
   s" --> <input>:1:31" 70 PIPED
   GT-ERR$ s" = word:" STR:CONTAINS? TFALSE ;

\ The canonical path of NAME under the test's root ends the string builder.
: NAMED+ ( str -- )   CANON-NAMED SB-APPEND ;

\ A build's caught failed text that registered two files, a line each.
: REGISTERED-FIXTURE ( -- )
   SB-RESET  s" : FRG-ONE ( -- n ) 1 ;" SB-APPEND LF+  s" registered-one.f" FIXTURE!
   SB-RESET  s" : FRG-TWO ( -- n ) 2 ;" SB-APPEND LF+  s" registered-two.f" FIXTURE!
   SB-RESET
   s\" : FRG-TRY ( -- ) [: s\" require " SB-APPEND  s" registered-one.f" NAMED+
   s"  require " SB-APPEND  s" registered-two.f" NAMED+
   s\"  70 throw\" evaluate-closed ;] catch drop ;" SB-APPEND LF+
   s" FRG-TRY" SB-APPEND LF+
   s" registered.f" FIXTURE! ;

\ hb-build on the fixture, with FLAG unless empty, exits 85 with TEXT in its
\ stderr.
: REGISTERED-BUILD ( str str -- ) {: flag:str text:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/hb-build.f" PROC-ARGV+  s" --" PROC-ARGV+
   flag STR:LEN 0 > IF flag PROC-ARGV+ THEN
   FX-PATH$ PROC-ARGV+  s" -o" PROC-ARGV+  s" registered.out" CANON-NAMED PROC-ARGV+
   text EXIT-STATUS:UNCAUGHT LAUNCHED ;

\ E-FAILED notes each file the text registered: its JSON holds the label
\ once, its value an array of the paths, and its prose a `= registered:` line
\ for each.
: TEST-REGISTERED-NOTES ( -- )
   s" a label two notes repeat is one JSON key, an array of their values" T-LABEL
   REGISTERED-FIXTURE
   s" --json-errors" s\" \"code\":\"E-FAILED\"" REGISTERED-BUILD
   GT-ERR$ GJA-SPLIT-LINES
   GJA-LINE# @ 1 T=
   SB-RESET  s\" \"registered\":[\"" SB-APPEND  s" registered-one.f" NAMED+
   s\" \",\"" SB-APPEND  s" registered-two.f" NAMED+  s\" \"]" SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE
   GJA-LINE# @ 0 > IF 0 GJA-LINE$ GJA-PARSE GJA-RECORD-FORM THEN
   SB-RESET
   s"   = registered: " SB-APPEND  s" registered-one.f" NAMED+ LF+
   s"   = registered: " SB-APPEND  s" registered-two.f" NAMED+ LF+
   s" " SB$ REGISTERED-BUILD ;

: TEST-VALUE-RECORD-NO-TYPE ( -- )
   s" a VALUE-RECORD field with no type under the loader, at the field" T-LABEL
   s" VALUE-RECORD vr x n y END-VALUE-RECORD" s" value-record-no-type.f" LINE-FIXTURE
   s" error[E-BAD-DECLARATION]" 70 LOADED
   SB-RESET
   s" error[E-BAD-DECLARATION]: field `y` of value record `vr` has no type" SB-APPEND
   S\" \n --> " SB-APPEND  FX-PATH$ SB-APPEND
   S\" :1:21\n  |\n1 | VALUE-RECORD vr x n y END-VALUE-RECORD\n" SB-APPEND
   S\"   |                     ^ no type follows\n" SB-APPEND
   S\"   = help: write a declared type after the field's name, as `y n`\n\n" SB-APPEND
   GT-ERR$ SB$ T$= ;

: TEST-VALUE-RECORD-BAD-TYPE ( -- )
   s" a VALUE-RECORD field with an unknown type under the loader, at the type" T-LABEL
   s" VALUE-RECORD vr x n y nope END-VALUE-RECORD" s" value-record-bad-type.f" LINE-FIXTURE
   s" error[E-BAD-DECLARATION]" 70 LOADED
   SB-RESET
   s" error[E-BAD-DECLARATION]: field `y` of value record `vr`" SB-APPEND
   S\"  has an unknown or malformed type\n --> " SB-APPEND  FX-PATH$ SB-APPEND
   S\" :1:23\n  |\n1 | VALUE-RECORD vr x n y nope END-VALUE-RECORD\n" SB-APPEND
   S\"   |                       ^^^^ not a valid type\n" SB-APPEND
   S\"   = help: write a declared type after the field's name, as `y n`\n\n" SB-APPEND
   GT-ERR$ SB$ T$= ;

\ A step is 5 bytes written and 2 decoded: PATH-CAP 4 / steps pass PATH-CAP
\ written only, PATH-CAP 3 * 5 / decoded too, and the resolver takes both.
: STEPS-FIXTURE ( n str -- ) {: steps:n name:str :}
   SB-RESET  s\" s\\\" " SB-APPEND
   steps 0 ?do s\" .\\x2F" SB-APPEND loop
   s\" inc-target.f\" included\nINCLUDED-WORD drop\n" SB-APPEND
   name FIXTURE! ;

\ A string loader's path is the bytes the load's literal makes, at top level and,
\ when its word runs, in a body. A bad escape is rejected at the literal's
\ opener.
: TEST-ESCAPED-PATH ( -- )
   SB-RESET
   s" : INCLUDED-WORD ( -- n ) 7 ;" SB-APPEND LF+
   s" inc-target.f" FIXTURE!
   s" an escaped included path" T-LABEL
   SB-RESET
   s\" s\\\" inc-t\\x61rget.f\" included" SB-APPEND LF+
   s" INCLUDED-WORD drop" SB-APPEND LF+
   s" escaped-included.f" FIXTURE!
   CERTIFIED
   s" an escaped required path" T-LABEL
   SB-RESET
   s\" s\\\" inc-t\\x61rget.f\" required" SB-APPEND LF+
   s" INCLUDED-WORD drop" SB-APPEND LF+
   s" escaped-required.f" FIXTURE!
   CERTIFIED
   s" a plain path holding a backslash" T-LABEL
   SB-RESET
   s" : BS-WORD ( -- n ) 9 ;" SB-APPEND LF+
   s" bs\x41.f" FIXTURE!
   SB-RESET
   s\" s\" bs\\x41.f\" included" SB-APPEND LF+
   s" BS-WORD drop" SB-APPEND LF+
   s" plain-backslash-path.f" FIXTURE!
   CERTIFIED
   s" an escaped path in a body" T-LABEL
   SB-RESET
   s\" : L ( -- ) s\\\" inc-t\\x61rget.f\" included ;" SB-APPEND LF+
   s" L" SB-APPEND LF+
   s" INCLUDED-WORD drop" SB-APPEND LF+
   s" escaped-body-path.f" FIXTURE!
   CERTIFIED
   s" an escaped path with no escape in a body" T-LABEL
   SB-RESET
   s\" : L ( -- ) s\\\" inc-target.f\" included ;" SB-APPEND LF+
   s" L" SB-APPEND LF+
   s" INCLUDED-WORD drop" SB-APPEND LF+
   s" escape-free-body-path.f" FIXTURE!
   CERTIFIED
   SB-RESET
   s" : BODY-A-WORD ( -- n ) 1 ;" SB-APPEND LF+
   s" body-a.f" FIXTURE!
   SB-RESET
   s" : BODY-B-WORD ( -- n ) 2 ;" SB-APPEND LF+
   s" body-b.f" FIXTURE!
   SB-RESET
   s" : BODY-C-WORD ( -- n ) 3 ;" SB-APPEND LF+
   s" body-c.f" FIXTURE!
   s" three escaped paths in a body" T-LABEL
   SB-RESET
   s\" : L ( -- ) s\\\" b\\x6Fdy-a.f\" included" SB-APPEND
   s\"  s\\\" b\\x6Fdy-b.f\" included" SB-APPEND
   s\"  s\\\" b\\x6Fdy-c.f\" included ;" SB-APPEND LF+
   s" L" SB-APPEND LF+
   s" BODY-A-WORD drop BODY-B-WORD drop BODY-C-WORD drop" SB-APPEND LF+
   s" escaped-body-paths.f" FIXTURE!
   CERTIFIED
   s" an escaped path in a body, escaped literals before its package closes" T-LABEL
   SB-RESET
   s" package DPT-ESC" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s\" : L ( -- ) s\\\" b\\x6Fdy-a.f\" included ;" SB-APPEND LF+
   s\" s\\\" X\\x41\" drop" SB-APPEND LF+
   s\" s\\\" Y\\x42YYYYYYYYYYYYYYYYYYYYYYYYYYYYYYYY\" drop" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" DPT-ESC:L" SB-APPEND LF+
   s" BODY-A-WORD drop" SB-APPEND LF+
   s" escaped-body-path-package.f" FIXTURE!
   CERTIFIED
   s" an escaped path over the capacity as written, within it decoded" T-LABEL
   PATH-CAP 4 / s" escaped-steps-fit.f" STEPS-FIXTURE
   CERTIFIED
   s" an escaped path over the capacity decoded, within it normalized" T-LABEL
   PATH-CAP 3 * 5 / s" escaped-steps-over.f" STEPS-FIXTURE
   CERTIFIED
   s" a bad escape in a loader's path" T-LABEL
   SB-RESET
   s\" s\\\" inc-t\\yarget.f\" included" SB-APPEND LF+
   s" require missing-dep.f" SB-APPEND LF+
   s" escaped-bad-path.f" FIXTURE!
   s" E-UNTERMINATED-STRING" s\" s\\\"" 1 1 0 3 REJECTED-AT
   s" a bad escape in a loader's path in a body" T-LABEL
   SB-RESET
   s\" : L ( -- ) s\\\" inc-t\\yarget.f\" included ;" SB-APPEND LF+
   s" require missing-dep.f" SB-APPEND LF+
   s" escaped-bad-body-path.f" FIXTURE!
   s" E-UNTERMINATED-STRING" s\" s\\\"" 1 12 11 14 FIRST-AT
   GJA-LINE# @ 2 T=
   1 s" code" s" E-MISSING-SOURCE" FIELD=
   s" a bad escape in a loader's path in a kernel: body" T-LABEL
   SB-RESET
   s\" kernel: L ( -- ) s\\\" inc-t\\yarget.f\" included ;" SB-APPEND LF+
   s" require missing-dep.f" SB-APPEND LF+
   s" escaped-bad-kernel-path.f" FIXTURE!
   s" E-UNTERMINATED-STRING" s\" s\\\"" 1 18 17 20 FIRST-AT
   GJA-LINE# @ 2 T=
   1 s" code" s" E-MISSING-SOURCE" FIELD= ;

\ A word a create caller made is bound, and typed `-- ^a`, by the run of that
\ caller: its tick is admitted, and a call to it fails its check in source
\ order, after a signature that does not parse and an earlier failing check. A
\ name nothing defines is still the load's compiler's to reject, before any
\ check.
: TEST-MADE ( -- )
   s" a ticked word a create caller made" T-LABEL
   s" : X ( -- ) ['] MADE drop ; X" s" made-tick.f" MADE-FIXTURE
   CERTIFIED
   s" a signature that does not parse and a call of that word" T-LABEL
   s" : X ( -- zz ) MADE ;" s" made-badsig.f" MADE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 3 10 51 53 REJECTED-AT
   s" a signature that does not parse and a tick of that word" T-LABEL
   s" : X ( -- zz ) ['] MADE drop ;" s" made-badsig-tick.f" MADE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 3 10 51 53 REJECTED-AT
   s" that signature, a call of that word and a trust-boundary word" T-LABEL
   s" : X ( -- zz ) MADE evaluate ;" s" made-badsig-unsafe.f" MADE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 3 10 51 53 REJECTED-AT
   s" a trust-boundary word before a call of that word" T-LABEL
   s" : X ( -- ) evaluate MADE ;" s" made-unsafe.f" MADE-FIXTURE
   s" E-UNSAFE" s" evaluate" 3 12 53 61 REJECTED-AT
   s" a call of that word, whose address X does not declare" T-LABEL
   s" : X ( -- ) MADE ;" s" made-call.f" MADE-FIXTURE
   s" E-MISMATCH" s" MADE" 3 12 53 57 REJECTED-AT
   s" a signature that does not parse and a word nothing defines" T-LABEL
   s" : X ( -- zz ) NOPE ;" s" made-nope.f" MADE-FIXTURE
   s" E-UNDEFINED" s" :3:15" 70 LOADED-AT
   s" that signature, a call of MADE and a word nothing defines" T-LABEL
   s" : X ( -- zz ) MADE NOPE ;" s" made-call-nope.f" MADE-FIXTURE
   s" E-UNDEFINED" s" :3:20" 70 LOADED-AT
   s" that signature and a call of MADE, with no parses: declaration for MK" T-LABEL
   s" : MK ( -- ) create ;" s" : X ( -- zz ) MADE ;" s" made-stop.f" MK-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 3 10 38 40 REJECTED-AT ;

\ The fixture's first line: RAW-IMM, an immediate whose effect is not ( -- ),
\ so the load rejects each body that compiles it before it runs.
: RAW-IMM-LINE ( -- )
   SB-RESET
   s" : RAW-IMM ( n -- ) drop ; immediate" SB-APPEND LF+ ;

\ A rejection in the run, before an immediate runs or at `;`, names its token's
\ place in the file though comments, blank lines, tabs and runs of spaces
\ before it are not in the text the load checks.
: TEST-RUN-CAPTURED ( -- )
   s" an unmodeled immediate after comments of both kinds" T-LABEL
   RAW-IMM-LINE
   s" : P ( -- ) s" SB-APPEND 34 SB-APPEND-C s"  a does> b" SB-APPEND 34 SB-APPEND-C
   s"  2drop ( does> here ) " SB-APPEND 92 SB-APPEND-C s"  x does>" SB-APPEND LF+
   s"    RAW-IMM ;" SB-APPEND LF+
   s" imm-comments.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" RAW-IMM" 3 4 95 102 REJECTED-AT
   IMM-EFFECT-NOTES
   s" an unmodeled immediate after a paren comment on its line" T-LABEL
   RAW-IMM-LINE
   s" : P ( -- ) 1 drop ( a note ) RAW-IMM ;" SB-APPEND LF+
   s" imm-paren.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" RAW-IMM" 2 30 65 72 REJECTED-AT
   IMM-EFFECT-NOTES
   s" an unmodeled immediate after blank lines and tabs" T-LABEL
   RAW-IMM-LINE
   s" : P ( -- )" SB-APPEND TAB+ s" 1" SB-APPEND TAB+ TAB+ s" drop" SB-APPEND LF+
   LF+ LF+
   TAB+ s"   RAW-IMM ;" SB-APPEND LF+
   s" imm-blanks.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" RAW-IMM" 5 4 60 67 REJECTED-AT
   IMM-EFFECT-NOTES
   s" a call of MADE, whose address X does not declare, after comments" T-LABEL
   SB-RESET
   s" : MK ( -- ) create ; parses: MK 1" SB-APPEND LF+
   s" MK MADE" SB-APPEND LF+
   s" : X ( -- ) ( c ) " SB-APPEND 92 SB-APPEND-C s"  c" SB-APPEND LF+
   s"    MADE ;" SB-APPEND LF+
   s" made-call-comments.f" FIXTURE!
   s" E-MISMATCH" s" MADE" 4 4 66 70 REJECTED-AT ;

\ An immediate that evaluates text into the body it runs in is rejected at the
\ immediate.
: TEST-IMM-COMPILES ( -- )
   s" an immediate that evaluates into its body" T-LABEL
   SB-RESET
   s\" : EV ( -- ) s\" drop\" evaluate-closed ; immediate" SB-APPEND LF+
   s" : P ( -- ) ( a comment here ) 1 drop EV ;" SB-APPEND LF+
   s" ev-none.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" EV" 2 38 86 88 REJECTED-AT
   0 s" message"
   s" `EV` runs while the definition compiles and may define words or add to a definition"
   FIELD= ;

\ The fixture's first two lines: OPEN2 and OPEN3, definers that evaluate `drop`
\ and `1 1` into the definition they open.
: OPEN-LINES ( -- )
   SB-RESET
   s\" : OPEN2 ( str -- ) EFFECT:EMPTY define-word s\" drop\" evaluate-closed ;" SB-APPEND LF+
   s\" : OPEN3 ( str -- ) EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word s\" 1 1\" evaluate-closed ;" SB-APPEND LF+ ;

\ A rejection at a token a definer evaluates, which no source holds, is placed at the
\ `;` the reader is on; a file token after it keeps its own place.
: TEST-RUN-UNSOURCED ( -- )
   s" an underflow at a drop a definer evaluates, after a comment" T-LABEL
   OPEN-LINES
   s\" s\" Q\" OPEN2 ( a comment ) ;" SB-APPEND LF+
   s" open-none.f" FIXTURE!
   s" E-INPUT-UNDERFLOW" s" ;" 3 27 187 188 REJECTED-AT
   s" a mismatch at a drop in the file after an evaluated one" T-LABEL
   OPEN-LINES
   s\" s\" Q\" OPEN3 ( a comment here )" SB-APPEND LF+
   s"   drop drop ;" SB-APPEND LF+
   s" open-after.f" FIXTURE!
   s" E-MISMATCH" s" drop" 4 8 199 203 REJECTED-AT ;

\ The fixture's first three lines: V reads one token, and M postpones it.
: PP-LINES ( -- )
   SB-RESET
   s" : V ( -- ) parse-name drop ; immediate" SB-APPEND LF+
   s" parses: V 1" SB-APPEND LF+
   s" : M ( -- ) postpone V ; immediate" SB-APPEND LF+ ;

\ A postponed immediate runs when the word runs, so the word that postpones
\ it reads what it reads.
: TEST-IMM-POSTPONED ( -- )
   s" a postponed reading immediate with no parses: declaration" T-LABEL
   PP-LINES
   s" : P ( -- ) M x ;" SB-APPEND LF+
   s" imm-pp-unread.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" M" 4 12 96 97 REJECTED-AT
   0 s" message"
   s" `M` reads the source after it and no `parses:` declaration says how many tokens" FIELD=
   s" a postponed reading immediate with its parses: declaration" T-LABEL
   PP-LINES
   s" parses: M 1" SB-APPEND LF+
   s" : P ( -- ) M x ;" SB-APPEND LF+
   s" imm-pp-read.f" FIXTURE!
   s" " 0 LOADED ;

\ The fixture's first two lines: V executes the xt of W, which reads one token.
: TK-LINES ( -- )
   SB-RESET
   s" : W ( -- ) parse-name drop ;" SB-APPEND LF+
   s" : V ( -- ) ['] W execute ; immediate" SB-APPEND LF+ ;

\ An xt chosen at a branch join keeps the facts of both branches' ticks.
: TK-JOINED ( -- )
   s" an immediate executing an xt one branch ticks from a reading word" T-LABEL
   SB-RESET
   s" : W ( -- ) parse-name drop ;" SB-APPEND LF+
   s" : NOP ( -- ) ;" SB-APPEND LF+
   s" variable FLAG  -1 FLAG !" SB-APPEND LF+
   s" : V ( -- ) FLAG @ 0= IF ['] NOP ELSE ['] W THEN execute ; immediate"
   SB-APPEND LF+
   s" : P ( -- n n ) V 7 5 ;" SB-APPEND LF+
   s" P . ." SB-APPEND LF+
   s" imm-tk-join.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" V" 5 16 152 153 REJECTED-AT ;

\ An immediate reads what the words it ticks and executes read.
: TEST-IMM-TICKED ( -- )
   s" an immediate executing a ticked reading word, with no parses: declaration" T-LABEL
   TK-LINES
   s" : P ( -- n ) V a 5 ;" SB-APPEND LF+
   s" P ." SB-APPEND LF+
   s" imm-tk-unread.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" V" 3 14 79 80 REJECTED-AT
   0 s" message"
   s" `V` reads the source after it and no `parses:` declaration says how many tokens" FIELD=
   s" an immediate executing a ticked reading word, with its parses: declaration" T-LABEL
   TK-LINES
   s" parses: V 1" SB-APPEND LF+
   s" : P ( -- n ) V a 5 ;" SB-APPEND LF+
   s" P ." SB-APPEND LF+
   s" imm-tk-read.f" FIXTURE!
   s" " 0 LOADED
   GT-OUT$ s" 5" STR:CONTAINS? TTRUE
   TK-JOINED ;

\ A body runs an immediate over a stated count of tokens, never through a
\ terminator.
: TEST-IMM-THROUGH ( -- )
   s" an immediate with a parses-through: declaration" T-LABEL
   SB-RESET
   s\" : M ( -- ) begin parse-name s\" ;M\" STR:= until ; immediate" SB-APPEND LF+
   s" parses-through: M 0 ( ;M )" SB-APPEND LF+
   s" : P ( -- ) M a ;M ;" SB-APPEND LF+
   s" imm-through.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" M" 3 12 97 98 REJECTED-AT
   0 s" message"
   s" `M` reads the source after it through a terminator, which runs only at top level" FIELD=
   0 s" help"
   s" use `M` at top level, or drop its `immediate`" FIELD= ;

\ An immediate that appends a definition's items through EFFECT writes into
\ the body it runs in.
: TEST-IMM-ITEM ( -- )
   s" an immediate appending a call through EFFECT:CALL" T-LABEL
   SB-RESET
   s" : NEG ( n -- n ) negate ;" SB-APPEND LF+
   s\" : V ( -- ) s\" NEG\" EFFECT:CALL ; immediate" SB-APPEND LF+
   s" : P ( n -- n ) V ;" SB-APPEND LF+
   s" 5 P ." SB-APPEND LF+
   s" imm-item.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" V" 3 16 84 85 REJECTED-AT
   0 s" message"
   s" `V` runs while the definition compiles and may define words or add to a definition"
   FIELD= ;

\ The fixture: V, an immediate that reads the open definition, then line S.
: CLAUSE-FIXTURE ( str str -- )
   {: s:str name:str :}
   SB-RESET
   s" : V ( -- ) 0 EFFECT:LOCAL@ ; immediate" SB-APPEND LF+
   s SB-APPEND LF+
   name FIXTURE! ;

\ An immediate a does> clause may not run is rejected at the immediate, as in
\ a colon body.
: TEST-IMM-CLAUSE ( -- )
   s" an immediate a does> clause may not run" T-LABEL
   s" : MK ( -- ) create 0 , does> ( -- ) drop V ;" s" imm-clause.f" CLAUSE-FIXTURE
   s" E-UNMODELED-IMMEDIATE" s" V" 2 42 80 81 REJECTED-AT
   s" an immediate a TRUSTED: definer's clause may not run" T-LABEL
   s" TRUSTED: MK ( -- ) create 0 , does> ( -- ) drop V ;" s" imm-clause-trusted.f" CLAUSE-FIXTURE
   s" E-UNMODELED-IMMEDIATE" s" V" 2 49 87 88 REJECTED-AT ;

\ Record 0 of the check: `compile,` at 3:48 keeps V, which reads the source,
\ in the word MK makes, and its type states no `parses`.
: COMPILE-KEPT ( -- )
   0 s" code" s" E-MISMATCH" FIELD=
   0 s" compile," 3 48 98 106 AT
   0 s" message" s" this quotation does more than the type that keeps it states" FIELD=
   0 s" found" s" [ -- parses ]" NOTE= ;

\ `compile,` keeps the word it compiles, so its type states what that word may
\ do: compiling a reader is rejected there, and the check ends at MK, as only
\ its run would tell what it defines.
: TEST-COMPILE-KEPT ( -- )
   s" compile, keeping a reader its type does not state" T-LABEL
   SB-RESET
   s" : V ( -- ) parse-name drop ; immediate" SB-APPEND LF+
   s" parses: V 1" SB-APPEND LF+
   s" : MK ( str -- ) EFFECT:EMPTY define-word ['] V compile, postpone ; ;" SB-APPEND LF+
   s\" s\" Q\" MK" SB-APPEND LF+
   s" imm-compile-kept.f" FIXTURE!
   CHECK  GJA-LINE# @ 2 T=  COMPILE-KEPT
   1 s" code" s" E-CHECK-STOPPED" FIELD=  1 s" MK" 4 7 126 128 AT ;

\ The check's one record is the immediate TOK at LINE:COL (BS BE), which may
\ define words.
: OPAQUE-IMM ( str n n n n -- ) {: tok:str line:n col:n bs:n be:n :}
   s" E-UNMODELED-IMMEDIATE" tok line col bs be REJECTED-AT
   SB-RESET s" `" SB-APPEND tok SB-APPEND
   s" ` runs while the definition compiles and may define words or add to a definition" SB-APPEND
   0 s" message" SB$ FIELD=
   SB-RESET s" drop `immediate` from `" SB-APPEND tok SB-APPEND s" `, write what `" SB-APPEND
   tok SB-APPEND s" ` adds in the definition, or make the words it defines with `define-word`" SB-APPEND
   0 s" help" SB$ FIELD= ;

\ An immediate calling MADE, which a top-level `evaluate` defines to redefine W,
\ is rejected rather than USER certified against the W its run replaces.
: TEST-IMM-OPAQUE ( -- )
   s" an immediate that redefines a word its caller uses" T-LABEL
   SB-RESET
   s" : W ( -- n ) 1 ;" SB-APPEND LF+
   s\" : W2SRC ( -- str ) s\" : W ( -- n n ) 2 3 ;\" ;" SB-APPEND LF+
   s\" s\" : MADE ( -- ) W2SRC evaluate-closed ;\" evaluate" SB-APPEND LF+
   s" : IMMX ( -- ) MADE ; immediate" SB-APPEND LF+
   s" : USER ( -- n ) IMMX W ;" SB-APPEND LF+
   s" USER . cr" SB-APPEND LF+
   s" imm-opaque.f" FIXTURE!
   s" IMMX" 5 17 161 165 OPAQUE-IMM ;

\ An immediate that may move the source root is rejected at the immediate.
: TEST-IMM-ROOTS ( -- )
   s" an immediate moving the source root" T-LABEL
   SB-RESET
   s\" : V ( -- ) s\" /tmp\" SOURCE-ROOT:ROOT! ; immediate" SB-APPEND LF+
   s" : P ( -- n ) V 5 ;" SB-APPEND LF+
   s" P ." SB-APPEND LF+
   s" imm-roots.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" V" 2 14 63 64 REJECTED-AT
   0 s" message"
   s" `V` runs while the definition compiles and may move the source root" FIELD=
   0 s" help" s" move the root at top level, before the definition" FIELD= ;

\ The fixture's first five lines: V calls the deferred D, set to W, which reads
\ one token.
: DC-LINES ( -- )
   SB-RESET
   s" : W ( -- ) parse-name drop ;" SB-APPEND LF+
   s" defer D ( -- )" SB-APPEND LF+
   s" : SET ( -- ) ['] W is D ;" SB-APPEND LF+
   s" SET" SB-APPEND LF+
   s" : V ( -- ) D ; immediate" SB-APPEND LF+ ;

\ Record 0 of the check: `is` at 3:20 keeps W, which reads the source, in D,
\ whose type states no `parses`.
: DC-KEPT ( -- )
   0 s" code" s" E-MISMATCH" FIELD=
   0 s" is" 3 20 63 65 AT
   0 s" message" s" this quotation does more than the type that keeps it states" FIELD= ;

\ A deferred word's type states what the words set in it may do: setting it to
\ a reader its type does not state is rejected where it is kept, and a
\ `parses:` declaration on the immediate that calls it does not admit it.
: TEST-IMM-DEFERRED-CALL ( -- )
   s" an immediate calling a deferred word set to a reader its type does not state" T-LABEL
   DC-LINES
   s" : P ( -- n ) V a 5 ;" SB-APPEND LF+
   s" P ." SB-APPEND LF+
   s" imm-dc-kept.f" FIXTURE!
   CHECK  GJA-LINE# @ 2 T=  DC-KEPT
   1 s" code" s" E-UNDEFINED" FIELD=  1 s" a" 6 16 114 115 AT
   s" the same, with a parses: declaration on the immediate" T-LABEL
   DC-LINES
   s" parses: V 1" SB-APPEND LF+
   s" : P ( -- n ) V a 5 ;" SB-APPEND LF+
   s" P ." SB-APPEND LF+
   s" imm-dc-read.f" FIXTURE!
   CHECK  GJA-LINE# @ 2 T=  DC-KEPT
   1 s" code" s" E-CHECK-STOPPED" FIELD=  1 s" parses:" 6 1 99 106 AT ;

\ A parses: count reads the operand on the next line.
: TEST-IMM-LINE-END ( -- )
   s" a parses: count read across a line end" T-LABEL
   SB-RESET
   s" : V ( -- ) parse-name drop ; immediate" SB-APPEND LF+
   s" parses: V 1" SB-APPEND LF+
   s" : P ( -- n ) V" SB-APPEND LF+
   s"   a 5 ;" SB-APPEND LF+
   s" P ." SB-APPEND LF+
   s" imm-line-end.f" FIXTURE!
   s" " 0 LOADED
   GT-OUT$ s" 5" STR:CONTAINS? TTRUE ;

: TEST-HEAD-CLOSER ( -- )
   s" an if open at the does> ending a definer's head, after a comment" T-LABEL
   SB-RESET
   s" true REJECTION:JSON!" SB-APPEND LF+
   s" : CONST ( n -- ) ( a note ) create dup ," SB-APPEND LF+
   s"    0= if does> ( -- n ) @ ;" SB-APPEND LF+
   s" head-open-cmt.f" FIXTURE!
   s\" \"line\":3,\"column\":10,\"byte_start\":71,\"byte_end\":76" 70 LOADED
   GT-ERR$ s\" \"token\":\"does>\"" STR:CONTAINS? TTRUE ;

: TEST-VARIANT-COLLIDE ( -- )
   s" a variant spelled like a derived word" T-LABEL
   SB-RESET
   s" SUMTYPE tdpos DERIVE eq VARIANT tag ;VARIANT ;SUMTYPE" SB-APPEND LF+
   s" variant-collide.f" FIXTURE!
   s" E-BAD-DECLARATION" s" tag" 1 33 32 35 REJECTED-AT ;

: TEST-DERIVE-PAYLOAD ( -- )
   s" a sum payload DERIVE eq cannot compare" T-LABEL
   SB-RESET
   s" SUMTYPE dpsum DERIVE eq VARIANT hold ^n ;VARIANT ;SUMTYPE"
   SB-APPEND LF+
   s" derive-payload.f" FIXTURE!
   s" E-BAD-DECLARATION" s" ^n" 1 38 37 39 REJECTED-AT ;

: TEST-DERIVE-FIELD ( -- )
   s" a structure field DERIVE eq cannot compare" T-LABEL
   SB-RESET
   s" STRUCTURE dpst DERIVE eq FIELD f ^n ;STRUCTURE" SB-APPEND LF+
   s" derive-field.f" FIXTURE!
   s" E-BAD-DECLARATION" s" ^n" 1 34 33 35 REJECTED-AT ;

: TEST-DERIVE-ENUM-FIELD ( -- )
   s" an enum field DERIVE eq cannot compare" T-LABEL
   SB-RESET
   s" ENUM dpen DERIVE eq VARIANT hold FIELD raw ^u8 ;VARIANT ;ENUM"
   SB-APPEND LF+
   s" derive-enum-field.f" FIXTURE!
   s" E-BAD-DECLARATION" s" ^u8" 1 44 43 46 REJECTED-AT ;

\ The lines `def`, `call` and a body that calls RDN, the word the call makes.
: RDN-FIXTURE ( str str str -- )
   {: def:str call:str name:str :}
   SB-RESET
   def SB-APPEND LF+
   call SB-APPEND LF+
   s" : USE-RDN ( -- ^u8 ) RDN ;" SB-APPEND LF+
   name FIXTURE! ;

\ The lines that load error.f, `def`, `call` and a body that calls E-B, the
\ second code the call declares.
: EB-FIXTURE ( str str str -- )
   {: def:str call:str name:str :}
   SB-RESET
   s" require src/lib/error.f" SB-APPEND LF+
   def SB-APPEND LF+
   call SB-APPEND LF+
   s" : USE-EB ( -- n ) E-B ;" SB-APPEND LF+
   name FIXTURE! ;

\ A definer that reads past the name it creates makes its words, and a quotation
\ that calls one states what it reads and makes.
: TEST-DEFINER-READS ( -- )
   s" a does> definer that reads an operand, with no parses: declaration" T-LABEL
   s" : RD: ( -- ) create parse-name drop 0 c, does> ( -- ^u8 ) ;"
   s" RD: RDN {abc}" s" definer-reads.f" RDN-FIXTURE
   s" " 0 LOADED
   s" a does> definer that reads a second name" T-LABEL
   s" : RD: ( -- ) create 0 c, create 0 c, does> ( -- ^u8 ) ;"
   s" RD: RDM RDN" s" definer-reads-name.f" RDN-FIXTURE
   s" " 0 LOADED
   s" a wrapper of an engine definer that reads an operand" T-LABEL
   s" : RD: ( -- ) 8 BUFFER: parse-name drop ;"
   s" RD: RDN {abc}" s" definer-reads-wrap.f" RDN-FIXTURE
   s" " 0 LOADED
   s" a definer whose one `create` is in a loop" T-LABEL
   s" : RD: ( n -- ) 0 ?do create 0 c, loop ; generates: RD: ( -- ^u8 )"
   s" 2 RD: RDM RDN" s" definer-reads-loop.f" RDN-FIXTURE
   s" " 0 LOADED
   s" a definer that calls itself before its one `create`" T-LABEL
   s" : RD: ( n -- ) dup 0 > if dup 1 - recurse then drop create 0 c, ; generates: RD: ( -- ^u8 )"
   s" 1 RD: RDM RDN" s" definer-reads-recurse.f" RDN-FIXTURE
   s" " 0 LOADED
   s" a definer whose one `create` is in a quotation a word runs twice" T-LABEL
   s" : TW ( [ -- ] -- ) dup execute execute ; : RD: ( -- ) [: create 0 c, ;] TW ; generates: RD: ( -- ^u8 )"
   s" RD: RDM RDN" s" definer-reads-runner.f" RDN-FIXTURE
   s" " 0 LOADED
   s" a definer that calls a parse-name definer twice" T-LABEL
   s\" : TWO ( -- ) -9951 s\" first\" ERROR:CODE -9952 s\" second\" ERROR:CODE ; generates: TWO ( -- n )"
   s" TWO E-A E-B" s" definer-reads-two.f" EB-FIXTURE
   s" " 0 LOADED
   s" a quotation that calls a parse-name definer once creates" T-LABEL
   SB-RESET
   s" require src/lib/error.f" SB-APPEND LF+
   s" TYPED-VARIABLE XC [ -- ]" SB-APPEND LF+
   s\" : SETX ( -- ) [: -9957 s\" c\" ERROR:CODE ;] XC ! ;" SB-APPEND LF+
   s" definer-reads-kept.f" FIXTURE!
   s" found: [ -- creates ]" 70 LOADED
   s" a quotation that calls a definer reading two names reads on" T-LABEL
   SB-RESET
   s" : TD: ( -- ) parse-name drop parse-name EFFECT:EMPTY define-word postpone ; ;" SB-APPEND LF+
   s" generates: TD: ( -- )" SB-APPEND LF+
   s" TYPED-VARIABLE TC [ -- ]" SB-APPEND LF+
   s" : SETT ( -- ) [: TD: ;] TC ! ;" SB-APPEND LF+
   s" definer-reads-two-names.f" FIXTURE!
   s" found: [ -- renders parses ]" 70 LOADED
   s" a stored word counts as running the quotation it is handed more than once" T-LABEL
   SB-RESET
   s" : RUN ( [ -- ] -- ) execute ;" SB-APPEND LF+
   s" TYPED-VARIABLE HV [ [ -- creates ] -- creates ]" SB-APPEND LF+
   s" : SETH ( -- ) ['] RUN HV ! ;" SB-APPEND LF+
   s" definer-reads-handed.f" FIXTURE!
   s" found: [ [ -- ] -- parses creates ]" 70 LOADED
   s" every line of a mismatch shows what a word's input admits" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KP [ -- parses ]" SB-APPEND LF+
   s" : CT swap KP ! 1 + drop ;" SB-APPEND LF+
   s" : V ( -- ) [: parse-name drop ;] dup CT ;" SB-APPEND LF+
   s" admits-headline.f" FIXTURE!
   s" `CT` takes [ -- parses ] n;" 70 LOADED
   s" give `CT` [ -- parses ] n:" 70 LOADED
   s" a type variable shows the same facts wherever it stands" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KP [ -- parses ]" SB-APPEND LF+
   s" : SETP ( [ -- parses ] -- ) KP ! ;" SB-APPEND LF+
   s\" : PE ( -- ) parse-name drop s\" 1 drop\" evaluate-closed ;" SB-APPEND LF+
   s" : APQ ( a [ a -- ] -- ) execute ;" SB-APPEND LF+
   s" : V ( -- ) ['] PE ['] SETP APQ ;" SB-APPEND LF+
   s" admits-variable.f" FIXTURE!
   s" expected: [ -- parses ] [ [ -- parses ] -- ]" 70 LOADED
   s" a definer declared by generates: and then parses: creates once" T-LABEL
   SB-RESET
   s" : D: ( -- ) parse-name EFFECT:EMPTY define-word postpone ; ;" SB-APPEND LF+
   s" generates: D: ( -- )" SB-APPEND LF+
   s" parses: D: 1" SB-APPEND LF+
   s" TYPED-VARIABLE XC [ -- creates ]" SB-APPEND LF+
   s" : SETX ( -- ) [: D: ;] XC ! ;" SB-APPEND LF+
   s" definer-reads-generates-first.f" FIXTURE!
   s" found: [ -- renders creates ]" 70 LOADED ;

\ A control-flow word with no structure open, or another structure's, is one
\ the load cannot compile: it rejects the definition at that word.
: TEST-CONTROL-ORPHAN ( -- )
   s" a signature that does not parse and a then with no if" T-LABEL
   s" : X ( n -- zz ) then ;" s" badsig-then.f" LINE-FIXTURE
   s" E-CONTROL-ORPHAN" s" then" 1 17 16 20 REJECTED-AT
   s" a then with no if before an undefined word" T-LABEL
   s" : X ( n -- n ) then NOPE ;" s" then-undefined.f" LINE-FIXTURE
   s" E-CONTROL-ORPHAN" s" then" 1 16 15 19 REJECTED-AT
   0 s" message" s" this word closes nothing open here" FIELD=
   s" a trust-boundary word before a then with no if" T-LABEL
   s" : X ( n -- n ) evaluate then ;" s" unsafe-then.f" LINE-FIXTURE
   s" E-CONTROL-ORPHAN" s" then" 1 25 24 28 REJECTED-AT
   s" an endcase with no case before an undefined word" T-LABEL
   s" : X ( n -- n ) endcase NOPE ;" s" endcase-undefined.f" LINE-FIXTURE
   s" E-CONTROL-ORPHAN" s" endcase" 1 16 15 22 REJECTED-AT
   s" a signature that does not parse and a then closing a begin" T-LABEL
   s" : X ( n -- zz ) begin then ;" s" badsig-begin-then.f" LINE-FIXTURE
   s" E-CONTROL-ORPHAN" s" then" 1 23 22 26 REJECTED-AT
   s" a leave outside every do before an undefined word" T-LABEL
   s" : X ( n -- n ) leave NOPE ;" s" leave-undefined.f" LINE-FIXTURE
   s" E-NO-LOOP" s" leave" 1 16 15 20 REJECTED-AT ;

: TEST-CONTROL-REASON ( -- )
   s" a loop body that changes the stack's depth" T-LABEL
   s" : X ( n -- n ) 3 0 do dup loop ;" s" loop-depth.f" LINE-FIXTURE
   s" E-MISMATCH" s" loop" 1 27 26 30 REJECTED-AT
   0 s" message" s" the loop body changes the stack's depth" FIELD=
   0 s" expected" s" n" NOTE=
   0 s" found" s" n n" NOTE=
   s" an if arm that changes the stack's depth" T-LABEL
   s" : X ( n bool -- n ) if 1 then ;" s" if-depth.f" LINE-FIXTURE
   s" E-MISMATCH" s" then" 1 26 25 29 REJECTED-AT
   0 s" message" s" the if arm changes the stack's depth" FIELD=
   0 s" expected" s" n" NOTE=
   0 s" found" s" n n" NOTE=
   s" if and else arms that leave different depths" T-LABEL
   s" : X ( n bool -- n ) if 1 else then ;" s" arms-depth.f" LINE-FIXTURE
   s" E-MISMATCH" s" then" 1 31 30 34 REJECTED-AT
   0 s" message" s" the if and else arms leave different stack depths" FIELD=
   0 s" expected" s" n" NOTE=
   0 s" found" s" n n" NOTE=
   s" an i outside every loop" T-LABEL
   s" : X ( -- ) i drop ;" s" i-outside.f" LINE-FIXTURE
   s" E-NO-LOOP" s" i" 1 12 11 12 REJECTED-AT
   0 s" message" s" no loop is open here" FIELD=
   s" a j in a single loop" T-LABEL
   s" : X ( -- ) 3 0 do j drop loop ;" s" j-single.f" LINE-FIXTURE
   s" E-NO-OUTER-LOOP" s" j" 1 19 18 19 REJECTED-AT
   0 s" message" s" no outer loop is open here" FIELD=
   s" an exit inside a loop with no unloop" T-LABEL
   s" : X ( -- ) 3 0 do exit loop ;" s" exit-loop.f" LINE-FIXTURE
   s" E-EXIT-IN-LOOP" s" exit" 1 19 18 22 REJECTED-AT
   0 s" message" s" exit inside a loop needs unloop first" FIELD=
   s" a loop body that changes the return stack's depth" T-LABEL
   s" : X ( -- ) 3 0 do 1 >r loop ;" s" loop-rdepth.f" LINE-FIXTURE
   s" E-LOOP-RETURN-DEPTH" s" loop" 1 24 23 27 REJECTED-AT
   0 s" message" s" the loop body changes the return stack's depth" FIELD=
   s" an if still open at ;" T-LABEL
   s" : X ( bool -- ) if ;" s" if-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 20 19 20 REJECTED-AT
   0 s" message" s" a control structure is still open at the end of the definition" FIELD=
   s" an if still open at ; after a rejected drop" T-LABEL
   s" : X ( -- ) drop 0 0= if ;" s" if-open-drop.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 25 24 25 REJECTED-AT
   0 s" message" s" a control structure is still open at the end of the definition" FIELD=
   s" a case still open at ;" T-LABEL
   s" : X ( n -- ) case ;" s" case-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 19 18 19 REJECTED-AT
   0 s" message" s" a control structure is still open at the end of the definition" FIELD=
   s" a loop that meets an if inside its do" T-LABEL
   s" : X ( -- ) 3 0 do 0 0= if loop then ;" s" loop-in-if.f" LINE-FIXTURE
   s" E-CONTROL-ORPHAN" s" loop" 1 27 26 30 REJECTED-AT
   0 s" message" s" this word closes nothing open here" FIELD=
   s" a loop that meets an if with no do open" T-LABEL
   s" : X ( -- ) 0 0= if loop then ;" s" loop-no-do.f" LINE-FIXTURE
   s" E-NO-LOOP" s" loop" 1 20 19 23 REJECTED-AT
   0 s" message" s" no loop is open here" FIELD=
   s" match arms that unloop different loops" T-LABEL
   SB-RESET
   s" ENUM choice first second ;ENUM" SB-APPEND LF+
   s" : LOB-MATCH ( choice -- ) 3 0 do dup MATCH choice first OF unloop ENDOF second OF ENDOF ;MATCH loop drop ;" SB-APPEND LF+
   s" match-unloop.f" FIXTURE!
   s" E-UNLOOP-JOIN" s" ENDOF" 2 83 113 118 REJECTED-AT
   0 s" message" s" the paths that meet here have unlooped different loops" FIELD= ;

\ The load's compiler takes a second else, as it takes an else over an if's
\ frame: the check fails there, which leaves the rejection to a later undefined
\ word, a signature that does not parse and an earlier trust-boundary word.
: TEST-SECOND-ELSE ( -- )
   s" a second else before an undefined word" T-LABEL
   s" : X ( bool -- ) if else else then NOPE ;" s" else2-undefined.f" LINE-FIXTURE
   s" E-UNDEFINED" s" NOPE" 1 35 34 38 REJECTED-AT
   s" a signature that does not parse and a second else" T-LABEL
   s" : X ( bool -- zz ) if else else then ;" s" badsig-else2.f" LINE-FIXTURE
   s" E-UNKNOWN-SIGNATURE-TYPE" s" zz" 1 15 14 16 REJECTED-AT
   s" a trust-boundary word before a second else" T-LABEL
   s" : X ( bool -- ) evaluate if else else then ;" s" unsafe-else2.f" LINE-FIXTURE
   s" E-UNSAFE" s" evaluate" 1 17 16 24 REJECTED-AT
   s" a second else alone" T-LABEL
   s" : X ( bool -- ) if else else then ;" s" else2.f" LINE-FIXTURE
   s" E-ELSE-TWICE" s" else" 1 25 24 28 REJECTED-AT
   0 s" message" s" this if already has an else" FIELD= ;

\ A structure still open where its definition ends is one the load cannot
\ compile: it rejects the definition at the `;`, or at the `does>` ending a
\ definer's body, unless code after a word that never returns is rejected
\ first. A definer whose head calls a made word is rejected so, never as a
\ duplicate of itself.
: TEST-CONTROL-OPEN ( -- )
   s" a signature that does not parse and an if open at ;" T-LABEL
   s" : X ( n -- zz ) dup if ;" s" badsig-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 24 23 24 REJECTED-AT
   s" a called shadowed name and an IF open at ;" T-LABEL
   s" : SHADE ( -- ) ;" s"    SHADE IF ;" SHADOW-FIXTURE
   s" shade-open.f" FIXTURE!
   s" E-CONTROL-OPEN" s" ;" 8 13 96 97 REJECTED-AT
   s" a trust-boundary word and an if open at ;" T-LABEL
   s" : X ( n -- n ) evaluate if ;" s" unsafe-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 28 27 28 REJECTED-AT
   s" dead code stands before an if left open at ;" T-LABEL
   s" : X ( bool -- ) if exit 1 ;" s" dead-open.f" LINE-FIXTURE
   s" E-DEAD-CODE" s" 1" 1 25 24 25 REJECTED-AT
   s" an if open at the does> ending a definer's body" T-LABEL
   s" : CONST ( n -- ) create dup , 0= if does> ( -- n ) @ ;" s" does-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" does>" 1 37 36 41 REJECTED-AT
   s" an if open at does> after a head call of a made word" T-LABEL
   s" : MYK ( n -- ) MADE drop create dup , 0= if does> ( -- n ) @ ;"
   s" made-does-open.f" MADE-FIXTURE
   s" E-CONTROL-OPEN" s" does>" 3 45 86 91 REJECTED-AT
   s" an if open at does> on the line after a head call of a made word" T-LABEL
   SB-RESET
   s" : MK ( -- ) create ; parses: MK 1" SB-APPEND LF+
   s" MK MADE" SB-APPEND LF+
   s" : MYK ( n -- ) ( c ) MADE drop create dup ," SB-APPEND LF+
   s"    0= if does> ( -- n ) @ ;" SB-APPEND LF+
   s" made-does-open2.f" FIXTURE!
   s" E-CONTROL-OPEN" s" does>" 4 10 95 100 REJECTED-AT
   s" an orphan then before does> after a head call of a made word" T-LABEL
   s" : MYK ( n -- ) MADE drop create dup , then does> ( -- n ) @ ;"
   s" made-does-then.f" MADE-FIXTURE
   s" E-CONTROL-ORPHAN" s" then" 3 39 80 84 REJECTED-AT
   s" an undefined head call and an if open at does>" T-LABEL
   s" : MYK ( n -- ) NOSUCH drop create dup , 0= if does> ( -- n ) @ ;"
   s" made-does-nosuch.f" MADE-FIXTURE
   s" E-UNDEFINED" s" NOSUCH" 3 16 57 63 REJECTED-AT
   s" an if open at the ; ending a does> clause" T-LABEL
   s" : CONST ( n -- ) create , does> ( -- n ) @ dup 0= if ;" s" clause-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 54 53 54 REJECTED-AT
   s" a match open at ;" T-LABEL
   SB-RESET
   s" SUMTYPE mres VARIANT ok n ;VARIANT ;SUMTYPE" SB-APPEND LF+
   s" : X ( mres -- n ) MATCH mres ok OF 1 ;" SB-APPEND LF+
   s" match-open.f" FIXTURE!
   s" E-MATCH-UNTERMINATED" s" ;" 2 38 81 82 REJECTED-AT ;

\ A does> clause that walks no token and fails its end-of-body check is
\ rejected at its closing `;`, on that token's own line and bytes. The parses:
\ declaration then names a rejected word, whose mention is no record of its own.
: TEST-EMPTY-CLAUSE ( -- )
   s" an empty does> clause rejected at its ;" T-LABEL
   s" : MYK ( n -- ) create drop does> ( -- ) ;" s" empty-clause.f" LINE-FIXTURE
   s" E-MISMATCH" s" ;" 1 41 40 41 REJECTED-AT
   s" an empty does> clause rejected at its ; on a later line" T-LABEL
   SB-RESET
   s" : MYK ( n -- ) create drop" SB-APPEND LF+
   s"   does> ( -- )" SB-APPEND LF+
   s"   ;" SB-APPEND LF+
   s" empty-clause-lines.f" FIXTURE!
   s" E-MISMATCH" s" ;" 3 3 44 45 REJECTED-AT
   s" an empty does> clause of a definer with a parses: declaration" T-LABEL
   s" : MK ( n -- ) create , does> ( -- ) ; parses: MK 1" s" empty-clause-parses.f" LINE-FIXTURE
   s" E-MISMATCH" s" ;" 1 37 36 37 REJECTED-AT ;

\ A TRUSTED: definer's clause is judged, in its parent's regime, before the
\ definer's row.
: TEST-TRUSTED-CLAUSE ( -- )
   s" a trusted definer's clause that leaves too much" T-LABEL
   s" TRUSTED: D ( n -- ) create , does> ( ^n -- n ) dup ;"
   s" trusted-clause.f" LINE-FIXTURE
   s" E-MISMATCH" s" dup" 1 48 47 50 REJECTED-AT
   s" a trusted definer's clause that leaves a cell it promises none of" T-LABEL
   s" TRUSTED: DF ( -- ) create does> ( -- ) drop 1 2 + ;"
   s" trusted-clause-none.f" LINE-FIXTURE
   s" E-MISMATCH" s" +" 1 49 48 49 REJECTED-AT
   s" a trusted definer's empty clause, at its ;" T-LABEL
   SB-RESET
   s" TRUSTED: D ( n -- ) create drop" SB-APPEND LF+
   s"   does> ( -- )" SB-APPEND LF+
   s"   ;" SB-APPEND LF+
   s" trusted-clause-empty.f" FIXTURE!
   s" E-MISMATCH" s" ;" 3 3 49 50 REJECTED-AT
   s" an if open at the ; ending a trusted definer's clause" T-LABEL
   s" TRUSTED: D ( n -- ) create , does> ( -- n ) @ dup if ;"
   s" trusted-clause-open.f" LINE-FIXTURE
   s" E-CONTROL-OPEN" s" ;" 1 54 53 54 REJECTED-AT
   s" a quotation in a trusted definer's clause reads a local" T-LABEL
   s" TRUSTED: D ( n -- ) create , does> ( -- n ) @ {: a:n :} [: a ;] execute ;"
   s" trusted-clause-local.f" LINE-FIXTURE
   s" E-BAD-LOCAL-SHAPE" s" a" 1 60 59 60 REJECTED-AT
   s" a trusted definer's clause and its own row" T-LABEL
   s" TRUSTED: D ( -- nosuch:fam ) create does> ( ^n -- n ) dup ;"
   s" trusted-clause-row.f" LINE-FIXTURE
   CHECK
   GJA-LINE# @ 2 T=
   0 s" code" s" E-MISMATCH" FIELD=
   0 s" dup" 1 55 54 57 AT
   1 s" code" s" E-BAD-STORED-SIGNATURE" FIELD=
   1 s" nosuch:fam" 1 17 16 26 AT
   s" a made word in a trusted definer's clause" T-LABEL
   MADE-LINES
   s" TRUSTED: D ( n -- ) create , does> ( -- n ) @ MADE drop ;" SB-APPEND LF+
   s" 5 D W1" SB-APPEND LF+
   s" trusted-clause-made.f" FIXTURE!
   s" " 0 LOADED
   s" a second does> in a trusted definer, before its row" T-LABEL
   s" TRUSTED: D ( -- nosuch:fam ) create does> ( -- n ) @ does> ( -- n ) @ ;"
   s" trusted-clause-twice.f" LINE-FIXTURE
   s" E-DOES-TWICE" s" does>" 1 54 53 58 REJECTED-AT ;

\ A callback binder in a clause's signature is rejected where it is written,
\ naming the definer, whether the definer runs or a later does> replaces the clause.
: BINDER-MESSAGE$ ( -- str )
   s" the declared signature of `DF` binds a callback scope" ;

: TEST-CLAUSE-BINDER ( -- )
   s" a definer whose clause binds a callback scope" T-LABEL
   s" : DF ( -- ) create 0 , does> ( forall<p,[ a -- ]> -- ) drop drop ;"
   s" clause-binder.f" LINE-FIXTURE
   s" E-BAD-SIGNATURE" s" forall<" 1 32 31 38 REJECTED-AT
   0 s" message" BINDER-MESSAGE$ FIELD=
   s" a trusted definer whose clause binds a callback scope" T-LABEL
   s" TRUSTED: DF ( -- ) create 0 , does> ( forall<p,[ a -- ]> -- ) drop drop ;"
   s" trusted-clause-binder.f" LINE-FIXTURE
   s" E-BAD-SIGNATURE" s" forall<" 1 39 38 45 REJECTED-AT
   0 s" message" BINDER-MESSAGE$ FIELD=
   s" a clause with a callback binder that a later does> replaces" T-LABEL
   SB-RESET
   s" : DF ( -- ) create 0 , does> ( forall<p,[ a -- ]> -- ) drop drop ;" SB-APPEND LF+
   s" : R ( -- ) DF does> ( -- n ) drop 3 ;" SB-APPEND LF+
   s" R F" SB-APPEND LF+
   s" clause-binder-replaced.f" FIXTURE!
   s" E-BAD-SIGNATURE" s" forall<" 1 32 31 38 FIRST-AT
   0 s" message" BINDER-MESSAGE$ FIELD= ;

\ A structure or FUNCTION: group still open when its file ends, or when another
\ declaration opens, is rejected at the token that opened it.
: TEST-UNCLOSED ( -- )
   s" a structure still open at the file's end" T-LABEL
   s" BEGIN-STRUCTURE P" s" unclosed.f" LINE-FIXTURE
   s" E-UNCLOSED" s" BEGIN-STRUCTURE" 1 1 0 15 REJECTED-AT
   s" a structure opened inside an open one" T-LABEL
   SB-RESET
   s" BEGIN-STRUCTURE P" SB-APPEND LF+
   s" BEGIN-STRUCTURE Q" SB-APPEND LF+
   s" unclosed-nested.f" FIXTURE!
   s" E-UNCLOSED" s" BEGIN-STRUCTURE" 1 1 0 15 REJECTED-AT
   s" a FUNCTION: group still open at the file's end" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: F getpid ( -- i32 )" SB-APPEND LF+
   s" unclosed-ffi.f" FIXTURE!
   s" E-UNCLOSED" s" FUNCTION:" 3 1 42 51 REJECTED-AT
   s" a structure opened inside an open FUNCTION: group" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: F getpid ( -- i32 )" SB-APPEND LF+
   s" BEGIN-STRUCTURE P" SB-APPEND LF+
   s" END-STRUCTURE" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" unclosed-ffi-nested.f" FIXTURE!
   s" E-UNCLOSED" s" FUNCTION:" 3 1 42 51 REJECTED-AT ;

: TAKEN$ ( -- str )
   s" `GP` is already defined in this wordlist" ;

\ The check's one record is GP's duplicate at its name.
: TAKEN-AT ( -- )
   s" E-DUPLICATE-DEFINITION" s" GP" 4 11 70 72 REJECTED-AT
   0 s" message" TAKEN$ FIELD= ;

\ A FUNCTION: whose name is taken is rejected at the name before the group
\ opens, so an unclosed one is not rejected for being open.
: TEST-TAKEN-FUNCTION ( -- )
   s" a FUNCTION: name already taken" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" : GP ( -- n ) 1 ;" SB-APPEND LF+
   s" FUNCTION: GP getpid ( -- n )" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" taken-ffi.f" FIXTURE!
   TAKEN-AT
   s" a FUNCTION: name already taken, left open" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" : GP ( -- n ) 1 ;" SB-APPEND LF+
   s" FUNCTION: GP getpid ( -- n )" SB-APPEND LF+
   s" taken-ffi-open.f" FIXTURE!
   TAKEN-AT ;

\ A FUNCTION: inside an open declaration rejects the open one at its opener
\ before its own name is tested, though that name is taken.
: TEST-TAKEN-FUNCTION-NESTED ( -- )
   s" a taken FUNCTION: name inside an open structure" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" : GP ( -- n ) 1 ;" SB-APPEND LF+
   s" BEGIN-STRUCTURE P" SB-APPEND LF+
   s" FUNCTION: GP getpid ( -- n )" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" END-STRUCTURE" SB-APPEND LF+
   s" taken-ffi-nested.f" FIXTURE!
   s" E-UNCLOSED" s" BEGIN-STRUCTURE" 4 1 60 75 REJECTED-AT ;

\ A CALLBACK: inside an open declaration rejects the open one at its opener
\ before its own name is claimed, though that name is taken.
: TEST-TAKEN-CALLBACK-NESTED ( -- )
   s" a taken CALLBACK: name inside an open structure" T-LABEL
   SB-RESET
   s" require src/lib/ffi-callback.f" SB-APPEND LF+
   s" : GP ( -- n ) 1 ;" SB-APPEND LF+
   s" BEGIN-STRUCTURE P" SB-APPEND LF+
   s" CALLBACK: GP ( -- )" SB-APPEND LF+
   s" ;CALLBACK" SB-APPEND LF+
   s" END-STRUCTURE" SB-APPEND LF+
   s" taken-cb-nested.f" FIXTURE!
   s" E-UNCLOSED" s" BEGIN-STRUCTURE" 3 1 49 64 REJECTED-AT ;

\ A FUNCTION: name no definer takes is rejected at the name, as `:` would
\ reject it, before the group opens.
: TEST-WALLED-FUNCTION ( -- )
   s" a FUNCTION: name that is a keyword" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: create getpid ( -- n )" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" taken-ffi-keyword.f" FIXTURE!
   s" E-RESERVED-DEFINITION" s" create" 3 11 52 58 REJECTED-AT
   s" a FUNCTION: name that is a number, left open" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: 42 getpid ( -- n )" SB-APPEND LF+
   s" taken-ffi-number.f" FIXTURE!
   s" E-NUMERIC-DEFINITION" s" 42" 3 11 52 54 REJECTED-AT ;

\ A FUNCTION: name the engine holds is rejected at the name as ;FUNCTION would
\ reject it: a primitive's as taken, a sealed package's as sealed.
: TEST-TAKEN-ENGINE-FUNCTION ( -- )
   s" a FUNCTION: name a primitive holds, left open" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: VARIADIC getpid ( -- n )" SB-APPEND LF+
   s" taken-ffi-prim.f" FIXTURE!
   s" E-DUPLICATE-DEFINITION" s" VARIADIC" 3 11 52 60 REJECTED-AT
   s" a FUNCTION: name in a sealed package" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" s" SB-APPEND 34 SB-APPEND-C s"  a" SB-APPEND 34 SB-APPEND-C
   s"  s" SB-APPEND 34 SB-APPEND-C s"  b" SB-APPEND 34 SB-APPEND-C
   s"  STR:= drop" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: STR:= getpid ( -- n )" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" taken-ffi-sealed.f" FIXTURE!
   s" E-SEALED-PACKAGE" s" STR:=" 4 11 75 80 REJECTED-AT ;

\ A FUNCTION: name with a second colon is rejected at the name, though the
\ effect after it is read first.
: TEST-QUALIFIED-FUNCTION ( -- )
   s" a FUNCTION: name with two colons" T-LABEL
   SB-RESET
   s" require src/lib/ffi-abi.f" SB-APPEND LF+
   s" PROCESS-SYMBOLS" SB-APPEND LF+
   s" FUNCTION: A:B:C getpid ( -- n )" SB-APPEND LF+
   s" ;FUNCTION" SB-APPEND LF+
   s" qualified-ffi.f" FIXTURE!
   s" E-BAD-QUALIFIED-RECORD" s" A:B:C" 3 11 52 57 REJECTED-AT ;

\ A throw nothing catches, of a code no table names and outside the exit
\ statuses 1..255, ends the load with one E-THROW record at the word that threw
\ it, in the file whose text ran that word. -100000 lies in error.f's range for
\ programs' own codes, which Habu never names.
\ A throw from an evaluated text is placed at the word that ran the text.
: TEST-UNCAUGHT ( -- )
   s" a throw nothing catches" T-LABEL
   SB-RESET
   s" : fail ( -- ) -100000 throw ;" SB-APPEND LF+
   s" fail" SB-APPEND LF+
   s" uncaught.f" FIXTURE!
   s" E-THROW" s" :2:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T=
   FX-P DEP-P FX-PU @ BYTE-COPY  FX-PU @ DEP-PU !
   s" a throw nothing catches in a required file" T-LABEL
   s" require uncaught.f" s" uncaught-outer.f" LINE-FIXTURE
   s" error[E-THROW]" EXIT-STATUS:UNCAUGHT LOADED
   SB-RESET  s" --> " SB-APPEND  DEP-PATH$ SB-APPEND  s" :2:1" SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T=
   s" a throw nothing catches in an evaluated text" T-LABEL
   SB-RESET
   s" : EV ( -- ) s" SB-APPEND  34 SB-APPEND-C
   s"  1 2 -77 throw" SB-APPEND  34 SB-APPEND-C
   s"  evaluate-closed ;" SB-APPEND LF+
   s" EV" SB-APPEND LF+
   s" uncaught-eval.f" FIXTURE!
   s" error[" EXIT-STATUS:UNCAUGHT LOADED
   SB-RESET  s" --> " SB-APPEND  FX-PATH$ SB-APPEND  s" :2:1" SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE
   GT-ERR$ s" = evaluated:" STR:CONTAINS? TTRUE
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ An uncaught throw's record notes the word whose `throw` began it and the file
\ that word came from, never the top-level token alone: a word two calls below
\ the top level; through `finally`, the body's word, while a cleanup that
\ throws and catches leaves no word to note, never its own thrower; a literal
\ `throw` at the top level, which no word ran, notes none; a caught code thrown
\ on, the word that first threw it, unless a caught inner throw or a callee's
\ throw on came between; a caught 0 thrown on, the word that threw it. A copied
\ word holding a call that throws a caught code on keeps the text it stated.
: THROWN-BY ( str -- ) {: w:str :}
   SB-RESET  s" = thrown by: `" SB-APPEND  w SB-APPEND  s" ` in " SB-APPEND
   FX-PATH$ SB-APPEND
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

: TEST-THROWN-BY ( -- )
   s" an uncaught throw notes the word that threw it" T-LABEL
   SB-RESET
   s" require src/lib/error.f" SB-APPEND LF+
   S\" -100001 s\" a probe of a throw's place\" ERROR:CODE E-PLACE-PROBE" SB-APPEND LF+
   s" : DEEP ( -- ) E-PLACE-PROBE throw ;" SB-APPEND LF+
   s" : MID ( -- ) DEEP ;" SB-APPEND LF+
   s" : TOP ( -- ) MID ;" SB-APPEND LF+
   s" TOP" SB-APPEND LF+
   s" thrown-deep.f" FIXTURE!
   s" E-PLACE-PROBE" s" :6:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   s" DEEP" THROWN-BY
   s" a throw on through finally notes the body's word" T-LABEL
   SB-RESET
   s" : CLEAN ( -- ) ;" SB-APPEND LF+
   s" : BODY ( -- ) -100003 throw ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY ['] CLEAN finally ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-finally.f" FIXTURE!
   s" E-THROW" s" :4:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   s" BODY" THROWN-BY
   s" a cleanup's caught throw is not the throw on's word" T-LABEL
   SB-RESET
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : CLEAN ( -- ) ['] INNER catch drop ;" SB-APPEND LF+
   s" : BODY ( -- ) -100003 throw ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY ['] CLEAN finally ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-cleanup.f" FIXTURE!
   s" E-THROW" s" :5:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" thrown by" STR:CONTAINS? TFALSE
   GT-ERR$ s" called by" STR:CONTAINS? TFALSE
   s" a literal throw at the top level notes no word" T-LABEL
   SB-RESET
   s" -100002 throw" SB-APPEND LF+
   s" thrown-top.f" FIXTURE!
   s" E-THROW" s" :1:9" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" thrown by" STR:CONTAINS? TFALSE
   GT-ERR$ s" called by" STR:CONTAINS? TFALSE
   s" a caught code thrown on notes the word that first threw it" T-LABEL
   SB-RESET
   s" : BODY ( -- ) -100007 throw ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} rc 0<> if rc throw then ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-on.f" FIXTURE!
   s" E-THROW" s" :3:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   s" BODY" THROWN-BY
   s" a throw on after a caught inner throw notes no word" T-LABEL
   SB-RESET
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : BODY ( -- ) -100007 throw ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} ['] INNER catch drop rc 0<> if rc throw then ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-on-inner.f" FIXTURE!
   s" E-THROW" s" :4:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" thrown by" STR:CONTAINS? TFALSE
   GT-ERR$ s" called by" STR:CONTAINS? TFALSE
   s" a callee that throws a caught code on notes no word" T-LABEL
   SB-RESET
   s" : BODY ( -- ) -100007 throw ;" SB-APPEND LF+
   s" : SETTLE ( n -- ) {: rc:n :} rc 0<> if rc throw then ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} rc SETTLE ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-hop.f" FIXTURE!
   s" E-THROW" s" :4:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" thrown by" STR:CONTAINS? TFALSE
   GT-ERR$ s" called by" STR:CONTAINS? TFALSE
   s" a copied word holding a call throws a caught code on with its text" T-LABEL
   SB-RESET
   s" require src/lib/reason.f" SB-APPEND LF+
   s" : RAISE ( n -- ) dup 0<> if throw then drop ;" SB-APPEND LF+
   s" : CLEAN ( n n -- n ) nip ;" SB-APPEND LF+
   s" : SETTLE ( n n -- ) CLEAN RAISE ;" SB-APPEND LF+
   S\" : WORK ( -- ) s\" the work failed\" -100001 REASON:THROW ;" SB-APPEND LF+
   s" : RUN ( n -- ) ['] WORK catch SETTLE ;" SB-APPEND LF+
   s" 1 RUN" SB-APPEND LF+
   s" thrown-copy-hop.f" FIXTURE!
   s" E-THROW" s" :7:3" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" = reason: the work failed" STR:CONTAINS? TTRUE
   s" a callee over a caught cell it does not take notes itself" T-LABEL
   SB-RESET
   s" : BODY ( -- ) -100007 throw ;" SB-APPEND LF+
   s" : RUN-UNDER ( R n [ R -- R ] -- R n ) swap >r execute r> dup 0= if -100007 throw then ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} rc 0 [: ;] RUN-UNDER 2drop ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-under.f" FIXTURE!
   s" E-THROW" s" :4:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   s" RUN-UNDER" THROWN-BY
   GT-ERR$ s" = called by: `MAIN` in " STR:CONTAINS? TTRUE
   s" a caught 0 thrown on notes the word that threw it" T-LABEL
   SB-RESET
   s" : BODY ( -- ) ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} rc throw ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" thrown-zero.f" FIXTURE!
   s" E-THROW-ZERO" s" :3:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   s" MAIN" THROWN-BY ;

\ Appends the note line labelled k of word w in the fixture's file, then the
\ next line's margin.
: NOTE+ ( str str -- )
   {: k:str w:str :}
   s" = " SB-APPEND  k SB-APPEND  s" : `" SB-APPEND  w SB-APPEND
   s" ` in " SB-APPEND  FX-PATH$ SB-APPEND  LF+  s"   " SB-APPEND ;

: CALLED+ ( str -- )
   {: w:str :}
   s" called by" w NOTE+ ;

\ The fixture's first lines: DEEP throws a nonzero code, and LOW calls it, not
\ as a tail call. Both are marked `keep-call`, so neither is copied into its caller.
: CHAIN-FIXTURE ( -- )
   SB-RESET
   s" : DEEP ( n -- ) dup 0<> if throw then drop ; keep-call" SB-APPEND LF+
   s" : LOW ( -- n ) -100011 DEEP 1 ; keep-call" SB-APPEND LF+ ;

\ The first offset of b in a, else -1.
: OFFSET-OF ( str str -- n )
   STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ The uncaught record's text from its `thrown by` note naming DEEP up to its
\ `(N calls left out)` item, the inner half of a chain past 64 calls; empty
\ unless both are there, in that order.
: INNER-HALF$ ( -- str )
   GT-ERR$ {: e:str :}
   e s" = thrown by: `DEEP`" OFFSET-OF {: from:n :}
   e s" = called by: (" OFFSET-OF {: to:n :}
   from 0 <  to from <  or if  e 0 0 STR:SLICE exit  then
   e from to from - STR:SLICE ;

\ An uncaught throw's record notes, after the word whose `throw` began it,
\ each word on its call chain up to the top-level token, innermost first:
\ three callers; through a catch whose word throws the code on, the catching
\ word once among them; past 64 calls, the innermost and outermost 32 with
\ an item for the calls left out between.
: TEST-CALLED-BY ( -- )
   s" an uncaught throw notes the words that called its thrower" T-LABEL
   CHAIN-FIXTURE
   s" : MID ( -- n ) LOW 1 + ; keep-call" SB-APPEND LF+
   s" : TOP ( -- n ) MID 1 + ;" SB-APPEND LF+
   s" TOP drop" SB-APPEND LF+
   s" thrown-chain.f" FIXTURE!
   s" E-THROW" s" :5:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   SB-RESET  s" thrown by" s" DEEP" NOTE+
   s" LOW" CALLED+  s" MID" CALLED+  s" TOP" CALLED+
   GT-ERR$ SB$ STR:CONTAINS? TTRUE
   GT-ERR$ s" called by" STR:COUNT-SUB 3 T=
   s" a call chain goes on through a catch that throws on" T-LABEL
   CHAIN-FIXTURE
   s" : LOWER ( -- ) LOW drop ;" SB-APPEND LF+
   s" : MID ( -- n ) ['] LOWER catch {: rc:n :}" SB-APPEND
   s"  rc 0<> if rc throw then 1 ;" SB-APPEND LF+
   s" : TOP ( -- n ) MID 1 + ;" SB-APPEND LF+
   s" TOP drop" SB-APPEND LF+
   s" thrown-chain-on.f" FIXTURE!
   s" E-THROW" s" :6:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   SB-RESET  s" thrown by" s" DEEP" NOTE+
   s" LOW" CALLED+  s" LOWER" CALLED+  s" MID" CALLED+  s" TOP" CALLED+
   GT-ERR$ SB$ STR:CONTAINS? TTRUE
   GT-ERR$ s" called by" STR:COUNT-SUB 4 T=
   s" a call chain past 64 calls leaves out its middle" T-LABEL
   CHAIN-FIXTURE
   s" : R ( n -- n ) dup 0= if -100011 DEEP then 1 - recurse 1 + ;" SB-APPEND LF+
   s" : OUTER ( -- n ) 100 R 1 + ; keep-call" SB-APPEND LF+
   s" : TOP ( -- n ) OUTER 1 + ;" SB-APPEND LF+
   s" TOP drop" SB-APPEND LF+
   s" thrown-chain-far.f" FIXTURE!
   s" E-THROW" s" :6:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   INNER-HALF$ s" = called by: `R` in " STR:COUNT-SUB 31 T=
   INNER-HALF$ s" = called by: " STR:COUNT-SUB 31 T=
   GT-ERR$ s" = called by: (" STR:COUNT-SUB 1 T=
   SB-RESET  s" R" CALLED+  s" OUTER" CALLED+  s" TOP" CALLED+
   GT-ERR$ SB$ STR:CONTAINS? TTRUE ;

\ A record its throw carried survives a finally whose cleanup throws and
\ catches: the load prints that record, not E-THROW.
: TEST-FINALLY-CARRIED ( -- )
   s" a carried record through finally's cleanup" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : CLEAN ( -- ) ['] INNER catch drop ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY ['] CLEAN finally ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" finally-carried.f" FIXTURE!
   s" error[E-PROBE]: probe text" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ A caught code thrown on in the body that caught it keeps its record, after a
\ cleanup that throws and catches, whether the stack or a local holds it.
: TEST-RETHROW-STACK ( -- )
   s" a caught code thrown on from the stack keeps its record" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : CLEAN ( -- ) ['] INNER catch drop ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch dup 0<> if CLEAN throw then drop ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-stack.f" FIXTURE!
   s" error[E-PROBE]: probe text" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

: TEST-RETHROW-LOCAL ( -- )
   s" a caught code thrown on from a local keeps its record" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : CLEAN ( -- ) ['] INNER catch drop ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} CLEAN rc 0<> if rc throw then ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-local.f" FIXTURE!
   s" error[E-PROBE]: probe text" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ A caught code thrown on out of a word the body handed it to keeps its record.
: TEST-RETHROW-HOP ( -- )
   s" a caught code thrown on out of a word it was handed keeps its record" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : SETTLE ( n -- ) {: rc:n :} ['] INNER catch drop rc 0<> if rc throw then ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} rc SETTLE ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-hop.f" FIXTURE!
   s" error[E-PROBE]: probe text" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ A caught code joined with another value at an arm is a new throw.
: TEST-RETHROW-JOINED ( -- )
   s" a caught code joined with another value is a new throw" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch dup 9999 = if drop 9998 then dup 0<> if throw then drop ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-joined.f" FIXTURE!
   s" error[E-THROW]: nothing caught a throw of code 9998" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" E-PROBE" STR:CONTAINS? TFALSE
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ A record kept after the catch answered its code is not the caught throw's: the
\ code thrown on is a new throw.
: TEST-RETHROW-KEPT-SINCE ( -- )
   s" a caught code thrown on after a later kept record is a new throw" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   S\" : BODY2 ( -- ) s\" E-PROBE2\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe two\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} ['] BODY2 catch drop rc 0<> if rc throw then ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-kept-since.f" FIXTURE!
   s" error[E-THROW]: nothing caught a throw of code 9999" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" E-PROBE" STR:CONTAINS? TFALSE
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

: TEST-RETHROW-RSTACK ( -- )
   s" a caught code thrown on through the return stack keeps its record" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : CLEAN ( -- ) ['] INNER catch drop ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch >r CLEAN r> dup 0<> if throw then drop ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-rstack.f" FIXTURE!
   s" error[E-PROBE]: probe text" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ `ri throw` never runs, but it counts INNER's catch, so each catch keeps a slot
\ of its own: a slot shared with BODY's would lose the record.
: TEST-RETHROW-TWO ( -- )
   s" a caught code thrown on past a second counted catch keeps its record" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : INNER ( -- ) 5000 throw ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} ['] INNER catch {: ri:n :}" SB-APPEND
   s"  rc 0<> if rc throw then ri throw ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-two.f" FIXTURE!
   s" error[E-PROBE]: probe text" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

: TEST-RETHROW-QUOT ( -- )
   s" a caught local thrown from a quotation is a new throw" T-LABEL
   SB-RESET
   S\" : BODY ( -- ) s\" E-PROBE\" REJECTION:OPEN" SB-APPEND
   S\"  s\" probe text\" REJECTION:EMIT-STR" SB-APPEND
   s"  REJECTION:SAVE 9999 REJECTION:PASS ;" SB-APPEND LF+
   s" : MAIN ( -- ) ['] BODY catch {: rc:n :} rc 0<> if [: rc throw ;] execute then ;" SB-APPEND LF+
   s" MAIN" SB-APPEND LF+
   s" rethrow-quot.f" FIXTURE!
   s" error[E-THROW]: nothing caught a throw of code 9999" EXIT-STATUS:UNCAUGHT LOADED
   GT-ERR$ s" E-PROBE" STR:CONTAINS? TFALSE
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ A catch of a body over `[ R -- S ]` certifies when a throw is passed on after
\ it (a, b): only the success arm of its code gives back the row it leaves
\ stale. Returning that row without the success arm (c) is E-STALE-READ.
: TEST-CATCH-ROWS ( -- )
   s" a catch of a body that ends in another row passes its row on" T-LABEL
   SB-RESET
   s" : FAIL ( n -- ) throw ;" SB-APPEND LF+
   s" : HELD ( R [ R -- S ] -- S ) {: x :}" SB-APPEND LF+
   s"    [: x [: ;] finally ;] catch {: code:n :}" SB-APPEND LF+
   s"    code 0= if exit then" SB-APPEND LF+
   s"    code FAIL ;" SB-APPEND LF+
   s" catch-rows-a.f" FIXTURE!  CERTIFIED
   SB-RESET
   s" : HELD ( R [ R -- S ] -- S ) {: x :}" SB-APPEND LF+
   s"    [: x execute ;] catch {: code:n :}" SB-APPEND LF+
   s"    code 0<> if code throw then ;" SB-APPEND LF+
   s" catch-rows-b.f" FIXTURE!  CERTIFIED
   SB-RESET
   s" : HELD ( R [ R -- S ] -- S ) {: x :}" SB-APPEND LF+
   s"    [: x execute ;] catch drop ;" SB-APPEND LF+
   s" catch-rows-c.f" FIXTURE!
   CHECK
   0 s" drop" 2 26 62 66 AT
   0 s" code" s" E-STALE-READ" FIELD=
   0 s" message" s" stale row: HELD returns cells `catch` left stale: a throw path of the caught body may have overwritten them" FIELD=
   0 s" expected" s" S" NOTE=
   0 s" found" s" stale<S>" NOTE= ;

\ A nested require's throw the program caught prints nothing, even when the
\ same code later goes uncaught.
: TEST-CAUGHT-STAYS ( -- )
   s" a caught nested throw stays caught" T-LABEL
   s" -1234 throw" s" caught-dep.f" LINE-FIXTURE
   DEP!
   SB-RESET
   S\" : R ( -- ) [: s\" " SB-APPEND  DEP-PATH$ SB-APPEND
   S\" \" required ;] catch drop ; R" SB-APPEND LF+
   s" : fail ( -- ) -1234 throw ;" SB-APPEND LF+
   s" fail" SB-APPEND LF+
   s" caught-outer.f" FIXTURE!
   s" E-THROW" s" :3:1" EXIT-STATUS:UNCAUGHT LOADED-AT
   GT-ERR$ s" error[" STR:COUNT-SUB 1 T=
   GT-ERR$ s" caught-dep.f" STR:CONTAINS? TFALSE ;

: AMBIG-FIXTURE ( bool str -- )
   {: global:bool body:str :}
   SB-RESET
   s" package PA" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : AMB ( -- ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" package PB" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : AMB ( -- ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   global IF s" : AMB ( -- ) ;" ELSE s" : AMC ( -- ) ;" THEN SB-APPEND LF+
   s" using PA" SB-APPEND LF+
   s" using PB" SB-APPEND LF+
   s" : USE-IT ( -- )" SB-APPEND LF+
   body SB-APPEND LF+
   s" ;using" SB-APPEND LF+
   s" ;using" SB-APPEND LF+ ;

\ A called name a used public shadows a global for, or two used publics export
\ beside one, is rejected by the load's check at `;`: after every word the load
\ cannot compile, wherever it stands, and before any other check. Ticked, or
\ exported by two used publics and no global, the load's tick or lookup
\ rejects it while compiling, in source order.
: TEST-USING-ORDER ( -- )
   s" a called shadowed name before an undefined word" T-LABEL
   s" : SHADE ( -- ) ;" s"    SHADE NOPE ;" SHADOW-FIXTURE
   s" shade-undefined.f" FIXTURE!
   s" E-UNDEFINED" s" NOPE" 8 10 93 97 REJECTED-AT
   s" an undefined word before a called shadowed name" T-LABEL
   s" : SHADE ( -- ) ;" s"    NOPE SHADE ;" SHADOW-FIXTURE
   s" undefined-shade.f" FIXTURE!
   s" E-UNDEFINED" s" NOPE" 8 4 87 91 REJECTED-AT
   s" an undefined word before a ticked shadowed name" T-LABEL
   s" : SHADE ( -- ) ;" s"    NOPE ['] SHADE drop ;" SHADOW-FIXTURE
   s" undefined-tick-shade.f" FIXTURE!
   s" E-UNDEFINED" s" NOPE" 8 4 87 91 REJECTED-AT
   s" a trust-boundary word before a called shadowed name" T-LABEL
   s" : SHADE ( -- ) ;" s"    evaluate SHADE ;" SHADOW-FIXTURE
   s" unsafe-shade.f" FIXTURE!
   s" E-USING-SHADOW-GLOBAL" s" SHADE" 8 13 96 101 REJECTED-AT
   s" a section word two used publics export" T-LABEL
   s" package DPA1 public : TARGET ( -- ) ; ;package package DPA2 public : TARGET ( -- ) ; ;package using DPA1 using DPA2 target ;using ;using"
   s" section-ambiguous.f" LINE-FIXTURE
   s" E-USING-AMBIGUOUS" s" target" 1 117 116 122 REJECTED-AT
   s" a section word a global and a used public export" T-LABEL
   s" : TARGET ( -- ) ; package DPG1 public : TARGET ( -- ) ; ;package using DPG1 target ;using"
   s" section-shadow.f" LINE-FIXTURE
   s" E-USING-SHADOW-GLOBAL" s" target" 1 77 76 82 REJECTED-AT
   s" a called name two used publics and a global export before an undefined word" T-LABEL
   true s"    AMB NOPE ;" AMBIG-FIXTURE
   s" ambig-global-undefined.f" FIXTURE!
   s" E-UNDEFINED" s" NOPE" 13 8 140 144 REJECTED-AT
   s" an undefined word before a name only two used publics export" T-LABEL
   false s"    NOPE AMB ;" AMBIG-FIXTURE
   s" undefined-ambig.f" FIXTURE!
   s" E-UNDEFINED" s" NOPE" 13 4 136 140 REJECTED-AT ;

\ Package SP, holding A and sealed, in 53 bytes over five lines.
: SEALED-SP+ ( -- )
   s" package SP" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : A ( -- ) ;" SB-APPEND LF+
   s" seal-package" SB-APPEND LF+
   s" ;package" SB-APPEND LF+ ;

: TEST-SEALED-DEFINE ( -- )
   s" a definition into an engine-sealed package names its whole name" T-LABEL
   s" : ENGINE-INTERNAL:FOO ( -- ) ;" s" sealed-engine.f" LINE-FIXTURE
   s" E-SEALED-PACKAGE" s" ENGINE-INTERNAL:FOO" 1 3 2 21 REJECTED-AT
   s" a definition into a package the source sealed names its whole name" T-LABEL
   SB-RESET
   SEALED-SP+
   s" : SP:B ( -- ) ;" SB-APPEND LF+
   s" sealed-source.f" FIXTURE!
   s" E-SEALED-PACKAGE" s" SP:B" 6 3 55 59 REJECTED-AT ;

\ A name a sealed package already holds is rejected as sealed: the seal is asked
\ before the duplicate.
: TEST-SEALED-DUPLICATE ( -- )
   s" a duplicate definition into a sealed package names the seal" T-LABEL
   SB-RESET
   SEALED-SP+
   s" : SP:A ( -- ) ;" SB-APPEND LF+
   s" sealed-dup-define.f" FIXTURE!
   s" E-SEALED-PACKAGE" s" SP:A" 6 3 55 59 REJECTED-AT
   s" a duplicate variable into a sealed package names the seal" T-LABEL
   SB-RESET
   s" package SP" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" variable X" SB-APPEND LF+
   s" seal-package" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" variable SP:X" SB-APPEND LF+
   s" sealed-dup-variable.f" FIXTURE!
   s" E-SEALED-PACKAGE" s" SP:X" 6 10 60 64 REJECTED-AT
   s" a duplicate export into a sealed package names the seal" T-LABEL
   SB-RESET
   s" package SP2" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : A ( -- ) ;" SB-APPEND LF+
   s" : MK ( n -- ) create , does> ( -- n ) @ ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" package SP" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : A ( -- ) ;" SB-APPEND LF+
   s" seal-package" SB-APPEND LF+
   s" EXPORT SP2:A" SB-APPEND LF+
   S\" s\" ACCEPTED\" type cr" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" sealed-dup-export.f" FIXTURE!
   s" E-SEALED-PACKAGE" s" SP2:A" 10 8 134 139 REJECTED-AT ;

\ The source scan records Q-ONE's parses: declaration inside a checker scope
\ that rolls back; Q-TWO takes the symbol id it retired, and the restore dropped
\ the declaration, so Q-TWO is rejected as never declared.
: TEST-STALE-PARSES ( -- )
   s" a parses: declaration made in a scope that rolls back" T-LABEL
   SB-RESET
   s" require src/habu/verify-source.f" SB-APPEND LF+
   s" : Q-SCAN ( -- )" SB-APPEND LF+
   s\"    s\\\" : Q-ONE ( -- ) parse-name drop ; immediate parses: Q-ONE 1\""
   SB-APPEND LF+
   s" [: ;] VERIFY:SOURCE-BUF-THEN-IN-SCOPE ;" SB-APPEND LF+
   s" ' Q-SCAN CHECK:SCOPED" SB-APPEND LF+
   s" : Q-TWO ( -- ) parse-name drop ; immediate" SB-APPEND LF+
   s" : USE-TWO ( -- n ) Q-TWO 73 ;" SB-APPEND LF+
   s" stale-parses.f" FIXTURE!
   s" E-UNMODELED-IMMEDIATE" s" :7:20" 70 LOADED-AT ;

\ The parses: table grows: a load accepts 40 declared parsing immediates and
\ runs each one at compile time.
: PI-NAME+ ( n -- ) {: k:n :}
   s" PI" SB-APPEND  k 10 / 48 + SB-APPEND-C  k 10 mod 48 + SB-APPEND-C ;

: TEST-GROWN-PARSES ( -- )
   s" forty parsing immediates" T-LABEL
   SB-RESET
   s" variable HITS" SB-APPEND LF+
   s" : HIT ( -- ) parse-name drop 1 HITS +! ;" SB-APPEND LF+
   40 0 ?do
      s" : " SB-APPEND  i PI-NAME+  s"  ( -- ) HIT ; immediate parses: " SB-APPEND
      i PI-NAME+  s"  1" SB-APPEND LF+
   loop
   s" : USE ( -- n )" SB-APPEND
   40 0 ?do s"  " SB-APPEND  i PI-NAME+  s"  x" SB-APPEND loop
   s"  73 ;" SB-APPEND LF+
   s" HITS @ . USE . cr" SB-APPEND LF+
   s" grown-parses.f" FIXTURE!
   s" " 0 LOADED
   GT-OUT$ s\" 40\n73\n" STR:CONTAINS? TTRUE ;

\ The load runs a declared parsing immediate on its payload, so the check leaves the payload out of
\ the body, whatever it spells, and the body takes none of its facts: a top-level call is certified.
: TEST-PARSES-PAYLOAD ( -- )
   s" parses: payloads that spell a word, a number, ; and (" T-LABEL
   SB-RESET
   s" : HIT ( -- ) parse-name drop ;" SB-APPEND LF+
   s" : PI00 ( -- ) HIT ; immediate parses: PI00 1" SB-APPEND LF+
   s" : USE1 ( -- n ) PI00 zz 73 ;" SB-APPEND LF+
   s" : USE2 ( -- ) PI00 73 ;" SB-APPEND LF+
   s" : USE3 ( -- n ) PI00 ; 73 ;" SB-APPEND LF+
   s" : USE4 ( -- n ) PI00 ( 73 ;" SB-APPEND LF+
   s" USE1 . cr" SB-APPEND LF+
   s" parses-payload.f" FIXTURE!
   s" " 0 LOADED ;

\ The load prints each `?` local's type on its output: a layout local's is the
\ layout type, not the tag term its group's top cell carries, and a local shown
\ after an effect that names 28 rows names its own rows from A.
: TEST-SHOW-LAYOUT-LOCAL ( -- )
   s" a ? local over an option<n>, an n, and after a 28-row effect" T-LABEL
   SB-RESET
   s" require src/lib/adt/option.f" SB-APPEND LF+
   s" : Q ( option<n> -- ) {: c:? :} ;" SB-APPEND LF+
   s" : Q1 ( n -- ) {: c:? :} ;" SB-APPEND LF+
   s" defer T-QQ ( -- [ A -- B n ] )" SB-APPEND LF+
   s" : T-RQ [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] ;" SB-APPEND LF+
   s" : LQ ( -- ) T-QQ {: q:? :} ;" SB-APPEND LF+
   s" show-layout-local.f" FIXTURE!
   s" " 0 LOADED
   GT-OUT$ s\" inferred c: option<n>\n" STR:CONTAINS? TTRUE
   GT-OUT$ s\" inferred c: n\n" STR:CONTAINS? TTRUE
   GT-OUT$ s\" inferred q: [ A -- B n ]\n" STR:CONTAINS? TTRUE ;

\ The check rejects line BODY, after box<a> and the lines in
\ PRE, with the whole message MSG and help SUG.
: OPEN-WIDTH ( str str str str -- )
   {: pre:str body:str msg:str sug:str :}
   SB-RESET
   s" SUMTYPE box<a> VARIANT make a ;VARIANT ;SUMTYPE" SB-APPEND LF+
   pre SB-APPEND LF+
   body SB-APPEND LF+
   s" open-width.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" code" s" E-MISMATCH" FIELD=
   0 s" message" msg FIELD=
   0 s" help" sug FIELD= ;

: OPEN-LOCAL ( str str -- )
   s" a local cannot hold a value whose width is open; `a` leaves the width of `box<a>` open"
   s" give `a` a concrete type in the effect, or take the value apart before binding it"
   OPEN-WIDTH ;

\ A token after the rejected one binds the variable that leaves the width open.
: TEST-OPEN-WIDTH ( -- )
   s" a local of open width, then its variable bound to a quotation" T-LABEL
   s" : Q ( [ -- ] -- ) drop ;"
   s" : L [: ;] drop dup BOX:MAKE {: w :} Q ;" OPEN-LOCAL
   s" a local of open width, then its variable bound to n" T-LABEL
   s" " s" : L {: v :} v BOX:MAKE {: w :} v 1 + drop ;" OPEN-LOCAL
   s" a local of open width, then its variable bound to another" T-LABEL
   s" " s" : L dup BOX:MAKE {: w :} drop ;" OPEN-LOCAL
   s" a declared open width at @, then its variable bound to a quotation" T-LABEL
   s" defer D ( -- )"
   s" : L ( ^box<a> a -- ) [: ;] drop {: p v :} p @ drop v is D ;"
   s" a value whose width is open cannot go through memory; variant `make` holds `a`"
   s" give `a` a concrete type" OPEN-WIDTH
   s" an inferred open width at @, then its variable bound to a quotation" T-LABEL
   s" : K ( ^box<a> a -- ^box<a> a ) ; defer D ( -- )"
   s" : L K swap @ drop is D ;"
   s" a value whose width is open cannot go through memory; variant `make` holds `a`"
   s" give `a` a concrete type" OPEN-WIDTH
   s" an inferred open width at @ after a word's swap of other letters" T-LABEL
   s" : K ( ^box<a> a -- ^box<a> a ) ; : SW ( c d -- d c ) swap ;"
   s" : L K SW @ drop drop ;"
   s" a value whose width is open cannot go through memory; variant `make` holds `a`"
   s" give `a` a concrete type" OPEN-WIDTH
   s" an inferred open width at @ of a variable declared b" T-LABEL
   s" : K ( b ^box<b> -- b ^box<b> ) ;"
   s" : L K @ drop drop ;"
   s" a value whose width is open cannot go through memory; variant `make` holds `b`"
   s" give `b` a concrete type" OPEN-WIDTH ;

\ The variable a word's swap of other letters moves is named by K's letter in
\ the message and the expected row; the note names `+`'s own.
: TEST-STEP-LETTER ( -- )
   s" an offset step after a word's swap of other letters" T-LABEL
   SB-RESET
   s" SUMTYPE box<a> VARIANT make a ;VARIANT ;SUMTYPE" SB-APPEND LF+
   s" : K ( ^box<a> a -- ^box<a> a ) ; : SW ( e f -- f e ) swap ;" SB-APPEND LF+
   s" : L K SW 1 + drop drop ;" SB-APPEND LF+
   s" step-letter.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" message" s" `a` is stepped by an offset; `box<bool>` is not a plain cell type" FIELD=
   0 s" expected" s" ^a n" NOTE=
   0 s" note" s" `+` takes n n or ^b n or n ^b" NOTE= ;

\ A two-cell value moved through a one-cell variable is rejected at the call
\ that takes it whole, naming the variable in the effect that made it one cell.
: MOVE-WIDE ( str str str n n n -- ) {: label:str body:str msg:str col:n bs:n be:n :}
   label T-LABEL
   SB-RESET
   s" : CS-OPT ( option<n> -- option<n> ) ;" SB-APPEND LF+
   s" : ID ( a -- a ) ;" SB-APPEND LF+
   s" : ID2 ( b -- b ) ;" SB-APPEND LF+
   body SB-APPEND LF+
   s" move-wide.f" FIXTURE!
   CHECK
   GJA-LINE# @ 1 T=
   0 s" message" msg FIELD=
   0 s" CS-OPT" 4 col bs be AT ;

: TEST-MOVE-WIDE ( -- )
   s" `a` in `ID`'s effect is one cell; `option<n>` is 2 cells" {: in-id:str :}
   s" `b` in `ID2`'s effect is one cell; `option<n>` is 2 cells" {: in-id2:str :}
   s" a wide value through ID" s" : L3 ID CS-OPT ;" in-id 9 83 89 MOVE-WIDE
   s" a wide value through ID, then swapped" s" : L2 ID 3 swap CS-OPT ;" in-id 16 90 96 MOVE-WIDE
   s" a wide value through ID, then a quotation's swap"
   s" : L1 ID 3 [: swap ;] execute CS-OPT ;" in-id 30 104 110 MOVE-WIDE
   s" a wide value through ID and ID2" s" : L4 ID ID2 CS-OPT ;" in-id2 13 87 93 MOVE-WIDE
   s" a wide value through ID and ID2, then swapped"
   s" : L5 ID ID2 3 swap CS-OPT ;" in-id2 20 94 100 MOVE-WIDE
   s" a wide value through ID and ID2, then a quotation's swap"
   s" : L6 ID ID2 3 [: swap ;] execute CS-OPT ;" in-id2 34 108 114 MOVE-WIDE
   s" a wide value through ID2, a quotation's swap, then ID"
   s" : L7 ID2 3 [: swap ;] execute ID CS-OPT ;" in-id 34 108 114 MOVE-WIDE ;

\ The top-level dp-held, after DP-HOLD's public dp-held, is rejected, and its
\ help names DP-HOLD.
: TEST-UNDEF-HOLDER ( -- )
   s" a top-level word a package holds is told its qualified form" T-LABEL
   SB-RESET
   s" package DP-HOLD" SB-APPEND LF+
   s" public" SB-APPEND LF+
   s" : dp-held ( -- ) ;" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" dp-held" SB-APPEND LF+
   s" undef-holder.f" FIXTURE!
   s" E-UNDEFINED" s" dp-held" 5 1 51 58 REJECTED-AT
   SB-RESET
   s" `dp-held` is public in `DP-HOLD`: " SB-APPEND
   s" write `DP-HOLD:dp-held`, or call it inside " SB-APPEND
   s" `using DP-HOLD` … `;using`" SB-APPEND
   0 s" help" SB$ FIELD= ;

\ A file's `;package` of the package its includer opened is rejected in that
\ file, at its own line.
: TEST-CLOSE-OUTER ( -- )
   s" an included file's ;package of its includer's package" T-LABEL
   s" ;package" s" close-outer-inc.f" LINE-FIXTURE
   DEP!
   SB-RESET
   s" package DP-OUTER" SB-APPEND LF+
   s" include close-outer-inc.f" SB-APPEND LF+
   s" ;package" SB-APPEND LF+
   s" close-outer.f" FIXTURE!
   CHECK
   s" E-PKG-CONTEXT" REJECTED-AS
   0 s" ;package" 1 1 0 8 DEP-AT ;

\ One check of many lines, each a definition, definer or declaration a record
\ rejects and then a rejected `:` definition. Its records are each line's two in
\ turn, then their count. Each table below is run twice: once to write the
\ lines, once to compare their records.
variable RO-LINES        \ the lines written, or compared so far
variable RO-BYTES        \ the offset of the next line to compare

: RO-B$ ( -- str ) s"  : B ( -- ) nosuch ;" ;

: RO-WRITE ( str str str str -- ) {: kw:str def:str code:str tok:str :}
   kw SB-APPEND  def SB-APPEND  RO-B$ SB-APPEND LF+
   1 RO-LINES +! ;

\ TOK's first place in DEF is where the record of CODE stands.
: RO-COMPARE ( str str str str -- ) {: kw:str def:str code:str tok:str :}
   def T-LABEL
   RO-LINES @ 2 * {: k:n :}
   RO-LINES @ 2 + {: line:n :}
   kw STR:LEN def tok OFFSET-OF + {: at:n :}
   RO-BYTES @ at + {: bs:n :}
   k s" code" code FIELD=
   k tok line at 1 + bs bs tok STR:LEN + AT
   kw STR:LEN def STR:LEN + RO-B$ s" nosuch" OFFSET-OF + {: bat:n :}
   RO-BYTES @ bat + {: bbs:n :}
   k 1 + s" code" s" E-UNDEFINED" FIELD=
   k 1 + s" nosuch" line bat 1 + bbs bbs 6 + AT
   kw STR:LEN def STR:LEN + RO-B$ STR:LEN + 1 + RO-BYTES +!
   1 RO-LINES +! ;

\ HEAD is the fixture's first line.
: READS-ON ( str str [ [ str str str str -- ] str -- ] -- )
   {: kw:str head:str rows :}
   SB-RESET  head SB-APPEND LF+
   0 RO-LINES !  [: RO-WRITE ;] kw rows execute
   s" reads-on.f" FIXTURE!
   CHECK-ARGV  FX-PATH$ PROC-ARGV+  EMPTY 0 >str 70 CHECKED
   0 RO-LINES !  head STR:LEN 1 + RO-BYTES !
   [: RO-COMPARE ;] kw rows execute
   s" the count of the rejections" T-LABEL
   RO-LINES @ 2 * {: n:n :}
   GJA-LINE# @ n 1 + T=
   n s" code" s" E-CHECK-REJECTED" FIELD=
   SB-RESET s" the check ends after " SB-APPEND n FMT:SB-U s"  rejections" SB-APPEND
   n s" message" SB$ FIELD= ;

\ The signature is a comment after a definer that takes none. `immediate` would
\ mark H, the newest record, which W could then not call.
: REJECTED-NAMES ( [ str str str str -- ] str -- ) {: row kw:str :}
   kw s"  T ( n -- n ) keep-call immediate : W ( -- n ) H ;"
   s" E-DUPLICATE-DEFINITION" s" T" row execute
   kw s"  if ( n -- n ) 2 ,"
   s" E-RESERVED-DEFINITION" s" if" row execute
   kw s"  ( n -- n )"
   s" E-MISSING-NAME" s" (" row execute ;

: SEALED-NAME ( [ str str str str -- ] str -- ) {: row kw:str :}
   kw s"  STR:NEW-WORD ( n -- n )"
   s" E-SEALED-PACKAGE" s" STR:NEW-WORD" row execute ;

: REJECTED-UNSIGNED ( [ str str str str -- ] str -- ) {: row kw:str :}
   row kw REJECTED-NAMES  row kw SEALED-NAME ;

\ A signature needs no blank after its `(`, which a comment does.
: REJECTED-LINEAR ( [ str str str str -- ] str -- ) {: row kw:str :}
   row kw REJECTED-NAMES
   kw s"  T (n -- n )"
   s" E-DUPLICATE-DEFINITION" s" T" row execute ;

: REJECTED-SIGNED ( [ str str str str -- ] str -- ) {: row kw:str :}
   row kw REJECTED-LINEAR  row kw SEALED-NAME ;

\ A call after a definition's `;` binds the rejected word, or the word the
\ rejected name already had; neither adds a record.
: REJECTED-DEFINITIONS ( [ str str str str -- ] str -- ) {: row kw:str :}
   kw s"  A ( -- n ) 99999999999999999999999 ; : C ( -- n ) A ;"
   s" E-LITERAL-RANGE" s" 99999999999999999999999" row execute
   kw s"  F ( -- n ) nope ; : W ( -- n ) F ;"
   s" E-UNDEFINED" s" nope" row execute
   kw s"  G ( -- ) ; : U ( n -- n ) G ;"
   s" E-DUPLICATE-DEFINITION" s" G" row execute
   kw s"  H ( -- ) ; : V ( n -- n ) H ;"
   s" E-DUPLICATE-DEFINITION" s" H" row execute
   kw s"  if ( -- ) ;"
   s" E-RESERVED-DEFINITION" s" if" row execute
   kw s"  P:Q:R ( -- ) NOPE ;"
   s" E-BAD-QUALIFIED-RECORD" s" P:Q:R" row execute
   kw s"  D ( -- ) create does> ( -- ) DOES> ( -- ) ; : X ( -- ) D ;"
   s" E-DOES-TWICE" s" DOES>" row execute
   kw s"  STR:NEW-WORD ( -- ) ;"
   s" E-SEALED-PACKAGE" s" STR:NEW-WORD" row execute
   kw s"  Z ( -- n ) 5 ; : N1 ( -- n ) nope ; immediate : N2 ( -- n ) Z ;"
   s" E-UNDEFINED" s" nope" row execute
   kw s"  Z2 ( -- n ) 5 ; variable N3 : N4 ( -- n ) nope ; keep-call"
   s" E-UNDEFINED" s" nope" row execute
   kw s"  M ( -- ) include x.f ; : Y ( -- ) M ;"
   s" E-UNMODELED-IMMEDIATE" s" include" row execute
   kw S\"  E ( -- ) s\\\" a\\y ; b\" ;"
   s" E-UNTERMINATED-STRING" S\" s\\\"" row execute
   kw S\"  S ( n -- n ) 99999999999999999999999 s\" a ; b\" ( ; ) [char] ; {: ; :} s\\\" a\\\" ; b\" ['] ; postpone ; [type] n PN s\" PN ; {: PN:n :} PN ;"
   s" E-LITERAL-RANGE" s" 99999999999999999999999" row execute ;

: REJECTED-RECORDS ( [ str str str str -- ] str -- ) {: row kw:str :}
   kw s" VALUE-RECORD vr x nofam END-VALUE-RECORD"
   s" E-BAD-DECLARATION" s" nofam" row execute
   kw s" VALUE-RECORD if x n END-VALUE-RECORD"
   s" E-RESERVED-DEFINITION" s" if" row execute ;

: TEST-READS-ON ( -- )
   s" package RO private : H ( n -- n ) ; : PN ( -- ) parse-name drop ; immediate parses: PN 1 public : G ( n -- n ) ;"
   {: head:str :}
   s" :" head [: REJECTED-DEFINITIONS ;] READS-ON
   s" TRUSTED:" head [: REJECTED-DEFINITIONS ;] READS-ON
   s" kernel:" head [: REJECTED-DEFINITIONS ;] READS-ON
   s" " s" \ value records" [: REJECTED-RECORDS ;] READS-ON
   s" variable T : H ( -- n ) 5 ;" {: names:str :}
   s" variable" names [: REJECTED-UNSIGNED ;] READS-ON
   s" create" names [: REJECTED-UNSIGNED ;] READS-ON
   s" 6 constant" names [: REJECTED-UNSIGNED ;] READS-ON
   s" defer" names [: REJECTED-SIGNED ;] READS-ON
   s" CAST:" names [: REJECTED-SIGNED ;] READS-ON
   s" linear:" names [: REJECTED-LINEAR ;] READS-ON ;

\ One line's check, whose record K, its last, is CODE at the column-COL token
\ TOK and ends the file.
: ENDS-AT ( str str str n n -- ) {: text:str code:str tok:str col:n k:n :}
   text T-LABEL
   text s" ends-at.f" LINE-FIXTURE
   CHECK
   GJA-LINE# @ k 1 + T=
   k s" code" code FIELD=
   col 1 - {: bs:n :}
   k tok 1 col bs bs tok STR:LEN + AT ;

\ A rejected constant takes its cell: the 7 is alone on the stack. A cell it
\ cannot take ends the file, as a definer at the input's end does.
: TEST-CONSTANT-CELL ( -- )
   s" 6 constant if 6 constant STR:NEW 6 constant ( ) 7 drop drop"
   s" E-INPUT-UNDERFLOW" s" drop" 56 3 ENDS-AT
   s" constant if : B ( -- ) nosuch ;"
   s" E-INPUT-UNDERFLOW" s" constant" 1 0 ENDS-AT
   s" : A ( -- ) nope ; variable"
   s" E-MISSING-NAME" s" variable" 19 1 ENDS-AT ;

\ ---- the words a skipped definer makes ----------------------------------------
variable MADE-RECORD     \ the records of the check compared so far

\ The offset of the fixture's line n, counted from 1.
: LINE-START ( n -- n ) {: n:n :}
   0 n 1 ?do
      begin dup FX$ STR:DATA + c@ 10 <> while 1 + repeat 1 +
   loop ;

\ The next record is CODE at TOK's first place in line n.
: MADE-AT ( str str n -- ) {: code:str tok:str line:n :}
   line LINE-START {: from:n :}
   FX$ STR:DATA from + FX-U @ from - >str tok OFFSET-OF {: at:n :}
   MADE-RECORD @ {: k:n :}
   k s" code" code FIELD=
   k tok line at 1 + from at + from at + tok STR:LEN + AT
   1 MADE-RECORD +! ;

\ Checks the program TEXT, whose records the quotation compares; the check ends
\ with status want.
: MADE-CHECK ( str str [ -- ] n -- ) {: label:str text:str rows want:n :}
   label T-LABEL
   SB-RESET text SB-APPEND s" made.f" FIXTURE!
   want CHECK-EXIT
   0 MADE-RECORD !  rows execute ;

\ The records compared are all of the check's, and it read to the end.
: MADE-END ( -- )
   MADE-RECORD @ {: n:n :}
   GJA-LINE# @ n 1 + T=
   SB-RESET s" the check ends after " SB-APPEND n FMT:SB-U
   n 1 = if s"  rejection" else s"  rejections" then SB-APPEND
   n s" message" SB$ FIELD= ;

: MADE-STOP ( str n -- ) {: tok:str line:n :}
   s" E-CHECK-STOPPED" tok line MADE-AT
   GJA-LINE# @ MADE-RECORD @ T= ;

: TEST-MADE-REJECTED ( -- )
   s" a definer whose clause is rejected"
   S\" : MK ( n -- ) create , does> ( -- n ) nope ;\n5 MK FIVE\n6 MK SIX\n: U ( -- n ) FIVE SIX + ;\n: A ( -- ) NOPE ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-UNDEFINED" s" NOPE" 5 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a definer rejected before does>"
   S\" : MK ( n -- ) nope create , does> ( -- n ) @ ;\n5 MK FIVE\n: U ( -- n ) FIVE ;\n: A ( -- ) NOPE ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-UNDEFINED" s" NOPE" 4 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a definer whose reading was cut short"
   S\" : MK ( n -- ) 99999999999999999999999 drop create , does> ( -- n ) @ ;\n5 MK FIVE\n: U ( -- n ) FIVE ;\n: W ( -- ) FIVE ;\n"
   [: s" E-LITERAL-RANGE" s" 99999999999999999999999" 1 MADE-AT
      s" E-MISMATCH" s" FIVE" 4 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a definer that calls a rejected word"
   S\" : F ( n -- n ) nope ;\n: MK ( n -- ) F create , does> ( -- n ) @ ;\n5 MK FIVE\n: W ( -- ) FIVE ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-MISMATCH" s" FIVE" 4 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a name the definer made before"
   S\" : MK ( n -- ) create , does> ( -- n ) nope ;\n5 MK FIVE\n6 MK FIVE\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-DUPLICATE-DEFINITION" s" FIVE" 3 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a definition of a name the definer made"
   S\" : MK ( n -- ) create , does> ( -- n ) nope ;\n5 MK FIVE\n: FIVE ( -- ) ;\n: U ( -- n ) FIVE ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-DUPLICATE-DEFINITION" s" FIVE" 3 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a definer whose misspelled word is its creator"
   S\" : MK ( n -- ) craete , does> ( -- n ) @ ;\n5 MK FIVE\n: U ( -- n ) FIVE ;\n: W ( -- ) FIVE ;\n"
   [: s" E-UNDEFINED" s" craete" 1 MADE-AT
      s" E-MISMATCH" s" FIVE" 4 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a misspelled creator in a loop, which a run counts"
   S\" : MKS ( n -- ) 0 ?do craete 0 , loop does> ( -- n ) @ ;\n2 MKS A B\n"
   [: s" E-UNDEFINED" s" craete" 1 MADE-AT  s" MKS" 2 MADE-STOP ;] 70 MADE-CHECK
   s" a misspelled creator whose clause states no effect"
   S\" : MK ( n -- ) craete , does> @ ;\n5 MK A\n"
   [: s" E-MISSING-SIGNATURE" s" does>" 1 MADE-AT  s" MK" 2 MADE-STOP ;] 70 MADE-CHECK
   s" quotations given to a word made from a rejected clause"
   S\" : MK ( n -- ) create , does> ( [ n -- n ] -- n ) @ swap execute nope ;\n5 MK FIVE\n: U ( n -- n ) {: k:n :} [: k + ;] FIVE ;\n: V ( -- n ) [: parse-name drop 1 + ;] FIVE ;\n: A ( -- ) NOPE ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-UNDEFINED" s" NOPE" 5 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a rejected definer that reads a second token"
   S\" : MK ( n -- ) nope create , parse-name drop does> ( -- n ) @ ;\n5 MK FIVE x\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" MK" 2 MADE-STOP ;] 70 MADE-CHECK
   s" a rejected word that reads its source"
   S\" : F ( -- ) nope [: parse-name drop ;] execute ;\nF foo\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" F" 2 MADE-STOP ;] 70 MADE-CHECK
   s" a rejected TRUSTED: word that reads its source"
   S\" TRUSTED: F ( -- ) nope parse-name drop ;\nF foo\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" F" 2 MADE-STOP ;] 70 MADE-CHECK
   s" a rejected word that reads its source, its reading cut short"
   S\" : F ( -- ) parse-name drop 99999999999999999999999 drop ;\nF foo\n"
   [: s" E-LITERAL-RANGE" s" 99999999999999999999999" 1 MADE-AT
      s" F" 2 MADE-STOP ;] 70 MADE-CHECK ;

: TEST-MADE-LOOSE ( -- )
   s" a definer used after a word that did not run"
   S\" require src/lib/fs.f\n: MK ( n -- ) create , does> ( -- n ) @ ;\ns\" x\" s\" y\" FS:WRITE-ALL\n6 MK SIX\n: U ( -- n ) SIX ;\n: W ( -- ) SIX ;\n"
   [: s" E-MISMATCH" s" SIX" 6 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" immediate after a word a definer makes"
   S\" require src/lib/fs.f\n: MK ( n -- ) create , does> ( -- ) drop ;\n: G ( -- n ) 5 ;\ns\" x\" s\" y\" FS:WRITE-ALL\n6 MK SIX immediate\n: U ( -- n ) G ;\n: A ( -- ) NOPE ;\n"
   [: s" E-UNDEFINED" s" NOPE" 7 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" postpone of a word a definer makes, and of one that calls it"
   S\" require src/lib/fs.f\n: MK ( n -- ) create , does> ( -- n ) @ ;\ns\" x\" s\" y\" FS:WRITE-ALL\n6 MK SIX\n: U ( -- ) SIX drop ;\n: K ( -- ) postpone SIX ; immediate\n: L ( -- ) postpone U ; immediate\n: A ( -- ) NOPE ;\n"
   [: s" E-UNDEFINED" s" NOPE" 8 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a word that calls a definer"
   S\" require src/lib/fs.f\n: MK ( n -- ) create , does> ( -- n ) @ ;\n: MK2 ( n -- ) 1 + MK ;\ns\" x\" s\" y\" FS:WRITE-ALL\n6 MK2 SIX\n"
   [: s" MK2" 5 MADE-STOP ;] 1 MADE-CHECK
   s" a definer that reads a second token"
   S\" require src/lib/fs.f\n: MK ( n -- ) create , parse-name drop does> ( -- n ) @ ;\ns\" x\" s\" y\" FS:WRITE-ALL\n6 MK SIX x\n"
   [: s" MK" 4 MADE-STOP ;] 1 MADE-CHECK
   \ 0 MK ZERO would leave ZERO pushing its address.
   s" a definer that may end before does>"
   S\" require src/lib/fs.f\n: MK ( n -- ) create dup , 0= if exit then does> ( -- n ) @ ;\ns\" x\" s\" y\" FS:WRITE-ALL\n0 MK ZERO\n"
   [: s" MK" 4 MADE-STOP ;] 1 MADE-CHECK ;

\ ---- the later uses of a rejected name ----------------------------------------
: TEST-REJECTED-USES ( -- )
   s" a rejected name's later uses"
   S\" CAST: X ( n -- nosuch )\n: A ( n -- ) X drop ;\n: Y ( -- nosuch ) 1 ;\n: C ( -- n ) Y ;\n: Z 1 2 nope ;\n: D ( -- n ) Z drop ;\n: W ( -- n ) nope ;\n: E ( -- n ) W ;\nparses: W 1\n: F ( -- ) also-nope ;\n"
   [: s" E-CAST-FAM" s" nosuch" 1 MADE-AT
      s" E-UNKNOWN-SIGNATURE-TYPE" s" nosuch" 3 MADE-AT
      s" E-UNDEFINED" s" nope" 5 MADE-AT  s" E-UNDEFINED" s" nope" 7 MADE-AT
      s" E-UNDEFINED" s" also-nope" 10 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a body's errors before its use of a word of unknown effect, and after"
   S\" : Z 1 2 nope ;\n: A ( -- ) nope2 Z ;\n: B ( -- ) Z nope3 drop ;\n: C ( -- n ) B ;\n: D ( -- ) B drop ;\n: E ( n -- ) [: Z ;] execute ['] Z drop drop ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" E-UNDEFINED" s" nope2" 2 MADE-AT
      s" E-MISMATCH" s" B" 4 MADE-AT  s" E-INPUT-UNDERFLOW" s" drop" 5 MADE-AT
      MADE-END ;] 70 MADE-CHECK
   s" a definer with a does> that uses one"
   S\" : Z nope ;\n: MK ( n -- ) Z create , does> ( -- n ) @ Z ;\n: U ( -- ) 5 MK ;\n: V ( -- ) MK ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-INPUT-UNDERFLOW" s" MK" 4 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a definer whose signature is missing or does not read"
   S\" CAST: X\n: A ( n -- n ) X ;\ndefer D\n: B ( -- ) [: ;] is D D ;\nTRUSTED: K 5 ;\n: C ( -- n ) K ;\nTRUSTED: S ( -- nosuch ) 5 ;\n: E ( -- n ) S ;\nlinear: Q\n: G ( n -- ) Q ;\n: F ( -- ) also-nope ;\n"
   [: s" E-MISSING-SIGNATURE" s" X" 1 MADE-AT
      s" E-MISSING-SIGNATURE" s" D" 3 MADE-AT
      s" E-MISSING-SIGNATURE" s" K" 5 MADE-AT
      s" E-BAD-STORED-SIGNATURE" s" nosuch" 7 MADE-AT
      s" E-MISSING-SIGNATURE" s" Q" 9 MADE-AT
      s" E-UNDEFINED" s" also-nope" 11 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" an export of a word of unknown effect"
   S\" package P\n: Z nope ;\npublic\nEXPORT Z\n;package\n: A ( -- n ) P:Z ;\n: F ( -- ) also-nope ;\n"
   [: s" E-UNDEFINED" s" nope" 2 MADE-AT
      s" E-UNDEFINED" s" also-nope" 7 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a word of unknown effect defined again"
   S\" : Z nope ;\n: Z ( -- n ) 5 ;\n: A ( -- ) Z ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT
      s" E-MISMATCH" s" Z" 3 MADE-AT  MADE-END ;] 70 MADE-CHECK ;

\ The message of the check's last record names TOK as a word of unknown effect.
: UNKNOWN-STOP ( str n -- ) {: tok:str line:n :}
   tok line MADE-STOP
   SB-RESET s" the check ends at `" SB-APPEND tok SB-APPEND
   s" `, which has a stack effect the check does not know" SB-APPEND
   MADE-RECORD @ 1 - s" message" SB$ FIELD= ;

: TEST-REJECTED-TOP ( -- )
   s" a top-level call of a word of unknown effect"
   S\" : Z 1 2 nope ;\nZ\n: F ( -- ) also-nope ;\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" Z" 2 UNKNOWN-STOP ;] 70 MADE-CHECK
   s" a top-level tick of one"
   S\" : Z 1 2 nope ;\n' Z drop\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" Z" 2 UNKNOWN-STOP ;] 70 MADE-CHECK ;

: TEST-REJECTED-NAMES ( -- )
   s" a name rejected as a name leaves nothing"
   S\" : 42 ( -- n ) nope ;\n: A ( -- n ) 42 ;\nvariable if\n: B ( bool -- ) if then ;\n: V ( -- n ) 1 ;\n: V nope ;\ndefer V\n: C ( -- ) V ;\n"
   [: s" E-NUMERIC-DEFINITION" s" 42" 1 MADE-AT
      s" E-RESERVED-DEFINITION" s" if" 3 MADE-AT
      s" E-DUPLICATE-DEFINITION" s" V" 6 MADE-AT
      s" E-MISSING-SIGNATURE" s" V" 7 MADE-AT
      s" E-MISMATCH" s" V" 8 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" parses:, parses-through: and names: of a rejected word"
   S\" : W ( -- n ) nope ;\n: Z nope ;\nparses: W 1\nparses-through: Z 0 ( ;Z )\nnames: W\nnames: Z\n: F ( -- ) also-nope ;\nparses: G 1\n"
   [: s" E-UNDEFINED" s" nope" 1 MADE-AT  s" E-UNDEFINED" s" nope" 2 MADE-AT
      s" E-UNDEFINED" s" also-nope" 7 MADE-AT
      s" E-PARSES-DECL" s" G" 8 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" names: of a name nothing defined"
   S\" names: G\n"
   [: s" E-NAMES-DECL" s" G" 1 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" parses: of a rejected word a global hides behind"
   S\" : W ( -- ) ;\npackage P\n: W ( -- n ) nope ;\nparses: W 1\n;package\n: F ( -- ) also-nope ;\n"
   [: s" E-UNDEFINED" s" nope" 3 MADE-AT
      s" E-UNDEFINED" s" also-nope" 6 MADE-AT  MADE-END ;] 70 MADE-CHECK ;

: TEST-NAME-MISSED ( -- )
   s" a comment in a definer's name place, the name on the next line"
   S\" variable \\ note\n  FOO\n5 constant \\ note\n\\ and more\nFIVE\nCAST: \\ note\nX ( n -- n )\n: F ( -- ) also-nope ;\n"
   [: s" E-MISSING-NAME" S\" \\" 1 MADE-AT  s" E-MISSING-NAME" S\" \\" 3 MADE-AT
      s" E-MISSING-NAME" S\" \\" 6 MADE-AT
      s" E-UNDEFINED" s" also-nope" 8 MADE-AT  MADE-END ;] 70 MADE-CHECK
   s" a comment in a definer's name place, then the program"
   S\" : G ( n -- ) drop ;\nvariable \\ a keyword\n: A ( -- ) nope ;\n6 variable \\ a word\nG\nvariable \\ a number\n6 G\n: W ( n -- ) nope ;\n6 variable \\ a rejected word\nW\n: F ( -- ) also-nope ;\n"
   [: s" E-MISSING-NAME" S\" \\" 2 MADE-AT  s" E-UNDEFINED" s" nope" 3 MADE-AT
      s" E-MISSING-NAME" S\" \\" 4 MADE-AT  s" E-MISSING-NAME" S\" \\" 6 MADE-AT
      s" E-UNDEFINED" s" nope" 8 MADE-AT  s" E-MISSING-NAME" S\" \\" 9 MADE-AT
      s" E-UNDEFINED" s" also-nope" 11 MADE-AT  MADE-END ;] 70 MADE-CHECK ;

: MAIN ( -- )
   T-RESET
   ROOT!
   TEST-LINES
   TEST-TAB
   TEST-CRLF
   TEST-SPACES
   TEST-COMMENTS
   TEST-STRING
   TEST-EMOJI-STRING
   TEST-UTF8
   TEST-PAREN-EMOJI
   TEST-SIGNATURE-LINE
   TEST-LATER
   TEST-TOP-LINE
   TEST-TOP-DEP
   TEST-TOP-PRIVATE
   TEST-TOP-PRIVATE-TICK
   TEST-UNDEF-HOLDER
   TEST-CLOSE-OUTER
   TEST-SHADOW
   TEST-TICK-SHADOW
   TEST-IS-SHADOW
   TEST-SHADOWED-TWIN
   TEST-SHADOWED-FUNCTION
   TEST-SHADOWED-CALLBACK
   TEST-SHADOWED-LOAD
   TEST-WIDE-ROT-UNDERFLOW
   TEST-SHADOWED-CASE
   TEST-GENERATED-CASE
   TEST-QUALIFIED-CASE
   TEST-ALL-ORDER
   TEST-REQUIRED-UNSEARCHABLE
   TEST-UNDEFINED-MISSING
   TEST-UNDEFINED-LISTED-MISSING
   TEST-NAMED-MISSING
   TEST-NAMED-LINK-UP
   TEST-NAMED-DANGLING-UP
   TEST-NAMED-FILE-DOT
   TEST-NAMED-TOO-LONG
   TEST-STDIN-CAST
   TEST-CALLBACK-DUPLICATE
   TEST-NAMED-DOTTED
   TEST-SCRIPT-REQUIRED-EMPTY
   TEST-LITERAL-PATH-PLACE
   TEST-LITERAL-SPENT
   TEST-NAMED-DIR
   TEST-REQUIRED-DIR
   TEST-NAMED-FIFO
   TEST-NAMED-PROCFS
   TEST-NAMED-SYSFS
   TEST-LISTED-PROCFS
   TEST-REQUIRED-FIFO
   TEST-ALL-DEAD-ARM
   TEST-NOT-RECORDED
   TEST-STORED-SPAN
   TEST-SOURCE-IMMEDIATE
   TEST-UNDEFINE-ABSENT
   TEST-LOCAL-ESCAPE-ROWS
   TEST-TICK-TRUSTED
   TEST-PARSES-REJECT
   TEST-PARSES-BODY-BOUND
   TEST-PARSES-BODY-COUNT
   TEST-GENERATES
   TEST-GENERATES-READS-NONE
   TEST-GENERATES-SHADOW
   TEST-GENERATES-BINDER
   TEST-COMPOSE-ALL
   TEST-DECLARATION
   TEST-GENERATED-NAME
   TEST-NEWTYPE
   TEST-ENUM
   TEST-ENUM-CLOSE
   TEST-STRUCTURE
   TEST-NOMINAL
   TEST-VALUE-RECORD-DEEP
   TEST-STDIN-DECLARATION
   TEST-REGISTERED-NOTES
   TEST-VALUE-RECORD-NO-TYPE
   TEST-VALUE-RECORD-BAD-TYPE
   TEST-DECL-OPEN
   TEST-SUM-PAYLOAD
   TEST-DECL-COMMENT
   TEST-NAME-COMMENT
   TEST-ARENA
   TEST-STORAGE-MALFORMED
   TEST-STORAGE-COUNT
   TEST-BAD-SIGNATURE
   TEST-QUOT-DECL
   TEST-LOCAL-GROUP
   TEST-STORED-SIGNATURE
   TEST-REPLACED-SIGNATURE
   TEST-DEFINITION-BINDER
   TEST-MALFORMED-RECORD
   TEST-MALFORMED-LOAD
   TEST-BAD-ESCAPE
   TEST-PRIM-ENTRY
   TEST-ESCAPED-PATH
   TEST-REJECTION-ORDER
   TEST-REPAIR-FOLLOWS
   TEST-OWN-NAMES
   TEST-RETURN-MEET
   TEST-END-PINNED
   TEST-END-HELP-ROWS
   TEST-FOUND-SHARED-ROW
   TEST-RUN-ROW-SHOWN
   TEST-OPEN-LAYOUT-XPORT
   TEST-WIDE-FOUND
   TEST-LIVE-BRANCHES
   TEST-TICK-TARGET
   TEST-MADE
   TEST-RUN-CAPTURED
   TEST-IMM-COMPILES
   TEST-RUN-UNSOURCED
   TEST-IMM-POSTPONED
   TEST-IMM-TICKED
   TEST-IMM-THROUGH
   TEST-IMM-ITEM
   TEST-IMM-CLAUSE
   TEST-COMPILE-KEPT
   TEST-IMM-OPAQUE
   TEST-IMM-ROOTS
   TEST-IMM-DEFERRED-CALL
   TEST-IMM-LINE-END
   TEST-HEAD-CLOSER
   TEST-VARIANT-COLLIDE
   TEST-DERIVE-PAYLOAD
   TEST-DERIVE-FIELD
   TEST-DERIVE-ENUM-FIELD
   TEST-DEFINER-READS
   TEST-QUOT-HANDED
   TEST-TYPE-MADE
   TEST-QUOT-JUDGED
   TEST-QUOT-RECORD
   TEST-QUOT-FACT
   TEST-PAYLOAD-QUOT
   TEST-MOVE-HELD-PAIR
   TEST-FIELD-PARAM-QUOT
   TEST-RETURNED-QUOT
   TEST-RECURSE-KEPT
   TEST-RUN-APART
   TEST-RECURSE-RECORD
   TEST-RECORD-DROPPED
   TEST-JOINED-QUOT
   TEST-RENDER-OPEN
   TEST-HAND-DEEP
   TEST-HAND-PASSED
   TEST-HAND-BACK
   TEST-HAND-LOOP
   TEST-STEP-OPEN
   TEST-RENDER-PATH
   TEST-VAR-QUOT
   TEST-CATCH-MADE
   TEST-STALE-JOIN
   TEST-STALE-JOIN-INFER
   TEST-MAYDIE
   TEST-ZERO-PASSED
   TEST-CONTROL-ORPHAN
   TEST-CONTROL-REASON
   TEST-SECOND-ELSE
   TEST-CONTROL-OPEN
   TEST-EMPTY-CLAUSE
   TEST-TRUSTED-CLAUSE
   TEST-CLAUSE-BINDER
   TEST-UNCLOSED
   TEST-TAKEN-FUNCTION
   TEST-TAKEN-FUNCTION-NESTED
   TEST-TAKEN-CALLBACK-NESTED
   TEST-WALLED-FUNCTION
   TEST-TAKEN-ENGINE-FUNCTION
   TEST-QUALIFIED-FUNCTION
   TEST-UNCAUGHT
   TEST-THROWN-BY
   TEST-CALLED-BY
   TEST-FINALLY-CARRIED
   TEST-RETHROW-STACK
   TEST-RETHROW-LOCAL
   TEST-RETHROW-HOP
   TEST-RETHROW-JOINED
   TEST-RETHROW-KEPT-SINCE
   TEST-RETHROW-RSTACK
   TEST-RETHROW-TWO
   TEST-RETHROW-QUOT
   TEST-CAUGHT-STAYS
   TEST-CATCH-ROWS
   TEST-USING-ORDER
   TEST-TOP-MISMATCH
   TEST-SEALED-DEFINE
   TEST-SEALED-DUPLICATE
   TEST-STALE-PARSES
   TEST-GROWN-PARSES
   TEST-PARSES-PAYLOAD
   TEST-SHOW-LAYOUT-LOCAL
   TEST-OPEN-WIDTH
   TEST-STEP-LETTER
   TEST-MOVE-WIDE
   TEST-LITERAL-FIT
   TEST-NARROW-POINTEE
   TEST-NARROW-TOP
   TEST-READS-ON
   TEST-CONSTANT-CELL
   TEST-MADE-REJECTED
   TEST-MADE-LOOSE
   TEST-REJECTED-USES
   TEST-REJECTED-TOP
   TEST-REJECTED-NAMES
   TEST-NAME-MISSED
   FS:CLEANUP-RUN
   T-REPORT
   s" diag-position-test: ok" type cr ;

MAIN

;package
