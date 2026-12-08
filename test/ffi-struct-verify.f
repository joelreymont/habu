\ ffi-struct-verify.f - LSP-CHECK:VERIFY-BYTES, the check of tools/check.f
\ --verify-only, reads FUNCTION: declarations. Loaded by
\ src/lib/ffi-test.f inside package FFI-TEST. Each
\ declaration is its own source, checked in a verifier child that stops at its
\ first rejection. Sources select PROCESS-SYMBOLS (LIBRARY leaves the rest of
\ its file to the run and would hide the clauses) and name no defined symbol,
\ so a clean certify shows the check resolves none.

require src/lib/engine-candidate.f
require src/lib/fs-mutate.f
require src/lib/fs.f
require src/lib/process.f
require src/lib/time.f
require src/lib/codegen.f
require src/lib/ffi-test.f
require src/lib/test/assert.f
require test/e2e-tree.f
require tools/check-verify-core.f

: FFI-SV-REQUIRE$ ( -- str ) S\" require src/lib/ffi-abi.f\n" ;
: FFI-SV-HEAD$ ( -- str )
   S\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\n24 constant FFI-SV-W\n" ;

: FFI-SV-SETUP ( -- )
   s" ffi-struct-verify" E2E-TREE:TREE
   E2E-TREE:ROOT$ FS:CLEANUP-TREE+ ;


\ The source under check, copied out of SB, which the verifier also uses.
DYNAMIC-BUFFER FFI-SV-SRC u8
variable FFI-SV-SRC-U

: FFI-SV-SRC$ ( -- str )
   0 FFI-SV-SRC FFI-SV-SRC-U @ >str ;

\ Write the source where the load children read it.
: FFI-SV-WRITE ( -- )
   s" test/ffi-sv.f" E2E-TREE:AT-A FFI-SV-SRC$ FS:WRITE-ALL ;

\ 0 verified, 1 rejected, 2 any other verdict.
: FFI-SV-KIND ( LSP-CHECK:verdict -- n )
   MATCH LSP-CHECK:verdict
      verified OF 0 ENDOF
      rejected OF 1 ENDOF
      engine-provided OF 2 ENDOF
      held OF 2 ENDOF
      incomplete OF {: status :} 2 ENDOF
      deferred OF 2 ENDOF
   ;MATCH ;

\ Check the source SB holds as the tree's test/ffi-sv.f, the records packets
\ when JSON is true and prose otherwise.
: FFI-SV-CHECK-AS ( bool -- n )
   {: json:bool :}
   SB$ {: src:str :}
   src STR:LEN 1 max FFI-SV-SRC-RESERVE
   src STR:DATA 0 FFI-SV-SRC src STR:LEN BYTE-COPY
   src STR:LEN FFI-SV-SRC-U !
   FFI-SV-SRC$ s" test/ffi-sv.f" E2E-TREE:AT-A [: drop ;] TIME:FOREVER
   json LSP-CHECK:VERIFY-BYTES FFI-SV-KIND ;

: FFI-SV-CHECK ( -- n )
   true FFI-SV-CHECK-AS ;

\ Check `FUNCTION: FFI-SV no_symbol <decl> ;FUNCTION`.
: FFI-SV-RUN ( str -- n )
   {: decl:str :}
   SB-RESET
   FFI-SV-HEAD$ SB-APPEND
   s" FUNCTION: FFI-SV no_symbol " SB-APPEND
   decl SB-APPEND
   S\"  ;FUNCTION\n" SB-APPEND
   FFI-SV-CHECK ;

\ Check FFI-SV-HEAD$ and then the source, a newline after it.
: FFI-SV-SOURCE ( str -- n )
   {: src:str :}
   SB-RESET
   FFI-SV-HEAD$ SB-APPEND
   src SB-APPEND
   S\" \n" SB-APPEND
   FFI-SV-CHECK ;


: FFI-SV-SHOW ( -- )
   LSP-CHECK:VERIFY-OUT$ type LSP-CHECK:VERIFY-LOG$ type ;

: FFI-SV-SAYS ( str -- )
   {: s:str :}
   LSP-CHECK:VERIFY-OUT$ s STR:CONTAINS? 0= IF FFI-SV-SHOW THEN
   LSP-CHECK:VERIFY-OUT$ s STR:CONTAINS? TTRUE ;


\ The source certifies: verified, and no packet, deferred or rejected.
: FFI-SV-CLEAN ( n -- )
   {: kind:n :}
   kind 0<> LSP-CHECK:VERIFY-OUT$ S\" \"code\":" STR:CONTAINS? or IF FFI-SV-SHOW THEN
   kind 0 T=
   LSP-CHECK:VERIFY-OUT$ S\" \"code\":" STR:CONTAINS? TFALSE ;

: FFI-SV-PASS ( str -- )
   {: decl:str :}
   decl T-LABEL
   decl FFI-SV-RUN
   FFI-SV-CLEAN ;


\ The source is rejected, with CODE in a packet.
: FFI-SV-REJECTS ( n str -- )
   {: kind:n code:str :}
   kind 1 <> IF FFI-SV-SHOW THEN
   kind 1 T=
   LSP-CHECK:VERIFY-OUT$ code STR:CONTAINS? TTRUE ;

\ The source is deferred, with the warning STR in the output.
: FFI-SV-WARNS ( n str -- )
   {: kind:n w:str :}
   kind 2 <> IF FFI-SV-SHOW THEN
   kind 2 T=
   w FFI-SV-SAYS ;

: FFI-SV-REJECTED ( str str -- )
   {: decl:str code:str :}
   decl FFI-SV-RUN
   code FFI-SV-REJECTS ;

: FFI-SV-REJECT ( str str -- )
   {: decl:str code:str :}
   decl T-LABEL
   decl code FFI-SV-REJECTED ;


\ A rejection's record names the load's code.
: FFI-SV-SYNTAX ( str str -- )
   {: decl:str msg:str :}
   decl S\" \"code\":\"E-FFI-SYNTAX\"" FFI-SV-REJECT
   FFI-T-SRC CODEGEN:RESET
   S\" \"message\":\"" FFI-T-SRC+
   msg FFI-T-SRC+
   S\" \"" FFI-T-SRC+
   FFI-T-SRC CODEGEN:CONTENTS FFI-SV-SAYS ;
: FFI-SV-ARITY ( str -- )
   S\" \"code\":\"E-FFI-ARITY\"" FFI-SV-REJECT ;

\ A struct plan the check rejects with E-FFI-ARITY prints the load's record,
\ its header and its help, placed at ;FUNCTION with the definer's label.
: FFI-SV-RECORD ( str str -- )
   {: head:str help:str :}
   LSP-CHECK:VERIFY-OUT$ head STR:CONTAINS? TTRUE
   LSP-CHECK:VERIFY-OUT$ S\" \"token\":\";FUNCTION\",\"source_line\":" STR:CONTAINS? TTRUE
   LSP-CHECK:VERIFY-OUT$ S\" \"label\":\"the definer was reading here\"" STR:CONTAINS? TTRUE
   LSP-CHECK:VERIFY-OUT$ help STR:CONTAINS? TTRUE ;

: FFI-SV-STAGED ( -- )
   S\" \"code\":\"E-FFI-ARITY\",\"message\":\"a struct call stages at most 127 cells of stack inputs and record copies\""
   S\" \"help\":\"pass the large records by address through a C function\""
   FFI-SV-RECORD ;


\ Sixteen record inputs whose payloads sum, modulo 2^64, to almost nothing.
: FFI-SV-WRAP$ ( -- str )
   FFI-T-SRC CODEGEN:RESET
   s" ( " FFI-T-SRC+
   16 0 ?do s" ^u8 " FFI-T-SRC+ loop
   s" -- )" FFI-T-SRC+
   15 0 ?do
      s"  " FFI-T-SRC+ i FFI-T-SRC CODEGEN:APPEND-DECIMAL
      s"  $7FFFFFFFFFFFFFFF STRUCT-ARG" FFI-T-SRC+
   loop
   s"  15 $7FFFFFFFFFFFFF7F STRUCT-ARG" FFI-T-SRC+
   FFI-T-SRC CODEGEN:CONTENTS ;

\ The effect of count cell inputs and a cell output.
: FFI-SV-INPUTS$ ( n -- str ) {: count:n :}
   FFI-T-SRC CODEGEN:RESET
   s" (" FFI-T-SRC+
   count 0 ?do s"  n" FFI-T-SRC+ loop
   s"  -- n )" FFI-T-SRC+
   FFI-T-SRC CODEGEN:CONTENTS ;

: FFI-SV-ACCEPTED ( -- )
   s" ( n ^u8 -- ) 16 STRUCT-RESULT" FFI-SV-PASS
   s" ( ^u8 n -- n ) 0 24 STRUCT-ARG" FFI-SV-PASS
   s" ( r ^u8 f32 -- n ) 1 12 STRUCT-ARG" FFI-SV-PASS
   s" ( i32 ^u8 -- n ) 1 16 STRUCT-ARG" FFI-SV-PASS
   s" ( str ^u8 -- n ) 1 16 STRUCT-ARG" FFI-SV-PASS
   s" ( ^u8 ^u8 -- ) 0 16 STRUCT-ARG 16 STRUCT-RESULT" FFI-SV-PASS
   s" ( ^u8 -- n ) 0 1016 STRUCT-ARG" FFI-SV-PASS
   s" ( n n n n n n n n ^u8 -- n ) 8 1000 STRUCT-ARG" FFI-SV-PASS
   \ An operand the check cannot establish leaves the clause to the load.
   s" ( ^u8 -- ) FFI-SV-W STRUCT-RESULT" FFI-SV-PASS
   s" ( ^u8 -- n ) 0 FFI-SV-W STRUCT-ARG" FFI-SV-PASS
   s" ( r r r r r r r r r f32 ^u8 -- n ) 10 16 STRUCT-ARG" FFI-SV-PASS
   \ macOS packs the seven u8s in one stack cell, leaving room for the copy.
   HB-TARGET-MACOS? if
      s" ( n n n n n n n n u8 u8 u8 u8 u8 u8 u8 ^u8 -- n ) 15 1000 STRUCT-ARG" FFI-SV-PASS
   else
      s" ( n n n n n n n n u8 u8 u8 u8 u8 u8 u8 ^u8 -- n ) 15 1000 STRUCT-ARG"
      FFI-SV-ARITY FFI-SV-STAGED
   then ;


: FFI-SV-STRUCT-ARG ( -- )
   s" ( n -- n ) 0 16 STRUCT-ARG"
   s" the clause names an input that is not ^u8" FFI-SV-SYNTAX
   S\" \"token\":\"STRUCT-ARG\"" FFI-SV-SAYS
   s" ( str -- n ) 0 16 STRUCT-ARG"
   s" the clause names an input that is not ^u8" FFI-SV-SYNTAX
   s" ( ^u8 -- n ) 1 16 STRUCT-ARG"
   s" the clause names no input of the declaration" FFI-SV-SYNTAX
   s" ( ^u8 -- n ) -1 16 STRUCT-ARG"
   s" the clause names no input of the declaration" FFI-SV-SYNTAX
   s" ( ^u8 -- n ) 0 0 STRUCT-ARG"
   s" STRUCT-ARG's byte count is not positive" FFI-SV-SYNTAX
   s" ( ^u8 -- n ) 0 -8 STRUCT-ARG"
   s" STRUCT-ARG's byte count is not positive" FFI-SV-SYNTAX
   s" ( ^u8 -- n ) 0 16 STRUCT-ARG 0 16 STRUCT-ARG"
   s" a second clause names the same input" FFI-SV-SYNTAX
   s" ( n ^u8 -- n ) 1 VARIADIC 1 16 STRUCT-ARG"
   s" a struct call with VARIADIC" FFI-SV-SYNTAX
   s" ( n ^u8 -- n ) 1 16 STRUCT-ARG 1 VARIADIC"
   s" a struct call with VARIADIC" FFI-SV-SYNTAX
   S\" \"token\":\"VARIADIC\"" FFI-SV-SAYS
   s" ( ^u8 -- r ) 0 16 STRUCT-ARG"
   s" STRUCT-ARG with a float result" FFI-SV-SYNTAX
   s" ( ^u8 -- f32 ) 0 16 STRUCT-ARG"
   s" STRUCT-ARG with a float result" FFI-SV-SYNTAX
   s" ( ^u8 -- ) 0 16 STRUCT-ARG 16 STRUCT-RESULT"
   s" a second clause names the same input" FFI-SV-SYNTAX
   S\" \"token\":\"STRUCT-RESULT\"" FFI-SV-SAYS
   s" ( ^u8 -- ) 16 STRUCT-RESULT 0 16 STRUCT-ARG"
   s" the clause names STRUCT-RESULT's destination, the last input"
   FFI-SV-SYNTAX
   s" ( ^u8 -- n ) 0 1017 STRUCT-ARG" FFI-SV-ARITY FFI-SV-STAGED
   s" ( n n n n n n n n ^u8 -- n ) 8 1001 STRUCT-ARG" FFI-SV-ARITY FFI-SV-STAGED
   s" sixteen record payloads that wrap 2^64 are rejected" T-LABEL
   FFI-SV-WRAP$ S\" \"code\":\"E-FFI-ARITY\"" FFI-SV-REJECTED FFI-SV-STAGED ;


: FFI-SV-STRUCT-RESULT ( -- )
   s" ( n -- ) 0 STRUCT-RESULT"
   s" STRUCT-RESULT's byte count is not positive" FFI-SV-SYNTAX
   s" ( -- ) 8 STRUCT-RESULT"
   s" STRUCT-RESULT with no input to write to" FFI-SV-SYNTAX
   s" ( ^u8 n -- ) 8 STRUCT-RESULT"
   s" the clause names an input that is not ^u8" FFI-SV-SYNTAX
   s" ( ^u8 -- n ) 8 STRUCT-RESULT"
   s" STRUCT-RESULT with a declared output" FFI-SV-SYNTAX
   s" ( ^u8 -- ) 0 STRUCT-RESULT"
   s" STRUCT-RESULT's byte count is not positive" FFI-SV-SYNTAX
   s" ( ^u8 -- ) -16 STRUCT-RESULT"
   s" STRUCT-RESULT's byte count is not positive" FFI-SV-SYNTAX
   s" ( ^u8 -- ) 8 STRUCT-RESULT 8 STRUCT-RESULT"
   s" a second STRUCT-RESULT" FFI-SV-SYNTAX
   s" ( n ^u8 -- ) 1 VARIADIC 8 STRUCT-RESULT"
   s" a struct call with VARIADIC" FFI-SV-SYNTAX
   s" ( n ^u8 -- ) 8 STRUCT-RESULT 1 VARIADIC"
   s" a struct call with VARIADIC" FFI-SV-SYNTAX
   s" ( ^u8 ^u8 -- ) 0 1017 STRUCT-ARG 16 STRUCT-RESULT" FFI-SV-ARITY FFI-SV-STAGED
   HB-TARGET-X86-64? HB-TARGET-WINDOWS? 0= and if
      s" ( n n n n n ^u8 ^u8 -- ) 5 1016 STRUCT-ARG 32 STRUCT-RESULT" FFI-SV-PASS
      s" ( n n n n n n ^u8 ^u8 -- ) 6 1016 STRUCT-ARG 32 STRUCT-RESULT"
      FFI-SV-ARITY FFI-SV-STAGED
   then ;


\ A whole source the load rejects, with its message and token.
: FFI-SV-UNOPENED ( str str str -- )
   {: src:str msg:str tok:str :}
   src T-LABEL
   src FFI-SV-SOURCE
   S\" \"code\":\"E-FFI-SYNTAX\"" FFI-SV-REJECTS
   msg FFI-SV-SAYS
   tok FFI-SV-SAYS ;

\ The check rejects each declaration where the load does, with the load's record.
: FFI-SV-DECLARATIONS ( -- )
   s" ( -- n n )"
   s" a FUNCTION: declaration has at most one output" FFI-SV-SYNTAX
   S\" \"token\":\"n\"" FFI-SV-SAYS
   S\" \"column\":35," FFI-SV-SAYS
   s" ( fd -- n )"
   s" 'fd' is not an input type: an input is ^u8, str, f32, r, i32, nullable<u8>, n, i64, cell, addr, u8, u16, u32 or char"
   FFI-SV-SYNTAX
   S\" \"token\":\"fd\"" FFI-SV-SAYS
   s" ( ^ -- n )" s" expected 'u8' after '^'" FFI-SV-SYNTAX
   128 FFI-SV-INPUTS$ FFI-SV-ARITY
   S\" \"message\":\"a FUNCTION: declaration has at most 127 inputs, C's limit (C17 5.2.4.1), a str counting two\""
   FFI-SV-SAYS
   s" 16 STRUCT-RESULT"
   S\" \"message\":\"a clause outside a FUNCTION: declaration\""
   S\" \"token\":\"STRUCT-RESULT\"" FFI-SV-UNOPENED
   \ A declaration still open when the next opens is rejected at its opener.
   s" FUNCTION: FFI-SV no_symbol ( -- ) FUNCTION: FFI-SW no_symbol ( -- ) ;FUNCTION"
   dup T-LABEL  FFI-SV-SOURCE
   S\" \"code\":\"E-UNCLOSED\"" FFI-SV-REJECTS
   S\" \"message\":\"`FUNCTION:` is still open at `FUNCTION:`\""
   FFI-SV-SAYS
   S\" \"column\":1," FFI-SV-SAYS
   S\" \"help\":\"close it with `;FUNCTION` before `FUNCTION:`\"" FFI-SV-SAYS
   \ A load inside a declaration is rejected at its opener, before the load
   \ resolves its path.
   S\" FUNCTION: FFI-SV no_symbol ( -- )\ninclude ffi-sv-none.f\n;FUNCTION"
   dup T-LABEL  FFI-SV-SOURCE
   S\" \"code\":\"E-UNCLOSED\"" FFI-SV-REJECTS
   S\" \"message\":\"`FUNCTION:` is still open when `include` loads a file\""
   FFI-SV-SAYS
   S\" \"column\":1," FFI-SV-SAYS
   S\" \"help\":\"close it with `;FUNCTION` before `include`\"" FFI-SV-SAYS
   S\" BEGIN-STRUCTURE FFI-SV-S\ninclude ffi-sv-none.f\nEND-STRUCTURE"
   dup T-LABEL  FFI-SV-SOURCE
   S\" \"code\":\"E-UNCLOSED\"" FFI-SV-REJECTS
   S\" \"message\":\"`BEGIN-STRUCTURE` is still open when `include` loads a file\""
   FFI-SV-SAYS
   S\" \"column\":1," FFI-SV-SAYS
   S\" \"help\":\"close it with `END-STRUCTURE` before `include`\"" FFI-SV-SAYS
   \ A renderer in a structure body is deferred at its token.
   S\" BEGIN-STRUCTURE FFI-SV-S\ns\" include ffi-sv-none.f\" evaluate\nEND-STRUCTURE"
   dup T-LABEL  FFI-SV-SOURCE s" W-CHECK-DEFERRED" FFI-SV-WARNS
   s" ;FUNCTION"
   S\" \"message\":\";FUNCTION with no declaration open\""
   S\" \"token\":\";FUNCTION\"" FFI-SV-UNOPENED
   \ Neither a deferral the check follows nor rendered text opens a declaration.
   S\" : FFI-SV-HB ( -- n ) 16 ;\nFFI-SV-HB constant FFI-SV-K\nSTRUCTURE ffisvk BUFFER id FFI-SV-K ;STRUCTURE\n;FUNCTION"
   S\" \"message\":\";FUNCTION with no declaration open\""
   S\" \"token\":\";FUNCTION\"" FFI-SV-UNOPENED
   S\" W-CHECK-DEFERRED" FFI-SV-SAYS
   S\" s\" 1 drop\" evaluate\n;FUNCTION"
   S\" \"message\":\";FUNCTION with no declaration open\""
   S\" \"token\":\";FUNCTION\"" FFI-SV-UNOPENED
   S\" W-CHECK-DEFERRED" FFI-SV-SAYS
   \ A does> clause runs nothing where it is defined.
   S\" s\" : FFI-SV-RD ( n -- ) drop ;\" evaluate\n: FFI-SV-MK ( n -- ) create , does> ( -- ) @ FFI-SV-RD ;\n;FUNCTION"
   S\" \"message\":\";FUNCTION with no declaration open\""
   S\" \"token\":\";FUNCTION\"" FFI-SV-UNOPENED
   S\" W-CHECK-DEFERRED" FFI-SV-SAYS
   s" FUNCTION: FFI-SV no_symbol ( n --"
   S\" \"message\":\"the line ended before the declaration did\""
   S\" \"token\":\"--\"" FFI-SV-UNOPENED ;

\ A declaration a deferral leaves to the run takes its clauses and ;FUNCTION
\ silently.
: FFI-SV-DEFERRED ( -- )
   S\" : FFI-SV-DEF: ( -- ) FFI:OPEN-FUNCTION ;\nparses: FFI-SV-DEF: 9\nFFI-SV-DEF: FFI-SV-G printf ( ^u8 n -- n )\n1 VARIADIC\n;FUNCTION"
   {: src:str :}
   src T-LABEL
   src FFI-SV-SOURCE s" W-CHECK-DEFERRED" FFI-SV-WARNS
   LSP-CHECK:VERIFY-OUT$ s" E-FFI-SYNTAX" STR:CONTAINS?
   dup IF FFI-SV-SHOW THEN TFALSE ;

\ The source is deferred, and no declaration is rejected.
: FFI-SV-LEFT ( str -- )
   {: src:str :}
   src T-LABEL
   src FFI-SV-SOURCE s" W-CHECK-DEFERRED" FFI-SV-WARNS
   LSP-CHECK:VERIFY-OUT$ s" E-FFI-SYNTAX" STR:CONTAINS?
   LSP-CHECK:VERIFY-OUT$ s" E-UNCLOSED" STR:CONTAINS?  or
   dup IF FFI-SV-SHOW THEN TFALSE ;

\ Code the check never read may open or close a declaration, so the check
\ leaves its close to the run.
: FFI-SV-RENDERED ( -- )
   S\" FUNCTION: FFI-SV-R getpid ( -- n ) s\" ;FUNCTION\" evaluate"
   FFI-SV-LEFT
   S\" s\" : FFI-SV-FN: ( -- ) FFI:OPEN-FUNCTION ;\" evaluate\nFUNCTION: FFI-SV-A getpid ( -- n ) ;FUNCTION\nFFI-SV-FN: FFI-SV-P getpid ( -- n ) ;FUNCTION\nFFI-SV-P drop"
   FFI-SV-LEFT
   S\" s\" : FFI-SV-CLOSE ( -- ) FFI:CLOSE-FUNCTION ;\" evaluate\nFUNCTION: FFI-SV-P getpid ( -- n ) FFI-SV-CLOSE\nFFI-SV-P drop"
   FFI-SV-LEFT
   S\" 1 constant FFI-SV-ONE\nFUNCTION: FFI-SV-QB printf ( ^u8 n -- n ) FFI-SV-ONE VARIADIC\ns\" ;FUNCTION\" evaluate"
   FFI-SV-LEFT
   S\" 1 constant FFI-SV-FIXED\nFUNCTION: FFI-SV-RA getpid ( -- n )\ns\" 1 drop\" evaluate\n;FUNCTION\nFUNCTION: FFI-SV-RB printf ( ^u8 n -- n ) FFI-SV-FIXED VARIADIC\ns\" 1 drop\" evaluate\n;FUNCTION"
   FFI-SV-LEFT
   S\" require src/lib/ffi-callback.f\nCALLBACK: FFI-SV-CR ( -- ) s\" ;CALLBACK\" evaluate"
   FFI-SV-LEFT
   S\" require src/lib/ffi-callback.f\nCALLBACK: FFI-SV-CD ( -- )\ns\" 1 drop\" evaluate\n;CALLBACK\nFFI-SV-CD drop"
   FFI-SV-LEFT ;


\ After a group, a name nothing resolves and a type nothing declares are
\ rejected, not left to the run.
: FFI-SV-GROUP-CLOSE ( -- )
   s" FUNCTION: FFI-SV no_symbol ( ^u8 n -- i32 ) ;FUNCTION : FFI-SV-F1 ( -- ) FFI-SV-NOSUCH ;"
   dup T-LABEL  FFI-SV-SOURCE
   S\" \"code\":\"E-UNDEFINED\"" FFI-SV-REJECTS
   s" FUNCTION: FFI-SV no_symbol ( ^u8 n -- i32 ) ;FUNCTION : FFI-SV-F2 ( ^u8 -- n ) {: buf :} buf 1 FFI-SV {: got:i32 :} buf CELL-VIEW @ ;"
   dup T-LABEL  FFI-SV-SOURCE
   S\" \"code\":\"E-UNKNOWN-SIGNATURE-TYPE\"" FFI-SV-REJECTS ;

\ A program's own `;FUNCTION` closes no group: called at top level, this
\ defer stops the check, and the run rejects the group.
: FFI-SV-GROUP-REDEFINED ( -- )
   S\" package FFI-SV-P\npublic\n: NOP ( -- ) ;\ndefer ;FUNCTION ( -- )\n: SET ( -- ) ['] NOP is ;FUNCTION ;\nSET\nPROCESS-SYMBOLS FUNCTION: FFI-SV-H no_symbol ( ^u8 n -- i32 ) ;FUNCTION\n;package"
   dup T-LABEL  FFI-SV-SOURCE s" W-CHECK-STOPPED" FFI-SV-WARNS ;


\ A clause is the declarer's word only where the token resolves to it: a
\ package's own STRUCT-ARG is an ordinary call, so the check certifies the
\ source and the load, which calls that word, accepts it. The load runs in a
\ child because inside this file's FFI-TEST the source's `package` would open
\ a part of FFI-TEST, not a package of its own.
: FFI-SV-ORDINARY ( str -- )
   {: src:str :}
   SB-RESET FFI-SV-REQUIRE$ SB-APPEND src SB-APPEND
   FFI-SV-CHECK
   FFI-SV-CLEAN
   FFI-SV-WRITE
   s" test/ffi-sv.f" E2E-TREE:ARGS
   ENGINE-CANDIDATE:PATH$ E2E-TREE:ROOT$ E2E-TREE:RUN-ON
   E2E-TREE:NEED-OK ;

: FFI-SV-SHADOWED ( -- )
   s" a package's own STRUCT-ARG is an ordinary call" T-LABEL
   S\" package FFI-SV-P\n: STRUCT-ARG ( n n -- ) 2drop ;\nPROCESS-SYMBOLS\nFUNCTION: FFI-SV-X no_symbol ( n -- n )\n   0 16 STRUCT-ARG\n;FUNCTION\n;package\n"
   FFI-SV-ORDINARY ;


\ A re-export of the declarer's word is that word (docs/forth.md, EXPORT): the
\ load binds the alias, bare inside its package or qualified outside it, to
\ STRUCT-ARG's code and rejects the clause, so the check rejects it with the
\ load's code. The load runs in a child for FFI-SV-SHADOWED's reason.
: FFI-SV-ALIASED ( str -- )
   {: src:str :}
   SB-RESET FFI-SV-REQUIRE$ SB-APPEND src SB-APPEND
   FFI-SV-CHECK S\" \"code\":\"E-FFI-SYNTAX\"" FFI-SV-REJECTS
   FFI-SV-WRITE
   s" test/ffi-sv.f" E2E-TREE:ARGS
   ENGINE-CANDIDATE:PATH$ E2E-TREE:ROOT$ E2E-TREE:RUN-ON
   E2E-TREE:RC@ 70 T=
   E2E-TREE:ERR$ s" error[E-FFI-SYNTAX]: the clause names an input that is not ^u8"
   STR:CONTAINS? TTRUE ;

: FFI-SV-REEXPORTED ( -- )
   s" a bare re-export of STRUCT-ARG is the clause" T-LABEL
   S\" package FFI-SV-AL\npublic\nEXPORT STRUCT-ARG\nPROCESS-SYMBOLS\nFUNCTION: FFI-SV-X no_symbol ( n -- n )\n   0 16 STRUCT-ARG\n;FUNCTION\n;package\n"
   FFI-SV-ALIASED
   s" a qualified re-export of STRUCT-ARG is the clause" T-LABEL
   S\" package FFI-SV-AL\npublic\nEXPORT STRUCT-ARG\n;package\nPROCESS-SYMBOLS\nFUNCTION: FFI-SV-X no_symbol ( n -- n )\n   0 16 FFI-SV-AL:STRUCT-ARG\n;FUNCTION\n"
   FFI-SV-ALIASED ;


\ A re-export is the declarer's word only when it names that word: an export
\ of another package's STRUCT-ARG, or of a global one defined after
\ `undefine`, is an ordinary call to it, so the check certifies the source and
\ the load accepts it. The loads run in children for FFI-SV-SHADOWED's reason.
: FFI-SV-EXPORTED ( -- )
   s" a re-export of another package's STRUCT-ARG is an ordinary call" T-LABEL
   S\" package FFI-SV-Q\npublic\n: STRUCT-ARG ( n n -- ) 2drop ;\n;package\npackage FFI-SV-P\npublic\nEXPORT FFI-SV-Q:STRUCT-ARG\nPROCESS-SYMBOLS\nFUNCTION: FFI-SV-X no_symbol ( n -- n )\n   0 16 STRUCT-ARG\n;FUNCTION\n;package\n"
   FFI-SV-ORDINARY
   s" a re-export of a redefined global STRUCT-ARG is an ordinary call" T-LABEL
   S\" undefine STRUCT-ARG\n: STRUCT-ARG ( n n -- ) 2drop ;\npackage FFI-SV-P\npublic\nEXPORT STRUCT-ARG\nPROCESS-SYMBOLS\nFUNCTION: FFI-SV-X no_symbol ( n -- n )\n   0 16 STRUCT-ARG\n;FUNCTION\n;package\n"
   FFI-SV-ORDINARY ;


\ A declaration is read before its library is checked, so one that cannot be
\ read and selects none gets the same record from the load and the check.
: FFI-SV-UNSELECTED-HAS ( str -- )
   {: out:str :}
   out s" error[E-FFI-SYNTAX]: expected '(' after the C symbol" STR:CONTAINS? TTRUE
   out s" ffi-sv.f:2:20" STR:CONTAINS? TTRUE
   out s" = help: write FUNCTION: NAME symbol ( inputs -- output ) ;FUNCTION"
   STR:CONTAINS? TTRUE ;

: FFI-SV-UNSELECTED ( -- )
   s" an unreadable declaration with no library selected" T-LABEL
   SB-RESET S\" require src/lib/ffi-abi.f\nFUNCTION: FFI-SV ( -- )\n" SB-APPEND
   false FFI-SV-CHECK-AS 1 T=
   LSP-CHECK:VERIFY-OUT$ FFI-SV-UNSELECTED-HAS
   FFI-SV-WRITE
   s" test/ffi-sv.f" E2E-TREE:ARGS
   ENGINE-CANDIDATE:PATH$ E2E-TREE:ROOT$ E2E-TREE:RUN-ON
   E2E-TREE:RC@ 70 T=
   E2E-TREE:ERR$ FFI-SV-UNSELECTED-HAS ;

: FFI-T-STRUCT-VERIFY ( -- )
   FFI-SV-SETUP
   FFI-SV-ACCEPTED
   FFI-SV-STRUCT-ARG
   FFI-SV-STRUCT-RESULT
   FFI-SV-DECLARATIONS
   FFI-SV-DEFERRED
   FFI-SV-RENDERED
   FFI-SV-GROUP-CLOSE
   FFI-SV-GROUP-REDEFINED
   FFI-SV-SHADOWED
   FFI-SV-REEXPORTED
   FFI-SV-EXPORTED
   FFI-SV-UNSELECTED ;

FFI-T-STRUCT-VERIFY
