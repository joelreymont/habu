\ engine-private-test.f - a program cannot name the engine's private words.
\ Each case's source is rejected with the same error line by `--load`'s
\ evaluate-closed and by tools/check.f over that source written to a file.

require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/test/ending.f
require src/lib/engine-candidate.f
require src/lib/time.f

package ENGINE-PRIVATE
private

T-RESET

TYPED-VARIABLE TCE-A ^u8   variable TCE-U
: TCE-GO ( -- )  TCE-A @ TCE-U @ >str evaluate-closed ;

2048 constant TCE-CAP
create TCE-PATH PATH-CAP allot   variable TCE-PATH-U
create TCE-OUT TCE-CAP allot
create TCE-ERR TCE-CAP allot
create TCE-NONE 1 allot

: TCE-FILE ( -- str )  TCE-PATH TCE-PATH-U @ >str ;

: TCE-PATH! ( -- )
   s" habu-engine-private" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" case.f" TCE-PATH FS:JOIN-PATH TCE-PATH-U ! ;

FS:CLEANUP-RESET
TCE-PATH!

\ One tools/check.f process per case: it stops at a file's first rejection.
: TCE-CHECK ( str str -- ) {: src:str ws:str :}
   TCE-FILE src FS:WRITE-ALL
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/check.f" PROC-ARGV+
   s" --" PROC-ARGV+  TCE-FILE PROC-ARGV+
   ENGINE-CANDIDATE:PATH$  TCE-NONE 0 >str  TCE-OUT TCE-CAP >LEN
   TCE-ERR TCE-CAP >LEN  TIME:FOREVER
   RUN-ARGV-STDIN-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   TCE-ERR erru LEN>N >str ws STR:CONTAINS? TTRUE
   src TCE-OUT outu LEN>N >str TCE-ERR erru LEN>N >str oc 70
   T-ENDING-EXITED= ;

public

\ TCE-REJECTS asserts the string stops with the checker's status after a record
\ that starts with the text given, under evaluate-closed, and holds it under
\ tools/check.f. The record quotes the calling line, which holds the text.
: TCE-REJECTS ( str str -- ) {: src:str ws:str :}
   src STR:DATA TCE-A !  src STR:LEN TCE-U !
   REJECTION:CAPTURE  [: TCE-GO ;] catch  REJECTION:BUFFER-OFF
   70 T=  REJECTION:BUFFER$ ws STR:STARTS-WITH? TTRUE
   src ws TCE-CHECK ;

;package

\ PE-OPEN and BODY-ARM are private to the checker's sealed package CHECK: user
\ source naming them is undefined.
s\" : EPV-ROWED ( -- n ) 1 ; s\q EPV-ROWED\q PE-OPEN PE-N PE-OUT PE-CLOSE"
   s" error[E-UNDEFINED]: cannot find word `PE-OPEN`" ENGINE-PRIVATE:TCE-REJECTS
s\" : EPV-ARM ( -- bool ) s\q EPV-ONE\q CHECK:BODY-ARM ;"
   s" error[E-UNDEFINED]: cannot find word `CHECK:BODY-ARM`" ENGINE-PRIVATE:TCE-REJECTS

\ The effect registrars are private: a program that could rewrite a word's
\ recorded effect would load code that underflows at run time.
s\" : EPV-TWO ( -- n ) 2 ;\ns\q EPV-TWO\q s\q -- n n\q trust-decl\n: EPV-USE ( -- n n ) EPV-TWO ;\nEPV-USE . . cr"
   s" error[E-UNDEFINED]: cannot find word `trust-decl`" ENGINE-PRIVATE:TCE-REJECTS
s\" : EPV-ONE ( -- n ) 1 ;\ns\q EPV-ONE\q s\q -- n n\q trust-raw"
   s" error[E-UNDEFINED]: cannot find word `trust-raw`" ENGINE-PRIVATE:TCE-REJECTS
s\" : EPV-TRUST ( -- bool ) s\q EPV-ONE\q s\q -- n n\q CHECK:TRUST-DECLARED ;"
   s" error[E-UNDEFINED]: cannot find word `CHECK:TRUST-DECLARED`" ENGINE-PRIVATE:TCE-REJECTS

\ TRUST-DECL's registrar and its outcome probes are private too.
s\" NULL-PTR 5 s\q -- n\q TRUST-DECL-RECORD ."
   s" error[E-UNDEFINED]: cannot find word `TRUST-DECL-RECORD`" ENGINE-PRIVATE:TCE-REJECTS
s\" : EPV-REJ ( -- bool ) s\q EPV-ONE\q s\q -- n n\q TRUST-DECL-REJECTED? ;"
   s" error[E-UNDEFINED]: cannot find word `TRUST-DECL-REJECTED?`" ENGINE-PRIVATE:TCE-REJECTS

\ A program rebinds the family-arity defer the checker runs.
s" : MYAR ( n -- n ) drop 0 ; : SETIT ( -- ) ['] MYAR is TFAM-ARITY-XT ;"
   s" error[E-UNDEFINED]: `TFAM-ARITY-XT` names no word" ENGINE-PRIVATE:TCE-REJECTS

\ A program rebinds the defer that checks each declared name.
s" : MYPRE ( ^u8 n -- ) 2drop ; : SETIT ( -- ) ['] MYPRE is TYPE-DECL:TDECL-NAME-PREFLIGHT-XT ;"
   s" error[E-UNDEFINED]: `TYPE-DECL:TDECL-NAME-PREFLIGHT-XT` names no word" ENGINE-PRIVATE:TCE-REJECTS

\ A program states a primitive entry for its own word, so a caller is checked
\ against an effect the definition does not have.
s\" : FOOB ( -- n ) 1 ;  s\q FOOB\q CHECK:PRIM-OPEN 8 CHECK:PRIM-ATOM 2 CHECK:PRIM-ATOM s\q \q true false CHECK:PRIM-CLOSE  : T2 ( -- n ) FOOB ;"
   s" error[E-UNDEFINED]: cannot find word `CHECK:PRIM-OPEN`" ENGINE-PRIVATE:TCE-REJECTS

\ A program ends the primitive entries.
s" CHECK:PRIMS-END"
   s" error[E-UNDEFINED]: cannot find word `CHECK:PRIMS-END`" ENGINE-PRIVATE:TCE-REJECTS

\ A program trusts its own word to an effect it does not have.
s\" : FOOB ( -- n ) 1 ; s\q FOOB\q s\q -- n n\q TRUST : T ( -- n ) FOOB + ;"
   s" error[E-UNDEFINED]: cannot find word `TRUST`" ENGINE-PRIVATE:TCE-REJECTS

\ A program takes the xt installer that walks every visible word.
s" ' CHECKER-RESOLVE:EACH-VISIBLE drop"
   s" error[E-UNDEFINED]: cannot find word `CHECKER-RESOLVE:EACH-VISIBLE`" ENGINE-PRIVATE:TCE-REJECTS

\ A tick of a primitive whose entries are other packages' private ones is
\ undefined, as its call is.
s" ' patch32 drop"
   s" error[E-UNDEFINED]: cannot find word `patch32`" ENGINE-PRIVATE:TCE-REJECTS

\ The child makers are private: a child a program makes with one faults at
\ run time.
s\" s\q FOO\q s\q ^u8\q TYPE-DECL:TDECL-STORED-CHILD"
   s" error[E-UNDEFINED]: cannot find word `TYPE-DECL:TDECL-STORED-CHILD`" ENGINE-PRIVATE:TCE-REJECTS
s\" s\q FOO\q s\q n\q LBUF:BUFFER-CHILD"
   s" error[E-UNDEFINED]: cannot find word `LBUF:BUFFER-CHILD`" ENGINE-PRIVATE:TCE-REJECTS

FS:CLEANUP-RUN
T-REPORT
