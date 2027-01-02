\ check-verify-core.f - check a subject's bytes as its file, in its load
\ context, for a language server's buffer. `hb --check --json --overlay PATH`
\ checks them by loading them (docs/forth.md "Files"), the bytes and each open
\ document's text in place of their files: LSP-CHECK:VERIFY-BYTES and
\ VERIFY-BYTES-AT. What that command does not answer the verifier child does,
\ which composes the closure over the bytes and runs none of it
\ (tools/check-verify-child.f): prose records, a completion cursor, a tail's
\ uses, the batches, the standalone index and the pre-pass. In both a
\ dependency that requires PATH back meets the bytes, and of two texts for one
\ path the first holds.
\
\ A batch wave assembles one immutable input snapshot per lane on the calling
\ task before it starts; each lane's task touches only its lane's record and
\ command context. Only ADD grows the lane vector, so a lane record a task
\ holds never moves once RUN starts. The ordinary batch parser is restored and
\ run on the calling task, in subject order, after every lane has joined.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/result.f
require src/lib/fs.f
require src/lib/source.f
require src/lib/span.f
require src/lib/spawn.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-command.f
require src/lib/reason.f
require src/lib/task.f
require src/lib/engine-candidate.f
require src/lib/adt/option.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/habu/verify-source.f

package LSP-CHECK
using SOURCE-ROOT

TYPED-VARIABLE CHK-BYTES-A ^u8
variable CHK-BYTES-U


: CHK-ARG+ ( str -- )
   PROC-ARGV+ ;


\ PATH, found for the request T, is no regular file: the loader's rejection.
: CHK-IRREGULAR ( str str -- ) {: t:str path:str :}
   path FS:DIR? if
      t path FS:EISDIR SOURCE-ROOT:UNREADABLE-SOURCE
   then
   t path SOURCE-ROOT:UNSTAMPED-SOURCE ;

public

\ Only verified and rejected judge PATH, rejected for any file of its closure;
\ deferred leaves what follows its stop, or the verifier's warnings' tokens, to
\ the run; held: verifier only.
ENUM verdict
   VARIANT verified ;VARIANT
   VARIANT rejected ;VARIANT
   VARIANT engine-provided ;VARIANT
   VARIANT held ;VARIANT
   VARIANT incomplete FIELD status PROCESS:ending ;VARIANT
   VARIANT deferred ;VARIANT
;ENUM

private

$40000 constant VFY-ERR-CAP
$0A constant VFY-LF

\ The child's answer, from its result line.
0 constant VFY-NONE
1 constant VFY-VERIFIED
2 constant VFY-REJECTED
3 constant VFY-HELD
4 constant VFY-MISSING
5 constant VFY-DEFERRED
6 constant VFY-UNREAD
7 constant VFY-FULL
8 constant VFY-STOPPED

DYNAMIC-BUFFER VFY-OUT u8               \ the child's or the check's lines, then VERIFY-OUT$
DYNAMIC-BUFFER VFY-LOG u8
DYNAMIC-BUFFER VFY-REC u8               \ VFY-OUT's records alone
DYNAMIC-BUFFER VFY-DEFS u8
DYNAMIC-BUFFER VFY-FILES u8
DYNAMIC-BUFFER VFY-USES u8
DYNAMIC-BUFFER VFY-LOADS u8
DYNAMIC-BUFFER VFY-CANDS u8
DYNAMIC-BUFFER VFY-INDEX u8
DYNAMIC-BUFFER VFY-IN u8
variable VFY-IN-U
variable VFY-REC-U
variable VFY-DEFS-U
variable VFY-FILES-U
variable VFY-USES-U
variable VFY-LOADS-U
variable VFY-CANDS-U
variable VFY-INDEX-U
variable VFY-AT                         \ the child's completion cursor, -1 for none
variable VFY-OUT-U
variable VFY-LOG-U
variable VFY-ANSWER
variable VFY-STATUS                     \ the check's exit status, -1 when the child ran
TYPED-VARIABLE VFY-STOP bool            \ the check stopped short: E-CHECK-STOPPED or W-CHECK-ENDED
TYPED-VARIABLE VFY-ERROR bool           \ the check wrote any other error
TYPED-VARIABLE VFY-READ bool            \ the check wrote the subject's `file` line
TYPED-VARIABLE VFY-DEADLINE ms
create VFY-PATH PATH-CAP allot
variable VFY-PATH-U
create VFY-CHILD PATH-CAP allot
variable VFY-CHILD-U

\ While this file loads, SOURCE-ROOT:ACTIVE-SOURCE's path is its own. The child
\ beside it is fixed here before the working directory can name another tree.
SOURCE-ROOT:ACTIVE-SOURCE drop drop SOURCE-ROOT:DIRNAME
s" check-verify-child.f" VFY-CHILD FS:JOIN-PATH VFY-CHILD-U !

TYPED-VARIABLE VFY-PREPASS bool         \ the child runs its second form ...
TYPED-VARIABLE VFY-INDEX? bool          \ standalone candidate scan
TYPED-VARIABLE VFY-JSON bool            \ the child writes packets, false for prose records
TYPED-VARIABLE VFY-LABEL-A ^u8       \ ... naming the subject by this label
variable VFY-LABEL-U
TYPED-VARIABLE VFY-ENTRY bool           \ ... or on entry text, which no label names
TYPED-VARIABLE VFY-OF-A ^u8          \ the tail whose uses the child writes in every file,
variable VFY-OF-U                       \ 0 for none
DYNAMIC-BUFFER VFY-UNREADS u8           \ the files a load looked for and did not read, each ended by LF
variable VFY-UNREADS-U


: VFY-CHILD$ ( -- str )
   VFY-CHILD VFY-CHILD-U @ >str ;


: VFY-RESET ( -- )
   0 VFY-OUT-U !
   0 VFY-LOG-U !
   0 VFY-DEFS-U !
   0 VFY-FILES-U !
   0 VFY-USES-U !
   0 VFY-LOADS-U !
   0 VFY-CANDS-U !
   0 VFY-INDEX-U !
   0 VFY-IN-U !
   -1 VFY-AT !
   0 VFY-OF-U !
   VFY-NONE VFY-ANSWER !
   -1 VFY-STATUS !
   false VFY-STOP !
   false VFY-ERROR !
   false VFY-READ !
   0 VFY-UNREADS-U !
   false VFY-PREPASS !
   false VFY-ENTRY !
   false VFY-INDEX? !
   true VFY-JSON ! ;


\ PATH's canonical absolute spelling, a relative PATH read from the working
\ directory: the identity the loader keys it by and the name its packets carry,
\ whether or not a file is there yet.
: VFY-PATH! ( str -- ) {: s:str :}
   s STR:LEN 0= if E-FS-PATH throw then
   s CANONICAL drop {: c:str :}
   c STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   c STR:DATA VFY-PATH c STR:LEN BYTE-COPY
   c STR:LEN VFY-PATH-U ! ;


: VFY-PATH$ ( -- str )
   VFY-PATH VFY-PATH-U @ >str ;


: VFY-OUT+ ( str -- )
   {: s:str :}
   VFY-OUT-U @ s STR:LEN + VFY-OUT-RESERVE
   s STR:DATA VFY-OUT-U @ VFY-OUT s STR:LEN BYTE-COPY
   VFY-OUT-U @ s STR:LEN + VFY-OUT-U ! ;


: VFY-IN+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-IN-U @ s STR:LEN + VFY-IN-RESERVE
   s STR:DATA VFY-IN-U @ VFY-IN s STR:LEN BYTE-COPY
   VFY-IN-U @ s STR:LEN + VFY-IN-U ! ;


\ An open document after VFY-IN: the byte counts of its canonical path and of
\ its text on a line, then both.
: VFY-OPEN+ ( str str -- )
   {: p:str t:str :}
   SB-RESET p STR:LEN FMT:SB-U SB$ VFY-IN+
   s"  " VFY-IN+
   SB-RESET t STR:LEN FMT:SB-U SB$ VFY-IN+
   s\" \n" VFY-IN+
   p VFY-IN+
   t VFY-IN+ ;


\ The child's stdin: the open documents OPEN gives, an empty line, then the
\ subject's bytes, CHK-BYTES-A and CHK-BYTES-U.
: VFY-IN! ( [ [ str str -- ] -- ] -- )
   {: open :}
   [: VFY-OPEN+ ;] open execute
   s\" \n" VFY-IN+
   CHK-BYTES-A @ CHK-BYTES-U @ >str VFY-IN+ ;


: CHK-ENGINE$ ( -- str )
   ENGINE-CANDIDATE:PATH$ ;


\ The child's executable, the engine CHK-ENGINE$ answers, loading this tree's
\ tools/check-verify-child.f, named absolutely, in this process's working
\ directory, so neither this process's words nor an earlier check's can stand
\ in for a word of the subject. hb carries the verifier, so the child loads
\ only its body.
create VFY-EXE PATH-CAP allot
variable VFY-EXE-U

: VFY-EXE! ( -- )
   CHK-ENGINE$ {: p:str :}
   p STR:LEN PATH-CAP > if
      REASON:OPEN  s" the engine path " REASON:APPEND
      p REASON:SHOWN REASON:QUOTE  s"  is longer than " REASON:APPEND
      PATH-CAP FMT:INT$ REASON:APPEND  s"  bytes" REASON:APPEND
      E-PROC-PATH REASON:STOP
   then
   p STR:DATA VFY-EXE p STR:LEN BYTE-COPY
   p STR:LEN VFY-EXE-U ! ;

: VFY-EXE$ ( -- str )
   VFY-EXE VFY-EXE-U @ >str ;

: VFY-LOAD-ARGS ( -- )
   s" --load" CHK-ARG+ VFY-CHILD$ CHK-ARG+ ;

: VFY-ARGV ( -- )
   PROC-ARGV-ENV-RESET
   VFY-LOAD-ARGS
   s" --" CHK-ARG+
   VFY-PATH$ CHK-ARG+
   VFY-INDEX? @ if s" --index" CHK-ARG+ then
   VFY-PREPASS @ VFY-ENTRY @ and if s" --entry" CHK-ARG+ then
   VFY-PREPASS @ VFY-ENTRY @ 0= and if
      s" --label" CHK-ARG+  VFY-LABEL-A @ VFY-LABEL-U @ >str CHK-ARG+
   then
   VFY-JSON @ 0= if s" --prose" CHK-ARG+ then
   VFY-AT @ 0 >= if s" --at" CHK-ARG+  SB-RESET VFY-AT @ FMT:SB-U SB$ CHK-ARG+ then
   VFY-OF-U @ 0 > if
      s" --of" CHK-ARG+  VFY-OF-A @ VFY-OF-U @ >str CHK-ARG+
   then
   PROC-ENV-INHERIT-MISSING ;


: VFY-OUT-ROOM ( n -- ^u8 )
   VFY-OUT-RESERVE 0 VFY-OUT ;


\ The child's run on VFY-IN, the open documents and the subject's bytes: its
\ stdout into VFY-OUT, which grows to what the child writes, and its stderr
\ into VFY-LOG, their lengths and its end left where PROCESS:CAPTURE-ENDING@
\ reads them. The end is read there, so the one returned here is dropped
\ through the conversion that reads a deadline as a status rather than throwing it.
: VFY-CAPTURE ( -- )
   VFY-ARGV
   VFY-ERR-CAP VFY-LOG-RESERVE
   VFY-EXE$ 0 VFY-IN VFY-IN-U @ >str
   [: VFY-OUT-ROOM ;] 0 VFY-LOG VFY-ERR-CAP >LEN
   VFY-DEADLINE @ RUN-ARGV-ENV-STDIN-GROWING-CAPTURE-OUTCOME
   PROCESS:ENDING>DEADLINE-RC drop 2drop ;


: VFY-DEFINITION$ ( -- str )
   s" check-verify: definition " ;

: VFY-FILE$ ( -- str )
   s" check-verify: file " ;

: VFY-USE$ ( -- str )
   s" check-verify: use " ;

: VFY-LOAD$ ( -- str )
   s" check-verify: load " ;

: VFY-CAND$ ( -- str )
   s" check-verify: candidate " ;

: VFY-INDEX$ ( -- str )
   s" check-verify: index " ;


\ A result line grants a verdict only after a clean child exit. A complete
\ result line is still framing, even when the process ends uncleanly.
: VFY-CLEAN-EXIT? ( PROCESS:ending -- bool )
   MATCH PROCESS:ending
      exited OF 0= ENDOF
      signaled OF drop false ENDOF
      timeout OF false ENDOF
   ;MATCH ;


: VFY-UNREAD+ ( str -- )
   {: p:str :}
   VFY-UNREADS-U @ p STR:LEN + 1+ VFY-UNREADS-RESERVE
   p STR:DATA VFY-UNREADS-U @ VFY-UNREADS p STR:LEN BYTE-COPY
   p STR:LEN VFY-UNREADS-U +!
   VFY-LF VFY-UNREADS-U @ VFY-UNREADS c!
   1 VFY-UNREADS-U +! ;


\ ANSWER when the line A U is TAG alone, or TAG, a space and TARGET, which is
\ kept in VFY-UNREADS; VFY-NONE for any other line.
: VFY-TARGET-ANSWER ( str str n -- n )
   {: s:str tag:str answer:n :}
   s tag STR:STARTS-WITH? 0= if VFY-NONE exit then
   s STR:LEN tag STR:LEN = if answer exit then
   s STR:DATA tag STR:LEN + c@ $20 <> if VFY-NONE exit then
   s STR:DATA tag STR:LEN + 1+ s STR:LEN tag STR:LEN - 1- >str VFY-UNREAD+
   answer ;


\ The answer the final line from AT to END in VFY-OUT gives, its line feed
\ excluded.
: VFY-ANSWER-AT ( n n -- n ) {: at:n end:n :}
   at VFY-OUT end at - >str {: s:str :}
   s s" check-verify: verified" STR:= if VFY-VERIFIED exit then
   s s" check-verify: rejected" STR:= if VFY-REJECTED exit then
   s s" check-verify: full" STR:= if VFY-FULL exit then
   s s" check-verify: deferred" STR:= if VFY-DEFERRED exit then
   s s" check-verify: stopped" STR:= if VFY-STOPPED exit then
   s s" check-verify: held" STR:= if VFY-HELD exit then
   s s" check-verify: missing" VFY-MISSING VFY-TARGET-ANSWER {: m:n :}
   m VFY-NONE <> if m exit then
   s s" check-verify: unread" VFY-UNREAD VFY-TARGET-ANSWER ;


: VFY-LINE-START ( n -- n )
   begin dup 0 > while
      dup 1- VFY-OUT c@ VFY-LF = if exit then
      1-
   repeat ;


\ Keep the records in the child's OUTU bytes and the answer that ends them,
\ the answer out of VFY-OUT; a cut line is dropped.
: VFY-TAKE ( n -- )
   {: outu:n :}
   outu VFY-LINE-START {: end:n :}
   end VFY-OUT-U !
   end 0= if exit then
   end 1- VFY-LINE-START {: at:n :}
   at end 1- VFY-ANSWER-AT VFY-ANSWER !
   VFY-ANSWER @ VFY-NONE <> if at VFY-OUT-U ! then ;


: VFY-REC+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-REC-U @ s STR:LEN + VFY-REC-RESERVE
   s STR:DATA VFY-REC-U @ VFY-REC s STR:LEN BYTE-COPY
   VFY-REC-U @ s STR:LEN + VFY-REC-U ! ;


: VFY-DEFS+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-DEFS-U @ s STR:LEN + VFY-DEFS-RESERVE
   s STR:DATA VFY-DEFS-U @ VFY-DEFS s STR:LEN BYTE-COPY
   VFY-DEFS-U @ s STR:LEN + VFY-DEFS-U ! ;


: VFY-DEF-LINE ( n n -- )
   {: at:n end:n :}
   at VFY-DEFINITION$ STR:LEN +
   {: obj:n :}
   obj VFY-OUT end obj - >str VFY-DEFS+
   s\" \n" VFY-DEFS+ ;


: VFY-FILES+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-FILES-U @ s STR:LEN + VFY-FILES-RESERVE
   s STR:DATA VFY-FILES-U @ VFY-FILES s STR:LEN BYTE-COPY
   VFY-FILES-U @ s STR:LEN + VFY-FILES-U ! ;


: VFY-FILE-LINE ( n n -- )
   {: at:n end:n :}
   at VFY-FILE$ STR:LEN +
   {: obj:n :}
   obj VFY-OUT end obj - >str VFY-FILES+
   s\" \n" VFY-FILES+ ;


: VFY-USES+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-USES-U @ s STR:LEN + VFY-USES-RESERVE
   s STR:DATA VFY-USES-U @ VFY-USES s STR:LEN BYTE-COPY
   VFY-USES-U @ s STR:LEN + VFY-USES-U ! ;


: VFY-USE-LINE ( n n -- )
   {: at:n end:n :}
   at VFY-USE$ STR:LEN +
   {: obj:n :}
   obj VFY-OUT end obj - >str VFY-USES+
   s\" \n" VFY-USES+ ;


: VFY-LOADS+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-LOADS-U @ s STR:LEN + VFY-LOADS-RESERVE
   s STR:DATA VFY-LOADS-U @ VFY-LOADS s STR:LEN BYTE-COPY
   VFY-LOADS-U @ s STR:LEN + VFY-LOADS-U ! ;


: VFY-LOAD-LINE ( n n -- )
   {: at:n end:n :}
   at VFY-LOAD$ STR:LEN +
   {: obj:n :}
   obj VFY-OUT end obj - >str VFY-LOADS+
   s\" \n" VFY-LOADS+ ;


: VFY-CANDS+ ( str -- )
   {: s:str :}
   s STR:LEN 0= if exit then
   VFY-CANDS-U @ s STR:LEN + VFY-CANDS-RESERVE
   s STR:DATA VFY-CANDS-U @ VFY-CANDS s STR:LEN BYTE-COPY
   VFY-CANDS-U @ s STR:LEN + VFY-CANDS-U ! ;


: VFY-CAND-LINE ( n n -- )
   {: at:n end:n :}
   at VFY-CAND$ STR:LEN +
   {: obj:n :}
   obj VFY-OUT end obj - >str VFY-CANDS+
   s\" \n" VFY-CANDS+ ;

: VFY-INDEX-LINE ( n n -- )
   {: at:n end:n :}
   at VFY-INDEX$ STR:LEN + {: obj:n :}
   end obj - VFY-INDEX-U @ + VFY-INDEX-RESERVE
   obj VFY-OUT VFY-INDEX-U @ VFY-INDEX end obj - BYTE-COPY
   end obj - VFY-INDEX-U +!
   VFY-INDEX-U @ 1+ VFY-INDEX-RESERVE
   VFY-LF VFY-INDEX-U @ VFY-INDEX c!
   1 VFY-INDEX-U +! ;


: VFY-LINE-END ( n -- n )
   begin
      dup VFY-OUT-U @ < if dup VFY-OUT c@ VFY-LF <> else false then
   while 1+ repeat ;


\ The line of VFY-OUT that starts at AT, to the buffer its tag names, a record
\ to VFY-REC: where the next line starts.
: VFY-REC-LINE ( n -- n )
   {: at:n :}
   at VFY-LINE-END
   {: end:n :}
   at VFY-OUT end at - >str {: line:str :}
   line VFY-FILE$ STR:STARTS-WITH? if
      at end VFY-FILE-LINE
      end 1+ exit
   then
   line VFY-DEFINITION$ STR:STARTS-WITH? if
      at end VFY-DEF-LINE
      end 1+ exit
   then
   line VFY-USE$ STR:STARTS-WITH? if
      at end VFY-USE-LINE
      end 1+ exit
   then
   line VFY-LOAD$ STR:STARTS-WITH? if
      at end VFY-LOAD-LINE
      end 1+ exit
   then
   line VFY-CAND$ STR:STARTS-WITH? if
      at end VFY-CAND-LINE
      end 1+ exit
   then
   line VFY-INDEX$ STR:STARTS-WITH? if
      at end VFY-INDEX-LINE
      end 1+ exit
   then
   line VFY-REC+
   s\" \n" VFY-REC+
   end 1+ ;


\ VFY-OUT's records alone, each tagged line moved to its buffer. The pre-pass
\ writes records alone.
: VFY-RECORDS ( -- )
   VFY-PREPASS @ if exit then
   VFY-OUT-U @ 0= if exit then
   0 VFY-REC-U !
   0 begin dup VFY-OUT-U @ < while VFY-REC-LINE repeat drop
   VFY-REC-U @ VFY-OUT-RESERVE
   \ Tagged lines alone leave no record, and VFY-REC no storage to copy.
   VFY-REC-U @ 0<> if 0 VFY-REC 0 VFY-OUT VFY-REC-U @ BYTE-COPY then
   VFY-REC-U @ VFY-OUT-U ! ;


\ How the child ended. More stderr than the capture holds kills it, and its
\ E-PROC-STDERR-CAPACITY is thrown on once what was captured is kept. The
\ executable is resolved before the capture, so a throw from the engine's
\ resolver is the resolver's, never read as the child's overflow.
: VFY-RUN ( -- PROCESS:ending )
   VFY-EXE!
   [: VFY-CAPTURE ;] catch {: rc:n :}
   rc 0<> rc E-PROC-STDERR-CAPACITY <> and if rc throw then
   PROCESS:CAPTURE-ENDING@ {: outu:len erru:len o :}
   erru LEN>N VFY-LOG-U !
   outu LEN>N VFY-TAKE
   VFY-RECORDS
   rc 0<> if rc throw then
   o ;


: VFY-VERDICT ( PROCESS:ending -- verdict ) {: o :}
   o VFY-CLEAN-EXIT? if
      VFY-ANSWER @ VFY-VERIFIED = if LSP--CHECK-VERDICT:VERIFIED exit then
      VFY-ANSWER @ VFY-REJECTED = if LSP--CHECK-VERDICT:REJECTED exit then
      VFY-ANSWER @ VFY-MISSING = if LSP--CHECK-VERDICT:REJECTED exit then
      VFY-ANSWER @ VFY-UNREAD = if LSP--CHECK-VERDICT:REJECTED exit then
      VFY-ANSWER @ VFY-FULL = if LSP--CHECK-VERDICT:REJECTED exit then
      VFY-ANSWER @ VFY-DEFERRED = if LSP--CHECK-VERDICT:DEFERRED exit then
      VFY-ANSWER @ VFY-STOPPED = if LSP--CHECK-VERDICT:DEFERRED exit then
      VFY-ANSWER @ VFY-HELD = if LSP--CHECK-VERDICT:HELD exit then
   then
   o LSP--CHECK-VERDICT:INCOMPLETE ;


: VFY-PREVERDICT ( PROCESS:ending -- result<n,PROCESS:ending> ) {: o :}
   o VFY-CLEAN-EXIT? if
      VFY-ANSWER @ VFY-VERIFIED = if 0 RESULT:OK exit then
      VFY-ANSWER @ VFY-REJECTED = if EXIT-STATUS:REJECTED RESULT:OK exit then
      VFY-ANSWER @ VFY-MISSING = if EXIT-STATUS:REJECTED RESULT:OK exit then
      VFY-ANSWER @ VFY-UNREAD = if EXIT-STATUS:IOERR RESULT:OK exit then
      VFY-ANSWER @ VFY-FULL = if EXIT-STATUS:FULL RESULT:OK exit then
   then
   o RESULT:ERR ;


\ ---- the engine's own check ----------------------------------------------------

\ The check of the frames in VFY-IN: the lines it wrote on standard output, in
\ VFY-OUT, and how it ended. Its standard error is the program's own text.
: CHECK-RUN ( -- PROCESS:ending )
   CHK-ENGINE$ PROCESS:NEW
   s" --check" PROCESS:ARG  s" --json" PROCESS:ARG  s" --overlay" PROCESS:ARG
   VFY-PATH$ PROCESS:ARG
   0 VFY-IN VFY-IN-U @ SPAN:MAKE PROCESS-STDIO:PIPE
   [: VFY-OUT+ ;] PROCESS-STDIO:SINK
   PROCESS-STDIO:NULL
   VFY-DEADLINE @ PROCESS:RUN-BOUNDED
   nip nip ;

\ The line's JSON object, if it is one.
: OBJECT-OF ( str -- option<JSON:value> )
   [: JSON:PARSE ;] catch {: v code:n :}
   code 0<> if
      code JSON:INPUT-FAULT? 0= if code throw then
      OPTION:NONE exit
   then
   v JSON:OBJECT? if v OPTION:SOME else OPTION:NONE then ;

\ The path of a load line that read nothing: the check is worth repeating once a
\ file is there.
: UNREAD-LOAD ( JSON:value -- )
   s" path" JSON:FIND MATCH option
      none OF ENDOF
      some OF [: VFY-UNREAD+ ;] JSON:WITH-STRING ENDOF
   ;MATCH ;

: CHECK-LOAD ( str -- )
   {: line:str :}
   line JSON:PARSE {: v :}
   v s" outcome" s" missing" JSON:MEMBER=  v s" outcome" s" unread" JSON:MEMBER=  or
   if v UNREAD-LOAD exit then
   line VFY-LOADS+ s\" \n" VFY-LOADS+ ;

\ Whether the check wrote the subject's `file` line, this one among them.
: CHECK-FILE ( str -- ) {: line:str :}
   VFY-READ @ if exit then
   line JSON:PARSE s" file" VFY-PATH$ JSON:MEMBER= VFY-READ ! ;

\ The last record of a check that rejected counts its rejections, and is no
\ rejection of its own unless the program kept them from the check.
: CHECK-RECORD ( str JSON:value -- )
   {: line:str v :}
   v s" code" s" E-CHECK-REJECTED" JSON:MEMBER=  VFY-ERROR @ and if exit then
   v s" code" s" E-CHECK-STOPPED" JSON:MEMBER=  v s" code" s" W-CHECK-ENDED" JSON:MEMBER=  or
   if true VFY-STOP ! else
      v s" severity" s" error" JSON:MEMBER= if true VFY-ERROR ! then
   then
   line VFY-REC+ s\" \n" VFY-REC+ ;

\ The check's line to the buffer of its fact, or a record to VFY-REC.
: CHECK-LINE ( str -- )
   {: line:str :}
   line s\" {\"fact\":\"definition\"," STR:STARTS-WITH? if line VFY-DEFS+ s\" \n" VFY-DEFS+ exit then
   line s\" {\"fact\":\"use\"," STR:STARTS-WITH? if line VFY-USES+ s\" \n" VFY-USES+ exit then
   line s\" {\"fact\":\"file\"," STR:STARTS-WITH? if line VFY-FILES+ s\" \n" VFY-FILES+  line CHECK-FILE exit then
   line s\" {\"fact\":\"load\"," STR:STARTS-WITH? if line CHECK-LOAD exit then
   line OBJECT-OF MATCH option
      none OF ENDOF
      some OF line swap CHECK-RECORD ENDOF
   ;MATCH ;

\ Whether the line from AT to END is a fact with no line feed: the check was
\ ended while it wrote it.
: CUT-FACT? ( n n -- bool )
   {: at:n end:n :}
   end VFY-OUT-U @ < if false exit then
   at VFY-OUT end at - >str s\" {\"fact\":" STR:STARTS-WITH? ;

\ VFY-OUT's records alone, every other line in its buffer.
: CHECK-SORT ( -- )
   0 VFY-REC-U !
   0 begin dup VFY-OUT-U @ < while
      {: at:n :}
      at VFY-LINE-END {: end:n :}
      at end CUT-FACT? 0= if at VFY-OUT end at - >str CHECK-LINE then
      end 1+
   repeat drop
   VFY-REC-U @ VFY-OUT-U !
   VFY-REC-U @ 0<> if 0 VFY-REC 0 VFY-OUT VFY-REC-U @ BYTE-COPY then ;

\ The verdict of a check that exited with this status, by its lines: a program
\ read to its end may end itself with any status, as a tool whose `die` is its
\ usage line does.
: CHECK-EXITED ( n -- verdict )
   {: rc:n :}
   VFY-ERROR @ if LSP--CHECK-VERDICT:REJECTED exit then
   VFY-STOP @ if LSP--CHECK-VERDICT:DEFERRED exit then
   VFY-READ @ if LSP--CHECK-VERDICT:VERIFIED exit then
   rc PROCESS-ENDING:EXITED LSP--CHECK-VERDICT:INCOMPLETE ;

: CHECK-VERDICT ( PROCESS:ending -- verdict )
   {: o :}
   o PROCESS:ENDING>DEADLINE-RC RC>N VFY-STATUS !
   o MATCH PROCESS:ending
      exited OF CHECK-EXITED ENDOF
      signaled OF PROCESS-ENDING:SIGNALED LSP--CHECK-VERDICT:INCOMPLETE ENDOF
      timeout OF PROCESS-ENDING:TIMEOUT LSP--CHECK-VERDICT:INCOMPLETE ENDOF
   ;MATCH ;

: CHECK-BYTES ( str str [ [ str str -- ] -- ] ms -- verdict )
   {: src:str path:str open deadline :}
   path VFY-PATH!
   VFY-PATH$ REQUIRE-REG:ENGINE-PROVIDES? if LSP--CHECK-VERDICT:ENGINE-PROVIDED exit then
   VFY-PATH$ src VFY-OPEN+
   [: VFY-OPEN+ ;] open execute
   deadline VFY-DEADLINE !
   CHECK-RUN CHECK-SORT CHECK-VERDICT ;

\ ---- the verifier child ---------------------------------------------------------

\ The child's check of the bytes, once VFY-RESET has run and the cursor or the
\ tail is set.
: VFY-BYTES ( str str [ [ str str -- ] -- ] ms -- verdict )
   {: src:str path:str open deadline :}
   path VFY-PATH!
   VFY-INDEX? @ 0= if
      VFY-PATH$ REQUIRE-REG:ENGINE-PROVIDES? if LSP--CHECK-VERDICT:ENGINE-PROVIDED exit then
   then
   src STR:DATA CHK-BYTES-A !
   src STR:LEN CHK-BYTES-U !
   open VFY-IN!
   deadline VFY-DEADLINE !
   VFY-RUN VFY-VERDICT ;

public

\ The records of the last VERIFY-BYTES or PREVERIFY-BYTES: a JSON object per
\ line (docs/forth.md "Files"), or prose records when the call's JSON is false.
\ A packet names the subject PATH's canonical absolute path, LABEL after
\ PREVERIFY-BYTES, and counts positions in the bytes, a dependency its file and
\ counts there. A stop's record is the last. Every VERIFY-*$
\ holds until the next call.
: VERIFY-OUT$ ( -- str )
   VFY-OUT-U @ 0= if s" " exit then
   0 VFY-OUT VFY-OUT-U @ >str ;

\ What the verifier child of the last VERIFY-BYTES or PREVERIFY-BYTES wrote on
\ standard error; empty after a check.
: VERIFY-LOG$ ( -- str )
   VFY-LOG-U @ 0= if s" " exit then
   0 VFY-LOG VFY-LOG-U @ >str ;

\ The definitions the last VERIFY-BYTES retained, one JSON object per line, in
\ the order they were read.
: VERIFY-DEFS$ ( -- str )
   VFY-DEFS-U @ 0= if s" " exit then
   0 VFY-DEFS VFY-DEFS-U @ >str ;

\ The file visits the last VERIFY-BYTES read, one JSON object per visit, in
\ acquisition order.
: VERIFY-FILES$ ( -- str )
   VFY-FILES-U @ 0= if s" " exit then
   0 VFY-FILES VFY-FILES-U @ >str ;

\ The uses the last VERIFY-BYTES's subject bound to source targets or identified
\ as engine primitives, and for VERIFY-BYTES-OF those of its tail in the files
\ the subject loads, one JSON object per line, in the order the checker
\ published them.
: VERIFY-USES$ ( -- str )
   VFY-USES-U @ 0= if s" " exit then
   0 VFY-USES VFY-USES-U @ >str ;

\ The loader acts that reached a file, one JSON object per line, in the order
\ they were read: of every file the last VERIFY-BYTES read, each naming the one
\ it stands `in`; from the child, the subject's alone, which name none; none for
\ PREVERIFY-BYTES.
: VERIFY-LOADS$ ( -- str )
   VFY-LOADS-U @ 0= if s" " exit then
   0 VFY-LOADS VFY-LOADS-U @ >str ;

\ The spellings the last VERIFY-BYTES-AT's cursor offered, one JSON object per
\ line, in the order the checker offered them; none for VERIFY-BYTES.
: VERIFY-CANDIDATES$ ( -- str )
   VFY-CANDS-U @ 0= if s" " exit then
   0 VFY-CANDS VFY-CANDS-U @ >str ;

\ Surviving declarations from a standalone scan of the last INDEX-BYTES,
\ one JSON object per line. The caller uses them only after a complete child.
: VERIFY-INDEX$ ( -- str )
   VFY-INDEX-U @ 0= if s" " exit then
   0 VFY-INDEX VFY-INDEX-U @ >str ;

\ Check the bytes as the file at PATH, the process given DEADLINE, with the
\ documents open that OPEN gives: OPEN is given a word taking an open
\ document's canonical path and text, and calls it once for each. The records
\ are packets when JSON is true; when false they are prose, from the child. A
\ rejection that ends the load ends VERIFY-OUT$, after every record made before
\ it, and VERIFY-STATUS says with what status; VERIFY-UNREAD$ names each file
\ a loader word looked for that is not there or cannot be read. An empty
\ PATH is E-FS-PATH; an engine src/lib/engine-candidate.f rejects (E-FS-OPEN)
\ or a failed spawn throws as well. The records are kept whole; more than
\ 256 KiB of the child's stderr is E-PROC-STDERR-CAPACITY, VERIFY-OUT$ then
\ holding every complete record received before it.
: VERIFY-BYTES ( str str [ [ str str -- ] -- ] ms bool -- verdict )
   {: src:str path:str open deadline json:bool :}
   VFY-RESET
   json if src path open deadline CHECK-BYTES exit then
   false VFY-JSON !
   src path open deadline VFY-BYTES ;

\ VERIFY-BYTES with packets; at a byte AT of the bytes, no less than 0, the
\ child checks them and offers as well the spellings that would bind there,
\ VERIFY-CANDIDATES$.
: VERIFY-BYTES-AT ( str str n [ [ str str -- ] -- ] ms -- verdict )
   {: src:str path:str at:n open deadline :}
   VFY-RESET
   at 0 < if src path open deadline CHECK-BYTES exit then
   at VFY-AT !
   src path open deadline VFY-BYTES ;

\ Scan current source in the verifier child. It bypasses the engine-provided
\ path skip only for this mode; incomplete children have no usable index.
: INDEX-BYTES ( str str ms -- verdict )
   {: src:str path:str deadline :}
   VFY-RESET
   true VFY-INDEX? !
   src path [: drop ;] deadline VFY-BYTES ;

\ The child's check of the bytes, VERIFY-USES$ holding as well every use the
\ check binds to a located declaration in a file other than the subject when the declaration's
\ canonical tail is TAIL, byte for byte: a use of the word wherever the
\ composition reads it. An empty TAIL names no word.
: VERIFY-BYTES-OF ( str str str [ [ str str -- ] -- ] ms -- verdict )
   {: src:str path:str tail:str open deadline :}
   VFY-RESET
   tail STR:DATA VFY-OF-A !
   tail STR:LEN VFY-OF-U !
   src path open deadline VFY-BYTES ;


private

\ The framed verifier keeps input offsets, since VFY-IN can move as subjects
\ are added. Each frame records its path and source.
4 constant VFY-BATCH-CELLS
0 constant B-PATH
1 constant B-PATH-U
2 constant B-SRC
3 constant B-SRC-U
DYNAMIC-BUFFER VFY-BATCH-META n
DYNAMIC-BUFFER VFY-BATCH-OUT u8
DYNAMIC-BUFFER VFY-BATCH-TAIL u8
variable VFY-BATCH-N
TYPED-VARIABLE VFY-REF-BATCH bool
variable VFY-BATCH-OUT-U
variable VFY-BATCH-POS
variable VFY-BATCH-BROKEN
variable VFY-BATCH-COMPLETE
TYPED-VARIABLE VFY-BATCH-OUTCOME PROCESS:ending

: BATCH@ ( n n -- n )  swap VFY-BATCH-CELLS * + VFY-BATCH-META @ ;
: BATCH! ( n n n -- )  swap VFY-BATCH-CELLS * + VFY-BATCH-META ! ;

: VFY-BATCH-ADD ( str str [ [ str str -- ] -- ] -- )
   {: src:str path:str open :}
   path VFY-PATH!
   VFY-BATCH-N @ {: k:n :}
   k 1+ VFY-BATCH-CELLS * VFY-BATCH-META-RESERVE
   SB-RESET VFY-PATH-U @ FMT:SB-U s"  " SB-APPEND
   src STR:LEN FMT:SB-U s\" \n" SB-APPEND SB$ VFY-IN+
   VFY-IN-U @ k B-PATH BATCH!
   VFY-PATH-U @ k B-PATH-U BATCH!
   VFY-PATH$ VFY-IN+
   VFY-IN-U @ k B-SRC BATCH!
   src STR:LEN k B-SRC-U BATCH!
   src VFY-IN+
   [: VFY-OPEN+ ;] open execute
   s\" \n" VFY-IN+
   k 1+ VFY-BATCH-N ! ;

: VFY-BATCH-ARGV ( -- )
   PROC-ARGV-ENV-RESET
   VFY-LOAD-ARGS
   s" --" CHK-ARG+
   VFY-REF-BATCH @ if s" --batch-ref" else s" --batch" then CHK-ARG+
   VFY-OF-A @ VFY-OF-U @ >str CHK-ARG+
   PROC-ENV-INHERIT-MISSING ;

: VFY-BATCH-ROOM ( n -- ^u8 )
   VFY-BATCH-OUT-RESERVE 0 VFY-BATCH-OUT ;

: VFY-BATCH-CAPTURE ( -- )
   VFY-BATCH-ARGV
   VFY-ERR-CAP VFY-BATCH-N @ * {: errcap:n :}
   errcap VFY-LOG-RESERVE
   VFY-EXE$ 0 VFY-IN VFY-IN-U @ >str
   [: VFY-BATCH-ROOM ;] 0 VFY-LOG errcap >LEN
   VFY-DEADLINE @ RUN-ARGV-ENV-STDIN-GROWING-CAPTURE-OUTCOME
   PROCESS:ENDING>DEADLINE-RC drop 2drop ;

: VFY-BATCH-RESET-RESULT ( -- )
   0 VFY-OUT-U ! 0 VFY-DEFS-U ! 0 VFY-FILES-U !
   0 VFY-USES-U ! 0 VFY-LOADS-U ! 0 VFY-CANDS-U !
   VFY-NONE VFY-ANSWER !
   0 VFY-UNREADS-U ! ;

: VFY-BATCH-SUBJECT ( n -- )
   {: k:n :}
   k B-PATH BATCH@ VFY-IN k B-PATH-U BATCH@ >str VFY-PATH!
   k B-SRC BATCH@ VFY-IN CHK-BYTES-A !
   k B-SRC-U BATCH@ CHK-BYTES-U ! ;

: VFY-BATCH-MARK$ ( n -- str )
   SB-RESET s" check-verify: batch-end " SB-APPEND
   FMT:SB-U s\" \n" SB-APPEND SB$ ;

\ The first complete marker from the current cursor, or -1 if the child did
\ not finish that frame. The marker cannot be part of a JSON packet.
: VFY-BATCH-MARK ( n -- n )
   {: k:n :}
   VFY-BATCH-POS @ {: at:n :}
   at VFY-BATCH-OUT VFY-BATCH-OUT-U @ at - >str
   k VFY-BATCH-MARK$ STR:FIND-SUB
   MATCH option
      some OF IDX>N at + ENDOF
      none OF -1 ENDOF
   ;MATCH ;

: VFY-BATCH-RESULT ( n -- verdict )
   {: k:n :}
   k VFY-BATCH-N @ >= if E-TBL-BOUNDS throw then
   VFY-BATCH-RESET-RESULT
   k VFY-BATCH-SUBJECT
   false VFY-BATCH-COMPLETE !
   VFY-BATCH-BROKEN @ if
      VFY-PATH$ REQUIRE-REG:ENGINE-PROVIDES? if LSP--CHECK-VERDICT:ENGINE-PROVIDED exit then
      VFY-BATCH-OUTCOME @ VFY-VERDICT exit
   then
   k VFY-BATCH-MARK {: end:n :}
   end 0 >= if
      VFY-BATCH-POS @ {: at:n :}
      end at - {: u:n :}
      u VFY-OUT-RESERVE
      at VFY-BATCH-OUT 0 VFY-OUT u BYTE-COPY
      u VFY-TAKE
      VFY-ANSWER @ VFY-NONE = if true VFY-BATCH-BROKEN ! then
      VFY-RECORDS
      VFY-BATCH-BROKEN @ 0= VFY-BATCH-OUTCOME @ VFY-CLEAN-EXIT? and if
         true VFY-BATCH-COMPLETE !
      then
      end k VFY-BATCH-MARK$ STR:LEN + VFY-BATCH-POS !
      k VFY-BATCH-N @ 1- = VFY-BATCH-POS @ VFY-BATCH-OUT-U @ <> and
      if true VFY-BATCH-BROKEN ! false VFY-BATCH-COMPLETE ! then
   else true VFY-BATCH-BROKEN ! then
   VFY-PATH$ REQUIRE-REG:ENGINE-PROVIDES? if LSP--CHECK-VERDICT:ENGINE-PROVIDED exit then
   VFY-BATCH-BROKEN @ if VFY-NONE VFY-ANSWER ! then
   VFY-BATCH-OUTCOME @ VFY-VERDICT ;

\ A lane: its snapshot's place in VFY-LANE-IN and VFY-LANE-META, its subjects,
\ the child's captures, the tail it names, its task while started.
STRUCTURE vfy-lane DERIVE addr
   FIELD in-at n
   FIELD in-u n
   FIELD meta-at n
   FIELD n n
   FIELD out ^VEC:vector<u8>
   FIELD err ^VEC:vector<u8>
   FIELD of-at n
   FIELD of-u n
   FIELD ref bool
   FIELD code n
   FIELD task nullable<n>
   FIELD end PROCESS:ending
;STRUCTURE

TYPED-VARIABLE VFY-LANE-VEC nullable<VEC:vector<vfy-lane>> SCRATCH-ONLY
DYNAMIC-BUFFER VFY-LANE-IN u8
DYNAMIC-BUFFER VFY-LANE-META n
variable VFY-LANE-IN-TOP
variable VFY-LANE-META-TOP
create VFY-LANE-ENGINE PATH-CAP allot
variable VFY-LANE-ENGINE-U

\ The lanes, made when VFY-LANE-VEC holds none.
: VFY-LANES ( -- ^VEC:vector<vfy-lane> )
   VFY-LANE-VEC @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] vfy-lane VEC:NEW dup NULLABLE:SOME VFY-LANE-VEC !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: VFY-LANE ( n -- ^vfy-lane ) VFY-LANES swap VEC:AT ;

: VFY-LANES-CLEAR ( -- )
   VFY-LANES {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: l:^ :}
      l VFY-LANE-OUT @ VEC:DELETE
      l VFY-LANE-ERR @ VEC:DELETE
   loop
   v 0 VEC:RESIZE ;

: VFY-LANE-SAVE ( -- )
   s" 0 0" VFY-IN+ s\" \n" VFY-IN+
   VFY-LANES VEC:PUSH {: l:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES l VFY-LANE-OUT !
   HEAP:ALLOCATOR VEC:NEW-BYTES l VFY-LANE-ERR !
   VFY-BATCH-N @ l VFY-LANE-N !
   VFY-IN-U @ l VFY-LANE-IN-U !
   VFY-LANE-IN-TOP @ l VFY-LANE-IN-AT !
   VFY-LANE-IN-TOP @ VFY-IN-U @ + VFY-LANE-IN-RESERVE
   0 VFY-IN VFY-LANE-IN-TOP @ VFY-LANE-IN VFY-IN-U @ BYTE-COPY
   VFY-LANE-IN-TOP @ VFY-IN-U @ + VFY-LANE-IN-TOP !
   VFY-LANE-IN-TOP @ l VFY-LANE-OF-AT !
   VFY-OF-U @ l VFY-LANE-OF-U !
   VFY-LANE-IN-TOP @ VFY-OF-U @ + VFY-LANE-IN-RESERVE
   VFY-OF-A @ VFY-LANE-IN-TOP @ VFY-LANE-IN VFY-OF-U @ BYTE-COPY
   VFY-LANE-IN-TOP @ VFY-OF-U @ + VFY-LANE-IN-TOP !
   VFY-REF-BATCH @ l VFY-LANE-REF !
   VFY-LANE-META-TOP @ l VFY-LANE-META-AT !
   VFY-LANE-META-TOP @ VFY-BATCH-N @ VFY-BATCH-CELLS * + VFY-LANE-META-RESERVE
   VFY-BATCH-N @ VFY-BATCH-CELLS * 0 ?do i VFY-BATCH-META @ VFY-LANE-META-TOP @ i + VFY-LANE-META ! loop
   VFY-LANE-META-TOP @ VFY-BATCH-N @ VFY-BATCH-CELLS * + VFY-LANE-META-TOP ! ;

: VFY-LANE-ARGS ( CMD:command ^vfy-lane -- CMD:command )
   {: l:^ :}
   s" --load" CMD:ARG+ VFY-CHILD$ CMD:ARG+
   s" --" CMD:ARG+
   l VFY-LANE-REF @ if s" --batch-ref" else s" --batch" then CMD:ARG+
   l VFY-LANE-OF-AT @ VFY-LANE-IN l VFY-LANE-OF-U @ >str CMD:ARG+ ;

\ Run the lane's child on its snapshot and copy both captures into the lane
\ before the scope releases them.
: VFY-LANE-RUN ( ^vfy-lane CMD:command -- CMD:command )
   swap {: l:^ :}
   l VFY-LANE-ARGS
   l VFY-LANE-IN-AT @ VFY-LANE-IN l VFY-LANE-IN-U @ >str CMD:IN!
   VFY-LANE-ENGINE VFY-LANE-ENGINE-U @ >str VFY-DEADLINE @ CMD:RUN-OUTCOME
   l VFY-LANE-END !
   CMD:OUT$ l VFY-LANE-OUT @ VEC:APPEND
   CMD:ERR$ l VFY-LANE-ERR @ VEC:APPEND ;

: VFY-LANE-CAPTURE ( ^vfy-lane -- ) [: VFY-LANE-RUN ;] CMD:WITH-COMMAND ;

: VFY-LANE-CAPTURE-KEEP ( ^vfy-lane -- ^vfy-lane ) dup VFY-LANE-CAPTURE ;

: VFY-LANE-WORK ( ^vfy-lane -- )
   {: l:^ :}
   l [: VFY-LANE-CAPTURE-KEEP ;] catch {: code:n :} drop
   code 0<> if code l VFY-LANE-CODE ! then
   0 TASK:RETURN ;

: VFY-LANE-ACTIVATE ( ^vfy-lane ^n -- ^vfy-lane ^n )
   {: l:^ t:^ :}
   l ['] VFY-LANE-WORK t TASK:ACTIVATE-WITH
   l t ;

\ The lane names its task only once the task runs, so a join never meets a
\ task that did not start.
: VFY-LANE-START ( ^vfy-lane -- )
   {: l:^ :}
   l VFY-LANE-N @ 0= if exit then
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   l t [: VFY-LANE-ACTIVATE ;] catch {: code:n :} drop drop
   code 0<> if t TASK:KILL t TASK:FREE code throw then
   t NULLABLE:SOME l VFY-LANE-TASK ! ;

: VFY-LANE-START-KEEP ( ^vfy-lane -- ^vfy-lane ) dup VFY-LANE-START ;

: VFY-LANE-REAP ( ^vfy-lane ^n -- )
   {: l:^ t:^ :}
   t TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF l VFY-LANE-CODE ! ENDOF
   ;MATCH
   NULLABLE:NONE l VFY-LANE-TASK !
   t TASK:FREE ;

: VFY-LANE-JOIN ( ^vfy-lane -- )
   {: l:^ :}
   l VFY-LANE-TASK @ MATCH nullable
      none OF ENDOF
      some OF l swap VFY-LANE-REAP ENDOF
   ;MATCH ;

: VFY-LANES-JOIN ( -- )
   VFY-LANES {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT VFY-LANE-JOIN loop ;

: VFY-LANE-RESTORE ( n -- )
   VFY-LANE {: l:^ :}
   VFY-RESET
   l VFY-LANE-N @ VFY-BATCH-N !
   l VFY-LANE-IN-U @ dup VFY-IN-U ! VFY-IN-RESERVE
   l VFY-LANE-IN-AT @ VFY-LANE-IN 0 VFY-IN VFY-IN-U @ BYTE-COPY
   VFY-BATCH-N @ VFY-BATCH-CELLS * VFY-BATCH-META-RESERVE
   VFY-BATCH-N @ VFY-BATCH-CELLS * 0 ?do l VFY-LANE-META-AT @ i + VFY-LANE-META @ i VFY-BATCH-META ! loop
   l VFY-LANE-OUT @ VEC:BYTES {: out:str :}
   out STR:LEN dup VFY-BATCH-OUT-U ! VFY-BATCH-OUT-RESERVE
   VFY-BATCH-OUT-U @ 0 > if
      out STR:DATA 0 VFY-BATCH-OUT VFY-BATCH-OUT-U @ BYTE-COPY
   then
   l VFY-LANE-ERR @ VEC:BYTES {: err:str :}
   err STR:LEN dup VFY-LOG-U ! VFY-LOG-RESERVE
   VFY-LOG-U @ 0 > if
      err STR:DATA 0 VFY-LOG VFY-LOG-U @ BYTE-COPY
   then
   l VFY-LANE-END @ VFY-BATCH-OUTCOME !
   0 VFY-BATCH-POS ! false VFY-BATCH-BROKEN ! ;

public

: VERIFY-BATCH-WAVE-BEGIN ( -- )
   0 VFY-LANE-IN-TOP !
   0 VFY-LANE-META-TOP !
   VFY-LANES-CLEAR
   VFY-EXE! VFY-EXE$ {: p:str :}
   p STR:DATA VFY-LANE-ENGINE p STR:LEN BYTE-COPY
   p STR:LEN VFY-LANE-ENGINE-U ! ;


\ A lane of the subjects added since VERIFY-BATCH-BEGIN, its index the lanes
\ before it.
: VERIFY-BATCH-WAVE-ADD ( -- ) VFY-LANE-SAVE ;

\ Every lane's child at once, each on a task of its own, joined before this
\ returns or throws.
: VERIFY-BATCH-WAVE-RUN ( ms -- )
   VFY-DEADLINE !
   VFY-LANES {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT [: VFY-LANE-START-KEEP ;] catch {: code:n :} drop
      code 0<> if VFY-LANES-JOIN code throw then
   loop
   VFY-LANES-JOIN ;

: VERIFY-BATCH-WAVE-LOAD ( n -- n )
   {: k:n :}
   k VFY-LANE-RESTORE
   k VFY-LANE VFY-LANE-CODE @ ;

\ Build a bounded set of independent checks for one tail, then consume their
\ results in add order. Each ADD receives the same open-document callback a
\ one-shot check would; each result exposes the usual VERIFY-* accessors.
: VERIFY-BATCH-BEGIN ( str -- )
   {: tail:str :}
   VFY-RESET
   false VFY-REF-BATCH !
   tail STR:LEN 1 max VFY-BATCH-TAIL-RESERVE
   tail STR:DATA 0 VFY-BATCH-TAIL tail STR:LEN BYTE-COPY
   0 VFY-BATCH-TAIL VFY-OF-A ! tail STR:LEN VFY-OF-U !
   0 VFY-BATCH-N ! ;

: VERIFY-REF-BATCH-BEGIN ( str -- )
   VERIFY-BATCH-BEGIN
   true VFY-REF-BATCH ! ;

: VERIFY-BATCH-ADD ( str str [ [ str str -- ] -- ] -- )
   VFY-BATCH-ADD ;

: VERIFY-BATCH-RUN ( ms -- )
   VFY-DEADLINE !
   s" 0 0" VFY-IN+ s\" \n" VFY-IN+
   VFY-EXE!
   [: VFY-BATCH-CAPTURE ;] catch {: rc:n :}
   rc 0<> rc E-PROC-STDERR-CAPACITY <> and if rc throw then
   PROCESS:CAPTURE-ENDING@ {: outu:len erru:len o :}
   outu LEN>N VFY-BATCH-OUT-U !
   erru LEN>N VFY-LOG-U !
   o VFY-BATCH-OUTCOME !
   0 VFY-BATCH-POS !
   false VFY-BATCH-BROKEN !
   rc 0<> if rc throw then ;

: VERIFY-BATCH-N ( -- n )  VFY-BATCH-N @ ;
: VERIFY-BATCH-RESULT ( n -- verdict )  VFY-BATCH-RESULT ;
\ An abnormal child makes every frame subject to independent retry.
: VERIFY-BATCH-CLEAN? ( -- bool )
   VFY-BATCH-OUTCOME @ VFY-CLEAN-EXIT? ;
: VERIFY-BATCH-COMPLETE? ( -- bool )  VFY-BATCH-COMPLETE @ ;

private

: VFY-PREPASS-RUN ( str str ms bool -- result<n,PROCESS:ending> )
   {: src:str path:str deadline json:bool :}
   json VFY-JSON !
   path VFY-PATH!
   true VFY-PREPASS !
   src STR:DATA CHK-BYTES-A !
   src STR:LEN CHK-BYTES-U !
   [: drop ;] VFY-IN!
   deadline VFY-DEADLINE !
   VFY-RUN VFY-PREVERDICT ;

public

\ The verifier child's second form, which resolves words as the run does,
\ its rejections packets when JSON is true and prose records when false: ok 0,
\ ok the code it stopped with, or err how a child with no answer ended.
: PREVERIFY-BYTES ( str str str ms bool -- result<n,PROCESS:ending> )
   {: src:str path:str label:str deadline json:bool :}
   VFY-RESET
   label STR:DATA VFY-LABEL-A !
   label STR:LEN VFY-LABEL-U !
   src path deadline json VFY-PREPASS-RUN ;

\ PREVERIFY-BYTES of entry text, which no label names.
: PREVERIFY-ENTRY ( str str ms bool -- result<n,PROCESS:ending> )
   {: src:str path:str deadline json:bool :}
   VFY-RESET
   true VFY-ENTRY !
   src path deadline json VFY-PREPASS-RUN ;

\ The exit status of the last VERIFY-BYTES's check, 128 and the signal for one a
\ signal ended, 124 for one its deadline ended; of a child's check what it failed
\ with: 70 rejected or a source missing, 74 one unreadable, 90 a fixed space
\ filled, 1 a stop, else 0.
: VERIFY-STATUS ( -- n )
   VFY-STATUS @ 0 >= if VFY-STATUS @ exit then
   VFY-ANSWER @ VFY-STOPPED = if EXIT-STATUS:FAILURE exit then
   VFY-ANSWER @ VFY-UNREAD = if EXIT-STATUS:IOERR exit then
   VFY-ANSWER @ VFY-FULL = if EXIT-STATUS:FULL exit then
   VFY-ANSWER @ VFY-REJECTED =  VFY-ANSWER @ VFY-MISSING =  or if EXIT-STATUS:REJECTED exit then
   0 ;

\ Each path at which a loader of the last verification looked for a file that is
\ not there or could not be read, in the order looked for, ended by LF; the
\ child's one, as it was resolved. The next verification replaces these bytes; a
\ consumer keeps its own copy.
: VERIFY-UNREAD$ ( -- str )
   VFY-UNREADS-U @ 0= if s" " exit then
   0 VFY-UNREADS VFY-UNREADS-U @ >str ;

;using
;package
