\ check-all-errors-core.f - the --all-errors checker core: checks sources as a
\ load runs them, in one checker scope and one multi-error session, and reports
\ every rejected definition and lexer defect, one record each through package
\ REJECTION, in its current mode (prose or JSON), to standard error or the file
\ STREAM! names. A run's records are captured by REJECTION, which grows its
\ capture to hold them, and handed to the report when the run ends.
\
\ A definition of a name its scope already held is rejected at the name, and
\ the scan goes on past it as past any rejected definition.
\
\ A rejection stops its definition or statement with EXIT-STATUS:REJECTED after
\ its record and the scan goes on at the next; any other code is thrown on. A
\ lexer defect, which runs to the end of its file, or a loader form discovery
\ rejects ends the scan where it lies, after every record before it.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-argv.f
require tools/lint/text.f
require src/lib/source-lex.f

\ VERIFY opens its own package, which a file required inside a package cannot,
\ so verify-source.f is required here at top level; every checker scope below
\ replays source through VERIFY.
\ A replayed `constant` gets VERIFY's `-- a` effect.
require src/habu/verify-source.f
require src/lib/fd.f
require src/habu/interpreter.f

package CHECK-ALL-ERRORS

private

variable CA-OUT-FD                      \ where the report goes
FD:STDERR FD>N CA-OUT-FD !
TYPED-VARIABLE CA-SRC-A ^u8
variable CA-SRC-U

TYPED-VARIABLE CA-FILE-A ^u8
variable CA-FILE-U
TYPED-VARIABLE CA-COMPOSE-PATH-A ^u8
variable CA-COMPOSE-PATH-U
TYPED-VARIABLE CA-COMPOSE-LABEL-A ^u8
variable CA-COMPOSE-LABEL-U
TYPED-VARIABLE CA-COMPOSE-ENTRY bool    \ the composed bytes are entry text

: CA-SRC-A@ ( -- ^u8 )
   CA-SRC-A @ ;

: CA-SRC-A! ( ^u8 -- )
   CA-SRC-A ! ;

: CA-FILE-A@ ( -- ^u8 )
   CA-FILE-A @ ;

: CA-FILE-A! ( ^u8 -- )
   CA-FILE-A ! ;

: CA-ERR ( str -- ) {: s:str :}
   s STR:LEN 0= IF exit THEN
   CA-OUT-FD @ s write s STR:LEN <> IF E-FS-IO throw THEN ;

\ Runs the action with the records it writes captured, then hands them to the
\ report; the capture ends on the throwing path too.
: CA-RECORDS ( [ -- ] -- ) {: q :}
   REJECTION:CAPTURE
   q catch {: rc:n :}
   REJECTION:BUFFER-OFF
   REJECTION:BUFFER$ CA-ERR
   rc 0 <> IF rc throw THEN ;

\ ---- the bytes of the file a record names ----------------------------------

: CA-SOURCE-BUF! ( str -- ) {: s:str :}
   s STR:LEN CA-SRC-U !
   s STR:DATA CA-SRC-A! ;

: CA-START ( str -- ) {: labels:str :}
   labels STR:LEN CA-FILE-U !
   labels STR:DATA CA-FILE-A! ;

: CA-WORD-END ( n -- n )                \ the byte past the source word at byte n
   begin dup CA-SRC-U @ < if CA-SRC-A@ over + c@ 32 > else false then while
      1+
   repeat ;

\ ---- records through REJECTION ----------------------------------------------

\ A record of this core places its token in the bytes read, as the file the
\ label names.
: CA-ARM ( -- )
   CA-FILE-A@ CA-FILE-U @ >str REJECTION:FILE!
   CA-SRC-A@ CA-SRC-U @ >str 1 1 0 REJECTION:SOURCE! ;

\ The token a lexer defect sits at, read out of the source at its own width: a
\ string's opener, the token a primitive entry's rule rejects, or empty at
\ the source's end.
: CA-LEX-TOKEN$ ( -- str )
   LINT-LEX:ERROR-BYTE@ {: at:n :}
   CA-SRC-A@ at +  at CA-WORD-END at - >str ;

: CA-LEX-ENTRY? ( -- bool )
   LINT-LEX:ERROR-KIND@ LINT-LEX:MALFORMED-REGISTRY = ;

\ A string defect gets the load's record, a malformed primitive entry its own
\ code and help: a caller told to close a string would look for a quote that is
\ not there.
: CA-LEX-RECORD ( -- )
   CA-ARM
   CA-LEX-ENTRY? IF
      CA-LEX-TOKEN$ LINT-LEX:ENTRY-LINE@ LINT-LEX:ENTRY-COL@ VERIFY:ENTRY-REJECT
   ELSE CA-LEX-TOKEN$ INTERPRETER:LITERAL-REJECT THEN
   REJECTION:KEEP
   REJECTION:SOURCE-OFF ;

\ The record of the bytes read when the lexer finds a defect in them; true when
\ it wrote one.
: CA-LEX ( -- bool )
   CA-SRC-A@ CA-SRC-U @ >str LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= IF false exit THEN
   CA-LEX-RECORD true ;

\ ---- a run ------------------------------------------------------------------

variable CA-COMPOSING                   \ the run is a composition

\ What the scan's end leaves to record: a clean scan's lexer defect.
: CA-STOPPED ( n -- ) {: rc:n :}
   rc 0= IF CA-LEX drop THEN ;

: CA-STATUS ( n n bool -- n ) {: rc:n rejects:n stopped:bool :}
   rc 0 <> IF rc exit THEN
   rejects 0 > IF EXIT-STATUS:REJECTED exit THEN
   stopped IF EXIT-STATUS:FAILURE exit THEN
   0 ;

: CA-CHECK-SOURCE ( -- )
   CA-SRC-A@ CA-SRC-U @ >str VERIFY:SOURCE-BUF-IN-SCOPE ;

: CA-CHECK-COMPOSE-VERIFY ( -- )
   CA-SRC-A@ CA-SRC-U @ >str
   CA-COMPOSE-PATH-A @ CA-COMPOSE-PATH-U @ >str
   CA-COMPOSE-ENTRY @ if VERIFY:SOURCE-COMPOSE-ENTRY-IN-SCOPE exit then
   CA-COMPOSE-LABEL-A @ CA-COMPOSE-LABEL-U @ >str
   VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;

: CA-CHECK-COMPOSE ( -- )
   CA-COMPOSE-PATH-A @ CA-COMPOSE-PATH-U @ >str SOURCE-ROOT:DIRNAME
   [: CA-CHECK-COMPOSE-VERIFY ;] SOURCE-ROOT:WITH ;

: CA-CHECK ( -- )
   CA-COMPOSING @ IF CA-CHECK-COMPOSE ELSE CA-CHECK-SOURCE THEN ;

\ The scan's records, captured from the first to the last; a stop other than a
\ rejection's is thrown on.
: CA-RUN-CAPTURED ( -- n )
   CA-FILE-A@ CA-FILE-U @ >str REJECTION:FILE!
   [: CA-CHECK ;] catch {: rc:n :}
   rc 0 <> rc EXIT-STATUS:REJECTED <> and IF rc throw THEN
   rc CA-STOPPED
   rc ;

variable CA-RC                          \ how the last run's check ended

\ REPORT is true when no run of the program follows to check what the check
\ leaves, so only then does a stop fail the run.
: CA-RUN-BODY ( bool -- ) {: report:bool :}
   report VERIFY:REPORT-DEFERRALS
   REJECTION:TALLY {: before:n :}
   [: CA-RUN-CAPTURED CA-RC ! ;] CA-RECORDS
   CA-RC @  REJECTION:TALLY before -  report VERIFY:STOPPED? and  CA-STATUS
   {: status:n :}
   status 0 <> IF status throw THEN ;

public

\ The report goes to file FD from here on.
: STREAM! ( fd -- ) FD>N CA-OUT-FD ! ;

\ Check what the given word checks in one checker scope and one multi-error
\ session, as a load runs it: a definition sees the clean definitions before
\ it and the declared signature of every definition rejected before it. The
\ checked sources are files, not a continuation of whatever package the caller
\ has open, so the scope opens at neutral top level, and closing it restores
\ the caller's package on the clean and the throwing path alike.
: SESSION ( [ -- ] -- ) {: q :}
   CHECK:MULTI-ERR-BEGIN
   [: q CHECK:SCOPED ;] catch {: rc:n :}
   CHECK:MULTI-ERR-END drop
   rc 0 <> IF rc throw THEN ;

private

: CA-RUN ( bool bool -- ) {: compose:bool report:bool :}
   compose CA-COMPOSING !
   [: report CA-RUN-BODY ;] SESSION ;

: CA-COMPOSE-AT ( str bool -- ) {: path:str entry:bool :}
   entry CA-COMPOSE-ENTRY !
   path STR:DATA CA-COMPOSE-PATH-A !  path STR:LEN CA-COMPOSE-PATH-U !
   CA-FILE-A@ CA-COMPOSE-LABEL-A !  CA-FILE-U @ CA-COMPOSE-LABEL-U ! ;

public

\ Check the given source bytes as the file at the given path, reporting them
\ under the given label: the composition verifies every file a top-level
\ loader statement loads where it stands, under its own path, in one session,
\ and rejects a loader form discovery rejects, or a file it cannot read, where
\ it meets it.
: COMPOSE-BUF ( str str str -- )
   {: src:str path:str label:str :}
   [: label CA-START
      src CA-SOURCE-BUF!
      path false CA-COMPOSE-AT
      true false CA-RUN ;] REJECTION:PRESERVE-LABEL ;

\ COMPOSE-BUF of entry text, whose records name REJECTION:NO-FILE$.
: COMPOSE-ENTRY ( str str -- )
   {: src:str path:str :}
   [: REJECTION:NO-FILE$ CA-START
      src CA-SOURCE-BUF!
      path true CA-COMPOSE-AT
      true false CA-RUN ;] REJECTION:PRESERVE-LABEL ;

\ Check the given source bytes under the given label as one unit: a loader
\ statement in them loads nothing, and a top-level token is not resolved.
: BUF ( str str -- ) {: labels:str srcs:str :}
   [: labels CA-START
      srcs CA-SOURCE-BUF!
      false true CA-RUN ;] REJECTION:PRESERVE-LABEL ;

;package
