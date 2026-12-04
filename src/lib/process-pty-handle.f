\ process-pty-handle.f - linear PTY target authority, one record per child.
\
\ A pty-target record moves RESERVED -> LIVE -> DRAINING -> freed, or
\ RESERVED -> freed on a failed spawn (spec/PtyTarget.tla). RESERVE takes
\ the record from the heap and COMMIT fills it; TAKE-RAW begins its teardown,
\ and TEARDOWN-DONE or CANCEL frees it. The handle and teardown tokens carry
\ the record's address, so the LIVE and DRAINING words take only their state's
\ token; the order of the supervisor's words, not a token, keeps a reserved
\ record from a live one's words.
\ STORAGE CLASS. CALLER-OWNED: each record belongs to the holder of its
\ address while reserved, then of its token.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/error.f
require src/lib/prelude.f

package PROCESS-PTY

DEFLINEAR process-pty-handle
DEFLINEAR process-pty-teardown

\ A descriptor is -1 once its closer has taken it; `outer` is the scope this
\ target's scope nests in, null for none.
STRUCTURE pty-target DERIVE addr
   FIELD target pid
   FIELD master fd
   FIELD done fd
   FIELD watch fd
   FIELD gate fd
   FIELD outer ^pty-target
;STRUCTURE

HEAP TARGETS pty-target

LINEAR: >HANDLE ( ^pty-target -- process-pty-handle )
LINEAR: HANDLE> ( process-pty-handle -- ^pty-target )
LINEAR: >TEARDOWN ( ^pty-target -- process-pty-teardown )
LINEAR: TEARDOWN> ( process-pty-teardown -- ^pty-target )

: RESERVE ( -- ^pty-target )
   TARGETS-NEW ;

: CANCEL ( ^pty-target -- )
   TARGETS-RELEASE ;

: COMMIT ( ^pty-target pid fd fd fd fd -- )
   {: rec:^ target:pid master:fd done:fd watch:fd gate:fd :}
   target rec PTY-TARGET-TARGET !
   master rec PTY-TARGET-MASTER !
   done rec PTY-TARGET-DONE !
   watch rec PTY-TARGET-WATCH !
   gate rec PTY-TARGET-GATE ! ;

: HANDLE-REC ( process-pty-handle -- process-pty-handle ^pty-target )
   HANDLE> dup >HANDLE swap ;

: HANDLE-TARGET@ ( process-pty-handle -- process-pty-handle pid )
   HANDLE-REC PTY-TARGET-TARGET @ ;

: HANDLE-MASTER@ ( process-pty-handle -- process-pty-handle fd )
   HANDLE-REC PTY-TARGET-MASTER @ ;

: FD-TAKE ( ^fd -- fd ) {: cell:^ :}
   cell @ -1 >FD cell ! ;

: HANDLE-GATE-TAKE ( process-pty-handle -- process-pty-handle fd )
   HANDLE-REC PTY-TARGET-GATE FD-TAKE ;

\ Begin a live target's teardown from its record's address, which is all a
\ scope's cleanup holds.
: TAKE-RAW ( ^pty-target -- process-pty-teardown )
   >TEARDOWN ;

: TEARDOWN-REC ( process-pty-teardown -- process-pty-teardown ^pty-target )
   TEARDOWN> dup >TEARDOWN swap ;

: TEARDOWN-TARGET@ ( process-pty-teardown -- process-pty-teardown pid )
   TEARDOWN-REC PTY-TARGET-TARGET @ ;

: TEARDOWN-MASTER-TAKE ( process-pty-teardown -- process-pty-teardown fd )
   TEARDOWN-REC PTY-TARGET-MASTER FD-TAKE ;

: TEARDOWN-DONE-TAKE ( process-pty-teardown -- process-pty-teardown fd )
   TEARDOWN-REC PTY-TARGET-DONE FD-TAKE ;

: TEARDOWN-WATCH-TAKE ( process-pty-teardown -- process-pty-teardown fd )
   TEARDOWN-REC PTY-TARGET-WATCH FD-TAKE ;

: TEARDOWN-GATE-TAKE ( process-pty-teardown -- process-pty-teardown fd )
   TEARDOWN-REC PTY-TARGET-GATE FD-TAKE ;

: TEARDOWN-DONE ( process-pty-teardown -- )
   TEARDOWN> TARGETS-RELEASE ;

;package
