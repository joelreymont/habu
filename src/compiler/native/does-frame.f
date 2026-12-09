\ does-frame.f - the checker frame of one `create … does>` definer, from its
\ head's check to its publication, its withheld end or its rollback. The
\ native compiler sends each input; spec/DoesFrame.tla checks the table, and
\ an input the table does not take in a state ends the run. The clause input
\ carries the created effect the clause certified, which the frame holds until
\ publication or its withheld end gives it to the definer's own record.

require src/core/exit-status.f
require src/lib/fsm.f
require src/core/checker.f
require src/core/check-walk.f
require src/core/check-hook.f
require src/compiler/workspace.f

package DOES-FRAME

public

ENUM input DERIVE tag
   start head clause publish commit withheld fail ;ENUM

private

EXPORT CHECK:CHECKER-NATIVE-DOES-PUBLISH
EXPORT CHECK:DOES-PUBLISHED
EXPORT CHECK:DOES-HELD
EXPORT CHECK:RBF-PUSH
EXPORT CHECK:RBF-POP
EXPORT CHECK:RBF-FINALIZE
EXPORT CHECK:WRAP-CLEAR
EXPORT CHECK:REC-AT
EXPORT CHECK:REC-HOME-SYM
EXPORT CHECK:RECOVERY-RECORD-OF
EXPORT CHECK:CK-REC-NAME$
EXPORT CHECK:USIG-NEWEST

ENUM frame DERIVE tag idle open split finishing ;ENUM

\ The frame's state, as its tag, the definer's pending record and the created
\ effect its clause certified, an effect record's offset+1 or 0.
0 CWORK-VARIABLE CURRENT n
0 CWORK-VARIABLE IDX n
0 CWORK-VARIABLE EFF n

\ One move's input and the created effect it carries, 0 but for a clause's.
STRUCTURE arrival DERIVE addr
   FIELD input input
   FIELD effect n
;STRUCTURE
TYPED-VARIABLE ARRIVING arrival

: INPUT ( ^arrival -- input ) ARRIVAL-INPUT @ ;

: OUT-OF-TURN ( ^arrival -- )
   drop s" does> frame: an input out of turn" EXIT-STATUS:INTERNAL die ;

: OPEN-FRAME ( ^arrival -- )
   drop  ndict@ IDX !  RBF-PUSH ;

: KEEP-EFFECT ( ^arrival -- )
   ARRIVAL-EFFECT @ EFF ! ;

: ROLLBACK ( ^arrival -- )
   drop  0 EFF !  WRAP-CLEAR  RBF-POP ;

: DEFINER ( -- n ) IDX @ REC-AT REC-HOME-SYM ;

: GIVE-EFFECT ( n -- )
   EFF @ CHECKER-NATIVE-DOES-PUBLISH  0 EFF ! ;

: PUBLISH ( ^arrival -- )
   drop  DEFINER GIVE-EFFECT  IDX @ DOES-PUBLISHED ;

\ The definer's record stays as a recovery record and takes the clause's
\ created effect; it was never appended, so no facts text is written.
: KEEP ( ^arrival -- )
   drop  DEFINER {: sym:n :}
   IDX @ REC-AT CK-REC-NAME$ sym RECOVERY-RECORD-OF
   sym GIVE-EFFECT
   RBF-FINALIZE ;

: COMMIT ( ^arrival -- )
   drop  RBF-FINALIZE ;

FSM:DEFINE DOES-FRAME ( ^arrival ) frame input
   IN idle  INPUT
      start     OPEN-FRAME   >open
      head      OUT-OF-TURN  >idle
      clause    OUT-OF-TURN  >idle
      publish   OUT-OF-TURN  >idle
      commit    OUT-OF-TURN  >idle
      withheld  -            >idle
      fail      -            >idle
   IN open  INPUT
      start     OUT-OF-TURN  >open
      head      -            >split
      clause    OUT-OF-TURN  >open
      publish   OUT-OF-TURN  >open
      commit    OUT-OF-TURN  >open
      withheld  OUT-OF-TURN  >open
      fail      ROLLBACK     >idle
   IN split  INPUT
      start     OUT-OF-TURN  >split
      head      OUT-OF-TURN  >split
      clause    KEEP-EFFECT  >split
      publish   PUBLISH      >finishing
      commit    OUT-OF-TURN  >split
      withheld  KEEP         >idle
      fail      ROLLBACK     >idle
   IN finishing  INPUT
      start     OUT-OF-TURN  >finishing
      head      OUT-OF-TURN  >finishing
      clause    OUT-OF-TURN  >finishing
      publish   OUT-OF-TURN  >finishing
      commit    COMMIT       >idle
      withheld  OUT-OF-TURN  >finishing
      fail      OUT-OF-TURN  >finishing
;DEFINE

: HELD? ( frame -- bool )
   MATCH frame
      idle OF false ENDOF
      open OF true ENDOF
      split OF true ENDOF
      finishing OF false ENDOF
   ;MATCH ;

\ DOES-HELD is written only here, after the step: an action reads the state
\ the frame was in.
: ARRIVE ( n input -- ) {: e:n in:input :}
   in ARRIVING ARRIVAL-INPUT !  e ARRIVING ARRIVAL-EFFECT !
   ARRIVING  CURRENT @ FRAME-TAG> DOES-FRAME-STEP drop {: now:frame :}
   now FRAME-TAG CURRENT !  now HELD? DOES-HELD ! ;

public

\ An input that carries no created effect.
: MOVE ( input -- ) 0 swap ARRIVE ;

\ The clause input, with the created effect the clause certified.
: CLAUSE ( n -- ) construct input clause ARRIVE ;

\ True when the open or split frame's definer has an effect record at or past
\ store offset end; an idle frame names no definer.
: MADE? ( n -- bool )
   {: end:n :}
   DEFINER USIG-NEWEST {: rec1:n :}
   rec1 0<>  rec1 1- end >=  and ;

;package
