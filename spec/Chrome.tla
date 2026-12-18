---------------------------- MODULE Chrome ----------------------------
\* One SEND's or EVENT's wait for Chrome's next whole message
\* (src/lib/browser/chrome.f): the WAITS table as NEXT steps it, with the
\* Chrome that writes onto the pipe and the time that passes meanwhile.
\* SEND and EVENT set the call's deadline and first; NEXT answers a whole
\* message at once, else runs one WAITS-STEP: in first GLANCE polls even at
\* a passed deadline, in polled LOOK answers late once it passed, before
\* polling; a ready line reads once (FILL), a quiet or late line moves to
\* out, where the call answers no message.
\*
\* Init holds whatever an earlier call left: whole messages in the inbox,
\* bytes unread in the pipe, a deadline already passed by a 0 ms limit or
\* by POST's write. Take is RECEIVE taking a message the call goes on past;
\* the call's own reply or event only ends it sooner. Fill is READY? then
\* one FILL, which may complete a message and leave bytes. Quiet needs a
\* passed deadline, as a poll answers not readable only when its time ran
\* out; in polled it is a poll begun just before the deadline. Chrome's
\* Write is unfair and unbounded, and Fill may leave bytes for ever: that is
\* a Chrome that keeps writing.
\*
\* Left out: a throw (a failed poll, FILL's end of file or error), which only
\* ends a call sooner, and TIME:FOREVER, which sets no deadline, so Ends
\* claims nothing of it. A read completes at most one message here; in the
\* code it completes finitely many, which Take consumes one by one.
\*
\* LateStops and LateEnds are TRUE for the code; each FALSE is a mutant.
CONSTANTS LateStops,  \* LOOK answers late once the deadline passed
          LateEnds    \* WAITS's late line moves to out

VARIABLES wait,   \* WAITS's state
          seen,   \* the input this step sensed; None on any other step
          inbox,  \* a whole message waits in the inbox
          pipe,   \* Chrome's bytes wait unread in the pipe
          late    \* the deadline has passed
vars == <<wait, seen, inbox, pipe, late>>

None == "none"
Waits == {"first", "polled", "out"}
Looks == {"ready", "quiet", "late"}

TypeOK == /\ wait \in Waits /\ seen \in Looks \cup {None}
          /\ inbox \in BOOLEAN /\ pipe \in BOOLEAN /\ late \in BOOLEAN

Init == /\ wait = "first" /\ seen = None
        /\ inbox \in BOOLEAN /\ pipe \in BOOLEAN /\ late \in BOOLEAN

Take == /\ wait # "out" /\ inbox
        /\ inbox' = FALSE /\ seen' = None
        /\ UNCHANGED <<wait, pipe, late>>

Fill  == /\ pipe /\ seen' = "ready" /\ wait' = "polled"
         /\ inbox' \in BOOLEAN /\ pipe' \in BOOLEAN /\ UNCHANGED late
Quiet == /\ ~pipe /\ late /\ seen' = "quiet" /\ wait' = "out"
         /\ UNCHANGED <<inbox, pipe, late>>
Stop  == /\ late /\ seen' = "late"
         /\ wait' = IF LateEnds THEN "out" ELSE "polled"
         /\ UNCHANGED <<inbox, pipe, late>>

Step == /\ ~inbox
        /\ \/ wait = "first" /\ (Fill \/ Quiet)
           \/ wait = "polled" /\ IF late /\ LateStops THEN Stop \/ Quiet
                                                     ELSE Fill \/ Quiet

Write == /\ wait # "out" /\ pipe' = TRUE /\ seen' = None
         /\ UNCHANGED <<wait, inbox, late>>
Tick  == /\ wait # "out" /\ ~late /\ late' = TRUE /\ seen' = None
         /\ UNCHANGED <<wait, inbox, pipe>>
Ended == wait = "out" /\ UNCHANGED vars

Next == Take \/ Step \/ Write \/ Tick \/ Ended
Spec == Init /\ [][Next]_vars /\ WF_vars(Take \/ Step) /\ WF_vars(Tick)

\* Every wait ends once time passes, whatever Chrome writes.
Ends == <>(wait = "out")
=============================================================================
