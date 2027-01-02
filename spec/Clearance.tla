------------------------------ MODULE Clearance ------------------------------
\* One CLEAR (src/lib/browser/clearance.f) with the Chrome it drives over
\* CHROME's pipe (src/lib/browser/chrome.f). CLEAR's side is the STAGES table
\* as MOVE steps it on each cue, the request records (req: known, sent, hops;
\* FIND-REQ) that WILL, SENT and ANSWER keep, DECIDE and SETTLED, and the
\* deadline set just before Page.navigate (GO) that the loop reads between
\* STEPs (DRIVE, LIMIT).
\* Chrome's side is free: Page.navigate's reply, main-frame navigations with
\* their hops' events in any order CDP allows, the page's crash or detach,
\* events CLEAR ignores, a challenge's checkbox shown in a frame, and time
\* passing.
\*
\* The look. Each STEP before the deadline may look for a checkbox in the
\* page's frames (LOOK), in any stage, and a box it finds is the cue box,
\* which STAGES alone acts on: in challenged it ticks the box with the mouse
\* (TICK) and moves to ticked, where a plain answer decides cleared and the
\* deadline answers held. A look that finds no box, a shown box missed as
\* its frame's command erred included, moves nothing; any other error of a
\* look's command, and any error of a tick's, throws. The look's and the
\* tick's commands are one step; the deadline passing during them passed
\* before the STEP that next waits on EVENT (The deadline). When a look is
\* due is free; EVENT's false moves nothing but in refused, where it is the
\* expired cue.
\*
\* The deadline. The loop reads it after each STEP that waited on EVENT,
\* never after a look, so it reads it before the next EVENT, as Expire does.
\* A deadline that passed before or during that STEP, which CLEAR cannot tell
\* from one that passed after it, is Tick's step after that STEP: the event
\* the STEP read, one an earlier command's wait queued included, moves first.
\*
\* Messages. Chrome writes one message at a time onto the pipe (pipe) and
\* CLEAR's reader takes it. More waiting in the pipe changes nothing CLEAR
\* decides: every reader takes them in order, and the deadline check reads
\* none. A SEND, Page.navigate's or a look's or tick's command, queues the
\* events it reads before its reply (chrome.f AWAIT), and EVENT takes them
\* first, in the order read (chrome-test.f ORDERED), so Chrome here writes
\* events only in the loop, as if after the reply. The page's crash or detach
\* read in Page.navigate's wait throws E-COMMAND (QUEUED), a throw before
\* the loop as the reply's error is.
\*
\* Network events (CDP Network domain). A request is a requestId with one hop
\* per redirect. Chrome writes the hops' requestWillBeSent in hop order, each
\* after the first stating redirectHasExtraInfo, whether the hop before it
\* sent the headers requestWillBeSentExtraInfo states; it writes the
\* ExtraInfo of the hops that have one in hop order, in any order against
\* requestWillBeSent and responseReceived (clearance.f's header, LAST-HOP?);
\* and the answer, responseReceived with hasExtraInfo for the last hop,
\* after the last hop's requestWillBeSent. A main-frame navigation is a
\* Document of the page's main frame (MAIN?); the second starts after the
\* first's answer, as the page that answer loaded starts it (a challenge
\* page reloading) or as CLEAR sends the page there again once that answer
\* came with its hop's headers unstated (REVISIT, whose Page.navigate is
\* written unawaited, its reply noise).
\*
\* Lines. The user-agent and sec-ch-ua lines a hop's ExtraInfo carries are
\* named by the hop: <<request, hop>>. LINES! replaces a record's lines
\* with each hop's; HAND hands the deciding request's.
\*
\* Left out, as nothing a property reads changes with them. Another frame's
\* or a subresource's request: ANSWER drops its answer at MAIN?, and its
\* record, known other from its first requestWillBeSent (WILL), is never the
\* deciding one HAND reads. A child's commands: CHILD writes its dressing
\* and release by CHROME:WRITE (RELEASE); none awaits its reply, whichever
\* reader meets one drops it (chrome.f AWAIT, EVENT), and a write throws
\* only on a pipe fault, so a child's attach and every such reply are
\* noise. A throw of OPEN (Chrome's launch), VERSION or PAGE, the page's
\* dressing included, as PAGE awaits it through COMMAND!: it ends the run
\* before navigation, where no property reads anything. A pipe fault
\* (E-CLOSED, E-FS-IO) or a message that is no CDP message, which throws
\* out of any CHROME call as a command's limit does and only ends a run
\* sooner. CLOSE (in CLEAR), the finally that ends Chrome however CLEAR
\* ends.
\*
\* Folded into one step each, as they read no event the model writes: OPEN;
\* VERSION and PAGE's SENDs; and HAND's Storage.getCookies, ok or thrown.
\* Every wait on a command ends within its own limit (COMMAND-MS;
\* Page.navigate's is the deadline). Events on other sessions and events
\* CLEAR ignores are written as noise while the loop runs, which is what can
\* keep EVENT busy forever.
\*
\* Bounds. Two navigations, the fewest where a challenge gives way (cleared);
\* one redirect, the fewest where a request has two hops and lines can be the
\* wrong hop's; one crash or detach, which ends the run; one box shown, the
\* fewest that reaches ticked, which stays shown for every later look.
\*
\* Constants are TRUE in the code; each FALSE is a mutant (README).
EXTENDS Naturals, FiniteSets

CONSTANTS DeadlineFirst, \* the loop reads the deadline before the next EVENT
          ClearWait,     \* EVENT's false before the deadline moves nothing but in refused
          CrashCue,      \* ON-EVENT moves on Inspector.targetCrashed
          LastHopCheck,  \* LAST-HOP? asks for the last hop's lines
          StandsReturns, \* STANDS, the expired cue in challenged or ticked, never throws
          ExpiredThrows  \* SILENT, REFUSED and UNSENT, the expired cue elsewhere, throw

Navs == {"n1", "n2"}
Hops == 1..2
Redirects == 1
None == "none"
NoLines == <<None, 0>>
Lines == Navs \X Hops
Kinds == {"challenge", "mitigated", "plain"}
Stages == {"waiting", "refused", "challenged", "ticked", "decided", "done"}
Cues == {"refusal", "challenge", "marked", "marked-bare", "plain",
         "plain-bare", "held", "expired", "crash", "detach", "box"}
Over == {"returned", "thrown"}
Knowns == {"none", "unseen", "document", "decisive"}
Recs == [known: Knowns, sent: 0..2, hops: 0..2, lines: Lines \cup {NoLines}]

Ev(m, r, h, k) == [t |-> "event", m |-> m, r |-> r, h |-> h, k |-> k]
Reply(k) == [t |-> "reply", m |-> "navigate", r |-> None, h |-> 0, k |-> k]
NoMsg == [t |-> None, m |-> None, r |-> None, h |-> 0, k |-> None]
Msgs ==
    {Ev(m, r, h, k) : m \in {"will", "extra", "answer"}, r \in Navs,
                      h \in Hops, k \in Kinds \cup {None}}
    \cup {Ev(m, None, 0, None) : m \in {"crash", "detach", "noise"}}
    \cup {Reply(k) : k \in {"ok", "refused", "error"}}

\* CLEAR. pc: where the run is; "returned" and "thrown" end it. stage: the
\* STAGES state. cue: the cue MOVE stepped on in this step, else none.
\* verdict, request: the state's verdict and deciding request (DECIDE).
\* reqs: the request records, known none before FIND-REQ adds one. handed:
\* the lines HAND appended. late: the deadline passed.
VARIABLES pc, stage, cue, verdict, reqs, request, handed, late
\* Chrome. pipe: the message written and not read, NoMsg for none. wills,
\* xh: per request, the hops whose requestWillBeSent, and the last hop whose
\* ExtraInfo, Chrome wrote. answered: per navigation, the kind of answer
\* written, none before. sendOwed: the SEND Chrome owes a reply. gone: the
\* crash or detach written. hopsN, extra: each request's hops, and which
\* hops sent ExtraInfo. shown: a frame of the page shows the challenge's
\* checkbox.
VARIABLES pipe, wills, xh, answered, sendOwed, gone, hopsN, extra, shown

clearV == <<pc, stage, cue, verdict, reqs, request, handed>>
chromeV == <<pipe, wills, xh, answered, sendOwed, gone, shown>>
planV == <<hopsN, extra>>
vars == <<clearV, late, chromeV, planV>>

TypeOK ==
    /\ pc \in {"open", "setup", "navigating", "loop", "hand"} \cup Over
    /\ stage \in Stages
    /\ cue \in Cues \cup {None}
    /\ verdict \in {None, "cleared", "open", "held"}
    /\ reqs \in [Navs -> Recs]
    /\ request \in Navs \cup {None}
    /\ handed \in Lines \cup {NoLines}
    /\ late \in BOOLEAN
    /\ pipe \in Msgs \cup {NoMsg}
    /\ wills \in [Navs -> 0..2]
    /\ xh \in [Navs -> 0..2]
    /\ answered \in [Navs -> Kinds \cup {None}]
    /\ sendOwed \in {None, "navigate"}
    /\ gone \in {None, "crash", "detach"}
    /\ shown \in BOOLEAN
    /\ hopsN \in [Navs -> Hops]
    /\ extra \in [Navs -> [Hops -> BOOLEAN]]

Init ==
    /\ pc = "open"
    /\ stage = "waiting"
    /\ cue = None
    /\ verdict = None
    /\ reqs = [r \in Navs |-> [known |-> "none", sent |-> 0, hops |-> 0,
                               lines |-> NoLines]]
    /\ request = None
    /\ handed = NoLines
    /\ late = FALSE
    /\ pipe = NoMsg
    /\ wills = [r \in Navs |-> 0]
    /\ xh = [r \in Navs |-> 0]
    /\ answered = [n \in Navs |-> None]
    /\ sendOwed = None
    /\ gone = None
    /\ shown = FALSE
    /\ hopsN \in {f \in [Navs -> Hops] :
                    Cardinality({n \in Navs : f[n] = 2}) <= Redirects}
    /\ extra \in {f \in [Navs -> [Hops -> BOOLEAN]] :
                    \A r \in Navs, h \in Hops : h > hopsN[r] => ~f[r][h]}

(* ---- CLEAR's request records                                            *)

\* FIND-REQ: the record, a new unseen one when none is held.
Find(r) ==
    IF reqs[r].known = "none"
    THEN [known |-> "unseen", sent |-> 0, hops |-> 0, lines |-> NoLines]
    ELSE reqs[r]

\* LAST-HOP?: the lines of the last hop Chrome stated sends them are held.
\* Mutant: done on any hop's lines.
LastHop(rec) == IF LastHopCheck THEN rec.sent = rec.hops ELSE rec.sent >= 1

\* SETTLED, on the records after DECIDE.
Settled(rs, r) == IF LastHop(rs[r]) THEN "done" ELSE "decided"

(* ---- Ends of the run                                                    *)

Throw(rs) ==
    /\ pc' = "thrown"
    /\ reqs' = rs
    /\ UNCHANGED <<stage, verdict, request, handed>>

(* ---- MOVE: the design each cue moves by, which Follows ties to STAGES.  *)
(* rs: the records after the event's own reads; r: the request the event   *)
(* names; next: where the run goes on when the cue neither ends nor        *)
(* decides it.                                                             *)

Stay(rs, next) ==
    /\ pc' = next
    /\ reqs' = rs
    /\ UNCHANGED <<stage, verdict, request, handed>>

\* DECIDE then SETTLED; a decision done hands over (FOLLOW).
Decide(o, rs, r) ==
    /\ verdict' = o
    /\ request' = r
    /\ LET rec == [rs[r] EXCEPT !.hops = @ + 1, !.known = "decisive"]
           rs2 == [rs EXCEPT ![r] = rec]
       IN /\ reqs' = rs2
          /\ stage' = Settled(rs2, r)
    /\ pc' = IF stage' = "done" THEN "hand" ELSE "loop"
    /\ UNCHANGED handed

Move(c, rs, r, next) ==
    /\ cue' = c
    /\ CASE c \in {"crash", "detach"} -> Throw(rs)
         \* STANDS, which never throws. Mutant StandsReturns: it may throw,
         \* keeping the stage its line moves from. Mutant ExpiredThrows: the
         \* expired cue elsewhere stays, its line's action not throwing.
         [] c = "expired" ->
              IF stage \in {"challenged", "ticked"}
              THEN \/ /\ stage' = "done"
                      /\ verdict' = "held"
                      /\ pc' = "returned"
                      /\ reqs' = rs
                      /\ UNCHANGED <<request, handed>>
                   \/ ~StandsReturns /\ Throw(rs)
              ELSE IF ExpiredThrows THEN Throw(rs) ELSE Stay(rs, next)
         [] c = "refusal" ->
              IF stage = "waiting"
              THEN /\ stage' = "refused"
                   /\ pc' = next
                   /\ reqs' = rs
                   /\ UNCHANGED <<verdict, request, handed>>
              ELSE Stay(rs, next)
         [] c = "challenge" ->
              IF stage \in {"waiting", "refused"}
              THEN /\ stage' = "challenged"
                   /\ pc' = next
                   /\ reqs' = rs
                   /\ UNCHANGED <<verdict, request, handed>>
              ELSE Stay(rs, next)
         [] c = "marked" ->
              IF stage \in {"waiting", "refused"}
              THEN Decide("open", rs, r) ELSE Stay(rs, next)
         [] c = "plain" ->
              (CASE stage \in {"waiting", "refused"} -> Decide("open", rs, r)
                 [] stage \in {"challenged", "ticked"} ->
                      Decide("cleared", rs, r)
                 [] OTHER -> Stay(rs, next))
         \* REVISIT, once: the second navigation, which the model bounds, is
         \* the one it sends, so its own bare answer throws.
         [] c \in {"marked-bare", "plain-bare"} /\ stage = "waiting" /\ r = "n1" ->
              Stay(rs, next)
         [] c = "marked-bare" ->
              IF stage \in {"waiting", "refused"}
              THEN Throw(rs) ELSE Stay(rs, next)
         [] c = "plain-bare" ->
              IF stage \in {"waiting", "refused", "challenged", "ticked"}
              THEN Throw(rs) ELSE Stay(rs, next)
         [] c = "held" ->
              IF stage = "decided"
              THEN /\ stage' = "done"
                   /\ pc' = "hand"
                   /\ reqs' = rs
                   /\ UNCHANGED <<verdict, request, handed>>
              ELSE Stay(rs, next)
         \* TICK, whose mouse commands may throw.
         [] c = "box" ->
              IF stage = "challenged"
              THEN \/ /\ stage' = "ticked"
                      /\ pc' = next
                      /\ reqs' = rs
                      /\ UNCHANGED <<verdict, request, handed>>
                   \/ Throw(rs)
              ELSE Stay(rs, next)

\* No move: the event's own reads only.
Read(rs, next) == cue' = None /\ Stay(rs, next)

(* ---- The page's network events, as ON-EVENT runs them                  *)

\* WILL: redirectHasExtraInfo counts the hop before; the first states that
\* the request is the main frame's document.
Will(r, h) ==
    LET rec == Find(r)
        r1 == IF h > 1 /\ extra[r][h - 1]
              THEN [rec EXCEPT !.hops = @ + 1] ELSE rec
        r2 == IF r1.known = "unseen"
              THEN [r1 EXCEPT !.known = "document"] ELSE r1
    IN Read([reqs EXCEPT ![r] = r2], "loop")

\* SENT: one hop's sent headers, held as the record's lines; the held
\* cue once they are the decisive request's last hop's.
Sent(r, h) ==
    LET rec == Find(r)
        r2 == [rec EXCEPT !.sent = @ + 1, !.lines = <<r, h>>]
        rs == [reqs EXCEPT ![r] = r2]
    IN IF r2.known = "decisive" /\ LastHop(r2)
       THEN Move("held", rs, r, "loop")
       ELSE Read(rs, "loop")

\* ANSWER: a main-frame document's answer as its cue. STATED? finds the
\* record (REQ-OF) and reads hasExtraInfo; a challenge is cued before it.
Answer(r, k) ==
    IF k = "challenge" THEN Move("challenge", reqs, r, "loop")
    ELSE LET rec == Find(r)
             stated == extra[r][hopsN[r]]
             rs == [reqs EXCEPT ![r] = rec]
             c == CASE k = "mitigated" /\ stated -> "marked"
                    [] k = "mitigated" -> "marked-bare"
                    [] stated -> "plain"
                    [] OTHER -> "plain-bare"
         IN Move(c, rs, r, "loop")

\* ON-EVENT on one event of the page's session or the browser's. Mutant
\* CrashCue: the page's crash read as noise.
OnEvent(m) ==
    CASE m.m = "crash" ->
              IF CrashCue THEN Move("crash", reqs, None, "loop")
              ELSE Read(reqs, "loop")
      [] m.m = "detach" -> Move("detach", reqs, None, "loop")
      [] m.m = "will" -> Will(m.r, m.h)
      [] m.m = "extra" -> Sent(m.r, m.h)
      [] m.m = "answer" -> Answer(m.r, m.k)
      [] OTHER -> Read(reqs, "loop")

(* ---- CLEAR's steps                                                      *)

Open ==
    /\ pc = "open"
    /\ pc' = "setup"
    /\ cue' = None
    /\ UNCHANGED <<stage, verdict, reqs, request, handed, late, chromeV,
                   planV>>

\* VERSION and PAGE, then the deadline and Page.navigate written (FOLLOW).
Setup ==
    /\ pc = "setup"
    /\ pc' = "navigating"
    /\ cue' = None
    /\ sendOwed' = "navigate"
    /\ UNCHANGED <<stage, verdict, reqs, request, handed, late, pipe, wills,
                   xh, answered, gone, shown, planV>>

\* Page.navigate's SEND awaits its reply (NAVIGATE): an error reply
\* throws E-COMMAND and errorText moves refusal.
NavRead ==
    /\ pc = "navigating"
    /\ pipe # NoMsg
    /\ pipe' = NoMsg
    /\ CASE pipe.k = "ok" -> Read(reqs, "loop")
         [] pipe.k = "refused" -> Move("refusal", reqs, None, "loop")
         [] OTHER -> cue' = None /\ Throw(reqs)
    /\ UNCHANGED <<late, wills, xh, answered, sendOwed, gone, shown, planV>>

\* Page.navigate's limit is the deadline: E-SILENT.
NavLate ==
    /\ pc = "navigating"
    /\ late
    /\ pipe = NoMsg
    /\ cue' = None
    /\ Throw(reqs)
    /\ UNCHANGED <<late, chromeV, planV>>

\* The loop's read of the deadline before the next EVENT (LIMIT). Mutant: no
\* deadline read, so EVENT runs past the deadline while events keep coming.
Expire ==
    /\ pc = "loop"
    /\ DeadlineFirst /\ late
    /\ Move("expired", reqs, None, "loop")
    /\ UNCHANGED <<late, chromeV, planV>>

\* EVENT: one event run, else false, which moves expired once refused, as
\* WAIT is then none, or past the deadline (mutant DeadlineFirst only); its
\* false before the deadline otherwise moves nothing. Mutant ClearWait: that
\* false moves expired in any stage.
Event ==
    /\ pc = "loop"
    /\ ~(DeadlineFirst /\ late)
    /\ \/ /\ pipe # NoMsg
          /\ pipe' = NoMsg
          /\ OnEvent(pipe)
       \/ /\ pipe = NoMsg
          /\ late \/ stage = "refused" \/ ~ClearWait
          /\ Move("expired", reqs, None, "loop")
          /\ UNCHANGED pipe
    /\ UNCHANGED <<late, wills, xh, answered, sendOwed, gone, shown, planV>>

\* LOOK, before the deadline in any stage: a shown box is the box cue; no box
\* found, a shown one missed as its frame's command erred included, moves
\* nothing; any other error of a look's command throws.
Look ==
    /\ pc = "loop"
    /\ ~(DeadlineFirst /\ late)
    /\ \/ shown /\ Move("box", reqs, None, "loop")
       \/ Read(reqs, "loop")
       \/ cue' = None /\ Throw(reqs)
    /\ UNCHANGED <<late, chromeV, planV>>

\* HAND after COOKIES+'s Storage.getCookies, which may throw.
Hand ==
    /\ pc = "hand"
    /\ cue' = None
    /\ \/ /\ handed' = reqs[request].lines
          /\ pc' = "returned"
          /\ UNCHANGED <<stage, verdict, reqs, request>>
       \/ Throw(reqs)
    /\ UNCHANGED <<late, chromeV, planV>>

Clear == Open \/ Setup \/ NavRead \/ NavLate \/ Expire \/ Event \/ Look \/ Hand

(* ---- Chrome's steps: one message onto an empty pipe                     *)

\* Page.navigate is written and its reply not yet read, or the loop runs.
Live == pc \in {"navigating", "loop"}

Write(m) ==
    /\ pipe = NoMsg
    /\ pipe' = m
    /\ cue' = None

Began(r) == r = "n2" => answered["n1"] # None

WriteWill(r) ==
    /\ pc = "loop" /\ Began(r)
    /\ wills[r] < hopsN[r]
    /\ Write(Ev("will", r, wills[r] + 1, None))
    /\ wills' = [wills EXCEPT ![r] = @ + 1]
    /\ UNCHANGED <<xh, answered, sendOwed, gone, shown>>

WriteExtra(r) ==
    /\ pc = "loop" /\ Began(r)
    /\ \E h \in (xh[r] + 1)..hopsN[r] :
          /\ extra[r][h]
          /\ \A g \in (xh[r] + 1)..(h - 1) : ~extra[r][g]
          /\ Write(Ev("extra", r, h, None))
          /\ xh' = [xh EXCEPT ![r] = h]
    /\ UNCHANGED <<wills, answered, sendOwed, gone, shown>>

WriteAnswer(n) ==
    /\ pc = "loop" /\ Began(n)
    /\ wills[n] = hopsN[n]
    /\ answered[n] = None
    /\ \E k \in Kinds :
          /\ Write(Ev("answer", n, hopsN[n], k))
          /\ answered' = [answered EXCEPT ![n] = k]
    /\ UNCHANGED <<wills, xh, sendOwed, gone, shown>>

WriteGone ==
    /\ pc = "loop"
    /\ gone = None
    /\ \E g \in {"crash", "detach"} :
          /\ Write(Ev(g, None, 0, None))
          /\ gone' = g
    /\ UNCHANGED <<wills, xh, answered, sendOwed, shown>>

WriteNoise ==
    /\ pc = "loop"
    /\ Write(Ev("noise", None, 0, None))
    /\ UNCHANGED <<wills, xh, answered, sendOwed, gone, shown>>

ReplyNavigate ==
    /\ pc = "navigating"
    /\ sendOwed = "navigate"
    /\ \E k \in {"ok", "refused", "error"} : Write(Reply(k))
    /\ sendOwed' = None
    /\ UNCHANGED <<wills, xh, answered, gone, shown>>

\* A frame shows the challenge's checkbox once a navigation was answered
\* with a challenge; it writes nothing CLEAR reads but through a look.
WriteBox ==
    /\ pc = "loop"
    /\ \E n \in Navs : answered[n] = "challenge"
    /\ ~shown
    /\ shown' = TRUE
    /\ cue' = None
    /\ UNCHANGED <<pipe, wills, xh, answered, sendOwed, gone>>

Chrome ==
    /\ \/ \E r \in Navs : WriteWill(r) \/ WriteExtra(r) \/ WriteAnswer(r)
       \/ WriteGone \/ WriteNoise \/ ReplyNavigate \/ WriteBox
    /\ UNCHANGED <<pc, stage, verdict, reqs, request, handed, late, planV>>

\* Time reaches the deadline, set just before Page.navigate.
Tick ==
    /\ Live
    /\ ~late
    /\ late' = TRUE
    /\ cue' = None
    /\ UNCHANGED <<pc, stage, verdict, reqs, request, handed, chromeV, planV>>

Ended == pc \in Over /\ UNCHANGED vars

Next == Clear \/ Chrome \/ Tick \/ Ended

\* Chrome owes CLEAR nothing: only CLEAR's steps, EVENT's on its own as STEP
\* waits on EVENT between any two looks, and time are fair.
Spec == Init /\ [][Next]_vars /\ WF_vars(Clear) /\ WF_vars(Event) /\ WF_vars(Tick)

(* ---- Properties                                                         *)

\* Every run ends, returned or thrown, once time reaches the deadline, which
\* the loop reads before each EVENT, and each command's wait ends within its
\* limit: CLEAR's steps, EVENT's on its own, and time are fair, Chrome's are
\* not. Mutants DeadlineFirst and ExpiredThrows fail it, the latter as a run
\* that only stutters, which no fairness forces on.
Ends == <>(pc \in Over)

\* held only from challenged or ticked at the deadline. Mutant ClearWait
\* fails it.
HeldLate ==
    [][verdict' = "held" /\ verdict # "held" =>
           stage \in {"challenged", "ticked"} /\ late]_vars

\* The page's crash or detach, read by ON-EVENT, ends the run thrown in the
\* step that read it. Mutant CrashCue fails it.
GoneEnds ==
    [][pc = "loop" /\ pipe.m \in {"crash", "detach"} /\ pipe' = NoMsg
           => pc' = "thrown"]_vars

\* A run that returns cleared or open hands over the deciding main-frame
\* Document request's lines from its last hop's ExtraInfo; held hands none.
\* Mutant LastHopCheck fails it.
LinesRight ==
    pc = "returned" =>
        IF verdict \in {"cleared", "open"}
        THEN /\ request \in Navs
             /\ handed = <<request, hopsN[request]>>
        ELSE handed = NoLines
=============================================================================
