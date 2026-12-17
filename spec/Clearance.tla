------------------------------ MODULE Clearance ------------------------------
\* One CLEAR (src/lib/browser/clearance.f) with the Chrome it drives over
\* CHROME's pipe (src/lib/browser/chrome.f). CLEAR's side is the STAGES table
\* as MOVE steps it on each cue, the request records (req: known, sent, hops;
\* FIND-REQ) that WILL, SENT and ANSWER keep, DECIDE and SETTLED, and the
\* deadline set just before Page.navigate (FOLLOW) that STEP reads first.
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
\* tick's commands fold into one step: their SENDs queue the events they
\* read in pipe order and EVENT takes the queue first, as Page.navigate's.
\* The commands take time, so the deadline may pass in that step, between
\* the look and its tick, as Tick passes it. When a look is due is free;
\* EVENT's false before the deadline, at a look's time, moves nothing, as
\* the next STEP looks.
\*
\* Messages. Chrome writes one message at a time onto the pipe (pipe) and
\* CLEAR's reader takes it. More waiting in the pipe changes nothing CLEAR
\* decides: every reader takes them in order, and the deadline check reads
\* none. Page.navigate's SEND AWAITs its reply (chrome.f AWAIT), queueing
\* the events it reads (queue) and throwing E-COMMAND once it reads the
\* page's crash or detach (QUEUED); EVENT takes the queue's first, else
\* reads the pipe, and answers false once none came within the wait.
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
\* page reloading). A hop's origin is trustworthy or not; only the SecFetch
\* mutant reads it, as Chrome sends Sec-Fetch-Dest only to a trustworthy
\* origin.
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
\* noise. The page's dressing is no such command: PAGE awaits it through
\* COMMAND! before navigation, as VERSION's and PAGE's other commands, so a
\* rejection throws E-COMMAND at once (AWAIT) in PAGE's step below. A pipe
\* fault (E-CLOSED, E-FS-IO) or a message that is no CDP message, which
\* throws out of any CHROME call as a command's limit does and only ends a
\* run sooner. CLOSE (in CLEAR), the finally that ends Chrome however
\* CLEAR ends.
\*
\* Folded into one step each, as they read no event the model writes: OPEN
\* (Chrome's launch, which on a throw leaves nothing to close); VERSION and
\* PAGE's SENDs, ok or thrown; and HAND's Storage.getCookies, ok or thrown.
\* Every wait on a command ends within its own limit (COMMAND-MS;
\* Page.navigate's is the deadline), so each may throw at any time but
\* Page.navigate's, which ends at the deadline or the page's crash or
\* detach. Events on other sessions and events CLEAR ignores are written as
\* noise while the loop runs, which is what can keep EVENT busy forever.
\*
\* Bounds. Two navigations, the fewest where a challenge gives way (cleared);
\* one redirect, the fewest where a request has two hops and lines can be the
\* wrong hop's; one crash or detach; one box shown, which a second tick
\* (mutant OneTick) needs no more of; QueueMax events queued during
\* Page.navigate's wait, one, the fewest where EVENT reading the pipe before
\* its queue (mutant QueueFirst) runs a request's ExtraInfo out of hop order.
\*
\* Constants are TRUE in the code; each FALSE is a mutant (README).
EXTENDS Naturals, Sequences, FiniteSets

CONSTANTS DeadlineFirst, \* STEP reads the deadline before EVENT waits
          ClearWait,     \* EVENT's false before the deadline moves nothing but in refused
          KnownReqs,     \* every hop's lines held, not by Sec-Fetch-Dest
          CrashCue,      \* ON-EVENT moves on Inspector.targetCrashed
          LastHopCheck,  \* LAST-HOP? asks for the last hop's lines
          QueueFirst,    \* EVENT takes its queue before the pipe
          OneTick,       \* the box cue in ticked moves nothing
          NavDetach,     \* Page.navigate's wait throws on the page's detach
          NavCrash,      \* Page.navigate's wait throws on the page's crash
          StandsReturns  \* STANDS, the expired cue in challenged or ticked, never throws

Navs == {"n1", "n2"}
Hops == 1..2
Redirects == 1
QueueMax == 1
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
\* the lines HAND appended. queue: the events CHROME queued. fatal: ON-EVENT
\* or Page.navigate's wait read the page's crash or detach.
\* late: the deadline passed. ticks: the ticks TICK made.
VARIABLES pc, stage, cue, verdict, reqs, request, handed, queue, fatal, late,
          ticks
\* Chrome. pipe: the message written and not read, NoMsg for none. wills,
\* xh: per request, the hops whose requestWillBeSent, and the last hop whose
\* ExtraInfo, Chrome wrote. answered: per navigation, the kind of answer
\* written, none before. sendOwed: the SEND Chrome owes a reply. gone: the
\* crash or detach written. hopsN, extra, trust: each request's hops, which
\* hops sent ExtraInfo, which went to a trustworthy origin. shown: a frame
\* of the page shows the challenge's checkbox.
VARIABLES pipe, wills, xh, answered, sendOwed, gone, hopsN, extra, trust,
          shown

clearV == <<pc, stage, cue, verdict, reqs, request, handed, queue, fatal,
            ticks>>
chromeV == <<pipe, wills, xh, answered, sendOwed, gone, shown>>
planV == <<hopsN, extra, trust>>
vars == <<clearV, late, chromeV, planV>>

TypeOK ==
    /\ pc \in {"open", "setup", "navigating", "loop", "hand"} \cup Over
    /\ stage \in Stages
    /\ cue \in Cues \cup {None}
    /\ verdict \in {None, "cleared", "open", "held"}
    /\ reqs \in [Navs -> Recs]
    /\ request \in Navs \cup {None}
    /\ handed \in Lines \cup {NoLines}
    /\ Len(queue) <= QueueMax
    /\ \A i \in 1..Len(queue) : queue[i] \in Msgs /\ queue[i].t = "event"
    /\ fatal \in BOOLEAN
    /\ late \in BOOLEAN
    /\ ticks \in Nat
    /\ pipe \in Msgs \cup {NoMsg}
    /\ wills \in [Navs -> 0..2]
    /\ xh \in [Navs -> 0..2]
    /\ answered \in [Navs -> Kinds \cup {None}]
    /\ sendOwed \in {None, "navigate"}
    /\ gone \in {None, "crash", "detach"}
    /\ shown \in BOOLEAN
    /\ hopsN \in [Navs -> Hops]
    /\ extra \in [Navs -> [Hops -> BOOLEAN]]
    /\ trust \in [Navs -> [Hops -> BOOLEAN]]

Init ==
    /\ pc = "open"
    /\ stage = "waiting"
    /\ cue = None
    /\ verdict = None
    /\ reqs = [r \in Navs |-> [known |-> "none", sent |-> 0, hops |-> 0,
                               lines |-> NoLines]]
    /\ request = None
    /\ handed = NoLines
    /\ queue = <<>>
    /\ fatal = FALSE
    /\ late = FALSE
    /\ ticks = 0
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
    /\ trust \in IF KnownReqs
                 THEN {[r \in Navs |-> [h \in Hops |-> TRUE]]}
                 ELSE {f \in [Navs -> [Hops -> BOOLEAN]] :
                         \A r \in Navs, h \in Hops : h > hopsN[r] => f[r][h]}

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
    /\ UNCHANGED <<stage, verdict, request, handed, ticks>>

(* ---- MOVE: the design each cue moves by, which Follows ties to STAGES.  *)
(* rs: the records after the event's own reads; r: the request the event   *)
(* names; next: where the run goes on when the cue neither ends nor        *)
(* decides it.                                                             *)

Stay(rs, next) ==
    /\ pc' = next
    /\ reqs' = rs
    /\ UNCHANGED <<stage, verdict, request, handed, ticks>>

\* DECIDE then SETTLED; a decision done hands over (FOLLOW).
Decide(o, rs, r) ==
    /\ verdict' = o
    /\ request' = r
    /\ LET rec == [rs[r] EXCEPT !.hops = @ + 1, !.known = "decisive"]
           rs2 == [rs EXCEPT ![r] = rec]
       IN /\ reqs' = rs2
          /\ stage' = Settled(rs2, r)
    /\ pc' = IF stage' = "done" THEN "hand" ELSE "loop"
    /\ UNCHANGED <<handed, ticks>>

Move(c, rs, r, next) ==
    /\ cue' = c
    /\ CASE c \in {"crash", "detach"} -> Throw(rs)
         \* STANDS, which never throws. Mutant StandsReturns: it may throw,
         \* keeping the stage its line moves from.
         [] c = "expired" ->
              IF stage \in {"challenged", "ticked"}
              THEN \/ /\ stage' = "done"
                      /\ verdict' = "held"
                      /\ pc' = "returned"
                      /\ reqs' = rs
                      /\ UNCHANGED <<request, handed, ticks>>
                   \/ ~StandsReturns /\ Throw(rs)
              ELSE Throw(rs)
         [] c = "refusal" ->
              IF stage = "waiting"
              THEN /\ stage' = "refused"
                   /\ pc' = next
                   /\ reqs' = rs
                   /\ UNCHANGED <<verdict, request, handed, ticks>>
              ELSE Stay(rs, next)
         [] c = "challenge" ->
              IF stage \in {"waiting", "refused"}
              THEN /\ stage' = "challenged"
                   /\ pc' = next
                   /\ reqs' = rs
                   /\ UNCHANGED <<verdict, request, handed, ticks>>
              ELSE Stay(rs, next)
         [] c = "marked" ->
              IF stage \in {"waiting", "refused"}
              THEN Decide("open", rs, r) ELSE Stay(rs, next)
         [] c = "plain" ->
              (CASE stage \in {"waiting", "refused"} -> Decide("open", rs, r)
                 [] stage \in {"challenged", "ticked"} ->
                      Decide("cleared", rs, r)
                 [] OTHER -> Stay(rs, next))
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
                   /\ UNCHANGED <<verdict, request, handed, ticks>>
              ELSE Stay(rs, next)
         \* TICK, whose mouse commands may throw. Mutant OneTick: ticked
         \* ticks again.
         [] c = "box" ->
              (CASE stage = "challenged" ->
                      \/ /\ stage' = "ticked"
                         /\ ticks' = ticks + 1
                         /\ pc' = next
                         /\ reqs' = rs
                         /\ UNCHANGED <<verdict, request, handed>>
                      \/ Throw(rs)
                 [] stage = "ticked" /\ ~OneTick ->
                      /\ ticks' = ticks + 1
                      /\ pc' = next
                      /\ reqs' = rs
                      /\ UNCHANGED <<stage, verdict, request, handed>>
                 [] OTHER -> Stay(rs, next))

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
\* cue once they are the decisive request's last hop's. Mutant SecFetch
\* (KnownReqs FALSE), the old inference: a hop's lines held only when they
\* carry Sec-Fetch-Dest document, which a main-frame navigation sends only
\* to a trustworthy origin.
Sent(r, h) ==
    LET rec == Find(r)
        r1 == [rec EXCEPT !.sent = @ + 1]
        r2 == IF KnownReqs \/ trust[r][h]
              THEN [r1 EXCEPT !.lines = <<r, h>>] ELSE r1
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

\* ON-EVENT on one event of the page's session or the browser's.
OnEvent(m) ==
    /\ fatal' = (fatal \/ m.m \in {"crash", "detach"})
    /\ CASE m.m = "crash" ->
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
    /\ pc' \in {"setup", "thrown"}
    /\ cue' = None
    /\ UNCHANGED <<stage, verdict, reqs, request, handed, queue, fatal, late,
                   ticks, chromeV, planV>>

\* VERSION and PAGE, then the deadline and Page.navigate written (FOLLOW).
Setup ==
    /\ pc = "setup"
    /\ cue' = None
    /\ \/ /\ pc' = "navigating"
          /\ sendOwed' = "navigate"
          /\ UNCHANGED <<stage, verdict, reqs, request, handed, ticks>>
       \/ Throw(reqs) /\ UNCHANGED sendOwed
    /\ UNCHANGED <<queue, fatal, late, pipe, wills, xh, answered, gone,
                   shown, planV>>

\* Page.navigate's SEND awaits its reply (NAVIGATE): an error reply
\* throws E-COMMAND, errorText moves refusal before any queued event runs,
\* and the page's crash or detach, queued, throws E-COMMAND.
NavRead ==
    /\ pc = "navigating"
    /\ pipe # NoMsg
    /\ pipe' = NoMsg
    /\ IF pipe.t = "event"
       THEN /\ queue' = Append(queue, pipe)
            /\ IF \/ pipe.m = "detach" /\ NavDetach
                  \/ pipe.m = "crash" /\ NavCrash
               THEN cue' = None /\ Throw(reqs)
               ELSE Read(reqs, "navigating")
       ELSE /\ CASE pipe.k = "ok" -> Read(reqs, "loop")
                 [] pipe.k = "refused" -> Move("refusal", reqs, None, "loop")
                 [] OTHER -> cue' = None /\ Throw(reqs)
            /\ UNCHANGED queue
    /\ fatal' = (fatal \/ (pipe.t = "event" /\ pipe.m \in {"crash", "detach"}))
    /\ UNCHANGED <<late, wills, xh, answered, sendOwed, gone, shown, planV>>

\* Page.navigate's limit is the deadline: E-SILENT.
NavLate ==
    /\ pc = "navigating"
    /\ late
    /\ pipe = NoMsg
    /\ cue' = None
    /\ Throw(reqs)
    /\ UNCHANGED <<queue, fatal, late, chromeV, planV>>

\* WAIT: none once refused, so EVENT answers false at once when no
\* event is waiting; else the time to the deadline or the next look,
\* whichever comes first, and EVENT's false before the deadline moves
\* nothing. Mutant ClearWait: that false moves expired in any stage.
Wait0 == stage = "refused" \/ ~ClearWait

\* STEP: the deadline first, then one EVENT. Mutant: no deadline
\* check, so EVENT runs past the deadline while events keep coming.
Expire ==
    /\ pc = "loop"
    /\ DeadlineFirst /\ late
    /\ Move("expired", reqs, None, "loop")
    /\ UNCHANGED <<queue, fatal, late, chromeV, planV>>

\* EVENT (chrome.f): the queue's first, else the pipe's. Mutant
\* QueueFirst: the pipe's before the queue's.
Event ==
    /\ pc = "loop"
    /\ ~(DeadlineFirst /\ late)
    /\ \/ /\ queue # <<>>
          /\ QueueFirst \/ pipe = NoMsg
          /\ queue' = Tail(queue)
          /\ OnEvent(Head(queue))
          /\ UNCHANGED pipe
       \/ /\ queue = <<>> \/ ~QueueFirst
          /\ pipe # NoMsg
          /\ pipe' = NoMsg
          /\ OnEvent(pipe)
          /\ UNCHANGED queue
       \/ /\ queue = <<>>
          /\ pipe = NoMsg
          /\ late \/ Wait0
          /\ Move("expired", reqs, None, "loop")
          /\ UNCHANGED <<queue, fatal, pipe>>
    /\ UNCHANGED <<late, wills, xh, answered, sendOwed, gone, shown, planV>>

\* LOOK, before the deadline in any stage: a shown box is the box cue; no box
\* found, a shown one missed as its frame's command erred included, moves
\* nothing; any other error of a look's command throws. Its commands take
\* time, so the deadline may pass during the step.
Look ==
    /\ pc = "loop"
    /\ ~(DeadlineFirst /\ late)
    /\ \/ shown /\ Move("box", reqs, None, "loop")
       \/ Read(reqs, "loop")
       \/ cue' = None /\ Throw(reqs)
    /\ late' \in {late, TRUE}
    /\ UNCHANGED <<queue, fatal, chromeV, planV>>

\* HAND after COOKIES+'s Storage.getCookies, which may throw.
Hand ==
    /\ pc = "hand"
    /\ cue' = None
    /\ \/ /\ handed' = reqs[request].lines
          /\ pc' = "returned"
          /\ UNCHANGED <<stage, verdict, reqs, request, ticks>>
       \/ Throw(reqs)
    /\ UNCHANGED <<queue, fatal, late, chromeV, planV>>

Clear == Open \/ Setup \/ NavRead \/ NavLate \/ Expire \/ Event \/ Look \/ Hand

(* ---- Chrome's steps: one message onto an empty pipe                     *)

\* The page is set up and Page.navigate written; Page.navigate's wait, which
\* queues events, has room for one more.
Live == pc \in {"navigating", "loop"}
Room == pc = "navigating" => Len(queue) < QueueMax

Write(m) ==
    /\ Live
    /\ pipe = NoMsg
    /\ pipe' = m
    /\ cue' = None

Began(r) == r = "n2" => answered["n1"] # None

WriteWill(r) ==
    /\ Room /\ Began(r)
    /\ wills[r] < hopsN[r]
    /\ Write(Ev("will", r, wills[r] + 1, None))
    /\ wills' = [wills EXCEPT ![r] = @ + 1]
    /\ UNCHANGED <<xh, answered, sendOwed, gone, shown>>

WriteExtra(r) ==
    /\ Room /\ Began(r)
    /\ \E h \in (xh[r] + 1)..hopsN[r] :
          /\ extra[r][h]
          /\ \A g \in (xh[r] + 1)..(h - 1) : ~extra[r][g]
          /\ Write(Ev("extra", r, h, None))
          /\ xh' = [xh EXCEPT ![r] = h]
    /\ UNCHANGED <<wills, answered, sendOwed, gone, shown>>

WriteAnswer(n) ==
    /\ Room /\ Began(n)
    /\ wills[n] = hopsN[n]
    /\ answered[n] = None
    /\ \E k \in Kinds :
          /\ Write(Ev("answer", n, hopsN[n], k))
          /\ answered' = [answered EXCEPT ![n] = k]
    /\ UNCHANGED <<wills, xh, sendOwed, gone, shown>>

WriteGone ==
    /\ Room
    /\ gone = None
    /\ \E g \in {"crash", "detach"} :
          /\ Write(Ev(g, None, 0, None))
          /\ gone' = g
    /\ UNCHANGED <<wills, xh, answered, sendOwed, shown>>

WriteNoise ==
    /\ pc = "loop"
    /\ queue = <<>>
    /\ Write(Ev("noise", None, 0, None))
    /\ UNCHANGED <<wills, xh, answered, sendOwed, gone, shown>>

ReplyNavigate ==
    /\ sendOwed = "navigate"
    /\ \E k \in {"ok", "refused", "error"} : Write(Reply(k))
    /\ sendOwed' = None
    /\ UNCHANGED <<wills, xh, answered, gone, shown>>

\* A frame shows the challenge's checkbox once a navigation was answered
\* with a challenge; it writes nothing CLEAR reads but through a look.
WriteBox ==
    /\ Live
    /\ \E n \in Navs : answered[n] = "challenge"
    /\ ~shown
    /\ shown' = TRUE
    /\ cue' = None
    /\ UNCHANGED <<pipe, wills, xh, answered, sendOwed, gone>>

Chrome ==
    /\ \/ \E r \in Navs : WriteWill(r) \/ WriteExtra(r) \/ WriteAnswer(r)
       \/ WriteGone \/ WriteNoise \/ ReplyNavigate \/ WriteBox
    /\ UNCHANGED <<pc, stage, verdict, reqs, request, handed, queue, fatal,
                   late, ticks, planV>>

\* Time reaches the deadline, set just before Page.navigate.
Tick ==
    /\ Live
    /\ ~late
    /\ late' = TRUE
    /\ cue' = None
    /\ UNCHANGED <<pc, stage, verdict, reqs, request, handed, queue, fatal,
                   ticks, chromeV, planV>>

Ended == pc \in Over /\ UNCHANGED vars

Next == Clear \/ Chrome \/ Tick \/ Ended

\* Chrome owes CLEAR nothing: only CLEAR's steps, EVENT's on its own as STEP
\* waits on EVENT between any two looks, and time are fair.
Spec == Init /\ [][Next]_vars /\ WF_vars(Clear) /\ WF_vars(Event) /\ WF_vars(Tick)

(* ---- Properties                                                         *)

\* Every run ends, returned or thrown, once time reaches the deadline, which
\* STEP reads first, and each command's wait ends within its limit: CLEAR's
\* steps, EVENT's on its own, and time are fair, Chrome's are not. Mutant
\* DeadlineFirst fails it.
Ends == <>(pc \in Over)

\* held only from challenged or ticked at the deadline. Mutant ClearWait
\* fails it.
HeldLate ==
    [][verdict' = "held" /\ verdict # "held" =>
           stage \in {"challenged", "ticked"} /\ late]_vars

\* One tick at most, of a shown box, in challenged, from a look begun before
\* the deadline. Mutant OneTick fails it.
TickOnce ==
    [][ticks' # ticks =>
           ticks = 0 /\ stage = "challenged" /\ shown /\ ~late]_vars

\* A run that returns cleared or open hands over the deciding main-frame
\* Document request's lines from its last hop's ExtraInfo; held hands none.
\* Mutants SecFetch (KnownReqs), LastHopCheck and QueueFirst fail it.
LinesRight ==
    pc = "returned" =>
        IF verdict \in {"cleared", "open"}
        THEN /\ request \in Navs
             /\ handed = <<request, hopsN[request]>>
        ELSE handed = NoLines

\* The page's crash or detach, read by ON-EVENT or by Page.navigate's wait,
\* before done, ends the run in the step that read it, thrown, never held.
\* Mutants CrashCue, NavDetach and NavCrash fail it.
GoneEnds == fatal => pc = "thrown"
=============================================================================
