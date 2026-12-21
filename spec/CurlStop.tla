------------------------------ MODULE CurlStop ------------------------------
\* A stop heard while the main thread waits behind CURL's loop
\* (src/lib/net/curl.f, src/lib/net/model.f), for a program that set
\* PROCESS:STOP-FD and PROCESS:STOP (src/lib/process.f) before it started the
\* loop. Two threads share CURL's private stop latch: the loop task and the
\* main thread, one park (TASK:WAIT, src/lib/task.f) serving every wait on
\* it: any wait takes the hint, whoever posted it. The park holds at most
\* one hint (TaskPark.tla): a post while it holds one changes nothing, and a
\* wait that takes the hint clears it. TaskPark's take and clear are one
\* step here: a hint that comes between them, which the code drops, is the
\* same hint coming just before the take, since the thread reads the latch
\* and the request only after the clear.
\* A WAKE's CAS and its post are one step too: while the post is in flight a
\* WAIT blocks and another WAKE changes nothing, as after it, and the waker
\* goes on to post (TaskPark's Spec).
\*
\* The loop: while the latch is clear its poll (POLL-ALONE, or POLL-JOINED
\* beside libcurl-impersonate's descriptors) carries STOP-FD as one more
\* extra descriptor; while it is set the poll leaves it out, so a descriptor
\* that stays readable cannot spin the loop. The set is built from the latch
\* read as the poll is set up. The poll ends when a descriptor it carries is
\* readable, when a wake (curl_multi_wakeup) is pending, a wake with no poll
\* running ending the next poll at once, or when a transfer moves or its
\* wait runs out (TRANSFER-POLL-MS while a transfer is in flight), which
\* nothing makes happen. A poll that came back with STOP-FD readable sets
\* the latch, then wakes the main thread (TASK:WAKE of the null TCB).
\*
\* The main thread waits in CURL:NEXT-TAKE, CURL:AWAIT or MODEL's REST-PARK,
\* the asking waits: each turn asks (CURL:STOP-ASK) and takes the answered
\* request and leaves, else, with the latch clear, parks. NEXT-TAKE and AWAIT
\* ask before they look at the request, so a turn that finds both the latch
\* set and the request answered may do either. An ask that finds the latch
\* set runs PROCESS:STOP there, and in a finally clears the latch, then wakes
\* the loop under CURL-LOCK so its next poll carries STOP-FD again. A hook
\* that returns may have parked and taken a hint the wait was owed, so
\* STOP-ASK then posts the main thread's park (TASK:WAKE of the null TCB);
\* a hook that throws posts nothing. The wait goes on: NEXT-TAKE and AWAIT
\* look at the request after their ask, before they park; REST-PARK parks
\* after its ask, and the post ends that park at once. Between its waits
\* the main thread works and may park elsewhere (a gate, another library's
\* wait), which takes a hint the loop posted for the stop.
\*
\* The hook (PROCESS:STOP), which may park and take the hint pending, the
\* answer's included, takes the signal that made STOP-FD
\* readable and returns, and the wait goes on; or ends the process
\* (SIGNAL:DIE-OF), with
\* no finally after it; or throws, taking the signal or not, and the wait's
\* unwind (CURL gives the transfer up, MODEL lands the call, AGENT:CLOSE
\* cancels and awaits) may wait again; or returns without taking it. The code
\* it throws is never one a caller retries (PROCESS:STOP's doc), so the throw
\* ends a retrying caller's wait rather than starting another.
\*
\* A stop's arrival makes STOP-FD readable until the hook, or another taker
\* (a capture's poll, SIGNAL:TAKE), takes it: two stops pending are one
\* readable descriptor here. The request's answer, or
\* the rest falling due, ends a wait; a rest's park timing out comes back to
\* the ask as a park that took a hint does, and is left out. Only the main
\* thread asks: a worker task's wait is ended by the halt its program sends,
\* which this does not model.
EXTENDS Naturals

\* Stops: the stops that arrive. Waits: the asking waits the main thread
\* enters, its unwind's included. Skips: the hook runs that do not take the
\* signal. AskFirst, ClearFirst, Rewake, Post and SetFirst are TRUE in the
\* code; each FALSE is a mutant (see CurlStop-*.cfg).
CONSTANTS Stops, Waits, Skips, AskFirst, ClearFirst, Rewake, Post,
          SetFirst

\* sig: STOP-FD is readable. arrived: the stops that have arrived. latch:
\* CURL's stop latch, set: a stop heard and not yet answered.
\* lpc: the loop's step; fdIn: the poll it is in carries STOP-FD; lwake: a
\* wake of the loop is pending.
\* mpc: the main thread's step; hints: the hint its park holds, 0 or 1;
\* answered: the request of its wait is answered; waits: the asking waits it
\* entered; skips: the hook runs that left the signal; after: where the
\* hook's finally goes on, the wait or the unwind.
VARIABLES sig, arrived, latch,
          lpc, fdIn, lwake,
          mpc, hints, answered, waits, skips, after
vars == <<sig, arrived, latch, lpc, fdIn, lwake,
          mpc, hints, answered, waits, skips, after>>

\* Main thread steps: work, between waits; ask, the turn of an asking wait
\* before its park; park, parked in it; woke, back from it (mutant only);
\* hook, PROCESS:STOP running; fin1 and fin2, the hook's finally; unwind,
\* after the hook threw; dead, the process ended.
MPCs == {"work", "ask", "park", "woke", "hook", "fin1", "fin2", "unwind",
         "dead"}
\* The main thread is in an asking wait.
Waiting == {"ask", "park", "woke"}
\* The main thread is in an asking wait or in the hook one runs.
InWait == Waiting \cup {"hook", "fin1", "fin2"}

Init ==
    /\ sig = FALSE
    /\ arrived = 0
    /\ latch = FALSE
    /\ lpc = "build"
    /\ fdIn = FALSE
    /\ lwake = FALSE
    /\ mpc = "work"
    /\ hints = 0
    /\ answered = FALSE
    /\ waits = 0
    /\ skips = 0
    /\ after = "wait"

Live == mpc # "dead"

\* ---- The outside

\* A stop arrives: STOP-FD becomes readable. Not fair.
Arrive ==
    /\ Live
    /\ ~sig
    /\ arrived < Stops
    /\ sig' = TRUE
    /\ arrived' = arrived + 1
    /\ UNCHANGED <<latch, lpc, fdIn, lwake, mpc, hints, answered, waits,
                   skips, after>>

\* Another taker, a capture's poll or SIGNAL:TAKE, takes the signal. Not
\* fair.
Taken ==
    /\ Live
    /\ sig
    /\ sig' = FALSE
    /\ UNCHANGED <<arrived, latch, lpc, fdIn, lwake, mpc, hints, answered,
                   waits, skips, after>>

\* ---- The loop task

\* The poll set is built from the latch: STOP-FD only while it is clear.
Build ==
    /\ Live
    /\ lpc = "build"
    /\ fdIn' = ~latch
    /\ lpc' = "poll"
    /\ UNCHANGED <<sig, arrived, latch, lwake, mpc, hints, answered, waits,
                   skips, after>>

\* What the poll's end leads to: STOP-FD readable in the set is heard.
PollTo == IF fdIn /\ sig THEN "set" ELSE "build"

\* curl_multi_poll ends: a carried descriptor readable or a wake pending,
\* which it takes.
PollEnd ==
    /\ Live
    /\ lpc = "poll"
    /\ (fdIn /\ sig) \/ lwake
    /\ lwake' = FALSE
    /\ lpc' = PollTo
    /\ UNCHANGED <<sig, arrived, latch, fdIn, mpc, hints, answered, waits,
                   skips, after>>

\* A transfer moves, or the poll's wait runs out (TRANSFER-POLL-MS while a
\* transfer is in flight), and ends the poll; a pending wake stays pending.
\* Not fair: a silent peer moves nothing, and with no transfer in flight the
\* wait does not run out.
Moved ==
    /\ Live
    /\ lpc = "poll"
    /\ lpc' = PollTo
    /\ UNCHANGED <<sig, arrived, latch, fdIn, lwake, mpc, hints, answered,
                   waits, skips, after>>

\* The poll heard STOP-FD: STOP-READ sets the latch, then wakes the main
\* thread. SetFirst FALSE wakes first. PollTo's "set" is the first of the
\* two steps either way.
SetLatch ==
    /\ Live
    /\ lpc = IF SetFirst THEN "set" ELSE "wake"
    /\ latch' = TRUE
    /\ lpc' = IF SetFirst THEN "wake" ELSE "build"
    /\ UNCHANGED <<sig, arrived, fdIn, lwake, mpc, hints, answered, waits,
                   skips, after>>

\* TASK:WAKE of the null TCB: the main thread's park is posted.
WakeMain ==
    /\ Live
    /\ lpc = IF SetFirst THEN "wake" ELSE "set"
    /\ hints' = 1
    /\ lpc' = IF SetFirst THEN "build" ELSE "wake"
    /\ UNCHANGED <<sig, arrived, latch, fdIn, lwake, mpc, answered, waits,
                   skips, after>>

\* The loop answers the wait's request, which posts the main thread's park,
\* while the main thread waits or runs the hook a wait's ask ran. Not fair:
\* a silent peer never answers.
Answer ==
    /\ Live
    /\ mpc \in InWait
    /\ ~answered
    /\ answered' = TRUE
    /\ hints' = 1
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, mpc, waits, skips,
                   after>>

\* ---- The main thread

\* An asking wait begins. Not fair.
Enter ==
    /\ mpc = "work"
    /\ waits < Waits
    /\ waits' = waits + 1
    /\ answered' = FALSE
    /\ mpc' = "ask"
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, hints, skips,
                   after>>

\* A park outside the asking waits takes a hint. Not fair.
OtherPark ==
    /\ mpc = "work"
    /\ hints > 0
    /\ hints' = hints - 1
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, mpc, answered,
                   waits, skips, after>>

\* A turn of the wait: the answer taken ends it, or CURL:STOP-ASK runs the
\* hook when the latch is set (NEXT-TAKE and AWAIT ask before they look at
\* the request, so with both either may come first); else the park.
Ask ==
    /\ mpc = "ask"
    /\ \/ answered /\ mpc' = "work"
       \/ AskFirst /\ latch /\ mpc' = "hook"
       \/ ~answered /\ ~(AskFirst /\ latch) /\ mpc' = "park"
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, hints, answered,
                   waits, skips, after>>

\* TASK:WAIT takes one hint and comes back to the turn's start.
Park ==
    /\ mpc = "park"
    /\ hints > 0
    /\ hints' = hints - 1
    /\ mpc' = IF AskFirst THEN "ask" ELSE "woke"
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, answered, waits,
                   skips, after>>

\* The mutant's ask, after the park.
Woke ==
    /\ mpc = "woke"
    /\ mpc' = IF latch THEN "hook" ELSE "ask"
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, hints, answered,
                   waits, skips, after>>

\* PROCESS:STOP: takes the signal or, within Skips, leaves it; returns,
\* throws or ends the process. Its parks may take the hint pending.
Hook ==
    /\ mpc = "hook"
    /\ hints' \in 0..hints
    /\ \/ /\ mpc' = "dead"
          /\ sig' = FALSE
          /\ UNCHANGED <<skips, after>>
       \/ /\ \E a \in {"wait", "unwind"} :
                /\ after' = a
                /\ \/ /\ sig' = FALSE
                      /\ UNCHANGED skips
                   \/ /\ skips < Skips
                      /\ skips' = skips + 1
                      /\ UNCHANGED sig
          /\ mpc' = "fin1"
    /\ UNCHANGED <<arrived, latch, lpc, fdIn, lwake, answered, waits>>

\* The finally: clear the latch, then wake the loop (curl_multi_wakeup
\* under CURL-LOCK). ClearFirst FALSE wakes first; Rewake FALSE never wakes.
Clear ==
    /\ latch' = FALSE
    /\ UNCHANGED lwake
Rearm ==
    /\ lwake' = (Rewake \/ lwake)
    /\ UNCHANGED latch

Fin1 ==
    /\ mpc = "fin1"
    /\ IF ClearFirst THEN Clear ELSE Rearm
    /\ mpc' = "fin2"
    /\ UNCHANGED <<sig, arrived, lpc, fdIn, hints, answered, waits, skips,
                   after>>

\* The finally ends. After a hook that returned, STOP-ASK posts the main
\* thread's park, since the hook's parks may have taken the hint the wait
\* was owed, and the wait goes on: to its turn's start (NEXT-TAKE and AWAIT
\* look at the request after their ask) or to its park (REST-PARK parks
\* after its ask). A hook that threw posts nothing and unwinds. Post FALSE
\* drops the post. The post is the main thread's own next step, and a post
\* commutes with every other step, so it rides this one.
Fin2 ==
    /\ mpc = "fin2"
    /\ IF ClearFirst THEN Rearm ELSE Clear
    /\ IF after = "wait"
          THEN /\ mpc' \in {"ask", "park"}
               /\ hints' = IF Post THEN 1 ELSE hints
          ELSE /\ mpc' = "unwind"
               /\ UNCHANGED hints
    /\ UNCHANGED <<sig, arrived, lpc, fdIn, answered, waits, skips, after>>

\* The unwind waits again, within Waits, or goes back to work.
Unwind ==
    /\ mpc = "unwind"
    /\ \/ /\ waits < Waits
          /\ waits' = waits + 1
          /\ answered' = FALSE
          /\ mpc' = "ask"
       \/ /\ mpc' = "work"
          /\ UNCHANGED <<waits, answered>>
    /\ UNCHANGED <<sig, arrived, latch, lpc, fdIn, lwake, hints, skips,
                   after>>

\* The process has ended; this step keeps TLC from calling it a deadlock.
Ended ==
    /\ mpc = "dead"
    /\ UNCHANGED vars

Loop == Build \/ PollEnd \/ SetLatch \/ WakeMain
Main == Ask \/ Park \/ Woke \/ Hook \/ Fin1 \/ Fin2 \/ Unwind

Next ==
    \/ Arrive \/ Taken \/ Answer \/ Moved \/ Enter \/ OtherPark
    \/ Loop \/ Main
    \/ Ended

\* The loop's steps and the main thread's steps in and after a wait are
\* fair; a stop's arrival, another taker's take, an answer, a transfer's
\* move, the start of a wait and a park outside the waits are not.
Fairness ==
    /\ WF_vars(Build) /\ WF_vars(PollEnd) /\ WF_vars(SetLatch)
    /\ WF_vars(WakeMain)
    /\ WF_vars(Ask) /\ WF_vars(Park) /\ WF_vars(Woke) /\ WF_vars(Hook)
    /\ WF_vars(Fin1) /\ WF_vars(Fin2) /\ WF_vars(Unwind)

Spec == Init /\ [][Next]_vars /\ Fairness

\* ---- Properties

TypeOK ==
    /\ sig \in BOOLEAN
    /\ arrived \in 0..Stops
    /\ latch \in BOOLEAN
    /\ lpc \in {"build", "poll", "set", "wake"}
    /\ fdIn \in BOOLEAN
    /\ lwake \in BOOLEAN
    /\ mpc \in MPCs
    /\ hints \in 0..1
    /\ answered \in BOOLEAN
    /\ waits \in 0..Waits
    /\ skips \in 0..Skips
    /\ after \in {"wait", "unwind"}

\* The loop never polls STOP-FD while the latch is set.
NoPollWhileSet == (lpc = "poll" /\ fdIn) => ~latch

\* A stop pending while the main thread is in an asking wait runs the hook,
\* unless the wait ends first or another taker takes the signal.
Heard ==
    (sig /\ mpc \in Waiting) ~> (mpc \in {"hook", "work", "dead"} \/ ~sig)

\* An answered wait ends: the answer is taken, or the hook's throw unwinds,
\* or the process ends; a hook that took the answer's hint does not leave
\* the wait parked.
AnswerEnds ==
    (answered /\ mpc \in Waiting) ~> (mpc \in {"work", "unwind", "dead"})

\* Re-arming is not lost: a stop pending with the latch clear is heard (the
\* latch set), or taken, unless the process ends.
Rearmed == (sig /\ ~latch) ~> (latch \/ ~sig \/ mpc = "dead")

=============================================================================
