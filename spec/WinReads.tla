------------------------------ MODULE WinReads ------------------------------
\* One task's pipe reads on Windows (src/lib/aio/windows.f and POLL in
\* src/lib/os-file/windows.f) when every OVERLAPPED the task begins a read on
\* carries the task's one manual-reset read event R. The task arms and disarms
\* AIO slots (Q-ARM, Q-DISARM), waits on its queue (Q-WAIT) and polls (POLL),
\* one at a time; other tasks set its auto-reset wake event (TASK:WAKE), as an
\* armed socket does when it becomes ready (WSAEventSelect).
\*
\* A read is FREE, PENDING, a read the kernel holds, or ENDED. ReadFile
\* resets R as it begins and the read ends as it began (SLOT-OPEN's early
\* revents) or stays PENDING. The kernel ends a PENDING read at any time:
\* bytes, hang-up, CancelIoEx or the close of the last handle. It writes the
\* OVERLAPPED's Internal, which ENDED? reads with GetOverlappedResult(bWait=0),
\* and then sets R; owed counts the SetEvents written but not yet done. Only
\* the task frees a read, and only once ENDED: SLOT-TAKE, a re-arm, Q-DISARM,
\* POLL's DISARM.
\*
\* Q-WAIT: SOCKETS, RESET (ResetEvent R), SCAN, then RETURN when it took an
\* event, else WAIT on {wake, R}, SCAN, SOCKETS, RETURN. SOCKETS and SCAN
\* share one TAKE of Batch events; ended slots past it stay ENDED for the next
\* call. The wake is reported apart from the batch and consumed by the wait,
\* by WaitForMultipleObjects or by a zero wait on it.
\*
\* OVL-CANCEL, the cancel loop: CancelIoEx, then ResetEvent R; return if the
\* read is ENDED; else wait on R and loop. R is shared, so a wake may be
\* another read's.
\*
\* POLL, one pass: ResetEvent R, so an AIO read that ended earlier does not
\* end the wait at once; ReadFile on R for each POLLIN row, one at a time;
\* then for an in-flight write a RegisterWaitForSingleObject of wake-entry,
\* which sets R when the write's own event is set; a write no longer in
\* flight answers at once. Then a scan of its reads with ENDED?, needed
\* because a later row's ReadFile resets R after an earlier row's read ended;
\* then a wait on {R}; UnregisterWaitEx(INVALID_HANDLE_VALUE), after which no
\* callback runs; and the cancel loop and free of each read.
\*
\* SCAN is one step. Its per-slot reads of Internal commute with the
\* kernel's steps, which touch only PENDING reads and R, so a read that ends
\* mid-scan is one that ended before or after it. Every wait may time out;
\* the cancel loop's never does. A completion's two steps, a callback and
\* the wake are the steps of other threads.
EXTENDS Naturals, FiniteSets

\* NSlots AIO slots and NPoll POLLIN rows a POLL may arm. Batch is the TAKE
\* one Q-WAIT takes. MaxArms bounds Q-ARM's reads, MaxPolls the POLL calls,
\* MaxWakes the TASK:WAKEs and MaxSocks the sockets made ready; each read
\* ends at most once, so these bound the completions.
CONSTANTS NSlots, NPoll, Batch, MaxArms, MaxPolls, MaxWakes, MaxSocks

Slots == 1..NSlots
PollReads == (NSlots + 1)..(NSlots + NPoll)
Reads == Slots \cup PollReads
States == {"FREE", "PENDING", "ENDED"}
NoRead == 0

\* pc: the task's place. Q-WAIT: sockets, reset, scan, wait, scan2,
\* sockets2. Cancel loop: creset, ctest, cwait, cret (returned, the read
\* not yet freed). POLL: preset, parm, pwrite, pscan, pwait, punreg, pdisarm.
Places == {"idle", "sockets", "reset", "scan", "wait", "scan2", "sockets2",
           "creset", "ctest", "cwait", "cret",
           "preset", "parm", "pwrite", "pscan", "pwait", "punreg", "pdisarm"}

\* rd: each read's state. r: R signalled. wake: the wake event signalled.
\* owed: completions whose SetEvent R is still to come. sock: a selected
\* socket ready. count: the events this Q-WAIT took. cr, back: the read the
\* cancel loop runs on and where it returns. toArm: POLL's rows still to
\* arm; ready: POLL found a write no longer in flight. wst: POLL's write
\* none, in flight or ended; reg: its wait none, registered or run.
VARIABLES pc, rd, r, wake, owed, sock, count, cr, back, toArm, ready,
          wst, reg, arms, polls, wakes, socks

vars == <<pc, rd, r, wake, owed, sock, count, cr, back, toArm, ready,
          wst, reg, arms, polls, wakes, socks>>

Min(a, b) == IF a < b THEN a ELSE b

Init ==
    /\ pc = "idle"
    /\ rd = [x \in Reads |-> "FREE"]
    /\ r = FALSE
    /\ wake = FALSE
    /\ owed = 0
    /\ sock = FALSE
    /\ count = 0
    /\ cr = NoRead
    /\ back = "idle"
    /\ toArm = {}
    /\ ready = FALSE
    /\ wst = "none"
    /\ reg = "none"
    /\ arms = 0
    /\ polls = 0
    /\ wakes = 0
    /\ socks = 0

\* ReadFile on read x: R reset, the read PENDING or ended as it began.
Begin(x) ==
    /\ r' = FALSE
    /\ \E st \in {"PENDING", "ENDED"} : rd' = [rd EXCEPT ![x] = st]

\* ---- the other threads: the kernel, the pool, other tasks

Complete(x) ==
    /\ rd[x] = "PENDING"
    /\ rd' = [rd EXCEPT ![x] = "ENDED"]
    /\ owed' = owed + 1
    /\ UNCHANGED <<pc, r, wake, sock, count, cr, back, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

Signal ==
    /\ owed > 0
    /\ r' = TRUE
    /\ owed' = owed - 1
    /\ UNCHANGED <<pc, rd, wake, sock, count, cr, back, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

WriteEnd ==
    /\ wst = "flight"
    /\ wst' = "ended"
    /\ UNCHANGED <<pc, rd, r, wake, owed, sock, count, cr, back, toArm, ready,
                   reg, arms, polls, wakes, socks>>

\* wake-entry: SetEvent(R) once the write's event is set.
Callback ==
    /\ reg = "armed"
    /\ wst = "ended"
    /\ r' = TRUE
    /\ reg' = "run"
    /\ UNCHANGED <<pc, rd, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   arms, polls, wakes, socks>>

Wake ==
    /\ wakes < MaxWakes
    /\ wake' = TRUE
    /\ wakes' = wakes + 1
    /\ UNCHANGED <<pc, rd, r, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, socks>>

SockReady ==
    /\ socks < MaxSocks
    /\ ~sock
    /\ sock' = TRUE
    /\ wake' = TRUE
    /\ socks' = socks + 1
    /\ UNCHANGED <<pc, rd, r, owed, count, cr, back, toArm, ready, wst, reg,
                   arms, polls, wakes>>

\* ---- Q-ARM and Q-DISARM

\* A PENDING slot is kept, with no step; an ENDED one is freed and read again.
QArm(s) ==
    /\ pc = "idle"
    /\ arms < MaxArms
    /\ rd[s] # "PENDING"
    /\ Begin(s)
    /\ arms' = arms + 1
    /\ UNCHANGED <<pc, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, polls, wakes, socks>>

QDisarm(s) ==
    /\ pc = "idle"
    /\ rd[s] # "FREE"
    /\ pc' = "creset"
    /\ cr' = s
    /\ back' = "idle"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

\* ---- the cancel loop

CReset ==
    /\ pc = "creset"
    /\ r' = FALSE
    /\ pc' = "ctest"
    /\ UNCHANGED <<rd, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

CTest ==
    /\ pc = "ctest"
    /\ pc' = IF rd[cr] = "ENDED" THEN "cret" ELSE "cwait"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

CWait ==
    /\ pc = "cwait"
    /\ r
    /\ pc' = "creset"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

CFree ==
    /\ pc = "cret"
    /\ rd' = [rd EXCEPT ![cr] = "FREE"]
    /\ pc' = back
    /\ cr' = NoRead
    /\ UNCHANGED <<r, wake, owed, sock, count, back, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

\* ---- Q-WAIT

QWait ==
    /\ pc = "idle"
    /\ pc' = "sockets"
    /\ count' = 0
    /\ UNCHANGED <<rd, r, wake, owed, sock, cr, back, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

\* The ready socket, when the batch has room, then pc goes to next.
TakeSock(next) ==
    /\ IF sock /\ count < Batch
          THEN sock' = FALSE /\ count' = count + 1
          ELSE UNCHANGED <<sock, count>>
    /\ pc' = next
    /\ UNCHANGED <<rd, r, wake, owed, cr, back, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

Sockets == pc = "sockets" /\ TakeSock("reset")
Sockets2 == pc = "sockets2" /\ TakeSock("idle")

QReset ==
    /\ pc = "reset"
    /\ r' = FALSE
    /\ pc' = "scan"
    /\ UNCHANGED <<rd, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

\* SLOT-TAKE of ended slots while the batch has room; then pc goes to next
\* with the count taken in all.
TakeSlots(next(_)) ==
    LET ended == {s \in Slots : rd[s] = "ENDED"}
        n == Min(Batch - count, Cardinality(ended))
    IN /\ \E took \in SUBSET ended :
              /\ Cardinality(took) = n
              /\ rd' = [x \in Reads |-> IF x \in took THEN "FREE" ELSE rd[x]]
       /\ count' = count + n
       /\ pc' = next(count + n)
       /\ UNCHANGED <<r, wake, owed, sock, cr, back, toArm, ready, wst, reg,
                      arms, polls, wakes, socks>>

Scan == pc = "scan" /\ TakeSlots(LAMBDA n : IF n > 0 THEN "idle" ELSE "wait")
Scan2 == pc = "scan2" /\ TakeSlots(LAMBDA n : "sockets2")

QWaitEnd ==
    /\ pc = "wait"
    /\ r \/ wake
    /\ wake' = FALSE
    /\ pc' = "scan2"
    /\ UNCHANGED <<rd, r, owed, sock, count, cr, back, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

\* A timed-out Q-WAIT returns what it took; POLL disarms.
Timeout ==
    /\ pc \in {"wait", "pwait"}
    /\ pc' = IF pc = "wait" THEN "idle" ELSE "punreg"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

\* ---- POLL

Poll ==
    /\ pc = "idle"
    /\ polls < MaxPolls
    /\ \E rows \in SUBSET PollReads : toArm' = rows
    /\ ready' = FALSE
    /\ pc' = "preset"
    /\ polls' = polls + 1
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, wst, reg, arms,
                   wakes, socks>>

PReset ==
    /\ pc = "preset"
    /\ r' = FALSE
    /\ pc' = "parm"
    /\ UNCHANGED <<rd, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

PArm ==
    /\ pc = "parm"
    /\ IF toArm = {}
          THEN /\ pc' = "pwrite"
               /\ UNCHANGED <<rd, r, toArm>>
          ELSE /\ \E p \in toArm : Begin(p) /\ toArm' = toArm \ {p}
               /\ UNCHANGED pc
    /\ UNCHANGED <<wake, owed, sock, count, cr, back, ready, wst, reg, arms,
                   polls, wakes, socks>>

\* No POLLOUT row; a write in flight, its wait registered; or a write no
\* longer in flight, which answers.
PWrite ==
    /\ pc = "pwrite"
    /\ \/ UNCHANGED <<wst, reg, ready>>
       \/ wst' = "flight" /\ reg' = "armed" /\ UNCHANGED ready
       \/ ready' = TRUE /\ UNCHANGED <<wst, reg>>
    /\ pc' = "pscan"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, arms,
                   polls, wakes, socks>>

PScan ==
    /\ pc = "pscan"
    /\ pc' = IF ready \/ \E p \in PollReads : rd[p] = "ENDED"
                THEN "punreg" ELSE "pwait"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

PWaitEnd ==
    /\ pc = "pwait"
    /\ r
    /\ pc' = "punreg"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, ready, wst,
                   reg, arms, polls, wakes, socks>>

PUnreg ==
    /\ pc = "punreg"
    /\ reg' = "none"
    /\ wst' = "none"
    /\ pc' = "pdisarm"
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, cr, back, toArm, ready,
                   arms, polls, wakes, socks>>

PDisarm ==
    /\ pc = "pdisarm"
    /\ IF \E p \in PollReads : rd[p] # "FREE"
          THEN \E p \in PollReads :
                   /\ rd[p] # "FREE"
                   /\ cr' = p
                   /\ back' = "pdisarm"
                   /\ pc' = "creset"
          ELSE pc' = "idle" /\ UNCHANGED <<cr, back>>
    /\ UNCHANGED <<rd, r, wake, owed, sock, count, toArm, ready, wst, reg,
                   arms, polls, wakes, socks>>

Task ==
    \/ \E s \in Slots : QArm(s) \/ QDisarm(s)
    \/ CReset \/ CTest \/ CWait \/ CFree
    \/ QWait \/ Sockets \/ QReset \/ Scan \/ QWaitEnd \/ Scan2 \/ Sockets2
    \/ Timeout
    \/ Poll \/ PReset \/ PArm \/ PWrite \/ PScan \/ PWaitEnd \/ PUnreg
    \/ PDisarm

Others ==
    \/ \E x \in Reads : Complete(x)
    \/ Signal \/ WriteEnd \/ Callback \/ Wake \/ SockReady

Next == Task \/ Others

Spec == Init /\ [][Next]_vars

-----------------------------------------------------------------------------
\* Properties

TypeOK ==
    /\ pc \in Places
    /\ rd \in [Reads -> States]
    /\ r \in BOOLEAN
    /\ wake \in BOOLEAN
    /\ owed \in 0..(MaxArms + MaxPolls * NPoll)
    /\ sock \in BOOLEAN
    /\ count \in 0..Batch
    /\ cr \in Reads \cup {NoRead}
    /\ back \in {"idle", "pdisarm"}
    /\ toArm \subseteq PollReads
    /\ ready \in BOOLEAN
    /\ wst \in {"none", "flight", "ended"}
    /\ reg \in {"none", "armed", "run"}
    /\ (pc \in {"creset", "ctest", "cwait", "cret"}) = (cr # NoRead)

\* The callback is due: its write ended and its wait is still registered.
CallbackDue == reg = "armed" /\ wst = "ended"

\* No lost wake: the task waits only when nothing it waits for has ended and
\* the wake is clear, or R or the wake is set or a SetEvent of R is to come.
NoLostWake ==
    /\ pc = "wait" /\ (\E s \in Slots : rd[s] = "ENDED")
           => r \/ wake \/ owed > 0
    /\ pc = "cwait" /\ rd[cr] = "ENDED" => r \/ owed > 0
    /\ pc = "pwait" /\ (wst = "ended" \/ \E p \in PollReads : rd[p] = "ENDED")
           => r \/ owed > 0 \/ CallbackDue

\* The cancel loop returns only when its read has ended.
CancelEnded == pc = "cret" => rd[cr] = "ENDED"

\* No PENDING read is freed: the kernel still writes its OVERLAPPED.
NoPendingFreed ==
    [][\A x \in Reads : rd[x] = "PENDING" => rd'[x] # "FREE"]_vars
=============================================================================
