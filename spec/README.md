# Specs

This directory holds TLA+ specs of Habu's state machines. Each spec is checked
through a `.cfg` in this directory before a change to the code it models lands.
They are plain TLA+ with standard modules only, checked by TLC from TLA+
tools 1.8.0. A citation of a source line is `WORD path:N`, as
`test/spec-cite-test.f` states and checks; a change to a cited file runs it
(`bin/hb --load test/run.f -- spec-cites`) before it lands.

## Httpc

`Httpc.tla` models one HTTPC conn (`src/lib/net/httpc.f`) as its LIFECYCLE
table runs it, with its caller and its peer. The caller SENDs from any rest, a
request marked or not, resumes with NEXT from `sent` or `partway`, and may
CLOSE at any rest, which hangs up and rests the conn at `down`; the peer may
close the connection or send bytes nobody asked for at any time. Every wait
ends, with bytes or at a deadline, so every sense that reads or writes may
answer `failed`; a wait with no deadline on a silent peer is left out. It
proves that a request is written at most once per SEND; that a write goes to
the one socket held, dialed by that SEND's run or probed quiet by it, carrying
no unread answer; that a connection is written to again only after an answer
framed by status, length or chunks was read whole; that every rest holds zero
or one socket, `closed` and `down` hold none and a rest that holds the
connection idle holds one; and that every run from `starting`, `heading` or
`reading` reaches a FINAL row. The bounds are two addresses a name resolves to
and two pieces a body has. Two interim heads before an answer's head stand for
the code's bound, interim heads that together fit the room, else `oversize`:
the proof that every run reaches a FINAL row rests on it.

`HttpcFollows.tla` ties the model to the code's table: every step that moves
the machine or runs a line is one line of `HttpcTable.tla` or a SEND, NEXT or
CLOSE at a rest, and every line's step moves as the line says. `src/lib/net/httpc-test.f` keeps `HttpcTable.tla`
equal to the LIFECYCLE table as TEST-FSM:TABLE-MODULE renders it, on every run
of the test. `HttpcFollows.cfg` checks Httpc's properties and Follows in one
run.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/HttpcFollows.cfg spec/HttpcFollows.tla
```

A pass ends "Model checking completed. No error has been found."

## HttpcLookup

`HttpcLookup.tla` models HTTPC's name lookup (`src/lib/net/httpc.f`): each
SEND's RESOLVE first reaps ORPHANS, then makes a query, its eventfd and a
task that runs getaddrinfo, and waits on the eventfd within the deadlines.
The task and SEND each make one CAS on the query's stage; the task's from
asked to answered is followed by its eventfd write, SEND's from asked to
left by nothing more. Whichever side loses gives the query back: SEND
releases the task that answered with KILL and frees the task, the eventfd
and the query, the list going to the conn; a task that finds itself left
frees the list, closes the eventfd, reaps ORPHANS and pushes its query
there, for the next RESOLVE, or a later SEND's, to KILL and free. The wait
ends when the eventfd is written or at the deadline, each followed by SEND's
CAS. It proves that no query is touched once given up, nothing is given
back twice, no eventfd is written once closed, and no query goes back both
ways; that a KILL waits only on a task past its last shared step; that,
under fairness of every step but getaddrinfo's return, a SEND past idle, in
its REAP, its wait or its TAKE, comes back to idle, so RESOLVE ends by its
deadline whatever getaddrinfo does (`HttpcLookup-bounded.cfg`); and, under
fairness, that every query, task, eventfd and list is given back. The bound
is two lookups, so the second's RESOLVE reaps the first. Left out: SENDs on
other conns and tasks, each another taker and pusher of ORPHANS as the
lookup tasks here are; a host that is an address, which RESOLVE answers
after its REAP on the SEND's own task with no lookup task and so adds no
coordination, as a later SEND's bare reap here; and a task that cannot
start, which gives back what ASK made on the SEND's own task.

`HttpcLookup.cfg` and `HttpcLookup-bounded.cfg` each find 1,014 distinct
states, depth 25. Mutants must fail, each a copy with one change; the rows
are an explorer's. A TAKE that frees the query without waiting for the
task's end fails Safe (level 9: the task's write touches the freed query
and writes the closed eventfd), and so does a REAP that leaves ORPHANS as
it was (level 18: a second taker KILLs a task already given back). A SEND
that takes the query without its CAS fails KillPast (level 5), as do an
ORPHAN that pushes its query before it KILLs and frees what it took (level
9) and a SEND that pushes the query it leaves onto ORPHANS itself (level
6). Under `HttpcLookup-bounded.cfg` the first and last of these fail
Bounded, as does a wait that cannot end while getaddrinfo runs, on which
every property of `HttpcLookup.cfg` holds. An ORPHAN that leaves the
eventfd open fails GivenBack and only it.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/HttpcLookup.cfg spec/HttpcLookup.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/HttpcLookup-bounded.cfg spec/HttpcLookup.tla
```

A pass ends "Model checking completed. No error has been found."

## Pg

`Pg.tla` models one PG connection's exchange (`src/lib/pg.f`) as its EXCHANGE
table moves it, with its owner task and the server. The owner opens an attempt
from `closed`, sends from `idle`, waits on an attempt, a statement or a copy,
and closes at any time; libpq takes a send or rejects it, and a rejected send
closes the connection. A wait ends when the attempt connects, the statement's
last result is read, its first starts a copy, a copy's row or flush arrives,
or the connection is lost or rejected, which closes it. It proves that at most
one statement is pending; that a statement is sent only from `idle`; that
every wait ends `idle`, `copying` or `closed`, and does end; and that a closed
connection, a lost one included, takes no send. Every wait ending rests on the
server or the OS ending it: AWAIT, and a scope's wait on a connection with no
bound, have none. Another task's CANCEL only reads the exchange and is left
out.

`PgFollows.tla` ties the model to the code's table: every step that moves the
exchange is one line of `PgTable.tla`, and every line's step moves as the line
says; no step runs an OUT-OF-TURN line: IDLE-CHECK and POLL-SLOT test the
exchange first, the open move takes a slot just claimed free, so `closed`, and
the unsent and copy moves follow the send; the spec does not check this.
`src/lib/pg-test.f` keeps `PgTable.tla` equal to the EXCHANGE
table as TEST-FSM:TABLE-MODULE renders it, on every run of the test.
`PgFollows.cfg` checks Pg's properties and Follows in one run.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/PgFollows.cfg spec/PgFollows.tla
```

A pass ends "Model checking completed. No error has been found."

## PgPipe

`PgPipe.tla` models the flights of one session's WITH-PIPELINE or
WITH-KEPT-PIPELINE (`src/lib/pg.f`) as RUN-PIPE runs each and its DRAIN-PIPE
table moves it, with the owner task, the session's statements and the server.
The owner reserves a result for each of a flight's statements, enters pipeline
mode, sends them behind one Sync and drains libpq's answers; at rest the next
flight starts. A WITH-PIPELINE statement is one unnamed send; a kept flight
sends an unheld text as Parse then Bind+Execute and a text held, or Parsed
earlier in the flight, as Bind+Execute alone, and a flight that Parses may
Close held texts it does not bind. Every kept flight also Closes each name of
the session's to-close set; all Closes go ahead of every other send. The
session holds each text in the client's map, unheld, parsing, held or closing
under a name, and the to-close set; the server holds its set of names. A held
name whose Bind+Execute reads an error leaves the map for the to-close set; a
Close that reads COMMAND_OK takes its name from the set, a failed or skipped
one keeps it; the pool's reset and a closed connection empty the map, the set
and the server's. The server answers each send in order, kept or failed, fails
a Bind+Execute of a name it lacks or invalidated, skips every send after a
failure up to the Sync, and may fail the Sync's implicit commit when none
failed. At any step the environment may remove a server statement (DEALLOCATE,
DISCARD) or invalidate one (a result type change). The owner may exit, by a
halt, a throw, the deadline or a lost connection, at any point, the body's
throw included. It proves that the body is handed results only after the
Sync's result; that it sees each statement's result in order, or only the
first failure, a statement's, a Parse's, or the Sync's or a Close's as the
Sync's, and all of them when the flight returns; that after a failure no later
statement's result is kept; that an exit in pipeline mode closes the
connection and one before or after it leaves the connection idle; that every
reserved result, and the result libpq last handed over, is cleared at the end,
delivered or not; that every flight ends, synced or closed; that libpq's
answers never go against the drain's order, so no OUT-OF-STEP line runs; that
at rest the held names and the to-close names are apart and together equal
the server's set, but for names the environment removed, no entry parsing or
closing; that a Bind names a name held as the flight started and not Closed in
it, or Parsed earlier in it, so never a to-close one; that a Bind+Execute that
reads an error, a removed or invalidated name's included, leaves the map and
puts its name in the to-close set; that a Parse names nothing the server holds
or the session has to close; that a failed or skipped Parse holds nothing;
that a text held under a removed or invalidated name is bound again under a
new name by a flight that returns with no failure, after the one flight whose
Bind of it fails, unless the connection closes; and that every to-close name
is Closed in the end. The last two rest on fairness: a flight binding any one
text keeps coming, and the bounds below make the server's made-up failures, the
exits and the environment's acts finite. Transaction status is left out:
rollback is the caller's. So are another task's CANCEL, what the server does
after the close and when an entry was last used. The bounds are two texts and
two statements, each flight choosing one or two, a text each, held or not; one
made-up server failure, one exit and one removal or invalidation in a
behaviour.

`PgPipeFollows.tla` ties the model to the code's table as `PgFollows.tla`
does for EXCHANGE: every step that moves the drain or reads an answer, but
the one that starts the next flight's drain, is one line of
`PgPipeTable.tla`, and every line's step moves as the line says; a NEXT-HEAD
line's step moves to `reading` while a statement is unanswered and to
`syncing` after the last. `src/lib/pg-test.f` keeps `PgPipeTable.tla`
equal to the DRAIN-PIPE table as TEST-FSM:TABLE-MODULE renders it, on every
run of the test. `PgPipeFollows.cfg` checks PgPipe's invariants, its safety
properties and Follows; `PgPipeLive.cfg` checks Ends, Heals and Released.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/PgPipeFollows.cfg spec/PgPipeFollows.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/PgPipeLive.cfg -lncheck final spec/PgPipeFollows.tla
```

A pass ends "Model checking completed. No error has been found."

Five mutants, each a copy of `PgPipe.tla` with one change, must fail: Store
dropping the Bind-error transition, its `s.kind = "bind" /\ ~ok` cases in `map'`
and `toclose'` deleted, violates StruckLeaves; Store
keeping a failed Bind's entry while the server lacks or invalidated its name,
its map case `s.kind = "bind" /\ ~ok` made
`s.kind = "bind" /\ ~ok /\ s.name \in srv \ stale`, violates Heals in a
`PgPipeLive.cfg` run; NewGen ignoring the to-close set, `NewGen(t) == 0`,
violates ParseFresh; Store holding a failed Parse's text, its map case
`s.kind = "parse" /\ ok` made `s.kind = "parse"`, violates
FailedParseHoldsNothing; Reset keeping the to-close set, `toclose' = {}` made
`UNCHANGED toclose`, violates HeldAtRest.

## PgCancel

`PgCancel.tla` models a PG connection's cancel cell (`src/lib/pg.f`):
the record its owner makes at connect, holding the PGcancelConn any task's
CANCEL takes to dispatch through and gives back. The connection is an entry of
the CONNS pool, free, held, open with a generation or closed: the owner claims
it (CLAIM-CONN-SLOT), opens it once its PGconn is stored (CONNECT-START), and
retires it at FINISH-SLOT (RETIRE-CONN-SLOT, whose hit vacates it and whose
end releases it), or releases it unopened when the connect fails before its
PGconn (RELEASE-CONN-SLOT); each POOL word is one step, with the meaning
`Pool.tla` proves. The cell holds 0, rec, or rec|BUSY while a task
dispatches. The owner makes the record into the cell once connected, or
finishes one that cannot complete at once; at the close, after the retire and
the vacate's move out of flight, it empties the cell by atomic-cas and frees
what it took unless that was BUSY. A dispatcher names the connection by a
handle (NAMED-SLOT's POOL:FIND), takes the record by atomic-cas rec to
rec|BUSY, dispatches and resets through it, and gives it back by atomic-cas
rec|BUSY to rec, freeing it when that loses. The entry may close and reopen
for the owner's next connect between a dispatcher's naming and its take, and
a freed record's address may be made again, so a take that read one record
may win on the next.

Each connect's record carries a holder, freed with it. A CANCEL that took the
record stores its name in the holder with one atomic!, checks that its
statement is still in flight, and parks; it stores 0 in the holder before its
give-back, on every path that reaches it. Only the task holding the record
BUSY writes its holder, so a CANCEL holding an earlier connect's record writes
that record alone. The owner's move of the exchange out of flight (the last
result read, a send libpq rejected, the close) is followed by its hint
(WAKE-CANCELLER): one read of the cell, one read of the holder of the record
the cell holds, and a post to the task it names, which wakes the park; the
park holds at most one hint however many posts arrive (TaskPark), and also
ends at its own time, which no step is bound to take.

It proves that no object is finished twice (FinishedOnce); that no take wins,
no holder is written, and no dispatch or reset runs on a freed record, and the
owner's hint reads no freed record's holder (NoUseAfterFinish); that a CANCEL
parked on its statement holds a hint once the statement has left flight and
the owner's hint has posted (NoLostWake); and that every record made is freed
(Finished). Every step but the park's own time is weakly fair. The header says
why one atomic step per atomic@, atomic-cas or atomic! and per POOL word is
sound. CANCEL-PENDING's own PGcancelConn, which never enters the cell, is left
out. The bounds are two dispatchers making two CANCELs each and one owner
connecting three times on one entry, at two addresses, each connect sending
one statement; three connects reach the trace that broke a holder kept in the
entry. Finished is checked with one dispatcher: with two, the space without
the view passes 60 million states, and Finished there is an explorer's, on the
view's quotient.

Check it from the repository root in two runs: the invariants through
`PgCancelSafety.tla`, whose View masks each variable written before it is
read outside the steps that read it, then Finished through `PgCancel.cfg`,
with no view and one dispatcher:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/PgCancelSafety.cfg spec/PgCancelSafety.tla
tlc -workers 4 -metadir /tmp/habu-tlc -lncheck final -config spec/PgCancel.cfg spec/PgCancel.tla
```

A pass ends "Model checking completed. No error has been found."
`PgCancelSafety.cfg` finds 3,210,033 distinct states of 10,518,357 generated,
depth 73, and `PgCancel.cfg` 466,952 of 952,578 generated, depth 60.

Mutants must fail. `PgCancelStore.cfg` sets HolderInEntry, which keeps one
holder in the entry for all its connects, stored by a plain atomic!: it
violates NoLostWake, a CANCEL holding the first connect's record storing its
name after the second connect's CANCEL stored its own and parked, so the
second statement's end hints the first. A copy of `PgCancel.tla` with the
close's order before the fix, the drop before the retire and the vacate's move
out of flight, run with one dispatcher, one CANCEL and one connect at one
address, violates NoLostWake: the CANCEL parks after the drop emptied the
cell, and the close's hint reads the empty cell and hints nobody. Two more
copies, each with one change, must fail: a drop that frees the record even
when it was BUSY violates NoUseAfterFinish, the dispatcher still holding it; a
give-back that stores rec with no atomic-cas violates Finished, the record put
back into a closed entry's cell and never freed.

## CopyExchange

`CopyExchange.tla` models one COPY on a PG connection (`src/lib/pg-rows.f`)
as its COPY-EXCHANGE table runs it, with the body's turns, the server and the
connection's exchange as `Pg.tla` names it. A run starts at `starting` with
the statement sent; a FINAL `turn` hands the body its turn, after which TURNS
runs the machine again from `copying` with COPY-CODE set when the body threw.
The body may close the connection in its turn. A throw out of a step is its
input `lost` and leaves the exchange where the step's words had moved it.
It proves that every run reaches a FINAL state; that at every FINAL state but
`turn` the exchange is `idle` (`done`, `rejected`, `rethrown`) or `closed`
(`abandoned`, `closed`); and that a copy in leaves `copying` for `idle` only
once PQputCopyEnd has ended it. POLL-QUERY's own end of a copy in it finds
open is left out, so the last property shows that COPY-EXCHANGE ends every
copy in itself. Every wait ending rests on the server or the OS, as in Pg.
The bound is two rows a copy out reads, or two pieces a copy in's body hands
over: 89 distinct states.

`CopyExchangeFollows.tla` ties the model to the code's table: every step that
moves the copy is one line of `CopyExchangeTable.tla` or TURNS running the
machine again after a turn, and every line's step moves as the line says.
`src/lib/pg-rows-test.f` keeps `CopyExchangeTable.tla` equal to the
COPY-EXCHANGE table as TEST-FSM:TABLE-MODULE renders it, on every run of the
test. `CopyExchangeFollows.cfg` checks CopyExchange's properties and Follows
in one run.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/CopyExchangeFollows.cfg spec/CopyExchangeFollows.tla
```

A pass ends "Model checking completed. No error has been found."

Three mutants, each a copy with one change, must fail: a copy in whose last
SEND-PIECE answers `done` without PQputCopyEnd violates CopyInEnded; an
`abandoned` that leaves the exchange `idle` without ABANDON-LIVE violates
FinalExchange; a line of `CopyExchangeTable.tla` moved to another state
violates Follows.

## PgPool

`PgPool.tla` models PG's pool (`src/lib/pg-pool.f`): borrowers each running
BORROW-MACHINE once per WITH-CONNECTION or WITH-CONNECTION-OF, the
connections the pool made, its queue and the server's room, which the pool's
connections and other clients take and leave and a server restart ends
without the pool knowing. Each borrower is of a party, which the constant
Parties, a partition of the borrowers, gives; the queue is a line of the
parties that have waiters, each with its own line of waiters. A borrower
takes an idle connection, connects when none is idle, nobody waits, no
connect is in flight and the room is not known full, and joins the pool's own
queue behind a connect in flight or a room known full. When the server rejects its connect 53300 it connects again where a
session's count ended since its connect began, else waits at its party's
head, its party at the line's head, while the pool has a live connection,
else, other clients holding the room, keeps the pool's one connect and
connects again after a wait the model leaves out. A `full` rejection keeps
the room known full until a session's count ends or Due, ROOM-MAX-MS passing,
which the model leaves untimed. While waiters queue with no connect in
flight, the head waiter alone waits on that deadline, and once the room is no
longer known full it is told to connect (HeadDue), so room other clients freed
reaches the queue without a return of the pool's. A borrower that joins the queue joins its party's line
at its end, and a party joins the line at its end with its first waiter. The
head waiter is the head party's first; once it is served its party goes to
the line's end if it still has waiters, else leaves the line, and a halted
waiter that leaves its party's line empty takes the party out of the line.
A return goes to the head waiter, or to the idle list; one left mid-session goes to the head waiter marked, or is dropped
with nobody waiting, and one the server ended is closed. The pool's reaper drops an idle connection as a dirty return is dropped once the pool's idle bound has passed since its give-back; one lent or lost by then is not idle. A dropped connection
is half-closed and closing: it takes the server's room, counted live, until
the server ends its session, which it does once its output is read. Its own
drain task reads it from the drop, closes it at end of file and lets its room
go, which lets the head waiter connect itself unless a connect is in flight;
so does a close. The pool has one connect in flight at a time: a connect that
ends connected while anyone waits tells the head waiter to connect next, and a
borrower holding the connect that fails or is halted passes it to the next. A
borrower handed a marked connection resets it, and one whose reset fails drops
it and asks again. A waiter, a
resetting or setting-up borrower may be halted, and a setup may throw.
POOL-CLOSE runs once no borrow runs and is not modelled. The model's
connection ids bound how many connections it explores: a connecting borrower
that finds no free id waits until one closes, a wait the code, which counts no
ids, never makes. It proves that a lent connection has one holder and a
closing one none; that nothing leaks (an ended borrower holds nothing, every
connection the pool made is idle, lent, closing or being opened); that the
queue holds exactly the waiters given nothing, each once in its party's line,
and the line each party that has waiters, once; that only the head party's
first waiter is served (QueueOrder); that between two turns of its party, a
grant to it or its word to connect, a waiter is passed by at most one grant
per other party (InTurn), a grant being a hand, or the connect of a borrower
told to connect, which counts for the waiters queued when it was told, as
does a hand to a borrower waiting at the head after `full`, so a told
borrower that ends `full` was granted nothing and one connecting when a
waiter joined passes it by none; and that a connection is idle only while nobody waits; that at most one
connect is in flight, held by a borrower that passes it on, and that the
pool's `dialing` says whether one is (OneConnect); that no connect starts
while the room is known full (KnownWaits); that a connect ending
connected while borrowers wait tells the head waiter to connect
(ConnectPassed); that a connect rejected after a session's count ended
connects again (FreedRetried) and one that ends `full` waits at its party's
head, its party at the line's head (RefusedFirst), which `PgPoolTwo.cfg` checks; that a queue always
waits on a lent or closing connection or a borrower told to connect; that no
holder holds a marked connection and no idle one is marked; that the pool
stops counting a session only once the server has ended it (KeepsRoom); that a
borrow never fails on 53300, a refused borrower waiting in the queue or
connecting again (RefusedWaits); and, with
fair returns, resets, connect outcomes, session ends and drain ends, that
every waiter leaves waiting once crowding ends (Served) and every closing connection is closed
(DrainsEnd). The model assumes nothing of other clients: the pool
cannot see their sessions, so Served holds only in behaviours where crowding,
a crowded borrower that has not yet connected, failed, halted or gone `full`
(the history variable Crowding), ends for good. That it ends is deployment's
guarantee: on prod1 every service's role has a CONNECTION LIMIT within the
server's max_connections. Otherwise the caller's deadline ends the wait.

`PgPoolFollows.tla` ties the model to the code's table as `PgFollows.tla` does:
every step that moves a borrower is one line of `PgPoolTable.tla`, but a
borrow's start and a halt or throw out of the connect, the setup or the
reset, which ends the borrow outside the table. `src/lib/pg-pool-test.f`
keeps `PgPoolTable.tla` equal to BORROW-MACHINE as TEST-FSM:TABLE-MODULE
renders it. `PgPool.cfg` checks it with three borrowers, two of one party
and one alone, the fewest that let a party with two waiters pass another's
waiter, three connection ids and a server limit of one, under the state
constraint QuietServer: no other client takes room, and the server ends only
the sessions the pool dropped. It reaches every action but DropEnded,
ReturnBroken and OthersLeave. `PgPoolTwo.cfg` checks a limit of two with two
borrowers, each a party of one, as WITH-CONNECTION's are, and three ids,
which reach every action.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/PgPool.cfg spec/PgPoolFollows.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/PgPoolTwo.cfg spec/PgPoolFollows.tla
```

A pass ends "Model checking completed. No error has been found."
`PgPool.cfg` finds 4,313,457 distinct states, depth 54, in 23 minutes with
twelve workers, and `PgPoolTwo.cfg` 504,159, depth 44, in 1 minute 45
seconds.

Three mutants must fail. A copy of `PgPool.tla` whose ServerEnds is never
enabled, as a drain task that stops reading leaves its session blocked on its
client, violates DrainsEnd. Under `PgPoolTwo.cfg`, a copy whose Failed also
takes a rejection Crowded takes, as a REFUSED that answers `failed` there
does, violates RefusedWaits: other clients fill the room and the borrower
ends on 53300. Under `PgPoolTwo.cfg` without OneConnect and NoStrandedWaiter,
which catch it first, a copy whose HaltConnecting skips Vacate for a crowded
borrower, as a HEIR-ENDS lost after a halt in WAIT-ROOM, violates Served: the
waiter behind it is never told to connect though crowding has ended.

Five more mutants must fail. A copy whose AskNone ignores `dialing`, as an
ASKED that connects whenever nobody waits does, violates OneConnect: two
borrowers that ask at once both connect. A copy whose ResetFailed goes to
"connecting", as a DISCARD row that connects does, violates OneConnect: a
waiter whose reset fails connects beside a connect in flight. A copy whose
Connected sets `dialing` false and leaves the queue as it is, as a connect
that tells nobody does, violates ConnectPassed. Under `PgPoolTwo.cfg`, a copy
whose Full ignores freedSince and whose Freed needs Live empty
violates FreedRetried, and one whose Full appends the borrower to its party's
line, its party to the line's end, violates RefusedFirst.

One more mutant must fail. A copy whose DequeueLine keeps a party that still
has waiters at the line's head, as a pool that serves its parties first come
first served does, violates InTurn: with all three borrowers waiting on a
closing connection's room, the party of two is told to connect, connects and
tells its second waiter to connect, which ends `full` and is then handed the
first's return, passing the party of one twice.

Five more mutants must fail under `PgPoolTwo.cfg`. A copy whose AskNone
drops its `~known` guard, as an ASKED that connects past a room known full
does, violates KnownWaits. A copy whose Freeing keeps `known' = known` in
place of `known' = FALSE`, as an UNCOUNT that leaves the room known full
does, violates KnownWaits: other clients take the room, the waiter's connect
ends `full`, a server restart ends the holder's connection, and its loss
tells the waiter to connect while the room is known full. A copy whose Lose
is `IF dialing \/ known THEN UNCHANGED <<line, waits, given, dialing>> ELSE
Vacate`, as a LOSE that leaves the queue to the room's deadline does,
violates NoStrandedWaiter: the loss of the pool's one connection leaves the
waiter at the head waiting only on the room's deadline, though the loss
freed the room. A copy whose HeadDue drops its `~known` guard, as a WAITED
that answers `due` without ROOM-FULL? does, violates KnownWaits. A copy
whose HeadDue drops its `~dialing` guard, as a WAITED without the dialing
check does, violates OneConnect: a waiter that asked behind another's
connect is told to connect too.

## PgPoolReaper

`PgPoolReaper.tla` models the reaper of PG's pool (`src/lib/pg-pool.f`
REAPER) with the borrowers' takes of the newest idle connection and their
give-backs, and POOL-CLOSE, which halts the reaper and closes what is still
idle. The idle list ages from its oldest; a reap, one step under the pool's
facility, drops each aged connection, marks the reaper asleep when none is
left and gives its wait a deadline when one is. A give-back that finds the
reaper asleep clears the mark and posts a wake, a hint the reaper's park
keeps, one however many arrive (TaskPark), which its wait takes even when it
was posted between the facility's release and the wait. The wait ends on a
hint or at its deadline, which an aged first connection stands for; the halt
posts a hint and is served at the loop's top. It proves, with fair reaps,
wakes, halts, closes and aging, and takes and give-backs that may stop at any
time, that an idle connection past the bound leaves the idle list
(IdleClosed) and that a halt ends the reaper (HaltEnds). `PgPoolReaper.cfg`
checks three connection ids and finds 888 distinct states of 2,289 generated,
depth 12, in about a second. Two mutants must fail: a Give that posts its
hint only when the reaper already waits (a wake lost while it parks) fails
IdleClosed, and a halt request that posts no hint deadlocks with the reaper
waiting on nothing, where POOL-CLOSE's join would hang.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/PgPoolReaper.cfg spec/PgPoolReaper.tla
```

A pass ends "Model checking completed. No error has been found."

## ModelCall

`ModelCall.tla` models one task that owns several MODEL calls, starts them and
serves them as they answer, with CURL's loop serving their transfers and
another task free to cancel or stop any call at any time. It proves that a
started call has one armed or answered read until it lands, while its owner
neither unwinds nor has ended, nor is giving the call's transfer up after a
failed take (LAND-FAULT's CURL:CLEANUP waits for the loop to leave the record,
while another task's SERVE or AWAIT gets E-STATE and its CANCEL only marks the
call cancelled); that the loop never copies a reply into memory its owner has
freed; that CLOSE frees only a call with no transfer out and no record in use;
that nothing wakes an owner after it has ended; that a cancelled call lands
unless its owner ends first; that a halted owner ends; that an ended owner's
transfers are all given back; and that an owner that follows the header's
caller rule ends with no call started. A take may throw: SERVE or AWAIT then
lands the call as LAND-FAULT does, whose CURL:CLEANUP gives up a record still
in the loop, as a halted owner does, before the call lands. Such a call never
rests, so TakeFault leaves `resend.out` FALSE, as Dispatch set it: a receive
throws only E-STATE (MODEL's CALL-HANDLE, CHAT-CHUNK and LOST; CURL's
NEXT-ARM, NEXT-READY?, NEXT-TAKE and CANCEL), CURL's E-OPERAND (NEXT-ARM), a
buffer's, span's or memory's fault while it copies a chunk, or, on the main
thread of a program that set PROCESS:STOP-FD, what PROCESS:STOP throws when
NEXT-TAKE's ask before its park hears a stop (AwaitStop, whose request still
waits; NEXT-TAKE gives the record up before it rethrows; `CurlStop.tla` models
the ask). That ask comes before NEXT-TAKE or AWAIT looks at the request, so a
stop can also throw the hook's code with the request already answered, in
AWAIT and in SERVE through TAKE, DISCARD or TAKE-HEAD's wait into NEXT-TAKE:
TakeFault's `<<req, rec>>` states already cover it. None is in RESENDS?'s
class, and the hook's code is never one a caller retries (PROCESS:STOP's doc),
so REST-OUT? keeps the call landed. A failed transfer is no
throw: NEXT-TAKE answers it as an end, which Take lands; so is the transfer a
halted owner's take gives up, answered failed CURLE_ABORTED: FAILURE-TAKEN's
HALT-CUT cuts the call as CANCEL does, so it lands E-CANCELLED (tcut), unless
its reply was being dropped, spoiled or a chat's whose stream had ended, when
DISCARD-WAIT keeps the outcome its take kept, which may rest. SERVE and AWAIT
run a started call's receive deferred: a halt while AWAIT waits on a running
transfer gives up the record and lands the call before the owner unwinds, even
when its read was answered meanwhile, since NEXT-TAKE checks the halt first
while the transfer runs; a halted owner's SERVE gives such a record up and
lands the call when its read is answered, and leaves the call started and the
owner unwinding when it is not. Once a transfer has ended (its record done),
NEXT-TAKE takes its answers, halted or not, and NEXT-ARM
answers each later read at once, so a halted owner's SERVE or AWAIT lands the
call as an unhalted one does, then ACCOUNT runs, and the owner unwinds after it
or at a halt point inside it. A landed call's recorder and journal put
(ACCOUNT) run after the deferred section: a
halt pending while they wait unwinds the owner there, and the call ends landed
E-CANCELLED, owing the recorder or put the halt cut (Owed): its AWAIT or
CLOSE, in the owner's finally or on another task once the owner has ended
(LateSettle), runs it again inside DEFER-ENTER, to its end (RunOwed), so a
recorder or put runs twice for one send only when a halt cut it. OwnerEnds,
with the put's end fair only while no halt is pending, shows that a halt's
unwind does not wait for a recorder or put it cuts; an AWAIT or CLOSE in the
owner's finally runs that again. Each owner
step is one hold of a call's gate, or a step another task cannot tell from
one, so another task's CANCEL or stop may come between any two; a machine's
next state is stored only once its transition's action has returned, so a
CANCEL or a halt inside that action finds the old state. With
TIER-RESEND!, a landed call whose send ended E-TIER is started again once by
its starter inside SERVE or AWAIT, uncounted in its starts, never when it is
stopped or was cancelled as or after it landed; the same properties hold. The
tier machine moves to resuming, then TIER-STANDARD's hold of the gate begins
the resend: a CANCEL or stop between the two finds the outcome still E-TIER
and marks the call, which the hold then lands E-CANCELLED. With
RESEND-WAIT!, a landed send in REST-OUT?'s class rests: one that failed in
RESENDS?'s class once its request left, after its record and the tier
machine's step, or whose key read failed at dispatch in that class. A send
whose request went out and whose reply did not end within its bound (Claim's
silent end) lands failed E-TIMEOUT, outside the class and never E-TIER, and
SilentEnds shows that no send of its start begins after it. The spec chooses
each landed send's ending and takes the class from it; that a failed journal
lookup or a journal put's fault never rests, and that a journal put's E-TIER
is never sent again, are facts about REST-OUT? and TIER-OUT?, which the spec
does not check.
SENT-SENSE chooses the rest, BEGIN-REST then publishes it under
the gate, and DUE-SENSE senses the rest just begun before SERVE or AWAIT
returns. While the store holds the last key the provider refused as unknown,
REST-SENSE finds a rest past its due early and moves the due: the spec's early
rest, which stays. Its read of the store may take the owner's hints, so SERVE
posts the park, a wake the spec has as a park that times out. A resting or
held call is started with no transfer, record or read, and its resend machine
holds a rest or hold that has ended only inside the action that ends it or
after a halt cut that action's ACCOUNT (RestIdle). The tier machine's resend
comes first. A rest keeps the tier its send went out at: a fact about
the code that src/lib/net/model-test.f shows and the spec, which does not
model RECEIPT-SENT, does not check. SERVE of a resting call answers false
until it is due, then sends it again, and a send that lands at once (a
journal hit, a failed lookup or a dispatch fault) is sensed in the same step;
AWAIT parks until it is due or a hint wakes it. A halt due in a rest
(Pending, TASK:HALT-DUE?) unwinds the owner with the call still resting, at
SERVE-HALT's HALT-UNWIND when the call is due. One due when a send that ended
E-TIER is to be sent again stops the tier machine, and the call lands with
that send's outcome, or E-CANCELLED when a CANCEL kept it from being sent
again. NoHaltedSend shows that no send a rest or a hold starts begins while a halt of
the owner is due, and that the tier machine moves to resuming only while none
is; inside DEFER-ENTER, where a halt is not served, both go on. A halt that
comes while TIER-STANDARD waits for the gate is served once the send has
begun, as one just after it is. A CANCEL
or stop during a rest or a hold posts the owner's park, and RestStops shows that it
lands the call E-CANCELLED unless the owner ends first; CancelLands shows the
same of a CANCEL that answered true. As AWAIT makes a call idle, or CLOSE frees
a landed one, CancelEnds checks the stored outcome: a CANCEL that answered
true ends the call E-CANCELLED; an E-CANCELLED call's last CANCEL answered
true, or it was stopped with no CANCEL answered, or a halt cut its transfer,
recorder or journal put;
and an E-CANCELLED call whose last send is recorded (RECORDS?: its request was
dispatched, or the recorder ran for an earlier send of the start, thrown or
not) has exactly one record run to its end, a cut call's counted when its AWAIT
or CLOSE runs what it owes, any other none. AWAIT throws the stored outcome,
but for a stop heard in REST-PARK's ask on the main thread of a program that
set PROCESS:STOP-FD (RestStop): the hook throws, AWAIT CANCELs the resting or
held call, awaits it to its E-CANCELLED landing and makes it idle, then
rethrows the hook's code, which CancelEnds checks too: the call's outcome
E-CANCELLED, AWAIT's own CANCEL having answered true. StopIdle shows that such
an AWAIT leaves its call idle unless a halt unwinds the owner. Once a CANCEL
has run since a call's START, NoSendAfterCancel shows that no send of it begins
until the next START: a resend that lands at once is to be sent again
(RESEND-NEXT?) while its machine is still resuming, so a CANCEL then marks it
and its sense lands it E-CANCELLED. A CANCEL of a landed send that would not
be sent again leaves its outcome. Last stands for REQUEST-LAST, Stop without
the cut: a send already out lands with its own outcome, and
NoSendAfterStop shows that once a call is stopped, by either, the owner
begins no send of it, a send that would rest or go again by the tier machine
landing it E-CANCELLED. NoClaimAfterStop shows that no transfer of a
stopped call is claimed: a send begun before the stop and not yet out lands
E-CANCELLED unsent, Dispatch marking it cancelled as END-RUN does. The caller
rule's park begins only after a
round in which every SERVE answered false, so with no resting call stopped or
cancelled; one stopped or cancelled after the
round posts the park, which then returns at once. ParkedHinted shows that no
hint is lost: a journal lookup, recorder or journal put inside START or SERVE
may take every hint the loop posted, and START, and a SERVE that answers false
after a send or rest of its call began in it, post the park. The park holds
at most one hint however many are posted, as the code's park does
(TaskPark), so the owner parked with such a read answered leaves the park:
Resume, weakly fair, stays enabled until it does. The park may time
out while a call rests or is held. Time is not modelled: a
resting call may be found due, and a held one its window clear, at any SERVE or
AWAIT. MODEL puts no cap on resends, so an AWAIT on a call whose
provider stays away never returns; the spec bounds a start's rests, past which
every send lands outside the class. MODEL puts no cap on holds either, nor
does the spec: the send SEND-HELD builds again may be held again any number of
times, each SERVE that holds it posting the owner's park. Whether the owner
follows the caller rule is fixed for a run: one that does unwinds through a finally that CANCELs, then
AWAITs, each call still started, catching each AWAIT's fault, and may AWAIT
or CLOSE each landed one; one that does
not may end with calls still started, whose records are abandoned and freed by
the loop. It leaves out another task's SERVE, or AWAIT of a started call,
which REQUIRE-STARTER rejects with the call unchanged, a later task on an ended
owner's TCB, whose
OWNED-INDEX rejects that owner's record, and a dispatch fault after the
transfer has started (ARM's): a send lands at once only before START-LOCKED.
With PACE!, a send of a paced call (Paced) whose journal lookup missed may be
held (PACE-SENSE short): it stays started with no transfer, record or read, its
due published under the gate, and SENT-SENSE moves the resend machine to held.
At any SERVE or AWAIT a held call's window may be found short, when it stays
held, or clear, when SEND-HELD builds and paces it again from the send
machine's building step, which does not look it up and, with `held` in
HoldKinds, may hold it again. A stop or CANCEL lands a
held call E-CANCELLED through LAND-CANCELLED; a halt due when its window clears
is served first, the call still held. HoldKinds bounds which sends may be held,
by who began them (new, tier, rest or held). A paced send that claims a transfer has
its charge out on its window (charged) until UNCHARGE gives it back: at its
reply's head (READ-HEAD), at the end of its transfer (SETTLE-SENSE), at a
dispatch fault, or as SEND-HELD ends a hold. ChargeDispatched shows that a
charge is out only while its send is started and dispatched, its record
live, so an idle or closed call holds none, and OwnerEndUncharged that none
is out once the owner has ended: MODEL's OWNER-END, one of the
owner's AT-EXIT cleanups, gives back the charges of the calls it left started.
With TIER-RESEND!, a send names the call's tier while the call's tier machine
is preferred, whatever another call's sends met, and only such a send may land
E-TIER (Take).
With EndWaits, the owner may wait in the place endwait for a started call's
transfer to end, its record running, no read of it waiting and the body left
fitting the hold, so the end comes with no read: src/lib/net/model-test.f's
DURATION-AT-END waits so before it lands the call. Each turn of that loop
takes a hint (TASK:WAIT) and then reads CURL:ENDED?, so the owner has SERVEd
no call since. EndWaitEnds shows that the wait ends: SETTLE wakes the owner at
the transfer's end. The bounds are each call started once, resting at most
once a start, the first paced, and a reply of at most two chunks; with two
calls, no chunk, rest or hold, only the first call's send ending E-TIER (Tiered) and neither's ending silent
(Silent). The actions
stand for these words: Start,
Serve and Await for MODEL's START, SERVE and AWAIT, Close for CLOSE, Cancel
and Stop for CANCEL and REQUEST-STOP; EndWait and EndWaitStep for the loop
of TASK:WAIT and CURL:ENDED?; Dispatch for SEND-BEGUN's SEND-MACHINE
(LOOK-UP, BUILD, PACE-SENSE, DISPATCH, START-LOCKED), or SEND-HELD's from
BUILD, up to END-RUN, after START's BEGIN-CALL,
TIER-STANDARD's RESEND-LOCKED or RESEND's RESUME-LOCKED, and, for a cut send
START or SEND-STANDARD began, on through LAND-CUT and SENT-SENSE's settle;
LandCut for a cut send SEND-AGAIN or SEND-HELD began: LAND-CUT, its return,
RESEND-MOVE and SENT-SENSE's settle; the takes and
re-arms in Serve and Await for CURL's NEXT-ARM, NEXT-READY? and NEXT-TAKE, the
halted wait and CleanupStep for ABANDON, PutDone and PutCut for ACCOUNT's
recorder and journal put ending or cut by a halt (LANDING-END), RunOwed for
AWAIT's and CLOSE's ACCOUNT-OWED, LateSettle for another task's AWAIT or CLOSE
of a landed call after the owner ended, PutDone's end
for TIER-STEP's first TIER-MOVE (TIER-SENSE, TIER-REPORT) and SENT-SENSE
after a receive, for the TIER-MACHINE's move from resuming to done and the
RESEND-MACHINE's settling of a send that never went out after
CANCEL-RECORD's or FAULT-RECORD's record, or for the step a send that landed
unsent at once goes on to after its record (Sense or Resent); TierStandard
for TIER-STEP's second TIER-MOVE, TIER-STANDARD's hold (BEGIN-AGAIN,
RESEND-LOCKED); Resent for
RESEND-MOVE's store after SEND-AGAIN's or SEND-HELD's send landed at once or RESEND's begin
faulted; Sense for SENT-SENSE of a send that landed at once; Publish for
BEGIN-REST; BegunSense for DUE-SENSE of a rest just begun; Cut for
CANCEL-RECORD after LAND-CANCELLED's or RESUME-LOCKED's REST-END-LOCKED, whose
gate hold stored the outcome E-CANCELLED; RestServe and RestAwait for SERVE's
and AWAIT's RESEND-STEP of a resting call (REST-SENSE, SERVE-HALT's
HALT-UNWIND, RESEND's RESUME-LOCKED) and AWAIT's REST-PARK; HoldServe and
HoldAwait for SERVE's and AWAIT's RESEND-STEP of a held call (HOLD-SENSE,
SEND-HELD's halt check and gate hold, LAND-CANCELLED) and AWAIT's REST-PARK; the owner's end
for CURL's and MODEL's OWNER-END, and Add, Produce, Deliver, Finish, CancelRun and LeaveRun for
SERVICE-ONE and the
finish of a transfer; Halt, the halt handling, the unwind and FinallyStep for
TASK's HALT, DEFER-ENTER, DEFER-LEAVE, HALT-UNWIND and PAUSE and the caller's
finally; and the owner's park, which holds at most one hint, for TASK's WAIT
and WAKE.

TLC checks every cfg below but `ModelCall-two.cfg`, whose counts are an
explorer's: with its leads-to properties it does not fit tlc-neubau's 300 s
limit. So no TLC run checks ParkedHinted's post by a SERVE a send began in
with two calls, nor any leads-to property with two calls.

- `ModelCall.cfg` checks one call whole, its new and tier sends free to be held
  and resting once, the send SEND-HELD builds again free to be held again,
  its owner free to wait for its transfer's end, with every
  invariant and property: 347,398 distinct states of 1,657,527 generated,
  depth 28.
- `ModelCall-two.cfg` checks what needs two calls: two calls whose replies have
  no chunk and which neither rest nor are held, the first's send free to end
  E-TIER and be sent again, the second sent once. It shows that one call's
  journal lookup, recorder or put may take the other's hints while START, and
  a SERVE a send began in, post the park (ParkedHinted); that the owner parks
  on both and its halt, unwind, finally and OWNER-END end both (RuleLands,
  OwnerEnds, RecordsFreed, NoWakeAfterEnd, ClosedFreed, SpanSafe); and every
  other invariant and property, each of which reads the owner the two calls
  share, but RestStops, which holds at once with no call resting or held,
  ChargeDispatched and OwnerEndUncharged, which hold at once with no call
  paced,
  and SilentEnds, which holds at once with neither ending silent:
  3,313,267 distinct states of 24,272,004 generated, depth 33, an explorer's.
  Its owner never waits for a transfer's end (EndWaits), and neither call
  rests.
- `ModelCall-rests.cfg` runs one call through two rests, which a resend that
  rests again needs (NoSendAfterCancel), its rests' resends free to be held and
  its owner free to wait for its transfer's end: 572,210 distinct states of
  2,707,028 generated, depth 34.

`ModelCall-two.cfg` leaves out StopIdle, which holds at once with no call
resting or held.

TLC checks these smaller cfgs too, each within its limit. Their cfg comments
say what each keeps:

- `ModelCall-live-hold.cfg` and `ModelCall-live-rest.cfg`, every invariant and
  property of one paced call held, its resend held again, and of one
  call resting once, with the leads-to properties (`-lncheck final`).
- `ModelCall-endwait.cfg`, one call that streams a chunk and whose owner waits
  for its transfer's end (EndWaitEnds), with the leads-to properties
  (`-lncheck final`): the least constants that reach the end wait, kept for
  the done guard on a halted take (26,791 states with it, 27,827 without).
- `ModelCall-two-safe.cfg`, two calls with no chunk, rest, hold, tier resend
  or silent end and no leads-to property. No send begins in a SERVE there, so
  ParkedHinted's post by such a SERVE is checked only by `ModelCall-two.cfg`.

Each mutant must fail, with one property listed: `ModelCall-stopleave.cfg`
and `ModelCall-holdleave.cfg` set RestCancel FALSE, an AWAIT that rethrows
the hook's code at once and leaves the resting or held call started; each
`ModelCall-m-*.cfg` sets one of the switches after RestCancel in
`ModelCall.tla` TRUE, on the bounds its comment names. In its
whole space of 102,226 states, `ModelCall-stopleave.cfg` first violates
StopIdle at level 8.

TLC's runs on neubau through `tlc-neubau`, twelve workers (`-workers auto`,
`-lncheck final`), count the passes. `ModelCall-m-leave.cfg` and
`ModelCall-m-armheld.cfg`, run with `-lncheck final`, explore their whole
space before the leads-to check fails, so TLC counts them too. The other
mutant rows are an explorer's: each mutant's whole space and its shortest
trace, which TLC's stop, varying with the workers, does not give.

| `.cfg` | result | distinct states | generated | depth | time |
| --- | --- | --- | --- | --- | --- |
| `ModelCall.cfg` | no error, exit 0 | 347,398 | 1,657,527 | depth 28 | 58 s |
| `ModelCall-rests.cfg` | no error, exit 0 | 572,210 | 2,707,028 | depth 34 | 81 s |
| `ModelCall-live-hold.cfg` | no error, exit 0 | 25,814 | 114,880 | depth 19 | 4 s |
| `ModelCall-live-rest.cfg` | no error, exit 0 | 66,623 | 293,331 | depth 24 | 7 s |
| `ModelCall-endwait.cfg` | no error, exit 0 | 26,791 | 123,608 | depth 19 | 4 s |
| `ModelCall-two-safe.cfg` | no error, exit 0 | 1,317,329 | 9,580,660 | depth 30 | 29 s |
| `ModelCall-stopleave.cfg` | `StopIdle` violated, exit 13 | 102,226 | | trace 8 | explorer |
| `ModelCall-holdleave.cfg` | `StopIdle` violated, exit 13 | 51,100 | | trace 5 | explorer |
| `ModelCall-m-startclosed.cfg` | `SpanSafe` violated, exit 12 | 57,992 | | trace 7 | explorer |
| `ModelCall-m-cleanup.cfg` | `OneRequest` violated, exit 12 | 67,643 | | trace 7 | explorer |
| `ModelCall-m-ownermark.cfg` | `NoWakeAfterEnd` violated, exit 12 | 67,208 | | trace 6 | explorer |
| `ModelCall-m-startpost.cfg` | `ParkedHinted` violated, exit 12 | 1,349,995 | | trace 10 | explorer |
| `ModelCall-m-holddue.cfg` | `RestIdle` violated, exit 12 | 45,178 | | trace 5 | explorer |
| `ModelCall-m-closeopen.cfg` | `ClosedFreed` violated, exit 12 | 72,197 | | trace 4 | explorer |
| `ModelCall-m-quit.cfg` | `RuleLands` violated, exit 12 | 69,452 | | trace 4 | explorer |
| `ModelCall-m-faultcharge.cfg` | `ChargeDispatched` violated, exit 12 | 30,724 | | trace 4 | explorer |
| `ModelCall-m-endcharge.cfg` | `OwnerEndUncharged` violated, exit 12 | 25,814 | | trace 4 | explorer |
| `ModelCall-m-pausecut.cfg` | `CancelEnds` violated, exit 13 | 4,725 | | trace 11 | explorer |
| `ModelCall-m-holdcancel.cfg` | `NoSendAfterCancel` violated, exit 13 | 25,916 | | trace 5 | explorer |
| `ModelCall-m-holdstop.cfg` | `NoSendAfterStop` violated, exit 13 | 25,821 | | trace 5 | explorer |
| `ModelCall-m-claim.cfg` | `NoClaimAfterStop` violated, exit 13 | 66,819 | | trace 4 | explorer |
| `ModelCall-m-holdhalt.cfg` | `NoHaltedSend` violated, exit 13 | 25,974 | | trace 5 | explorer |
| `ModelCall-m-timeout.cfg` | `SilentEnds` violated, exit 13 | 77,107 | | trace 8 | explorer |
| `ModelCall-m-throwidle.cfg` | `StopIdle` violated, exit 13 | 25,836 | | trace 7 | explorer |
| `ModelCall-m-leave.cfg` | `RecordsFreed` violated, exit 13 | 66,203 | 289,863 | depth 24 | 2 s |
| `ModelCall-m-armheld.cfg` | `OwnerEnds` violated, exit 13 | 28,718 | 137,704 | depth 20 | 2 s |

Check them from the repository root:

```sh
T=~/.agents/bin/tlc-neubau
for c in "" -rests -live-hold -live-rest -endwait -m-leave -m-armheld; do
  TLC_MEM=4 $T spec ModelCall$c.cfg ModelCall.tla -workers auto -lncheck final
done
TLC_MEM=4 $T spec ModelCall-two-safe.cfg ModelCall.tla -workers auto
for c in stopleave holdleave m-startclosed m-cleanup m-ownermark \
    m-startpost m-holddue m-closeopen m-quit m-faultcharge m-endcharge \
    m-pausecut m-holdcancel m-holdstop m-claim m-holdhalt m-timeout m-throwidle; do
  TLC_MEM=2 $T spec ModelCall-$c.cfg ModelCall.tla -workers auto  # each fails
done
```

A pass ends "Model checking completed. No error has been found."
`ModelCall-two.cfg` does not fit `tlc-neubau`'s 300 s limit; its counts above
are an explorer's.


## ProfClock

`ProfClock.tla` models the profiler clock's handshake in `src/habu/profiler.f`:
the SIGALRM handler SAMPLE against the public control words prof-on, prof-off,
prof-reset and prof-report, run by two threads, main and a task, either of
which takes a SIGALRM at any step of its own code. A handler counts itself into
PROF-IN, reads PROF-ARMED again, and only then tests ARN-OWNER: the owner
samples, any other thread forwards to ARN-OWNER-TID while still counted. A
control word takes PROF-CTL, a ticket lock (CtlNext, CtlServe), leaves
ARMED-RUNS by a store, waits until PROF-IN reads 0, works, and arms again when
it is prof-on or held a running clock. It proves that no handler samples while
a control word works, that control words work one at a time, that only the
owner samples, that a forward reads ARN-OWNER-TID only while neither prof-on
nor prof-off is changing it, that every started control word ends, and that a
delivery pending on the live owner of a running clock runs its handler. A
thread's own code is strongly fair, since a SIGALRM may arrive again as each
handler returns; handler steps and delivery are weakly fair. The header says
why one atomic step per release store, acquire load or atomic add is sound on
arm64 and x86-64. The bounds are two threads and tickets modulo NTickets = 3.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ProfClock.cfg spec/ProfClock.tla
```

A pass ends "Model checking completed. No error has been found."

Two mutants, each a copy of `ProfClock.cfg` with one constant changed, must
fail: `Wait = FALSE`, a controller that does not wait for PROF-IN, violates
HandlerExcludesControl in 18 states; `OwnerFirst = TRUE`, a handler that tests
the owner before it counts itself in, violates ForwardHandleStable in 18
states, and OnlyOwnerCounts in 21 with ForwardHandleStable left out of the
copy.

## BlockHeap

`BlockHeap.tla` models the claims, releases and remote frees of the block
heap's per-region heaps (`src/core/block-heap.f`). Each region holds a heap
record of its own, claimed at its first TAKE and released when the region
ends; a thread stands for the region it runs. A record's CLAIM is FREE or
HELD and its REMOTE a stack of blocks other threads freed. Released records
sit on a free stack whose head is a count and the top record, the count one
more at every pop and push. A claim pops the stack: it reads the head, then
the top's link, then atomic-cas'es the head to that link; it then claims the
record popped by atomic-cas of its CLAIM, or, when a settler holds it, sets
it aside on a list of its own and pops again. With the stack empty it pushes
back the records it set aside and takes the record numbered `unused` by
atomic-cas, rejected past the last record; having won a record it pushes
back its aside records too. The holder takes from its lists or a region it
maps, frees its own blocks to its lists, drains its REMOTE, keeps one empty
region and unmaps another. A free of another record's block pushes it on
that record's REMOTE by atomic-cas, then settles; at its end a region lets
go of its record (drains it, unmapping each region of one free block again,
and unmaps the kept region), stores FREE by atomic!, settles, then pushes
the record on the free stack with its lists.
Settle lets go of and unclaims the record while its REMOTE is not empty and
a claim of it wins. It proves that no two threads hold a record at once
and a held record's CLAIM is HELD (OnlyHolder: every step that changes a
record's lists is its holder's), that every block a mapped region holds is
in exactly one of live, its own record's lists or REMOTE (Partition), that
every record taken is in exactly one of a region's own, the free stack, a
claim's aside list, popped and not yet claimed, or being released (Kept),
that a FREE record with blocks on its REMOTE has them drained or is held
(NoStranded), that a record's kept region is on its lists and a FREE record
keeps none (FreeKeepsNone), that a claim's aside list is the chain its links make
(AsideLinked), and that a claim returns unless other threads' pops, pushes
and fresh takes keep beating it (ClaimEnds; the claim is lock-free, not
wait-free). A claim's steps, a
release's and each step of Settle are weakly fair; a region's own steps are
not. The header says why one atomic step per atomic-cas, release store,
acquire load or link load is sound on arm64 and x86-64.

`BlockHeap.cfg` checks every property with two threads, two records, three
blocks and two pops; `BlockHeap-aba.cfg` checks the invariants with three
threads, two records, one block and three pops: two pops let a pop's head
come back to it with its top's link stale, and a third lets that link name a
record another region holds. Each config says why its bounds suffice. Check them from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/BlockHeap.cfg spec/BlockHeap.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/BlockHeap-aba.cfg spec/BlockHeap.tla
```

A pass ends "Model checking completed. No error has been found."

Five mutants, each a copy of a config with one constant changed, must fail:

- `PushSettles = FALSE` on `BlockHeap.cfg`, a push that does not settle, is
  expected to violate NoStranded, a block pushed on a FREE record staying
  there.
- `ClaimCas = FALSE` on `BlockHeap.cfg`, every claim a plain read of FREE and
  then a store of HELD, is expected to violate OnlyHolder, a claim of a
  popped record and a settler both reading FREE and both storing HELD.
- `PushBack = FALSE` on `BlockHeap.cfg`, a claim that forgets the records
  it set aside, is expected to violate Kept,
  a record a settler held when it was popped then in no place.
- `BumpCount = FALSE` on `BlockHeap-aba.cfg`, a pop or push that leaves the
  head's count alone, is expected to violate Kept: a pop whose head came
  back swings the head to its stale link, which drops the records pushed
  since or names a record another region holds. On `BlockHeap.cfg` it
  passes: while one thread's pop waits, the other cannot hold both the top
  and the record below it.
- `UnmapKept = FALSE` on `BlockHeap.cfg`, a let-go that leaves the kept
  region on its lists, is expected to violate FreeKeepsNone, a FREE record
  keeping a region.

## BearerEntries

`BearerEntries.tla` models BEARER's kept entries and its pool of CURL handles
(`src/lib/net/bearer.f`) as tasks calling CURRENT move them. A task calls
CURRENT on the own key or a person's key any number of times: ENTRY-FOR under
ENTRIES-LOCK finds the key's entry or links a new one, a person's new key
first freeing every idle person entry whose token is stale; GUARDED reads the
entry's asks count, takes the entry's lock, and WAITED, FRESH and the
quotation run under it; LET-GO under ENTRIES-LOCK takes the user away. An ask
takes an idle handle under POOL-LOCK or makes one, the transfer answers or
fails, and an answered handle is pushed back under POOL-LOCK unless RESET or
growing the pool fails, when it is cleaned up, as a failed transfer's is. A
kept token goes stale at any time, and may be stale when kept, which stands
for every clock and token life. It proves that no handle is held by two tasks
and every handle is held, pooled or cleaned up (HandleOnce); that a
handed-out entry is linked and counts its users (EntriesHeld); that a freed
entry has no users and no task holds, waits on or is about to take its lock
(FreedIdle); that no task takes ENTRIES-LOCK while holding POOL-LOCK or an
entry's lock (LockOrder) and that some running call can always step
(NoDeadlock); that the quotation runs under the entry's lock on a token kept
for its own key, which FRESH found not stale or asked for (QuoteFresh,
FreshFound); that WAITED throws only to a task an ask ended for since its
read, the entry's failure (WaitThrows), and that a call that read the count
after a failure asks again (AsksAgain); and that every call ends (CallsEnd).
Every step of a task is weakly fair and each lock's take strongly fair: with
weak fairness alone TLC finds a waiter on POOL-LOCK overtaken forever by the
other task's calls, which a mutex does not rule out. CLIENT!'s DROP-KEPT, the
key set's fetch, IDENTITY-TOKEN's and USER-IDENTITY-TOKEN's entries, which
behave as own entries, and the HTTP slot tables are left out. The bounds are
two tasks, the keys own, p1 and p2, and two handles: 147,680 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/BearerEntries.cfg spec/BearerEntries.tla
```

A pass ends "Model checking completed. No error has been found."

Four mutants, each a copy of `BearerEntries.tla` with one change, must fail: the
sweep freeing an entry with users violates EntriesHeld, and FreedIdle with
EntriesHeld left out of the config; GIVEN-BACK's push outside POOL-LOCK
violates HandleOnce, two pushes storing to one cell; ADDED's sweep run while
the task holds its entry's lock violates LockOrder; WAITED throwing without
comparing the asks count violates WaitThrows.

## VerifyLanes

`VerifyLanes.tla` models a batch wave's lanes in
`tools/check-verify-core.f`. VERIFY-BATCH-WAVE-RUN starts each lane with
subjects on a TASK:NEW task of its own, in order, then joins and frees every
started one, in order. A start may throw: TASK:NEW before a task exists, or
TASK:ACTIVATE-WITH, after which the start kills and frees the task it made;
RUN then joins the lanes started before it and rethrows. A started lane's
child ends at any time, and a join waits for its lane to end. It proves that
RUN returns or throws only when every started lane is joined and its task
freed (EndsJoined), that a RUN that returns has started and joined every
lane with subjects (Collected), that each task is freed once (FreedOnce),
and that RUN ends when every child ends (RunEnds). RUN's own steps and each
child's end are weakly fair; a failed start is not. The bound is three
lanes, each with subjects or none: 276 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/VerifyLanes.cfg spec/VerifyLanes.tla
```

A pass ends "Model checking completed. No error has been found."

One mutant, a copy of `VerifyLanes.tla` whose failed starts end RUN FAILED
before it joins the started lanes, must fail: it violates EndsJoined. A
second mutant, a copy whose `Skip` is also enabled for an "added" lane, must
fail: it violates Collected.

## PgRegistry

`PgRegistry.tla` models PG's connection and result records as entries of two
POOL pools, CONNS and RESULTS (`src/lib/pg.f`), while tasks connect, run
statements, fill, scope, clear and look up results, and close. CONNECT-START
claims a connection entry, FILL-CONN-SLOT stores its owner and fields, and
CONNECT-START opens it once its PGconn is stored, or RELEASE-CONN-SLOT vacates
it and gives it back. A statement claims a result entry (CLAIM-RES-SLOT), which
ARM-QUERY marks with its connection; QUERY-DONE's FILL-RES-SLOT stores the
owner and connection, opens it and stores its handle; SCOPE-ENTER scopes it;
CLEAR-SLOT and SCOPE-LEAVE retire it (RETIRE-RES-SLOT, whose hit is
VACATE-RES); a failed send's CONN-LOST closes the connection, which gives it
back. FINISH-SLOT reads POOL:BOUNDS and each entry's RES-CONN, and DROP-RESULT
gives back a held result, detaches a scoped one and retires the rest;
RETIRE-CONN-SLOT then retires the connection, VACATE-CONN in its hit.
CONN-SLOT, LIVE? and RESULT-SLOT run POOL:FIND and then read the owner, on any
handle, forged or stale. Each POOL word is one atomic step with the meaning
`Pool.tla` proves, which proves the pool's own claims: one holder per held
entry, FIND answering only the current open generation, a generation odd
exactly while open, one RETIRE per generation, every entry mapped; they are not
checked again here. PG's own steps are one step per shared read or write. It
proves that CONN-SLOT, LIVE? and RESULT-SLOT accept a handle only for the task
holding that entry open with that generation (AcceptOwn); that every claimed
connection entry's exchange reads `closed` (ClaimedClosed), the premise
Pg.tla's Claim takes; that FINISH-SLOT drops only results the closing task
holds for the connection it closes, and leaves none of them held or open but a
detached scoped one, the statement's held result included, and that its
DROP-RESULT and RETIRE-CONN-SLOT retires hit, a miss there leaving another
task's lookups running where TLC sees no deadlock (FinishOwn); that a
scope's result stays open with its generation until SCOPE-LEAVE retires it
(ScopeOpen); and that once every task is idle with its connection closed and no
scope open, no connection or result entry is held or open (NoLeak). No step is
fair and no liveness is checked: no PG step loops, and POOL's claim loop is
`Pool.tla`'s. The header says why one step per POOL word and per plain read or
store is sound on arm64 and x86-64, and which steps join. A task's second
connection, NAMED-SLOT (whose answer CANCEL and the pipeline use), the
pipeline, RES-PG and nested scopes are left out. The bounds are two tasks, two
connection entries, three result entries, enough for one connection's open,
scoped and in-flight results at once, and GenMax 3, so an entry opened twice is
spent; the tasks' symmetry is used: 36,824,949 distinct states.

Check it from the repository root:

```sh
~/.agents/bin/tlc-neubau spec PgRegistry.cfg PgRegistry.tla -workers 4
```

A pass ends "Model checking completed. No error has been found."

Eight mutants, each a copy of `PgRegistry.tla` with one change, must fail.
reg-owner: FILL-RES-SLOT opening before its owner store violates AcceptOwn,
another task whose result the entry held before accepting a handle of the new
generation. reg-noconn: VACATE-RES not storing NO-CONN before the release
violates FinishOwn, a close dropping a result entry already given back, which
another task may since hold. reg-held: DROP-RESULT skipping a held result
violates FinishOwn, the closed connection's in-flight result left held, which
NoLeak also forbids. reg-scoped: DROP-RESULT retiring a scoped result instead
of detaching it violates ScopeOpen, the scope's result gone before SCOPE-LEAVE.
reg-scope: SCOPE-LEAVE giving up its scope without retiring its result violates
NoLeak, the result left open after its connection closes. reg-connleak: a
failed connect's RELEASE-CONN-SLOT not giving its entry back violates NoLeak,
the connection entry left held. reg-dropretire: DROP-RESULT taking a held
result for an open one violates FinishOwn, its retire missing on the stale
RES-HANDLE of an entry not open. reg-retireconn: RETIRE-CONN-SLOT leaving the
task its handle violates FinishOwn, a second FINISH-SLOT retiring a generation
the first already moved.

## GenioPool

`GenioPool.tla` models GENIO's routing (`src/lib/genio-core.f`) over the
entries of its pool, as tasks open, route, write to and close devices. A
device is its entry's handle, an entry, the generation its open made and the
claim it came from; the terminal's handle is 0, which no OPEN answers. Each
POOL call is one step, since `Pool.tla` checks the races inside them. An entry
is FREE, CLAIMED (POOL's HELD between POOL:CLAIM and POOL:OPEN), OPEN, CLOSING
(POOL's CLOSED, and its HELD while the leave that read the last user tears the
entry down) or SPENT, which split is the model's alone, and its generation is
odd while OPEN and never wraps. DEVICE claims a FREE entry (POOL:CLAIM), then
fills and opens it (POOL:OPEN) in one step, making its generation odd and
issuing the handle. CLOSE closes the handle by POOL:RETIRE, which compares the
handle's generation, makes the entry CLOSING in the next generation and counts
the closer a user in one step; the closer runs the device's shutdown
operation, then leaves, and CLOSE returns without waiting for the other users.
OUTPUT! checks its handle (POOL:FIND), then stores GENIO's write word in
WRITE-CELL and the handle in OUT-CELL; WITH-IO puts its caller's handle back
unchecked, so a closed one routes to the terminal. The output funnel calls
WRITE-CELL, which runs the routed device's write under POOL:USE: one step
checks that the handle's generation is open and counts the task as a user of
the entry, and the write leaves when the entry's write handler returns; on a
miss the bytes go to the terminal and the task's OUT-CELL and WRITE-CELL are
cleared. A leave drops the count, and the leave that reads a CLOSING entry's
last user tears it down: the device's close operation and POOL:RELEASE, FREE,
or SPENT when its next generation would pass GenMax, GEN-MAX in the code, in
one step. A write handler may close any device, its own included, and returns
to its write when the CLOSE returns. Any task may close or route to any handle
DEVICE issued, a stale one included. It proves that a CLAIMED or OPEN entry
belongs to one open and no other entry to any (OneOpen); that a handle OPEN?
passes names the open that holds its entry (OpenNamesOpen); that a close holds
the entry of the open its handle names, so a stale handle never closes a later
open of its entry (CloseOwn); that while a write runs, a CLOSE its handler
calls included, the entry its handle names is neither released nor claimed
again and its handler is the one the handle's open stored, though a CLOSE may
make it CLOSING meanwhile (WriteLive); that the close operation runs with no
user of its entry inside (CloseQuiet); that at most one task tears an entry
down, and only the close of the open its handle names (OneTeardown); that,
with only a CLOSE's own steps weakly fair, every CLOSE returns whatever the
other tasks do (CloseEnds); and that, with every task's steps weakly fair,
every CLOSING entry is given back (GivenBack). A device's own operations but
write, the shutdown's effect, input routing, BUSY-CELL, ACTIVE-CELL,
WRITE-CELL (which changes only with OUT-CELL), the terminal's fd 1 and a
build's entries are left out; `test/fixtures/file-objects/kept-genio.f` tests
a build's entries. The bounds are three tasks, two entries and two claims in
all, and GenMax 3. Two entries let two tasks each inside one device's write
close the other's; two claims let an entry closed and torn down be claimed
again, which CloseOwn's stale handle and OpenNamesOpen's second open need, or
both entries be open at once; GenMax 3 makes an entry that opens twice SPENT.
A closer and a writer inside its entry make every race of a close with a user
inside; the third task, which no CLOSE can leave waiting, keeps a waiting CLOSE
from a deadlock of every task, which TLC would report before CloseEnds and
GivenBack. The tasks are not taken as symmetric, since TLC may miss a liveness
violation under symmetry: 29,399 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/GenioPool.cfg spec/GenioPool.tla
```

A pass ends "Model checking completed. No error has been found."

Seven mutants, each a copy of `GenioPool.tla` with one change, must fail:
CLOSE as a check of the handle, then a later step that closes the entry while
it is OPEN in any generation, violates CloseOwn, a stale handle closing a
later open of its entry; a fill that opens the entry in generation 1, not the
next, violates OpenNamesOpen, the entry's first handle naming its second open;
a write as a check that the handle is open, then a later step that calls the
handler, with no count of users, violates WriteLive, another task's close
tearing the entry down while the write runs; a CLOSE whose leave waits until
it is the last user violates CloseEnds, a CLOSE from inside its own device's
write, or another task's write that never ends, leaving it waiting for good,
and GivenBack, two tasks each inside one device's write closing the other's;
a teardown at the CLOSE's leave whatever the count violates WriteLive, the
entry torn down while a write runs; a write's leave that never
tears down violates GivenBack, the entry left CLOSING when the write was its
last user; a teardown at every leave of a CLOSING entry violates WriteLive,
the closer's leave tearing the entry down while the write runs.

## Pool

`Pool.tla` models the pool of entries (`src/lib/pool.f`), kept in chunks that
are only ever linked, each twice the entries of the one before, as tasks
claim, open, find, use, retire and release entries. An entry is FREE, HELD by
one task, OPEN, CLOSED (retired, its last users still inside) or SPENT; its
state is one cell, a generation, even while FREE, HELD or CLOSED and odd while
OPEN, times Half, the code's 2^32, plus a count of users. CLAIM pops the free
stack (read the head, read the top's next, atomic-cas the head to that next
with its count one more) or, with the stack empty, reads `unused`, links the
chunk holding that entry by atomic-cas when none is linked, and atomic-cas's
`unused` one up; a lost atomic-cas of the head starts the pop again, and a
lost one of `unused` reads `unused` again. OPEN adds one generation, at most
once per CLAIM, and answers the handle. FIND loads the cell and answers the
entry for an odd generation equal to the handle's. USE loads the cell and,
while the generation is the handle's, atomic-cas's it to one more user, a
lost atomic-cas trying again; RETIRE likewise atomic-cas's it to the next
generation and one more user, which makes the entry CLOSED, and runs as one of
its users. A load that finds another generation writes nothing. A use ends
with DONE's atomic-add of -1; the DONE whose add answers an even generation
and one user holds the entry, runs `last` and RELEASEs it. RELEASE pushes the
entry (read the head, store its top as the entry's next, atomic-cas the head
with its count one more), or leaves it SPENT when its next odd generation
would pass GenMax, GEN-MAX in the code. Any task may use or retire any handle
OPEN ever answered, a stale one included; a user's work between its
atomic-cas and DONE is one step. It proves that a HELD entry has one holder
(OneHolder); that FIND answers an entry only for the generation of its current
OPEN, and no OPEN entry's generation passes GenMax (HandleNamesOne); that an
entry's generation is odd exactly while it is OPEN (OddIsOpen); that at most
one RETIRE closes each handle's generation (RetireOnce); that between the
atomic-cas that counted a task and its DONE the entry is OPEN or CLOSED, never
held, released or claimed again (UseOpen); that a DONE holds an entry only
for a closed generation, and at most one DONE each (OneLeaver); that, with a
use's steps to its leave weakly fair, every CLOSED entry is given back, so one
DONE holds each closed generation (GivenBack); that entries are only ever
added, a chunk's entries FREE until it is linked (EntriesAdded,
UnlinkedFree); that every entry on the stack is FREE (StackFree); that every
entry taken and FREE is on the stack or in a push that has not won
(FreeKept); that every entry below `unused` is in a linked chunk
(MappedReads); and that every CLAIM returns (ClaimEnds). A claim's steps and
a use's steps to its leave are weakly fair; a task's other steps are not. The
header says why one atomic step per atomic-add, atomic-cas or load is sound
on arm64 and x86-64, and which steps join. What an entry holds beyond its
state cell, a library's fill, `last` and teardown, and a build's entries are
left out. The bounds are two tasks, two chunks, of one entry and of two, and
four claims in all, which a pop overtaken by another task's pop and push of
the entry it read needs; GenMax 3, so an entry opened twice is SPENT; Half 4,
above the users two tasks make; and TagMod 9, above every pop and push the
claims allow: 459,498 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/Pool.cfg spec/Pool.tla
```

A pass ends "Model checking completed. No error has been found."

Ten mutants, each a copy of `Pool.tla` with one change, must fail: USE as an
atomic-add of 1, undone by a -1 when the add answers another generation,
violates GivenBack, a stale USE's 1 on a CLOSED entry making its last DONE
read two users and its undo then holding nothing; RETIRE's atomic-cas adding
the generation but not the closer's user violates HandleNamesOne and OddIsOpen,
the closer's DONE borrowing from the generation and leaving a CLOSED entry an
odd one that FIND passes; a DONE that holds the entry on an even
generation whatever the users violates UseOpen, the closer's DONE releasing
the entry under another user; RETIRE as a load then a store violates
RetireOnce, two RETIREs each storing over the other's load; RETIRE's winner
holding the entry at its atomic-cas, without counting itself, violates
UseOpen, a user still inside the entry it holds; USE as a load then an add
violates UseOpen, a RETIRE whose last DONE gives the entry back between them;
RELEASE pushing a SPENT entry violates HandleNamesOne, its next OPEN passing
GenMax; a pop and a push that keep the head's count violate FreeKept, a pop
whose top was popped and pushed again since its read losing the entry pushed
below; FIND accepting an even generation violates HandleNamesOne, FIND passing
an entry just claimed; the last DONE opening the entry it holds instead of
releasing it violates HandleNamesOne, an entry opened again and again within
one CLAIM passing GenMax. OPEN as a store of the odd generation is not a
mutant: a stale USE writes nothing and the last DONE leaves the users 0, so
the store writes what the add would.

## Queue

`Queue.tla` models QUEUE (`src/lib/queue.f`), a bounded ring of records any
task PUTs and one reader GETs, as its owner OPENs it, writers PUT, any task
CLOSEs it at any time and the reader calls GET until it is told `closed` or a
TASK:HALT ends it. One section of the queue's lock is one step, with the wake
it ends in; the reader's wait is another, on a park that keeps one hint
(TaskPark), which a halt or a wake from elsewhere also leaves and a wait of
the reader's own between GETs may take. A PUT to a full queue drops what waits
and itself and leaves `missed` for the reader. It proves that the count stays
within the capacity (TypeOK); that the records waiting stand in the order
they were put, each newer than every one taken, so none is taken twice or out
of order (InOrder); that on an open queue every record put was taken, waits,
or is one the reader was told it missed (Accounted), so a loss always has a
`missed` pending, answered since, or a close; that a queue that is not open
holds nothing (ClosedEmpty); that a reader parked with no hint has nothing to
be told, a halt included (WakeKept); that a PUT or CLOSE wakes only a reader
inside GET or one a halt ended there, and a closed queue wakes none
(ParkedInGet); and, with the reader's own steps weakly fair and even if no
wait ever ends at its deadline, that every record put is taken, the reader is
told `missed` or `closed`, or a halt ends it (Delivered) and that a CLOSE ends
the reader (CloseEnds). The bounds are capacities of 1 and 2 and four PUTs,
two writers' two each. The header says why one lock section is one step, why
four PUTs need no names and why one OPEN stands for every later one, and what
is left out. `src/lib/queue-test.f` compares the code with the same table step
by step, runs drawn writers, a reader and a close at once, and halts a reader
whose own wait took the halt's wake.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/Queue.cfg spec/Queue.tla
```

A pass ends "Model checking completed. No error has been found."

Six mutants, each a copy of `Queue.tla` with one change, must fail:

- `nowake`, a PUT without a wake (Put's WakeReader becomes
  `UNCHANGED <<parked, hint>>`), violates WakeKept: the reader stays parked
  with a record waiting.
- `outside`, a reader recorded outside the lock (Look parks to a new place
  `late`, added to TypeOK's, with `parked' = FALSE`, and a step of its own then
  sets `parked` and goes to `wait`), violates WakeKept: a PUT between the two
  finds nobody to wake.
- `closenowake`, a CLOSE without a wake (Close's WakeReader becomes
  `UNCHANGED <<parked, hint>>`), violates WakeKept: the reader stays parked on
  a closed queue.
- `nomark`, an overflow without the mark (Put's `Become("missed")` becomes
  `Become("open")`), violates Accounted: records are gone and nothing says so.
- `leftparked`, a GET that leaves its reader recorded (Look's
  `parked' = FALSE` become `UNCHANGED parked`), violates ParkedInGet: a wait
  that ended at its deadline leaves a record that a later PUT wakes.
- `latehalt`, a GET that serves a halt only after its wait (Call's `Enter`
  becomes `rpc' = "look"`), violates WakeKept: the reader's own wait took the
  halt's hint, and GET parks with the halt pending.

## GatePool

`GatePool.tla` models the gate pool (`test/gate-pool.f`): children its caller
starts with no limit on how many run, each a test's process with a task of its
own (GT-POOL-RUN), and a drain (GT-POOL-DRAIN) waiting for every one. A child's
task moves it STARTING (scratch made, then the reaper and the spawn) -> LIVE,
its exit watch open -> EXITED, the exit seen and its time stamped -> STOPPED,
the rest of its group ended and the process reaped -> RETIRED, its scratch
removed and red recorded. A start the host rejects retires the child red, its
tree ended first when the process already runs, with no wait and no retry. Main
starts the tasks, joins the done ones, reports each retired child at its join,
and prints the LIVE children's WAIT lines in a beat of three steps: collect them,
read their CPU time, print a line for each whose exit is not yet stamped. The
lines of the children STARTING, EXITED, STOPPED or ENDING read no CPU time and
change nothing modelled, so NoLie judges them in every state. When main throws,
joins a task that faulted or answers a caught signal, it closes the end pipe and
joins every task: a LIVE child's task sees the pipe closed and moves it ENDING ->
KILLED, its tree ended and its scratch removed. A fault, a task's own throw, makes its child KILLED too, and a KILLED child is never reported. The end
pipe is the one thing of main's that a task's step reads. The pool moves RUNNING
-> DRAINING -> DONE0 or DONE1, or through the join of every task to SIGNALLED or
THROWN. The caller starts every child before its last drain; main's other steps
may run while the pool is RUNNING too, which covers a drain between groups and a
caller's own GT-POOL-STEP.

`GatePool.cfg` assumes that main's steps are fair. It proves that each child is
reported at most once (RetiredOnce); that a child's scratch is removed only
after its tree has ended (ScratchAfterTree); that no WAIT line gives a CPU time
read from a pid already reaped, or follows its child's report (NoLie); that the
last drain returns only when every child is retired and every task joined, the
caller exiting 1 exactly when a child is red (DrainReturns); that on a signal or
a throw every tree has ended and no scratch is left before the pool dies
(EndsTrees); and that the last drain ends once every child's process ends
(DrainEnds). `GatePoolAlone.cfg` lets main stop for good at any step. It proves
that a LIVE child whose process has ended is still retired or killed
(ExitRetires), so a test's end waits for no step of main's.

Both configs take each task's steps and each child's process ending as weakly
fair; a fault need not come, and what a child left behind may never end. In
`GatePool.cfg` a join, the drain's return and the answer to a signal are
strongly fair, since a beat disables them while it runs and the code comes to
each of them between two beats. Left out are a SIGKILL of the pool, which
[Reaper](#reaper) models, a reaper that exits non-zero, what a process that left its reaper's group started, a
stalled reader of the pool's output, a start after GT-POOL-KILL-ALL and before
GT-POOL-RESET, and a signal answered after the last drain. The bound is two
children: 15,188 distinct states in `GatePool.cfg` and 15,188 in
`GatePoolAlone.cfg`.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/GatePool.cfg spec/GatePool.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/GatePoolAlone.cfg spec/GatePool.tla
```

A pass ends "Model checking completed. No error has been found."

Five mutants, each a copy of `GatePool.tla` with one change, must fail: Seen
leaving the exit unstamped violates NoLie, a beat that collected the child
reading its pid after the reap; PhaseLines with the "retired" children too while
the pool is ending violates NoLie, a line in the wait for a task following its
child's report; Retire enabled from EXITED violates ScratchAfterTree, something
the child left behind still running; Seen as a step of main's instead of the
task's violates ExitRetires in `GatePoolAlone.cfg`, the exit never seen once
main stops; Die without every task joined violates EndsTrees. EndSeen leaving
the end unstamped is not a mutant: it runs only once the end pipe is closed, and
no CPU time is read after that.

## PtyTarget

`PtyTarget.tla` models one owner task's PTY targets
(`src/lib/process-pty-handle.f`, `src/lib/process-pty-io.f`) with one record
per child, as WITH-TARGET and WITH-TTY-TARGET run them, nested scopes on a
stack. A scope RESERVEs a record before the spawn; a failed spawn reaps any
child it started and CANCELs the record; COMMIT fills it LIVE, without a watch
when the child has already exited, and IO-ENTER saves IO-SCOPE in its `outer`.
The body may open scopes of its own and close a
descriptor through END-INPUT. Whether it returns or throws, IO-LEAVE
restores IO-SCOPE from the record IO-SCOPE names, TAKE-RAW makes that record
DRAINING, and IO-RETIRE closes the watch, kills and reaps the child, closes
each other descriptor and frees the record by TEARDOWN-DONE. A freed record's
address may be handed out again. It proves that each descriptor is closed at
most once (ClosedOnce), that no record is freed still holding a descriptor
(DrainedBeforeFree), that no record is freed with its child unreaped
(ReapedBeforeFree), that no record is freed twice (FreedOnce), that IO-SCOPE
as a scope returns is what it was as the scope began (ScopeRestored), and that
every record allocated is freed (Freed). The code's steps are weakly fair, and
each depth's body ending strongly fair, since a body that opens a scope cannot
end until that scope returns. The bounds are three nested scopes and three
descriptors per record, at four addresses.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/PtyTarget.cfg spec/PtyTarget.tla
```

A pass ends "Model checking completed. No error has been found."

Three mutants, each a copy of `PtyTarget.tla` with one change, must fail: a
Free enabled before KillReap violates ReapedBeforeFree, the record freed with
its child live; a CloseFd that frees after descriptor Fds - 1 violates
DrainedBeforeFree, the record freed with its last descriptor open; an IO-LEAVE
that leaves IO-SCOPE as it is, not restored from `outer`, violates
ScopeRestored.

## TaskQueue

`TaskQueue.tla` models one task's queue and the wakes other tasks post to it
(`src/lib/task.f` QUEUE, CELL-WAKE, QUEUE-WAKE and QUEUE-RELEASE). The TCB's
QUEUE cell is EMPTY, WOKEN (a wake owed and no queue yet) or MADE (the queue's
descriptor). A waker, at any time, adds 1 to WAKERS, CASes EMPTY to WOKEN,
writes to the descriptor when the CAS met MADE, and adds -1. The owner's run
may open the queue and CAS the cell to MADE; when it meets WOKEN it posts one
wake to its new queue before it waits; then it waits on its queue, a wait
taking the queue's one pending wake, and ends. Once the owner's thread is
joined, the releaser reads the cell: WOKEN it stores EMPTY; MADE it stores
EMPTY, waits for WAKERS to read 0 and closes the queue. Anything else in the
process may open a descriptor number while it is free, the queue's own once it
is closed. It proves that a waker writes only to the open queue
(NoWriteToClosed), that a released run leaves no queue open (NoLeak), that a
wake posted to the run, before its queue or after, is pending whenever the
owner can wait (WakeKept), and that the release ends (ReleaseEnds). The
owner's store of the cell and its post, its end, the releaser's steps and each
waker that has begun are weakly fair. The header says why one atomic step per
atomic-add, CAS, store or load is sound on arm64 and x86-64. The bounds are two
wakers, each waking once, and two descriptor numbers: 3,820 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/TaskQueue.cfg spec/TaskQueue.tla
```

A pass ends "Model checking completed. No error has been found."

Five mutants, each a renamed copy of `TaskQueue.tla` with one change, must
fail under `TaskQueue.cfg`: a Store whose `rpc' = "wait"` reads
`rpc' = "close"` violates NoWriteToClosed, a waker counted before the store
writing to the descriptor after the close; a WakerCas whose `cell' = Woken`
reads `UNCHANGED cell`, the wake dropped before the queue while still owed,
violates WakeKept; a Make whose
`opc' = IF cell = Woken THEN "post" ELSE "running"` reads `opc' = "running"`,
the owed wake never posted, violates WakeKept; a ReadCell whose
`[] OTHER -> "store"` reads `[] OTHER -> "clear"`, the queue taken for WOKEN,
violates NoLeak; a Spec without `WF_vars(Make)`, an owner that may stop
between opening its queue and storing it, violates ReleaseEnds.

## TaskPark

`TaskPark.tla` models one task's park, the hint cell beside it, its owner and
the tasks that wake it (`PARK-NONE src/lib/task.f:408-498`, the park machine;
the cell is `TCB.HINT src/habu/task-abi.f:64`, or `MAIN-HINT` for the main
thread). The cell is NONE (no park), OWED (no park, a hint owed), LIVE (the
park, no hint) or HINTED (one hint outstanding). A waker
(`TASK-WAKE src/lib/task.f:492-498`; `HALT src/lib/task.f:1566-1569`) changes
the owner's state, then sets the hint bit by one CAS that always stores
(`PARK-HINT src/lib/task.f:426-428`, by `HINT-TRY src/lib/task.f:421-424`),
posting the park only when it met LIVE. The owner re-checks its state, then
waits (`TASK-STOP src/lib/task.f:485-488`;
`TASK-STOP-UNTIL src/lib/task.f:1988-1990`); its first wait makes the park
when the cell holds none (`PARK-SELF src/lib/task.f:475-481`;
`MAIN-PARK-CREATE src/lib/task.f:467-471`; `PARK-MAKE src/lib/task.f:435-439`),
moving NONE to LIVE or OWED to HINTED with one post of its own, and a host
that refuses main's semaphore ends the process there. A wait that takes the
count moves HINTED to LIVE (`PARK-TAKE src/lib/task.f:441-442`) before the
caller re-checks; a timed wait may end at its deadline having taken nothing.
A task's run may end and the next one start, whose activation takes a posted
count and clears the cell (`PARK-DRAIN src/lib/task.f:453-454`, from
TASK-START's `PARK-DRAIN src/lib/task.f:1452`). A task's park is made by
PREPARE's `PARK-CREATE src/lib/task.f:446-449` before any waker can find the
task running, and a task whose PREPARE fails never runs; the model lets
wakers come first, as they do for the main thread. It proves that the
posts made, in flight and taken but not cleared number one exactly while the
cell holds HINTED and none otherwise, so the park's count never passes one
(OnePost); that an owner about to block on an empty park has read every
change, or a waker still to hint will post (WakeKept); and that an owner
blocked in its wait while a change is unread leaves the wait (WaitEnds),
assuming only that a wait with a count to take takes it and that a waker that
has changed the state hints and posts; nothing is assumed of the owner's own
code. One thread makes each park, by construction: PARK-MAKE's only callers
are PREPARE's PARK-CREATE, which makes a task's park before the task runs, and
MAIN-PARK-CREATE, which main's PARK-SELF calls only where TASK-SELF-N is 0;
only the main thread runs main-region code, since another thread entering a
callback bound to the main region dies in the thunk, on the owner another
thread holds (CB-OWNER-BUSY) or on a region with no foreign call open
(CB-NO-FRAME) (`BCB-ENTER src/habu/habu1.f:2264-2292`,
`region-found src/habu/habu1.f:2559-2572`,
`CB-OWNER-BUSY$ src/habu/habu1.f:2647-2649`; the ffi-callback suite's
`SLEEPING test/ffi-callback-child.f:40-44` and
`OUTSIDE test/ffi-callback-child.f:34-38` cases show both). The header says
why one atomic step per CAS, store or load is sound on arm64 and x86-64. Left
out: a forked child, which forgets main's park and its hint and, except on
macOS, where fork copies no Mach port, sets each task's cell to LIVE where its
park holds no count, before any other thread runs: no post of the parent's
lands there (`HINTS-SETTLE src/lib/task.f:1180-1185`, with
`HINT-SETTLE src/lib/task.f:1164-1169`, from
`CHILD-RESET src/lib/task.f:2181-2186`). The bounds are two wakers, each
changing the state twice: 912 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/TaskPark.cfg spec/TaskPark.tla
```

A pass ends "Model checking completed. No error has been found."

Six mutants, each a renamed copy of `TaskPark.tla` with one change, must fail
under `TaskPark.cfg`: a Hint whose `IF cell = Live THEN "post"` reads
`IF cell \in {Live, Hinted} THEN "post"`, a post per wake, violates OnePost; a
Make whose `cell' = IF cell = Owed THEN Hinted ELSE Live` reads `cell' = Live`
and whose `opc' = IF cell = Owed THEN "post" ELSE "wait"` reads
`opc' = "wait"`, the owed hint dropped, violates WakeKept; a Take whose
`opc' = "clear"` reads `opc' = "check"`, a take never cleared, violates
OnePost; a Drain whose THEN branch adds `UNCHANGED cell` and whose ELSE branch
adds `cell' = Live`, with `cell` dropped from its last UNCHANGED, a clear with
a post in flight, violates OnePost; a Spec without
`\A w \in Wakers : WF_vars(Hint(w) \/ Post(w))` violates WaitEnds; a Spec
without `WF_vars(Take)` violates WaitEnds.

## ContextEntry

`ContextEntry.tla` models one callback slot's entry and the tasks that bind and
unbind it (`src/lib/task.f` CONTEXT-BIND and CONTEXT-UNBIND): the owner cell,
IDLE or BUSY, and the region the entry names, so the entry is FREE, BOUND or
BUSY. Each task binds the slot to its own region, may bind it again while its
binding stands, and unbinds it only after a bind of its own won. A bind CASes
the owner IDLE -> BUSY, else is rejected with nothing moved; holding BUSY it
reads the region, names its own when there is none, and hands the entry back,
winning unless the entry named another region. An unbind CASes IDLE -> BUSY,
yields and CASes again while it meets BUSY, and holding BUSY names no region and
hands the entry back. It proves that a mover reads and stores the entry only
while BUSY is its own (OneMover); that a won binding names its task's region
until that task unbinds it (BindingKept); and that an unbind that started
unbinds the entry and returns, no other mover's BUSY rejecting it (UnbindEnds).
A bind or unbind under way is weakly fair; the unbind's CAS is strongly fair, an
assumption: another task's binds can keep taking BUSY, but each hands it back,
so the entry keeps coming back IDLE, and the unbind is assumed to CAS during one
of those IDLE spells in the end. Left out: a caller binding, whose bind takes
BUSY only from IDLE and hands a bound entry back rejected as a losing bind does,
and which an unbind takes from CALLER 0 by the same loop; a thread inside the
slot, which rejects an unbind by design; a task's end, which takes BUSY by the
same CAS; the yield, which moves nothing; an unbind by a task whose binding it
is not; and binds of the main region by several tasks, which all win one
binding. The bound is two tasks, the owner and one other mover, the fewest in
which an unbind meets another's BUSY: one mover holds BUSY at a time, and a bind
that meets it moves nothing, so a third task reaches no other state of the
entry: 25 distinct states.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/ContextEntry.cfg spec/ContextEntry.tla
```

A pass ends "Model checking completed. No error has been found."

Three mutants, each a cfg, must fail on its one property:
`ContextEntry-reject.cfg` (OnBusy "reject"), an unbind that meets BUSY rejected
E-TASK-STATE as the code was before it waited, violates UnbindEnds when a bind
reads the entry while its owner unbinds; `ContextEntry-take.cfg` (OnBusy
"take"), an unbind that meets BUSY and goes on as though its CAS had taken it,
stores and hands back an entry another mover holds, and violates OneMover;
`ContextEntry-early.cfg` (BindOrder "read"), a bind that reads the region before
its CAS and decides on that read, names its region over a binding another task
won after the read, and violates BindingKept:

```sh
for m in reject take early; do
  tlc -workers 4 -metadir /tmp/habu-tlc -config spec/ContextEntry-$m.cfg spec/ContextEntry.tla
done
```

## WebSession

`WebSession.tla` models the renewal of the records of one name, a kind and a
digest, of `src/lib/net/web-session.f` across the connection tasks that look
the name up, and the name's file in the store. A sign-in's name is never
reused; a link's is, when its key is linked again, so a make may link a new
record of the name while an older one is held, asking or waited for. Every
record linked takes the next serial; an ask's end acts only on the record of
the serial it found, and a wait on that record or, by a new look, a later one.
A guard looks the name up under TABLE-LOCK: a fresh record admits, a stale one
another guard renews admits while its access token is unexpired and otherwise
makes the guard a waiter of that renewal, by the record's serial and round, and
a stale settled one is dropped when it has no refresh token, else made asking
with that guard the renewer of its serial. The renewer first saves the record
again when it is behind, so its file holds the refresh token the ask presents
unless that write fails, then asks the issuer holding no lock; the ask ends
with tokens, which RENEWED puts in the name's record when it is held with that
serial, and only then saved; with E-REJECTED, which ends the record when it is
still held with that serial, checked under STORE-LOCK; or with any other end, a
halt included. However it ends, the finally settles the record when it is held
with that serial, in its next round, and, whatever it found, wakes every parked
waiter. A waiter, in BEARER's PARKED-UNTIL, links itself among the parked
waiters, parks in TASK:WAIT while the record of its serial is held in the round
it was found in, serving a halt before every wait, and unlinks itself however
it leaves; a halted waiter
ends there, and any other looks at a later record of the name as a new request
does; else, never claiming the record
of its serial, it admits by that record's unexpired token, answers 503 by an
expired one, or answers none when no record is held. The renewer, unless its
ask admitted, looks at the name again as a new request does once the record of
its serial is no longer held, and else answers 503. The
parked waiters are shared by every name, so a settle of another name wakes this
one's waiters too, which sends them back to wait. A TASK:HALT may reach a
waiter at any step of its wait.
Any guard may drop a sign-in's record at any time (END, an idle record, a
callback's sweep); a link is never idle, so only END and a stale one's missing
refresh token drop it. A dropped sign-in is held again only by a restart that
reads its file, since a new one has a new id. A link's make and its look,
OAUTH-LINK's callback and TOKEN, call FILED and HELD as a sign-in's do, and its
DROP is END's removal. Time is not modelled: a fresh record may go stale, and a
stale one's token expire, at any step.

It proves that at most one ask is in flight for each record and that a held
record is asking exactly while a renewer of its serial is in flight; that a
rejected ask removes a file and drops a record only of its own serial; and that
every ask ends with the record it claimed settled, dropped or replaced; that a
waiter blocked in TASK:WAIT with no wake to take is not halted and has the
renewal it waits for in flight, whose settle wakes it, so no wake is lost and a
halted waiter never blocks, that a waiter whose record is
held in a round that has not passed has the renewal of its serial in flight,
that a waiter never renews the serial it waited on, that it answers 503 by its
record only once the round it was found in has passed, so never while the
renewal it waited for is still in flight, and that every waiter ends. That an
ask, and so a wait, ends rests on BEARER bounding the token endpoint's answer
(TOKEN-TIMEOUT-MS).

A look that only answers is a step that changes nothing in the model, so TLC
checks nothing of what a guard answers without waiting: a copy whose guard
answers 503 at once where WAITED makes it wait passes every property. That a
guard waits exactly when it finds another guard's renewal in flight and the
record's token expired, and admits at once while the token is unexpired, rests
on Look matching WAITED in `web-session.f`, checked by reading.
Nor does any property read that RENEWED puts tokens only in the record of the
serial its ask found (`web-session.f` RENEWED's serial compare), or that a
renewer whose ask did not admit looks again before it answers 503 (GUARD-OF's
SERIAL-HELD?): both are checked by reading.

The store: a make holds STORE-LOCK while it writes the new record's file over
the name's, then, under TABLE-LOCK, takes out any held record of the name and
links the new one; a write that throws removes the file and drops a held record
of the name, and keeps no record. A renewal's save takes STORE-LOCK, reads the
name's record under TABLE-LOCK and writes only while one is held; a write that
throws leaves the old file, or the new one in place unsynced, and marks the
record behind. A look that would admit a record behind, and a renewer before
its ask, first saves it again: under STORE-LOCK it reads and writes the record
only while it is still behind, so parallel looks write it once. END and a
rejected refresh take STORE-LOCK, remove the file, then take the record out
under TABLE-LOCK. An idle record, or a stale one with no refresh token, is
taken out under TABLE-LOCK, then its file is removed under STORE-LOCK while no
record of the name is held, since a make linked since owns it; a sweep holds
STORE-LOCK across both and TABLE-LOCK for the first alone, and syncs once after
its last unlink. Any removal may fail and leave the file, or its unlink
unsynced: END then answers 500, its record out of the table and its cookie
kept, and may be asked again. A flag STORE-LOCK guards says that the store's
last sync failed. An absent file counts as removed with no sync unless the flag
is set, so END of a record nobody holds flushes no disk, and END asked again
after a failed sync answers success only when its own sync passes. The
directory is modelled as the process sees it and as the disk holds it: an
unlink changes the first, a sync makes the second equal, and a power loss makes
the first equal the second. A file holds the make whose record it is and its
tokens. A restart, at any step, with or without a power loss, loses the tasks,
the memory and the locks, keeps the files, reads each back, one a failed
removal or a thrown make left included, and syncs the directory. A record's
serial is modelled by its make's count, which its file keeps: the code gives a
record read back a new serial, but a restart loses every serial a task carried.
Only a name a make linked has its cookie, or its key, with a client: a guard
and END need it, a sweep does not.

It proves that a held record has its file but between the two steps of a
removal; that with no save or make under way the file holds the held record's
last tokens unless the record is behind, and with no drop or make under way a
dropped record has none unless its removal failed, a save that raced the drop
included, across makes that link a new record of the name; that a dropped
record's file goes, unless its removal fails or a record of the name is held
again; and that a record whose END answered success, or that a rejected refresh
ended with its file, is never held again, across restarts and power losses: a
record held after it is a later make's. A sign-in dropped idle or stale whose
file still stands when the process ends is read back, idle or stale again.
LookResaves proves that a look that claims a record behind, and a waiter's last
look or a renewer's look again that admits one, first saves it again; a new
request's look that admits changes nothing in the model, so that it saves first
rests on GUARD-OF's behind branch in `web-session.f`, checked by reading.
ResaveCurrent proves that such a save, once it ends with a write that passed or
finds the record current, leaves the file as seen and on the disk holding that
record's tokens, so a restart reads them back.

That a dropped record's file goes, that every ask ends and that every waiter
ends (FileGoes, Ends and WaitEnds) rest on an assumption: a task waiting for
STORE-LOCK or TABLE-LOCK, OS mutexes with no promise of fairness, gets it in
the end.

A directory sync that passes is taken to make every earlier change to that
directory durable, even after an earlier sync of it failed: journaling
filesystems such as ext4 and XFS abort their journal on a failed commit, so
later syncs fail too; POSIX does not promise it.

Two constants shape a config. Links FALSE models a sign-in: the name is never
reused, and Makes 1. Links TRUE models a link: no record is idle and the name is
linked again, and Makes 2, one link and one link again, the fewest that reuse
the name. Every config runs on two tasks: a waiter reads only its own hint,
halt and round, and a settle wakes every waiter alike, so a second waiter shows
nothing new. `WebSession.cfg` (sign-in) checks every invariant and property.
`WebSession-links.cfg` (link) checks every invariant and action property under
task symmetry, and `WebSession-linkslive.cfg` (link) Ends, WaitEnds and
FileGoes with none, since symmetry makes TLC's liveness checking unsound. Check
each from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-links.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-linkslive.cfg spec/WebSession.tla
```

A pass ends "Model checking completed. No error has been found."

- `WebSession.cfg` distinct states: 50,086, depth 55.
- `WebSession-links.cfg` distinct states: 191,077, depth 69.
- `WebSession-linkslive.cfg` distinct states: 380,639, depth 68.

Twenty-three mutants must fail. Each sets Mutant to its cfg's suffix, which takes
one piece of the code out, runs on two tasks with the constants of the smaller
config that lets it fail, and checks TypeOK and the one property it violates.

- `WebSession-reject.cfg`, SERIAL-HELD? without its serial compare, link:
  RejectOwn; an old link's rejection removes the new link's file and drops it.
  TLC: exit 12, RejectOwn violated, a trace of 16 states.
- `WebSession-forget.cfg`, FORGOTTEN without its HELD?, link: Filed; a link
  dropped stale with no refresh token is linked again before FORGOTTEN runs,
  which then removes the new link's file.
  TLC: exit 12, Filed violated, a trace of 10 states.
- `WebSession-wake.cfg`, SETTLED that wakes only when it settled its own record,
  sign-in: WakeOwed; a guard drops an idle record while its renewal is in
  flight, and the renewal's settle leaves its waiter blocked.
  TLC: exit 12, WakeOwed violated, a trace of 18 states.
- `WebSession-wait.cfg`, ROUND-OVER? without its serial compare, link:
  WakeOwed; a waiter of an old link waits again on the new one, which nobody
  renews.
- `WebSession-settle.cfg`, SETTLED without its serial compare, link: Agrees; an
  old link's renewer settles the new link's record while the new link's
  renewal is in flight.
  TLC: exit 12, Agrees violated, a trace of 15 states.
- `WebSession-faildrop.cfg`, FILED without DROPPED after a write that threw,
  link: Filed; the name's held record stays while its file may be gone.
  TLC: exit 12, Filed violated, a trace of 8 states.
- `WebSession-noresave.cfg`, a look that admits a record behind without saving
  it again, sign-in: LookResaves; a renewal's save fails and its waiter's last
  look admits the renewed record, the file still holding the tokens before the
  renewal. A new request's look that admits changes nothing in the model, so
  TLC shows a waiter's last look or a renewer's look again.
  TLC: exit 13, LookResaves violated, a trace of 20 states.
- `WebSession-claimresave.cfg`, a renewer that asks without saving a record
  behind first, sign-in: LookResaves; a renewal's save fails, the record goes
  stale again, and a look claims it and asks at once, the file still holding
  the refresh token before the renewal.
  TLC: exit 13, LookResaves violated, a trace of 16 states.
- `WebSession-unlocked.cfg`, a save without STORE-LOCK, sign-in: FileFollows; a
  save reads the record held, a drop takes it and removes the file, and the
  save writes the file back.
  TLC: exit 12, FileFollows violated, a trace of 17 states.
- `WebSession-dropfirst.cfg`, END that drops before it removes, sign-in:
  EndedStays; a restart between the two reads the ended record back.
  TLC: exit 13, EndedStays violated, a trace of 7 states.
- `WebSession-failok.cfg`, END that answers success after a failed removal,
  sign-in: EndedStays; a restart reads the file left.
  TLC: exit 13, EndedStays violated, a trace of 8 states.
- `WebSession-nosync.cfg`, END that answers success on an absent file without
  the sync the flag asks for, sign-in: EndedStays; a removal's unlink passes and
  its sync fails, END then finds no file and answers success, and a power loss
  brings the record back.
  TLC: exit 13, EndedStays violated, a trace of 12 states.
- `WebSession-linkfirst.cfg`, a make that links before it writes its file,
  sign-in: Filed.
  TLC: exit 12, Filed violated, a trace of 4 states.
- `WebSession-unfair.cfg`, FORGOTTEN that need not run once begun, sign-in:
  FileGoes; a guard takes the record out and its file stays.
  TLC: exit 13, FileGoes violated after the whole search.
- `WebSession-reclaim.cfg`, WAITED that claims a record another guard renews
  once its token is expired, sign-in: OneAsk; two asks of the record are in
  flight.
  TLC: exit 12, OneAsk violated, a trace of 8 states.
- `WebSession-round.cfg`, SETTLED that does not move the record to its next
  round, sign-in: WaitHasAsk; the renewal settles and its waiter stays in a
  round with no renewal in flight.
  TLC: exit 12, WaitHasAsk violated, a trace of 13 states.
- `WebSession-await.cfg`, AWAITED without its serial compare, sign-in:
  WaiterNeverRenews; a renewal ends with no tokens, and its waiter's last look
  claims the record of the serial it waited on.
  TLC: exit 13, WaiterNeverRenews violated, a trace of 16 states.
- `WebSession-current.cfg`, SAVE-HELD that marks the record current whatever
  its write answered, sign-in: ResaveCurrent; a renewal's write renames the
  file in place and its sync fails, and a renewer's resave finds the record
  current, the disk still holding the tokens before the renewal.
  TLC: exit 13, ResaveCurrent violated, a trace of 18 states.
- `WebSession-retry.cfg`, SAVED that writes again after a write that throws,
  sign-in: Ends; on a disk whose writes keep failing the renewal never ends.
  TLC: exit 13, Ends violated after the whole search.
- `WebSession-stays.cfg`, an ask with no bound on the token endpoint's answer,
  a step that only stutters, sign-in: Ends; the renewer stays asking.
  TLC: exit 13, Ends violated after the whole search.
- `WebSession-hang.cfg`, PARKED-UNTIL that stays at ROUND-OVER? once the round
  is over, a step that only stutters, sign-in: WaitEnds; the waiter stays.
  TLC: exit 13, WaitEnds violated after the whole search.
- `WebSession-early.cfg`, ROUND-OVER? that answers the round over at its
  first check, sign-in: WaiterOutcome; the waiter answers 503 by its expired
  token while the renewal it waits for is still in flight.
- `WebSession-halt.cfg`, PARKED-UNTIL that serves no halt at its loop's head,
  sign-in: WakeOwed; a halted waiter takes the halt's wake and blocks again
  while the renewal it waits for is in flight.
  TLC: exit 12, WakeOwed violated, a trace of 13 states.

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-reject.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-forget.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-wake.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-wait.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-settle.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-faildrop.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-noresave.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-claimresave.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-unlocked.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-dropfirst.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-failok.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-nosync.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-linkfirst.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-unfair.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-reclaim.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-round.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-await.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-current.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-retry.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-stays.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-hang.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-early.cfg spec/WebSession.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WebSession-halt.cfg spec/WebSession.tla
```

## McpClient

`McpClient.tla` models one entry of MCP's client table (`src/lib/net/mcp.f`)
through three OPENs by two owner tasks, with any task free to REQUEST-STOP any
client value it was given, a stale one included. Each hold of LOCK is one
step, QUEUE's check and transfer start and REQUEST-STOP's stop and cancel each
one hold; RETIRE is one step, since once HANDLE-TAKE has left the entry's
handle none no other task reaches it. An owner opens, asks (each exchange's
PREPARE, QUEUE, TRANSFER and SETTLE, TOOLS' later pages straight from SETTLE)
and closes; a halt is served at CURL:NEXT while the transfer is in flight,
which gives the transfer up and leaves the handle in the entry, at PREPARE's
`0 TASK:HALT-UNWIND` before each exchange, or between calls, and the owner then
closes in its finally, as CLOSE's comment asks of a caller that must survive a
halt. NEXT takes the reply of a transfer that has ended, halted or not, so
without PREPARE's unwind a halted owner whose every page ends before its take
would page on. CURL:CANCEL ends a transfer in flight unless it finished first,
when NEXT still collects its reply. It proves that a stopped entry is never used: no
transfer starts on it and no reply of a transfer in flight when the stop came
is taken; that an entry is given back at most once per OPEN, holding no
handle; and that an owner that closes, or is halted, gives its entry back. A
transfer with no limit may never end, so the loop's finish is not fair.

Check it from the repository root:

```sh
T=~/.agents/bin/tlc-neubau
TLC_MEM=2 $T spec McpClient.cfg McpClient.tla -workers auto -lncheck final
TLC_MEM=2 $T spec McpClient-m-prepare.cfg McpClient.tla -workers auto -lncheck final  # fails
```

A pass ends "Model checking completed. No error has been found.": 1,899
distinct states of 8,185 generated, depth 24. `McpClient-m-prepare.cfg`, whose
PREPARE serves no halt, violates GivenBack: a halted owner whose every page
ends before its take pages on. A copy whose CLOSE gives the entry back without
RETIRE violates GivenOnce in 11 states.

## HttpServe

`HttpServe.tla` models the HTTP server of `src/lib/net/http.f` with a task per
accepted connection: BIND, START and STOP on the main thread, the listener
task, one task per connection and the clients. The run cell is idle, bound,
starting, running or stopping. BIND binds, or adopts the socket systemd
passed, and moves idle to bound, serving nothing; STOP moves bound back to
idle, closing the socket unless systemd passed it. START, from idle, binds or
adopts as BIND does, and from bound serves the socket BIND holds; it opens the
waker and activates the listener, goes running once the listener has armed its
polls, and rolls back to idle, closing the socket unless systemd passed it,
when the bind or the listener's start fails. Beside the IPv4 socket the server
listens on a unix socket it always binds itself: BIND and START open it in the
step that opens the IPv4 one, and every step that closes the IPv4 one, or would
but for a passed socket, closes it and drops the connections pending on it.
The listener arms an accept poll on each socket and waits on both at once. A
client connects to either socket while it is open; without a passed socket the
two open and close together, so a unix connection takes a TCP one's steps and
clients connect over TCP only. UnixWithTcp, checked in HttpServe.cfg, holds by
construction; it guards that reduction, failing if an edit opens or closes the
two sockets in different steps. The
listener accepts a pending connection in one step: it makes the record and the
task, registers HTTP's cleanup first, links the record into LIVE and activates
the task; a thread-start failure gives back what was made, answers the
connection 500 and closes it, and the listener goes on. An accept short of
descriptors gives up the listener's spare descriptor, accepts the connection
with it, answers 500 and shuts it down, keeping its socket as the spare, with
no record or task made (Shed); nothing waits for a descriptor. An accept that
fails again once the spare is given up, or a spare not opened again, ends the
process, which closes every socket: it is left out, as are a broken accept, a
failed accept or wake poll and a throw once the listener has armed its polls,
each of which ends the process too.
On the waker it drains the waker, swaps ENDED to empty, and for each record
taken unlinks it, joins its task, frees the task and frees the record. A
connection's task serves it for its whole life through idle, reading,
handling, draining (reading what its handler left unread of the body before
the answer goes), lingering, taken and after, and its body ends on a peer
close, a deadline, a handler's throw or closing answer, the end of after, or a
halt.
The body's finally closes the socket when a CAS of `live` from 1 to 0 wins; a
take-over stores 0 and the taker closes the socket itself. HTTP's cleanup, run
last on the record the task's run was given, closes the socket when the same
CAS wins, counts the task left, pushes the record on ENDED and wakes the
waker; so a task whose run throws before its body, registering its thread,
gives its record back too. The body stores the record, then opens the task's
queue inside its catch, so an open that throws answers 500 and ends the body
through its finally, which closes the connection. A wake posted to an open
queue stays pending until a wait of the task takes it, and one posted to a task
whose queue is not open is dropped. A wait for a request (idle) reads STOPPING?
first: once it is true the wait lingers, parked until bytes, a peer close or
the linger's end, and takes a wake without leaving. Else, and in a wait for
more of a request or of its unread body (reading, draining), which reads no
STOPPING?, it parks until bytes, a peer close, its deadline or a wake, and a
wake sends it back to the read. An answer that reads STOPPING? true before its
send closes the connection, and so does a drain that ends short of the whole
body. An answer given in pieces (HTTP:WRITE) changes no state of this: its
drain, its head and its pieces are waits of the handler, inside handling. It
reads STOPPING? before its head, and once more when the handler returns, which
decides as for any answer whether the connection is kept; one whose handler
throws, whose send fails or that ends short of its stated length is cut, and
ends the body as a handler's throw does. The spec splits the read from the
park, so a task may be descheduled between them, and lets a handler's own
waits, those of its BODY$ and READ among them, take the wake.
STOP moves to stopping, wakes the waker and kills the listener,
walks LIVE waking each record's task's queue, reads the count of started
tasks, waits until every task has left or the bound passes, sets the kill
count, walks LIVE again killing and freeing each task, closing its socket when
the CAS wins and freeing its record, then releases the waker, empties ENDED
and goes idle.

It proves that each socket is closed at most once and a reaped record's
socket is closed, by the task, STOP or its taker (ClosedOnce, SocketClosed);
that each task is joined and freed at most once, freed only once joined
unless it never started, and its record freed after that and once off LIVE
(JoinFree); that no connection is accepted once STOP has read the count of
started tasks (NoAcceptAfterStop); that every ended record is reaped
(EndedReaped); that LIVE holds exactly the records made and not yet unlinked,
and ENDED only linked ones while a listener may swap it (Lists); that STOP
ends idle with LIVE and ENDED empty, no listener, socket BIND or START bound or
signalled waker, no unix socket open, and every record reaped, though a TCP
connection may still be pending on a passed socket (StopIdle, StopEnds); that
nothing closes a passed socket (PassedOpen); that a bound run holds both
sockets open and serves nothing (BoundHeld), and keeps them open until the
START that follows serves them unless a STOP or a failed START gives them back
(PortKept); that a live listener's sockets are both open (UnixServed); that a
START, after a STOP
included, goes running unless it failed (StartWorks); that a connection pending
on a listening socket is taken in time unless the listener stops (PendingTaken);
that the kill count
equals the tasks still in their body when STOP counts (KillCount); and that a
task parked in a wait after STOP's walk woke it has a wake pending
(NoLostWake), so no wait sleeps through a stop to its deadline.

Time is not modelled: a deadline and STOP's bound may pass at any step. A
handler may run for ever, and a halted one reaches a pause. The spec takes as
facts about the code, which it does not check, that nothing in the listener's
accept pauses and that a batch of records is reaped whole before its next
pause, since JOIN waits on a semaphore a halt does not end; and that BIND, and
STOP of a bound run, are each one step, since no listener or task is alive then
to read the run. It leaves out the hint a leaving task gives STOP, whose wait
re-checks the counts, so a lost hint would only make it wait to its bound; what
a taker does with the socket beyond closing it; and a pending connection the
OS dropped itself, as macOS does at EMFILE, or that aborted before accept took
it.
The bounds are two clients, each connecting once, and two STARTs, so one START
follows a STOP; either START may follow a BIND, and a BIND may be stopped
unserved; HttpServePassed.cfg has the same bounds with the IPv4 socket systemd
passed: 179,111 and 184,853 distinct states, depth 67, in 54 s and 43 s with
`tlc-neubau -workers auto -lncheck final`. With each client connecting twice
they are 1,367,491 and 1,418,218 distinct states, depth 78, an explorer's count
with every invariant holding (liveness not checked); at the measured rate they
take about 410 s and 330 s, past tlc-neubau's 300 s limit.

Check it from the repository root:

```sh
~/.agents/bin/tlc-neubau spec HttpServe.cfg HttpServe.tla -workers auto -lncheck final
~/.agents/bin/tlc-neubau spec HttpServePassed.cfg HttpServe.tla -workers auto -lncheck final
```

A pass ends "Model checking completed. No error has been found."

Fifteen mutants, each a change to one or two actions, must fail: Swap before
Drain, the listener swapping ENDED before it drains the waker, violates
EndedReaped, a record pushed between the two waiting on ENDED with its wake
drained; End and StopReap closing without the CAS on `live` violate
ClosedOnce; StopCall reading the count of started tasks, before the listener
has left, violates NoAcceptAfterStop; the listener freeing a task before it
joins it violates JoinFree; the task opening its queue after its first
STOPPING? read, not before it, violates NoLostWake, STOP's wake dropped
between the read and the park. BindCall leaving both sockets unopened
violates BoundHeld in both configs, and BindCall enabled while stopping
violates it in both, a STOP under way in a bound run; StartCall from bound
giving back both sockets, which Bind binds again, violates PortKept in both
configs. Leave keeping the unix socket open violates UnixWithTcp in
HttpServe.cfg and StopIdle in HttpServePassed.cfg; StopKill closing both
sockets while the listener's polls are armed violates UnixServed in both; in
HttpServePassed.cfg, Bind leaving the unix socket unopened violates
UnixServed, BindCall leaving it unopened violates BoundHeld, StartCall from
bound giving it back violates PortKept, and a pending unix connection kept
when the unix socket closes, or a unix connect while it is closed, violates
StopIdle.

## WsSocket

`WsSocket.tla` models WebSocket handler calls running on each socket's own
connection task (`src/lib/net/ws.f`), with WS's one I/O task, a sender, the
peer, ACCEPT, START and STOP, and a halt of a socket's task. ACCEPT, on the
connection's task, reserves a free slot, whichever entry the slots' POOL
gives, which holds no count, so every socket finds one; it opens the slot,
names its task the slot's runner and queues `opened` in the slot's one call,
or gives the slot back while WS stops. The route handler that called ACCEPT
runs on; once it returns the task loops: under LOCK it ends once its slot has
been retired, takes the queued call, copying the slot's handler, argument and
message, or else waits, and it re-checks after every wait. A halt, such as
HTTP:STOP's, may come at any time, while the route handler runs too; however
the task ends, it gives up a slot still its own under LOCK, by the cleanup
registered on its end before ADOPT: the slot names no runner, its socket is
lost and a queued call dropped, and the I/O task retires the slot, or the task
itself once the I/O task has left. The I/O task queues a message, or `closed`
once the socket is closed and no call is out, and wakes the runner in one LOCK
hold, the runner's park holding at most one hint however many wakes arrive
(TaskPark); it reads no more from a socket whose call is out. A sender closes
through a handle it holds at any time, and the peer sends, closes or is lost
at any time. STOP sends 1001, waits for the I/O task to leave, kills it at the
deadline, its cleanup retiring each slot with no call and waking its runner,
waits for handshakes and calls, and drops each call still queued. It proves
that `opened` is a socket's first call and its only one; that messages are
told in the order read, one call at a time; that `closed` is told at most
once, last, and is told to every closed socket unless its STOP passed the
deadline or its task was halted; that a slot is retired once and never with a
call running; that a stale handle reaches no later socket, by a send or by a
socket task running another socket's call; that a run holds only its own
sockets, so START waits while a call is out; that no wake is lost: a queued
call is run or its socket retired; that no wake goes to an ended task
(NoWakeToEnded); and that every socket's task ends once its socket is closed
or retired or the I/O task has left (TaskEnds). A socket's task, the I/O
task's own steps, a closing socket's timer and a claimed START or STOP are
weakly fair; a connection's arrival, the peer, the sender, a halt and STOP's
deadline are not. The bounds are two sockets, one restart and a halt of the
first socket's task, with two messages each for the invariants
(`WsSocket.cfg`: 1,473,080 distinct states of 6,352,721 generated, depth 56)
and one each for ClosedTold, NoLostWake and TaskEnds (`WsSocket-live.cfg`:
599,512 distinct states of 2,491,429 generated, depth 48); all of them at two
messages come near `tlc-neubau`'s 300 s limit.

Check it from the repository root:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WsSocket.cfg spec/WsSocket.tla
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/WsSocket-live.cfg spec/WsSocket.tla
```

A pass ends "Model checking completed. No error has been found."

Five mutants must fail, each at one message too: the I/O task waking the
socket's task before it queues the call violates NoLostWake, the task taking
that wake, waiting again, and the call then staying queued; the task reading
the call outside LOCK, before it takes the call, violates OpenedFirst,
`opened` copied again for the message queued after it; Cleanup retiring a
slot without waking its runner violates TaskEnds, the task waiting for ever
on a retired slot; a halted task ending with its slot left as it was violates
NoWakeToEnded, the slot naming an ended task; and a take that leaves the hint
for the next wait to clear, posts meanwhile absorbed, violates NoLostWake,
ClosedTold and TaskEnds. The first, third and fifth also deadlock, and TLC
stops at the deadlock (exit 11) unless `-deadlock` turns that check off.

## AioRecords

`AioRecords.tla` models AIO's records as they move between tasks
(`src/lib/aio.f`). A record is FREE, ARMED or DONE, and its owner is a task,
pushed by a POLL-INTO worker, or OWNER-CONFIRMED once the worker's arm held. A
task claims its own records (POLL, TIMEOUT: OWN-CLAIM, onto its OWNED list by
OWNED-PUSH), takes a group by GROUP+ of its own record while the group's count
is 0 (G-ADD, onto its HELD list), leaves it (GROUP-: G-LEAVE), ends its records
(its wait, CANCEL, GROUP-GIVE-BACK) and frees them (AWAIT, AWAIT-ANY: TAKE,
G-LEAVE then REC-FREE). A worker's POLL-INTO into a group another task holds
claims the record with the owner pushed (INTO-CLAIM), raises the count only
while it is above 0, else gives the record back (G-PIN, REC-GIVE), pushes it
onto the group's inbox (INBOX-PUSH), then, when its arm held, CASes the owner
from pushed to OWNER-CONFIRMED; that CAS and each step before it are steps of
their own, so they race the holder. The holder adopts its inbox in its waits,
CANCEL, AWAIT, GROUP- and AWAIT-ANY (G-ADOPT: INBOX-TAKE, then ADOPT-ONE per
record), where ADOPT-OWNER makes the owner the holder by its CAS or, after it
read OWNER-CONFIRMED or its CAS lost to the worker's, by its store, then
OWNED-PUSH. A task's exit (SCRUB) drains each held group's inbox onto its own
OWNED list (GROUPS-RELEASE, INBOX-DRAIN) and sets the count to 0, then frees
every record on its OWNED list (SCRUB-ONE). POLL-INTO's caller keeps that one
task holds the group from the call until it returns, and that the call returns
before that task's exit begins: a holder's exit begins only while no POLL-INTO
into a group it holds is between its claim and its return, and no POLL-INTO
begins into a group whose holder is exiting or has ended. It proves that a
record not FREE is on its owner's OWNED list, once, and on no other OWNED list
and on no inbox, unless it is a POLL-INTO record not yet adopted, which is on
its group's inbox and on no OWNED list, or in the worker's hands before its
push or the holder's between INBOX-TAKE and ADOPT-OWNER (OnOwnersList); that
no record is freed twice in one claim (FreedOnce); that once every task has
ended every record is FREE and every inbox empty (NoneHeldAtEnd); and that a
record whose owner is OWNER-CONFIRMED had the arm of the worker that claimed
it hold, as else the holder never arms it and it never ends (ConfirmedArmed).
Descriptors, chains, the deadline heap, events, the done list and the queue
are left out: none moves a record between tasks (an event the worker armed in
the holder's queue names a descriptor the holder looks up in its own chains);
an end is one step of the owner. The bounds are three tasks, two records and
one group. Two tasks make the worker and the holder; the third is a second
worker, so two POLL-INTOs into one group run at once: it claims a record again
by its own POLL-INTO after the holder adopted and freed it while the first
worker's CAS is still to come, and ConfirmedArmed checks that late CAS on a
record another worker claimed again. Two records put two on one OWNED list at
an exit, and the holder's own record beside a POLL-INTO one in a group;
nothing crosses groups, so one group suffices. No liveness property is
checked, so the tasks and the records are taken as symmetric.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/AioRecords.cfg spec/AioRecords.tla
```

A pass ends "Model checking completed. No error has been found."

Three mutants, each a copy of `AioRecords.tla` with one change, must fail:
INBOX-DRAIN setting the owner without OWNED-PUSH violates OnOwnersList, a
record the exit drained owned by the task and on no list; an exit walk that
frees only the list's head and ends violates NoneHeldAtEnd, a record not
FREE left on the OWNED list of an ended task; and
`Pushed(w) == [k |-> "pushed", t |-> None]`, every worker pushing one value,
violates ConfirmedArmed, the first worker's late CAS confirming a record the
second worker claimed again before that worker's arm held.

## OutRoot

`OutRoot.tla` models an out root's reclaim machine (`src/lib/build-out.f`):
processes that build into one out root, each running an
hb whose stamp names its tree `<out>/obj/<stamp>`. A process moves OUT ->
ENTERING (Enter: FS-LOCK:WAIT on `<out>/obj`) -> IN, and ends in any state,
the kernel dropping its locks. While ENTERING it probes each stage directory
(FS-LOCK:TRY) and removes one whose lock it obtained, and probes each tree
but its own and removes a dead one: no stage directory in it held, and its
`engine` record missing or naming no hb file of the tree's stamp. It then
settles: makes its tree if absent, makes and locks its stage directory,
writes the record through it if missing, and closes obj. An IN process stages siblings in
its stage directory and publishes them into its tree. Each probe, each
removal, each piece a tree removal takes (its record, a stage directory in
it, objects) and each settle step is a step of its own, so an end cuts any of
them short and leaves a half-removed tree; an hb file is deleted or replaced
at any step (a stamp coming back, by a modification time set back, is left
out). Trees earlier runs left start with or without a record and with their
hb file present or gone. It proves that a
stage directory is removed only once its process has ended
(NoLiveStageRemoved); that an IN process has its tree and its HELD stage
directory (InHasHome); that, from locking its stage directory until it closes
obj, no other process's stage directory remains that was not found held at
its probe, and no tree but its own remains that was not found live at its
probe, each still holding a stage directory or a record (AfterEnter): what
made a tree live may lapse after its probe, as its holder ends or its hb file
goes, and the next entering removes it; and that an entering or IN process
always has a step of its own, so only Enter waits (OneWait). No liveness
property is checked: with one wait, on a lock the kernel drops at any end,
there is no deadlock to look for. The record's bytes are left out: a write
is staged and renamed, so one cut short leaves the record missing. What a stage directory
holds and the objects in a tree are left out. The bounds are three
processes, two engines; the space is finite with no constraint, 120246
distinct states.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/OutRoot.cfg spec/OutRoot.tla
```

A pass ends "Model checking completed. No error has been found."

Two mutants, each a copy of `OutRoot.tla` with one change, must fail: Enter
without its line `/\ obj = None`, reclaim without the obj lock, violates
AfterEnter, two processes entering at once and each locking its stage
directory beside the other's, which its scan never probed; ProbeStage with
`IF stage[q] = "held"` made `IF FALSE`, a stage directory removed without the
probe, violates NoLiveStageRemoved, an IN process's HELD stage directory
removed.

## Staged

`Staged.tla` models the stage-directory lock machine
(`src/lib/fs-mutate.f` STAGED-REPLACE and FS:RECLAIM-STAGED): writers that
replace one target file through a stage directory beside it, reclaimers that
remove the stages of dead writers, and a kill at any step.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Staged.cfg spec/Staged.tla
```

A pass ends "Model checking completed. No error has been found."

Three mutants, each a cfg with one constant made FALSE, must fail:
`Staged-wcheck.cfg` (WriterCheck), a writer that skips its check, violates
Live, a writer filling a directory a reclaimer removed between the writer's
open and its lock; `Staged-lockfail.cfg` (LockFailSkips), a reclaimer whose
lock fails going on to remove, violates Holder, removing a live writer's
directory; `Staged-rcheck.cfg` (ReclaimCheck), a reclaimer that skips its
check, violates Holder, its name rebound between its open and its lock and
the new directory, which another holds, removed:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Staged-wcheck.cfg spec/Staged.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Staged-lockfail.cfg spec/Staged.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Staged-rcheck.cfg spec/Staged.tla
```

## Capture

`Capture.tla` models one capture (`src/lib/process.f`) of a child's output
pipe, with one process the child started that holds the pipe's write end or
not: in the child's tree, which a tree kill reaches, or outside it. The child
writes and exits; the holder writes at any time, for ever if it likes, and may
end on its own; the deadline may pass at any time. RUNNING reads, closes the
pipe at end of file and goes DRAINING on the exit watch; DRAINING polls for a
hang-up, takes the pipe's queued count, kills the tree when the pipe was not
hung up, reads exactly the counted bytes, closes every descriptor and reaps
the child. Fail, a throw in either phase (a stop or cancellation heard, a read,
poll or count that fails, a byte past a span), kills the tree, closes every
descriptor and reaps the child, and AnswerWhole leaves out a capture it ended.
It proves that what the child wrote is in the answer of a capture
the deadline did not end (AnswerWhole), that a counted read finds its bytes in
the pipe (CountedThere), that the child is reaped at most once (ReapedOnce),
that each descriptor is closed at most once (ClosedOnce), that nothing is open
and the child is reaped once the capture ends (NoneOpen), and that the capture
ends once the child exits, a holder outside the tree writing for ever included
(EndsOnExit). Each of the capture's steps but Fail is weakly fair. The bounds
are two bytes written into a pipe of two.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Capture.cfg spec/Capture.tla
```

A pass ends "Model checking completed. No error has been found."

Two mutants, each a copy of `Capture.tla` with one change, must fail: a
DRAINING that reads to end of file instead of the count violates EndsOnExit,
a holder outside the tree writing for ever; a Finish enabled before the
counted reads violates AnswerWhole.

## ProcTree

`ProcTree.tla` models the walk by which KILL-TREE (`src/lib/process-tree.f`)
freezes a tree on Linux before it kills it: SETTLE's phases, with the
processes of the tree. A process spawns, sleeps in a spawn, or sleeps in a
call that makes no process, until its stop reaches it; a stop sent during a call waits for the
call's end, and a spawn in progress still makes its child. A stranger may
resume any process. A check reads one member at a time and a listing one
process at a time, in any order, so a process born during a listing may be
missed. A thread asleep in a call the walk may not read is held, as one asleep
in a spawn is. Each check, listing and wait on a held member spends a step of
the walk's budget, a check that finds threads stopping spends none, and a walk
that has spent it is cut off before its next step, as SETTLE is. A running
spawn ends, but a call asleep need never end. It proves that a walk that ends `frozen`, with no process resumed since its last
check began, holds every process of the tree, and that none of them can spawn
(Whole); and that every walk ends (Ends). Left out are the groups a member
leads, a member's death, and macOS, where a check is also a listing. The
bounds are four processes, two resumes and a budget of three steps.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ProcTree.cfg spec/ProcTree.tla
```

A pass ends "Model checking completed. No error has been found."

Four mutants, each a copy of `ProcTree.tla` with one change, must fail. Three
fail Whole: a listing that goes to `confirming` when it added a member; a
sweeping that goes to `confirming` in place of `holding`, the held member's
child born after it; and a `Reads` of a `"spawning"` process with its stop
pending that answers `"settled"`. One fails Ends: a hold in `holding` that
goes on to `holding` without the budget test (`Go(next)` in place of
`Go(After(next, s))`), a process asleep for ever.

## Reaper

`Reaper.tla` models a reaper's lifeline (`src/lib/process-reaper.f`): one
parent that started a reaper
(`PROCESS:REAPER-START src/lib/process-reaper.f:126-134`) and holds the write
end of its pipe, one child it spawns `REAPED src/lib/process-reaper.f:138-143`
and one grandchild the child forks into the reaper's group. The reaper, this
program started as habu-reaper
(`REAPER-ENTRY src/lib/process-reaper.f:118-122`, called first by
`ROUTED src/habu/main.f:486-487`), reads the pipe until end of file
(`DRAIN src/lib/process-reaper.f:55-56`), then kills every process in its
group, each with its tree
(`PROC-TREE:KILL-PEERS src/lib/process-tree.f:1532`, a peer walk
`WALK-PEERS src/lib/process-tree.f:1035`), and exits. End of file comes once no
process holds the write end: the parent gives its end up by
`REAPER-STOP src/lib/process-reaper.f:147-150` or by dying, SIGKILL included.
On Linux the spawn is clone(CLONE_VM | CLONE_VFORK | SIGCHLD) with no
CLONE_FILES (`LINUX-CLONE-VFORK src/habu/habu1.f:585`, the clone's
`LINUX-CLONE-VFORK src/habu/habu1.f:636`), so the child holds a copy of the
write end, close-on-exec since `FD:PIPE src/lib/fd.f:398`
(`HOLD-ENDS src/lib/fd.f:302-306`), from its clone until just before its
exec: it calls setpgid into the reaper's group
(`NR-SETPGID src/habu/habu1.f:702`), closes every descriptor it does not
place, the write end among them (`NR-CLOSE-RANGE src/habu/habu1.f:732`), and
execs, or fails and exits. On macOS posix_spawn with POSIX_SPAWN_SETPGROUP and
POSIX_SPAWN_CLOEXEC_DEFAULT
(`POSIX-SPAWN-SETPGROUP src/habu/habu1.f:1401`) makes the child exec'd in the
group with no copy, one step (`Fused`). The child forks, may call setsid and
leave the group, and ends; the grandchild may call setsid and leave the
group, and ends. The parent reaps an exited child while it lives, may stop
the reaper at any step, as the gate pool does after its end pipe closes or a
step throws while the child may run (`ended test/gate-pool.f:539`,
`GT-POOL-REAPER-END test/gate-pool.f:600-618`), and may die at any step;
init, or the subreaper the child is handed to, reaps an exited child of a
dead parent.
The walk kills the child when it is in the group, and the grandchild when it
is in the group or left it while the child is still a member, reached through
the child's tree. It proves that the reaper walks only once the parent is
dead or stopped (Early); that it never walks while the child may still join
its group (NoLateJoin); that once it is done the child is not in or on its way
into the group and the grandchild has ended, been killed, or left with its
parent outside the tree, ended or gone from the group (Reach); and that a dead
or stopped parent leads to the reaper done, so REAPER-STOP's wait ends (Ends).
The child's exec or failure and the reaper's steps are weakly fair: the reaper
blocks SIGHUP (`BLOCK-HUP src/lib/process-reaper.f:82`) and the stop signals
(`BLOCK-STOPS src/lib/process-reaper.f:87`). An exec, or a member asleep
uninterruptibly (`asleep src/lib/process-tree.f:926`), that never returns
holds the reaper. Left out are the walk itself, which `ProcTree.tla` models,
and a walk cut off under Yama ptrace_scope 1; the reaper's own start; the reaper
killed or stopped, as by a signal a member sends its own group, or exiting
non-zero; a child the parent forks without exec (PROC-FORK), which holds a
copy of the write end until it exits or execs; the parent's other spawns,
each holding one from its clone to its exec; and Windows, where the reaper is
a kill-on-close job. There are no bounds but the one child and one
grandchild.

The expected counts, from the reachable states taken by the parent's four
phases (live, stopped, dead, dead after a stop), are 205 distinct states for
`Reaper.cfg` and 197 for `Reaper-macos.cfg`. The writers follow from the
other variables. Live: the reaper waits, with 22 child and grandchild states
(none, cloned, joined, running with the grandchild none, in the group, left or
ended, and left the group, exited or reaped each with five grandchild states).
Stopped, dead and dead after a stop: 22 waiting, 20 walking (never cloned or
joined), 19 done (none, killed with three grandchild states, and left, exited
or reaped with five), 61 each. On macOS the cloned and joined states go: 20
waiting in each phase.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -lncheck final -config spec/Reaper.cfg spec/Reaper.tla
tlc -workers auto -metadir /tmp/habu-tlc -lncheck final -config spec/Reaper-macos.cfg spec/Reaper.tla
```

A pass ends "Model checking completed. No error has been found."

Five mutants, each a cfg that sets `Mutant` and checks only the property it
must violate: `nocopy`, a clone that leaves the child no copy of the write
end, lets the parent die before the child's setpgid and the reaper walk
without it, and violates NoLateJoin (`Reaper-nocopy.cfg`) and Reach
(`Reaper-nocopy-reach.cfg`); `readfail`, a DRAIN that takes a failed read for
end of file, violates Early (`Reaper-readfail.cfg`); `notree`, a walk that
does not follow the child's tree, violates Reach (`Reaper-notree.cfg`);
`leak`, an exec that keeps the child's copy of the write end, violates Ends
(`Reaper-leak.cfg`, with `-lncheck final`):

```sh
for m in nocopy nocopy-reach readfail notree; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/Reaper-$m.cfg spec/Reaper.tla
done
tlc -workers auto -metadir /tmp/habu-tlc -lncheck final -config spec/Reaper-leak.cfg spec/Reaper.tla
```

## DoesFrame

`DoesFrame.tla` models the checker frame of one `create … does>` definer as
the native compiler drives its DOES-FRAME table
(`src/compiler/native/does-frame.f`). It proves that no step meets a
pair outside the table, that the definer's frame is on the stack exactly while
the machine is not idle and is closed once per push, that every exit returns to
idle with no frame and no effect, and that the definer's record is published,
kept or rolled back once. The bound is two compile units, each a colon word, a
checked definer or a TRUSTED: definer, its unit giving the definer a record
or not, with one inner scope per scan: 784 distinct states.
`DoesFrameFollows.tla` ties it to the code: every step that moves the frame is
one line of `DoesFrameTable.tla`, and every line's step moves as it says;
`test/certify-does-definer.f` keeps that file equal to the table.
`DoesFrameFollows.cfg` checks DoesFrame's properties and Follows:

```sh
tlc -workers 4 -metadir /tmp/habu-tlc -config spec/DoesFrameFollows.cfg spec/DoesFrameFollows.tla
```

Two mutants must fail: a SettleFail that skips Close violates OneFrame; a line
of `DoesFrameTable.tla` moved to another state violates Follows.

## ScrapeHalt

`ScrapeHalt.tla` models SCRAPE-RUN's HALT across the open runs
(`src/lib/scrape/run.f`): a task that opens a run, makes one request in it and
closes it, and one HALT and one RESUME asked from outside it. The request's
moves are its REQUEST table's lines, read from `ScrapeHaltTable.tla`, which
`src/lib/scrape/run-test.f` keeps equal to the table as TEST-FSM:TABLE-IS-MODEL
renders it; the model writes the senses (PACED, ONWARD, ATTEMPTED), SPEND-TRY,
which the rendered table does not carry, and NEXT-TRY's pick. Its ASSUMEs fail
when the table's states change, when a sense's answer has no line or a line's
input is neither a sense's answer nor late, when a line ends in a word other
than a state, NEXT-TRY or a FINAL state, and when a stop line does not end the
request stopped. A request
publishes its asker, waits out its pace or pause (HALTED-BEFORE?), stores a
handle without the lock and starts a transfer, reads the latch after the start
(HELD-BODY, STREAMED) and once more when the site did not answer (ATTEMPTED);
CLOSE-HANDLE clears a run's handle under HANDLE-LOCK, and RUN-CLOSE frees a run
only once UNLINKED took it off the list. HALT sets the latch, then takes the
lock and, while the latch is still set, walks the open runs, waking each asker
and cancelling each handle; RESUME clears the latch under the lock. A pace's
end and a transfer's own end are not fair: a silent site holds a transfer past
any bound. It proves that HALT reads only linked runs and cancels only live
handles (ReadsLive); that a request under way at HALT, or begun after, with no
RESUME after, ends (Stops), stopped unless its transfer ended with an answer
before its cancel took (StopsRight); and that HALT cancels no transfer of a
request asked after RESUME (ResumeSpares). A request past its pace when HALT
sets the latch still starts its transfer, which HELD-BODY or STREAMED cancels
unless it has ended. Left out are the deadline, read only after the latch, so
no line on late is stepped; the escaper's refusal, made before the asker is
published; a transfer's own start fault or truncated answer, which end a
request whatever the latch; and a run's session, whose handle CLOSE-HANDLE
closes as it closes an attempt's. The bounds are one task with one run and two
tries: a task's run, handles, asker and hint are its own, and tasks meet only
at the lock and the list.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ScrapeHalt.cfg spec/ScrapeHalt.tla
```

A pass ends "Model checking completed. No error has been found."
`ScrapeHalt.cfg` finds 1,093 distinct states, depth 32, in about a second with
twelve workers and `-lncheck final`.

Eight mutants, each a cfg with one constant made FALSE, must fail:
`ScrapeHalt-free.cfg` (UnlinkFirst), a run freed before it is unlinked,
violates ReadsLive; `ScrapeHalt-clear.cfg` (ClearLocked), a handle cleared
without the lock and cleaned up while HALT holds it, violates ReadsLive;
`ScrapeHalt-start.cfg` (StartCheck), no latch read after the start, violates
Stops; `ScrapeHalt-tried.cfg` (TriedCheck), a cancelled transfer counted as
this side's failure, violates StopsRight; `ScrapeHalt-wake.cfg` (Wake), no
wake, violates Stops; `ScrapeHalt-pace.cfg` (PaceCheck), a wait that never
reads the latch, violates Stops; `ScrapeHalt-resume.cfg` (ResumeLocked),
a latch cleared without the lock while HALT walks, violates ResumeSpares;
`ScrapeHalt-stays.cfg` (StopMoves), REQUEST's pacing stop line keeping its
state, violates Stops:

```sh
for m in free clear start tried wake pace resume stays; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/ScrapeHalt-$m.cfg spec/ScrapeHalt.tla
done
```

The start, wake, pace and stays mutants fail Stops with TLC's exit 13 after the
whole search, at 1,043, 911, 1,190 and 1,053 distinct states; free and clear
fail ReadsLive with exit 12, and tried and resume fail StopsRight and
ResumeSpares with exit 13, each at its first violation; each takes about a
second.

## Agent

`Agent.tla` models AGENT's run (`src/lib/net/agent.f`): a lead's turns as its
TURNING table runs them, the workers it calls one at a time, and the settling
of each agent's MODEL call by its SETTLING table, which FREED runs on every
exit, under one halt of the run's task wherever the run waits. Spend is in
units and a reply costs from nothing up to a bound: a live whole reply costs at
least one unit, as MODEL refuses one whose usage counts no input token
(USAGE-CHECK after ACCEPT-USAGE), and a journal's replay of one costs nothing,
a bounded number of times; a cut that costs nothing is the failed line. A halt unwinds the
worker first, then the lead, and leaves a call MODEL:CHAT waits on started or
landed. It proves that every agent opened is freed and, unhalted, the lead's
turns reach a FINAL row (Ends); that an agent asks only below the limit, a
worker against its lead's (NoRequestAtLimit); that each reply's cost is
charged once to its agent and a worker's once to its lead's workers
(ChargedOnce); that a live worker runs inside its lead's working turn
(WorkerInside); and that MODEL:CLOSE never meets a started call (CloseIdle).
The facts it rests on are in its header, with the code they read: START clears
a call's counts before it can throw, and the report and transcript words a
line's action calls return. In an opted-in quota wait, an unbilled refusal
projects to the idle state before Send, a billed refusal below the limit
charges once without a TURNING line, and one at the limit fails. Ends assumes
that each series of unbilled refusals ends; it does not bound a provider outage.
The bounds are a limit of two units, replies of up to two units and one free
replay.

`AgentFollows.tla` ties the model to the code: every step that runs a TURNING
line is one line of `AgentTable.tla`, every step that runs a SETTLING line one
line of `AgentCloseTable.tla`, and every line's step moves as the line says; a
TURNING line's step is the one that sensed the line's input and a SETTLING
line's the one between its two states, so no two lines tie to one step; every
line of either file is one the model steps; and no other step moves an agent's
stage or settle state but one that makes, ends or frees it.
`src/lib/net/agent-test.f` keeps both files equal to the tables as
TEST-FSM:TABLE-IS-MODEL renders them. `AgentFollows.cfg` checks Agent's
properties, Follows and CloseFollows in one run:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/AgentFollows.cfg spec/AgentFollows.tla
```

A pass ends "Model checking completed. No error has been found.", with
3,522 distinct states, depth 19, in about a second.

One mutant must fail: `Agent-free.cfg` (FreeFails), a free cut asked again
instead of failed, violates Ends, as cuts that cost nothing never move the
spend toward the limit, at 3,630 distinct states, depth 20:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Agent-free.cfg spec/Agent.tla
```

## Clearance

`Clearance.tla` models one CLEAR (`src/lib/browser/clearance.f`) with the
Chrome it drives over CHROME's pipe: its STAGES table as MOVE steps it on each
cue, the request records WILL, SENT and ANSWER keep, DECIDE and SETTLED, the
deadline set just before Page.navigate that the loop reads after each STEP
that waited on EVENT, and so before the next EVENT, and the look:
before the deadline, in any stage, STEP may look for a checkbox in the page's
frames, and a box it finds is the cue box, which in challenged ticks it with
the mouse and moves to ticked, where a plain answer decides cleared and the
deadline answers held. Chrome is free: Page.navigate's reply ok, refused
(errorText) or an error; main-frame navigations whose hops' requestWillBeSent,
requestWillBeSentExtraInfo and responseReceived come in any order CDP allows,
each stating whether the hop's sent headers come (redirectHasExtraInfo,
hasExtraInfo); the page's crash or detach; events CLEAR ignores; a frame
showing the checkbox once a navigation was answered with a challenge; and time
reaching the deadline. Chrome writes events only in the loop: those a SEND
reads before its reply are queued and EVENT takes them first, in the order
read, which `src/lib/browser/chrome-test.f` (ORDERED) tests. Chrome's steps
are not fair; CLEAR's, EVENT's on its own (STEP waits on EVENT between any two
looks), and time's are. The module's header says what is left out and why:
another frame's or a subresource's request, the commands written unawaited and
their replies, a throw before navigation, pipe faults, and CLOSE. It proves
that every run ends, returned or thrown, once time reaches the deadline and
each command's wait its limit (Ends); that held comes only from challenged or
ticked at the deadline (HeldLate); that the page's crash or detach, read by
ON-EVENT, ends the run thrown in the step that read it (GoneEnds); and that a
run returning cleared or open hands over the deciding main-frame Document
request's lines from its last hop's ExtraInfo, and held none (LinesRight). The
bounds, and why each is the fewest that shows its property, are in the
module's header: two navigations, one redirect, one crash or detach, and one
box shown.

`ClearanceFollows.tla` ties the model to the code's table: every step that
moves the machine, a MOVE or a step that changes the stage, is one line of
`ClearanceTable.tla`, and every line's step moves as the line says, a line to
SETTLED to done once the deciding request's last hop's lines are held, else to
decided; only TICK's line, the box line that moves, may instead throw and keep
its state.
`src/lib/browser/clearance-test.f` keeps `ClearanceTable.tla` equal to STAGES
as TEST-FSM:TABLE-IS-MODEL renders it. `ClearanceFollows.cfg` checks the code's
properties and Follows in one run:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ClearanceFollows.cfg spec/ClearanceFollows.tla
```

Before CLEAR sent the page there again after an answer whose headers Chrome left
unstated (REVISIT), it found 35,554 distinct states, depth 25, in seconds. A pass
ends "Model checking completed. No error has been found."

Six mutants, each a cfg with one constant made FALSE, must fail:
`Clearance-deadline.cfg` (DeadlineFirst), a loop that waits on EVENT without
reading the deadline before it, so events that keep coming keep the run going,
violates Ends, on a cycle in which Chrome writes noise and EVENT reads it;
`Clearance-stays.cfg` (ExpiredThrows), the expired cue in waiting, refused or
decided staying instead of throwing, violates Ends, on a run that only
stutters past the deadline, which no fairness forces on;
`Clearance-wait.cfg` (ClearWait), EVENT's false before the deadline, at a
look's time, moving expired as at the deadline, violates HeldLate;
`Clearance-crash.cfg` (CrashCue), no Inspector.targetCrashed input, violates
GoneEnds; `Clearance-lasthop.cfg` (LastHopCheck), done on any hop's lines,
violates LinesRight:

```sh
for m in deadline stays wait crash lasthop; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/Clearance-$m.cfg spec/Clearance.tla
done
```

and `ClearanceFollows-stands.cfg` (StandsReturns), STANDS throwing and keeping
challenged or ticked on a line that moves to done, violates Follows, which lets
only TICK's line throw:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ClearanceFollows-stands.cfg spec/ClearanceFollows.tla
```

The deadline mutant fails Ends after its whole search, 45,324 distinct states,
and the stays mutant after its whole search, 35,554 distinct states; each
other mutant fails within seconds.

## Chrome

`Chrome.tla` models one SEND's or EVENT's wait for Chrome's next whole message
(`src/lib/browser/chrome.f`): its WAITS table as NEXT steps it, with the
Chrome that writes onto the pipe and the time that passes meanwhile. SEND and
EVENT set the call's deadline and the state first; NEXT answers a whole
message at once, else runs one WAITS-STEP: in first GLANCE polls even at a
passed deadline, in polled LOOK answers late once it passed, before polling; a
ready line reads once (FILL), a quiet or late line moves to out, where the
call answers no message. A call starts with whatever an earlier one left:
whole messages, unread bytes, a deadline already passed. RECEIVE may take a
message the call goes on past. A poll answers quiet only once the deadline
passed. Chrome's writes are unbounded and not fair, and a read may leave bytes
for ever; NEXT's steps and time's are fair. The module's header says what is
left out and why: a throw, which only ends a call sooner, and TIME:FOREVER,
which sets no deadline. It proves that every wait ends once time passes,
whatever Chrome writes (Ends).

`ChromeFollows.tla` ties the model to the code's table: every step that senses
an input is one line of `ChromeTable.tla` and moves as the line says, and
every line of the file is one the model steps, so a line WAITS gains or
changes fails the module's ASSUME and one it loses fails Follows.
`src/lib/browser/chrome-test.f` keeps `ChromeTable.tla` equal to WAITS as
TEST-FSM:TABLE-IS-MODEL renders it. `ChromeFollows.cfg` checks Ends and
Follows in one run:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ChromeFollows.cfg spec/ChromeFollows.tla
```

It finds 26 distinct states, depth 3, in seconds. A pass ends "Model checking
completed. No error has been found."

Two mutants, each a cfg with one constant made FALSE, must fail Ends:
`Chrome-late.cfg` (LateStops), LOOK never answering late, so polled past the
deadline reads on while Chrome keeps writing; `Chrome-stays.cfg` (LateEnds),
the late line keeping polled, a stutter:

```sh
for m in late stays; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/Chrome-$m.cfg spec/Chrome.tla
done
```

and `ChromeFollows-stays.cfg` (LateEnds), the same late line, violates Follows,
as the table's line moves to out:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/ChromeFollows-stays.cfg spec/ChromeFollows.tla
```

The late mutant fails Ends after its whole search, 24 distinct states, on a
cycle in which Chrome keeps writing and NEXT reads on past the deadline; the
stays mutant after its whole search, 26 distinct states, stuttering on the
late line; the Follows mutant at the late line's step, within seconds.

## CurlStop

`CurlStop.tla` models a stop heard while the main thread waits behind CURL's
loop (`src/lib/net/curl.f`, `src/lib/net/model.f`), for a program that set
PROCESS:STOP-FD and PROCESS:STOP (`src/lib/process.f`) before it started the
loop: the loop task and the main thread, which share CURL's private stop
latch. While the latch is clear the loop's poll (POLL-ALONE, POLL-JOINED)
carries STOP-FD as one more extra descriptor; a poll that comes back with it
readable sets the latch, then wakes the main thread (TASK:WAKE of the null
TCB); while the latch is set the poll leaves STOP-FD out. A poll also ends on
a pending wake, a wake with no poll running ending the next one at once, or
when a transfer moves or its wait runs out (TRANSFER-POLL-MS while a transfer
is in flight), which nothing makes happen. The main thread's asking waits are
CURL:NEXT-TAKE, CURL:AWAIT and MODEL's REST-PARK: each turn asks
(CURL:STOP-ASK) and takes the answered request and leaves, else parks
(TASK:WAIT). NEXT-TAKE and AWAIT ask before they look at the request, so a
turn that finds the latch set and the request answered may do either, and a
stop can throw the hook's code with the request already answered, which
ModelCall's TakeFault covers. An ask that finds the latch set runs
PROCESS:STOP, which may park and take the hint pending, then takes the
signal and returns, ends the process, throws, taking the signal or not, into
an unwind that may wait again, never with a code a caller retries
(PROCESS:STOP's doc), or returns without taking it; its finally clears the
latch, then wakes the loop. After a hook that returns, which may have parked
and taken a hint the wait was owed, STOP-ASK posts the main thread's park; a
hook that throws posts nothing. The wait goes on: NEXT-TAKE and AWAIT look at
the request after their ask, before they park, and REST-PARK parks after its
ask, a park the post ends at once. Another taker, a capture's poll or
SIGNAL:TAKE, may take the signal. The main thread's park holds at most one
hint however many posts arrive (TaskPark), and any park on the main thread
takes it, a park outside the waits included. It
proves that the loop never polls STOP-FD while the latch is set
(NoPollWhileSet), that a stop pending while the main thread is in an asking
wait runs the hook unless the wait ends first or another taker takes it
(Heard), that a stop pending with the latch clear is heard or taken unless the
process ends, so re-arming is not lost (Rearmed), and that an answered wait
ends, its answer taken, its hook's throw unwinding or the process ended
(AnswerEnds). The loop's steps and the main thread's steps in and after a
wait are weakly fair; a stop's arrival, another taker's take, an answer, a
transfer's move, the start of a wait and a park outside the waits are not.
Left out: a rest's park timing out, which comes back to the ask as a park that
took a hint does, and a worker task's wait, which only a halt ends. The bounds
are two stops, two waits and one hook run that leaves the signal.

Check it from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/CurlStop.cfg spec/CurlStop.tla
```

A pass ends "Model checking completed. No error has been found."
`CurlStop.cfg` finds 7,737 distinct states of 28,419 generated, depth 28, in
under a second with twelve workers and `-lncheck final`.

Five mutants, each a cfg with one constant made FALSE, must fail, each in
about two seconds with TLC's exit 13 on the one property its cfg lists:
`CurlStop-after.cfg` (AskFirst), a wait that asks only after its park, parks
with the latch set once a park between waits took the loop's hint, and
violates Heard; `CurlStop-wake.cfg` (ClearFirst), a finally that wakes the
loop before it clears the latch, lets the loop rebuild its poll without
STOP-FD, and violates Rearmed; `CurlStop-rearm.cfg` (Rewake), a finally that
wakes nobody, leaves the loop in a poll without STOP-FD, and violates
Rearmed; `CurlStop-post.cfg` (Post), a STOP-ASK that does not post the main
thread's park after a hook that returns, leaves REST-PARK asleep with its
request answered once the hook's park took the answer's hint, and violates
AnswerEnds; `CurlStop-set.cfg` (SetFirst), a loop that wakes the main thread
before it sets the latch, lets the wait's ask find the latch clear and park
with nobody to wake it, and violates Heard. The wake and rearm mutants
violate Heard as well, since a loop left in a poll without STOP-FD hears no
stop; their cfgs list Rearmed alone:

```sh
for m in after wake rearm post set; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/CurlStop-$m.cfg spec/CurlStop.tla
done
```

## Db

`Db.tla` models the protocol in `src/lib/db.f`, not the
B-tree implementation. A version stands for the entire immutable committed
map at a root. The safety configuration checks two writes, one reader and
the writer's handle, and three compactions, enough to reuse a physical
shadow slot. The second configuration checks progress with no crashes,
caller aborts or discarded copies, weak fairness of enabled writer, maintenance and completion
steps, strong fairness of the collector's start, which waits for the
writer's handle, and that a map of a retired file is freed, or kept by the
database, once every handle on it closes. This does not promise a latency,
or progress under continuous faults or contention.

The process keeps one read-only map per pages file, found by the file's
identity: a pages file is an inode, and the OS reuses one only when no
path, descriptor or map holds it. Every open attaches its handle in
ADMIT-ROOT; the model attaches DB:WRITE's at its PIN (WPin) and
RECLAIM-CURRENT's plain OPEN at the collector's first page check (WCheck).
ADMIT-ROOT sets COMMITTED-END to the record's root
before it reads the root page, so the handle attaches, grown to that end,
and marks the page before the confirm, possibly in a file at the token's
slot path that is no longer that token's pair; a failed read keeps that
COMMITTED-END and marks nothing. An open opens the slot's pages file before
it reads the root record, and a read past a file's size fails, so the page
marked is a committed page of that file or a page of a retired one, which
no writer touches again; `Db-rootfirst.cfg` reads the record first, and
a handle marks a page of a new shadow file no root names yet. The attach
makes the map if the process has none and otherwise grows it in place
to cover the handle's end, so no growth or cutover drops a mark, and a
writer's checks after its own commits REACH the pages they added. PIN gives
the map the handle's token, and the database keeps the map of the newest
token it has seen, moving its keep only to a newer one, or keeping the
first map pinned when it keeps none. CHECK-SHADOW's KEEP-SHADOW pins the
map it verified as the database's shadow keep, so its marks outlive the
verify handle; as GC-ON's pass ends, SETTLE-SHADOW keeps that map as PIN
does, with the selected token, when the selected pair's pages file is the
copy's, and drops the shadow's pin, so a copy RECLAIM discarded leaves no
map. The next pass starts only after the settle. The safety
configuration checks that neither a handle's map nor the database's
keep is freed, that a map nothing keeps or pins is freed, that a handle's
map is of its file and covers its end, that no map has a newer token than
the database's, that every marked page of a map is a committed page of its
file or a page of a file no path names, that a map that stays live
keeps every mark, and that no map of an unpublished copy is kept after its
settle. The model has one store, so a map's tree is always the
handle's. It has POSIX growth: on Windows an extent maps only the committed
pages the file holds and a map grows only once they reach twice its newest
extent, so a handle's map may not cover its end there and never covers a
transaction's own pages; KIND-AT answers no kind and OWN? false past the
extent, so such a page is read and checked unmapped. A transaction's read of a body it wrote past
COMMITTED-END (OWN?, in SURE) REACHes the page in the writer's map
when it lies past the map's cap, then reads it unchecked and unmarked
(WOwn), so the growth for the transaction's own pages keeps every mark
and marks no page that no root names. A piece of a body, up to 4,096 bytes at
any 8-byte place, is one page of the model, at the last slot a piece that
starts in its first slot can touch: KIND-AT REACHes that slot, no further than
COMMITTED-END, and OWN? the piece's last, before they answer for it. Its mark
is its first slot's byte, which says at which place of the slot the piece
starts and whether it is its body's first: a piece checked later in the same
slot takes the byte, and the one before it is checked again when it is asked
for. So a slot once marked stays
marked, as the model has it with one page a slot, and what each byte ever said
holds, as no committed slot changes. CONFIGURE, which drops the
database's pin on its map before any session opens, is not modelled. Each
`Db-<mutant>.cfg` sets `Mutant` to break one property, one of these or
`MapFreed`, `ShadowSettled`, `Safe`, `NoEarlyRetire`, `PinStability` or `Progress`, and
fails; its first line names the fault.

| Model transition | Native transition |
| --- | --- |
| Begin, Stage, Abort | TX-BEGIN, PUT/PUT-BODY/PUT-STREAM/DELETE/BULK-BUILD, TX-ABORT |
| DataSync | SYNC-APPEND finishes the copy-on-write append and syncs pages |
| RootRename, RootSync, Ack | INSTALL-ROOT calls PUBLISH-ROOT, whose local body calls FS:ATOMIC-WRITE-PRIVATE-SYNCED, then advances the committed handle; COMMIT drops the publication fence |
| Select, Open, Admit, Confirm, Unpin | OPEN-SELECTED-MODE: SELECTED, the slot's pages file opened, then its root file read and admitted (ADMIT-ROOT sets COMMITTED-END to the record's root, then reads the root page from the pages file, attaching the handle to its file's map grown to that end, failing past the file's size and keeping that COMMITTED-END), SELECTED again; a failed confirm or CLOSE calls UNPIN through DROP-DATA, and the retry reopens the same handle; pinned descriptors outlive unlink |
| Map | PIN under MAP-GATE, after OPEN-SELECTED-MODE's confirm: the map ADMIT-ROOT attached the handle to, found by (dev, ino, tree) in MAPS or made, takes the handle's token, and the database keeps it in place of its map, dropping that pin, when it keeps none or one of an older token |
| WOwn | OWN?, in SURE, for a page past COMMITTED-END that the transaction wrote: past EXTENT's cap it REACHes the page under MAP-GATE, then answers whether the cap covers it; the page is read unchecked and marks nothing |
| WPin, WCheck, WClose | OPEN-WRITE: OPEN, whose ADMIT-ROOT attaches the handle, then PIN with the selected token; KIND-AT, bounded by COMMITTED-END, REACHes the handle's end and marks the page a transaction's read or the collector's VERIFY-NODE and COPY-TREE checked on RECLAIM-CURRENT's plain OPEN, whose ADMIT-ROOT attach the model makes at its first check; DB:WRITE closes its handle between transactions |
| ShadowStart, ShadowDataSync, ShadowRootSync, Verify | RECLAIM's PICK-SHADOW removes the slot's root, then its pages (in the model Retire has removed both); PREPARE-SHADOW's COMPACT-TO runs VERIFY-NODE, then CREATE-DATA makes a new pages file, then COPY-TREE, data sync, atomic shadow root creation, then CHECK-SHADOW, whose WITH-READ attaches to the shadow file's map, VERIFY marks it and KEEP-SHADOW keeps it as the database's shadow |
| SelectRename, SelectSync, Retire | RECLAIM atomically replaces the selector and syncs its directory, then retires old names and closes RECLAIM-CURRENT's handle |
| Discard | RECLAIM ends with the copy unpublished: a copy that ends before KEEP-SHADOW, in a throw (SHADOW-FAILED) in the copy, the root's create or CHECK-SHADOW, whose close gives back the map it attached, or in a STOP-GC halt served at the pass's next page (VERIFY-NODE's or COPY-PAGE's) or COPY-TREE's next step, leaves PREPARE-SHADOW with its pages and root removed and no shadow kept; op 4 retires a verified copy's names; names a failed removal or a selector write that throws before it writes leaves are the next pass's RETIRE-INACTIVE's, which the model folds into this step; RECLAIM-CURRENT's handle closes |
| Settle | SETTLE-SHADOW in GC-ON's finally: when the selected pair's pages file is the shadow's (dev, ino), KEEP keeps it with the selected token; then the shadow's pin is dropped |
| Kill / PowerLoss, Reopen, RecoverSelect | Process kill, including `FAULT`'s exit on a failed sync, keeps currently visible names; power loss may choose old/whole-new before directory sync and closes every pin. OPEN-WRITER trims trailing pages. RETIRE-INACTIVE makes the selected shadow durable before removing old names |

Assumptions: one stable writer lease; same-filesystem sibling rename is
atomic; successful data/file and directory fsync provide their respective
durability; data reachable from a committed root is immutable; retaining a
read FD preserves its inode after unlink. The model abstracts physical
files and root contents, checksum/corruption detection, write-back latency,
file-system failures outside those assumptions, and GC estimates (one that
commits have passed is bounded under the writer lease, in RECLAIM-CURRENT).
It does not prove B-tree key order, record decoding, fairness of lock
acquisition, or behavior under physical power loss. Process-kill tests are
not a substitute for hardware power-cut tests.

`Db.cfg` checks the safety configuration and `Db-live.cfg` the progress
one. Db.cfg's VIEW drops a freed inode's fend and fsize, which nothing
reads before ShadowStart resets them. `src/lib/db-test.f` keeps
`DbCommitTable.tla` equal to the COMMIT-PUBLICATION table as
TEST-FSM:TABLE-IS-MODEL renders it. Check them from the repository root:

```sh
bin/hb --load src/lib/db-test.f
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Db.cfg spec/Db.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Db-live.cfg spec/Db.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/Db-writes.cfg spec/Db.tla
for m in dbfree late leak liveleak anyfile nocap noreach nobound replace rootfirst earlyack unsyncedsel repin keptlock nosettle anyshadow ownmark; do  # each fails
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/Db-$m.cfg spec/Db.tla
done
```

A pass ends "Model checking completed. No error has been found."

The result column is each cfg's expected outcome.

| `.cfg` | result | distinct states | depth | time |
| --- | --- | --- | --- | --- |
| `Db.cfg` | no error, exit 0 | - | - | - |
| `Db-live.cfg` (`-lncheck final`) | no error, exit 0 | - | - | - |
| `Db-writes.cfg` | no error, exit 0 | - | - | - |
| `Db-dbfree.cfg` | `MapLive` violated, exit 12 | - | - | - |
| `Db-late.cfg` | `CurrentNewest` violated, exit 12 | - | - | - |
| `Db-leak.cfg` | `NoLeak` violated, exit 12 | - | - | - |
| `Db-anyfile.cfg` | `MapFits` violated, exit 12 | - | - | - |
| `Db-nocap.cfg` | `MapFits` violated, exit 12 | 865 | trace 16 | 0 s |
| `Db-noreach.cfg` | `MapFits` violated, exit 12 | - | - | - |
| `Db-nobound.cfg` | `MarksCommitted` violated, exit 12 | 128 | trace 6 | 0 s |
| `Db-replace.cfg` | `MarksKept` violated, exit 13 | - | - | - |
| `Db-rootfirst.cfg` | `MarksCommitted` violated, exit 12 | - | - | - |
| `Db-liveleak.cfg` (`-lncheck final`) | `MapFreed` violated, exit 13 | - | - | - |
| `Db-earlyack.cfg` | `Safe` violated, exit 12 | 111 | trace 6 | 0 s |
| `Db-unsyncedsel.cfg` | `NoEarlyRetire` violated, exit 12 | - | - | - |
| `Db-repin.cfg` | `PinStability` violated, exit 13 | - | - | - |
| `Db-keptlock.cfg` (`-lncheck final`) | `Progress` violated, exit 13 | 27 | trace 10 | 0 s |
| `Db-nosettle.cfg` | `ShadowSettled` violated, exit 12 | - | - | - |
| `Db-anyshadow.cfg` | `ShadowSettled` violated, exit 12 | - | - | - |
| `Db-ownmark.cfg` | `MarksCommitted` violated, exit 12 | - | - | - |

The crash test is Zen's, `test/store-crash.py` in Zen's checkout
(Linux, with strace and hb on PATH), and stays there. It uses a private
traced fixture and measures the actual sync
and rename order. It kills only that process at the calibrated syscall
boundary, and separately fails each sync and rename with EIO, where the
process must stop with status 74 before any later sync or rename; subsequent
readers and a writer reopen must recover the complete expected map and
manifest frontier. `src/lib/db-gc-test.f` separately tests reader
pins across automatic compaction.

The ordinary commit section, between the `LEAN GENERATED ORDINARY COMMIT`
markers in `src/lib/db.f`, is generated by lean-habu. Habu holds no check
of that extraction: lean-habu's `check-commit-extraction.sh` reads
`src/lib/db.f` in the Habu checkout `HABU_REPO` names, and
`src/lib/db-generated-commit-test.f` runs the section's commit, cancel and
no-op on a store.
The table check compares the production Habu `COMMIT-PUBLICATION` FSM to
the transition labels used by the model. It does not verify action
bodies. For the exercised transaction, the Linux trace checks that the
caller can acknowledge only after the directory fsync successfully
returns, even before the writer closes. Replacing that final fsync with
EIO yields no acknowledgement; a newly opened reader can still see the
whole new map after the earlier rename. That visibility is not a
durability promise. `Db-earlyack.cfg` acknowledges in
`"root-renamed"`, as a root written without that fsync would, and fails
`Safe`: a version is acknowledged before its root is durable.

### Generated recursive deletion

`ERASE` and `DELETE` are emitted by `lean-habu/Erase.lean`. Run
`lean-habu/test/check-erase.sh` from the companion checkout to check the
marked definitions; it reads `src/lib/db.f` in the Habu checkout
`HABU_REPO` names. The recursive schedule composes the
proved leaf cut and sibling repair with child minima, root reload, and
final staging. It changes neither file format nor the transaction boundary.
See `lean-habu/AARCH64-ERASE.md` for the proof's adapter assumptions and
the native negative that rejects an underflow mutation before committing.

### Generated range

`LEAF-OF`, `NEXT-LEAF`, `FIRST-IN`, `WALK-LEAF`, `WALK`, `WALK-KEEP`,
`SEEK` and `RANGE` come from `lean-habu/RangePath.lean`. The marked bodies
are checked by `lean-habu/test/check-range-path.sh`, which reads
`src/lib/db.f` as `check-erase.sh` does. The range is ordered and
half-open. SEEK looks at each page where it lies, as FIND does, and stops
after the first hit: where low's leaf holds nothing at or above low it
goes on from the next leaf's least key, which the branches name. RANGE
streams to its visitor and does not impose a numeric cap; its walk does
not collect rows or read a page again for cleanup.

The walker releases its active flag before returning or rethrowing the
visitor's code. Frame acquisition and callback stack/exception semantics
remain adapter obligations, not general AArch64 or runtime proofs. Zen's
`spec/range-path-fixture.py` is the compiled, multi-page test of
bounds, early stop, and recovery from a corrupt later leaf.

## DbTurn

`DbTurn.tla` models DB's in-process writer turn, one per `DB:database`
(`src/lib/db.f`), which WITH-STABLE-WRITER takes around its existing body,
so WRITE, UPDATE and both collector steps queue in the process and one task
at a time tries the cross-process flock. The database holds a gate (a
TASK:FACILITY taken only across field updates), the task holding the turn and
a FIFO of waiter records, each owned by its waiting task's WITH-TURN call;
every step under the gate is one atomic step. The turn is not reentrant:
WITH-TURN by the task that already holds it fails at once with E-BUSY and
never waits, which changes no state the model holds. On a free turn the
arriver holds it; else it links its record at the tail and loops: it calls
`0 TASK:HALT-UNWIND` before every wait, as PgPool does, then reads its record
and holds the turn once granted, else parks on TASK:WAIT and loops again. A
finally around the loop unlinks a record that was not granted or passes on a
grant that raced the halt. Give back pops the head, makes it the holder, marks
its record granted and wakes it; an empty FIFO frees the turn. A halted holder
gives back through the same finally. The park holds at most one hint, as
`TaskPark.tla` proves of TASK:WAIT and WAKE: a WAKE to a task that runs sets
the hint, which is kept until a WAIT takes it, and changes nothing when it is
set already; a WAKE to one that has ended is dropped; a stray WAKE may wake
the loop with nothing granted; a WAIT outside the loop, before arrival or in
the body, may take the hint; TASK:HALT marks the task and sets its hint. A
WAKE between a WAIT's take of the count and its clear (PARK-TAKE) sets
nothing, as one just before the WAIT would; the loop reads its state only
after the clear, so it sees that WAKE's change and the WAKE stands for one
before the WAIT: a WAIT is one step. A counted park would hold hints the
code does not: a halt and a stray to a task before it arrives leave it two.

It proves that at most one task holds the turn and it is the database's holder
(OneHolder), that a free turn has no waiter (FreeEmpty), that no waiter is
granted while one that linked before it still waits (FifoOrder), that no
waiter both left by halt and holds the turn (NoGrantedLeft), that every linked
record is a task still in its loop and not granted (NoLinkedLeft), that a
halted waiter parks only with a hint, which wakes it to serve its halt
(HaltWakes), and, under weak fairness of each task's own steps, that every
arrival that waits holds the turn or leaves by halt (Served). Arrivals, halts,
strays and waits elsewhere are not fair.

| Model action | Native code |
| --- | --- |
| Arrive | WITH-TURN (`src/lib/db.f`) calls ARRIVE under the database's gate: the turn's fields in `database`, the `waiter` record made by WAITER-NEW and linked by ENQUEUE, the gate's TASK:FACILITY-INIT in CONFIGURE |
| Woke, Check, Park | AWAIT, WITH-TURN's wait loop: `0 TASK:HALT-UNWIND` (`src/lib/task.f`) at its head, the record's state read, TASK:WAIT (TASK-STOP) and ABANDON, the finally that unlinks (UNQUEUE) or passes on |
| GiveBack | GIVE-BACK, WITH-TURN's finally (HOLD-CALL): GRANT grants the head and TASK:WAKEs it (TASK-WAKE), or frees the turn |
| Halt | TASK:HALT: marks the task, sets its hint (PARK-HINT) |
| Stray, Elsewhere | Another WAKE of the task; a WAIT outside the loop taking a hint (TASK:WAIT's doc) |

Assumptions: the gate's sections are mutually exclusive (TASK:FACILITY's
mutex); WAIT and WAKE keep the park of at most one hint, and a WAIT whose hint
is set returns, under `TaskPark.tla`'s fairness (a wait that can take a count
takes it; a waker that set the hint posts); the turn is never taken inside a
callback or DEFER-ENTER, where HALT-UNWIND would not serve a halt; a holder's
body ends or is halted. The code keeps what the model takes as given: a free
turn equals no task's identity. TASK:SELF answers null on the main thread
(TASK-SELF; TASK-WAKE's null branch), so the turn names its holder as
TASK:FACILITY names its owner (task.f's TASK-OWNER); give back reads the
head's task and wakes it before it releases the gate, and the waiter frees its
record only after it takes the gate again (ABANDON or GIVE-BACK), so the
record and the task it names are live for the wake; the loop's cleanup runs
only when the loop throws, never on the exit that holds the turn. Left out:
the group commit (followers, outcomes), which is not built; the flock,
STABLE-LOCK, AWAIT-LOCK and WAIT-LOCK, which another process holds; a second
arrival by one task, for which a stray before its arrival stands. It does not
prove a latency, fairness between processes, or anything about two `database`
records on one store, which meet only at the flock.

The bounds are three tasks that each arrive once, one halt and one stray wake:
three tasks are the fewest where two waiters queue behind a holder and a
halted head passes a raced grant on to a waiter that stays; one halt the
fewest for that race and an unlink; one stray the fewest where a waiter that
was not halted wakes with nothing granted. `DbTurn.cfg` checks the invariants,
`DbTurn-live.cfg` Served. Check them from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbTurn.cfg spec/DbTurn.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbTurn-live.cfg spec/DbTurn.tla
```

A pass ends "Model checking completed. No error has been found."
`DbTurn.cfg` and `DbTurn-live.cfg` each find 9,298 distinct states, depth 16.

Three controls, each a cfg with one constant made FALSE, must fail:
`DbTurn-nowake.cfg` (WakeHead), a give back that wakes nobody, leaves the
granted head parked with no hint, and violates Served; `DbTurn-linked.cfg`
(Unlink), a halt's finally that leaves its record linked, and violates
NoLinkedLeft; `DbTurn-order.cfg` (HeadFirst), a give back that grants the
tail, and violates FifoOrder:

```sh
for m in nowake linked order; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbTurn-$m.cfg spec/DbTurn.tla
done
```

Five more mutants, each a copy with one change, must fail: a copy whose
Arrive on a free turn leaves `turn` None, as a free turn equal to the main
thread's null TASK:SELF would, violates OneHolder; a copy whose halted,
granted waiter marks its record left and leaves `turn` on itself violates
NoGrantedLeft; a copy whose halted, granted waiter frees the turn instead of
granting the next violates FreeEmpty, which needs the third task. A copy whose
Arrive links the waiter at the check violates HaltWakes. A copy whose halted,
granted waiter leaves only while it holds a second hint, as a loop that waits
for the grant's own wake would, violates Served (`DbTurn-live.cfg`): a halt
and the grant's wake leave one hint, which the loop's wait took.

## DbCollector

`DbCollector.tla` models DB's collector task, GC-WORK (`src/lib/db.f`), which
START-GC or START-GC-WITH runs for one `DB:database`, with the writers that
signal it (GC-SIGNAL), the tasks that ask it for a collection (REQUEST-GC, which
GC-SIGNAL calls) and the task that stops it. START-GC-ON publishes the task
before it activates it, so a writer may signal before the first pass: its store lands and
its wake posts nothing to a task that does not run yet. Each pass of its loop
reads STOP-GC's
flag at its head and ends once it is set; then maintains, in scheduled mode
only, on a new UTC day or while the callback's last answer said more; then
takes the request flag with GC-DUE?, one atomic-cas from 1 to 0 on every pass,
and collects on the first pass, after a stale attempt or for a taken request;
then waits, unless the flag is set again: 10 ms after a stale attempt or while
maintenance has more, otherwise until the ordinary idle poll or next UTC day.
The runtime also waits for an earlier retirement deadline; this model projects
the ordinary request/wake path. WAIT-MS's answer is dropped, so a wake starts
no collection. WAKE-GC stores 1 into the flag, then wakes the collector, two steps
that may land anywhere in its run. STOP-GC stores its flag, then halts the
collector (TASK:HALT's CAS that marks it, then the hint of its park), then
wakes it. The park holds at most one hint, as `TaskPark.tla` states: a wake
sets it and changes nothing while it is set, so a hint set before the
collector parks is kept and two wakes before a wait leave one; a wake to a
task that has ended changes nothing, a stray may wake it with nothing to do,
and a TASK:WAIT elsewhere in the task, AWAIT's in a write of the callback or
the collection, may take the hint, GC-SIGNAL's included. A wait's take and
its clear are one step in the model: a wake between them changes nothing, as
it would just before the take. A wake's CAS and its post are one step as
well: while the post is in flight a wait blocks and another wake changes
nothing, as after it. A halt ends a pass in the callback or the collection
at its first TASK:PAUSE or TASK:HALT-UNWIND.

It proves that a collection begins only on the first pass, after a stale
attempt or for a signal sent since the last collection began, so no signal
starts two (Once); and, under weak fairness of the collector's own steps,
WAKE-GC's wake and STOP-GC's steps once called, that every signal is
followed by a collection that begins after it unless STOP-GC has been called
(Delivered), and that STOP-GC ends the collector from every state (Stops).
Signals, strays, waits elsewhere, the day's timeout and the call of STOP-GC are
not fair, so neither liveness property rests on a day passing.

| Model action | Native code |
| --- | --- |
| Start | START-GC-ON's TASK:ACTIVATE-WITH, after it stored the task into DATABASE-GC-TASK |
| Head | GC-WORK's loop head: the stop flag (DATABASE-GC-STOP) read, and the choice to maintain |
| MaintEnd | MAINTAIN: the callback's answer, false when it threw |
| Take | GC-DUE? (DATABASE-GC-DUE's atomic-cas) and GC-PASS's ordinary decision to call GC-ATTEMPT |
| AttemptEnd | GC-ATTEMPT: whether the attempt was stale |
| Check | the flag's atomic@ before the wait |
| ParkHint, ParkShort, ParkDay | TASK:WAIT-MS or TASK:WAIT (TASK-STOP, TASK-STOP-UNTIL) taking the hint (PARK-TAKE clears it) or timing out |
| Unwind | a pending halt served by TASK:PAUSE or TASK:HALT-UNWIND in the callback or AWAIT, through GC-WORK |
| Elsewhere | AWAIT's TASK:WAIT in a write the callback or GC-ON-HANDLE makes |
| Signal, Post | WAKE-GC, from GC-SIGNAL or from any task's REQUEST-GC: `1 DATABASE-GC-DUE atomic!`, then TASK:WAKE (TASK-WAKE) |
| Stray | another WAKE of the task, such as GRANT's that AWAIT left |
| Flag, Mark, HaltPost, StopWake | STOP-GC: its flag's store, TASK:HALT (HALT-REQUEST?'s CAS, then PARK-HINT), TASK:WAKE |

Assumptions: a TASK:WAIT elsewhere in the collector's task serves a pending
halt before it waits, as AWAIT's `0 TASK:HALT-UNWIND` does, so a halted
collector takes at most the one hint that ends the wait the halt found it in
and then unwinds; Unwind stands for both, since no hint is read after it; a
callback or a collection that is not halted returns: its turn waits end, as
DbTurn's Served gives once every holder's body ends, and so does WAIT-LOCK's
wait for another process's flock; a collection that begins sees every write
whose signal came before it, since GC-SIGNAL runs inside the writer's turn,
and every write committed before a REQUEST-GC that came before it. Left out:
the store, the turn (DbTurn), what a collection does, and REQUEST-GC's other
flag (DATABASE-GC-ASKED), stored before the request, which decides only
whether a collection walks a store that has grown little (GC-BEGIN): a valid
record gates ordinary starts by WALK-DUE?, while unchecked stores walk once.
The coalesced retirement flag, deadline and advisory peer marker are also
left out;
GC-SIGNAL's throttle (GC-NEXT, which a walk sets by NEXT-LIVE-CHECK), which
decides only whether a write signals;
which day it is, so a scheduled pass may maintain on any pass; an activation
that fails, after which no pass runs; a second run of the task. It does not
prove how soon a collection follows a signal.

The bounds are two signals and one stray wake, in both modes (Init picks
scheduled), with STOP-GC called at any point or never: two signals are the
fewest where one's store lands between another's store and wake; one stray the
fewest where a wake no signal sent comes before STOP-GC. Every control below
already fails with one signal and no stray (1,340 states).
`DbCollector.cfg` checks TypeOK and Once, `DbCollector-live.cfg` Delivered and
Stops. Check them from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbCollector.cfg spec/DbCollector.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbCollector-live.cfg spec/DbCollector.tla
```

A pass ends "Model checking completed. No error has been found."
`DbCollector.cfg` and `DbCollector-live.cfg` each find 7,250 distinct states, depth 18.

Three controls, each a cfg with one constant flipped, must fail:
`DbCollector-noskip.cfg` (Skip FALSE), a wait that is never skipped, parks with
the flag set after a write's AWAIT took the signal's wake, and violates
Delivered; `DbCollector-bywake.cfg` (ByWake TRUE), a park that took a hint also
collects, as the code before the flag did, so the signal's wake left in the
park after its request was taken starts a second collection, and violates
Once; `DbCollector-nostop.cfg` (ReadStop FALSE), a head that never reads the
stop flag, lets the parks take the hints STOP-GC's halt and wake set and
parks for good, and violates Stops:

```sh
for m in noskip bywake nostop; do
  tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbCollector-$m.cfg spec/DbCollector.tla
done
```

Three more mutants, each a copy with one change, must fail: a copy whose take
reads the flag and stores 0 in two steps, so a signal stored between them is
erased with no collection after it, violates Delivered. A copy whose Elsewhere
drops `~halted`, so a halted collector takes the hint outside its park and
goes on, violates Stops. A copy that publishes after activation, whose signal before
the publish stores nothing, violates Delivered.

## DbCommitWake

`DbCommitWake.tla` models DB's commit wake and the idle wait of a worker
that parks on it, Zen's native worker: the worker's loop (Zen's
src/jobs/reader.f `LOOP-MACHINE`: `TURN-SENSE` as `TurnBegin`,
`TurnHalt`, `TurnMore` and `TurnIdle`, `CHECK-SENSE` as `Check`,
`WAIT-SENSE` as `Wake`), another task's write (src/lib/db.f `WRITE` as
`Commit`, then its `COMMIT-WAKE`'s `MARK src/lib/db.f:3408` split into the
atomic-cas, `Mark`, and the post, `Post`), `COMMITTED? src/lib/db.f:3654`
taking the mark, the worker's other notifiers posting a hint (`Foreign`:
`COUNT` in Zen's src/chain.f, `WOKEN` in Zen's src/jobs/turns.f and
the render pool's `POOL-WAKE` in Zen's src/document/read.f,
`WAKE-STARTER src/lib/net/model.f:7652`, and curl's transfer loop waking a
transfer's owner in src/lib/net/curl.f), a wait inside a turn that takes a
hint (`InnerTake`: `OWN-JOINED` in Zen's src/chain.f, `JOIN` in Zen's
src/chain.f, `TURN` in Zen's src/model-step.f, `AWAITED` in
Zen's src/jobs/turns.f and `POOL-TAKE` in Zen's src/document/read.f, and
`TASK:WAIT src/lib/net/curl.f:3156`, `TASK:WAIT src/lib/net/curl.f:3559`,
`TASK:WAIT src/lib/net/curl.f:3599` and
`TASK:WAIT-MS src/lib/net/model.f:7647`) and the worker's stop, `TASK:HALT`
(`Halt`). The worker's park holds at most one hint, as `TaskPark.tla`
states: `TASK:WAKE src/lib/task.f:2100` leaves one, a wake while it holds one
changes nothing, and `TASK:WAIT-MS src/lib/task.f:2090` takes it, then
clears it. The model takes and clears in one step: a wake between
the two, which the code drops, is the one that met the hint just before the
take, since the worker reads the mark and the halt only after the clear. A
counted park would hold hints the code does not: a foreign hint and a halt
before the worker's first take leave it two. The 250 ms deadline of the
worker's wait is left out, so a lost wake is a wait that never ends.

`DbCommitWake.cfg` checks, under weak fairness of the worker's steps, of
`Mark` and of `Post`, `Seen`, every committed write is read by a later
turn unless the worker stopped, so no wait outlives a write; `HaltStops`;
and the invariants `StaleBound`, that each wake whose check finds no mark
took a foreign hint or one a `MARK` posted for a mark an idle check had
already taken, and `TakenBound`, that each mark an idle check takes was set
by its own write. `DbCommitWake-nomark.cfg` is the design without the mark,
where every write posts a hint and a wake begins a turn, and fails `Seen` by
design: an inner wait takes the hint and the worker then waits with the
write unread. `src/lib/db-commit-wake-test.f` runs the mark against real
writes: an inner wait that takes the wake leaves the mark, a waker whose
scope ended gets no post, and two writes to a busy waiter set one mark and
post one wake. Check them from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbCommitWake.cfg spec/DbCommitWake.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbCommitWake-nomark.cfg spec/DbCommitWake.tla  # fails
```

| `.cfg` | result | distinct states | depth |
| --- | --- | --- | --- |
| `DbCommitWake.cfg` | no error, exit 0 | 4,449 | 33 |
| `DbCommitWake-nomark.cfg` | `Seen` violated by stuttering, exit 13 | 1,240 | 16 |

Each mutant below is a copy of `DbCommitWake.tla` with one edit, checked
with `DbCommitWake.cfg`'s constants; each fails only the property it names.

| # | Edit | Code it breaks | Fails |
| --- | --- | --- | --- |
| 1 | `Mark`'s last `ELSE UNCHANGED <<mark, posting>>` as `ELSE posting' = posting + 1 /\ UNCHANGED mark` | `MARK` posting whatever its atomic-cas answers | `StaleBound`, exit 12, a trace of at least 17 states |
| 2 | `TurnMore` and `TurnIdle` without `/\ ~halted` | `TURN-SENSE` without its second `TASK:HALTED?` | `HaltStops` by stuttering, exit 13 |
| 3 | `Check`'s `mark' = 0` as `UNCHANGED mark` | `COMMITTED?` reading the mark without taking it, so the worker never waits | `TakenBound`, exit 12, a trace of at least 9 states |

## DbCommitNotice

`DbCommitNotice.tla` models DB's commit notice on a local store and a
waiter that loops on it: each turn reads the store as it stands
(`TurnBegin`, `TurnHalt`, `TurnMore`, `TurnIdle`: a caller's loop, which
no Habu code runs; `WAITS src/lib/db-commit-notice-test.f:137` calls
AWAIT-COMMIT at single points of it), and an idle one calls
`AWAIT-COMMIT src/lib/db.f:3752`. The scope's first call opens the notice,
`NOTICE-OPEN src/lib/db.f:3615` with the watch
`WATCH-STORE src/lib/db.f:3600` adds, and answers true at once (`Open`);
the scope (`WAKE-ON-COMMIT src/lib/db.f:3642`) opens nothing itself, so
`Init` has no watch. The queue's capacity is the host's
`max_queued_events` when the notice opens, 0 among its values. A commit by
any process, the waiter's own included, renames its root file into the
store's directory (`PUBLISH-ROOT src/lib/db.f:2561`, `Publish`; the other
process is `COMMIT-MAIN src/lib/db-commit-notice-test.f:338` in the test),
which queues an IN-MOVED-TO event while the watch lives, or at a full
queue the overflow marker, once. The kernel drops the watch once the
directory is removed or unmounted and nothing holds it, and a database
that has read keeps its pages file mapped, which holds it: `Gone` is that
moment, not the removal. IN-IGNORED goes through the same queue, so at a
full queue the marker stands in its place. `DRAIN src/lib/db.f:3702`
reads every queued event, the marker among them (`Drain`), setting the
waker's gone state on IN-IGNORED; at the marker it watches the directory
again (`REWATCH src/lib/db.f:3672`), and a failed watch or a descriptor
other than the kept one means the watch ended, which also sets it.
`AWAIT-COMMIT`'s branch on its answer is `Decide`: gone is E-STORE-FILE
(`failed`), an event answers true, none parks; `PARK src/lib/db.f:3718`
waits with `AIO:WAIT-READY` for the descriptor, readable while the queue
holds an event (`Wake`) or spuriously (`Spurious`, after which it drains
again), and a halt unwinds it (`ParkHalt`). Every throw but gone's, a
failed open, read or wait, ends the waiter as failed (`Fault`). The
deadline is left out, so a wake lost here is a wait that never ends. So are
renames that publish nothing: DRAIN passes over one onto a name a commit does
not use, as a `Drain` after `Spurious` finds nothing, and where such ones fill
the queue the marker answers true. A collection's own two, onto its pair's
root and onto the selector, answer true, one more turn that finds nothing new. A
served database's wait, `AWAIT-MARK src/lib/db.f:3661`, takes the
in-process mark `DbCommitWake.tla` models.

`DbCommitNotice.cfg` checks, under weak fairness of the waiter's steps,
`Seen`, every publication while the watch lives is read by a turn that
began after it unless the waiter stopped or failed; `HaltStops`; and
`GoneFails`, that with the watch gone no park lasts. `Spurious` and
`Fault` are not fair. Check it from the repository root; `-lncheck final`
keeps the distinct state counts exact:

```sh
tlc -workers auto -lncheck final -metadir /tmp/habu-tlc -config spec/DbCommitNotice.cfg spec/DbCommitNotice.tla
```

Each mutant below is a copy of `DbCommitNotice.tla` with one edit, checked
with `DbCommitNotice.cfg`; each fails only the property it names.

| # | Edit | Code it breaks | Fails |
| --- | --- | --- | --- |
| 1 | `Open`'s `pc' = "turn"` as `pc' = "taking"` | AWAIT-COMMIT's first call waiting on the notice it opened | `Seen` |
| 2 | `Publish` gains `/\ got' = (got \/ pc = "parked")`, dropping `got` from its `UNCHANGED`; `Wake`'s `queued > 0 \/ marker \/ ignored` as `got \/ watch = "gone"` | readiness only for a commit while the wait is armed (edge, not level), so an event between DRAIN and PARK is lost | `Seen` |
| 3 | `Decide`'s `ELSE IF got THEN "turn" ELSE "parked"` as `ELSE "parked"` | parking without DRAIN's answer | `Seen` |
| 4 | `Drain`'s `gone' = (gone \/ ignored \/ (marker /\ watch = "gone"))` as `gone' = (gone \/ (marker /\ watch = "gone"))` | DRAIN dropping IN-IGNORED | `GoneFails` |
| 5 | `Drain`'s `got' = (queued > 0 \/ marker \/ ignored)` as `got' = (queued > 0 \/ ignored)` | DRAIN not counting the marker | `Seen` |
| 6 | `\/ ParkHalt` dropped from `Waiter` | PARK not serving a halt | `HaltStops` by stuttering |
| 7 | `Drain`'s `gone' = (gone \/ ignored \/ (marker /\ watch = "gone"))` as `gone' = (gone \/ ignored)` | DRAIN not re-watching at the marker, so a watch dropped at a full queue parks without end | `GoneFails` |

TLC2 2026.12.16 with `-workers auto -lncheck final`, each run complete, so the
distinct state counts are exact; which violation's trace TLC prints is a
race among the workers, so its length is this run's.

| run | result | distinct states | depth | trace |
| --- | --- | --- | --- | --- |
| `DbCommitNotice.cfg` | no error, exit 0 | 317 | 14 | |
| mutant 1 | `Seen` violated, exit 13 | 242 | 12 | 7 states |
| mutant 2 | `Seen` violated by stuttering, exit 13 | 350 | 14 | 10 states |
| mutant 3 | `Seen` violated, exit 13 | 341 | 14 | 13 states |
| mutant 4 | `GoneFails` violated, exit 13 | 373 | 16 | 17 states |
| mutant 5 | `Seen` violated, exit 13 | 293 | 14 | 10 states |
| mutant 6 | `HaltStops` violated by stuttering, exit 13 | 317 | 14 | 11 states |
| mutant 7 | `GoneFails` violated, exit 13 | 390 | 16 | 16 states |

## DbServe

`DbServe.tla` models DB's served store (`src/lib/db.f`): one client process
attached over one connection to `DB:SERVE`, which holds the store for it.
Every word it names exists in `src/lib/db.f`: DB:SERVE, DB:ATTACH, the reader
task, the served branches of WITH-STABLE-WRITER, OPEN-SNAPSHOT, FETCHED,
SYNC-PAGES, PUBLISH-ROOT and UNPIN, and the collector's words. db.f's machines
tie the actions to their code: the client's served writer's machine Ask, Halt,
Commit, PagesHalt and Release, its request machine (EXCHANGE) the waits, RHalt
and Recv, its session machine Eof and HaltEnd; the server's session machine its
dispatch, Violation, SEof and Stop, its end (SETTLE, RELEASE) the Fin actions,
and its writer machine the connection's hand-overs and the writer task's W
actions.
The client's writers take the local turn, here a lock (DbTurn proves its FIFO),
send TURN(id) and wait; the reader task matches GRANTED(id) to its waiter by id
and drops one with no waiter, so a GRANTED for an abandoned TURN never reaches
the next writer; a holder may send PAGES and then COMMIT once and wait for
COMMITTED, and sends END when its body ends. Its readers send PIN, then FETCH
for PINNED's token, then UNPIN. Every request's wait serves a halt that is due
while it still waits, and an answer taken first returns, the halt served after
it: a TURN's halt sends END, a PIN's UNPIN, a FETCH's nothing before the
snapshot's close sends UNPIN, and an answer that comes after finds no waiter
and is dropped; a COMMIT's halt loses the session, as END would meet the
server's writer committing. A halt served before a PAGES frame or before COMMIT
is sent ends the body, END following the PAGES sent, which aborts the
transaction. A send slice that ends with no room in the socket, the server
having freed none for SEND-SLICE-MS, loses the session when its task is halted
or a halted task waits for the send gate behind it; a frame it cuts ends the
stream, which the server reads as the session's end. A halt's loss wakes every
waiter and shuts the socket down both ways: the client reads and sends nothing
more, and the server reads the frames sent before it, then the end of stream,
or its next answer's write fails (EPIPE), ending the session as a dispatch throw
(Stop) or the writer task's (WFail). Each direction is one ordered channel, and
every end of the connection clears both. The server's
connection task serves PIN (it pins the selected token and opens that token's
descriptor once), FETCH (its pin checked), UNPIN (the descriptor closes when no
pin holds its token), TURN (it
starts or wakes the writer task), PAGES (handed over to a holding writer task;
the connection waits until the chunk is written or the task has ended), COMMIT
(handed over to a holding writer task) and END: a holding writer task gets END
handed over and the connection waits until the turn is given back or the task
has ended, so the next TURN always finds the writer idle; a waiting one is
halted, joined and freed. The writer task waits for the store turn, re-reads
SELECTED and pins its token for the TURN's id; it stores holding and then sends
GRANTED, and a commit run stores holding and then sends COMMITTED, so a
client's next frame always finds the state its answer promised. Its take and
grant serve no halt, so a cancel may meet a task that already has the turn, its
pin and even GRANTED sent; on END or a halt it gives the turn back and removes
its own pin in a finally, and a throw in it ends the session: it keeps the
throw's code and wakes the connection task (WRITER-FAIL), one in its body
before it gives the turn back, one in DB:WRITE's steps before the body after;
the connection then serves no frame but END, as a cancel when it finds the
task ended, and ends the session at its next frame or at that wake of its read
(AWAIT-READABLE), its finally shutting the socket down. Any other frame is a protocol violation, which
shuts the socket down. The connection ends by a loss, a throw in the writer
task, or Zen's stop or a throw in the dispatch. The finally halts and joins the
writer task, closes every pin descriptor and calls STOP-GC, whose halt ends a
running copy at its next page; when it starts other than at the end of stream,
it shuts the socket down first. The store turn is shared with DB:SERVE's
collector, which cuts over (RECLAIM-CURRENT) and at its next attempt retires
the old pair (RETIRE-INACTIVE), both under the turn: a retired pair's names
are removed, and its data stays while a descriptor holds it.

It proves that every FETCH served names a token whose descriptor is open
(NoReadOfFreed); that the writer task holds the store turn exactly from its
grant to its give back, the collector only during its copy, and a client
writer has the local turn exactly while it asks, holds or commits
(OneHolder); that a client writer holding or committing its id has the writer
task holding the turn for that id, a writer task's throw kept, or an ended
session (GrantMatches); that
the writer task holds the turn only for a client writer asking, holding or
committing, or whose END is in flight or being served, or for an ended
session (NoTurnForNobody); that a writer id's pin lives only while the
writer task holds the turn for it (OwnPin); that a reader's pin lives only
while its snapshot pins, fetches or holds it, its UNPIN is in flight, or the
session has ended, so a halt leaves no pin behind (NoStrayPin); that a client
keeping the protocol meets no violation (NoViolation); and, under weak fairness
of the server's connection and writer tasks, the collector's cutover and
retirement, the client's reader task and each holder's end, that every end of
the session, the connection's or the client's after a halt, leads to the
finally's end with no store turn, pin or descriptor (Released), and that every
TURN, PIN and FETCH is answered, abandoned by a halt or lost, and every COMMIT
answered or lost (Served). Asking,
committing, pinning, fetching, unpinning, halts, losses, Zen's stop, a
writer-task throw and the start of a collection are not fair, and no action
times out. A client that stays connected but stalls holds the turn and its
pins for ever, by design, blocking only its own store's collector: exclusive
attach leaves no other party for it to block, and the weak fairness on each
holder's end assumes the stall away.

| Model action | Code (src/lib/db.f) |
| --- | --- |
| Ask, Halt, Commit, Release | the served WITH-STABLE-WRITER: the local WITH-TURN, then TURN and its wait (EXCHANGE), whose halt SERVED-WRITER's finally serves by sending END; the served SYNC-PAGES's PAGES and the served PUBLISH-ROOT's COMMIT and its wait for COMMITTED; END at the body's end |
| PagesHalt | a halt served before a PAGES frame (SEND-PAGES) or at COMMIT-SERVED's start, once a PAGES frame is sent: SERVED-WRITER's finally sends END |
| RPin, RFetch, RUnpin | OPEN-SNAPSHOT's PIN, FETCHED's FETCH, UNPIN's served branch |
| RHalt | a halt served in a PIN's wait (PINNED-INTO's abandon sends UNPIN) or a FETCH's (FETCH-INTO's abandon sends nothing; the snapshot's close in the unwind sends UNPIN) |
| HaltEnd | LOSE? from a halt: COMMITTED-INTO's abandon in a COMMIT's wait, or PUT-OUT's send slice that ends with no room in the socket, the server having freed none for SEND-SLICE-MS, for a halted task or while a halted task waits for the send gate (OUTGOING); every waiter woken, the socket shut down both ways |
| Recv, Eof | the client's reader task: an answer to its waiter by id (DELIVER), dropped when none waits for it; the end of stream waking every waiter with E-SESSION |
| Loss | a kill, FIN or RST, a write error |
| SPin, SFetch, SUnpin, STurn, SCommit, SPages, SEnd, Violation, Joined, Ended, Paged | DB:SERVE's connection task: its dispatch, the cancel (TASK:HALT, JOIN, FREE), PAGES', COMMIT's and END's hand-over, the waits for a PAGES chunk's write and END's give back |
| Stop | Zen's HTTP:STOP halt of the connection task, at its wait for a frame, at a frame's start or, in a send, before its next slice (TRANSMIT), a wake its stopping test answers true while nothing is in flight (the session's normal end at the server's stop, by the same finally), or a throw in its dispatch (PIN's E-BUSY or open, FETCH's pread): the finally's shutdown of the socket and its halt of the writer task |
| SEof, FinJoin, FinClose, FinGC | DB:SERVE's finally, at the end of stream (after the client's own shutdown, once the frames before it are read): halt and join the writer task, close the pin descriptors, STOP-GC |
| SFail | the writer task's kept throw thrown by the connection: by AWAIT-READABLE at WRITER-FAIL's wake of its queue, or by SERVE-FRAMES at a frame's start; then the finally, whose shutdown of the socket comes after RELEASING+ |
| WTake, WGrant, WCommit, WPages, WUnwind, WEnd, WGone | the writer task's `session [: ... ;] DB:WRITE`: WITH-TURN, the pin and GRANTED, the commit run and COMMITTED, a chunk of tree pages' SEALED check, and its write (one of bodies is checked when a body is read), the finally, END, WRITER-TASK's catch of a throw before the body (WRITER-FAIL) |
| WFail | a throw in the writer task (a failed COMMIT check, a PAGES write, TX-ABORT's resize at END, AWAIT-LOCK or OPEN before the body); one in the body kept by WRITER-FAIL, which wakes the connection's task on its queue, the socket left up |
| CTake, CCut, CRetire, CHalt | GC-ON-HANDLE's RECLAIM-CURRENT and RETIRE-INACTIVE under WITH-STABLE-WRITER; STOP-GC's halt served under the turn once WAIT-LOCK's wait is granted, a page of the pass's verifies or copy, or COPY-TREE's next step, the shadow pair discarded and the turn given back |

Assumptions: the local turn and the store turn are locks whose waits serve a
halt and pass a raced grant on (DbTurn); the client sends each frame whole
under its send gate; the connection task and the writer task send under one
send gate with halts deferred, so each frame is whole and s2c is one ordered
channel even when a cancel's halt meets GRANTED's send; only a halt of the
connection task cuts a frame (TRANSMIT), and nothing is sent after it, so the
client reads a part frame and then the end of stream; each request registers
its waiter before it sends its frame; the writer task's waits (the turn's,
AWAIT-LOCK, the next handed-over frame) serve a halt, and its take of a free
turn (ARRIVE) and its grant serve none; PIN's open of the selected pair
confirms its token (Db); a request's wait decides under the gate DELIVER
answers under, so an answered request is never abandoned and an abandoned one
is unlinked first: an answer after an abandon is dropped as one with no waiter.
Left out: page contents, commits and
durability (Db); the turn's FIFO (DbTurn); the collector's loop and signals
(DbCollector); chunking; the handshake; a second session, which the store's
flock keeps out until the finally closes it after STOP-GC (FinGC), so it meets
no copy of the first session's (DbStoreLock). It proves no latency.

The bounds are two writers, one reader, one halt, one loss and one
collection, each the fewest that catches a mutant below: two writers are the
fewest where w2's TURN follows w1's abandoned one, whose GRANTED may still
come (AnyGrant passes with one); one reader the fewest that shares a token
with a writer (EarlyClose passes with none, and needs no cutover); one halt
the fewest for a cancel (NoHalt) and for each halt the client serves
(RHalt, PagesHalt, HaltEnd); one loss, which a loss, a writer-task throw
or Zen's stop spends, for the release (NoCleanup); one collection for
STOP-GC's join of a running copy, its halt (HaltTurn) and OneHolder's
collector half (FinGC without `cst # "copy"` fails OneHolder and Released).
With no collection every mutant below but HaltTurn is still caught.
`DbServe.cfg` checks the invariants, `DbServe-live.cfg` Released and Served.
Check them from the repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbServe.cfg spec/DbServe.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbServe-live.cfg spec/DbServe.tla
```

A pass ends "Model checking completed. No error has been found." A
transcription of the spec finds 160,968 distinct states, depth 46, for each.

Each mutant below is a copy of `DbServe.tla` with one edit, checked with
`DbServe-live.cfg`'s constants and `DbServe.cfg`'s invariants; each fails the
properties it names and no other (the depth is the transcription's shortest
trace).

| Control | Edit | Fails |
| --- | --- | --- |
| LocalKeep | `Halt`'s `lturn' = None` as `UNCHANGED lturn` | OneHolder, depth 3 |
| AnyGrant | `Recv`'s GRANTED arm gives the turn to whichever writer asks: `wst' = [v \in Writers \|-> IF wst[v] = "asking" THEN "holding" ELSE wst[v]]` | GrantMatches, depth 8 (then NoViolation, 14) |
| NoGrant | `WGrant`'s `s2c'` as `UNCHANGED s2c` | Served |
| NoHalt | `SEnd`'s `ELSE /\ whalt' = TRUE /\ conn' = "cancel" /\ UNCHANGED wtask` as `ELSE /\ conn' = "cancel" /\ UNCHANGED <<wtask, whalt>>` | NoTurnForNobody, depth 6; Released; Served |
| EarlyClose | `Unpin`'s `Held(p, t)` as `FALSE`: a descriptor closes at any unpin | NoReadOfFreed, depth 10 |
| NoCleanup | `FinClose`'s `pin'` and `desc'` as `UNCHANGED <<pin, desc>>` | Released |
| NoWait | `SEnd`'s `conn' = "ending"` as `UNCHANGED conn`: END handed over without waiting | NoViolation, depth 9 |
| KeepPin | `WUnwind`'s `Unpin(wfor)` as `UNCHANGED <<pin, desc>>` | OwnPin, depth 6 |
| NoShut | `Stop`'s `live' = FALSE /\ c2s' = <<>> /\ s2c' = <<>>` as `UNCHANGED <<live, c2s, s2c>>`: the finally starts with the socket up | GrantMatches, depth 8; Served |
| PagesWait | Paged's wtask \in {"holding", "gone"} as wtask = "holding" | Released; Served |
| NoCommitted | `WCommit`'s `s2c'` as `UNCHANGED s2c` | Served |
| NoPinned | `SPin`'s `s2c'` as `UNCHANGED s2c` | Served |
| NoFetched | `SFetch`'s `s2c'` as `UNCHANGED s2c` | Served |
| EndFailed | Expected's END arm without "failed" | NoViolation, depth 7 |
| HaltTurn | `CHalt`'s `turn' = "free"` as `UNCHANGED turn`: the halt's unwind keeps the turn | OneHolder, depth 6; Released |
| NoFailWake | `SFail`'s `conn = "serve" /\ wcode` as `conn = "serve" /\ wcode /\ c2s # <<>>`: the connection sees a writer task's throw only at a frame it reads, not at WRITER-FAIL's wake | Served |
| EndGone | Expected's END arm without "gone": an END the client sent before it saw the end, met by a task a throw ended | NoViolation, depth 8 |
| ServeAfterFail | `Reading`'s `(~wcode \/ Front.k = "END")` as `TRUE`: frames other than END served after a writer task's throw | NoViolation, depth 9 |
| WGoneNoCode | `WGone`'s `wcode' = TRUE` as `UNCHANGED wcode`: a throw before the body ends the task but is never kept, so the connection never ends the session | Served |
| PinnedAny | `Recv`'s PINNED arm without its `rst[m.id] = "pinning"` test: an abandoned PIN's answer revives the snapshot | NoViolation, depth 8 (a FETCH after its UNPIN) |
| FetchedAny | `Recv`'s FETCHED arm without its `rst[m.id] = "fetching"` test | NoViolation, depth 11 (a second UNPIN) |
| HaltNoUnpin | `RHalt`'s `c2s'` as `UNCHANGED c2s`: a halt in a PIN or FETCH wait sends no UNPIN | NoStrayPin, depth 4 |
| PagedCommit | `PagesHalt` sends PAGES, COMMIT, END | NoViolation, depth 12 (END while the writer task commits); OneHolder, depth 13; GrantMatches, depth 15 |
| CommitHalt | `Halt` from `wst[w] \in {"asking", "committing"}`: a COMMIT's halt sends END and keeps the session | NoViolation, depth 13; OneHolder, depth 14; GrantMatches, depth 16; Served |
| HaltEndTurn | `HaltEnd`'s `lturn'` as `UNCHANGED lturn` | OneHolder, depth 3 |
| HaltEndWake | `HaltEnd` leaves a committing writer and its local turn as they are (`{"asking", "committing"}` as `{"asking"}` in `wst'` and `lturn'`) | Served |
| HaltEndReaders | `HaltEnd`'s `rst'` as `UNCHANGED rst`: a halt's loss leaves a PIN or FETCH waiting | Served |
| EndUnseen | `SEof`'s `(~live \/ (seen /\ c2s = <<>>))` as `~live`: the server never reads the client's shutdown | Released |
| SendSeen | `Send`'s `live /\ ~seen` as `live`: a COMMITTED after the client's own end revives a lost writer | OneHolder, depth 14 |

## DbStoreLock

`DbStoreLock.tla` models DB:SERVE's sessions against one store's flock, across
the sessions of one server process, and DB:DETACH's close of an attached
client's session (`src/lib/db.f`). Every word it names exists in
`src/lib/db.f`. A session greets with attach, create, drop or copy, a copy
locking its target as a create does. STORE-LOCKED makes the directory for a
create, opens the one at the path (when absent, made again for a create and
missing otherwise) and tries its flock under LISTED (TRY-LOCK): taken; held by
a session of this process listed in RELEASING at the same path (RELEASED-BY?),
so the session lists itself in WAITING and waits (AWAIT-RELEASE), its halt
unlisting itself; or busy. A directory a drop removed meanwhile, its link count
0, has its flock released and is closed (CLOSE-LOCK), and the path opened
again. Holding the flock the op runs: an attach is refused missing with no
root, else served with its database and collector until its client's end or a
throw in its writer task, which WRITER-FAIL keeps and wakes the connection for,
whose read throws it with the socket still up; a create is refused exists with
a root, else makes one; a drop removes the root and the directory. The finally (RELEASE) lists a session holding its flock in
RELEASING, shuts the socket down, stops the collector (FREE-DB's STOP-GC) and
last releases its flock and closes the directory (UNLOCK's CLOSE-LOCK), which
under one hold of LISTED takes the session out of RELEASING and frees, wakes
and unlists every waiter. Lead is one client's session and Later the same
client's next, which greets once the client has seen Lead's end through the
server's end of stream: DETACH's return, or a REFUSED or a create's or drop's
WELCOME and then AWAIT-END. Lead's attached client has a writer, which takes
the local writer turn and reads DATABASE-SERVED under it, and a snapshot, which
reads DATABASE-SERVED unguarded, then under db's gate is E-STATE when detached
and otherwise counts its handle (HELD-SERVED, HANDLE+); DETACH takes the turn
only when free, decides under db's gate (CLOSING), marks db detached, shuts its
sending side down, awaits the reader task's end (AWAIT-READER) and frees the
record (CLOSED-SERVED).

It proves that at most one session acts in the store's directory, from its
flock's check to its op's end and while its collector runs, and only holding
the flock of the directory at the path, so none acts in a removed directory
(OneHolder); that a releasing session's waiters proceed only after its unlock:
a session is refused busy only by a holder outside its finally (BusyRight),
WAITING lists only waiting sessions, and a waiting session not yet freed is
listed while a release is listed (NoLostWake); that a client's next session
after it has seen its last one's end by DETACH (after a writer task's failure
too) or the end of stream after a WELCOME or a REFUSED is never refused busy by
that last session (NoSelfBusy);
that DETACH never frees the record under a writer, a counted handle or a
HANDLE+ (NoFreedUse); and, under weak fairness of each session's server steps,
the reader task and DETACH's and HANDLE+'s steps once begun, that every lock
attempt ends taken, refused or halted (Answered), every ended session finishes
its finally holding no directory and out of both lists (Released), and a DETACH
that has decided returns (Detached). Greetings, a client's end, a halt, a
writer task's failure, the writer, the snapshot's open and close and DETACH's
call are not fair: a client that never ends its session holds the flock for
ever, by design, and others are refused busy meanwhile. A create is never refused missing by construction: Open
refuses only an attach or a drop missing and sends a create back to Mkdir;
Answered shows that loop ends, as only a drop's removal sends a create back and
Mkdir then makes the directory again.

| Model action | Code (src/lib/db.f) |
| --- | --- |
| Greet | GREET's dispatch to SERVE-ATTACH, SERVE-CREATE, SERVE-COPY (COPY-PINNED locks its target as a create) and SERVE-DROP |
| Mkdir, Open, Links | STORE-LOCKED: MAKE-STORE-DIR, OPEN-STORE and a create's loop back to MAKE-STORE-DIR, FD-LINKS and the retry's CLOSE-LOCK |
| Try, Wake, Halt | TRY-LOCK and RELEASED-BY? under LISTED; LOCK-STORE's loop; AWAIT-RELEASE and its finally |
| Work | SERVE-ATTACH (WELCOME, CONFIGURE, START-GC), SERVE-CREATE's and COPY-PINNED's root, SERVE-DROP's RETIRE-PATH and REMOVE-TREE; REFUSE and WELCOME's ENDS |
| End | the served session's end at the client's end of stream |
| WriterFail | a throw in the served session's writer task: WRITER-FAIL's kept code and wake of the connection's queue; AWAIT-READABLE's throw at that wake, or SERVE-FRAMES's at a frame's start |
| List, Shut, Gc, Unlock | RELEASE: RELEASING+, the socket's shutdown, STOP-WRITER, CLOSE-PAIRS and FREE-DB's STOP-GC, UNLOCK |
| WTake, WEnd | WITH-STABLE-WRITER's WITH-TURN and its read of DATABASE-SERVED; STORED; SERVED-WRITER's END and the turn's give back |
| OChoose, OHold, OCount, OClose | OPEN-SNAPSHOT's choice; HELD-SERVED under db's gate; HANDLE+; HANDLE- |
| DTry, DDecide, DShut, DClose | DETACH's WITH-FREE-TURN; CLOSE-SERVED: CLOSING under db's gate, the sending side's shutdown, AWAIT-READER, CLOSED-SERVED |
| REnd, CEnd | READER's end at the end of stream; another client's DETACH |

Assumptions: a flock excludes only holders of the same directory, and a
removed directory never returns to its path; CLOSE-LOCK frees a directory's
flock: its release does, or, should that fail, its close, no other descriptor
sharing its open file description; LISTED is one lock over TRY-LOCK,
RELEASING+ and UNLOCK; db's gate is one lock over HELD-SERVED and CLOSING.
Left out: a copy's source; a symbolic link at the path whose target is absent,
which MAKE-STORE-DIR finds and OPEN-STORE does not, so a create is refused
missing there; a DETACH halted before it or in its wait, a halted AWAIT-END, a
loss of the connection and the DETACH of a session a halt lost: after each the
client's call returns without the server's end after RELEASING+, promising no
follow-up; Zen's stop of a serving session, which ends it as End
does; DB:LOST?, which reads the record unguarded and which its caller keeps
apart from DETACH; another process's flock, which refuses busy as a holder
outside its finally does; other stores, whose waiters an unlock also wakes and
which wait again; the collector's copy, which Gc halts at its next
page and then waits for (DbServe); the frames a served session carries
(DbServe); the writer turn's FIFO (DbTurn).

The bounds are Lead, Later, one other session and one halt, each the fewest
that catches a mutant below: three sessions are the fewest where a session
waits on a directory a drop removed while another makes and holds the next one
(NoLinks and PathCheck pass with Lead and Later alone, since Later greets only
after Lead's end); Later the fewest for NoSelfBusy; one halt the fewest for a
waiter's own unlisting (NoCut). `DbStoreLock.cfg` checks the invariants,
`DbStoreLock-live.cfg` Answered, Released and Detached. Check them from the
repository root:

```sh
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbStoreLock.cfg spec/DbStoreLock.tla
tlc -workers auto -metadir /tmp/habu-tlc -config spec/DbStoreLock-live.cfg spec/DbStoreLock.tla
```

A pass ends "Model checking completed. No error has been found." A
transcription of the spec finds 239,205 distinct states, depth 49, for each.

Each mutant below is a copy of `DbStoreLock.tla` with one edit, checked with
`DbStoreLock-live.cfg`'s constants and `DbStoreLock.cfg`'s invariants; each
fails the properties it names and no other (the level is the shortest
violating trace's length in states, the initial state 1, as TLC counts it).

| Control | Edit | Fails |
| --- | --- | --- |
| NoLinks | `Links`'s `IF fd[s] # at` as `IF FALSE`: no link count check | OneHolder, level 14 |
| PathCheck | `Links`'s `fd[s] # at` as `at = 0`: the path checked, not the opened directory | OneHolder, level 16 |
| ListLate | `List`'s `releasing'` and `Shut`'s `shut'` swapped: the socket shut down before RELEASING+ | BusyRight, level 10; NoSelfBusy, 11 |
| LockFirst | `Unlock` before `Gc`: the flock closed before STOP-GC | OneHolder, level 10 |
| UnlockSplit | `Unlock`'s `releasing'`, `freed'` and `waitq'` in a step of their own between `Gc` and the close, at a pc in Fin and TypeOK | BusyRight, level 13; NoSelfBusy, 14 |
| WakeNone | `Unlock`'s `freed'` and `waitq'` as `UNCHANGED <<freed, waitq>>` | NoLostWake, level 13; Answered |
| NoCut | `Halt`'s `waitq'` as `UNCHANGED waitq` | NoLostWake, level 11 |
| NoMark | `DDecide`'s `detached' = TRUE` as `UNCHANGED detached` | NoFreedUse, level 17 |
| FreeTurn | `DTry`'s `IF lturn = None` as `IF TRUE`; `WTake` neither waits for nor takes the turn, `WEnd` leaves it | NoFreedUse, level 15 |
| SharedAttach | `Try`'s `IF Holder(fd[s]) = {}` as `IF Holder(fd[s]) = {} \/ (op[s] = "attach" /\ \A t \in Holder(fd[s]) : op[t] = "attach")`: attaches share the flock (TRY-SHARED) | OneHolder, level 9 |
| ListAtShut | `List`'s `releasing'` moved into `Shut`: RELEASING+ with the shutdown, not before it | BusyRight, level 10 |
| NoAwaitEnd | `Seen`'s `ans[Lead] # None /\ shut[Lead]` as `ans[Lead] # None`: a refused client, or a create's or drop's, returns at its answer without AWAIT-END | NoSelfBusy, level 10 |
| NoWake | `Wake`'s `freed[s]` as `FALSE`: AWAIT-RELEASE never sees its release | Answered |
| ListHeld | `List`'s `pc[s] = "ending"` as `pc[s] = "ending" /\ has[s]`: a session without its flock skips the whole finally | Released |
| NoShutSend | `DShut`'s `cshut'` as `UNCHANGED cshut`: CLOSE-SERVED never shuts its sending side down | Detached |
| NoMake | `Mkdir`'s `IF at = 0` as `IF FALSE`: MAKE-STORE-DIR never makes the directory, so a create Open sends back loops for ever | Answered |
| EarlyShut | `WriterFail`'s `shut` taken out of its `UNCHANGED` and set, `shut' = [shut EXCEPT ![s] = TRUE]`: WRITER-FAIL shuts the socket down itself, before RELEASING+ | NoSelfBusy, level 15 |
