------------------------------ MODULE Staged ------------------------------
\* The stage-directory lock machine (src/lib/fs-mutate.f STAGED-REPLACE and
\* FS:RECLAIM-STAGED): writers replace one target file through a private
\* stage directory beside it, and reclaimers remove stage directories whose
\* writer died. The processes share one directory and coordinate only
\* through flock on each stage directory.
\*
\* A name is a path in the shared directory; an identity is the directory a
\* mkdir made there, so a name freed by a removal can bind a new identity. A
\* descriptor holds an identity, and its lock is that identity's. A path
\* step (fill, rename, rmdir, a tree removal's piece) acts on what the name
\* binds now, not on the descriptor's identity.
\*
\* Writer: Mkdir draws a free name and binds a fresh identity to it (a bound
\* name fails the mkdir, which draws again: here the step is not enabled);
\* Open opens what the name binds, back to Mkdir if unbound; TryLock takes
\* the lock if free, else closes and goes back to Mkdir; Check finds the
\* name still binds the descriptor's identity, else closes and goes back to
\* Mkdir; Fill puts its file in the directory; Rename moves it over the
\* target; Remove unbinds the name and closes. Abandon, from Fill or Rename
\* failing, removes the file and the directory, unbinds and closes.
\*
\* Reclaimer: Start lists the bound names; List takes them one at a time in
\* any order; Open, TryLock and Check as the writer's, each failure skipping
\* the name; RemovePiece removes the file if one is there, as a tree removal
\* takes many steps; RemoveEnd unbinds the name and closes.
\*
\* Kill ends a process at any step: the kernel drops its lock and closes its
\* descriptor; its directory, file and binding stay.
\*
\* The processes are one user's, on a file system that keeps owners. Another
\* user's directory under a name is left out: a writer or reclaimer that
\* meets one leaves it bound, so Clean speaks only of the user's own.
EXTENDS Naturals

\* Writers, Reclaimers: the processes, each running once. Names: the paths a
\* stage directory may take. MaxId: how many directories mkdir makes in all.
\* None: no process or name. WriterCheck, LockFailSkips and ReclaimCheck are
\* TRUE in the protocol; each FALSE is a mutant (see Staged-*.cfg).
CONSTANTS Writers, Reclaimers, Names, MaxId, None,
          WriterCheck, LockFailSkips, ReclaimCheck

Procs == Writers \cup Reclaimers
\* Identities; 0 is none.
Ids == 1..MaxId
WStates == {"mkdir", "wopen", "wlock", "wcheck", "fill", "rename", "remove",
            "done", "ended"}
RStates == {"idle", "list", "ropen", "rlock", "rcheck", "piece",
            "done", "ended"}
Active == {"list", "ropen", "rlock", "rcheck", "piece"}
Over == {"done", "ended"}

\* bind: the identity each name binds. lock: each identity's lock holder.
\* file: whose file each identity holds. target: whose bytes the target
\* holds. fresh: the identity the next mkdir makes. pc, nm, fd: each process's
\* step, name and descriptor's identity. scan: the names a reclaimer has yet
\* to take. quiet: a history flag, TRUE for a reclaimer that started once
\* every writer had ended and no other reclaimer was active, until another
\* reclaimer starts while it runs.
VARIABLES bind, lock, file, target, fresh, pc, nm, fd, scan, quiet
vars == <<bind, lock, file, target, fresh, pc, nm, fd, scan, quiet>>

Init ==
    /\ bind = [n \in Names |-> 0]
    /\ lock = [i \in Ids |-> None]
    /\ file = [i \in Ids |-> None]
    /\ target = None
    /\ fresh = 1
    /\ pc = [p \in Procs |-> IF p \in Writers THEN "mkdir" ELSE "idle"]
    /\ nm = [p \in Procs |-> None]
    /\ fd = [p \in Procs |-> 0]
    /\ scan = [r \in Reclaimers |-> {}]
    /\ quiet = [r \in Reclaimers |-> FALSE]

\* Close p's descriptor on identity i, dropping the lock if p holds it.
Drop(p, i) == IF i # 0 /\ lock[i] = p THEN [lock EXCEPT ![i] = None] ELSE lock

\* ---- Writer

Mkdir(w, n) ==
    /\ pc[w] = "mkdir"
    /\ bind[n] = 0
    /\ fresh \in Ids
    /\ bind' = [bind EXCEPT ![n] = fresh]
    /\ fresh' = fresh + 1
    /\ pc' = [pc EXCEPT ![w] = "wopen"]
    /\ nm' = [nm EXCEPT ![w] = n]
    /\ UNCHANGED <<lock, file, target, fd, scan, quiet>>

WOpen(w) ==
    /\ pc[w] = "wopen"
    /\ \/ /\ bind[nm[w]] = 0
          /\ pc' = [pc EXCEPT ![w] = "mkdir"]
          /\ nm' = [nm EXCEPT ![w] = None]
          /\ UNCHANGED fd
       \/ /\ bind[nm[w]] # 0
          /\ pc' = [pc EXCEPT ![w] = "wlock"]
          /\ fd' = [fd EXCEPT ![w] = bind[nm[w]]]
          /\ UNCHANGED nm
    /\ UNCHANGED <<bind, lock, file, target, fresh, scan, quiet>>

WLock(w) ==
    /\ pc[w] = "wlock"
    /\ \/ /\ lock[fd[w]] = None
          /\ lock' = [lock EXCEPT ![fd[w]] = w]
          /\ pc' = [pc EXCEPT ![w] = "wcheck"]
          /\ UNCHANGED <<nm, fd>>
       \/ /\ lock[fd[w]] # None
          /\ pc' = [pc EXCEPT ![w] = "mkdir"]
          /\ nm' = [nm EXCEPT ![w] = None]
          /\ fd' = [fd EXCEPT ![w] = 0]
          /\ UNCHANGED lock
    /\ UNCHANGED <<bind, file, target, fresh, scan, quiet>>

WCheck(w) ==
    /\ pc[w] = "wcheck"
    /\ \/ /\ (~WriterCheck \/ bind[nm[w]] = fd[w])
          /\ pc' = [pc EXCEPT ![w] = "fill"]
          /\ UNCHANGED <<lock, nm, fd>>
       \/ /\ WriterCheck
          /\ bind[nm[w]] # fd[w]
          /\ lock' = Drop(w, fd[w])
          /\ pc' = [pc EXCEPT ![w] = "mkdir"]
          /\ nm' = [nm EXCEPT ![w] = None]
          /\ fd' = [fd EXCEPT ![w] = 0]
    /\ UNCHANGED <<bind, file, target, fresh, scan, quiet>>

Fill(w) ==
    LET i == bind[nm[w]] IN
    /\ pc[w] = "fill"
    /\ i # 0
    /\ file' = [file EXCEPT ![i] = w]
    /\ pc' = [pc EXCEPT ![w] = "rename"]
    /\ UNCHANGED <<bind, lock, target, fresh, nm, fd, scan, quiet>>

\* Whatever file the directory holds goes over the target.
Rename(w) ==
    LET i == bind[nm[w]] IN
    /\ pc[w] = "rename"
    /\ i # 0
    /\ file[i] # None
    /\ target' = file[i]
    /\ file' = [file EXCEPT ![i] = None]
    /\ pc' = [pc EXCEPT ![w] = "remove"]
    /\ UNCHANGED <<bind, lock, fresh, nm, fd, scan, quiet>>

\* rmdir, then close; rmdir fails on an unbound name or a full directory.
Remove(w) ==
    LET i == bind[nm[w]] IN
    /\ pc[w] = "remove"
    /\ bind' = IF i # 0 /\ file[i] = None
               THEN [bind EXCEPT ![nm[w]] = 0] ELSE bind
    /\ lock' = Drop(w, fd[w])
    /\ pc' = [pc EXCEPT ![w] = "done"]
    /\ nm' = [nm EXCEPT ![w] = None]
    /\ fd' = [fd EXCEPT ![w] = 0]
    /\ UNCHANGED <<file, target, fresh, scan, quiet>>

\* Fill or Rename failed: a Fill cut short may have left a file.
Abandon(w) ==
    LET i == bind[nm[w]] IN
    /\ pc[w] \in {"fill", "rename"}
    /\ file' = IF i # 0 THEN [file EXCEPT ![i] = None] ELSE file
    /\ bind' = [bind EXCEPT ![nm[w]] = 0]
    /\ lock' = Drop(w, fd[w])
    /\ pc' = [pc EXCEPT ![w] = "done"]
    /\ nm' = [nm EXCEPT ![w] = None]
    /\ fd' = [fd EXCEPT ![w] = 0]
    /\ UNCHANGED <<target, fresh, scan, quiet>>

\* ---- Reclaimer

\* Every writer has ended and no other reclaimer is active.
Alone(r) ==
    /\ \A w \in Writers : pc[w] \in Over
    /\ \A y \in Reclaimers \ {r} : pc[y] \notin Active

Start(r) ==
    /\ pc[r] = "idle"
    /\ pc' = [pc EXCEPT ![r] = "list"]
    /\ scan' = [scan EXCEPT ![r] = {n \in Names : bind[n] # 0}]
    /\ quiet' = [x \in Reclaimers |->
                   IF x = r THEN Alone(r)
                   ELSE IF pc[x] \in Active THEN FALSE ELSE quiet[x]]
    /\ UNCHANGED <<bind, lock, file, target, fresh, nm, fd>>

List(r, n) ==
    /\ pc[r] = "list"
    /\ n \in scan[r]
    /\ scan' = [scan EXCEPT ![r] = @ \ {n}]
    /\ nm' = [nm EXCEPT ![r] = n]
    /\ pc' = [pc EXCEPT ![r] = "ropen"]
    /\ UNCHANGED <<bind, lock, file, target, fresh, fd, quiet>>

Finish(r) ==
    /\ pc[r] = "list"
    /\ scan[r] = {}
    /\ pc' = [pc EXCEPT ![r] = "done"]
    /\ UNCHANGED <<bind, lock, file, target, fresh, nm, fd, scan, quiet>>

ROpen(r) ==
    /\ pc[r] = "ropen"
    /\ \/ /\ bind[nm[r]] = 0
          /\ pc' = [pc EXCEPT ![r] = "list"]
          /\ nm' = [nm EXCEPT ![r] = None]
          /\ UNCHANGED fd
       \/ /\ bind[nm[r]] # 0
          /\ pc' = [pc EXCEPT ![r] = "rlock"]
          /\ fd' = [fd EXCEPT ![r] = bind[nm[r]]]
          /\ UNCHANGED nm
    /\ UNCHANGED <<bind, lock, file, target, fresh, scan, quiet>>

RLock(r) ==
    /\ pc[r] = "rlock"
    /\ \/ /\ lock[fd[r]] = None
          /\ lock' = [lock EXCEPT ![fd[r]] = r]
          /\ pc' = [pc EXCEPT ![r] = "rcheck"]
          /\ UNCHANGED <<nm, fd>>
       \/ /\ lock[fd[r]] # None
          /\ LockFailSkips
          /\ pc' = [pc EXCEPT ![r] = "list"]
          /\ nm' = [nm EXCEPT ![r] = None]
          /\ fd' = [fd EXCEPT ![r] = 0]
          /\ UNCHANGED lock
       \/ /\ lock[fd[r]] # None
          /\ ~LockFailSkips
          /\ pc' = [pc EXCEPT ![r] = "rcheck"]
          /\ UNCHANGED <<lock, nm, fd>>
    /\ UNCHANGED <<bind, file, target, fresh, scan, quiet>>

RCheck(r) ==
    /\ pc[r] = "rcheck"
    /\ \/ /\ (~ReclaimCheck \/ bind[nm[r]] = fd[r])
          /\ pc' = [pc EXCEPT ![r] = "piece"]
          /\ UNCHANGED <<lock, nm, fd>>
       \/ /\ ReclaimCheck
          /\ bind[nm[r]] # fd[r]
          /\ lock' = Drop(r, fd[r])
          /\ pc' = [pc EXCEPT ![r] = "list"]
          /\ nm' = [nm EXCEPT ![r] = None]
          /\ fd' = [fd EXCEPT ![r] = 0]
    /\ UNCHANGED <<bind, file, target, fresh, scan, quiet>>

RemovePiece(r) ==
    LET i == bind[nm[r]] IN
    /\ pc[r] = "piece"
    /\ i # 0
    /\ file[i] # None
    /\ file' = [file EXCEPT ![i] = None]
    /\ UNCHANGED <<bind, lock, target, fresh, pc, nm, fd, scan, quiet>>

RemoveEnd(r) ==
    LET i == bind[nm[r]] IN
    /\ pc[r] = "piece"
    /\ (i = 0 \/ file[i] = None)
    /\ bind' = [bind EXCEPT ![nm[r]] = 0]
    /\ lock' = Drop(r, fd[r])
    /\ pc' = [pc EXCEPT ![r] = "list"]
    /\ nm' = [nm EXCEPT ![r] = None]
    /\ fd' = [fd EXCEPT ![r] = 0]
    /\ UNCHANGED <<file, target, fresh, scan, quiet>>

\* ---- Outside events

Kill(p) ==
    /\ pc[p] \notin Over
    /\ pc' = [pc EXCEPT ![p] = "ended"]
    /\ lock' = [i \in Ids |-> IF lock[i] = p THEN None ELSE lock[i]]
    /\ nm' = [nm EXCEPT ![p] = None]
    /\ fd' = [fd EXCEPT ![p] = 0]
    /\ scan' = IF p \in Reclaimers THEN [scan EXCEPT ![p] = {}] ELSE scan
    /\ UNCHANGED <<bind, file, target, fresh, quiet>>

\* Every process is over; this step keeps TLC from calling it a deadlock.
Done ==
    /\ \A p \in Procs : pc[p] \in Over
    /\ UNCHANGED vars

Next ==
    \/ \E w \in Writers :
          \/ \E n \in Names : Mkdir(w, n)
          \/ WOpen(w) \/ WLock(w) \/ WCheck(w)
          \/ Fill(w) \/ Rename(w) \/ Remove(w) \/ Abandon(w)
    \/ \E r \in Reclaimers :
          \/ Start(r) \/ \E n \in Names : List(r, n)
          \/ Finish(r) \/ ROpen(r) \/ RLock(r) \/ RCheck(r)
          \/ RemovePiece(r) \/ RemoveEnd(r)
    \/ \E p \in Procs : Kill(p)
    \/ Done

\* Safety only: no fairness.
Spec == Init /\ [][Next]_vars

\* ---- Properties

TypeOK ==
    /\ bind \in [Names -> Ids \cup {0}]
    /\ lock \in [Ids -> Procs \cup {None}]
    /\ file \in [Ids -> Writers \cup {None}]
    /\ target \in Writers \cup {None}
    /\ fresh \in 1..(MaxId + 1)
    /\ pc \in [Procs -> WStates \cup RStates]
    /\ nm \in [Procs -> Names \cup {None}]
    /\ fd \in [Procs -> Ids \cup {0}]
    /\ scan \in [Reclaimers -> SUBSET Names]
    /\ quiet \in [Reclaimers -> BOOLEAN]

\* A writer past its Check has its name bound to its descriptor's identity
\* and holds that identity's lock; once filled, its file is there.
Live ==
    \A w \in Writers : pc[w] \in {"fill", "rename", "remove"} =>
        /\ fd[w] # 0
        /\ bind[nm[w]] = fd[w]
        /\ lock[fd[w]] = w
        /\ (pc[w] = "rename" => file[fd[w]] = w)

\* p holds the lock on the identity its name binds.
Holds(p) == bind[nm[p]] # 0 /\ lock[bind[nm[p]]] = p

\* Every removal step is taken by the holder of the lock on what it removes.
HolderStep ==
    /\ \A r \in Reclaimers : (RemovePiece(r) \/ RemoveEnd(r)) => Holds(r)
    /\ \A w \in Writers : (Remove(w) \/ Abandon(w)) => Holds(w)
Holder == [][HolderStep]_vars

\* The target changes only by a Rename of the renaming writer's own file
\* from the directory its name binds and its descriptor holds locked.
TargetStep ==
    /\ target' # target => \E w \in Writers : Rename(w)
    /\ \A w \in Writers : Rename(w) =>
          /\ bind[nm[w]] = fd[w]
          /\ lock[fd[w]] = w
          /\ file[fd[w]] = w
Target == [][TargetStep]_vars

\* A reclaimer that started once every writer had ended, ran with no other
\* reclaimer active and reached its end leaves no name bound. A concurrent
\* reclaimer killed mid-removal may leave one, for a later reclaimer. Held
\* as an invariant over the quiet history flag rather than a liveness
\* property: TLC checks it in the same search as the others, state by state,
\* where liveness needs fairness on every action and a search of the
\* behaviour graph, far slower on the same bounds.
Clean ==
    \A r \in Reclaimers : (pc[r] = "done" /\ quiet[r]) =>
        \A n \in Names : bind[n] = 0

=============================================================================
