------------------------------- MODULE Reaper --------------------------------
\* A reaper's lifeline (src/lib/process-reaper.f): one parent P, the program
\* that started the reaper R (PROCESS:REAPER-START) and holds the write end
\* of R's pipe; one child C that P spawns REAPED; one grandchild G that C
\* forks into the group. R reads its pipe until end of file (REAPER-ENTRY),
\* which comes once no process holds the write end, then kills every process
\* in its group, each with its tree (PROC-TREE:KILL-PEERS), and exits. P
\* gives its end up by REAPER-STOP or by dying, SIGKILL included: the kernel
\* closes a dead process's descriptors.
\*
\* On Linux the spawn is clone(CLONE_VM | CLONE_VFORK | SIGCHLD) with no
\* CLONE_FILES (LINUX-CLONE-VFORK src/habu/habu1.f:585, the clone's
\* LINUX-CLONE-VFORK src/habu/habu1.f:636; on x86-64
\* CLONE-VFORK src/os/linux-x86-64/rows.f:483), so C starts with a copy of
\* P's descriptor table, the write end included. C then calls setpgid into
\* R's group (NR-SETPGID src/habu/habu1.f:702; on x86-64
\* NR-SETPGID src/os/linux-x86-64/rows.f:581) and, just before its exec,
\* closes every descriptor it does not place, the write end among them
\* (NR-CLOSE-RANGE src/habu/habu1.f:732; on x86-64
\* NR-CLOSE-RANGE src/os/linux-x86-64/rows.f:611). On macOS posix_spawn
\* with POSIX_SPAWN_SETPGROUP and POSIX_SPAWN_CLOEXEC_DEFAULT
\* (POSIX-SPAWN-SETPGROUP src/habu/habu1.f:1401) makes C in R's group,
\* exec'd, holding no write end: one step.
\*
\* Walk is the reaper's whole walk as one step; spec/ProcTree.tla models
\* KILL-TREE's freeze of a tree, without the group the walk starts from or a
\* member's death.
\* Left out: R's own start; R killed or stopped, as by a signal a member
\* sends its own group, or exiting non-zero; a child P forks without exec
\* (PROC-FORK), which holds a copy of the write end until it exits or execs;
\* P's other spawns, each holding one from its clone to its exec; a walk cut
\* off (Yama ptrace_scope); and Windows, where the reaper is a kill-on-close
\* job.

\* Fused: TRUE for macOS, where Clone, Join and Exec are one step. Mutant:
\* "none" in the code; each other value is a mutant (see Reaper-*.cfg):
\* "nocopy", a Clone that copies no write end into C; "leak", an Exec that
\* keeps C's copy; "readfail", a DRAIN that takes a failed read for end of
\* file; "notree", a walk that does not follow C's tree.
CONSTANTS Fused, Mutant

ASSUME Fused \in BOOLEAN
ASSUME Mutant \in {"none", "nocopy", "leak", "readfail", "notree"}

\* parent: P's life. stopped: P ran REAPER-STOP. writers: the holders of
\* the write end. r: R's phase. c: C's, "exited" unreaped, "left" after
\* setsid. g: G's, "group" in R's group, "left" after setsid. orphan: C
\* ended or left R's group while G lived, so G's parent is outside the tree.
VARIABLES parent, stopped, writers, r, c, g, orphan

vars == <<parent, stopped, writers, r, c, g, orphan>>

\* C in R's group, which the walk reaches.
Member == {"joined", "running"}

TypeOK ==
    /\ parent \in {"live", "dead"}
    /\ stopped \in BOOLEAN
    /\ writers \subseteq {"P", "C"}
    /\ r \in {"waiting", "walking", "done"}
    /\ c \in {"none", "cloned", "joined", "running", "left", "exited",
              "reaped", "killed"}
    /\ g \in {"none", "group", "left", "exited", "killed"}
    /\ orphan \in BOOLEAN

Init ==
    /\ parent = "live"
    /\ stopped = FALSE
    /\ writers = {"P"}
    /\ r = "waiting"
    /\ c = "none"
    /\ g = "none"
    /\ orphan = FALSE

\* P spawns C REAPED. On Linux C starts with P's descriptors; on macOS it
\* starts exec'd in R's group.
Clone ==
    /\ parent = "live" /\ ~stopped /\ c = "none"
    /\ IF Fused
          THEN c' = "running" /\ UNCHANGED writers
          ELSE /\ c' = "cloned"
               /\ writers' = IF Mutant = "nocopy" THEN writers
                             ELSE writers \cup {"C"}
    /\ UNCHANGED <<parent, stopped, r, g, orphan>>

\* C's setpgid into R's group.
Join ==
    /\ c = "cloned" /\ c' = "joined"
    /\ UNCHANGED <<parent, stopped, writers, r, g, orphan>>

\* C closes its copy of the write end just before its exec; a step after the
\* close that fails, the exec included, ends C as ChildExit does.
Exec ==
    /\ c = "joined" /\ c' = "running"
    /\ writers' = IF Mutant = "leak" THEN writers ELSE writers \ {"C"}
    /\ UNCHANGED <<parent, stopped, r, g, orphan>>

\* A step before the close that fails, setpgid or close_range included: C
\* exits, its copy closed.
FailBeforeExec ==
    /\ c \in {"cloned", "joined"} /\ c' = "exited"
    /\ writers' = writers \ {"C"}
    /\ UNCHANGED <<parent, stopped, r, g, orphan>>

Fork ==
    /\ c = "running" /\ g = "none" /\ g' = "group"
    /\ UNCHANGED <<parent, stopped, writers, r, c, orphan>>

\* G calls setsid and leaves R's group.
Leave ==
    /\ g = "group" /\ g' = "left"
    /\ UNCHANGED <<parent, stopped, writers, r, c, orphan>>

\* C calls setsid and leaves R's group.
CLeave ==
    /\ c = "running" /\ c' = "left"
    /\ orphan' = (g \in {"group", "left"})
    /\ UNCHANGED <<parent, stopped, writers, r, g>>

\* C's exit closes any copy of the write end it still holds.
ChildExit ==
    /\ c \in {"running", "left"} /\ c' = "exited"
    /\ orphan' = (orphan \/ g \in {"group", "left"})
    /\ writers' = writers \ {"C"}
    /\ UNCHANGED <<parent, stopped, r, g>>

GrandExit ==
    /\ g \in {"group", "left"} /\ g' = "exited"
    /\ UNCHANGED <<parent, stopped, writers, r, c, orphan>>

Reap ==
    /\ parent = "live" /\ c = "exited" /\ c' = "reaped"
    /\ UNCHANGED <<parent, stopped, writers, r, g, orphan>>

\* REAPER-STOP closes P's end at any step: the gate pool stops while C runs,
\* after its end pipe closes or a step throws (ended test/gate-pool.f:539,
\* GT-POOL-REAPER-END test/gate-pool.f:600-618). Its wait for R is Ends.
Stop ==
    /\ parent = "live" /\ ~stopped
    /\ stopped' = TRUE
    /\ writers' = writers \ {"P"}
    /\ UNCHANGED <<parent, r, c, g, orphan>>

\* P dies by any means; init, or the subreaper C is handed to, reaps an
\* exited C.
Die ==
    /\ parent = "live" /\ parent' = "dead"
    /\ writers' = writers \ {"P"}
    /\ c' = IF c = "exited" THEN "reaped" ELSE c
    /\ UNCHANGED <<stopped, r, g, orphan>>

\* DRAIN reads end of file. A read fails at no other time: every handler
\* the engine installs restarts read (BPOLL src/habu/habu1.f:888).
Eof ==
    /\ r = "waiting" /\ (writers = {} \/ Mutant = "readfail")
    /\ r' = "walking"
    /\ UNCHANGED <<parent, stopped, writers, c, g, orphan>>

\* KILL-PEERS: C if it is in the group; G if it is in the group, or if it
\* left while its parent C is still a member, reached through C's tree.
Walk ==
    /\ r = "walking" /\ r' = "done"
    /\ c' = IF c \in Member THEN "killed" ELSE c
    /\ g' = IF g = "group" \/ (g = "left" /\ c \in Member /\ Mutant # "notree")
               THEN "killed" ELSE g
    /\ UNCHANGED <<parent, stopped, writers, orphan>>

\* R has exited and P is gone: nothing more happens.
Done ==
    /\ parent = "dead" /\ r = "done"
    /\ UNCHANGED vars

Next ==
    \/ Clone \/ Join \/ Exec \/ FailBeforeExec \/ Fork \/ Leave \/ CLeave
    \/ ChildExit \/ GrandExit \/ Reap \/ Stop \/ Die \/ Eof \/ Walk
    \/ Done

\* C's way to its exec or exit and R's steps are weakly fair; R blocks
\* SIGHUP (BLOCK-HUP src/lib/process-reaper.f:82) and the stop signals
\* (BLOCK-STOPS src/lib/process-reaper.f:87), so nothing holds it. P, G
\* and C's own life owe nothing. An exec, or a member asleep uninterruptibly
\* (asleep src/lib/process-tree.f:926), that never returns holds R.
Fairness ==
    /\ WF_vars(Exec) /\ WF_vars(FailBeforeExec)
    /\ WF_vars(Eof) /\ WF_vars(Walk)

Spec == Init /\ [][Next]_vars /\ Fairness

\* R walks only once P has given its end up.
Early == r # "waiting" => parent = "dead" \/ stopped

\* R never walks while C may still join its group.
NoLateJoin == r # "waiting" => c # "cloned"

\* Once R is done, C is not in or on its way into the group, and G has
\* ended, been killed, or left with its parent C outside the tree.
Reach ==
    r = "done" =>
        /\ c \notin {"cloned", "joined", "running"}
        /\ \/ g \in {"none", "exited", "killed"}
           \/ g = "left" /\ orphan

\* A dead or stopped P leads to R done, so REAPER-STOP's wait ends.
Ends == (parent = "dead" \/ stopped) ~> r = "done"

==============================================================================
