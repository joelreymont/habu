---
title: "Keep a twice-signalled gate root's writers inside it"
status: active
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:24.569905+01:00"
---

Problem: in the master suite run at 59f16614 (evidence /tmp/jerry-kai/gatesig/evidence.txt), test/gate-signal-test.f's 'SIGTERM twice' case left a cat (spawned under the root with GATE_SIGNAL_FIFO and GATE_SIGNAL_LIFE) orphaned to systemd in its own group, holding the FIFO's write end after the root ended: one of the escapes the test exists to catch (its failure modes 1, 2 and 4). A second way to the same failure (full suite at 7538811a, load 114-222 on 20 cores, evidence /tmp/stuart/gate-sig/): the check 'signal: no writer outlived the root' found three `mkdir -p` writers under the suite's scratch still alive in state D, and the root logged 'proc-tree: wait for the killed tree ... cut off at 2000 ms, a member still to end'; alone the suite passed. Acceptance: the cause is named from a reproducer, fixed where it lies, and the case passes repeatedly under a loaded host. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/gate-fix.
