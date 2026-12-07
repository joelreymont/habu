---
title: Run the Python peer tests in the suite
status: open
priority: 2
issue-type: task
created-at: "2026-11-22T16:59:16.718214+01:00"
---

Problem: test/serial.py, test/xmodem.py and test/serial-xmodem.py run in no suite (test/gate-*-cases.f names none), so serial.py kept five expectations that 890f82e8 and 6168148 made stale. serial-xmodem.py also fails on a loaded host: its Python peers answer within 25 ms waits and allow no repeated NAK, and some cases bound the elapsed time, so a peer that wakes late fails the case (14 of 40 runs of receive-checksum-fallback at load 50). Acceptance: a suite runs the three with the candidate engine and fails when any fails; no case depends on how soon a peer wakes (peers accept a repeated request, the program under test waits on windows no scheduler delay reaches, no elapsed-time ceiling); the full suite passes. Depends: none. Claim: unassigned.
