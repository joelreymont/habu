---
title: Run the serial and XMODEM cases in the suite
status: open
priority: 2
issue-type: task
created-at: "2026-11-22T16:59:16.718214+01:00"
---

Problem: test/serial.py, test/xmodem.py and test/serial-xmodem.py run in no suite, so serial.py kept expectations that later changes made stale. serial-xmodem.py also fails on a loaded host (14 of 40 runs of receive-checksum-fallback at load 50): its peers answer within 25 ms windows and allow no repeated NAK, and some cases bound the elapsed time. Acceptance: their cases are Habu tests in the suite, each side over a pseudoterminal in one process as src/lib/serial-test.f has it, and the scripts are gone; no case depends on how soon a side wakes or bounds the elapsed time; the XMODEM peer's frames are built without the library. Depends: none. Claim: unassigned.
