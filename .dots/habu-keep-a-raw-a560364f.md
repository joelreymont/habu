---
title: "Keep a raw cell's value from posing as a bool"
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T11:21:28.910382+01:00"
---

Problem: a raw cell's fetched value passes as bool, so a flag need not be 0 or -1: with `variable V : Z ( -- bool ) V @ ;`, 2 in V then `and` with 1 in V answers false though both are true, and 5 in V gives 5 from bool>n. Counted 2027-01-02 over the engine builds, src, test, tools, Tender, Zen, Maki and Ondo: 1,097 places in 503 cells pass one; 527 are `if`, `while` or `until` and 383 TTRUE, TFALSE or ASSERT, which only ask whether it is 0 and answer right; 143 are `and` or `or` and 44 a declared output or local, where a wrong answer can come. Acceptance: a raw value is rejected where its bits are used as a flag's (`and`, `or`, `xor`, an output or a local declared bool) and still passes where only zero or not is asked; docs/forth.md's `F @ if` certifies stays true; the places are counted again, each consumer's fixed on its main before an install that rejects them. Depends: habu-an-i64-reaches-d5f2806b. Claim: unassigned.
