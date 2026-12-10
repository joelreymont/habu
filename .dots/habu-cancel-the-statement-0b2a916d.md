---
title: Cancel the statement pending when CANCEL finds its record busy
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:55:08.571650+01:00"
---

Problem: src/lib/pg.f CANCEL (:2237 documents that it holds until the pending statement ends) returns at once when CANCEL-TRY finds the record BUSY (:977, through CANCEL-TAKE :2244): while the busy holder is a CANCEL in its finally whose statement ended, or a stale CANCEL that won the take by address reuse, the cancel of the owner's new statement is dropped (norbert's review of spec/PgCancel.tla, 2026-12-10). Acceptance: a CANCEL on a busy record still stops the statement pending at its call, or waits within its deadline until that statement ends, as its documentation says; spec/PgCancel.tla models it and TLC passes on norbert's yes; a pg test that fails without the change. Depends: the PgCancel model check of rstnpkqk landing first. Claim: unassigned.
