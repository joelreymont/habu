---
title: "Keep the source cursor's writer private"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:10:52.852713+01:00"
---

Problem: LBUF:STORAGE-UNREAD (src/core/layout-buffer.f:386) is public, carries no read fact and writes the interpreter's input cursor to any address. Checked code can move the cursor forward, so a true 'parses: SKIP2 2' for a word that skips with it is rejected, and ': BAD s" 7 . cr" STR:DATA LBUF:STORAGE-UNREAD ;' makes the interpreter read memory past a literal as source. No consumer calls it; deftype.f:68 and structure-decl.f:1437 only move back to a token they just read. Acceptance: user code cannot call it (private section and the build strip), its two engine callers still work, and both programs above are rejected where they call it. Depends: none. Claim: unassigned.
