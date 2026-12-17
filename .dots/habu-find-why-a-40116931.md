---
title: "Start a missing path's walk at its verified root"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T09:27:56.850255+01:00"
---Problem: one Zen load makes 31746 readlinkat calls, all from libc realpath while resolving require paths (/tmp/jb-readlink); 27% come from CANON-PREFIX re-walking every prefix of an already verified root for each missing candidate (f(f+1)/2 readlinkat at depth f). Joel 2026-12-17 (interview): a repeated require spelling is resolved afresh every time ("Always ask afresh"), so the 59% that re-resolve an earlier require's spelling stay. Acceptance: the design /tmp/jerry-bugs/readlink-design-result.md (W1) built: a missing candidate's walk starts at its root when the OS canon answers the root itself; every require resolves to the same file and every rejection and message is unchanged; the Zen load's readlinkat falls by about 3,400; include.f's comment beside CANDIDATE says each require asks the canon afresh and names the test that checks it. Depends: none.
