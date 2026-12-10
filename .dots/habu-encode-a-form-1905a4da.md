---
title: "Encode a form in its page's encoding"
status: open
priority: 3
issue-type: task
created-at: "2026-12-10T15:02:01.372403+01:00"
---

Problem: HTML:FORM-REQUEST writes UTF-8 whatever the page's encoding, where a browser writes the page's, so a search on a windows-1250 page finds nothing; HTML:document keeps no encoding and ENCODING has no encoder. Acceptance: the body equals a browser's on a page in a legacy encoding, or the word fails with a named error where a value is not ASCII. Depends: habu-fill-and-encode-2d8beda4. Claim: unassigned.
