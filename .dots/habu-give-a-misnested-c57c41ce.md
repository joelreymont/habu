---
title: Give a misnested form the controls a browser does
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:02:01.354330+01:00"
---

Problem: libxml2's tree closes a form with its parent where a browser keeps it open, so HTML:FORM-REQUEST leaves out or adds controls in silence on a page such as <div><form></div><input></form>. Acceptance: the request equals a browser's on misnested pages, or fails with a named error. Depends: habu-fill-and-encode-2d8beda4. Claim: unassigned.
