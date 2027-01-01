---
title: Correct PDF comments the code outgrew
status: open
priority: 3
issue-type: task
created-at: "2027-01-01T13:07:27.456942+01:00"
---

Problem: src/lib/pdf.f:221 says compressed cross references 'follow', and :604 that INDEX reads a classic index: it reads streams and hybrids too. src/lib/pdf-text.f:507 says external graphics states and Forms are reported as unsupported until resolved: both are resolved above it. src/lib/pdf-text.f:540 promises text-only clients a page's text, and TEXT-EACH throws at an image. src/lib/pdf-font.f:696 says that geometry follows a nonsymbolic TrueType font's cmap: symbolic, Type1 and CFF fonts are read. Acceptance: each says what its code does, or is deleted where the code says it. Depends: none. Claim: unassigned.
