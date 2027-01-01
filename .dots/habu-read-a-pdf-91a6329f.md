---
title: Read a PDF font whose cmap or encoding is unusual
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T18:25:36.238846+01:00"
---

Problem: PDF-RENDER ends a page with E-STREAM-FORM for three embedded fonts poppler draws: a symbolic TrueType font with neither a (3,0) nor a (1,0) cmap, a nonsymbolic one with only (3,0) (both end in PDF-FONT's EMBEDDED-GIDS at MAPPED?), and a CFF font with no Encoding whose file gives FreeType no Adobe charmap (BUILTIN-GIDS; Cantarell shows it). Acceptance: each draws the glyphs poppler draws; a font no rule reads still says so. Depends: none. Claim: unassigned.
