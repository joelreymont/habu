---
title: "Read a transaction's own pages without the body tag"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T21:51:47.066831+01:00"
---

Problem: generated BODY-PAGE keeps a one-page tag at BODY-IN offset 24, which ADMIT-ROOT, INITIAL-ROOT and TX-BEGIN clear. Since OWN? grows the map to cover a transaction's own pages (src/lib/db.f OWN?), no read on Linux or macOS reaches the tag: a Zen import into a fresh store made 0 tag hits where it made 208,667. On Windows OWN? answers false, since an extent there stops at COMMITTED-END, so a transaction's own pages are read and checked on every read and the tag spares only a repeat in a row. Acceptance: BODY-PAGE reads a transaction's own pages without checking them again on every target, and keeps no state no target uses: the tag and its clears deleted with lean-habu's render and proofs once Windows no longer needs it. Depends: habu-check-the-store-aa6068df. Claim: unassigned.
