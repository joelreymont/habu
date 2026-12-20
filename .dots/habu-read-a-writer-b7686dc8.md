---
title: "Read a writer's own pages past its map's cap from the map"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T21:51:47.066831+01:00"
---

Problem: a body page a transaction wrote past its map's cap (EXTENT-CAP, 2 x COMMITTED-END at the map's making; REACH grows it only for committed ids) fails OWN? (src/lib/db.f, OWN?) and is read and checksummed sealed on every read; generated BODY-PAGE's one-page tag (BODY-IN offset 24) spares only a repeat in a row: a 200-body transaction on a new store made 386 sealed reads and 862 tag hits (reproducer /tmp/carl-bodyin/bulk/bulk.f; census /tmp/carl-bodyin). On Linux and macOS no other case reaches the tag; no db test covers it. Acceptance: first a measurement on a Zen import into a fresh store (server.f IMPORT-VERB) of sealed BODY-PAGE and READ-PAGE reads past COMMITTED-END; if material, every page a transaction wrote is read from the map (OWN? grows the map to cover it), BODY-PAGE's tag and its clears are deleted with lean-habu's render and proofs, and a db test shows a past-cap transaction reads its own pages with no sealed read. Depends: none. Claim: unassigned.
