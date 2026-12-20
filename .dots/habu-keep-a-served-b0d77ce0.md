---
title: "Keep a served-store token from a process squatting the Zen's port"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:48:56.488238+01:00"
---

Problem (Maki's store-move review, 2026-12-21, finding 9): the served store's route is plaintext loopback HTTP and its scope comes from the metadata the listener states; while the Zen is down, any local process that binds its port receives the client's metadata GET, picks the scope, and is sent a bearer token in the upgrade, good for the client's whole store and any resource the app holds application permissions on (Maki restarts every 5 s while the Zen is down). Matters before prod1, a host of several services. Acceptance: the client authenticates the server before it sends a token (a unix-domain route with peer credentials, or TLS on the loopback route, or a pinned server identity), designed with Zen's owner; a test with a squatting listener that receives no token. Depends: a design (Habu DB client, Zen's route). Claim: unassigned.
