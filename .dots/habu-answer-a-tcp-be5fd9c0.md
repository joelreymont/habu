---
title: "Answer a TCP connection's local port"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:23:30.076548+01:00"
---

swai proxyfix lane (2026-12-20): TCP4:LOCAL takes only a listener, so swai's loopback-stub.f LOCAL-PORT casts a connection's fd (CONNECTION>N then >LISTENER) to learn its local port. Add LOCAL for a connection (getsockname), beside the listener's.
