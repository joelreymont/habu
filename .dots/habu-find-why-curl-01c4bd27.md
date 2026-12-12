---
title: "Find why curl-test's UDP case once hung"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T21:12:14.675388+01:00"
---

Problem: one run of src/lib/net/curl-test.f in three (lane cookie-retry, 2026-12-13, its tree on 807463aa) hung in TEST-UDP-SOCKET after 'a UDP socket takes no dead-peer limit, so TFTP waits on its peer': it sat in QUIET-HEARD's TEST-WAIT:POLL, which has no limit and waits for the TFTP datagram or the transfer to settle; no CPU, killed at 600 s; no stack kept. master without that lane's change passed once. Acceptance: the cause found from a reproducer (the case run repeatedly, with a stack of the hung process) and fixed there, and a wait in a test with no limit given one that fails the case. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/udp-hang
