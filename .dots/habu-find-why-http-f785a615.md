---
title: "Make http's starved-connection case fail the start on purpose"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:24:39.532770+01:00"
---

Problem: src/lib/net/http-test.f STARVED-CONNECTION-CASE (near :4960-5000, LIMITED-PEER) sets the address-space limit to mapped bytes + 512 KiB and waits with no deadline for the server to close a peer whose connection could not start; nothing makes the start need new memory: on master the listener's start maps 1 MiB (likely ARENA-OPEN's connection span), gets ENOMEM and the case passes, while c3da80e8's start reused a pooled stack and a cached thread stack (23,680 bytes mapped), served the connection, and the case waited forever (4 of 4 runs under load; neubau /tmp/jb-httphang: hang-c*-1.txt, strace-m.txt, strace-c.txt). The case hangs or passes by allocator chance (531c1806 and acc068fc changed it). The stale 'and no thread but the main one' line pointed at STOP-MANY-CASE, which finishes. Acceptance: the case makes the start fail by construction (what it starves is shown empty before the wait, so a pool that still holds memory fails the case at once instead of hanging), it passes on master and fails loudly, never waits, on an engine whose start reuses memory; a label printed before its wait. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-starved.
