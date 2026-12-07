---
title: Let a server take a longer request head
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.531442+01:00"
---

Problem: Habu's HTTP server rejects any request head over HEAD-CAP (7 KiB, src/lib/net/http-arena.f:50) with 431, fixed for every server, and HTTP:config has no member to change it. sapd's test stand-in for SAP (mark, ~/Work/SAP test/serve-test.f) must accept SAP's request lines of up to 64512 bytes (SAP:PATH-CAP, src/sap.f:71) to test reads split into several requests. Reproducer (neubau): /tmp/mark-habu-head/request.md. Acceptance: a server started with a larger head limit answers a 64 KiB request line 200; the default and every other server stay at today's limit and still answer 431 past it. Depends: none. Claim: unassigned.
