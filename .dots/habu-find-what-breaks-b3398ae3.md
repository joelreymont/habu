---
title: Find what breaks a shared model connection
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:14:20.073392+01:00"
---

Problem: on 2026-12-10 prod1's Zen lost four HTTP/2 connections to the model provider under many parallel streams (10:42:52, 14:03:18, 14:03:52 and 14:04:56 UTC; 17, 33, 26 and 72 calls), one transfer ending in curl 56 and the rest in curl 55 with errno 0. With OpenSSL 3.5.5 and a newer libcurl than the system's, a peer that closes without a TLS close_notify, a fatal alert and a corrupt record all end the streams so; only libcurl's message tells them apart (CURL:CAUSE$, which the failure line holds since 6e692880). No fault of curl.f's was found under 20,400 local streams. Acceptance: the message of the next such break on prod1 is read: "unexpected eof while reading" is the peer's close and closes this; an alert or a bad record is traced to what wrote or damaged the record and fixed there. Depends: prod1 running a Zen built with 6e692880. Claim: unassigned.
