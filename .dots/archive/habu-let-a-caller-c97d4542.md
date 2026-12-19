---
title: Let a caller stop a curl transfer at its headers
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:15:01.158587+01:00"
closed-at: "2026-12-19T22:48:42.082851+01:00"
close-reason: "CURL:HEADER-GATE! and CURL:GATED? with loopback tests (refused 503 at head, passed on the refused handle, thrown gate rethrown, RESET, gated START/STREAM-START), header and docs"
---

Problem: CURL:PERFORM reads a reply's whole body before returning, and its header callback can never end the transfer, so a caller cannot refuse a body from the status and headers alone, as .NET's HttpCompletionOption.ResponseHeadersRead lets SWAI's F# GanttAttachmentClient.Read do (swai dot SWAI-judge-a-gantt-efb82186: a 503 whose body never arrives waits out the deadline). Settled (stuart, 2026-12-19, long-term rule): CURL:HEADER-GATE! ( handle [ ^x CURL:http-status str -- bool ] ^x -- status ) sets a gate for the handle's later PERFORMs, cleared by RESET; at the empty line ending the reply's final header block (1xx blocks skipped) the gate gets the status and the block on PERFORM's task; false ends the transfer before any body byte (CURL_WRITEFUNC_ERROR), and PERFORM answers its usual response with the real status and an empty body; CURL:GATED? ( handle -- bool ) tells a gated stop apart; HEADERS and the idle readers work after it; START and STREAM-START on a gated handle throw E-STATE. Acceptance: the words, loopback tests, the header and docs.
