---
title: Say whether a host name exists
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T15:02:01.148547+01:00"
---

Problem: a program cannot tell a host name that does not exist from a resolver that failed: curl's code 6 covers both and HTTPC keeps getaddrinfo's code to itself, so Tender cannot refuse a mistyped address as it is added. Acceptance: one public word answers found, absent or unknown for a name, tested without a network but for localhost. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/add-host-habu.
