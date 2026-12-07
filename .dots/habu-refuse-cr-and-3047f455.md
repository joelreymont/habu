---
title: Reject CR and LF in HTTP response header names and values
status: open
priority: 2
issue-type: task
created-at: "2026-10-31T16:41:40.641348+02:00"
---

Problem: HTTP:HEADER! (src/lib/net/http-response.f:243) appends the name and the value to the response head unchecked (HDR+, :33), so a CR or LF in a value adds header lines or ends the head early, and whoever controls part of a value can forge headers or a body. The client side has the rule: src/lib/net/curl.f:541 ONE-LINE throws E-OPERAND. Acceptance: HEADER! throws E-OPERAND for a CR or LF in the value, and for a name that is empty or holds a byte outside RFC 9110's token characters, before it writes anything, so the response can still be answered; every caller passes names and values that meet the rule or handles the throw (src/lib/net/http-static.f:330, :331 and :353, http-response.f:275 and :317, and any other `rg` finds); src/lib/net/http-test.f holds a CR, an LF, a bad name and an accepted header, and shows that a rejected one leaves the head unchanged. Depends: none. Claim: unassigned.
