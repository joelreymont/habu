---
title: "Prove M's post in the lost-wake model tests"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T17:18:53.868956+01:00"
---

Problem: src/lib/net/model-test.f GATE-WAIT lands call 1 inside M's callback and drains the hints already posted (GATE-DRAIN), but CURL stores a reply's answer before it posts the owner's wake (src/lib/net/curl.f STREAM-DELIVER, REQUEST-RESPONSE atomic! then TASK:WAKE), so call 1 can land before its wake is posted; that late wake then wakes the round's park, and TIER-LOST-WAKE, REST-LOST-WAKE and START-LOST-WAKE pass without M's post. Acceptance: each test's park returns at once only through M's post: with M's post removed (a scratch copy), each fails on every run, including with a forced delay between the answer's store and its wake. Depends: none. Claim: unassigned.
