---
title: Pass curl-http on every libcurl the hosts run
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:01:48.425202+01:00"
---

Problem: test curl-http fails 10 asserts on neubau (system libcurl 8.23.0) and passes on spark (libcurl 8.5.0); for example a status block whose header X-Fold is folded over three lines comes back joined into one (/tmp/carl-qual9/curl-nb.txt; Habu master 3d035a69). libcurl-impersonate is the same file on both. Which of the 10 asserts each libcurl change causes is not yet shown. Acceptance: each failure's cause is shown; what Habu's curl words give a caller is the same on both libcurl versions, or the test asserts only what Habu promises; curl-http passes on spark and neubau. Depends: none. Claim: unassigned.
