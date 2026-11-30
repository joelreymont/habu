---
title: Keep a 4,061-key SPARQL compile within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T20:25:31.641289+01:00"
---

Problem: a 16,381-character query PREFIX :<u:>SELECT*{?s ?p ?o FILTER(?p IN(:a,:b,...))} naming 4,061 constants, with a key set listing them as a host following sparql.f's contract sends, maps 1,310,720 B: the key set read (src/lib/sparql/store.f READ-CONSTANT, PLACE-MEMBERS, MAP-FOR) costs about 240 B a member at peak and the IN list's parse and emit 655,360 B. emit-test's 2,000-member family never builds this worst case. Acceptance: emit-test compiles the worst case a 16,384-character query can name, keyed, within 1 MiB. Depends: habu-grow-arena-chunks-95c197c2, habu-leave-a-parsed-d25b6f28, habu-release-a-sparql-f40d0836, habu-free-the-sparql-5bd460f5, habu-read-a-sparql-2429492d. Claim: unassigned.
