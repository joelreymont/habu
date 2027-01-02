---
title: "Parse a SPARQL query's IRIs in time and memory in line with its length"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T13:11:34.600428+01:00"
closed-at: "2027-01-02T14:28:29.030759+01:00"
---

Problem: four shapes of query parse in time or memory that grows faster than their length, each needing a base or IRI of thousands of bytes (src/lib/sparql/). `../x` on a base with one very long segment: PATH-DIRECTORY (iri.f) scans the segment back for each reference, 429 M instructions at 5,000 references. Many BASEs, each with a PREFIX used on it: a chain is walked twice, 3.45 G and 54 MB at 5,000 (183 KB), as each prefix's text past the root is as long as its place in the chain; siblings cost 1.0 G. Many prefixes on a long relative BASE that another BASE follows (`BASE <http://h/> BASE <LONG/> PREFIX p0: <i/> … BASE <http://o/>`): 110 MB and 595 M instructions for 143 KB, as WHOLE-BASE makes only the last base whole and REHEAD (terms.f) copies LONG into each prefix's text; with the long base last it is 1.1 MB. One long IRI as both a PREFIX and a BASE, each term written both ways: terms on two head nodes compare the whole head (SAME-TEXT?, terms.f), 110 M, 15.7 times the cost at 500. Acceptance: each of the four parses in time and memory in line with its length, siblings `BASE <../b/>` staying as they are in memory, held by a case of ROOM in syntax-test.f. Depends: none. Claim: unassigned.
