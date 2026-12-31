---
title: Read an HTML page in pieces
status: open
priority: 2
issue-type: task
blocks:
  - habu-decode-a-text-93aa00fc
created-at: "2026-12-31T13:58:37.109902+01:00"
---

Problem: src/lib/html.f OPEN takes a page's bytes whole and has libxml2 build the whole tree: a 23.3 MB table adds 530 MB, and Zen (src/document/html.f:388) walks that tree only for its elements, attributes and text. libxml2's push parser also keeps every byte it is given unless its consumed input is dropped. Acceptance: a program gives a page in pieces cut anywhere and gets each element's start, text and end in document order with the names, attributes and text OPEN's tree has, in the encoding OPEN settles on, told to give the page again where a late meta element changes it; twice the page takes about the same memory; drawn pages and cuts show it equal to a walk of OPEN's tree. Depends: habu-decode-a-text-93aa00fc. Claim: unassigned.
