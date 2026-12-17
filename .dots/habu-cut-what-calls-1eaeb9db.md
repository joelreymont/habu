---
title: Cut what calls cost the engine
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T08:55:03.058361+01:00"
---

Problem: on the Zen load (master af176e46, 12687M instructions) calls cost 3.17G instructions, 25%: frame setup and return 2.07G, the caller's bl, moves, spills and reloads 1.10G, rebuilt addresses 55M; the 916 called words whose body is at most 12 instructions cost 1.057G (8.3%) in call overhead, 434M of it words of a few steps plus one call; none of the top 10 is a copy word because it calls a word that is not copied (a defer, a loop, a branch), and copy words ending in a compare their caller does not branch on (ISVAR 21.4M, ISROW, HALF-FREE?) stay calls; `abs` is called as a primitive (census /tmp/jb-callcost/out, top40.tsv). Acceptance: a design, from the code and the census, of how tier 0 cuts call overhead (copying bodies that hold a call or end in an unbranched compare, tail calls, cheaper frames, lowering primitives inline, or others), with each part's expected saving and the evidence that would show it wrong; then its lanes. Depends: none.
