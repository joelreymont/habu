---
title: "Meet a walk step's sequence alternative at its start"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:13:50.602003+01:00"
---

Problem: in a probed walk's steps level, an alternative whose arm is a sequence (`?m (^<urn:a>/(<urn:b>|^<urn:c>/<urn:c>))+ ?z` and `?m (^<urn:a>/(^<urn:b>/<urn:b>|^<urn:a>/<urn:a>))+ ?z` from three VALUES starts, /tmp/carl-pal/root/test/sparql/corpus/p7.rq and p8.rq) binds the step's start through the arm's first item, an inner source union, and the arm relation has no LATE-COLUMNS, so LATE-MET? (src/lib/sparql/emit-union.f, IN-ARMS?) is false and GROUP-UNION-STEP joins the arm outside the union: each row's probe reads the arm's tables whole (p7 plain 55,187,608 rows; p7 grown and p8 past 60 s, where u7 and u8, the alternative distributed, read 81,416 and 272,016). Acceptance: p7 and p8 each read no more than 1.1 x u7's and u8's rows on the plain and grown fixtures (/tmp/carl-pal2/mkdb.sh), sorted answers equal; corpus SQL unchanged elsewhere. Depends: none.
