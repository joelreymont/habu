---
title: Keep the SPARQL corpus and its measuring in the repository
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:49:58.158691+01:00"
---

Problem: the corpus SPARQL compiler changes are judged by (about 700 statements in /tmp/carl-uf9/q and /tmp/carl-unre/q, the store mappings such as /tmp/carl-uf9/nh-store.json, the uf10 fixture's setup in /tmp/carl-uf9/setup.sh) and the scripts that compile and measure it (comp.sh, tosql.py, xs.sh, meas.sh, deep.sh, sub.sh, plan.sh) live only in spark's /tmp, which boot empties; the scripts are bash and Python, kept and run again. The guard against plans whose subplan walk doubles per level lived in briefs, not the tool: mwalk4's OB-20, of a family no list named, ran past its timeout on zen-test. Acceptance: the corpus, its stores and the fixture's setup are in a repository; one Habu tool compiles the corpus with a given tree and measures rows read (index entries included), answers and time on the fixture, and sends no statement nesting more than 8 EXISTS unless its family's depth-4 and depth-8 plans show no SubPlan referenced more often as depth grows; the /tmp scripts are retired. Depends: none.
