---
title: Judge MATCH option by the require check like result
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T15:41:18.960661+02:00"
---

Problem: since c821180ec31a (src/core/requires.f:610 CHECK-TYPE) a type named after MATCH needs its file required, and etch's land.f:714 `F64-TEXT:PARSE MATCH result` is refused with E-UNREQUIRED until it requires src/lib/adt/result.f; but etch's src/kicad_import.f:344 `NUM:BYTE-LEN MATCH option` (also :716, :783, :807) builds with no require of src/lib/adt/option.f, and nothing in requires.f (CALLABLE? :500, EDGE? :180, HOSTED? :311) explains why the two differ; both aliases are baked in bin/hb.map (option 9749, result 9767). Reproducer: etch .jj-ws.noindex/port-habu at b0eec8aafa73 on Habu fc6776cdd03f, `cd ~/.local/lib/habu && bin/hb --load tools/hb-build.f -- --repl <etch>/etch.f -o <out>` exits 0; dropping `require src/lib/adt/result.f` from src/land.f:24 makes it exit 70. Acceptance: the cause is named, and option and result are judged by one rule (either both need the require or the rule that exempts one is stated in requires.f and docs). Depends: none. Claim: unassigned.
