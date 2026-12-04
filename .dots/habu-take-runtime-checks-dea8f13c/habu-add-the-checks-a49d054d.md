---
title: Add the --checks build option
status: open
priority: 2
issue-type: task
created-at: "2026-11-13T10:51:44.249950+02:00"
---

Problem: AGENTS.md (Changes) allows code instrumented with bounds and other checks on demand. Joel named the option --checks and shelved it on 2026-11-13; meanwhile the lanes under habu-take-runtime-checks-dea8f13c delete those checks from default code and disable their tests with `off until dot` and this dot's id. Acceptance: tools/hb-build.f --checks builds an engine or a program whose code carries the deleted checks again (buffer index bounds, tag on fetch, MATCH fall-through, zero divisor, 0 throw, Wasm load address, library preconditions, task and AIO ownership, the linker's own state), restored from those commits; definers and library code test the choice through HB-CHECKS?, and T0 folds `HB-CHECKS? if ... then` so default code carries nothing; checked objects never share a directory with default ones, so a warm build still equals a cold one; the disabled tests run on a --checks engine. On Wasm run clears the fault kind, a fault a run catches leaves none recorded and a finally keeps its body's kind and address, so a later trap never names an earlier fault. Depends: none. Claim: unassigned.

Acceptance case 2026-11-13 (from the NFETCH-CHECK test cleanup): the disabled cases have no callers even inside their `false [if]` blocks: test/program-diagnostics-test.f BAD-TAGS (~102) is called by nothing, and test/file-objects.f PART-CASE (~835) is missing from the case list (~1775-1781). Turning the blocks on must also call both. The fixture test/fixtures/file-objects/part-main.f no longer holds a part: rename it for what it is, a linked program that fetches an out-of-domain tag.

Acceptance case 2026-11-13 (jerry; from habu-drop-the-zero-15fc76ff): the checker rejects a literal 0 divisor of `/`, `mod` or `/mod` (E-DIV-ZERO) and a literal `0 throw` (E-THROW-ZERO) in every build, so --checks restores the run-time zero test for computed divisors only; a switched-off case that divides or throws by a literal 0 (test/wasm/numeric-rows.f N02-DIV-ZERO, test/wasm/hb-build.f throw-zero.f and CATCH-ZERO+, test/wasm/kernel.f ZERO-DIVISOR) passes its 0 computed when turned on.

Acceptance case 2026-11-13 (from the dot-citation recheck): test/wasm/hb-build.f THROW-ZERO-CASE (:567) and CATCH-ZERO+ (:575) also expect the code ENGINE-ERROR:THROW-ZERO (109), which no longer exists, and nothing calls either.

Acceptance case (from the C4 storage lane): --checks restores src/core/dynamic-storage.f's size test, which CELL-CEIL held before C4, and adds one for RESERVE's `count width *`, which wraps unchecked (a count near the cell's maximum reserves too little).

Acceptance case (C4 code 7121): code 7121 no longer exists; the switched-off rows test/dynamic-buffer.f BOUNDS-ROWS BAD-SIZE and BAD-OVERFLOW (~161-162) expect it, so the restored size test names its own code and those rows expect that.

Acceptance case (from the FFI callback checks): src/lib/ffi-callback-test.f CASE-ACCESSOR and WANT-ACCESSOR sit in `false [if]` blocks; turning them on must also call CASE-ACCESSOR in RUN-SUITE and WANT-ACCESSOR in WANT-TRANSCRIPT.

Acceptance case (from the poll slot checks): src/lib/process-test.f TEST-POLL-BOUNDS sits in a `false [if]` block; turning it on must also call it in the suite list beside TEST-POLL-TWO.

Acceptance case (split-str batch plain-15): src/lib/string-test.f :363-558 and src/lib/task-test.f :2786, in `false [if]`, still use split str pairs and words that no longer exist (STR-LEN, STR-FIND-SUB>N); turning them on converts them to one-value str and current words.

Acceptance case (AIO loop words deleted): E-AIO-STATE no longer exists; the
switched-off cases in src/lib/aio-test.f (CASE-OWNER-REJECTION, CASE-AWAIT-TWICE,
CASE-GROUP-OWNER) expect it, so the restored ownership checks name their own code
and those cases expect that.

Acceptance case (JSON writer checks deleted): E-JSON-WRITE-SOURCE, -STATE and
-OUTPUT no longer exist. --checks restores src/lib/json/write.f's
past-written source test in JW-ALIAS, the open-writer test (in CLOSE,
WRITE-INDENT! and WRITE-ASCII! too), OPEN's null output and the call-order
rejections of JW-TOKEN, JW-END, WRITE-COMMA and the string parts, each naming
its own code. Their switched-off cases sit in src/lib/json-write-test.f's
`false [if]` block, which calls JWT-CHECKS-MAIN. The past-written test and
WRITE-ASCII!'s open-writer test had no case: each gets one.

Acceptance case (HTTP task per connection): src/lib/net/http-test.f
READ-FAULT-CASE, in `false [if]`, names HTTP:TEST-READ-FAULT,
HTTP:TEST-READ-FAULT-START and HTTP:ON-WORKER-START, none of which exists;
turning it on injects the read fault on the connection's own task and calls
the case from the suite.
