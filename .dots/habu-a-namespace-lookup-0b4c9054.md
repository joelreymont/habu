---
title: A namespace lookup miss re-indexes every record
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:47:37.730137+01:00"
---

Problem: CHECK:NS-FIND (src/core/checker.f:20669) clears the index and notes every record again on each miss; a wordlist no package owns (the linker's NAME-PKG on TYPES-WL, linker.f:1030) always misses: 1,869,037 NS-NOTE calls in one warm build of test/fixtures/file-objects/bare-main.f (INDEX-RECS 16-23 ms). The full re-index is also what keeps the index right after ndict drops and grows back past NS-SEEN between lookups (linker.f FORGET-SPACE :5547-5551, generated-declaration-dictionary.f ROLLBACK :39-41, checker.f ROLLBACK :15519-15529, the kernel's replay-close), so re-noting only namespace records is unsound until every drop reaches the index. Acceptance: a miss costs no more than the namespace records; every drop of ndict reaches the index where it happens; bare-main's warm and cold builds stay byte-identical. Depends: none.
