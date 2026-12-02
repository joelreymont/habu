---
title: A moved engine root misreads files loaded below it
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T11:41:21.325293+01:00"
---

Problem: src/core/include.f FILE-ID (:1437-1440) records a file below the engine root by its path relative to SOURCE-ROOT:ENGINE$ with no root, and src/core/requires.f FROM-ROOT (:378-382) and REAL$ (:268-272) read that path against the engine root as it is when they run. After SOURCE-ROOT:ENGINE! (include.f:1427) moves the root, a file loaded before the move resolves under the new root: test/include-rejection-e2e.f F41, with its far file below the checkout, printed `require ../far/tmp/lochunt-r2/far/include-rejection-far.f`, a file that does not exist. tools/lsp.f START (:19-25) and tools/check-verify-child.f START (:172-178) move the root around their loads. Acceptance: a file's record names the same file whatever the engine root is when it is read, shown by a test that loads a file below the root and reads its record after the root moves. Depends: none. Claim: unassigned.
