---
title: "Fold lean-habu into proof/lean/db and Zen's proof/lean"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:17:10.314670+01:00"
---

Problem: Habu's DB proofs, the Lean-to-Habu extractor and the emitters of db.f's generated words live in the separate lean-habu repository, so every generated change is two landings; the user asked to merge it into proof/lean, split with Zen, and discard it. Acceptance: the settled design (.out/jerry/designs/lean-fold.md in the root checkout) carried out: proof/lean/db holds Habu's share with history merged, proof/lean/db/test/check.f passes and runs before installs, each proof module has one import name (lean-habu's checks sed-rewrite `import Publication` and `import TreeBindings` to keep one identity), installs carry proof/lean/db, Zen's share lands on Zen's main (carl), citations moved, the GitHub repository deleted with the user's confirmation. Depends: the collector proofs now being written in lean-habu (branch gc-destructive-jarvis) landing on its master. Claim: unassigned.
