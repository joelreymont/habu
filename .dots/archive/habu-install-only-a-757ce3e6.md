---
title: Install only a tree one commit holds
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T05:28:56.814904+01:00"
closed-at: "2026-12-24T05:35:57.230458+01:00"
---

Problem: tools/install.f records the working-copy commit when it changes files (:35-41, SETTLE :283), so the 07f3fac3 install, run from a workspace holding a stray REVISION file, names c87fca55, a commit no repository holds, while its engine reports 07f3fac3 (tim, weltbau). Acceptance: an install from a jj tree whose working copy changes files stops with a reason naming them and installs nothing; a clean tree records its parent; the install tool's tests cover both. Depends: none. Claim: unassigned.
