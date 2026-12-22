---
title: Own a type instance where it is defined, not where first used
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T19:08:59.700299+01:00"
---

Problem (spelled-name lane, 2026-12-22): an instance record such as VEC:vector<u8> or SPAN:span<u8> belongs to the file that first uses it, so it names a different file in each program and a part spelling it depends on that file; Zen's server, migrations and seed objects fail each other's on it. Acceptance: a part's dependency on an instance does not depend on which program built it first; Zen's three programs in turn rewrite no object for it. Depends: habu-match-a-spelled-30603f6b. Claim: unassigned.
