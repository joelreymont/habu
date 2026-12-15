---
title: "Decide whether a chain compression can seal a quotation's tail"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T00:08:35.413192+01:00"
---

Problem: QUOT-TAIL-HELD? (src/core/checker.f near :12011), whose answer decides `sealed` (near :31235), asks whether an older variable holds the literal's tail since the mark, but it sees an older variable whose chain grew since the mark (through a younger variable's bind, a place opened by PLACE-EXP! or a copy's rows opened by Q-OPEN, both trailed as tag 9) only when a compression (tag 12 from T-COMPRESS, 13 from R-COMPRESS) of that variable happened in the window, so the answer can depend on whether some walk compressed a chain. Unlinks (tag 12 from TV-UNLINK) never change it. Tag 9 entries name only the place or quotation term, never a variable that holds it, and no table maps either back. Probes found no program whose answer differs from a binds-only count over the 9351 programs and the Zen load (/tmp/jb-qtail/probe3.diff). Acceptance: a design (read-only, with the cost of each rule on the Zen load) for a rule that answers the same whether or not a compression happened, e.g. walking each place or quotation term opened since the mark that was made before it (PLACES-N and QEN saved at the mark), then that rule built with a test whose answer differed by compression on master, or the reason no program can reach the difference written as QUOT-TAIL-HELD?'s comment. Depends: none.
