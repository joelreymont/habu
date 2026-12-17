---
title: "Make a replay's frame only on the path to its call"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T11:28:15.199958+01:00"
---

Problem: a caller that replays a copy word holding a call makes its frame at entry even where few paths reach the call: UNSTALED-LAYOUT? makes it on all 1,982,680 entries though 343,788 reach the replayed call (4.92M instructions on the Zen load; /tmp/jb-gb), likely because the replay's bind counts as a frame use once the word calls. Acceptance: the cause shown from the frame rules (TOKEN-USES, USE?, FW-REACH) and the frame made only on the paths that call or use it; the 9351 programs identical; the Zen load's instructions lower. Depends: kxlmwqrmqrrz landed.
