---
title: "Render a log line's number apart from FMT's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:17:07.156471+01:00"
---

Problem: LOG:INT+ renders through FMT:INT$, whose text is valid only until FMT's next render, so a line that appends a number before a text the caller got from FMT:INT$ logs the wrong text with nothing said: Tender's PAST-REACH logged 4876543 for 9876543 on 2026-12-10. A caller cannot see from LOG's words that they render over its text. Acceptance: LOG's INT+ and CODE+ leave FMT's last rendered text as it was, shown by a test that appends a number and then such a text. Depends: none. Claim: unassigned.
