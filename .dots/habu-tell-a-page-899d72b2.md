---
title: "Tell a page's formatting once, not in each block"
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T08:47:12.791227+01:00"
---

Problem: HTML-STREAM tells every open formatting element again inside each block that holds text, so a page's events number its marks times its blocks: <b><span> 8,000 times and then <p>x 8,000 times (80 KB) is 128 million events, where the standard's tree holds each mark once, and a 1 MB page of that shape would be about 20,000 million. Acceptance: the events of a page grow with its length whatever its marks and blocks, and each text still has over it what the standard's tree has. Depends: habu-keep-html-formatting-2ba3c398's landing. Claim: unassigned.
