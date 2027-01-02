---
title: "Tell a page's formatting once, not in each block"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T08:47:12.791227+01:00"
closed-at: "2027-01-02T13:27:46.649153+01:00"
---

Problem: HTML-STREAM tells every open formatting element again inside each block that holds text, so a page's events number its marks times its blocks: <b><span> 8,000 times and then <p>x 8,000 times (80 KB) is 128 million events, where the standard's tree holds each mark once, and a 1 MB page of that shape would be about 20,000 million. The work is as large where none is told: <p>, n times <b id=i>, </p> and then n times <p><button></button></p> puts all n back and takes them off at each button (select, object and the other elements that do so too), 0.9 s for 104 KB. Acceptance: the events of a page, and the work of reading it, grow with its length whatever its marks and blocks, and each text still has over it what the standard's tree has. Depends: habu-keep-html-formatting-2ba3c398's landing. Claim: agent=jerry workspace=.jj-ws.noindex/jb-htmlranges.
