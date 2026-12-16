---
title: "CLEAR ticks Cloudflare's box when it shows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:28:01.230579+01:00"
blocks:
  - habu-clear-cloudflare-s-5975b455
---

Problem: CLEARANCE:CLEAR answers held when Cloudflare's managed challenge shows its 'Verify you are human' box, which a person ticks; from spark with the identity override the box held 2 of 9 tries (2026-12-16; one run recorded the box at 3.9 s, unticked for 57 s), and Joel allowed ticking boxes (2026-12-07). Acceptance: when the box shows, CLEAR ticks it with mouse input as a person would and answers by what the site then sends; held only when the box stands after the tick; a local stand-in with a box in a frame shows a tick clears it; one live run where the box shows is ticked and cleared. Depends: habu-clear-cloudflare-s-5975b455. Claim: unassigned.
