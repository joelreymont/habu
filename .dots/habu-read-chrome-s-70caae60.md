---
title: "Read Chrome's last output once its relays end"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T13:36:31.474064+01:00"
---

Problem: src/lib/browser/chrome.f TOLD reads Chrome's output file as soon as Chrome's debugging pipe closes, but Google's Linux launcher (/opt/google/chrome/google-chrome) relays stdout and stderr through cat processes that outlive Chrome, so a real Chrome failure can be told with its last output missing or cut (carl 2026-12-18, reproducer: a google-chrome earlier on PATH copying Google's script with exec 2> >(sleep 1; exec cat >&2)). Acceptance: a failure's text holds Chrome's whole last output when a launcher's relays outlive Chrome, with no unbounded wait; a chrome-test case fails before and passes after. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-chout.
