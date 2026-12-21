---
title: Have the install own ~/.local/bin/hb
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T15:40:37.887101+01:00"
---

Problem: docs/bootstrap.md "Stable local command" and ~/.agents/docs/environment.md say ~/.local/bin/hb links to ../lib/habu/bin/hb, but tools/install.f never makes or repoints it: on weltbau an install of 40909ed9 left a plain Habu 1.3.0 file on PATH, and on a host with none the install leaves no hb on PATH (bob, /tmp/bob/habu-bin-link.md). Acceptance: after an install ~/.local/bin/hb is a link to ../lib/habu/bin/hb, whether it was missing, a regular file or a link elsewhere, placed by rename so no moment has none; install-e2e shows each. Depends: none. Claim: jerry, lane jb-binlink.
