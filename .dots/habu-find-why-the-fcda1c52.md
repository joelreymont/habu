---
title: Keep the GPU process sandboxed
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:09:48.763817+01:00"
---

Problem: Chrome skips the GPU process's seccomp filter, with only a warning, when that process has more than one thread as its sandbox starts; OPEN-SANDBOXED (src/lib/browser/chrome.f SWITCHES) sets neither the graphics mode nor a fatal sandbox failure, so a Chrome that starts SwiftShader threads (snap Chromium 156, every time) or lists a thread too many under load (Chrome for Testing 159, once on spark 12-17) runs its GPU process unfiltered, and the chrome suite's "Seccomp: 2" assertion fails. Acceptance: OPEN-SANDBOXED's GPU process is filtered or ended, never left unfiltered; the chrome suite passes with snap Chromium 156, which fails it today. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/seccomp-fix.
