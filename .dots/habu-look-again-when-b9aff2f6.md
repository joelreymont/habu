---
title: "Look again when a replaced link's renewal fails"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T14:07:24.898441+01:00"
---

Problem: the task that asked a link's renewal answers unavailable when the ask ends in E-TRANSFER, E-UNAVAILABLE or E-RESPONSE, even when the key was linked again meanwhile with fresh tokens; GUARD-OF looks at the key again only on absent (src/lib/net/web-session.f GUARD-OF's stale branch), while that renewal's waiters look again (AWAITED, LOOKED-AT). So one request answers 503 though the key holds a usable link, and OAUTH-LINK:TOKEN's doc has to carve out the asker. Acceptance: a task whose renewal's record was replaced looks at the key again whatever its ask answered; spec/WebSession.tla models the asker's look after a failed ask and TLC (through norbert) passes it with a mutant that fails without it; oauth-link-test's RELOOKED expects the asker LINKED by the new link; OAUTH-LINK:TOKEN's doc drops the exception. Depends: none. Claim: unassigned.
