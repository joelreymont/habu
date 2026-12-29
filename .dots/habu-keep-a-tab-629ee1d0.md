---
title: "Keep a tab's view when its session ends"
status: active
priority: 2
issue-type: task
created-at: "2026-12-29T20:53:12.580240+02:00"
---

Problem: a view in a browser tab (MCP-APP:TAB-PAGE+, src/lib/browser/tab.js) reloads on the relay's 401, so the person loses the view they chose, the camera, the selection and the click that asked, though the browser's own sign-in (WEB-SESSION) is mostly still held. Maki needs it: its view sessions last a day. Acceptance: on a 401 the tab asks for its own page again and goes on over that page's relay with the app page mounted; only a page that sends the browser to sign in reloads the tab; several 401s share one renewal and a second one never loops; tab.js's machine states it and its test shows it. Depends: none. Claim: agent=tim workspace=.jj-ws.noindex/tim-tabkeep.
