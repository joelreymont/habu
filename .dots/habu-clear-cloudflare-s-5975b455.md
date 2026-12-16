---
title: "Clear Cloudflare's check with headless Chrome"
status: active
priority: 2
issue-type: task
created-at: "2026-12-16T14:02:02.511493+01:00"
---

Problem: Tender's DRC fetcher meets Cloudflare's managed challenge from prod1's shared address (9 of 20 GETs) and no simulated browser passes it; Joel 2026-12-16 chose a real headless Chrome for a check no simulation passes. CHROME launches with navigator.webdriver set and a HeadlessChrome User-Agent, which Cloudflare holds at its box, and always without Chrome's sandbox. Acceptance: CHROME's launch hides the automation flag; CHROME:OPEN-SANDBOXED opens Chrome with its sandbox; package CLEARANCE's CLEAR loads an address in a sandboxed Chrome, overrides its User-Agent and client hints without HeadlessChrome, and answers cleared, open or held with the site's cookies as CURL:COOKIE+ lines and the identity lines Chrome sent; tests on a local stand-in challenge show each outcome. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/clearance.
