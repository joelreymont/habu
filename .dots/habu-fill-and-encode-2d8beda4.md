---
title: "Fill and encode an HTML page's form"
status: active
priority: 1
issue-type: task
created-at: "2026-12-10T14:44:10.237120+01:00"
---

Problem: a page's search and its next page are often a form that carries the page's long hidden state (PRADO, ASP.NET), and HTML (src/lib/html.f, the HTML by structure change) has no word that gives a form's method, address and fields, so each caller gathers them by hand. Acceptance: one word gives what a browser would send for a form of a page, with the fields the caller sets and the button it presses, encoded as the form says; tested on saved forms of both kinds. Depends: the HTML by structure change. Claim: agent=stuart workspace=.jj-ws.noindex/html-form.
