---
title: Read an HTML page without repairing or copying twice
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T18:39:53.994484+01:00"
closed-at: "2026-12-31T19:05:52.280153+01:00"
---

Goal: HTML-STREAM:SOURCE finds an unlabelled page's meta element by the lexical pass alone (D-METAS runs the repairing cursor: 7,238 M against 1,440 M instructions on a 23.5 MB table), and LOOK reads the original's queued events instead of copying them (4.8 s for 20,000 queued ends). The two range checks that cannot fail go, the module comments state what the code does, html-source.f's error texts name no libxml2, and html-stream-test.f compares drawn pages with a walk of HTML:OPEN's tree. Acceptance: the drawn comparison passes before and after, and the instruction counts fall as measured. Depends: none. Claim: unassigned.
