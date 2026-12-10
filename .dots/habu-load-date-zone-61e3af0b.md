---
title: Load date-zone.f beside the new date parsers
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:27:42.749215+01:00"
---

Problem: 2bd36377 added a private NUMBER to package DATE (src/lib/date.f), which src/lib/date-zone/posix.f already defines when it reopens the package, so date-zone.f does not load (E-DUPLICATE-DEFINITION), nor Tender's server, whose cvp, etenders-ie, -mt and -ni fetchers need it. Acceptance: the date-zone and date-helpers suites pass and Tender's tenderd/platforms.f loads. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/date-number.
