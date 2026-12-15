---
title: "Withhold an issuer's consent from one person"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T13:48:18.574678+01:00"
---

Problem: TEST-ISSUER:WITHHOLD-CONSENT (src/lib/net/test-issuer.f ~1154) withholds a resource from a client for every person, and tools/test-issuer.f takes only --client, so a suite cannot show one person's On-Behalf-Of request refused consent_required while another's for the same client and resource succeeds, as Entra does when consent is per user; Tender's SharePoint search needs that case (its first use on prod1 meets no consent). Acceptance: a public word withholds a resource from a client for one oid, the tool takes --withhold <client-id> <resource> [<oid>], and test-issuer-test.f shows the withheld person refused consent_required and another person served, failing without the change. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-issuer.
