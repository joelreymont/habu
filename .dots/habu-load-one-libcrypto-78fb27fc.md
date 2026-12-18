---
title: Load one libcrypto in a process
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T09:32:30.833912+01:00"
---

Problem: on neubau a Tender test process maps both /usr/lib/libcrypto.so.3 (Habu's CRYPTO, src/lib/crypto/evp.f:54 VERSIONED-LIBRARY crypto 3) and libcrypto.so.4 with libssl.so.4 (pulled in by libcurl.so.4, src/lib/net/curl.f:298), seen in /tmp/carl-hbmem/p-secrets/2982734.smaps. Two OpenSSL versions in one process keep two sets of global state, and whether either resolves the other's symbols is not established. Acceptance: the cause is shown (which OpenSSL each host's curl links, and whether evp.f must pin major 3), and a process that uses CRYPTO and curl maps one libcrypto on every host, or a test shows the two cannot reach each other's symbols. Depends: none. Claim: unassigned.
