---
title: Pin libcurl on macOS
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T03:53:36.077850+01:00"
---

Blocked until a Mac is available to build and test on. Joel ruled (via Jarvis, 2026-12-20): "Keep macOS supported. Make the new packaged dependency Linux-only and preserve the existing macOS loader and behavior, including existing guards. Do not land an untested macOS break or change shared behavior that needs macOS qualification. ... No new machine access, installs, or deployment." So Linux and Windows open the pinned libcurl 8.24.0 beside the program and macOS opens its system libcurl, the system class of src/lib/net/curl.f.


With macOS's system libcurl the loop task itself blocks in curl_multi_remove_handle for a lookup's timeout (C probe, libcurl 8.5.0: 3750 ms), stalling every transfer, answer and ABANDON on that loop; pinning removes the join (CURLOPT_QUICK_EXIT would too, but changes macOS behaviour without a Mac to qualify it).
When a Mac can build and qualify it: pin a libcurl 8.24.0 build for macos-aarch64 in docs/bootstrap.md (Requirements: recipe, source digest, version check; Bundle directory: its row and LICENSES/ texts), have curl.f open `$ORIGIN/libcurl.4.dylib` there, and delete the macOS path: every `HB-TARGET-MACOS?` block in src/lib/net/curl.f and src/lib/net/curl-test.f (keep the bodies of the `HB-TARGET-MACOS? 0=` ones), HBB-MACOS? in tools/hb-build-lib.f, the macOS exit in EACH-BUNDLED in tools/install.f, the macOS case of BUNDLE-KEPT in test/install-e2e.f, and the macOS paragraphs in docs/bootstrap.md, and the comments that name macOS's system libcurl or a release before 8.24 in shared code: curl.f's header, CONNECT-STATUS, SENT, GLOBAL-INIT-LOCKED, IMPERSONATE-INIT and REMOVE-ONE; curl-test.f's SLOW-PREREQ, CUT-U, NAMES-PORT?, CUT-CASE and the Unix-socket proxy case; the macOS clauses of tools/install.f's header, test/install-e2e.f's header and docs/bootstrap.md "How hb builds hb".

Depends: a Mac to build and test on. Claim: unassigned.

Acceptance: curl-test passes whole on a Mac against the pinned build, install-e2e passes there, and no system class is left.
