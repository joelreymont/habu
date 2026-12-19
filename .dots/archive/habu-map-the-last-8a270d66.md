---
title: Map the last Windows path failures as POSIX does
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:49:37.569790+01:00"
closed-at: "2026-12-19T23:18:06.255391+01:00"
close-reason: "A component past NAME_MAX answers what Linux answers from every path row, except after a `..`: rows.f WIDE-PATH, calls (WIN-LONG-ERRNO), which cuts the path before it as OS-FILE's LONG-ERRNO does (ENAMETOOLONG for the first component, after a drive too, or under a folder; the cut path's own errno; ENOTDIR under a file). The cut path is made full, so a `..` after a file or a missing folder collapses by name and answers ENAMETOOLONG where Linux answers ENOTDIR or ENOENT, as every Windows path row collapses `..` (habu-walk-on-windows-70114c97). SUBST-PATH gets WIDE-UNITS of room and says why its -1 loses no errno. windows-test.f passes on PULSAR; without the ERROR_DIRECTORY retry its link-to-itself case fails 5 asserts (ENOTDIR, not ELOOP), and without rows.f's drive skip its drive case fails 6 (ENAMETOOLONG, not ENOENT)."
---

Left by the ENAMETOOLONG lane (6e7a801e, 2026-12-19): os-file/windows.f SUBST-PATH (about :2077) turns any GetFullPathNameW failure into -1 rather than an errno chosen as FULL-PATH, now does; an all-space path longer than NAME_MAX answers ENOENT on Windows where Linux answers ENAMETOOLONG. The second is wider: no path row (open-rd, access, stat64, lstat64, realpath; rows.f WIDE-PATH,) checks NAME_MAX, so any component past it answers ENOENT there, letters as well as spaces (PULSAR probe, 2026-12-19). Acceptance: a component past NAME_MAX in any path row answers what Linux answers; SUBST-PATH's comment says why its -1 loses no errno; tests on PULSAR.
