---
title: Make a blank link name as Linux does on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T23:17:57.989362+01:00"
closed-at: "2026-12-20T00:12:15.344912+01:00"
close-reason: "Fixed: >VERBATIM and the path rows' FULL-PATH, take every component of a path as given: GetFullPathNameW gets none, only `X:` alone for a drive's working directory; the rest joins its base with its empty, `.` and `..` segments collapsed by name above the root; NULL-PATH is \\\\.\\NUL. os-file windows-test passes on PULSAR (test: ok); against master's windows.f, rows.f and pe.f the test before TEST-INNER fails 7 assertions (the 3- and 255-space links, a  and c. listed and seen as given, the file named NUL), the 3-space link with errno 2; its .. and NULL-PATH cases pass on both, guarding rules master already met. Its TEST-INNER cases, `a./b` made by FS:MAKE-DIRS listed as `a.` holding `b`, and `a./b` and `c./.` found by the access row and OPEN-RD, fail 6 assertions against 2f21c8f1's windows.f and rows.f. Its link at `a./l` to `b`, a directory link, fails against SUBST-PATH's GetFullPathNameW call, which drops the inner dot under `\\\\?\\` too (PULSAR, F173)."
---

On Windows, OS-FILE:SYMLINK with a link name of 3 or 255 spaces answers ENOENT; Linux makes the link (probe in a fresh folder, 2026-12-19: SYMLINK("x", 3 or 255 spaces) is rc 0 on Linux and -1 errno 2 on PULSAR; 0 spaces is ENOENT on both, 256 is ENAMETOOLONG on both; other counts are not observed). Inferred cause, not observed: os-file/windows.f >VERBATIM keeps a blank path unprefixed because GetFullPathNameW refuses it, so CreateSymbolicLinkW gets it without `\\?\`, where Win32 path rules apply; which rule refuses it is not observed. Acceptance: a blank link name answers what Linux answers, or its comment says why Windows cannot, with a test in os-file/windows-test.f on PULSAR.

## Cause (stuart-blank lane, 2026-12-19)

>VERBATIM (src/lib/os-file/windows.f:290) asks GetFullPathNameW for the full
path, and GetFullPathNameW applies Win32 normalization: it strips trailing
spaces and dots from the last component only. A blank last component strips
to nothing, so GetFullPathNameW answers 0 with ERROR_INVALID_NAME (123), and
the BLANK? branch (:282, :294) keeps the path at w without `\\?\`. SYMLINK
(:2211) then passes the bare blank name to CreateSymbolicLinkW, which
normalizes it the same way and fails with ERROR_PATH_NOT_FOUND (3). PATH-FAILED
(:503) sends code 3 to ANCESTOR-ERRNO (:489), which finds no separator and
answers ENOENT. Windows itself can make the link: NTFS takes an all-space name
behind `\\?\`.

The same cause has a second effect: a last component that ends in a space or
dot but has other characters loses its tail and the call succeeds on another
name. OS-FILE:SYMLINK("x", "a ") made the link `a`, and "c." made `c`. Each
path word that uses >WIDE-PATH (:548) gets the stripped name.

Reproducer: /tmp/stuart-blank/probe.f, built with /tmp/stuart-engine2/hb as
probe.exe and run on PULSAR in C:\habu-run\stuart-blank (log run2.txt and
run3.txt; "N sp" means N spaces):

| call | result | GetLastError / errno |
|---|---|---|
| GetFullPathNameW(3 sp), (255 sp) | 0 | 123 ERROR_INVALID_NAME |
| OS-FILE:SYMLINK("x", 3 sp), (255 sp) | -1 | errno 2 |
| CreateSymbolicLinkW(bare 3 sp / 255 sp, "x", 2) | FALSE | 3 ERROR_PATH_NOT_FOUND |
| CreateSymbolicLinkW(`\\?\C:\habu-run\stuart-blank\` + 3 sp / 255 sp) | TRUE; attrs 0x420; DeleteFileW TRUE | 0 |
| NtCreateFile(`\??\C:\...\` + 3 sp / 255 sp, FILE_CREATE, FILE_OPEN_REPARSE_POINT) + FSCTL_SET_REPARSE_POINT (relative symlink to x) | STATUS 0, TRUE; attrs 0x420; DeleteFileW TRUE | 0 |
| CreateFileW(`\\?\...\` + 3 sp / 255 sp, CREATE_NEW) | handle; attrs 0x20; DeleteFileW TRUE; gone after | 0 |
| CreateDirectoryW(`\\?\...\` + 3 sp / 255 sp) | TRUE; attrs 0x10; RemoveDirectoryW TRUE | 0 |
| GetFullPathNameW("a "), ("a."), ("a. .") | `C:\...\a` | 0 |
| GetFullPathNameW("sub\   ") | `C:\...\sub\` | 0 |
| GetFullPathNameW("sub   \x"), ("a. \b") | unchanged inner component | 0 |
| OS-FILE:SYMLINK("x", "a "), ("c.") | rc 0; `a` and `c` exist, `a `/`c.` do not | 0 |

So Windows can make a blank-named link. Pass `\\?\` + the working
directory's full path + `\` + the name unchanged, for example
`\\?\C:\habu-run\stuart-blank\   `, or for a name under a folder, `\\?\` +
the folder's full path + `\` + the name. No ENOENT mapping is needed.

Fix proposal: >VERBATIM must not let GetFullPathNameW see the last
component. Split w at its last separator, or after `X:` for a drive-relative
path. Pass only the prefix to GetFullPathNameW. If the prefix is empty, use
GetCurrentDirectoryW (CURRENT-PATH, already declared). Append a separator
when needed, then append the last component's units unchanged. VERBATIM can
then add `\\?\` as it does now. Keep `.` and `..` resolved as today. Leave
only the empty path unprefixed, so the BLANK? branch becomes an EMPTY?
test. Words that change are >VERBATIM and BLANK?, and VERBATIM needs a new
helper that joins the prefix and the last component in DIR-BLOCK. The
comments at windows.f:286-289 and at the TEST-NAMES comment in
os-file/windows-test.f ("though GetFullPathNameW refuses it") change. The
windows-test.f test adds three cases: SYMLINK to a blank name of 3 and 255
spaces answers 0 and READLINK reads it back, and "a " makes `a ` and not `a`.
Not observed: what CreateSymbolicLinkW's bare call resolved the blank name to
before it failed with code 3; how "sub\   " fails through SYMLINK today; whether
the PULSAR process holds SeCreateSymbolicLinkPrivilege or used Developer Mode
for the FSCTL call.
