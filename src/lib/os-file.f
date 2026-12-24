\ os-file.f - the host's file calls, package OS-FILE, for the filesystem
\ library: each word has the effect of the POSIX call or primitive it is named for
\ and answers what that call answers, so the library above it is shared by
\ every target. The backend is os-file/windows.f on Windows and
\ os-file/posix.f elsewhere; it is included, not required, so a file that
\ requires this one may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: declarations and, off
\ Windows, SIGPIPE's change count, its ignore mark and the lock that orders its
\ changes; CALLER-OWNED: every buffer and descriptor a word takes or answers.

HB-TARGET-MACOS? HB-TARGET-IOS? or HB-TARGET-LINUX? or HB-TARGET-WINDOWS? or ?TARGET
HB-TARGET-WINDOWS? [if] include src/lib/os-file/windows.f [then]
HB-TARGET-WINDOWS? 0= [if] include src/lib/os-file/posix.f [then]
