\ os-file.f - the host's file calls, package OS-FILE, for the filesystem
\ library: each word has the effect of the POSIX call or row it is named for
\ and answers what that call answers, so the library above it is shared by
\ every target. The backend is included, not required, so a file that
\ requires this one may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: rows; CALLER-OWNED:
\ every buffer and descriptor a word takes or answers.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
include src/lib/os-file/posix.f
