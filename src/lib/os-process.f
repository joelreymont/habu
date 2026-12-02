\ os-process.f - the host's process calls, package OS-PROCESS, for the process
\ library: each word has the effect of the POSIX call or row its comment names
\ and answers what that call answers, so the library above it is shared by
\ every target. The backend is included, not required, so a file that
\ requires this one may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: rows; CALLER-OWNED:
\ every buffer and request a word takes.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
include src/lib/os-process/posix.f
