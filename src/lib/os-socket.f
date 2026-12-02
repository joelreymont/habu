\ os-socket.f - the host's socket calls, package OS-SOCKET, for the network
\ library: each word has the effect of the BSD call it is named for and answers
\ what that call answers, so the library above it is shared by every target.
\ The backend is os-socket/posix.f on macOS and Linux; it is included, not
\ required, so a file that requires this one may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: rows; CALLER-OWNED:
\ every buffer and socket a word takes or answers.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
include src/lib/os-socket/posix.f
