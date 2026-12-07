\ os-socket.f - the host's socket calls, package OS-SOCKET, for the network
\ library: each word has the effect of the BSD call it is named for and answers
\ what that call answers, so the library above it is shared by every target.
\ SOCKET and ACCEPT answer sockets no child process inherits, and ACCEPT's
\ never block. Beside the BSD calls are words for what the targets number or
\ lay out differently, and on Windows the words AIO's host layer waits on
\ sockets through.
\ The backend is os-socket/posix.f on macOS and Linux, os-socket/windows.f
\ on Windows; it is included, not required, so a file that requires this one
\ may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: entries, and on Windows
\ whether Winsock started and the WSADATA it fills; TASK-LOCAL: the pollfd slot
\ POLL waits through, and on Windows what NONBLOCK and SOCKET pass Winsock by
\ address; CALLER-OWNED: every buffer and socket a word takes or answers.

HB-TARGET-MACOS? HB-TARGET-LINUX? or HB-TARGET-WINDOWS? or ?TARGET
HB-TARGET-WINDOWS? 0= [if] include src/lib/os-socket/posix.f [then]
HB-TARGET-WINDOWS? [if] include src/lib/os-socket/windows.f [then]
