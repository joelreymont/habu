\ os-process.f - the host's process calls, package OS-PROCESS, for the process
\ library: each word both backends define has the effect of the POSIX call,
\ primitive or process-tree.f word its comment names and answers as that does unless
\ the comment says otherwise, so the library above it is shared by every
\ target. The backend is included, not required, so a file that requires this
\ one may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: declarations and the storage
\ its file states; CALLER-OWNED: every buffer and request a word takes.

HB-TARGET-MACOS? HB-TARGET-LINUX? or HB-TARGET-WINDOWS? or ?TARGET
HB-TARGET-WINDOWS? [if] include src/lib/os-process/windows.f [then]
HB-TARGET-WINDOWS? 0= [if] include src/lib/os-process/posix.f [then]
