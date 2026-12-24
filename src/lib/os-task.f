\ os-task.f - the host's thread, semaphore, lock, key, sleep, unmap, remap,
\ commit, task queue and guarded stack calls, package OS-TASK, for the task library:
\ each word has one effect on every target, the POSIX call it is named for or
\ what its comment says, so the library above it is shared by every target. A numeric answer is 0 on success, else
\ the failure's errno, or -1 when the host gave none; QUEUE-OPEN throws
\ E-TASK-THREAD instead, its cause in the task's FS-ABI errno cell, and a bool
\ word whose semaphore or clock is broken, and RELEASE-GUARDED on a failed
\ release, end the process. The backend is os-task/windows.f on Windows and
\ os-task/posix.f elsewhere; it is included, not required, so a file that
\ requires this one may call its words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: declarations and the queue's
\ epoll_event; TASK-LOCAL: the OS-TASK-ABI band; CALLER-OWNED: every record a
\ word takes.

HB-TARGET-MACOS? HB-TARGET-IOS? or HB-TARGET-LINUX? or HB-TARGET-WINDOWS? or ?TARGET
HB-TARGET-WINDOWS? [if] include src/lib/os-task/windows.f [then]
HB-TARGET-WINDOWS? 0= [if] include src/lib/os-task/posix.f [then]
