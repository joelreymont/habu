\ os-task.f - the host's thread, semaphore, lock, key, sleep, unmap and task
\ queue calls, package OS-TASK, for the task library: each word has the effect
\ of the POSIX call it is named for, so the library above it is shared by every
\ target. A numeric answer is 0 on success, else the failure's errno, or -1 when
\ the host gave none; a bool word and QUEUE-OPEN throw E-TASK-THREAD instead,
\ its cause in the task's FS-ABI errno cell. The backend is os-task/posix.f; it
\ is included, not required, so a file that requires this one may call its
\ words.
\ STORAGE CLASS. PROCESS-WIDE: the backend's FUNCTION: rows and the queue's
\ epoll_event; TASK-LOCAL: the OS-TASK-ABI band; CALLER-OWNED: every record a
\ word takes.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
include src/lib/os-task/posix.f
