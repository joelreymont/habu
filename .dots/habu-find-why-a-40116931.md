---
title: Find why a Zen load makes 31746 readlinkat calls
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T09:27:56.850255+01:00"
---

Problem: one Zen load makes 31746 readlinkat system calls (strace -c, master af176e46, /tmp/jb-drift); kernel time is outside the user instruction counts but in the load's wall time. Acceptance: which words make them and for what (source paths resolved per require, per file, per lookup), whether each answer is already known, the wall time they cost measured on an idle host, and the fix at the cause or the reason none is needed. Depends: none.
