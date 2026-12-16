---
title: Read a task-local value with one load
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T17:44:11.683721+01:00"
---

Problem: Maki's recognize spends 11.8% of DM3BT's 73 s in TASK:SLOT (maki tim/.out/lane/bindrow-report.md): every TASK:+USER accessor's body calls TASK SLOT (interpreter.f ~:2869, ~:2913; t0.f ~:4089-4092) and is published as a plain call, never copied into the caller (t0.f ~:3943). A copyable body (data-base, lit AREA-OFF, +, @, lit off, +) needs the main thread to have a contiguous area at a task's offsets, and it has none: its copies sit in each slot's dictionary body (SLOT-DATA, task.f ~:1600-1626), a 0 area means main to rejection.f ~:132, fs.f ~:208, os-file/windows.f ~:137 and task.f ~:1703, and callback threads need the same answer (maki tim/.out/lane/taskslot-stop-report.md). Acceptance: one design for the main thread's area (where it lives and grows without moving, who reads 0 as main) and a copyable task-local body on arm64, x64 and wasm; a TASK:+USER read is one load plus its offset; Habu's suites; Maki's DM3BT recognize faster with identical answers. Depends: none. Claim: unassigned (for the Habu owner; filed by Maki's lead).
