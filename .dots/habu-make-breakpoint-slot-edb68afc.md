---
title: Make breakpoint slot reuse safe across threads
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T00:35:05.047040+01:00"
---

Problem: a breakpoint slot's code (src/habu/debug.f: DETOUR, SETTLE, BP-, FREE; the SIGTRAP handler in src/habu/habu2.f near :147-250) is run by any thread that calls the word while the debugger thread rewrites it: FREE hands out the lowest free slot and DETOUR rewrites it word by word, so a thread still inside a slot from a removed breakpoint can run half-written code or trap with no slot matching its pc (the crash dump). Persistent trampolines had this after a hit; with stack passing (dot habu-measure-and-design-3cb1bcbd) every planted breakpoint on a word that takes cells in registers detours each call through its slot. AGENTS.md requires a machine that coordinates tasks to have a TLA+ spec. Acceptance: a reuse rule under which no thread ever runs a slot's code while it is rewritten (e.g. a slot is reused only once every thread has passed a point where it holds no slot pc, or never within a process), its TLA+ spec in spec/ checked by TLC (on norbert's yes), and a test that plants, removes and replants on one slot while other threads call the word. Depends: habu-measure-and-design-3cb1bcbd.
