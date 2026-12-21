---
title: Give a child arena its first chunk without a mapping of its own
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:39:07.256816+01:00"
---

Problem: each ARENA:NEW-IN child arena maps its own 16 KiB granule for its first chunk (src/lib/arena.f:192 GRANULE); Maki's OPS makes one child per root operation (Maki src/ops.f:22989), so one large Part makes 58,614 child arenas under 64 KiB: 53,697 anonymous mappings, 869 MB mapped, 238 MB resident (tim, Maki import review rv-importmem finding 4, smaps of a one-Part import on spark); at the old vm.max_map_count default 65,530 one Part would sit at the limit. Asked: a child's first chunk is bumped from its parent's and maps only when it grows past it. Acceptance: design first (what a child given back before its parent returns, and to whom); then a child arena that stays under its first chunk adds no mapping, measured on tim's import. Depends: none. Claim: jerry.
