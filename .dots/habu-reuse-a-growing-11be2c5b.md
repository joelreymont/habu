---
title: "Reuse a growing buffer's freed pages on Wasm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T15:49:42.079998+01:00"
---

Problem: on Wasm, a DYNAMIC-BUFFER of 64 KiB or more strands linear memory each time it doubles: src/core/dynamic-storage.f GROW (:67-79) maps the new capacity, copies, then unmaps the old, and Wasm's first-fit map (src/arch/wasm/link-routines.f MAP-RUN, and INSERT-RUN,) can reuse a freed run only for a later request that fits it, which a doubling one never does, so memory grows by every predecessor's size as well. tim's at-rest measurement of Maki's viewer.wasm (/home/joel/.local/state/herdr-core/default/files/t16/tim-hwmem3-2026-12-01.md): 27 free pages in runs of 15, 9, 1, 1, 1 pages; 15 of 22 growths were 16 pages or more. Acceptance: a primitive `mremap ( addr old-bytes new-bytes -- addr ior )` grows or shrinks a mapping, in place where it can (Linux: mremap with MREMAP_MAYMOVE; Wasm: the pages after it or memory's end; macOS and Windows: map, copy, unmap), on every target, and GROW calls it for a mapped buffer; on Wasm, a buffer grown by doubling to N bytes, from an own mapping at memory's end or before a free run, takes about N bytes of module memory, not about 2N (a test grows one buffer to 8 MiB and reads the module's page count), and the viewer's at-rest free runs hold no stranded predecessor of a live buffer. Depends: none.
