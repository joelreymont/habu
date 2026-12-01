---
title: Reject a dynamic buffer whose byte count passes a cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T11:13:24.094870+01:00"
---

Problem: DYNAMIC-STORAGE:RESERVE (src/core/dynamic-storage.f) multiplies the element count by the element width with no check, so a count whose bytes pass a cell (2^61 n cells) wraps, often to zero or below, and RESERVE silently reserves nothing; a smaller one, 2^63-1 u8, is rejected with E-MEM-MAP (test/program-diagnostic-map-size.f). Acceptance: such a reservation throws E-MEM-MAP whose record names the element count and width, and leaves the buffer as it was; a program-diagnostics case shows it. Depends: none. Claim: unassigned.
