---
title: Delete cell stepping from ordinary words
status: open
priority: 2
issue-type: task
created-at: "2026-11-12T08:28:00.825774+02:00"
blocks:
  - habu-convert-cell-stepping-e464c2f9
---

Problem: checked code can still step a pointer anywhere and read there: `create XA 1 ,  : V ( -- n ) XA $100000000000 + @ ;  V .` certifies and faults. The words that allow it: cell+ (src/habu/prims.f:432), ptr-field and cell-view (:459), the entries of + - 1+ 1- char+ that take any pointer (such as :386), and the public SPAN:MAKE (src/lib/span.f:20) and BYTE-COPY (src/core/bytes.f:17), which take a length the caller claims. Joel consented 2026-12-08 to removing these words (interview, chosen option: "Delete after converting": convert every use first, then delete the words). Acceptance: cell+, ptr-field and cell-view are deleted; + - 1+ 1- char+ take no pointer but `^u8`; SPAN:MAKE and BYTE-COPY are private, and a word that produces a span makes it through a private CAST: of its own; the program above is rejected at `+`, with a test; docs/forth.md and the card no longer show the deleted words. Depends: habu-convert-cell-stepping-e464c2f9. Claim: unassigned.
