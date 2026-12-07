---
title: Reject a raw pointee flowing into a declared pointer cell
status: open
priority: 2
issue-type: task
created-at: "2026-09-18T21:03:35.079782+03:00"
---

Problem: the address of a raw cell can be stored in a PTR-VARIABLE, and `ptr-field` on that variable then reads the raw cell as a pointer or quotation cell, since RAW-FIELD-BASE? (src/core/checker.f:21334) judges only the base's own pointee. `variable V PTR-VARIABLE X : ALIAS ( -- ) V X ! ; : HOOK ( -- ^[ -- n ] ) X 0 ptr-field @ ; : PUT ( -- ) [: 1 ;] HOOK ! ; : FIRE ( -- n ) HOOK @ execute ; ALIAS PUT 1 V ! FIRE` certifies and executes address 1 (SIGBUS, status 135). With `: RDR ( -- ^^u8 ) X 0 ptr-field @ ;` an integer stored in V is fetched as an address. Acceptance: the route is rejected, either at the store `V X !` or at the `ptr-field` whose base points at a pointer to a raw cell, naming the raw cell; `P 0 ptr-field` on a PTR-VARIABLE holding typed pointers still certifies; tests in test/compiler/raw-cell-pointer-rejections.f hold the store, the fetch as an address, the fetch as a quotation and the accepted control; docs/forth.md "Raw storage never holds an address" covers the case. Depends: none. Claim: unassigned.
