---
title: One code-layer interface for both arches
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.240862+01:00"
---

Problem: A64ICODE and X64CODE name the same services differently (NLBL/LABEL-COUNT, LBLP/LABEL-POS, DCQ,/U64,, LBL-BOUND?/LABEL-BOUND?), count label positions in different units (words vs bytes) and write different kernel-object layouts (HBKERNEL vs HBKERNX6; DATA-SPANS+ FIXUPS+ vs ENDS+), so the common linker branches on X64? at about 30 sites (link-kernel.f, link-code.f:19-53, link-band.f, link-data.f:768, compiler/native/publish.f:314-319). Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: both code layers give one interface with positions in bytes and one object layout (fixup and end records may stay arch facts); the common linker has no X64? branch; engines byte-identical or each difference explained. Depends: none. Claim: unassigned.
