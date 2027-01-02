---
title: Refuse a start whose code area is taken
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T08:58:25.875628+01:00"
---

Problem: the Linux boot maps the code region with MAP_FIXED (src/os/linux-aarch64/sys.f and src/os/linux-x86-64/sys.f MAP-ANON-SHARED-FIXED), so a mapping a library's constructor placed there is unmapped in silence: a page hinted at 0x4000000 read 0 after the boot. Acceptance: the boot takes the range with MAP_FIXED_NOREPLACE, compares the address as MAP-DATA-RESERVE does, and a taken range stops hb with a line that says so; the region's failure line names an address-space limit that suffices. Depends: an installed hb that writes PT-CODE-REGION, since an older one gives the first engine of a chain a PT_LOAD over the range (docs/bootstrap.md, Staged hosts). Claim: unassigned.
