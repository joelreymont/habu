---
title: Pair a stated reason with its own throw
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T14:35:46.407205+01:00"
---

Problem: REASON:TEXT$ (src/lib/reason.f:95) and ERROR's REASON-NOTE (src/lib/error.f:892) match the task's last REASON:THROW by its code alone, so a later throw of the same code that states no text answers, and an uncaught one prints, the earlier throw's text: a caught FS:READ-ALL failure followed by an uncaught plain E-FS-OPEN would name the first path. reason.f's CONTRACT (:5-6, every place or none per package) forbids the mix only by discipline, and a code such as E-FS-OPEN is thrown by many packages. A rejection's record already pairs with its throw by the kernel's throw count (src/habu/layout.f:765 THROWS-CELL, STAMP-CELL; src/core/rejection.f:1208 CARRIED?, PASS), carried on through finally and a catch's throw on. Acceptance: a stated text is answered and printed only for the throw that stated it and the throws that carry it on; a later throw of the same code with no text shows none; the CONTRACT's every-place-or-none clause is gone; a throw that states no text does no extra work. Depends: none. Claim: unassigned.
