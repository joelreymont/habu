---
title: Bind in-out numbers in com-bind
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T23:01:28.047233+01:00"
---

Problem: tools/com-bind-lib.f:655-663 (IN-CLASS) rejects an [in,out] pointer to anything but VARIANT, and SolidWorks 2020's sldworks.tlb declares the long* Errors and Warnings of ISldWorks.OpenDoc6, ActivateDoc3, IModelDoc2.Save3 and IModelDocExtension.SaveAs [in,out] (measured 2026-12-18 with com-typelib on PULSAR-UA-106), so com-bind cannot bind the calls SWAI's SolidWorks port needs (SWAI dot SWAI-re-implement-swai-66d90770). Acceptance: an [in,out] pointer to an integer, enum, bool, R8 or R4 is taken as an input and answered as an output in parameter order; the generated word stores the input in an OUT-CELL, passes its address and reads it back with READER (e.g. SLD-WORKS-OPEN-DOC6 ( ^ARENA:arena sld-works str n n str n n -- model-doc2 n n )); [in,out] BSTR*, interface** and SAFEARRAY** stay rejected; tools/com-bind-test.f TEST-IN-OUT flips (ClientToWindow bound as ( ^ARENA:arena web-browser2 n n -- n n )) and passes on Windows. Depends: habu-run-src-on-3fdb8c85 (the Windows engine's --load, which com-bind and its test run under; that dot is not yet on master).
