---
title: "Finish COM's vocabulary"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:42:41.301728+01:00"
---

Problem: review of COM's words (COM, COM-DISPATCH, COM-TYPELIB, tools/com-bind) found interface handles untyped, VARIANT setters that do not say their type (N>VARIANT, R>VARIANT, UNKNOWN>VARIANT), dual interfaces called through vtables instead of IDispatch::Invoke, more than one call frame, a served IDispatch with no INVOCATION-ARG or COM:FAIL, COM's cells public, no message pump while a task waits, DISP_E_TYPEMISMATCH and DISP_E_PARAMNOTFOUND with no text naming the argument (puArgErr), and src/lib/com-typelib.f:296 testing the literals 2, 3 and 11 inside package COM, which defines VT-I2, VT-I4 and VT-BOOL. Failure text moved into REASON and com-bind's copies of COM's words went already. Acceptance: typed per-interface handles (>X, >X?, X>UNKNOWN, X>DISPATCH, NO-X) and SAME?; typed VARIANT setters and ARRAY@/ARRAY!; one call frame; dual interfaces through Invoke by DISPID; DISPATCH-OBJECT with INVOCATION-ARG and COM:FAIL; COM's cells private; COM:WAIT-UNTIL pumping messages; the argument named in those two failures; com-typelib.f using the VT names; src/lib/com-test.f, src/lib/com-dispatch-test.f and tools/com-bind-test.f pass on Windows. Depends: none. Claim: unassigned.
