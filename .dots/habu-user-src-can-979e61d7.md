---
title: User source can call the record words on a sealed package
status: open
priority: 4
issue-type: task
created-at: "2026-11-10T15:15:08.215155+02:00"
---

Problem: after `require src/habu/interpreter.f`, user source can call the words the linker replays records with: INTERPRETER:DEF-RECORD (src/habu/interpreter.f:1808), PACKAGE-RECORD (:1158) and PACKAGE-PRIVATE (:1127). `package P public get-current constant W seal-package ;package  : GO ( -- ) s" A" s" A" P:W 0 INTERPRETER:DEF-RECORD ;  GO` opens a definition in the sealed P, and the load then ends with E-VS-UNTERMINATED-DEFINITION, naming GO. The seal test on that path (:1799) asks only about the engine's protected wordlists. Decision: the words become unreachable from user source, and src/habu/linker.f, their only caller, keeps reaching them; they get no second seal test, because the replay must not ask again. Acceptance: no word lets user source write a record into a sealed package; each of the three names is rejected at its own token in load and check, one case each in test/seal.f; a warm build still links. Depends: none. Claim: unassigned.
