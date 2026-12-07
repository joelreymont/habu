---
title: "Decide whether a word may take a declaration word's name"
status: open
priority: 2
issue-type: task
created-at: "2026-11-01T18:56:52.303577+02:00"
---

Problem: a program may define a word named like one of Habu's declaration words, and the mistake shows up far from its cause. `package PV private : VALUE-RECORD ( -- ) ; VALUE-RECORD vb value n END-VALUE-RECORD ;package` defines the private word silently and is then rejected at `vb`, E-UNDEFINED, with help to define `vb`. docs/forth-card.md section 1 lets a word redefine an engine word and says the new word is called as itself, while keywords such as `package` and `create` are E-RESERVED-DEFINITION in every definer; declaration words (VALUE-RECORD, STRUCTURE, ENUM, SUMTYPE, NEWTYPE, DEFTYPE) are in the first group although they read source as the keywords do. To decide: whether declaration words are reserved names too. It matters because reserving them catches the slip at the definition but takes the names from every package, including one that defines such a word on purpose; leaving them free needs an error at `vb` that says which VALUE-RECORD ran. Acceptance: the choice is made and the card states it; the program is rejected either at `: VALUE-RECORD`, naming the declaration word, or at `vb` with a note that PV's own VALUE-RECORD ran; a rejected-program test holds it. Depends: none. Claim: unassigned.
