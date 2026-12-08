---
title: "Pass a query's kept constants typed"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:18:11.080453+01:00"
---

Problem: a FILTER's, a BIND's or a walk end's constant that a column's shape keeps still reaches the statement through the shape's in-function, t.txt($k), while a description's own literal is written in the column's type (src/lib/sparql/emit-binding.f +OWN-TYPED? reads only BINDING-LITERAL?). Typed as a parameter, such a constant is unread wherever its use is dropped, and PostgreSQL rejects an unread parameter of a type it cannot infer; its text must also live as long as the plan. Acceptance: these constants reach the statement as $k::type with every parameter read and answers unchanged, a walk end with two escaped constants included. Depends: habu-send-only-the-fb6aef6f.
