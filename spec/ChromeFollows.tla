---- MODULE ChromeFollows ----
\* Follows: every step of Chrome that senses an input, a Step, is one line of
\* WAITS (ChromeTable, which src/lib/browser/chrome-test.f keeps equal to the
\* code's table) and moves as that line says. No other step changes the state.
EXTENDS Chrome
T == INSTANCE ChromeTable

\* The lines Step walks, one per state and input: a line the code's table
\* gains or changes fails here until the model steps it, as one it loses
\* fails Follows.
Walked ==
    {<<"first", "ready", "polled">>, <<"first", "quiet", "out">>,
     <<"polled", "ready", "polled">>, <<"polled", "quiet", "out">>,
     <<"polled", "late", "out">>}
ASSUME T!Lines \subseteq Walked

Walks(l) == wait = l[1] /\ seen' = l[2]
Follows ==
    [][(wait' # wait \/ seen' # None) =>
           \E l \in T!Lines : Walks(l) /\ wait' = l[3]]_vars
====
