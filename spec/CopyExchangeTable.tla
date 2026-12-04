---- MODULE CopyExchangeTable ----
\* The lines of COPY-EXCHANGE, src/lib/pg-rows.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"starting", "wanted", "copying">>,
    <<"starting", "failed", "finishing">>,
    <<"starting", "other", "refusing">>,
    <<"starting", "lost", "closed">>,
    <<"copying", "ready", "turn">>,
    <<"copying", "done", "finishing">>,
    <<"copying", "threw", "settling">>,
    <<"copying", "lost", "closed">>,
    <<"refusing", "cleared", "rejected">>,
    <<"refusing", "lost", "closed">>,
    <<"finishing", "ok", "done">>,
    <<"finishing", "failed", "rejected">>,
    <<"finishing", "lost", "closed">>,
    <<"settling", "cleared", "rethrown">>,
    <<"settling", "lost", "abandoned">>
}
====
