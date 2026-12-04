---- MODULE PgPipeTable ----
\* The lines of DRAIN-PIPE, src/lib/pg.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"reading", "kept", "reading">>,
    <<"reading", "aborted", "skipping">>,
    <<"reading", "ended", "NEXT-HEAD">>,
    <<"reading", "sync", "reading">>,
    <<"skipping", "kept", "skipping">>,
    <<"skipping", "aborted", "skipping">>,
    <<"skipping", "ended", "NEXT-HEAD">>,
    <<"skipping", "sync", "skipping">>,
    <<"syncing", "kept", "failing">>,
    <<"syncing", "aborted", "syncing">>,
    <<"syncing", "ended", "syncing">>,
    <<"syncing", "sync", "synced">>,
    <<"failing", "kept", "failing">>,
    <<"failing", "aborted", "failing">>,
    <<"failing", "ended", "failing">>,
    <<"failing", "sync", "synced">>
}
====
