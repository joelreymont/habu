---- MODULE PgPoolTable ----
\* The lines of BORROW-MACHINE, src/lib/pg-pool.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"asking", "idle", "holding">>,
    <<"asking", "none", "connecting">>,
    <<"asking", "behind", "waiting">>,
    <<"asking", "closed", "ended">>,
    <<"connecting", "connected", "holding">>,
    <<"connecting", "full", "waiting">>,
    <<"connecting", "failed", "ended">>,
    <<"waiting", "handed", "holding">>,
    <<"waiting", "vacated", "connecting">>,
    <<"waiting", "closed", "ended">>,
    <<"waiting", "halted", "ended">>,
    <<"holding", "clean", "ended">>,
    <<"holding", "dirty", "ended">>
}
====
