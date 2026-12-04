---- MODULE PgPoolTable ----
\* The lines of BORROW-MACHINE, src/lib/pg-pool.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"asking", "idle", "resetting">>,
    <<"asking", "none", "connecting">>,
    <<"asking", "behind", "waiting">>,
    <<"asking", "closed", "ended">>,
    <<"connecting", "connected", "holding">>,
    <<"connecting", "full", "waiting">>,
    <<"connecting", "failed", "ended">>,
    <<"waiting", "handed", "resetting">>,
    <<"waiting", "vacated", "connecting">>,
    <<"waiting", "closed", "ended">>,
    <<"waiting", "halted", "ended">>,
    <<"resetting", "ready", "holding">>,
    <<"resetting", "failed", "connecting">>,
    <<"holding", "clean", "ended">>,
    <<"holding", "dirty", "ended">>,
    <<"holding", "broken", "ended">>
}
====
