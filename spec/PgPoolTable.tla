---- MODULE PgPoolTable ----
\* The lines of BORROW-MACHINE, src/lib/pg-pool.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"asking", "idle", "holding">>,
    <<"asking", "none", "connecting">>,
    <<"asking", "behind", "waiting">>,
    <<"connecting", "connected", "setting-up">>,
    <<"connecting", "full", "waiting">>,
    <<"connecting", "freed", "connecting">>,
    <<"connecting", "failed", "ended">>,
    <<"setting-up", "ready", "holding">>,
    <<"waiting", "handed", "resetting">>,
    <<"waiting", "vacated", "connecting">>,
    <<"waiting", "halted", "ended">>,
    <<"resetting", "ready", "holding">>,
    <<"resetting", "failed", "connecting">>,
    <<"holding", "clean", "ended">>,
    <<"holding", "dirty", "ended">>,
    <<"holding", "broken", "ended">>
}
====
