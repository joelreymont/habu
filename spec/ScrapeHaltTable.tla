---- MODULE ScrapeHaltTable ----
\* The lines of REQUEST, src/lib/scrape/run.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"pacing", "go", "attempting">>,
    <<"pacing", "late", "deadline">>,
    <<"pacing", "stop", "stopped">>,
    <<"attempting", "answered", "answered">>,
    <<"attempting", "not-now", "NEXT-TRY">>,
    <<"attempting", "lost", "NEXT-TRY">>,
    <<"attempting", "rejected", "rejected">>,
    <<"attempting", "local", "broken">>,
    <<"attempting", "late", "deadline">>,
    <<"attempting", "stop", "stopped">>,
    <<"pausing", "go", "pacing">>,
    <<"pausing", "stop", "stopped">>
}
====
