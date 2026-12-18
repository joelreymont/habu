---- MODULE DbCommitTable ----
\* The lines of COMMIT-PUBLICATION, src/lib/db.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"staged", "synced", "pages-synced">>,
    <<"pages-synced", "installed", "complete">>
}
====
