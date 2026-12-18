---- MODULE ChromeTable ----
\* The lines of WAITS, src/lib/browser/chrome.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"first", "ready", "polled">>,
    <<"first", "quiet", "out">>,
    <<"polled", "ready", "polled">>,
    <<"polled", "quiet", "out">>,
    <<"polled", "late", "out">>
}
====
