---- MODULE DoesFrameTable ----
\* The lines of DOES-FRAME, src/compiler/native/does-frame.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"idle", "start", "open">>,
    <<"idle", "head", "idle">>,
    <<"idle", "clause", "idle">>,
    <<"idle", "publish", "idle">>,
    <<"idle", "commit", "idle">>,
    <<"idle", "withheld", "idle">>,
    <<"idle", "fail", "idle">>,
    <<"open", "start", "open">>,
    <<"open", "head", "split">>,
    <<"open", "clause", "open">>,
    <<"open", "publish", "open">>,
    <<"open", "commit", "open">>,
    <<"open", "withheld", "open">>,
    <<"open", "fail", "idle">>,
    <<"split", "start", "split">>,
    <<"split", "head", "split">>,
    <<"split", "clause", "split">>,
    <<"split", "publish", "finishing">>,
    <<"split", "commit", "split">>,
    <<"split", "withheld", "idle">>,
    <<"split", "fail", "idle">>,
    <<"finishing", "start", "finishing">>,
    <<"finishing", "head", "finishing">>,
    <<"finishing", "clause", "finishing">>,
    <<"finishing", "publish", "finishing">>,
    <<"finishing", "commit", "idle">>,
    <<"finishing", "withheld", "finishing">>,
    <<"finishing", "fail", "finishing">>
}
====
