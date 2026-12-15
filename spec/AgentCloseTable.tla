---- MODULE AgentCloseTable ----
\* The lines of SETTLING, src/lib/net/agent.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"marking", "clear", "closed">>,
    <<"marking", "marked", "awaiting">>,
    <<"awaiting", "cancelled", "closed">>,
    <<"awaiting", "faulted", "faulted">>
}
====
