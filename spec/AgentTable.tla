---- MODULE AgentTable ----
\* The lines of TURNING, src/lib/net/agent.f, as <<state, input,
\* next state>>. A test fails unless this file is that table.
Lines == {
    <<"asking", "plain", "running">>,
    <<"asking", "worker", "working">>,
    <<"asking", "ungiven", "limited">>,
    <<"asking", "unknown", "GOING">>,
    <<"asking", "message", "GOING">>,
    <<"asking", "cut", "GOING">>,
    <<"asking", "free", "failed">>,
    <<"asking", "failed", "failed">>,
    <<"running", "more", "GOING">>,
    <<"running", "finished", "done">>,
    <<"running", "halted", "stopped">>,
    <<"running", "failed", "failed">>,
    <<"working", "more", "GOING">>,
    <<"working", "failed", "failed">>
}
====
