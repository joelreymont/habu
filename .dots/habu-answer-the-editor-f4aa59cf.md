---
title: "Answer the editor's requests the LSP rejects"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T13:03:57.670119+01:00"
---

Problem: Joel, 2026-12-10, in Neovim on neubau: "coloring works but LSP keeps reporting error -32602: Invalid Params". Which request is rejected, and whether the server or the editor's request is wrong, is not known yet. Acceptance: the rejected request and its cause are shown from the editor's LSP log; the fault is fixed where it is, with a regression test when it is the server's; opening, moving in and editing a fetcher in Neovim on neubau reports no error. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-lsp
