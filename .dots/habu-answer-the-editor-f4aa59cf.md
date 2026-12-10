---
title: "Answer LSP requests on a document not open"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T13:03:57.670119+01:00"
---

Problem: a request on a document the client has not opened is answered -32602 "invalid params": OPEN-SLOT in tools/lsp-core.f throws E-LSP-NOT-OPEN and READ? answers so. The LSP specification makes a server's ability to fulfil a request independent of whether the document is open. Neovim sends such requests after `:f NAME`, since it opens the new name only at the next write; Joel, 2026-12-10: "coloring works but LSP keeps reporting error -32602: Invalid Params". Joel's Neovim configuration now tells the server of a rename; any other client still meets the fault. Acceptance: a request on a file that is on disk and not open is answered from disk, and one on a file that does not exist says so by name; a regression test beside the LSP's tests shows both. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-lsp.
