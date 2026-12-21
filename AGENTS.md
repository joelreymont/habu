# Habu — checked Forth

Application-specific policy and model workflows stay out of the language core.

## Read first

- Writing Habu: [docs/forth-card.md](docs/forth-card.md), then
  [docs/forth.md](docs/forth.md) at the heading the card names.
- Finding and calling a word: [Find and use a word](docs/forth-card.md#find-and-use-a-word).
- Changing tools, modules or boundaries: [docs/design.md](docs/design.md#writing-and-changing-habu) "Writing and changing Habu".
- Extending existing machinery: [docs/design.md](docs/design.md#machinery-being-replaced) "Machinery being replaced".
- Tests: [test/AGENTS.md](test/AGENTS.md).
- Building a candidate or installing: [docs/bootstrap.md](docs/bootstrap.md#stable-local-command) "Stable local command"; `bin/hb` missing or stale: its "Recovery".
- A native failure: [docs/debugging.md](docs/debugging.md); checked code that misbehaves: its [Debugging the self-hosted standalone](docs/debugging.md#debugging-the-self-hosted-standalone).
- State machines: [spec/README.md](spec/README.md).

## Rules

- The root checkout is one change on `master`'s tip: commit there only what
  lands at once, and `jj new master` whenever `master` moves.
- A warm build never fails or differs where a cold build would not.
- An install is checked by being byte-identical to its candidate, never by
  building again.
- The test suite, the convergence check and a feature's review run once
  before an install, never per change.
- A change to what another repository saves or reads from Habu is installed
  only once that repository's reader is on its main.
- Breaking changes are minimal: a word, construct or effect a consumer uses
  changes only when nothing that keeps it will do, and those that remain
  reach consumers in one install, never one at a time. No language feature
  is removed without Joel's consent. A public word is never removed for
  having no caller: programs may use it later. Loom has fallen behind Habu
  and is not weighed as a consumer.
- Production systems run on Habu: a change that breaks a consumer goes in
  only if necessary, and is justified to Joel before it lands.
- A candidate that rejects code the installed engine accepts (a new check,
  error or removed word) is installed only once Tender's and Zen's suites
  load and pass with it; a consumer it breaks is fixed on its main first.
- No runtime checks: check statically; bounds and other checks are generated
  on demand, never by default.
- No library fixes a count of workers, slots, connections or queued work:
  work runs on its own task and gives back what it takes.
- A machine that coordinates tasks or processes (a pool, a connection's
  life, a call's sends) has a TLA+ spec in `spec/` that TLC checks.
- A change to a file under `src/` or `tools/` runs
  `bin/hb --load test/run.f -- spec-cites` before it lands; a cite it moved
  is updated, comment only, to the line holding the cited text, by
  [spec/README.md](spec/README.md).
- A file under `src/` or `tools/` is one module, by
  [docs/forth.md](docs/forth.md#packages)'s rule "Packages"; a file under
  `test/` opens at most one package. `test/one-package-test.f` fails the suite
  on a breach outside its LISTED ledger.

## Findings

A finding goes where it is checked: a test or a code comment when either can
hold it; [docs/forth.md](docs/forth.md) "Rules learned by rejection" and the
card for a language rule; [docs/bootstrap.md](docs/bootstrap.md),
[test/AGENTS.md](test/AGENTS.md) or [docs/debugging.md](docs/debugging.md)
for a build, test or diagnosis rule; other reference material in `docs/`.
State the rule and the fact that proves it, without dates or narrative;
search and merge before adding. A doc passage that must track code is
deleted and its fact goes into the code's comment. This file holds only
rules; a procedure is a step that names its doc.
