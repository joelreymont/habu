# Forth Standards (habu)

Start with the [short card](forth-card.md); use this guide for full language
rules. Build and test procedures live in [bootstrap.md](bootstrap.md) and
[test/AGENTS.md](../test/AGENTS.md).

## Checked code and primitive boundaries

- Write ordinary Forth as checked definitions: tools, tests, emitters
  (ELF/Mach-O writers included), build drivers and helpers, source generators,
  cleanup and dispatch code.
- Never add `TRUSTED:` or an unchecked span to bypass a missing checker
  model. Reduce the case and fix the declaration, checker or primitive interface
  at its owner, still rejecting invalid programs.
- A word defined in source takes its type from its definition; an engine
  primitive's entries are its `EPRIM:`/`EPPRIM:` lines in src/habu/prims.f.
  **Primitive effects are assumptions, not proofs**: each entry describes the
  primitive's actual behaviour, with focused coverage through its real call
  path. Renaming a Forth algorithm or unchecked wrapper, or asserting its
  effect, does not make it a primitive.
- An `EPPRIM:` entry belongs to its package: only that package's checked bodies
  call or tick the primitive. Outside the packages its entries belong to, a call,
  `'` or `[']` of it (`patch32`) is `E-UNDEFINED`, in a body and at top
  level.
- Never assert that arbitrary `evaluate` preserves the stack; use typed
  quotations for known callbacks. A checked word evaluates source with
  `evaluate-closed ( str -- )`: the text runs on a guarded data stack of
  its own, must leave nothing and must close every definition it opens
  (measured under **Rules learned by rejection**). The loader and every
  source-generating definer evaluate through it, so a loaded file
  (**Packages**) and a generated declaration are closed programs too. A text's
  top-level code is typed as a body is: with `variable V` and
  `S$ ( -- ^u8 n )`, `s" S$ drop V !" evaluate-closed` is `E-RAW-CELL-PTR`
  at `!` and throws 70 before V changes.

## Naming

- **Our words UPPER-CASE, built-ins as-is**: `RESOLVE`, `MK-CON`,
  `APPLY-EFFECT`; `and`, `cells`, `allot`, `: ;`, `?do`. Never upper-case a
  built-in.
- **Scope pairs are `FOO … ;FOO`**: a new pair that opens and closes a scope
  closes with the opener's name behind `;`, as `SUMTYPE … ;SUMTYPE`, `STRUCTURE`,
  `ENUM`, `VARIANT`, `MATCH`, `package … ;package` (keyword case follows the
  opener). `VALUE-RECORD … END-VALUE-RECORD` and Forth-2012 `BEGIN-STRUCTURE …
  END-STRUCTURE` are sanctioned exceptions, not templates. Never coin `END-FOO`,
  `FOO-END` or `ENDFOO`. ANS control words (`begin … until`, `case … endcase`,
  `do … loop`, `of … endof`), the bare `;` and non-scope `;`-words are
  unaffected.
- **Hyphens, never underscores**, in word and file names (`T-CON`,
  `camera-tracker.f`), ports of underscore-named sources included.
- **Conventional affixes**: predicates end `?` (`TYVAR?`); conversions `>X`
  (`TERM>TAG`); fetch/store `X@`/`X!` (`TV@`/`TV!`); allocate/reset
  `X-ALLOC`/`X-RESET`.
- **Short names**: `buf`, `ctx`, `idx`, `len`; single letters only in a tight
  scope.
- **Locals are lexical and local-first.** A local named `i`, `count` or `dup`
  resolves to the local in its scope; never encode collision workarounds into
  local names. A reference binds a local only in its DECLARED spelling, byte for
  byte, while word lookup stays case-insensitive: `{: text :}` reads `text` as
  the local and `TEXT` as the word, so the local hides the word only in its own
  spelling (`address` is the local, `ADDRESS` the word). `{: i:n :} 0 3 0 ?do
  i + loop` answers three turns of the LOCAL; without the declaration, the loop
  index. A local binds from its group's closer to the end of its scope; names
  differing only in case are two locals; repeated declarations of one spelling
  resolve to the latest live binding; mentions before the closer resolve in the
  preceding scope.
- **Names fold case, and a wordlist holds each once**: a top-level `: dup` is
  rejected (`E-DUPLICATE-DEFINITION`). A package's own word may spell a global
  or an engine word; a public one that does is rejected at a bare call through
  `using` (`E-USING-SHADOW-GLOBAL`), so name it otherwise.
- **A keyword cannot be a definition name.** Every definer (`:`,
  `TRUSTED:`, `KERNEL:`, `create`, `variable`, `constant`, `defer`, …)
  rejects a word a body's compiler reads before it looks a name up (`IF`,
  `DO`, `I`, `LEAVE`, `;match`, `[']`, `{:`, …), a top-level keyword but
  `host` and `target` (`package`, `public`, `using`, `create`, `variable`,
  `immediate`, …), `;`, `:}` and the parsers `char` and `'`:
  `E-RESERVED-DEFINITION`, rc 70, under `--load` and `tools/check.f` alike.
  Lexical locals such as `{: i:n :}` stay legal.
- **A number-shaped name is rejected.** Every definer rejects a name the
  number reader claims, a number out of range included: `: 42` writes
  `E-NUMERIC-DEFINITION` (`number cannot be a definition name: 42`) and exits
  70. Dot-letter
  printers (`.U`, `.INT`, `F.N`) and names such as `1STNZ`, `0<>`, `2DUP`
  remain legal. Interpretation, compilation, `evaluate` and the checker use
  one literal grammar: integer `-?d+ | -?$h+`; float `-?d*.d+`, exactly one
  dot with a digit after it. Thus `.5`, `-.5` and `.0` are floats; `5.` and
  `..5` are words. A decimal float literal of any length reads as the double
  nearest its value, ties to even. A decimal literal too large for a cell, or
  a float one that rounds past the largest double, is still a number and is
  rejected before dictionary lookup: `99999999999999999999` is
  `E-LITERAL-RANGE` at top level. There is no `BASE`, `HEX` or
  `DECIMAL`: write `$ff` for hex, and `.` prints decimal.
- **Engine sources are exempt from the reserved-word rule**: they implement the
  language and define the reserved words themselves. `tools/check.f` does not
  check a file the engine provides (`E-ENGINE-PROVIDED`); rebuilding `bin/hb`
  checks it.
- **Namespaces are wordlists.** A qualified name has exactly one non-edge colon
  (`HB:COUNT`, `PTX:COUNT`, `MAKI:COUNT`): the qualifier names the wordlist, the
  record stores the tail. Write qualifier and tail in one case (`HB:COUNT`).
  Names starting or ending with `:` are ordinary words.

### Packages

**Modules are packages**, wordlist namespaces at file/module scope: new
library, tool, test-support and subsystem code lives in `package NAME` unless
it is a documented core prelude file. Keywords are lowercase; package names,
project words and generated words are uppercase. Helpers go before `public` or after `private`. The
`public` section is the module boundary: the real interface as short domain
words (`TASK:KILL`, `TASK:DONE?`, `PTX:BROADCAST`, `MAP:GET`), without the
package name in the tail unless the domain spelling requires it. Never fake a
namespace with global prefixes (`TASK-KILL`).

**A package is named for its subject**, the format, device or domain its words
act on (`JSON`, `ZIP`, `TASK`), by the name it is commonly called (`STR`,
`FS`, `BUF`) or a short form of its words (`NUMFMT`, OOXML's `numFmt`):
never initials coined for the package (`JR` for the JSON reader), and never
an operation, direction or role on that subject: no `-READ`, `-WRITE`, `-IN`,
`-OUT`, `-READER` or `-WRITER` package. The operation belongs in the word,
verb first: `JSON:WRITE-OBJECT-START`, not `JSON-WRITE:OBJECT-START`;
`JSON:READ-NEXT`, not `JR:NEXT`. One subject's reading and writing words share
its package; a large one spreads across the part files of its directory.
Resolve a tail collision in the word name, never with a new package. A test
package is `<SUBJECT>-TEST`.

**To name a package, start from its words**, since it names a vocabulary:

1. List the words it holds or will hold, and what each does.
2. Say in one sentence what they all operate on. That noun is the name.
3. If a package already has that name, or that subject under another, the words
   belong in it: add them there and make no new package.
4. If no one noun covers the words, they are more than one vocabulary.

Never name it by an adjective or a participle, which tells what one of its words
looks for or answers. Words that file closed tenders, find those like a new one,
link them to it and compare it with them all operate on history: they are
`HISTORY:TAKE`, `HISTORY:SIMILAR`, `HISTORY:RELATE!` and `HISTORY:COMPARE`, not
the packages `SIMILAR` and `DIFFERING`.

**A Habu file is one module**: it defines one package named after the file or,
in a directory named after a package, reopens that package and opens one part
named after the file: `app.f` defines `APP`, and `app/core.f` reopens `APP` and
opens its part `CORE` (the example below). A part is named for a sub-subject,
never an operation. Outside the package no name reaches a part, so a part file
defines any public words of the package in the reopened package, outside its
part. A directory-prefixed package (`APP-CORE`) is a
faked namespace. A build seals each package it bakes, so a file of it left out
of the bake is `E-SEALED-PACKAGE`; a package's files are its file and its
directory's part files, which are baked together, so the package stays whole
and sealed. `test/one-package-test.f` checks the rule under `src/` and
`tools/`; a file under `test/` opens at most one package.

```forth
package HB

: HELPER ( n -- n )
   2 * ;

public

: COUNT ( -- n )
   5 HELPER ;

private

: INTERNAL ( -- n )
   COUNT 1 + ;

;package
```

- `package NAME` consumes the next token, rejects a missing name and a name
  containing `:`, opens NAME's private wordlist and saves the caller's current
  wordlist; definitions are private by default. `;package`, valid only inside a
  package, restores the saved wordlist and leaves no package open in the engine
  or the checker, except after a part. It closes only a package its file or
  evaluated string opened, or one a file or string it ran left open; closing
  its includer's package is rejected `E-PKG-CONTEXT`, rc 70.
- In package A's private section, under no `using` A opened, in the file or
  evaluated string A is open in, `package B` opens B as a part of A, whose entry
  is named by the path `A:B`. Anywhere else inside a package `package` is
  rejected (`E-PKG-CONTEXT`): in a public section, under a using the
  package opened, inside a part, and in a file or string that began inside the
  package, so a file required inside a package cannot open one. A package a
  file or string leaves open is its includer's from then on. `;package` of
  a part reopens A in its private section with A's using floor. Inside A and its
  parts a qualifier `B:X` in a word or a family type, `using B` and a qualified
  definition `: B:Q` name the part `A:B` first, then a top-level package B,
  which the part shadows there, a system package such as MATCH
  included; a qualified definition naming neither makes a top-level package B.
  Outside A no name reaches the part: at top level `B:X`, `A:B:X` and `using B`
  find nothing, and a top-level `package B` is a separate package. A
  `DEFLINEAR` or `VALUE-RECORD` name `B:X` is an exact global spelling, which
  no part shadows. It is rejected while top-level B or any part named B
  declares the family tail X, and while it exists neither may declare X
  (**Declaring your own scalar types**).
- `[package] ( -- str )`: the open package's name, A-Z folded (`a:b` in a
  part), empty outside one; a string literal in a body, kept as `s"` at top level.
- `VOCABULARY:PACKAGE? ( str -- bool )` (`src/lib/vocabulary.f`): whether a
  top-level package of that name is defined, in any case, as `using` would find
  it outside every package; a part's spelling `A:B` answers false. It changes
  no search order and runs on any task, where it sees only the packages defined
  before the task started.
- `public` and `private`, valid only inside a package, switch new definitions to
  the export wordlist and back. Outside code calls a public word as `NAME:WORD`,
  or bare under `using NAME`; plain global lookup never finds it. A private word is visible
  unqualified only while its package is open; `NAME:PRIVATE-WORD` never
  resolves. While a package is open, unqualified lookup tries the private
  wordlist, then the public wordlist, inside a part `A:B` then A's private
  and public wordlists, then the saved global path, then each used public
  wordlist.
- `global`, valid only inside a package, switches new definitions to the
  global wordlist until `public` or `private`; lookup is unchanged, so their
  bodies still call the package's private words. It is how a package
  publishes a bare global word, such as a declaration word a program runs at
  top level: after `global`, `: P-GO ( -- n ) HELP ;` in package P is called
  `P-GO` and `P:P-GO` is `E-UNDEFINED`. Outside a package it is rejected
  `E-PKG-CONTEXT`, rc 70.
- The checker mirrors package scope: certified `private` definitions are visible
  only to later checked code in the same open package, `public` ones as
  `NAME:WORD`; duplicate certified definitions in one active wordlist are
  rejected before runtime.
- Reopening `package NAME` resumes the same public and private wordlists; it
  creates no scope and loads no file. Later blocks call earlier private helpers
  and public words unqualified and add exports. Load order is still dependency
  order.
- `seal-package` is a package keyword beside `public`. Inside a package it
  seals it: reopening it, defining into either of its wordlists or `EXPORT`
  into it is then rejected `E-SEALED-PACKAGE` at the name, rc 70, by the load
  and by `tools/check.f`. Sealing also keeps the package's private words from
  another package's `EXPORT` (`E-SEALED-PACKAGE`). Outside a package it is
  rejected (`E-PKG-CONTEXT`). Like `public` it names no word: in a body
  or after `'` it is `E-UNDEFINED`. A build also seals every package its
  engine files made before it reads program source; an application package
  without `seal-package` stays reopenable. So a stripped program cannot
  require an engine file that opens one of those packages (the compiler,
  linker, interpreter and debugger files); a
  `--repl` build holds them.
- `host` and `target` are the section words
  ([xcomp.md](xcomp.md#host-and-target-words)). At top level a bare `host` or
  `target` where a word of that name is in scope could mean either and is
  rejected `E-KEYWORD-WORD`, rc 70. A public word is called qualified
  (`PKG:TARGET`); a private or global one is renamed; in a body or after `'` the
  token names the word.
- **Qualify only across package boundaries.** In `NAME`'s own files reopen the
  package and use bare names; `NAME:WORD` there is noise. A call into another
  package qualifies (`OTHER:WORD`), imports it with `using OTHER` or reopens it. A subsystem is a few internal
  module packages plus one public-interface package; only truly external code
  writes the qualifier.
- A multi-file package is its file and the part files of its directory:
  `app.f` defines `APP` and its public words, and `app/core.f` reopens `APP`
  and opens the part `CORE` with the helpers `APP`'s words call. Each file
  requires the files whose words it calls and whose types it names, even when
  the loader lists every file in order (`bin/hb --load app/core.f app.f`): a
  listed file that calls another's words without requiring it is rejected with
  `E-UNREQUIRED`:

```forth
\ app/core.f
package APP

package CORE

: HELPER ( -- n )
   9 ;

public

: TWICE ( -- n )
   HELPER 2 * ;

;package

;package
```

```forth
\ app.f
require app/core.f

package APP

public

: RUN ( -- n )
   CORE:TWICE ;

;package
```

- `include path.f` (`s" path.f" included`) loads the file every time and
  records its path, so a later `require` of it loads nothing;
  `require path.f` (`s" path.f" required`) loads once, keyed by
  canonical absolute pathname, so absolute, relative, `.`/`..` and symlink
  spellings are one identity. Both compose source and share no namespace.
  Use `require` for dependencies. Never include a file so two files share
  private helpers; reopening the package does that.
- A loaded file is a closed program: `include`, `require` and `--load`
  run it on a data stack of its own. Its top level starts at `depth` 0, a
  token reaching its includer's cells throws 70, and a file that ends with
  cells on the stack is rejected `E-EVAL-RESIDUE`, so a value crosses a load
  only as a word the file defines. A file that ends inside a definition it
  opened is rejected at its end, as every source is (**Rules learned by
  rejection**), `E-VS-UNTERMINATED-DEFINITION`, so no definition spans a load. A
  load word called while a declaration is open (`FUNCTION:`, `CALLBACK:`,
  `BEGIN-STRUCTURE`) is `E-UNCLOSED` at the declaration's opener, so no
  declaration spans a load either. The program file of `hb prog.f` is a loaded
  file too, so a rejection in it names `prog.f:<line>` and a cell it leaves is
  rejected `E-EVAL-RESIDUE`; a program on stdin is no file and keeps its
  stack.
- **Source roots.** Relative dependencies search the root of the file that
  requires them, then the engine's source root, then the invocation working
  directory, each root once. A named `--load` entry's root is its directory; a
  program run as `hb prog.f` has its own canonical directory, also when started
  through a symlink of another name, and is recorded as loaded, so its require
  of itself is a no-op; a stdin session has the working directory. The
  engine's source root is the working directory when it is a
  Habu tree, else the tree above the engine's executable (found through
  symlinks) when that is one, else the working directory; a program file whose
  first two bytes are `#!` is a command, whose engine's source root is found as
  if the working directory were no tree, and whose relative requires search
  only the requiring file's root and the engine's source root, so one neither
  holds is rejected `E-MISSING-SOURCE`. So an installed `hb` runs from any
  directory, a command loads its own engine's libraries wherever a shell runs
  it, and inside a checkout the checkout is the root of its `--load` entries,
  its other program files and stdin.
  Only `SOURCE-ROOT:ENGINE!` moves it, around one load. Habu's libraries always load Habu's files and an
  application's files load its own: the working directory answers only what
  neither root holds, such as a tree-relative require in an application entry
  below its tree, run from the tree. That entry's tree-relative require of a
  path Habu also has loads Habu's file, so an entry below its tree first sets
  its root to the tree (`s" .." SOURCE-ROOT:ROOT!`), then requires the tree's
  files tree-relative (`src/model.f`): it loads from any working directory,
  and `tools/check.f` checks it and every file it loads. A relative `--load`
  entry or program file is relative to the working directory alone; a dependency keeps the root that resolved it for
  its own loads; an absolute path bypasses the search, and its root is the
  first of the requiring file's root, the engine root and, outside a command,
  the working directory that holds it, else its own directory, so a tree placed
  inside a Habu checkout and required by absolute path resolves its relative
  requires from the checkout's root; the process working
  directory never changes. So `/work/app/main.f` can require `src/model.f`,
  and that file `src/math.f`. Nested loads, file sizes and the loads a file
  makes have no fixed limit.
- SwiftForth's path words, public in package `SOURCE-ROOT`
  (`SOURCE-ROOT:CD`, or `CD` under `using SOURCE-ROOT`), move the current
  path, the first root a relative path searches: `CD <dir>` sets it, relative
  to the current path when relative, and a bare `CD` prints it; `PUSHPATH`
  saves it and `POPPATH` restores it. Inside a load (`--load` or `require`)
  or a `SOURCE-ROOT:WITH` body they act as `ROOT!` does: the scope's end
  restores the path and drops the paths saved in it, and `POPPATH` restores
  only a path saved in the same scope. They never change the engine root or
  the process working directory, and an image cannot be saved with a path
  pushed. A file sets its root with
  `SOURCE-ROOT:ROOT! ( str -- )`, legal at the top level, inside a load
  and inside a `WITH` body: the directory, relative to the current root when
  relative, becomes the current root, and the end of the load or `WITH` scope
  it runs in restores the root that was current when that load or scope began
  (`CD <dir>` is `ROOT!`). `SOURCE-ROOT:FILE-ROOT! ( str -- )` acts as
  `ROOT!` does, but a relative directory is taken relative to the directory of
  the file the innermost load reads, so `s" .." SOURCE-ROOT:FILE-ROOT!` sets the
  same root whoever loads the file. `tools/check.f` follows a top-level call of
  either word right after an `s"` literal and checks on under the root it sets.
  A file scopes a root with
  `SOURCE-ROOT:WITH ( str [ -- ] -- )`, which restores the caller's on
  return or throw; a root that does not resolve to a searchable directory, and
  an image save inside the scope, are rejected by name.
  `SOURCE-ROOT:ACTIVE-SOURCE ( -- str str str )` answers the file the
  innermost load is reading: the path it resolved to, the root that resolved
  it and its bytes; called with no file loading it is rejected `E-SOURCE-ROOT`.
- A build's loader does every load, at a file's top level: a word that loads or
  provides a file is rejected when it runs during a build, so a file that
  scoped its root by loading from a word sets it with `ROOT!` instead. The
  rejection is `SOURCE-ROOT:BUILD-REJECT`, handed the word and the path it got:
  in a build it ends the process, outside one it returns.
  `SOURCE-ROOT:READ-OS` fills only the frame of a file a load is opening, as
  a reader installed with `SOURCE-INPUT:USE` calls it; any other call, in a
  build or not, is rejected. `SOURCE-ROOT:RESOLVE`
  resolves in a build as elsewhere, its known flag there answering for the
  built program's own registry. Fixtures resolve
  against `SOURCE-ROOT:CURRENT$ ( -- ^u8 n )`, never a script argument.
- The files the engine bakes are already loaded: `require` of one, such as
  `require src/core/sha256.f`, is a no-op, and an application's file named like
  an engine file outside the engine's source root stays the application's.
- A package's names are one case-insensitive no-duplicate set (`RESET` and
  `reset` are one tail) across its private and public sections, its reopened
  blocks and every defining word: a second definition is
  `E-DUPLICATE-DEFINITION` at the second, whichever section came first
  ("`RESET` is already defined in this package's private section"), and so is a
  word in the package's `global` section whose tail a private or public word of
  the package already holds, since its bare name would bind that word. A word
  that a `STRUCTURE`, `ENUM`, `SUMTYPE` or `DEFTYPE` generates is one of these
  names: when the name is taken, the declaration is `E-BAD-DECLARATION` at its
  type name, or at `;MUTUAL` for a member. Silent last-definition-wins shadowing
  is always an error. Redefine explicitly: `undefine NAME` retires the active entry and
  clears checker signature, defer-target and control metadata, then the name
  may be reused. Shadowing an outer, global or built-in word from inside a
  package is legal (a different wordlist), a word in the package's own `global`
  section included, and one tail may live in several packages (`APP:RESET`,
  `MK:RESET`). `tools/check.f`'s file scan holds no wordlists, so it cannot
  tell which word a use binds: it refuses a file that defines, or `undefine`s, a
  word spelled `include`, `included`, `require`, `required` or `provided`, in
  any case, and then uses that spelling as a loader (`E-LOADER-FORM`); name the
  word otherwise. A `does>` definer `MK`, or an `EXPORT` of one, also publishes
  its clause as `MK;does` beside it, so another word named `MK;does` in either
  section of the package rejects `MK`, and a later `MK;does` is rejected.
- `EXPORT NAME` inside an open package re-exports an EXISTING word into the
  current section under its own tail: same xt, same checked effect, defer and
  control flags and immediate bits carried, no forwarding body, zero runtime
  cost. `EXPORT EVAL:RUN` in `package MAKI public` publishes `MAKI:RUN`; a bare
  `EXPORT HELPER` in the public section promotes the private `HELPER`.
  `EXPORT PKG:NAME` also takes a private `NAME` of a package that is not
  sealed; an engine package imports a private checker word into its own private
  section this way. A primitive a package owns is one of its private words:
  `EXPORT BOOT:data-base` takes it while `BOOT` is open, its calls typed by the
  primitive's entries. Rejected: an undefined source (`E-EXPORT-UNDEFINED`), a
  keyword (`E-EXPORT-UNDEFINED`), a bare name only a `using` brings in
  (`E-EXPORT-UNDEFINED`: write `EXPORT U:NAME`), a private word of a sealed package
  (`E-SEALED-PACKAGE`), a global primitive such as `dup` (`E-EXPORT-PRIM`), a word the checker
  judges at each use such as `execute` (`E-EXPORT-PRIM`), an internal engine
  word (`E-EXPORT-UNSAFE`), a declaration hb runs under its own name such as
  `ENUM` (`E-EXPORT-UNSAFE`) and a tail the target section holds, or that
  another section of the package holds for a different word
  (`E-DUPLICATE-DEFINITION`). An exported `does>` definer `MK` brings its
  clause along as `MK;does`. A top-level-only definer such as `TASK:+USER`
  exports as itself and stays top level only. Re-exporting a generated
  constructor under a second name is allowed; adding tails INTO a generated
  constructor package is not. `EXPORT` outside a package is rejected
  (`E-EXPORT-NO-PACKAGE`).
- **A process can be sealed to the packages a harness admits**:
  `src/lib/vocabulary.f` states the vocabulary and the rejections.

#### Importing a package's public words with `using`

`using NAME` makes package `NAME`'s **public** wordlist visible to bare lookup
in the current scope without opening `NAME`; `require` loads source and
imports nothing. Prefixing (`NAME:WORD`) and `using` are equal choices: pick
whichever makes the source shorter and clearer, such as `using` in a file that
calls one package throughout.

- `using NAME` consumes the next token and rejects a missing name, a name with
  `:` and an unknown package; it is valid at top level and inside an open
  package. Only the public wordlist joins the search; definitions still target
  the current scope's wordlist. A required file may open `NAME`; when the
  require returns, the consumer is back in its original scope. A file loaded or
  a buffer evaluated while a `using` is open resolves through it, at top level
  and in definitions.
- The scope ends at the matching `;using`, at the enclosing `;package` for a
  `using` opened inside a package, or at the end of the load file, whichever
  comes first; consumer files close explicitly with `;using`. `;using` closes
  the most recent `using`; one with none open is an error. At most 16 usings
  are open at once; a further one is rejected.
- Inside a package `;using` closes only a `using` the package opened; close one
  opened before `package` after `;package`. A `;using` inside the package that
  would close an outer one is rejected as `E-USING-OUTER`, status 70.
- A load file is a using scope the same way: an included file or an
  `evaluate`d buffer closes only the usings it opens. A `;using` in it that
  would close one its includer opened is rejected the same way.
- A bare tail reaches the used public wordlists last, in the lookup order
  under "Packages": the open-package scope silently wins over a used public.
  A tail in MORE THAN ONE used public wordlist is `E-USING-AMBIGUOUS`; the
  same package named twice is not ambiguous. `using` never silently changes
  an existing binding: it is the sole resolver of an otherwise-unresolved
  name, or a hard error.
- An ambiguous tail is rejected at the reference site, naming each used package
  it resolves in; qualify the one meant or rename the collision. Under
  `tools/check.f --all-errors` or `--verify-only` the rejected definition keeps
  its declared effect for later callers and the check goes on to report every
  later rejection; the same holds for the shadow below.
- A bare tail resolving to a GLOBAL while a used package ALSO exports it is
  `E-USING-SHADOW-GLOBAL` at the reference site, naming both candidates
  (`global TOK`, `PKG:TOK`) with arities. So a package whose public tails are
  ordinary verbs cannot be imported: `using TCP4` rejects at the first bare
  `READ`, `WRITE` or `CLOSE`. Qualify the package word (always certifies) or
  rename the collision. The checker enforces this in every checked body, and
  the interpreter at top level and for `'` (status 70, a throw inside
  `evaluate`). A `TRUSTED:` body is rejected the same way.
- The colliding global need not be one the checker knows: an unsigned engine
  word counts. Likewise a word in the open
  package's wordlist wins over a used public even when the checker never
  recorded it, and lacking a signature the reference is then `E-UNDEFINED`.
- Resolution happens at certify time: a call compiled inside a `using` scope
  keeps resolving after `;using`, and saved images carry no using-state. A
  checked body reading a used public certifies; a used private or an ambiguous
  tail is rejected before runtime; certification and execution name the same
  word. A global that appears AFTER a reference was certified does not change
  what it runs; the next reference to that tail is rejected.
- `using` state is file-local: a `using` left open in an included file, or
  aborted by a throw, never leaks to the caller, and a package an included file
  leaves open keeps none of that file's usings.
- **A package word shadows the same-named global or primitive, and nothing
  reaches past it.** Inside `package APP` a bare `open` is `APP:OPEN`; in
  a checked body under `using DOC` a bare `close` is rejected against
  `DOC:CLOSE`. There is no qualifier for the global "" wordlist: reach the
  operation through a differently named word (`FS:OPEN-APPEND-FD`, the primitive's
  sibling `close-rc`) or rename the package word. Operator spellings too: once a
  package defines `@` or `+`, a bare `@` or `+` in its later bodies is the
  package word, whatever its operands; a body compiled before the definition
  keeps the engine word.

### Structures And Enums

New declarations use `NEWTYPE` for an opaque nominal value, `STRUCTURE` for a
record with named fields and `ENUM` for alternatives with or without payloads.
Each registers a whole family at top level and cannot be called inside a checked
definition. Family headers name their type parameters, such as `box<a>` or
`result<a,b>`; a bare name has no parameters. Parameters bind payload types in
their written order. Replace the old integer counts with named parameters:

| Old header | Current header |
|---|---|
| `NEWTYPE rownum 0` | `NEWTYPE rownum` |
| `SUMTYPE result 0` | `SUMTYPE result` |
| `STRUCTURE box 1` | `STRUCTURE box<a>` |
| `ENUM result 2` | `ENUM result<a,b>` |

Compact `ENUM` has no payload fields or parameters. Legacy `SUMTYPE`, `VALUE-RECORD`,
low-level `BEGIN-STRUCTURE`/`END-STRUCTURE` definers and counter enums (`ENUM+`,
`ENUM4+`) still have executable sites; they are migration debt, forbidden in new
code.

```forth
package EXAMPLE
public
NEWTYPE index

STRUCTURE point
   FIELD x n
   FIELD y n
;STRUCTURE

ENUM message
   VARIANT quit ;VARIANT
   VARIANT move FIELD x n FIELD y n ;VARIANT
;ENUM

ENUM color red green blue ;ENUM
;package
```

The grammar; every type, field and variant name is lowercase:

```text
structure-decl  = STRUCTURE type-header header-clause* structure-field* ;STRUCTURE
enum-decl       = ENUM type-header (full-enum | compact-enum) ;ENUM
full-enum       = header-clause* variant-block+
compact-enum    = header-clause* compact-variant+
header-clause   = POLICY policy-name | DERIVE derive-name | OPAQUE
structure-field = field | BUFFER field-name byte-count
field           = FIELD field-name type-expr
variant-block   = VARIANT variant-name field* ;VARIANT
compact-variant = variant-name
```

`BUFFER name N`, N a number literal or a `constant`'s name, above 0, lays N
bytes inline from the next cell; a computed size is bound with `constant`
first. Any other name, a `variable`, a colon word or a value below 1 is
rejected at N (`error[E-BAD-DECLARATION]`). The check reads the value of a
constant hb itself holds, and of one whose source writes it as a number or a
constant's name directly before `constant`; a count naming a constant whose value only the run computes
(`HB constant IDH`, HB a colon word) leaves the declaration and the uses of its
words to the run (`warning[W-CHECK-DEFERRED]`). The record stays whole cells, so
the field after it starts at the next cell boundary past the bytes. `MAKE`
takes one value per `FIELD` and ceil(N / CELL) values of type `n` per `BUFFER`,
in declaration order, and `UNMAKE` answers them; those cells also fill any
bytes past N in the buffer's last cell, which neither clears. Under `DERIVE
addr` the accessor answers a span of the first N bytes. A record too wide to
make is rejected at the clause that passes it (`error[E-BAD-DECLARATION]`), and
nested field types can still make `MAKE`'s effect too deep
(`error[E-BAD-STORED-SIGNATURE]`). A record with a `BUFFER` rejects `DERIVE
eq`, `hash` and `init`. `buffer` is reserved as a family, field and variant
name.

A multi-cell record is one logical value, at top level as in a body. A word that
takes or returns one runs at the prompt: the interpret row carries each
multi-cell value as one item of its type, and a later word whose row takes that
type consumes it. Interpret-mode tick, `evaluate` and a word whose `does>`
clause effect is multi-cell (`64 SPAN-BUFFER: PBUF`, then `PBUF SPAN:LEN`)
follow the same rule. `drop` drops the whole value at the prompt as in a body, a
value a top-level `catch` left stale included (after `' W catch`, `drop` drops
the code, then the value), and rejects a linear one as a body's does, or one of
open width. The engine's other stack primitives do not: a body lowers `dup`,
`swap`, `over`, `2>r` and their kin over a multi-cell value as one bundle, but
at the prompt the primitive moves single cells, so one whose operands hold a
multi-cell value is rejected before it runs; `2 3 DEMO:AT dup` is `E-LAYOUT-VALUE`
at `dup`. So is `constant`, which would take one of
its cells. Consume the value with a word, or move it inside a definition:

```forth
package DEMO
public
STRUCTURE point FIELD x n FIELD y n ;STRUCTURE
: AT ( n n -- point ) DEMO-POINT:MAKE ;
: FIRST ( point -- n ) DEMO-POINT:UNMAKE drop ;
;package
2 3 DEMO:AT DEMO:FIRST .            \ prints 2
```

Inside a checked body a record binds to a local, untyped or annotated with the
family it holds:

```forth
: F ( pt -- n )
   {: p :}
   p PT:UNMAKE drop ;

: ID ( pt -- pt )
   {: p:pt :}
   p ;
```

The local holds the WHOLE value, whatever its cell count, and every reference
reloads every cell, so a named record survives a return, an `if` arm and a loop
body intact. Keep a domain value in one named local while passing it between
words. Project or unmake it when the fields supply the computation;
unchanged-value transport uses the whole local.

An annotation is read by the SIGNATURE type grammar: family arguments (`{:
r:res<n,n> :}`), nested families (`{: o:opt<opt<n>> :}`), the definition's own
declared type variables in a family one cell wide (with `NEWTYPE key<a>`, under
`( key<a> -- key<a> )`, `{: k:key<a> :} k` certifies and keeps the quantifier;
a local over a value whose width a variable leaves open, such as `option<a>`, is
`E-MISMATCH` at `:}`) and the same arity check. The one spelling
only a local has is `{: p:^ :}`, a bare `^` whose pointee is INFERRED from
the captured value; `{: p:^n :}` states it, and `{: p:^ n :}` is two locals,
not a pointee. The annotation is asserted, not decoration: a wrong family, a scalar
spelling (`{: p:n :}` is `E-MISMATCH`, expected: n actual: @pt.tag), a wrong
family argument and a bare tail of a family of arity > 0 are all rejected. The
multi-cell type rationale is `docs/design.md` "Types".

- `NEWTYPE name` registers an opaque nominal cell family, with no
  closer. `NEWTYPE name base`, the base spelled on the name's line, makes the
  family as wide as the base and a type apart from it (`NEWTYPE path str`).
  `=` and `<>` take two values of one family one cell wide that is opaque (a
  bare NEWTYPE, a DEFTYPE, a fieldless STRUCTURE) or holds one field that is
  no `BUFFER` (a NEWTYPE or DEFTYPE over a one-cell base, a one-field
  STRUCTURE), and compare their cells, so one over `r` compares bits
  (`: SAME? ( ticket ticket -- bool ) = ;`); two families, a family and its
  base, ENUM and SUMTYPE values, linear values and wider ones are
  `E-MISMATCH`. `0=` and `0<>` take the same values: any one cell, an opaque
  family's included, but no family of one field and no `nullable<a>`.
  `NEWTYPE name<a,b>` declares two type parameters and takes no base. `SUMTYPE`,
  `STRUCTURE`, and full `ENUM` use the same header syntax. The count
  stays internal; payload types bind the listed names by declaration order.
  Names are distinct letters from `a b c d e g h i j k l m o p q s t u v w x y z`;
  `f`, `n`, and `r` always name concrete scalar types. Parameters may be unused.
  An empty list (`<>`), duplicate name, or malformed list rejects.
- Family identity is the exact `(package, tail)` pair: a package family may
  share a tail with a global family or another package's, even at different
  arities. A qualified token resolves only its package's public entry, inside
  that package too; a bare token resolves the open package's own entry (private
  or public), inside a part `A:B` then A's entry, then the global entry, then
  the public entry of a package `using` opened; two eligible entries at that
  last step are an error, and another package's family needs `PKG:tail` or an
  import. So adding `MEM:span` cannot change what a top-level `span` means.
  Same-package duplicates, reserved grammar names and foreign private entries
  reject.
- `STRUCTURE name[<params>] [ header… ] FIELD f type … ;STRUCTURE` declares a
  single-shape record with named fields in declaration order, deepest field
  first on the stack. A structure with fields generates sealed `MAKE`/`UNMAKE`:
  `PKG-FAMILY:MAKE` in the constructor namespace for a public package family,
  `FAMILY-MAKE` in the declaring package's private wordlist for a private one.
  The header `OPAQUE` keeps a public family's type nameable from every package
  and gives its generated words — the pair and every `DERIVE` member — the
  private placement: `STRUCTURE box OPAQUE FIELD x n ;STRUCTURE` in `package
  OP` defines `BOX-MAKE` / `BOX-UNMAKE` as OP's private words, reserves no
  `OP-BOX:` namespace, and another package builds a `box` through the words OP
  defines over them; a cast that asserts one is the caster's claim. A
  fieldless structure is an opaque cell family with no generated constructor
  or destructor.
- Full `ENUM name[<params>] [ header… ] VARIANT v FIELD f type … ;VARIANT … ;ENUM`
  declares named alternatives with named payload fields; a variant may have
  none. Its tag is its declaration order; generated constructors feed an
  exhaustive `MATCH … ;MATCH`.
- Compact `ENUM name [ header… ] v0 v1 … ;ENUM` declares payloadless variants
  from bare names, with implicit arity zero; never mix it with `VARIANT` blocks.
- Each `DERIVE` names one feature; repeat it for more (`DERIVE eq DERIVE hash`).
- `POLICY`, `DERIVE` and `OPAQUE` headers precede the first field or variant: after the
  family header;
  repeating a feature rejects; `OPAQUE` is `STRUCTURE`-only, once, and needs a
  package and a field. `DERIVE addr` on a structure with fields
  generates typed field-address accessors plus `AT`, and `BYTES` and `CELLS`
  when the family's width reads none of its parameters; otherwise
  `[type] F<args> width>n` gives an instance's size. Under it a field named
  `make`, `unmake`, `at`, `bytes`, `cells`, `eq`, `hash` or `tag` is rejected
  (`error[E-BAD-DECLARATION]`): those member names are generated. A global
  public `point` with `FIELD x n` gains `POINT:X ( ^point -- ^n )`,
  read and written with the field type's ordinary checked operations; a
  `BUFFER b N` field's accessor answers its bytes as a span,
  `( ^point -- SPAN:span<u8> )` of N bytes
  (`docs/design.md` "Families and layout policies" gives the layout
  policies). A `FIELD` of `u8`, `char`, `bool`, `u16` or `u32` takes 1, 1,
  1, 2 or 4 bytes at that alignment, every other field whole cells, and the
  record ends at a whole cell; `BYTES`, `CELLS`, `AT` and `[type]` give that
  storage size. `@` and `!` of a whole record move each field at its place.
  `DERIVE init` rejects a record with such a field. A call of a field
  accessor or `AT` on a known instance uses that instance's layout. On an
  open receiver, a type variable the field's offset or `AT`'s stride reads
  as storage is at most one cell wide, and each variable the number reads is
  held to the least width (any, 2 bytes, 4 bytes or a cell) at which the
  number stays the declared one with the variables after it at their
  narrowest; a word compiled over an open receiver rejects a call that binds
  one narrower or wider. An open receiver whose known arguments already move
  the number is rejected.
  `DERIVE eq`/`DERIVE hash` on an
  arity-0 family generate those operations; compare an enum with its family's
  derived `EQ`, never raw `=`. `DERIVE tag` on an arity-0 enum whose variants
  carry no payload adds `PKG-FAMILY:TAG> ( n -- family )`, the inverse of the
  `PKG-FAMILY:TAG ( family -- n )` (the variant's declaration order) that any
  `DERIVE` on an enum generates; a number that is not one of the enum's tags
  throws `TYPE-DECL:E-ENUM-TAG` (-9880). `DERIVE name` on an arity-0 enum,
  payload variants included, adds `PKG-FAMILY:NAME$ ( family -- str )`, the
  variant's name as its declaration spells it. A public `STRUCTURE`'s `MAKE`/`UNMAKE` let any package
  rebuild it with any field values; an owner that validates its fields
  declares `OPAQUE`.
- `POLICY` takes `stack-cell-tag` (the default), `packed-tag` or `niche-null`;
  `boxed` is `E-TDECL-POLICY` ("layout policy not yet supported").
  `niche-null` takes one shape, an empty variant then one holding a single
  `^` field, and rejects any other (`E-TDECL-POLICY`,
  "niche-null needs an empty variant, then one pointer field"). A `SUMTYPE`
  payload naming the family being declared (inline, through `^` or
  bare) is `E-TDECL-RECURSIVE` under every accepted policy, and a payload naming a family not yet declared is
  `E-TDECL-PAYLOAD`, which also keeps a `SUMTYPE` out of mutual recursion.
- A `STRUCTURE` field or `ENUM` payload may name its own family only as a
  pointee: inside `^`, as a linked record does
  (`STRUCTURE node FIELD id n FIELD next ^node ;STRUCTURE`), or as the argument
  of a family that holds it only beneath `^` (`FIELD next nullable<node>`,
  `FIELD s SPAN:span<node>`). Named by value or as an argument a family holds
  by value (`FIELD o option<node>`), it is `E-TDECL-PAYLOAD` (7109), and so is
  such a pointee when the family holds a linear value, as any pointer to a
  linear value is.
- `MUTUAL a b … ;MUTUAL` declares structures that point at each other: it
  lists the families, each `name` or `name<params>`, then holds one ordinary
  `STRUCTURE … ;STRUCTURE` per listed family, in any order, as one
  declaration, so every family and generated word appears at `;MUTUAL` or
  none does:
  `MUTUAL node link STRUCTURE node FIELD id n FIELD first ^link ;STRUCTURE STRUCTURE link FIELD owner ^node FIELD next ^link ;STRUCTURE ;MUTUAL`.
  A member whose `;STRUCTURE` has not been read is named only as a pointee
  (`^link`, `nullable<link>`); by value it is `E-TDECL-PAYLOAD` (7109). A
  closed member is an ordinary family.
  A pointer to a member that holds a linear value is rejected at its field
  when that member is closed and at `;MUTUAL` otherwise. A fault found as
  `;MUTUAL` makes a member's words, such as a generated word already defined
  or a constructor package name a part already bears, also stands at
  `;MUTUAL` and names the member. A pointer to a member with a scope or region
  parameter is rejected at the pointee's name: in the pointer's own field
  when that member already takes one, else in the member's field that first
  uses a parameter as a scope or region.
  An `ENUM` or `SUMTYPE` is not a member.
- **`construct family variant` builds a variant inside the owning package.**
  Its two operands are read before locals and dictionary lookup, so they never
  resolve as either, and fold case like other body tokens. The family must
  belong to the active package (top level owns the global one) or, inside a
  part `A:B`, to A, public or private, and be a sum or enum; a `PKG:family`
  operand and any other package's family are rejected (`hb: construct:
  unknown family: SHAPE:result`), so other packages use the generated words.
  The effect is the generated constructor's. At run time a constructor leaves
  its payload cells, pushes `M-p` zero cells (`M` the family's widest payload,
  `p` this variant's), then the tag. A `niche-null` family pushes no tag: its
  value is one cell, the pointer, or zero for the empty variant.
- **`MATCH family` is the only eliminator.** Each variant is named in exactly
  one `OF … ENDOF` arm, which starts with that variant's payload on the stack;
  there is no default arm (`E-MATCH-NONEXHAUSTIVE`, `bad match: missing
  variants: blue`, with a `missing_variants` JSON field), and the outputs of
  the arms that continue must unify (`E-MATCH-BRANCH-JOIN`). The scrutinee's
  whole bundle must be on top of the data stack (`E-MATCH-SCRUTINEE`); a value
  whose width reads a family argument that is still open is
  `E-MATCH-OPEN-ARGS`; and `MATCH` in a `[: ;]` quotation is
  `E-MATCH-QUOTATION` ("quotation rows cannot carry a scrutinee"), because
  a quotation's row is inferred forward. The family resolves as a bare word
  does in a signature (own package, globals, `using` imports, or `PKG:tail`):
  whatever is nameable can be matched, unlike
  `construct`.
  This program prints 5, 4 and 3:

  ```forth
  package SHAPE
  public
  ENUM result<a,b>
     VARIANT ok  FIELD value a ;VARIANT
     VARIANT err FIELD error b ;VARIANT
  ;ENUM
  : CHECK ( n -- result<n,n> )
     dup 0< IF SHAPE-RESULT:ERR ELSE construct result ok THEN ;
  : >CODE ( result<n,n> -- n )
     MATCH result
        ok OF ENDOF
        err OF negate ENDOF
     ;MATCH ;
  ;package
  : SHOW ( n -- ) SHAPE:CHECK SHAPE:>CODE . ;
  : VIA ( -- SHAPE:result<n,n> ) 3 SHAPE-RESULT:OK ;
  : T ( -- ) VIA SHAPE:>CODE . ;
  5 SHOW -4 SHOW T
  ```
- The other match and construct codes: `E-MATCH-UNKNOWN-FAMILY`,
  `E-MATCH-FAMILY-KIND`, `E-MATCH-FAMILY-MISMATCH`, `E-MATCH-UNKNOWN-VARIANT`,
  `E-MATCH-DUPLICATE-VARIANT`, `E-MATCH-MISSING-OF`, `E-MATCH-STRAY`,
  `E-MATCH-UNTERMINATED`, `E-CONSTRUCT-UNKNOWN-FAMILY`,
  `E-CONSTRUCT-FAMILY-KIND`, `E-CONSTRUCT-UNKNOWN-VARIANT`,
  `E-CONSTRUCT-UNTERMINATED`. Each carries a repair class.
- **A linear payload makes the sum linear**, transitively through nesting:
  `lopt<lq2<ltok,n>>` is one linear unit.
  Constructing consumes the payload once; copying or dropping the sum, or
  losing the payload (`LOPT:NONE` where it was live), rejects. `MATCH`
  consumes the sum and gives the arm the payload once, which the arm must
  consume: re-mint it or call its destructor.
- **`nullable<a>` is an address of an `a` or none, in one cell**, built in,
  so every file names it with no require: `NULLABLE:SOME ( ^a -- nullable<a> )`
  (`src/lib/adt/nullable.f`) stores the address, `NULLABLE:NONE` and zero-filled storage
  are zero, and `MATCH nullable` with `none` and `some` arms is the only way to
  the address; a `some` of a null pointer matches `none`.
- **A `FUNCTION:` result or input declared `nullable<u8>`** is the C pointer
  as a `nullable<u8>`: NULL is `none`, and an input passes NULL for `none`.
- **A `FUNCTION:` input declared `str`** passes its base and its byte length
  as two C arguments.
- **`READ-ONLY` between a `FUNCTION:` signature and `;FUNCTION`** says that the
  C function changes no file, process or signal and nothing another process
  sees: `FUNCTION: FSTAT fstat ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION`. Writing
  this process's own memory is allowed. The checker takes it on trust, as it
  does the signature, and a check runs such a word; a word that calls any other
  C function is one that acts outside the process.
- **A public, non-`OPAQUE` package family's generated words are
  `PKG-FAMILY:TAIL` with every hyphen in the package and family names
  doubled**: an `ENUM read-result` in `package TCP4` constructs its `data`
  variant through `TCP4-READ--RESULT:DATA`; a `STRUCTURE captured` in
  `package PCAP` unmakes through `PCAP-CAPTURED:UNMAKE`. A public family in
  part `A:B` makes them in the part `A:B-FAMILY` of A, spelled `B-FAMILY:TAIL`
  and reached inside A only: `STRUCTURE inner` in `package AA package BB`
  makes through `BB-INNER:MAKE` inside AA. A part bearing the name of the
  constructor package of its own package's public family (`package QZ-PT`
  inside QZ, which declares `pt`) is rejected whichever comes second: the
  family at its name (a `MUTUAL` member at `;MUTUAL`), or `package` at its
  name with `E-CTOR-PROTECTED`.
  A private family's are `FAMILY-TAIL` in its package's
  private wordlist: `ENUM shade DERIVE tag dark light ;ENUM` in a private
  section gives `SHADE-DARK` and `SHADE-TAG>`, which no other package reaches.
  `SIGNAL-RESULT:SIGNAL` and `SIGNAL:SIGNAL` are both `E-UNDEFINED`. Stack
  effects and `MATCH` name the family `PKG:family` (`( -- TCP4:read-result )`,
  `MATCH TCP4:read-result`); a body inside the owning package writes the bare
  family name in `MATCH`.
- **An OPEN family instance is placeable.** `STRUCTURE pair<a> FIELD base ^a
  FIELD len n ;STRUCTURE` is two cells for every argument, so `: SKIP ( pair<t>
  n -- pair<t> ) …` compiles exactly like the `pair<u8>` row, and so does a row
  carrying an open instance of a family whose parameter is a payload cell
  (`FIELD it a`) below another value.
- **A stored record takes only what memory holds.** A layout family's type
  behind a pointer or in a family argument the family's width does not read
  (`nullable<a>`'s, a NEWTYPE's, a STRUCTURE's phantom) is stored, so a
  variable in it in a word's, `defer`'s or quotation row's effect, a phantom
  one included, takes the restriction `[type]` gives it:
  `( ^plan2<p> -- ALLOC:region<p> ) PLAN2-RG @` loads, a caller binding `p` to
  a type that may hold a linear value is `E-CAST-LINEAR`, and one binding it to
  a type that hands out an atom or a width, a bare region atom aside, is
  `E-CAST-CLASS`. A concrete argument is checked where `@` or `!` meets it
  (`E-LINEAR-MEMORY`). A cast keeps its own rule below, and no storage is
  declared with a type variable (`TYPED-VARIABLE V ^plan2<p>` is
  `E-BAD-STORAGE`).
- `CAST: NAME ( source -- destination )` declares a checked retype: a reader
  keyword with no body and no `;`, publishing `NAME` as an identity whose call
  sites emit nothing. A conversion that can reject is a checked word that
  throws, then the cast. The checker's rule, in rejection order:
  - Every family named is declared, visible and applied to its declared
    number of arguments (`E-CAST-FAM`): `( n -- box )` for a
    one-parameter `box` is rejected by name, not by a later death.
  - Any other signature fault, bad syntax or a bare `^`, is rejected as a
    `defer` with that signature is (`E-BAD-STORED-SIGNATURE`). The first
    fault names the class, so `( ^ -- box )` is this reject, not
    `E-CAST-FAM`. An output scope or region variable no input supplies, when
    it is the only fault, is left to the scope rule: it is the shape of a view
    pack.
  - A scope or region variable, a quantifier-bound variable, a scope, or a
    read view, mutable view or loan field anywhere in either row would erase
    or introduce a scope dependency (`E-CAST-SCOPE`).
  - The exception is a view representation cast: it retypes one view,
    `read-view<p,q,T>` or `mut-view<p,q,a,T>`, as the two cells that represent
    it, `^u8 n` (base and length), or back, over the same tail, or retypes
    a callback on the view as one on its two cells. Producing a
    view is C2-MEM's: the pack `( ^u8 n -- V )`, the callback pack
    `( [ V -- ] -- [ ^u8 n -- ] )`, whose result packs the two cells it is
    called with into the view its callback takes, and the mut-view unpack
    `( mut-view<p,q,a,T> -- ^u8 n )`, which takes the raw address of an
    exclusive view, are declared only in package C2-MEM's private section.
    Each callback takes one value over its implicit tail and leaves nothing;
    a named tail, any other callback shape, or the reverse direction is
    `E-CAST-SCOPE`.
    Any package may declare the read-view unpack `( read-view<p,q,T> --
    ^u8 n )` in its private section: the projection erases the type and can
    neither widen bounds nor forge a scope. The element T is a cast term: a
    type variable or a linear type in it is `E-CAST-LINEAR`. A pack's scope and region
    variables are free in its input and, like any callee's, instantiate
    fresh at each call; a callback pack's bind to the callback it is given.
    The cast takes an unqualified name: a qualified name selects that
    package's public wordlist and would publish the boundary.
    That, and every other cast with a view, public or private, is
    `E-CAST-SCOPE`, except that a view representation cast in a private
    section meets the element rules first: a qualified unpack, or a pack,
    callback pack or mut-view unpack outside C2-MEM, whose element breaks one is
    `E-CAST-LINEAR`.
  - Each side is one term over the same stack tail (`E-CAST-ARITY`);
    a layout value wider than a cell is one term per cell. The emitted identity
    preserves the tail, so `( R n -- R u8 )` is valid and `( R n -- S u8 )`
    is rejected.
  - A cast term is one machine cell: a con, a width-1 family, a pointer, or a
    quotation. An atom, or a pointer to one, on either side, and an atom in an
    introduction position of either side, are `E-CAST-CLASS`, except a bare
    `xt` input: a cast may take a primitive's token but never yields one.
  - Where the output holds a pointer or a quotation, each input row that ends
    in a row variable meets, at the same place in the output, a row ending in
    that variable with as many cells, else `E-CAST-CLASS`: `( [ R -- S ] -- [
    n -- ] )` and `( [ R -- R ] -- [ R n -- R ] )` are rejected, `( [ R n -- R
    ] -- [ R ^n -- R ] )` loads.
  - A type variable or a linear type anywhere in either term, behind a
    pointer, in any quotation row or in a layout's members, is
    `E-CAST-LINEAR`: a `STRUCTURE` field `[ -- lease ]` carries the lease
    through the cast on either side.
    A quotation whose input and output rows end in different tails, such as
    `[ R -- S ]`, hands out values it never took, so in a cast's output, in a
    view cast's element on either side, in a storage declaration's type, or
    bound to a stored variable as below, it counts as one that may hold a
    linear value. Elsewhere in a
    cast's input it is read and never handed out, so there, where the output
    mints no pointer and no quotation, it is any quotation: `CAST: XT>N ( [ R
    -- S ] -- n )` reads any word's cell.
    A variable that occurs only where a type is stored, behind a pointer,
    one in a quotation's row included, or in a family slot the family's
    width does not read, is admitted:
    `CAST: >ELEM ( ^u8 -- ^t )` in a private section loads. Every type
    later bound to `t`, at a call or through a word that passes `t` on, is
    checked as a closed cast's pointee: one that may hold a linear value is
    `E-CAST-LINEAR`, an atom or a width `E-CAST-CLASS`, except a region
    atom: a region names where an allocation lives, so memory may hold it,
    as a record's region variable (`^VEC:vector<node<q>>`). The restriction is
    saved with each effect that carries `t`, and a word's recursive calls
    meet the restrictions its whole body gives `t`. `is` rejects a callable
    whose variable takes only stored types into a cell whose
    variable takes any type (`E-CAST-LINEAR`).
    A view cast's element follows the same rule, so `( read-view<p,q,t> --
    ^u8 n )` is rejected; a scope or region variable binds a scope or a
    region, never a value, so one inside the element, such as the `i` of
    C2-MEM's `mut-view<p,i,a,init<i,owner-state>>`, is admitted.
  - A cast into another package's cell family or `OPAQUE` structure is the
    writer's claim, which the checker does not prove: `CAST: >SLOT ( n --
    slot )` outside `package DOC` is admitted, as is a private `( ^u8 --
    ^OP:box )` outside `package OP`.
  - A cast that makes an `ENUM` or `SUMTYPE` value from a cell is
    `E-CAST-CLASS` in every package, the family's own included: as the output,
    as what a quotation it hands out returns, as a by-value layout's member,
    or, when the cast hands out a quotation by value, as what the source's
    consumed rows are fed. A layout's argument counts only through its
    members, so a phantom one does not, and a niche-null sum such as
    `nullable<a>` has no invalid tag. A type variable that takes no linear
    value is rejected at the same places, since a caller may bind it to an
    enum. An enum is made from a number by its `DERIVE tag` `TAG>`, a sum by
    a variant's constructor. A private view of storage, `( ^u8 -- ^rec )`
    over a record that holds one, is a pointer mint: its writer vouches for
    the stored tags as for the pointers.
  - A pointer or a quotation in an introduction position is a class mint and
    is declared only in a package's private section (`E-CAST-MINT`), under a
    bare name: a qualified `CAST: Q:FORGE ( n -- ^u8 )` there publishes
    `Q:FORGE` past the section and is `E-CAST-MINT` too.

  The introduction positions are where the destination hands out a value: the
  term itself, a pointer's pointee, every position in it (a read yields it
  and a write feeds it), a layout family's arguments and its members (every
  field and variant payload, instantiated over those arguments: a field
  projection or a `MATCH` arm) and a quotation's produced rows (a call),
  recursively. A layout's fields carry its rules down: after
  `STRUCTURE pfbox FIELD p ^u8 ;STRUCTURE`, `CAST: >PFBOX ( n -- pfbox )`
  is `E-CAST-MINT` outside a private section. A layout that points at its own
  family is read once per instance. A quotation's consumed rows flip the
  direction, so `( n -- [ extent-a -- ] )` introduces no atom and
  `( n -- [ [ extent-a -- ] -- ] )` introduces one (`E-CAST-CLASS`). A
  `fresh-region-*` in a layout family's argument of the output, by value or
  beneath a pointer, is the writer's claim: ALLOC's private `( ^allocator --
  region<fresh-region-q> )` names a new region per call; any other atom there
  is `E-CAST-CLASS`. The source's consumed rows and pointees are introduction positions too, since
  the result's caller feeds them or writes through it:
  `( [ xt -- ] -- [ n -- ] )` and `( [ xt -- ] -- n )` are
  `E-CAST-CLASS`, as is a width there, while
  `( [ n -- width<n> ] -- [ n -- n ] )` reads the width the source produces.
  A cell family's arguments are phantom and introduce nothing. Projections out
  (`fam -- n`, `^t -- n`, `[ … ] -- n`, `box<^u8> -- n`, `pfbox -- n`)
  need no private section.
- `LINEAR: NAME ( payload -- PKG:tok )` mints a `DEFLINEAR` token and
  `LINEAR: NAME ( PKG:tok -- payload )` erases one: the reader-keyword shape of
  `CAST:`, an identity at its call sites, and the one checked way to make a
  token from a payload or erase one back into it. It is parsed and rejected as
  a cast is first (`E-CAST-FAM`, `E-BAD-STORED-SIGNATURE`, `E-CAST-ARITY`),
  then by its own rule:
  - One side is a linear type and the other its payload, a non-linear con, or
    a pointer chain ending at one or at a record (a STRUCTURE or `str`) that
    holds no linear value, quotation, type variable, atom or width
    (`E-LINEAR-PAYLOAD`): two tokens, no token, a type variable, a family by
    value or a non-record family, a quotation or an atom is rejected.
  - The current package declared the linear type (`E-LINEAR-OWNER`) or,
    inside a part `A:B`, A did.
    `DEFLINEAR` records the package it runs in, and one declared at top level
    has no owner, so nothing mints it.
  - The declaration has an unqualified name in that package's private section
    (`E-LINEAR-SCOPE`). A qualified name would publish into a public
    wordlist even while the declaring package is private.
  - The input and output stack tails agree (`E-CAST-ARITY`), because
    the emitted identity changes only its explicit payload or token cell.

  After `LINEAR: MINT ( ^n -- PKG:tok )` and `LINEAR: ERASE ( PKG:tok --
  ^n )`, the owner's checked words compose the two, `: PEEK ( PKG:tok --
  PKG:tok n ) ERASE dup @ swap MINT swap ;`, and its public words hand the
  token out and take it back; a caller holds it under the linear rules.
  `CAST:` still rejects a linear term, in the owner too (`E-CAST-LINEAR`).
- Type, field and variant names are lowercase where a declaration, a stack
  effect, `construct` or a `MATCH` arm names them (`( -- TCP4:read-result )`,
  `data OF`); generated and project words are uppercase, a variant's
  constructor included (`TCP4-READ--RESULT:DATA`, `SHADE-DARK`).
- **Raw storage holds neither an address nor an execution token**: a
  `variable`, `create` or `constant` cell rejects both (`E-RAW-CELL-PTR`); see
  **Raw storage never holds an address** and **An undeclared cell holds no
  execution token** for the declared forms.
- **A definer that only wants a type writes an EMPTY `does>` clause**: on a
  fresh word it is elided, so a read costs one load. A clause of `CAST:`
  words only counts as empty; `0 ptr-field` in the clause is a body and pays
  a call, a branch and a frame per read.
  Outside a `TRUSTED:` definer, such as `src/core/pointer-storage.f`'s, the
  cell is raw storage (**Raw storage never holds an address**): the clause
  cannot declare it holding an address, code, a nominal value or a linear
  token. Under `TRUSTED:` the cell stays cell-wide storage, so
  `does> ( -- ^bool ) ;` is rejected.
- **A definer may replace another definer's `does>` clause.** Calling the inner
  definer creates the word; a nonempty outer clause then replaces its behavior
  and declared effect. Minimum input depth and the interpret-mode wide-value
  guard follow the replacement effect, including zero inputs or a scalar result.
  An empty replacement removes the earlier clause and restores the created
  word's original body.
- **A definition holding `does>` creates the word its clause acts for.** Its
  head calls `create`, or a definer whose created effect the checker knows,
  before `does>` and before any `if`, loop, `case`, quotation, `exit`, `leave`
  or `recurse`. Otherwise the load and `tools/check.f` reject the definition
  at its `does>`, `E-DOES-UNCREATED`, rc 70, `` `does>` needs a word this
  definition creates ``; a `does>` word that patches a word made earlier is no
  part of the language. A head that, between `create` and `does>`, retires its
  new word (`XREF:UNDEFINE-NAME`) or runs a caught failing `evaluate` that
  created one leaves `does>` none, and the kernel stops it, `E-DOES-UNCREATED`,
  rc 70.
- **A `STRUCTURE`, `ENUM`, `SUMTYPE` or `MUTUAL` body is parsed by its
  definer.** It takes `\` and `( … )` comments as code does, on the load and
  in `tools/check.f`: a comment beside a `FIELD` or `VARIANT` line declares
  nothing. An unclosed `(` runs to the end of the input and is rejected
  `E-UNTERMINATED-COMMENT`, on the load and in `tools/check.f`.
- **A `FIELD` holds a value, not a body.** A payload is a type expression
  (letter param, concrete cell type, `^T`, closed arity-0 family, applied
  family such as `option<n>`, or a quotation `[ in -- out ]`). A quotation
  field is one execution-token cell; `MAKE`/`UNMAKE`, whole-record storage
  and a `DERIVE addr` accessor preserve its exact effect, so
  `FIELD handler [ request response -- ]` yields `^[ request response -- ]`
  and `@ execute` checks the call. A whole record stored in a
  `TYPED-VARIABLE` keeps its quotation callable after image restore.
- SwiftForth-style relocatable list words (`@REL`, `!REL`, `,REL`, `>LINK`,
  `<LINK`, `CALLS`) are outside the checked surface. Use structures for node
  layout, arrays and maps for collections, `case/of/endof/endcase` for dispatch
  and checked execution vectors for late binding.

#### State machines

Code whose outcomes cannot all be seen in one place is a state machine: steps
that repeat or retry, phases, a half-done change to undo, an exchange with a
process or a service. Its signs are a catch that decides what happens next, a
value set in one place and tested in another, and a branch on a status read
back. A change to code that shows them first turns it into a table, and adds
no branch to code that is not one. One call whose outcome picks one action, a
loop over rows, or a run of steps that each go on or stop stays plain code. A
table names every state and input, so the checker refuses a missing
transition (below), which branches spread over words never get.

`FSM:DEFINE` (`src/lib/fsm.f`) reads a state table and builds checked words
from words it found:

```text
DEFINE <NAME> ( <ctx> ) <states> <inputs>
   IN <state> <SENSE>
      <input> <ACTION> <NEXT>
      …
   IN <state> <SENSE> ( <row-inputs> )
      <input> <ACTION> <NEXT>
      …
   FINAL <state> <ACTION>
;DEFINE
```

`<ctx>` is the type of the machine's one-cell context, copied into every
generated effect; `<states>` and `<inputs>` are compact `ENUM`s, `<states>` of
the open package. `IN` opens a state's row: SENSE is `( <ctx> -- <inputs> )`,
with `<inputs>` the row's own ENUM when it names one in `( … )` after SENSE,
else the header's. A state whose SENSE answers only some of the machine's
inputs names an ENUM of just those, so it gives no line for an input it never
gets, which could only throw. Each line names an input, an ACTION
`( <ctx> -- )` or `-` for none, and a NEXT: `>state`, any token starting with
`>`, for a fixed next state, else a word `( <ctx> -- <states> )` that picks
one. `FINAL <state> <ACTION>` ends a run in that state. DEFINE builds a word
`<NAME>/<state>/<input> ( <ctx> -- )` for each line's ACTION,
`<NAME>/<final> ( <ctx> -- )` for each `FINAL` row,
`<NAME>/<state> ( <ctx> -- <states> )` for each `IN` row, then the step word
and the machine; `src/lib/fsm.f`'s header states their bodies.

`<NAME>-STEP ( <ctx> <states> -- <states> bool )` makes one move. From an
`IN` state it runs SENSE, the line's ACTION and NEXT and answers the next state
and false, a `FINAL` state included; from a `FINAL` state it runs the row's
ACTION and answers the same state and true. `<NAME> ( <ctx> <states> -- )`
steps until a step answers true, so it runs one `FINAL` ACTION, also when
started in a `FINAL` state. A caller that feeds one event at a time calls
`<NAME>-STEP` and keeps the state it answers. A table needs no `FINAL` row; its
`<NAME>` then runs until a callback throws.

An ACTION of `-` builds no line word. Every ACTION runs in a word declaring
`( <ctx> -- )`, so the checker holds it to that effect, and that word ends its
arm except before a NEXT word, so an ACTION that never returns (a rejected pair
or a failure end) loads on a `>next` line or a `FINAL` row, and so does a state
whose every line rejects. Two shapes fail the load with `E-DEAD-CODE`: an
ACTION that never returns before a NEXT word, at the NEXT word after its line
word, and a machine none of whose arms returns (every IN row's lines reject and
every FINAL's ACTION never returns), at the `swap` after `<NAME>-STEP`'s
`;MATCH`. The words land in the package and section DEFINE is called in, so
`<NAME>/<state>`, `<NAME>/<state>/<input>`, `<NAME>/<final>` and
`<NAME>-STEP` share `<NAME>`'s visibility. A second row for a state, or a
second line for one input when both name an ACTION, fails the load as a
duplicate definition. The machine keeps no state
of its own; a throw from a SENSE, ACTION or NEXT leaves `<NAME>-STEP` and
`<NAME>` as thrown, with nothing answered. Neither `MATCH` has a default arm,
so the checker fails the load, 70, for a row missing
an input, an unknown `>state`, a state with neither an `IN` nor a `FINAL` row,
and a word with the wrong effect; for a row naming its own ENUM, that covers a
row missing one of its inputs, a line for a tag outside it and a SENSE
answering another ENUM. The table's own grammar is `FSM:E-SYNTAX`:
the source ending before `;DEFINE`, a header not `( … )` or cut short by
`;DEFINE`, a line before the
first `IN` or `FINAL`, a row cut short by `IN`, `FINAL` or `;DEFINE`, a row
with no line, a `(` after SENSE not followed by one name and `)`, a token after
a `FINAL` row's ACTION other than those three, a `\` anywhere in a row, and a
`(` in a row but right after SENSE. DEFINE reads the table with `parse-name`,
so neither opens a comment there; comments go above the table.
`tools/check.f` skips the table
(`parses-through: FSM:DEFINE 0 ( ;DEFINE )`) and checks the code after it; the
generated words are left to the run, so their uses are `W-CHECK-DEFERRED` under
`--verify-only`.

`FSM:LINES ( ^u8 n [ ^u8 n ^u8 n ^u8 n -- ] -- )` reads a table's text, from
its `<NAME>` through `;DEFINE`, with DEFINE's grammar and `FSM:E-SYNTAX`, then
runs the quotation on each line's state, input and NEXT as written, in order.
The strings point into the text, and the quotation reads no table itself. It
defines no word and looks none up, so a test can hold a table to a copy of its
lines kept elsewhere, such as a model's.

GETAFIX reads a fixed-point number from a key line, keeping digits, the first
point and a leading minus (`src/lib/fsm-test.f`):

```forth
using FSM
ENUM entry start whole fraction ended ;ENUM
ENUM key other digit minus point enter ;ENUM
DEFINE GETAFIX ( ^line ) entry key
   IN start     READ-KEY
      other   DROP-KEY  >start
      digit   ECHO      >whole
      minus   ECHO      >whole
      point   ECHO      >fraction
      enter   -         >ended
   IN whole     READ-KEY
      other   DROP-KEY  >whole
      digit   ECHO      >whole
      minus   DROP-KEY  >whole
      point   ECHO      >fraction
      enter   -         >ended
   IN fraction  READ-KEY
      other   DROP-KEY  >fraction
      digit   ECHO      >fraction
      minus   DROP-KEY  >fraction
      point   DROP-KEY  >fraction
      enter   -         >ended
   FINAL ended  -
;DEFINE
;using
```

## Words & factoring

Code is well-factored, because people read it: a word does one thing, its
name says what, and its body reads without tracking a deep stack. A word is
usually about five lines and takes at most five or six inputs, a pointer and
its length counting as two. A straight-line wrapper may fit on one line; `if`,
loops, `case` and locals go on lines of their own. A repeated sequence, a
dense call's `if/else` or comparison, and each pass of multi-pass work become
named words, with one word that runs them in order.

- `keep-call` after a word's `;`, written as `immediate` is, keeps every
  mention of it a call, never copied into the caller, as a breakpoint or a
  profiler naming it needs (debugging.md "The debugger: watched cells,
  `step`, breakpoints").
- `and`/`or` take values already computed and do not short-circuit: guard a
  dependent read, index or bounds operation with `if` before it.
- `rot`/`-rot` chains call for a local or a helper. `PICK`, `ROLL`, `?DUP` and
  `WITHIN` do not exist (`E-UNDEFINED`): name the value with a local.
- Locals `{: a:type b:type :}` bind inputs only, left to right from the
  deepest item: `1 2 {: a:n b:n :}` gives `a`=1 and `b`=2. Keep outputs in
  the stack effect. Annotate a known concrete type; use a bare local when
  the entry effect carries richer detail than the annotation can express.
  An entry group goes on its own line after the name and effect, indented
  three spaces with the body:

  ```forth
  : CLAMP ( n n n -- n )
     {: v:n lo:n hi:n :}
     v lo max hi min ;
  ```
- A local binds once. Keep a loop's changing cursor on the stack or in a cell:
  `begin {: cursor:n :} … cursor' again` pushes the next value before the
  back edge. Use `RECURSE` for a cursor only when depth is bounded; a
  peer-controlled count can overflow the task stack.
- A `^` annotation does not fit a byte span. Under `( ^u8 n -- n )`,
  `{: p:^ :}` is rejected at `:}` (`expected: ^n actual: ^u8 n`).
  Bind a bare local or factor a helper retaining the detailed effect. Give
  same-type numeric slots names before reordering them: `( cap used add -- )`
  can type-check a wrong `swap`.
- Locals are block-scoped and may bind on a live path inside an `if` arm,
  `case` arm or loop. They die at its closer; bind before a join if the name
  must survive it. A group after a closed early-exit guard is live; directly
  after unconditional `exit`, `leave`, `throw`, `die` or `again` it is dead
  code and is rejected.

## Files

- **One concern per file**: parser, renderer, DB, data table and driver are
  separate files, split at responsibility boundaries.
- Run a multi-file tool as `hb --load src/lib/a.f src/lib/b.f tool.f -- args…`:
  sources before `--`, `SCRIPT-ARGV$` after it, fd 0 tool data, as it is
  whenever hb has an argument. Listing a file loads it but does not let
  another listed file call it: each still requires the files it calls.
- **`hb --check` checks a program by loading it.** `--check` comes, with any
  `--json` or `--root`, before any command line hb takes: `hb --check tool.f
  args…`, `hb --check --load a.f b.f -- args…`, or `hb --check` with the program
  on standard input; a built program does not take it, and with no program, a terminal on
  stdin, it is the usage rejection, status 64. The load reports every
  independent error the reader meets with no code of the program's running or
  catching, and runs everything but a word that acts outside the
  process or takes a value such a word left (docs/architecture.md "Loading
  checks and runs"). Naming or storing the program's acting code, as a library's
  setup does with a tick or a quotation literal, runs. Standard input and output
  are the null device; records go to standard error, as prose or, with `--json`,
  each rejection or warning as one JSON object on one line: `severity`, `code`
  and `message`, and, where the record has them, its place (`file`, `line`,
  `column`, `byte_start`, `byte_end`, `token`, `source_line`, `label`), `notes`
  and `help`. What follows `--json` on the command line is rejected as JSON too;
  a second `--json`, or one without `--check`, is an unknown flag, status 64.
  The check reads on past a word it does not run, taking it to return as its type
  says, and after one runs none of the program's words and no exit action it
  added. When `hb` carries every file the command line names, it loads nothing
  and rejects each, `E-ENGINE-PROVIDED`, status 70: rebuild `bin/hb` to check a
  change to one. It ends at the program's end, status 0, or 70 when it rejected
  code, with `E-CHECK-REJECTED` counting its rejections; at a throw, `die` or fault
  before any word was skipped, with the load's record and status; or with `E-CHECK-STOPPED`, status
  70 when a definition was rejected before it, else 1, where only a run it did
  not make tells what follows: a word it does not run may define a name, load
  source, move the source root, change which names the source may use, read text
  or not return; a source starts after one; the process ends after one; or a run
  entered acting code. Entering it in the program's last step is no stop while
  nothing was rejected, unless an input open there would end with cells on the
  stack or inside an unclosed `(` comment, or a `;package` after it closes no
  package open in its input. An exit action that enters acting code is skipped
  there, the process ending with the status already decided. A program that
  writes memory it does not own is outside what the check claims.
- **`hb --root NAME=DIR` names a source root.** It is repeatable and comes
  with `--check` before any command line hb takes: `hb --root zen=../zen
  --load a.f -- args…`. `SOURCE-ROOT:NAMED ( str -- str bool )` answers the
  directory as given, relative or not, and true, or an empty text and false
  for a name no `--root` gave; a program reads it at load time instead of an
  environment variable, so the command line shows the choice. An entry
  `tools/hb-build.f` compiles reads the builder's roots while it compiles, and
  a warm build compiles a part that read a root again once the root changes;
  a built program takes no roots, since its arguments are its own, and
  `NAMED` answers false in it. A `--root` with no `NAME=DIR` after it, an
  empty name or directory, or a name given twice is the usage rejection,
  status 64.
- **Data never spans a load.** The loader aligns `here` to a cell when a loaded
  file starts and when it ends, so a file's data bytes depend only on its own
  source and its stored object installs whatever earlier files allotted. A live
  task freezes data, so the loader does not align then.
- **A file picks its target's file at its top level.** `[if] ( bool -- )`
  skips the text up to its matching `[then]` when the flag is false, counting
  nested `[if]`s, those in comments and strings too:
  `HB-TARGET-MACOS? [if] require src/lib/secret/macos.f [then]`. There is no
  `[else]`; the other arm tests the negated flag. The source verifier follows a
  `[if]` only right after target predicates joined by the engine's `0=`, `or`
  and `and`. A word
  a build runs never loads or provides a file: hb's loader runs a top-level `require` or `provided`
  (src/habu/interpreter.f LOADER?), but a word's load or provide calls the
  build's own copy of the loader, whose loads and entries the linker never sees,
  so that copy rejects it, naming the path: `include: a word loaded or
  provided a file during a build; do it at the file's top level: <path>`
  ("Packages" lists the words rejected).
- **A file that builds for some targets only states them** on its first code
  line, before its requires: `HB-TARGET-MACOS? HB-TARGET-LINUX? or
  ?TARGET`. The target predicates test one axis each: the OS with
  `HB-TARGET-LINUX?`, `HB-TARGET-MACOS?` and `HB-TARGET-WINDOWS?`, the
  instruction set with `HB-TARGET-ARM64?`, `HB-TARGET-X86-64?` and
  `HB-TARGET-WASM?`; a pair is both, `HB-TARGET-LINUX? HB-TARGET-X86-64?
  and`. `HB-TARGET-OS$ ( -- str )` names the OS (`linux`, `macos`,
  `windows`, empty on Wasm) and `HB-TARGET-ARCH$ ( -- str )` the
  architecture (`aarch64`, `x86-64`, `wasm`).
  `?TARGET ( bool -- )` returns on true; on false the load stops
  at that line with an `E-TARGET` rejection naming the target as
  `--target` spells it, status 70, so a build exits 70 and writes no
  program or module. The files that require it inherit the
  statement through the require and state nothing.
  List the targets the file supports, not the ones it rejects, so a new
  target is rejected until the file supports it.
- **Keep lines short**, about 60 columns at most: people read this code.
- **A leading `#!` line is a comment** in a program `hb` runs from a file or
  standard input, in every file `--load`, `include` and `require` load, and in
  the subject `tools/check.f` checks. A `#!` anywhere else is an ordinary token.
- **`FS:EXECUTABLE? ( str -- bool )` reads an execute bit on POSIX.**
  Windows has none, so there it answers whether the path exists.
- **On Windows a mode is only the read-only attribute.** `FS:CHMOD-MODE`,
  `FS:CHMOD-DIRS` and `FS:CHMOD-X` set it when the mode's owner-write bit
  (0200) is clear and clear it otherwise; `FS:MKDIR-MODE` ignores its mode,
  as Windows ignores a folder's read-only attribute. There is no execute or
  search bit, so no mode stops a read or a walk. `FS:STAT-MODE` reads a
  folder as 0777 and a file as 0444 when read-only, else 0666
  (src/lib/os-file/windows.f MODE, HANDLE-MODE).
- **Script argv is explicit.** `hb tool.f arg…` treats `arg…` as script
  arguments; `SCRIPT-ARGC` counts them, and `SCRIPT-ARGV$` for a missing one
  throws `E-SCRIPT-ARGV-RANGE`.

## Stack comments

- **The stack effect is the contract; prose is not.** Every definition carries a
  current `( before -- after )`; body lines carry a trailing `\ ( before --
  after )` only where the stack state is not obvious. No empty stack comments;
  many line comments mean factor.
- **Checked definitions use type tokens only**: `( n n -- )`, `( bool -- )`, `(
  ^u8 n -- )`, never role prose such as `( got want -- )`. Nominal roles such
  as `idx`, `len`, `count`, `fd`, `rc`, `reg`, `label`, `va`, `symidx`, `asm`,
  `img` and `snap` are real types; same-cell values need them, because
  `( n n -- )` hides swaps. Informal names go in locals (`{:
  got want :}`), helper names or prose.
- **Real types, not reflexive `n`.** A string is `str`; a dereferenced cell
  address is `^a`; a pointer-valued cell keeps its nested pointer role; `n`
  is a genuine scalar. `^a` is only for a body that keeps the pointee
  parametric, since a declared effect must stay parametric over its quantifier:
  reading the cell as a number makes it `^n`, and so does returning a raw
  cell view of allocated bytes (`( -- ^a ) 64 MEM:BYTES-ALLOC-LEN
  MEM:ALLOC-BYTES drop CELL-VIEW` is `E-NONPARAMETRIC-EFFECT`; declare `( --
  ^n )`). A `{: p:^ :}` local admits cell `@`/`!`: `F` below certifies and
  answers the stored cell, while `G`, reading a parametric pointee as a cell, is
  `E-NONPARAMETRIC-EFFECT`. A word over "some cell buffer base" therefore
  declares the concrete pointee (`^n`), not `^a`; concrete per-buffer
  words sharing scalar cursor helpers remain a fine shape, not a forced one.

  ```forth
  : F ( ^n -- n )
     {: p:^ :}
     p @ ;

  : G ( ^a -- n )
     {: p :}
     p @ ;
  ```
- **Reserved names cover constants and variants.** `MATCH` and the other compile
  keywords name words, not constants, so `MATCH` cannot name a package constant
  even under `public`; a `VARIANT` named by a reserved or taken word fails "name
  is reserved or already taken" (`VARIANT x`). Pick names that collide with
  nothing visible (`horizontal`, `vertical`).
- **Declare application nominals with `DEFTYPE`, owner and lifetime tokens
  with `DEFLINEAR`.** Spelling, scope, converters and the linear rules are in
  **Declaring your own scalar types** below.
- **Raw role casts are not validators.** `>LEN`, `>IDX`, `>COUNT`, `>OFF`,
  `>ASM`, `>IMG`, `>SNAP` are trusted identity boundaries; libraries expose
  checked constructors and role helpers so swaps fail under `CHECK!`.

## Stack effects

A checked definition declares its effect in the `( … )` immediately after the
name: `: SQUARE ( i64 -- i64 ) DUP * ;`. The checker infers the body's effect
and unifies it with the declaration; a mismatch rejects the definition.

A quotation literal declares its effect the same way, in a `( … )` written
right after `[:`: `7 [: ( n n -- n ) drop ;] execute`. Its body is checked
against that declaration and the words it is passed to see that effect; a
token that reaches below the declared inputs is rejected where it stands. A
`fresh-…` name in a literal's declaration is rejected. A `( … )` anywhere else
in a body is a comment, and an undeclared literal's effect is inferred.

### Grammar

```
sig      = side '--' side
side     = stack ( '|' stack )?
stack    = rowvar? type*
type     = conname | role | linear-name | family | tyvar
         | '^' type
         | '[' quot-sig ']'
quot-sig = qstack '--' stack ( '|' stack '--' stack )?
qstack   = rowvar? ( '&'? type )*   \ `&` marks an input lent for one run; never a quotation type
family   = ( package ':' )? tail ( '<' type ( ',' type )* '>' )?
conname  = n f r i64 u8 u16 u32 cell char bool addr str f32
role     = idx len count off fd rc pid ms ns tok reg label va symidx asm img snap
linear-name = the exact token given to `DEFLINEAR`
tyvar    = a..z, except the reserved `n`, `f`, `r`
rowvar   = A..Z          (same letter → same row var; leading position only)
```

Some primitive and combinator effects:

```
DUP    ( R a -- R a a )
+      ( R n n -- R n )            \ also ( R ^a n -- R ^a ) and ( R n ^a -- R ^a )
<      ( R n n -- R bool )         \ comparisons yield bool
@      ( R ^a -- R a )
EXECUTE( R [ R -- S ] -- S )
DIP    ( R a [ R -- S ] -- S a )
KEEP   ( R a [ R a -- S ] -- S a )
BI     ( R a [ R a -- R b ] [ R b a -- R b c ] -- R b c )
TIMES  ( R n [ R -- R ] -- R )
FOLD   ( R ^a n b [ R b a -- R b ] -- R b )
```

The arithmetic and comparison axioms are declared over `n`, so a diagnostic
prints `n`. `>R`/`R>` have no row: the checker models the return-stack transfer
inside one definition. `WITHIN`, `?DUP`, `PICK`, `ROLL` and `EFFECT-OF` are not
defined (`E-UNDEFINED`). Write the shuffle with `DUP`/`OVER`/`SWAP`/`ROT` or locals, and write
`dup 0<> if … else drop then` instead of `?DUP`.

### The return-stack clause

A definition reads only the return-stack cells it pushed with `>r` and leaves
the return stack as it found it, so no signature declares a return-stack cell.
A `|` clause may name one row variable, the same on both sides: the word leaves
its caller's return stack alone, which is what a signature with no bar says.
Any other clause is rejected at the declaration, before the body is checked,
as `E-BAD-SIGNATURE` (repair class `fix_return_stack`). A stored signature — a
`TRUSTED:` definition's, a `defer`'s or a `CAST:` — is rejected as
`E-BAD-STORED-SIGNATURE` with the same repair class. To keep a value across
other work, park it with `>r` and take it back with `r>` in the same definition.

The clause is written in two places, and they are not the same shape.

**Top level — the bar goes inside each side.** One side is
`data-stack ( '|' return-stack )?`, and the top-level `--` separates the two
sides:

```
( Din | U -- Dout | U )
( R n | U -- S n | U )          \ certifies: neutral
( n | -- | n )                  \ rejected: a cell on the output side
( | n -- n | )                  \ rejected: a cell on the input side
```

A bar on one side only, `( R n | S -- R )`, pairs the written row with a fresh
one for the missing end and is rejected like any other clause that moves the
return stack.

**Quotations — the bar separates two full `in -- out` pairs.** Inside `[ … ]`
the type is `in -- out`, then optionally `| rin -- rout`, under the same rule:

```
[ in -- out ]                   \ return-stack neutral
[ in -- out | U -- U ]          \ the same, spelled out
( R n [ R n -- S n | U -- U ] | U -- S n | U )    \ certifies
( n [ n -- | U -- U n ] | U -- n | U )            \ rejected
```

**Do not write the quotation shape at the top level.** `( R a -- R | S -- S a )`
reads `Din = R a`, `--`, `Dout = R`, `Rout = S`, and nothing may follow the
output side, so the trailing `-- S a` is a syntax reject at that token
(`fix_signature_syntax`). The top-level shape inside a quotation,
`[ R a | S -- R | S a ]`, is the same hard reject, at the `|` in a definition
and as `E-BAD-STORED-SIGNATURE` in a stored signature.

### Rows, variables, and lexing

- A **type name** is looked up only where a type is expected (an effect, a
  local, a type argument), by the word rules: the open package, the globals
  and `using` imports. A word lookup never finds a type, so a type and a word
  may share a name.
- A **row var** (`R`, `S`, …) at the front of a stack stands for the rest of
  the stack below. It is recognised only in leading position; an upper-case
  token anywhere else is looked up as a type name and rejects with `unknown
  type 'R' in signature`. Row vars and type vars are separate namespaces (case
  decides), both scoped to one signature; a quotation literal's declaration
  shares the letters of the definition and literals around it, and the letters it adds end at `;]`.
  Stacks with no leading row var share one implicit data row and one implicit
  return row.
- The implicit data row is sealed for the body: callees may preserve it but
  may not bind it by consuming below the declared inputs. That call is rejected
  at its own token with the cells it needed and the cells the declaration left
  (`E-INPUT-UNDERFLOW`, `supply_missing_input`); a call that is short *and*
  mistyped reports the type mismatch instead.
- The implicit return row is sealed the same way, with or without a signature:
  `r>`, `r@`, `2r>` and `2r@` reach only cells this definition pushed, even
  when a later `>r` restores the balance, so `: X r@ ;` and `: X r> ;` are
  rejected (`fix_return_stack`) at the read. A quotation
  literal's own reads are sealed the same way (`>r [: r> ;] execute` is rejected
  at `r>`); one that leaves its return row unbalanced is rejected at its `;]`
  (`[: >r ;] execute r>`).
- A **type var** (`a`, `b`, …) is a fresh polymorphic type; one letter in one
  signature is one type. `n`, `f` and `r` are concrete types, not type vars.
- A type var stands for a one-cell type, except where a checked `:`
  definition's effect names it only in stored positions: behind a `^`
  anywhere, a quotation's rows included, or as an argument of a family whose
  width does not read it (a `NEWTYPE`'s, a `STRUCTURE`'s phantom argument), at
  any depth through such positions. There it stands for any stored type, a
  two-cell record included, and a record whose width the caller's own variable
  leaves open: `: SAME ( ^t -- ^t ) ;` takes `^turn` and `^box<a>`. Memory
  holds no value of open width whole: `@` or `!` through `^box<a>` is
  rejected. A var on a quotation's own row (`[ -- t ]`) is one cell; moving,
  dropping or running the quotation leaves a `^t` in its rows stored. A body
  that fetches, stores or steps through the pointer, one a quotation yields
  included, or hands the var to a word whose var stands for one cell (a
  primitive other than a distance, a pointer comparison, `PTR>N`,
  `byte-view`, `>span` or `span>`, a `defer`, the word's own `RECURSE`),
  makes it one cell again, and a record
  is rejected at the call (`E-MISMATCH`). A var a
  checked `:` definition's effect names on the stack, alone or as an argument
  a family's width reads (`( box<a> a -- a )`), and elsewhere only in stored
  positions (`( a nullable<a> -- a )`), and whose body only
  moves it (stack words, locals, calls of words that only move
  theirs), takes a one-cell enum, sum or structure too; handing it, or a
  pointer to it, to any other word (a primitive, a `defer`, the word's own
  `RECURSE`) makes it one plain
  cell, and a value wider than one cell or one that may be linear is rejected
  at the call. An unsigned definition's or an undeclared quotation literal's
  input is moved whole by the stack words that take it once the body, or the
  word the literal is passed to, names its type: `[: dup USE ;]` moves a `str` when
  `USE` takes one, and `[: drop 0 ;]` drops the `str` its caller hands it.
  `@` and `!` through a pointer such an input holds, or one read through it,
  read and write the whole value named the same way: `[: @ s" b" STR:= ;]`
  reads a `str`. An input nothing names is one cell, and so is one a locals
  group binds after a stack word moved it (`: U dup {: s:str :} ... ;` is
  rejected), and so is a pointee reached through a pointer a locals group
  binds (`: U {: p:^ :} p @ s" b" STR:= ;` is rejected). A literal's input
  that a run hands a plain cell is one cell for every run, so a later run
  that hands it a `str` is rejected, and one a run hands a wider value takes
  that value's type. One that may be
  linear may be moved; a copy, drop or move through memory of it is rejected
  once it binds a linear type, and `[: dup + ;] execute` still rejects a
  `NEWTYPE`.
- Type, role and family names are lower case and case-sensitive: `I64` and
  `IDX` reject as bad signatures.
- Blanks separate tokens, and a line break or a tab is one, so a long effect
  may continue on the next line. `<`, `>`, `,`, `[` and `]` are single-token
  delimiters, so `pkg:result<pkg:index>` and
  `pkg:result < pkg:index >` parse identically. Do not nest `( )`: the inner
  `)` closes the comment.

### Types

- `n` is the unsized integer and `cell` is the machine word. Both accept sized
  integers without narrowing, but neither proves a fixed width. `i64`, `u8`, `u16`, `u32`,
  `char` are sized integers; `addr` is a raw address in a sign class of its own,
  used only for a value checked code never dereferences.
- `bool` is a flag; comparisons return it. `f` is an alias for `bool`, not a
  type variable, and renders as `bool`.
- `r` is a 64-bit float; `f32` is a 32-bit float and does not unify or widen
  with `r`.
- `str` is a string as one value, its base address and byte length, which
  `s"` gives; `>str` and `str>` cross between it and `^u8 n`. A file whose
  first line is `split-str`, alone and in lower case, reads each `str` in the
  rows it checks against, its own signatures' included, as `^u8 n`.
  `s" a" STR:LTRIM` passes in both. `split-str` anywhere else, or in a program
  read from stdin, is `E-SPLIT-STR-LINE`.
- The roles are nominal one-cell types, distinct from each other and
  from every integer type.
- `^τ` is a typed pointer; `@`/`!` move `τ`. `[ in -- out ]` is a quotation
  or execution token carrying its effect (prose writes `xt<E>`; the parser does
  not). `pkg:tail<arg,…>` is a declared family (`NEWTYPE`, `ENUM`, `STRUCTURE`,
  `SUMTYPE`, `LAYOUT-BUFFER`, `DEFTYPE`); a `DEFLINEAR` token is a
  linear cell type.
- `xt` is the token `'` pushes for an engine primitive or a word with no stack
  effect: no effect rides it, and no storage holds one (`xt in a stored type`).
- `width<τ>` is one cell holding the bytes `τ` takes in storage, a record's
  included; `width>n` reads them. `width<u8>` is not `width<u32>` nor
  `width<n>`: a width's argument pairs exactly, as a pointee does, and a width
  is not an `n`. Storage starts as zero bytes, so no storage, field or variant
  payload holds one (`a width is not stored`), and no cast yields one.
- `[type] τ` in a body reads one type spelling, the definition's type variables
  in scope, and compiles the number `width<τ>` holds: `[type] p` gives 16 for a
  record `p` of two cells. It rejects (`E-BAD-STORAGE`) a type `ARENA`
  rejects, one that may hold a linear value, a quotation type, one of open
  width or open in a scope, an unknown name, and a spelling cut short by the
  `;` or `;]` that ends its definition or quotation; the message names a
  linear, quotation, open-width, scope or member cause. A type of closed width
  open in other type variables gives `width-in<q,τ>`, `q` the first variable
  spelled, when every other variable stands beneath a pointer in τ's by-value
  members (`two<c,d>` with a field `pair<d>` is rejected, with `^pair<d>` it
  passes): the bytes of a record made in region `q`, which `width-in>n` reads
  and only a word taking `q`'s region uses (`ALLOC:NEW-IN`, `VEC:NEW-IN`);
  `ALLOC:NEW` rejects it, and no storage holds it, as none holds a
  `width<τ>`.

An unknown type token is never interned: it rejects with `unknown type 'tok' in
signature` (`E-UNKNOWN-SIGNATURE-TYPE`). The other signature codes are
`E-BARE-PTR-SIGNATURE` (`^` with no element), `E-WRONG-ARITY` (a family with
the wrong argument count) and `E-BAD-SIGNATURE` (a missing or misplaced `--`,
`|` or `]`).

### Integer widening

Widening applies only to integer-class types, only
at the top level of a stack cell, in a quotation type's inputs and outputs or
in a family argument held only by value (`result<u8,n>` into `result<n,n>`),
and only in an input or coercion position — never inside a `^` pointee or a
phantom argument, never between roles, never between `bool` and an integer
(`bool>n` converts a `bool` to -1 or 0), never between `r` and `f32`.

A quotation type's output widens and its input narrows: `[ -- u8 ]` passes as
`[ -- i64 ]` and `[ i64 -- ]` as `[ u8 -- ]`, while `[ -- i64 ]` as
`[ -- u8 ]` and `[ u8 -- ]` as `[ i64 -- ]` are rejected. A quotation runs the
same code whatever type it is passed as, every integer type is one cell, and a
widening compiles nothing, so the `u8` cell a `[ -- u8 ]` leaves is read as
`i64` where it runs, as a word's `u8` output widens where it is called; a
`[ i64 -- ]` handed a `u8` reads it as a `( i64 -- )` word does. The rejected
pairs would read an `i64` as `u8`, a narrowing. A quotation in a quotation's
input turns the direction again (`[ [ u8 -- ] -- ]` passes as
`[ [ i64 -- ] -- ]`), and one under a `^` is a pointee, so `^[ -- u8 ]` is not
`^[ -- i64 ]`.
A family argument widens as the members holding it would written out: the other
way in a quotation's input (`qv<i64>` passes as `qv<u8>` for
`STRUCTURE qv<a> FIELD f [ a -- ] ;STRUCTURE`, `qv<u8>` not as `qv<i64>`), and
neither way when held in both an input and an output.

`n` and `cell` accept integer cells, including `addr`, in widening positions.
Their computed values do not pass into a fixed-width input implicitly. Use a
sized producer or an explicit conversion at the boundary; the latter must not
silently truncate an unbounded count. A proven literal can pass into a sized
integer when its value fits. Among sized integers, the width cannot decrease
and the sign classes must agree, except that an unsigned value can widen into
a strictly wider signed type. Neither a computed number nor a literal becomes
an `addr` implicitly. In widening positions, `Y` accepts a value of the row
type where the column type is declared:

```
got \ want   n  i64  u8  u16  u32  cell  char  addr
n            Y   .   .    .    .    Y     .     .
i64          Y   Y   .    .    .    Y     .     .
u8           Y   Y   Y    Y    Y    Y     Y     .
u16          Y   Y   .    Y    Y    Y     .     .
u32          Y   Y   .    .    Y    Y     .     .
cell         Y   .   .    .    .    Y     .     .
char         Y   Y   Y    Y    Y    Y     Y     .
addr         Y   .   .    .    .    Y     .     Y
```

Nothing else widens: every role, linear type, `str`, `r` and `f32` unifies
only with itself, and a family only with the same family. Roles keep
same-representation values apart (indexes and lengths, descriptors and return
codes, milliseconds and nanoseconds,
registers and labels, image-build phases). Enter and leave a role only through
an explicit converter or an audited boundary effect; unchecked native emitters
still publish roles in their `TRUSTED:` effects so checked callers reject swaps.

### Declaring your own scalar types

`DEFTYPE` and `DEFLINEAR` differ in substrate, scope, spelling and diagnostics.

**`DEFTYPE NAME` — a package-scoped value nominal.** The type is a
package-scoped arity-0 family, the substrate of `NEWTYPE`:

- The signature spells the lower-case fold: `DEFTYPE FRAME-IDX` is `frame-idx`
  inside the package and `PKG:frame-idx` outside it. `DEFTYPE SERIAL` in
  `CAMERA` and in `FRAME` are unrelated types.
- A mismatch names the type as source spells it: `: F ( n -- frame-idx ) ;`
  rejects with `expected: frame-idx actual: n`.
- It derives the converters `>NAME ( n -- name )` and `NAME>N ( name -- n )`,
  no-op casts and the only crossing. They follow package visibility: declared
  without `public`, `PKG:>NAME` is `E-UNDEFINED` outside.
- `DEFTYPE NAME base`, the base one name on the name's line, makes the type as
  wide as the base, with `>NAME ( base -- name )` and `NAME>BASE ( name -- base )`:
  `DEFTYPE REV str` gives `>REV` and `REV>STR`. A base holding `:`, `<`, `^` or
  `[` is rejected.
- The name cannot be a built-in type, a role, an atom prefix, a one-letter type
  variable or `ptr`: `DEFTYPE IDX`, `DEFTYPE A` and `DEFTYPE PTR` reject with
  `bad newtype declaration '…': reserved name`. A family the
  scope already has is `duplicate family`; a package may shadow a global
  or another package's family. `tools/check.f` reports each rejection as
  `E-BAD-DECLARATION` (`decl` `newtype`).
- Inside top-level package B or a part named B, no family definer takes a tail
  X while a `DEFLINEAR` or `VALUE-RECORD` name `B:X` exists: `NEWTYPE thing`
  after `DEFLINEAR B:thing` is `bad newtype declaration 'thing': reserved
  name`, rc 70, and `E-BAD-DECLARATION` from `tools/check.f`.

**`DEFLINEAR name` — a global linear cell type.** It is top-level
only and rejected inside a checked body.

- The signature spells the token exactly as declared, case-sensitively;
  declare it lower case, or as `PKG:tail` (`DEFLINEAR LIN-OWN:tok`). A mismatch
  renders the bare name.
- It is global. A second declaration, a name already in the type table, or a
  name a signature reads as something else is `checker: bad or duplicate
  signature type`: a one-letter type or row variable; `--`, `|`,
  `[`, `]` or `field`; a `VALUE-RECORD` name; a name with an atom prefix
  (`space-`, `extent-`, `mask-`, `block-`, `geom-`, `parity-`, `align-`,
  `fresh-region-`, `fresh-extent-`, `fresh-gen-`, `fresh-mask-`); a family tail
  any package declares, bare, or as `B:tail` where top-level B or any part
  named B declares it, in every scope; and a token holding `<`, `>`, `,`, `)`,
  `(`, `"` or `\` (source names the type again, where those bytes open a
  comment, string or line comment for `tools/check.f`). `CELL` is legal
  beside `cell`.
- No converters are derived. `DEFLINEAR` records the package it runs in; only
  that package's private `LINEAR:` declarations mint and erase the token
  (**Structures And Enums**). One declared at top level has no owner and no
  mint.

A linear type is used exactly once. The checker enforces **conservation**: at
every step whose declared effect does not itself name a linear type, the number
of live linear values on the combined data and return stacks may not change.
So `dup`, `over`, `tuck`, `2dup`, `drop`, `nip`, `@`, `!`, `c@`, `c!` and a
by-value record copy reject on a linear, through control flow (both `IF` arms
and stack-neutral loop bodies agree) and through quotation application
(`[: dup ;] execute`). A move — `( own -- own )`, `swap`, `rot`, `>r`/`r>` — is
fine. A word that acquires a frame and forgets to release it fails its output
balance; releasing twice underflows.

Conservation is backed by a kind discipline: a type variable that binds a linear con must occur
equally on the input and output sides of the whole applied effect, quotation
rows included, so `[: FREE ;] KEEP` and `BI`/`TRI` fan-outs reject; and a
variable copied, dropped or moved through memory (`@`, `!`) while still
polymorphic is tainted, so
`[: dup FREE FREE ;] execute` rejects once `FREE` binds it to the linear.
A generated constructor, `MAKE` or `UNMAKE` word moves exactly its payload, so
`LQ2:ERR ( b -- lq2<a,b> )` mints an err without an `a`; an ordinary word with
the same effect is still counted.
Non-linear polymorphic code is unaffected. A linear value cannot be bound to a
local (`E-LINEAR-LOCAL`); keep it on the stack and factor the consumer.

`VALUE-RECORD name field type … END-VALUE-RECORD` is the legacy by-value
record: its token expands to touchable `field<rec,name,t>` cells that ordinary
primitives destructure, so `( n n -- point )` certifies with an empty body.
New records use `STRUCTURE`.

### Pointer types and arithmetic

`^τ` records the element addressed. Arithmetic is pointee-polymorphic: `+`,
`-`, `1+`, `1-`, `cell+` and `char+` step a `^τ` by an integer and keep `τ`;
`n + ^a` is `^a`; `^a - ^a` is the distance `n`. `=`, `<>`, `<`, `>`, `<=`
and `>=` compare two pointers of one pointee type; pointers of two types are
rejected. Adding two
pointers or scaling one is rejected. `PTR>N ( ^a -- n )` gives a pointer's
address as `n`, for a distance or a hash; no word turns `n` back into a pointer
outside a package's private `CAST:`. Its pointee, like a distance's and a
comparison's, is any
type, an open or a linear family included; a declared `^a` still takes only
a stored type, so a word that measures a family pointer names the family
(`^option<a>`).

`record-at ( ^a n -- ^a )` steps a record pointer by `n` cells of its
family's declared layout, leaving bounds to the caller. An instance whose
storage size differs from the declared layout's is rejected, as is one whose
size turns on an open width inside an argument; a type variable the size
reads is at most one cell wide and held to the least width that keeps the
size, as for `AT`.

A **byte view** re-reads a pointer as bytes: `: NAME ( ^a -- ^u8 ) ;`
certifies, because the input pointee stays generalized. `BYTE-VIEW` takes a
pointer to any stored type, a closed record or family included. A `^u8` uses
`c@`/`c!`; cell `@`/`!` on it is rejected. `@` and `!` through a `^u16`,
`^u32`, `^char` or `^bool` move its bytes, a fetch zero-extending, a bool's
answering `true` for any byte but 0 and its store writing `$FF` for `true`, so
a C `_Bool` field is declared `u8`; the global `w@`/`w!` and `l@`/`l!` stay.

A pointee is **invariant**: widening never applies inside a `^`, so
`^u8` never satisfies `^cell` or `^u32`, at any depth. A byte pointer
cannot be laundered into a cell pointer and cell-loaded. A family's argument
is invariant where the family holds it under a pointer or hides what it holds
(`OPAQUE`, `NEWTYPE`), so `SPAN:span<u8>` never satisfies `SPAN:span<n>`.

#### Raw storage never holds an address

Strict pointee unification fences only a pointer that stays a pointer; an
integer could become one by passing through memory, so an undeclared cell is
fenced too.

`variable`, `create`, `here` and every `create … does>` definer publish **raw
storage**: `-- ^a` whose pointee is sealed RAW and re-freshened at every
mention. A RAW cell admits a scalar, a role and an atom;
it rejects a pointer in either direction (`E-RAW-CELL-PTR`,
`declare_pointer_cell`), a nominal family or layout value, and an execution
token (below). `variable V : PEEK ( n -- n ) V ! V @ @ ;` is rejected at the
fetch, `V ! V @ !` at the store, and so is `: G ( ^a -- ) V ! ;`. `create BUF
256 allot BUF 4 >str type` certifies: the pointee binds `u8`. A `constant` takes what
a RAW cell admits, so `here constant P` is rejected at `constant`.

An undeclared cell's address is never a pointer to `bool`, `char`, `u16` or
`u32`, whichever word it reaches and in whichever order the types meet: `@` and
`!` move the whole cell. `variable F : C ( -- ) F SET-FALSE ;` with `SET-FALSE
( ^bool -- )` is rejected, while `true F !` and `F @ if` certify. Its bytes go
through `byte-view` once a whole-cell move has reached the address; a cell of a
narrow type is declared (`TYPED-VARIABLE F bool`).

`ptr-field`'s row `( ^a n -- ^^b )` cannot carry the rejection, so its
base is checked first: a base whose pointee is still RAW is rejected at the
`ptr-field` token (`V ! V 0 ptr-field @ @`). Over a base that holds
addresses, `^^t`, `ptr-field` answers `^^t`: `X 0 ptr-field @` answers and
rejects what `X @` does, for every declared pointer cell.

The seal is applied where the cell is published, so it holds on every load
path: `: N>ID ( n -- CAD-KIND:region ) V ! V @ ;` rejects with
`expected: cad-kind:region actual: a`.

**A cell that holds an address is declared.** `PTR-VARIABLE`,
`PERSISTED-PTR-VARIABLE`, `TYPED-VARIABLE NAME ^t`, `TYPED-BUFFER NAME
^t`, and the `create … does>` definers of `src/core/pointer-storage.f` that spell
their pointee. A declared cell takes the address it was declared for and
rejects an address of one: `PTR-VARIABLE X : F ( -- ^u8 ) X @ ;` certifies
while `( -- ^^u8 )` does not. An image save writes the scratch forms
(`PTR-VARIABLE`, `PTR-U8-TABLE`, `PTR-U8-TABLE-VARIABLE`) as null; their
`PERSISTED-` siblings keep their addresses, and so do the pointer fields of
typed storage not declared `SCRATCH-ONLY`.

**A value valid only in its process stays out of the saved image.** It is kept
in `TYPED-VARIABLE V t SCRATCH-ONLY` or `n TYPED-BUFFER TB t SCRATCH-ONLY`,
which a build saves as zeros, or in storage no build saves (`DYNAMIC-BUFFER`,
`ARENA`, `HEAP`, a task's `USER`). A build also reads such a cell as zero in every piece
after the one that stored it, since a linked file's top level never runs: what
a later piece reads is file data, and scratch top-level code would make is made
where it is first used.

Records that mix a pointer field with scalars use `STRUCTURE … DERIVE addr`
(**Structures And Enums**). Two launders remain open and certify today:
`ptr-field`'s free result pointee where the base's pointee is not a pointer at
the token: a scalar (`TYPED-VARIABLE T n` then `( -- ^u8 ) T 0 ptr-field @`), a
parameter (`: F ( ^a -- ^^u8 ) 0 ptr-field ;` over a `create`d cell,
or `NULL-PTR swap ptr-field @ @`), or a quotation literal's input
(`X [: 0 ptr-field @ ;] execute`); and a
scalar store through a view of a declared pointer cell
(`V BYTE-VIEW CELL-VIEW !`). The reach is not closed either: `^a n + -- ^a`
admits any offset; a span carries the reach for its caller to keep within
(**Spans: a pointer that carries its reach**).

#### An undeclared cell holds no execution token

Admissibility is about provenance, not what the store instruction carries. A
quotation met by a RAW cell or by either base address is rejected:
`E-RAW-CELL-PTR`, reason "an undeclared cell cannot hold an execution token / a
quotation", repair class `declare_xt_cell`. It is judged at the accessor's own
declaration, so `variable ZQW : ZQWQ ( -- ^[ -- n ] ) ZQW ;` dies before any
`execute`. The store
`[: 1 ;] V !` is rejected at the same binding.

**A cell that holds code is declared**: `TYPED-VARIABLE NAME [ in -- out ]`, a
`TYPED-BUFFER` or `DYNAMIC-BUFFER` of `[ in -- out ]`, and `defer`/`is`. Each
mints the quotation type at the storage word: `HK @` recovers `xt<E>`, a store
`[: W ;] HK !` or `['] W HK !` (and `['] W idx HKB !` for a buffer slot)
fit-checks `W`'s effect against `E`, and `HK @ execute` fit-checks the row. A
tick whose sink is a scalar (`['] W +`) is rejected.

**`xt!` is the sanctioned mint** for a persisted cell whose address is computed
at run time from a table base and an entry index (`' W DECLARATIONS <off> + xt!`):
the window opens on the `xt!` token and closes with it. An accessor that hands
out a code cell at a fixed offset declares the retype once as a
package-private `CAST:`; a borrower stores through the owner's certified store.

A declared code cell may not be compared with or subtracted from the null
(`HK NULL-PTR =` is rejected); read its emptiness through a number-typed
accessor of the same address.

**Executing an xt of unknown provenance is rejected (`E-EXEC-OPAQUE-XT`,
`fix_opaque_execute`).** An xt fetched from an untyped cell is a bare type
variable whose effect was erased at the store, and `'` of a primitive or of a
word with no stack effect pushes an xt of no known effect, so `execute` and
`catch` of either reject and point at the typed routes: a quotation parameter,
a `defer` bound with `is`, or a typed code cell.

#### A base address addresses no declared element

`NULL-PTR` is not the address of anything, and neither is a pointer computed
off it. Both are fenced, and both reject with `E-RAW-CELL-PTR`,
`declare_pointer_cell`, each with its own reason.

- **The null** is fenced in value position and permissive inside a pointee:
  a value read through the null is never a nominal or a pointer, while
  `^thing NULL-PTR =`, `NULL-PTR X !` into a declared pointer cell (also
  `^^n`) and `NULL-PTR 0=` certify.
- **An offset null** (a null stepped by an integer: `+`, `-` with `n`, `1+`,
  `1-`, `cell+`, `char+`) is fenced at every pointee depth: binding its
  pointee, at any depth, to a nominal, a pointer or a linear con is rejected
  (`: F ( -- ^^^n ) NULL-PTR 8 + ;`). Stepping any other pointer changes
  nothing, so `( ^thing -- thing ) 8 + @` still certifies. The engine's own
  DATA base, which only engine packages name, is fenced the same way.
- **A distance binds no pointee.** `X NULL-PTR -` matches the null's pointee
  alone, so `: D ( ^a -- n ) NULL-PTR - ;` certifies; so does
  `V BYTE-VIEW NULL-PTR BYTE-VIEW -`.

`NULL-PTR OFF + @` still answers the number, xt or role the cell holds; a cell
there that holds an address is reached with `ptr-field`; `BYTE-VIEW` erases
the fence.

**The wrapper is rejected where it is written.** A declared quantifier the body
restricts to a base address is `E-NONPARAMETRIC-EFFECT` ("restricted to a base
address -- the DATA region, or a pointer computed off NULL-PTR", or "restricted
to the null address"): `: W ( -- ^a ) NULL-PTR 8 + ;` would let its caller
choose the element type of whatever lies there. Name the pointee the cell
holds (`^n`, `^u8`). A quantifier restricted through an input-only position is
excused for the null only (`: RELEASE ( ^^a -- ) … NULL-PTR cb ! ;`); one
named on both sides is still published (`: LEAK ( ^a -- ^a ) drop NULL-PTR 8
+ ;` is rejected). An offset null has no such excuse: `: STASH ( ^^a -- )
NULL-PTR 8 + swap ! ;` and `: FEED ( [ ^a -- ] -- ) NULL-PTR 8 + swap
execute ;` are rejected. To read one offset at two types, write two
accessors, each naming what it reaches.

#### Reading code bytes

A code address reaches checked code as a number. Reading the bytes there goes
through `CODE-BYTES:AT ( n n -- str )` alone, which rejects a span not
wholly inside the image's code with `E-CODE-SPAN` and status 70. A site that
only carries a code address keeps it a number.

### Declared polymorphic effects stay parametric

A quantifier in a declared effect promises the word works for every type
there. After the body checks, the checker rejects three
shapes with `E-NONPARAMETRIC-EFFECT` (`fix_parametric_effect`):

1. **Specialization to a concrete type.** A body that forces a quantifier to a
   concrete type is rejected, naming it: `: F ( a -- a ) EFF-ID ;` with
   `EFF-ID ( region -- region )`, and `( ^a -- n ) @`, which reads the cell
   as `n`: declare `( ^n -- n )`.
2. **Quantifier aliasing.** A body that unifies two declared quantifiers is
   rejected, naming both: `: F ( a b -- a ) MERGE ;` with `MERGE ( g g -- g )`.
3. **Row aliasing or fixing.** Every named row and the unnamed row stay
   distinct, and a row is never bound to fixed cells: `( R [ R -- S ] -- S )
   drop` and `( R n -- ) drop` unify two rows, and `( R -- S ) 1` fixes `S`.
   Run the quotation that yields the output row on every path, or declare the
   row the body leaves. A definition's own return row (the implicit base or its
   `|` row) bound to fixed cells is rejected by the return-stack seal instead:
   `E-RETURN-STACK`, `fix_return_stack`, at the read that binds it, or at the
   last token when no read does.

The pass makes no bindings, so a rejected signature never persists.

### Exceptional control flow

The signature describes the normal effect. The checker also tracks a separate
exceptional edge for catchable `throw` paths:

- `die` is process no-return; a wrapper whose every path reaches `die` is
  recorded as non-returning.
- `throw` consumes the code, records an exceptional edge and kills only the
  current normal path. A word may have a normal effect and throw paths; a word
  whose every path throws kills its caller's normal path, and the edge stays
  catchable.
- `catch` consumes a quotation, then pushes a throw code (`0` on normal
  completion). A throw it takes abandons a definition opened since it began
  and keeps one open before it. Its exceptional path leaves both stacks at
  the depths its row states, not their contents, so a cell of the quotation's
  declared input window that a throw path may have overwritten comes back as
  `stale<t>`: it may be moved, dropped or bound to an untyped local; reading it
  is `E-STALE-READ` (`keep_value_before_catch`). A cell every throw path left
  untouched is not stale: it holds what the throw left or what the body
  returned, a quotation there with both's facts, and the body's where the code
  is 0 (**Rules learned by rejection**). A body that changes the stack leaves
  each of its outputs `stale<t>` the same way, since a throw left none of them.
  A body whose output row ends in another tail than its input row,
  `[ R -- S ]`, leaves the whole row under the code one `stale<S>`: it may be
  moved whole, and only the success arm of that code gives it back, so the
  failure arm throws or dies.

A guard may therefore throw directly, with no dummy value for the join:

```forth
: REQUIRE-NONEMPTY ( len -- ) LEN>N 0 <= if E-A-EMPTY throw then ;
: HEAD ( ^i64 len -- i64 ) REQUIRE-NONEMPTY @ ;
```

`<=` is declared over `n` and `len` is a role, so the guard crosses through
`LEN>N`; `dup 0 <=` rejects with `expected: a n n actual: len len n`. Tokens
after a terminated path (`throw`, `die`, `exit`, `leave`, an unconditional back
edge) are rejected unless they are structural closers (`else`, `then`, `loop`,
`+loop`, `repeat`, `again`, `;]`).

### Escape hatches

- `TRUSTED: NAME ( eff ) body ;` records `eff` without judging the body's stack
  effect or types, then compiles it. Its tokens are refused as a `:` body's are,
  under the same codes, by `--load`, `--verify-only`, `--all-errors` and the
  language server: an undefined word, an out-of-range literal or character, an
  open, stray or dead control structure, a loop word outside its loop, a
  malformed `MATCH` or `construct`, an unmodeled immediate. A `MATCH` whose
  scrutinee only the stack decides (`E-T0-MATCH`), an `is` whose target names no
  deferred word (`E-T0-DEFER`) and a tick of a word compiled code cannot call
  (`E-UNDEFINED`) are rejected by the load alone.
  A body that reaches a word the checker cannot model (`evaluate` and other
  metaprogramming) is `E-UNCHECKABLE`; checked build paths treat that as a
  rejection unless the call sits behind a named, tested `TRUSTED:` boundary.
- Roles are entered and left through no-op conversions: `>IDX IDX>N`, `>LEN
  LEN>N`, `>COUNT COUNT>N`, `>OFF OFF>N`, `>FD FD>N`, `>RC RC>N`, `>PID PID>N`,
  `>MS MS>N`, `>NS NS>N`, `>TOK TOK>N`, `>REG REG>N`, `>LABEL LABEL>N`, `>VA
  VA>N`, `>SYMIDX SYMIDX>N` (`src/core/roles.f`). `>U8`, `>U16` and `>U32`
  answer the low 8, 16 or 32 bits of an `n`, and `>I64` answers an `n`
  declared an `i64` (`src/core/util.f`); after the program has tested the
  range, the low bits are the value. Library boundaries prefer checked
  refinement constructors that reject negative, overflowing or
  out-of-capacity input: `M-LEN`, `M-OFF` (`src/os/image-bytes.f`).
- Phase roles `asm`, `img`, `snap` are ordering cells whose payload is
  ignored: each phase consumes the role the previous one produced, so the
  checker rejects a build step run out of order.
- A trusted defining word is `TRUSTED: NAME ( definer-eff ) create … does> (
  created-eff ) body ;`; the created effect must follow `does>` immediately.
  For a checked `CREATE … DOES>` with created effect `( in -- out )`, the
  `DOES>` body is checked as a colon body declared `( in ^a -- out )`. The
  body binds the data-field pointee `a` (`does> ( -- n ) @` is admitted); the
  created effect's own quantifiers and rows stay parametric, a body that never
  returns owes no output, and an effect too deep to record is uncheckable.
  Step through the data field with `cell+`, not raw `+`.

### Rigid host-allocation identity domains

`^T` and ordinary type vars cannot tell two equal-sized allocations, or a
recreated owner, apart, so a stale index could regain authority over reused
storage. Three checker domains name these rigidly:

- **host region**, which allocation: an output spelled `fresh-region-*` mints a
  fresh region per call, shared across that call's outputs; an inferred effect
  records its body's identities on outputs as template slots, so callers mint
  per call. `ALLOC:>REGION` names an allocator as a new region, and
  `ALLOC:NEW-IN` makes a record in it from the `width-in<q,t>` `[type]` gives:
  storing a pointer made in one region into a record made in another is
  `E-RIGID-REGION-MISMATCH`.
- **extent**, the bounds identity: `fresh-extent-*`.
- **mutation generation**: `fresh-gen-*`. A mutation that invalidates
  outstanding indices yields a new generation, so an old index no longer
  matches.

In a colon body or a `does>` clause, a fresh name the caller supplies (on a
plain input, or on an input quotation's outputs) is one identity throughout. A
fresh region name the body supplies (written only on outputs, or on an input
quotation's inputs, the direction flipping at each nesting) must end holding a
region this body minted, and no two such names hold one region. A body-supplied
extent, generation or mask name must stay unbound in the body, which then mints
it.

At a call, a fresh name on a plain input of the called word is the identity
the argument carries, in the name's own domain, and its other occurrences are
that identity; a name only on outputs or inside a quotation is a new identity
per call. A caller's declared quantifier has a domain only through a region
kind (a mut-view's region argument): one without it (a matrix's region
argument may be any type), or passed to a fresh input of another domain, is
`E-RIGID-DOMAIN-CONFUSION`. Two fresh input names of one domain take two
identities: one allocation passed as both inputs of `( M_b M_c -- )`, or a
caller's declared quantifier passed as either, is `E-RIGID-REGION-MISMATCH`.
An argument whose type is still an undeclared variable takes a new identity
there, so an inferred word that forwards its inputs to such a word
(`: FWD M2 ;` with `M2 ( M_b M_c -- )`) has fresh inputs itself. A quantifier and a fresh input
of the called word may take one allocation (`( M<a> M_b -- )`): no rule admits
anything from the two being distinct. An inferred effect whose plain input
holds an identity its body minted (`: UX OWN SAME ;` with `OWN ( --
fresh-region-a )`, `SAME ( x x -- )`) is rejected the same way: no caller holds
it.

A quotation literal or a ticked word lists every rigid identity in its type, at
any depth, unless its own inputs carry it outside a nested quotation. A fresh
name a quotation's own inputs do not carry is minted by each `execute` or
`catch` of the outermost quotation holding it at the top of its outputs or in a
callback input's rows, and shared by the quotations that execution returns or
hands on; a direct call, a tick and an inferred effect read it alike. So `[:
OWN ;] dup execute swap execute SAME` is `E-RIGID-REGION-MISMATCH`; with `MKQ (
-- [ -- M_b ] )`, `['] MKQ dup execute swap execute execute swap execute SAME`
is rejected, and `MKQ dup execute swap execute SAME` is rejected as its tick is;
`( -- [ -- M_b ] ) [: OWN ;]` is admitted, with `M<a>` for `M_b` rejected. A
callee generic over the whole quotation takes one (`[: OWN ;] ID
execute` with `ID ( x -- x )`). No callee or callback whose effect types a
listed identity takes one, even one it executes once: a quantifier there
(`( [ -- x ] -- x )`) would hold the identity, and a fresh name (`( [ -- M_b ]
-- M_b )`) is a new identity per call, not the literal's; both are
`E-RIGID-REGION-MISMATCH`.

Each domain has a private per-check counter that never reuses an id. Ids are qualified by
domain, so equal numbers in two domains do not unify. Mismatches
are distinct: `E-RIGID-REGION-MISMATCH` (`fix_host_region`),
`E-RIGID-EXTENT-MISMATCH` (`fix_host_extent`), `E-RIGID-STALE-GENERATION`
(`fix_stale_generation`), `E-RIGID-DOMAIN-CONFUSION` (`fix_rigid_domain`). No
runtime counter or address becomes persistent authority.

### Checked assertions

Assertions run inside a checked test word; consume and compare the top result
first, and the word's effect ensures every result is used:

```forth
require src/lib/test/assert.f

package PAIR-TEST
: PAIR ( -- n n ) 3 4 ;
: RUN ( -- )
   T-RESET
   PAIR 4 T= 3 T=
   T-REPORT ;
RUN
;package
```

### Replay versus reconstruction

A live compile sees the records that exist at that moment, so a package word
declared later cannot shadow the global a body named. A verifier that rereads
recorded source in an engine already holding it (the build's certify step,
`--all-errors`) binds each body token the same way: to the newest record before
the definition, package first, used publics included, so a used public exported
later is neither a candidate nor a shadow. One limit: an `undefine`d spelling
defined again binds its earlier text against every later record too.

## Checker & type model

- **C2 views carry checked lifetimes and access authority.** **Owners and
  views** below defines shared `read-view<p,q,T>` and exclusive
  `mut-view<p,q,a,T>` values, lexical loans, initialized fields and task-local
  cleanup. A view occupies two cells and travels as one value through stack
  permutations. Ordinary `^T` and `SPAN` remain lifetime-free, but for one
  exception: an input of a quotation type marked `&`, `[ R &str -- S ]`, is
  lent for one run, and the quotation may neither return nor store it or a
  value made from it (`E-BORROW-ESCAPE`, not yet raised: design.md
  **Ownership**). A field's and a variant's quotation type take the mark too.
  `&` anywhere else is rejected: `E-BAD-SIGNATURE` in a word's, a literal's or
  a local's signature, `E-BAD-STORED-SIGNATURE` in a `TRUSTED:`, `defer` or
  `CAST:` one, `E-BAD-DECLARATION` in a field or a variant, `E-BAD-STORAGE` in
  the type of a storage definer (`TYPED-VARIABLE`, `DYNAMIC-BUFFER`) or of
  `[type]`, and `E-FFI-SYNTAX` in a `FUNCTION:` or `CALLBACK:` signature,
  which takes no quotation type.
- **Records that share a lifetime go in an arena, one with its own in a
  `HEAP`**: `ARENA NAME Type` and `ARENA:ALLOC` for raw bytes, `HEAP NAME
  Type` (**Habu Native Tooling Gotchas**).
- **`CHECK!` is the user contract.** `CHECK` proves internal consistency; user
  builds verify the body against the declared effect and make rejection fatal.
  Tests for bad programs assert build rejection, not runtime failure.
- **Typed booleans are `bool`**: produce them with `true`, `false` or a
  comparison; never store a raw `0`/`-1` in a `^bool` cell, whose `!` writes
  one byte, or compare bools with `=` (`bool bool` is rejected).
- **A quotation reads its word's locals while the word runs.** `[: … ;]` may
  read the locals of the word it is written in, nested quotations included, so
  a `catch`, `finally` or locked body finds its object without a global:
  `{: v :} [: v RENDER ;] [: v CLOSE ;] finally`. The body the `[:` is written
  in, the word's or an enclosing quotation's, copies the locals read into a
  record in its own stack frame; the quotation stays one cell, which
  `execute`, `catch`, `finally` and `c2-invoke` follow. It must outlive
  neither those locals nor that body: storing it, installing it with `is`,
  passing it to a word that keeps its argument, or to `RECURSE` where the
  signature declares a plain quotation, handing it to a task, returning it, or
  holding it past the local's block or its own enclosing quotation is
  `E-LOCAL-ESCAPE`. A quotation that reads no
  local is a plain xt: storable, and saved in images. Declaring a local inside
  a quotation is `E-BAD-LOCAL-SHAPE`: a body that needs locals of its own
  becomes a named private word. T0 compiles the read for arm64, x86-64 and
  Wasm. Quotations nest: each `[:` inside another opens its own body, with its
  own inputs, calls and `exit`; the enclosing body resumes after
  its `;]`; at most 32 are open at once (**Engine limits ordinary source
  reaches**).
- **A handle over caller-owned storage is a linear token its package mints
  and erases, or a checked `^PKG:type`.** The token is a `DEFLINEAR` type
  with `LINEAR:` declarations in the owner's private section (**Structures And
  Enums**), never a `TRUSTED:` mint, state and consume trio: `CAST:` rejects a
  linear operand, behind a pointer or in a quotation row too
  (`E-CAST-LINEAR`), and no storage is declared with a type that may hold one
  (`E-BAD-STORAGE`). Without a lifetime to prove, a public `STRUCTURE` plus a
  `TYPED-VARIABLE` or `TYPED-BUFFER` in the caller trades it for a runtime
  rejection off the definer's zero image.
- **Pointer-valued cells use cell-indexed `ptr-field`**: `ptr-field` builds a
  `^^x` field whose index is a cell slot, not a byte offset, so `@`/`!`
  keep nested pointer types; never multiply by cell size. Raw byte offsets need
  a checked view or a modeled byte-offset primitive; byte-offset header access
  goes through checked views with explicit bounds; a missing
  primitive model is fixed, never cast around. The base must be a declared cell:
  `ptr-field` over raw storage is rejected at the token.
- **Byte pointers are not cell pointers.** `^u8` is a byte span read with
  `c@`/`c!`; cell `@`/`!` over a concrete `^u8` is a checker error. A cell
  that stores a byte pointer is `^^u8` through `ptr-field`, then `@`/`!`.
- **State cells need typed public effects**: `-- ^n`, `-- ^bool`, `--
  ^^u8` plus a separate length cell for strings.
- **Path-sensitive control is a checker invariant.** `LEAVE`, `EXIT`, `throw`,
  `die` and `again` fold or kill paths per their control effect; divergent path
  arities are soundness bugs; after a dead path only structural closers (`else`,
  `then`, `loop`, `+loop`, `repeat`, `again`, `;]`) may follow.
- **Discharge counted loops before `exit`.** Each `do`/`?do` opens a frame;
  `unloop` removes the nearest; an `exit` needs one `unloop` per active loop in
  that definition or quotation; live branches agree on the remaining frames; a
  back edge or `leave` still owns its frame. `i`/`j` read the nearest and next
  frames of the current quotation or definition, never an enclosing quotation's;
  loop frames are separate from the typed return stack. A `do` whose every body
  path returns or throws has no normal continuation; `?do` keeps its zero-trip
  exit; `leave` is the explicit exit. `do` always takes its first turn. `?do`
  tests its bounds by its closer's rule before that turn: `?do … loop` enters
  only while start < limit, signed, so `-1 0 ?do` and
  `$8000000000000000 0 ?do` skip as `0 0 ?do` does and a count at or below
  zero takes no turn; `?do … +loop` skips only equal bounds, since its step may
  count down to a limit below the start. `loop` adds one and turns again only
  while index < limit, signed, so `0 5 do … loop` runs once, unlike Forth 2012's
  `LOOP`. `+loop` adds its step wrapping and ends only when the index crosses
  between limit-1 and limit in the step's direction (Forth 2012 6.1.0140):
  equal bounds run once with a negative step and a whole cycle with a positive
  one, unlike `loop`. The checker models frames, not trip counts, so the entry
  rule changes no effect.
- **`RECURSE` uses the declared effect**, with fresh type and row variables
  per call; keep the raw declared signature stable after `CHECK!`. What a word
  does with a quotation it takes is inferred from its body, not declared, so a
  `RECURSE` call shares that one answer with the word itself: a quotation that
  reads a local is never passed to `RECURSE` where the signature declares a
  plain quotation (`E-LOCAL-ESCAPE`), whether or not the word keeps it; a
  generic parameter takes one, and a literal handed to `RECURSE` at a `forall`
  input is judged as the same call to the finished word is. A word may pass
  its own quotation parameter down, and such a word still takes a reading
  quotation from outside:
  `: W ( n [ -- ] -- ) {: a:n q :} q execute a 0 > if a 1- q RECURSE then ;`.
- **Checked `catch` is quotation catch**: `[: WORD drop ;] catch`, consuming
  success outputs inside and keeping the exact code as data at an explicit
  recovery boundary; no arbitrary-xt catch. `( n -- n )`, `( n -- )`,
  `( str -- JSON:value )` and a body over `[ R -- S ]` are accepted, the last
  read only past `code 0<> if code throw then`, as a wrapper that restates a
  failure and throws it on reads it. A value the caught code needs travels on
  the data stack through the quotation; no staging variable.

  ```forth
  : W ( n -- n )
     [: dup USE … ;] catch
     {: rc:n :}
     CLEANUP rc 0<> if rc throw then ;
  ```
- **`finally`** is `( R [ R -- S ] [ -- ] -- S )`: body, then cleanup on return
  or catchable throw; cleanup takes and leaves nothing, and both may read the
  calling word's locals; a body error rethrows after cleanup even when the
  cleanup throws, and a cleanup error rethrows only when the body returned or
  a halt `TASK:PAUSE` began unwound it; a body error rethrown keeps the text
  and stamp its throw stated (`REASON:TEXT$`, `REASON:STAMP`), a caught fault's
  address and word included, whatever the cleanup states or catches; `die`
  skips cleanup. A
  `TASK:HALT` observed at `TASK:PAUSE` unwinds through `finally` the same way; a
  `catch` between the `PAUSE` and the task's root never resumes. A halt observed
  inside a cleanup cuts that cleanup short and keeps the body's error. `JOIN`
  then answers the body's error in flight, else a cleanup's error, else ok with
  a result the body stored before the halt, else `E-TASK-NO-RESULT`.
  `TASK:HALT-UNWIND` ( n -- ) serves a pending halt where `PAUSE` would,
  carrying n as the task's error, so a scope that ends under a halt keeps its
  own error. Implicit
  tails such as `[ -- ]` enforce their windows through wrappers and typed
  storage; name rows explicitly for generic callbacks (`[ R -- S ]`).
  A zero-initialized typed quotation may be fetched or dropped. Calling it
  jumps to address 0, which throws `EXIT-STATUS:MEMORY-FAULT` (110) after the
  record naming the calling word.
- **Higher-order signatures publish themselves** once `CHECK!` passes (`DIP`,
  `KEEP`, row callbacks).
- **Function passing is checked.** A quotation parameter (`[ a a -- bool ]`, `[
  a -- a ]`) is verified through a call chain AND inside a `?do`/`begin` loop:
  bind it as a local, thread it, `execute` it; heapsort, map, fold and filter
  all check.
- **Execution vectors are typed `defer` words.** `defer ACTION ( in -- out )`
  declares the effect; `: INIT ( -- ) [: IMPL ;] is ACTION ;` installs it, the
  checker proving the quotation matches exactly. No `variable`/`@ execute`
  tables, no `['] IMPL is ACTION`. An unset deferred word fails closed with the
  execution-vector error. A fixed engine callback cell stores one checked bridge
  (`[: ACTION ;] CELL !`) and changes only through `[: IMPL ;] is ACTION`.
  `@EXECUTE` is no replacement until its zero no-op has a checked model.
- **Phase tokens reach the side effect they order**: `asm`, `img`, `snap` flow
  through the final sign/write/header operation, not an early wrapper.
- **Seal the implicit row under declared inputs**: a stack-preserving trusted
  effect (`img -- img`, `fd -- fd`) must not satisfy output by binding an
  implicit base row that hides underflow.

## Owners and views

A C2 view is a checked borrow: `read-view<p,q,T>` is shared read access and
`mut-view<p,q,a,T>` exclusive access to elements of type `T`, where `p` is the
owner scope, `q` the loan ceiling (a root view has `q = p`) and `a` the
allocation provenance. Bounds, scope and authority are part of the type, not a
runtime address heuristic; an aggregate carries the union of its fields' scope
dependencies, nested generic and sum payloads included.

### The public owner recipe

Load `src/lib/c2-memory.f` and `src/lib/c2-bytes.f`. `C2-MEM:OWNER-SIZE` is the
byte length of an owner header; `C2-MEM:WITH-MUT` owns those bytes for one
callback. Inside it, pass `C2-MEM:SEED-OWNER` to `C2-MEM:WITH-INIT`; its
callback receives a unique `owner-state` view, `C2-MEM:BIND` turns that view
into the linear owner handle, and `C2-MEM:UNBIND` returns it before the
callback ends. The view `WITH-MUT` lends has region `C2-MEM:root<a>`, and `BIND` takes
only that region, so each signature on the way from `WITH-MUT` to `BIND` states
`C2-MEM:root<a>`. This certifies and runs:

```forth
require src/lib/c2-memory.f
require src/lib/c2-bytes.f
require src/lib/memory.f

package C2-EXAMPLE
private
: ADD ( C2-MEM:owner<p,i,a> -- C2-MEM:owner<p,i,a> )
   16 MEM:BYTES-ALLOC-LEN C2-MEM:ALLOC
   s" hi" >str C2-BYTES:COPY$ drop
   C2-MEM:PUBLISH drop ;
: OWNED ( mut-view<p,i,C2-MEM:root<a>,init<i,C2-MEM:owner-state>> -- mut-view<p,i,C2-MEM:root<a>,init<i,C2-MEM:owner-state>> )
   C2-MEM:BIND ADD C2-MEM:UNBIND ;
: ROOT ( mut-view<p,p,C2-MEM:root<a>,u8> -- mut-view<p,p,C2-MEM:root<a>,u8> )
   C2-MEM:SEED-OWNER [: OWNED ;] C2-MEM:WITH-INIT ;
public
: RUN ( -- )
   C2-MEM:OWNER-SIZE [: ROOT ;] C2-MEM:WITH-MUT ;
;package
```

- `C2-MEM:ALLOC` appends zeroed bytes to the **named** owner, even while an
  inner owner is active, so a later allocation typed for `p` stays owned by `p`
  after the inner scope ends.
- `C2-MEM:ALLOC-DISPOSE` ties an allocation to a foreign acquisition: its
  checked `[ mut-view<p,p,fresh-region-b,u8> -- ]` disposer consumes the
  unique view and completes the foreign release before reporting an error. The
  owner runs it once at close; a failed allocation runs none.
- `C2-BYTES` gives bounded copy, slice and length operations on live byte
  views.

### View and scope rules

A scoped owner combinator gives its callback a fresh rigid scope. Ordinary
calls may return views that depend on still-active input scopes; the
combinator's own result may hold only values independent of the scope it
closes. Independently owned scalar or document results may escape.

| Operation | Rule |
| --- | --- |
| Copy shared read view | Allowed while the owner scope is active. |
| Copy exclusive view | Rejected; a move or a bounded reborrow transfers access. |
| Read through shared view | Allowed within bounds; writes are rejected. |
| Reborrow exclusive view | The parent is suspended for the lexical child loan and restored after it; no parent use or overlapping sibling loan meanwhile. |
| Shared loan from exclusive access | Mutation is suspended for the whole shared-loan scope, copies included. |
| Return a view from an ordinary callee | Allowed; the effect keeps the scope dependency. |
| Export a view as its owner combinator's result | Rejected, through nested fields, generic wrappers and quotation payloads; handing a control handle back for cleanup is not export. |
| Store into a typed scoped record | Allowed only if the value cannot outlive the borrowed owner; the record keeps the field's dependency. |
| Store into globals, task slots or raw cells | Rejected for a scoped value. |
| Reach a family with a scope or region parameter through a pointer in a field, payload or base type, as in `^read-view<…>` or `^option<read-view<…>>` | Rejected at that family's name; hold the view in a field itself, a NEWTYPE or DEFTYPE base in a STRUCTURE's field. |
| Install into defer/XT state, enqueue or spawn a task | Rejected if it carries a scoped dependency out of its lexical scope. |
| Close a scoped owner explicitly | Rejected; only leaving its combinator ends the scope, after dependent values and loans end. |
| End an exclusive loan or initialized reader scope | Ends its child loans, consumes its authority and invalidates its fields; an enclosing source owner stays open. |

A unique view is consumed by a scope end or an end-loan operation; it is never
duplicated or turned into a raw shared pointer. Exclusive views and mutable
scoped aggregates are stack-only: a local rejects them, wrappers holding
exclusive authority included. Shared read views may be locals and keep their
dependencies. Local lookup never reborrows. Task transport needs separately
owned data.

### Binders

A child reborrow introduces a fresh ceiling `q` inside its parent's and keeps
both dependencies; ending `q` invalidates every child copy before parent access
resumes. Exclusive authority also keeps its allocation provenance: two values
of one nominal type are no evidence of disjoint storage. Rigid region
identities and declared separate fields supply that evidence; unknown overlap
rejects. Scope, region, extent and generation are distinct domains.

The callback binder `forall<…>` appears only in the callback input of an
authenticated scope operation (`C2-MEM:WITH-INIT`'s callback may declare
one). The operation checks the callback with a fresh rigid scope atom and
closes it at return or unwind; the rows around the binder cannot acquire the
atom, through stored fields, quotation payloads or the return stack. Ordinary helpers
quantify over scopes their inputs supply and cannot return one no input or live
binder supplies. A generated variant constructor's effect may name a header
scope or region parameter its payload does not:
`MAYBE:VACANT ( -- maybe<a,q> )`, the variant with no payload of a
`maybe<a,q>` whose other variant holds a `read-view<a,q,u8>`, holds nothing, so
it claims no borrow under `a` or `q`, as `OPTION:NONE` claims no `a`; a word
that states the same effect is still rejected. No ordinary declaration,
`fresh-region-*` included, mints scope authority: an annotation alone is not
authentication, and a higher-order wrapper must keep the scope operation and
its whole callback contract. A word with no declared effect whose inferred
effect would carry such a binder outside a callback input, as a word that
returns `[: WITH-SCOPE ;]` does, is rejected (`E-BINDER-PLACE`).

## Integer arithmetic

Cells are two's-complement 64-bit. The signed bounds are
`$8000000000000000` and `$7FFFFFFFFFFFFFFF`. `+`, `-` and `*` wrap
(`$7FFFFFFFFFFFFFFF 1 +` is `$8000000000000000`) and never reject. Division
is the one partial operation; its `-1` case is a contract every backend
answers alike.

- **A literal 0 divisor is rejected (`E-DIV-ZERO`); a computed one's answer is
  undefined**: the checker rejects a literal 0 at `/`, `mod` and `/mod`, and at
  a call of a word with a declared signature that divides by that input, one
  integer cell, with only stack words, locals, integer and string literals and
  calls before the division, as `: HALVE ( n n -- n ) / ;` does in
  `7 0 HALVE`. A call that does not divide by an input it pops takes that
  input, and any other token before the division (a control word, a quotation,
  a fetch or store, a return-stack word, `[char]`, `[']`) takes every input; a
  taken input admits any value. At run time nothing tests the divisor (arm64
  `sdiv` answers 0; x86-64 `idiv` and Wasm `i64.div_s` trap).
- **`$8000000000000000 -1 /` is `$8000000000000000`, and
  `$8000000000000000 -1 mod` is `0`.** The quotient `2^63` has no signed cell,
  so it wraps like `+`, `-`, `*`.
- **`.` prints every cell, including `$8000000000000000`**, and `FMT:SB-INT`
  prints the same digits.

## Errors

- **External error codes use `-999999..-100000`, inclusive.** Applications and
  separately distributed libraries allocate their own codes in this range.
  Habu's runtime, compiler, bundled libraries, tools and tests allocate outside
  it. Existing Habu codes, Forth-specified codes and process exit statuses keep
  their meanings.
- **Different errors in one process need different numeric codes.** Package
  names qualify constants, not thrown values. External packages choose
  nonoverlapping blocks within the external range; the application integrator
  resolves collisions among dependencies. Applications that never run together
  may reuse blocks. Re-export an existing error through its owner's constant.
  This is an allocation convention: the checker does not enforce it.
- Process exit statuses use only the `EXIT-STATUS` package, whose names and
  values are `src/core/exit-status.f`. No global `E-*` aliases.
- **Fallible words `throw` a named code** (`src/lib/error.f` or the owning
  module's package, e.g. `E-FS-PATH`), never a silent failure or an
  out-of-band flag.
- **`ERROR:CODE` declares a code with its name and text**, so a program can
  say what a thrown number means:
  `-9701 s" the provider rejected the key" ERROR:CODE E-KEY` defines `E-KEY` as
  a constant, as `constant` would, and records its name qualified by the open
  package (`MODEL:E-KEY` inside package MODEL) and the text. `ERROR:NAME$` and
  `ERROR:TEXT$` answer the declaration of a code, empty when there is
  none, and `LOG:CODE+` writes both after the number; `ERROR:NAMED` answers
  the code of a qualified name, 0 when none. `src/lib/error.f` states the
  rejections (CODE, CHECK). Codes minted in files that load before
  `src/lib/error.f` are plain constants and have no name or text.
- **`ERROR:FAULT` declares a code as `ERROR:CODE` does and marks it a fault**,
  a defect in the program or its environment rather than in what its caller
  gave; `ERROR:FAULT?` answers whether the declaration of a code was
  by `ERROR:FAULT`, so a program decides from the declaration, not a list,
  which throws to report as its own failure.
- **`REASON:THROW` throws a code with a text the thrower states**, the numbers
  that made it fail, `( ^u8 n n -- )`: the calling task keeps a copy of the
  span, replacing its earlier one unless a `finally` holds that one while its
  cleanup runs, so the span may be scratch; an empty span states nothing and
  throws the code plain.
  `REASON:TEXT$ ( n -- ^u8 n )` answers that text while the throw that
  stated it with code n, or a throw carrying it on, is the newest the task
  began, else empty, so a catch reads it before it runs anything that could
  throw; a throw of it nothing catches shows the text as its record's
  `reason` note; `src/lib/reason.f` states the contract a thrower and a
  catch keep. A caught memory fault's `REASON:TEXT$` of 110 answers its kind,
  address and word, as in `a read or write faulted, address
  0x0000000000000008, in W`, with `at 0x` and the code address in place of
  `in W` for code no word holds. `REASON:STAMP ( n -- n )` answers, under
  the same condition, the stamp of the throw that stated the text, which no other throw of the
  task has and a throw carrying the text on keeps, else 0; a throw stating
  the text again (`REASON:THROW` of `REASON:TEXT$`, `REASON:THROW-KEPT`,
  `TASK:JOIN`'s err) takes its own.
  `REASON:THROW-STAMPED ( ^u8 n n [ n -- ] -- )` throws as `REASON:THROW`
  does, an empty span stated too, after running the quotation with that
  throw's stamp, so a thrower records facts its catch finds by
  `REASON:STAMP`; a throw leaving the quotation goes on stated again under a
  stamp of its own, and the quotation begins no throw it catches itself,
  since that throw would take the stamp. A library writes such a text in parts between `REASON:OPEN`
  and `REASON:STOP ( n -- )`, which throws it: `AT`, `EXPECTED`, `FOUND` and
  `FIX` write the place and the separators of `L:C: expected X, found Y;
  fix`, and `APPEND`, `VISIBLE`, `QUOTE` and `BYTE` write the parts.
- **`catch` only at explicit recovery boundaries**: REPL/CLI wrappers, test
  assertions, outcome adapters returning the exact code, and the result only
  where it is 0. No `… catch drop`, no `catch 2drop`, no masking.
- A proven-impossible state throws its owning module's named state code
  (`E-ALLOC-STATE`). Habu has no `abort"`.
- **`throw` is catchable, `die` ends the process.** `throw` is the checker's
  exception edge, for recoverable and interactive paths (REPL recovery: `?`,
  the line's words lose their names, reread); `die` is no-return, for build
  makers and CLI boundaries where exiting is the contract.
- **Printing throws when its write fails.** `type`, `emit`, `cr`, `space`, `.`,
  `u.`, `f.`, `.s`, `."` and `.\"` write all their bytes to standard output or
  throw `E-FS-IO`, with the cause in `FS:ERRNO`: a full disk is `ENOSPC`, and a
  pipe whose reader has gone is `EPIPE` where `FD:WITH-NOSIGPIPE` holds off the
  signal that otherwise ends the process. A program started with a standard
  descriptor closed, or on Windows without a console, has the null device there.
  A Wasm module appends to the output buffer its host reads, so it has no write
  to fail.
- **A memory fault in Habu code is a throw.** A read, a write or a jump that
  faults (unmapped, unwritable or not executable memory) in a word's code
  writes the record `error[E-MEMORY-FAULT]: a read or write faulted`, or for
  a jump `error[E-MEMORY-FAULT]: a jump to an address holding no code`, with
  notes `address` and `in`, to fd 2 and throws
  `EXIT-STATUS:MEMORY-FAULT`, 110, on the faulting thread: a `catch` answers
  110, and `REASON:TEXT$` of 110 there answers the fault's kind, address and
  word; a task ends with 110 recorded while the others run, and an uncaught one
  exits 110. A fault in C code, a jump made inside a foreign call and a
  second fault while one is delivered still dump the registers and die by the
  signal. A stack overflow in Habu code is a throw too: an overflow of the
  data, return, loop or machine stack writes its record, such as
  `error[E-STACK-BOUNDS]: the data stack ran past its bounds` with note `in`
  and its help, and throws `EXIT-STATUS:STACK-BOUNDS`, 102, on its thread,
  where a `catch` or the task's join answers it and `REASON:TEXT$` of 102
  answers the stack, the address and the word. An overflow in C code, a
  machine-stack overflow while a fault is delivered, one on a thread with no
  catch frame, such as a stripped program's `MAIN` with none, one in a
  callback before its dispatch's catch, which reaches no catch of its
  caller's, and a machine-stack overflow on Windows keep the record and exit
  102. The throw recovers the thread, not the memory: a stray store into
  mapped memory does not fault and stays written. A fault is thrown from a
  load, a store or a jump and an overflow from any push or call, so a lock
  or guard taken without `finally` stays taken after either and the
  half-done work of the word that faulted stays half done: a word that holds
  a lock or guard releases it in `finally`. `src/habu/crash.f` states the
  cases in order.
- **`die` consumes a real message and code**, `( str n -- )`, never `0 0`
  as a fake string; model exits as no-return only at certified wrappers.
- **`die` writes its message as one line**: the span and then exactly one
  newline, so a message never carries its own `\n`; an empty span writes
  nothing, which is what a site passes after ending its own report with `cr`.
- **A word that never returns ends its branch.** After a call whose body ends in
  `die` or `throw`, the checker rejects any further token in the same branch,
  `exit` or a balancing value alike, as `E-DEAD-CODE`:

  ```forth
  ARG s" child" TOK= if CHILD-MAIN exit then
  ```

  Write `if CHILD-MAIN then`: the rest of the definition runs only on paths that
  can return. `execute` of a `[: … ;]` literal or a tick `['] W` whose body
  never returns ends the branch the same way, and so does `finally` when its
  body or cleanup never returns, since after a throw it throws again; `catch`
  returns even when its body never does, since a fault or an overflow in the
  body returns to it as a `throw` does. The checker follows the literal itself
  through stack words and locals of one definition; a word's result, a `then`
  joining two different literals and a cell carried into a loop are quotations
  that may return. A call to a word whose result row its inputs name only as
  quotations' outputs, such as `MEM:WITH-BYTES`'s
  `( … [ R ^u8 NUMBER:alloc-byte-len -- S ] -- S )`, ends the branch when each of
  those quotations is such a literal: `[: REJECT-SCOPE ;] MEM:WITH-BYTES ;`
  needs no `throw` after it. The checker does not follow such a call through a
  word with a return-stack clause (`| U -- U`), or to a quotation taken below a
  hidden- or layout-parameter cell, whose width differs between caller and
  word: those calls return.

## Engine limits ordinary source reaches

These ceilings are reachable from plain Habu rather than a runaway. Source past
one is rejected by name with the ceiling, and none truncates; the ceiling is a
named constant beside the code that enforces it. A
definition's captured text and its name have no ceiling: they grow with the
definition, and a map that fails throws `E-BODY-TEXT`.

- **A definition's effect depth**: a row of cells, where a cell's type adds the
  levels it nests, so a returned quotation's row counts from the cell that
  holds it. Past it the definition is uncheckable: `E-UNCHECKABLE`, `effect too
  deep to record (more than <cap> levels)`. A `defer` or `TRUSTED:`
  row that deep is `E-BAD-STORED-SIGNATURE` under
  `fix_signature_size`, with the same reason, and a local's type that deep
  `E-BAD-SIGNATURE` under `fix_signature_size`. Keep bulk values in a buffer,
  not on the stack, and name an inner callback's effect in a word of its own.
- **A declared type's nesting**: in a `STRUCTURE` or `ENUM` field, a `NEWTYPE`
  base or a `SUMTYPE` payload, each `^`, family application and type name opens
  one level and a quotation two, so `^^n` is three. Past the effect depth's
  ceiling the declaration is rejected at the token that opens the level,
  `E-BAD-DECLARATION`, `type nested too deep: at most <cap> levels`. Declare an
  inner part as a type of its own and use its name.
- **Data space**: `allot`, `align`, `,`, `c,`, `create`/`variable`/`defer` and
  the interpret-mode string literals that keep their text (all but `."`)
  advance the dictionary pointer. Past the DATA reservation the kernel throws
  `E-DATA-SPACE`, which a `catch` receives. Hold bulk data in
  `MEM:ALLOC-BYTES` or a `DYNAMIC-BUFFER`, not in the dictionary. On a
  task's thread every one of these sinks exits before it writes, as do
  `evaluate` and `evaluate-closed`; the main thread uses them while tasks run
  (the `src/lib/task.f` header).

## Constants

- **Named constants, no magic numbers.** Limits and codes are named
  constants in the module that owns them, stdlib throw codes in
  `src/lib/error.f`, exit statuses in `EXIT-STATUS`; a literal is acceptable
  only for a true primitive of the encoding (the `3`/`7` of the 3-bit tag),
  with a comment.
- **A constant has its value's type.** `5 constant N` is `( -- n )`, `5 >MS
  constant WAIT-MS` is `( -- ms )`, `true constant ON` is `( -- bool )`, a real
  literal gives `( -- r )`, and `N constant M` has `N`'s type. A number constant
  is rejected where a role, a flag or a pointer is taken, as a literal is:
  convert at the constant when every use is that role, else at the use. Its value
  counts as a literal's: it passes into a fixed-width input or output only when it
  fits, and a constant 0 is rejected as a divisor or a throw code.
  `--verify-only` runs nothing: it types a constant of a literal or of another
  constant so, and gives one whose value an expression makes `( -- a )`, which
  the load then types.
- **`$hex` for bit patterns, addresses, offsets and encodings; decimal for
  counts and quantities.** A format's constants keep its spec's spelling.
  `$hex` parses case-insensitively with an optional leading `-`.

## Testing

- What to test: [test/AGENTS.md](../test/AGENTS.md) "Writing tests".
  `T=`/`T<>` for scalars, `T$=` for strings, `TTRUE`/`TFALSE` for flags (not
  `T=`), `TTHROWS` for codes; several results compared top down, one assertion
  each.
- `src/lib/test/assert.f`, `suite.f` and `eval.f` are the test framework; a
  test file requires the ones it calls and its own dependencies. A suite file
  installs its hooks, declares groups and tests and runs them once; the `src/lib/test/suite.f` header states the hook set, the
  group modes and the test grammar.
- Runners keep no suite iteration state on the return stack while a test runs:
  tests may `catch`/`throw`, so loops use explicit index/count cells that a
  caught throw cannot truncate.
- Fixture helpers live in a private package; install them through `TEST:*`
  hooks rather than global stems such as `FOO-TEST-SETUP-N`.

```forth
require src/lib/test/assert.f
require src/lib/test/suite.f

package FEATURE-TEST

variable RUN-N

: RUNNER ( str -- )
   drop
   1 RUN-N +! ;

: INSTALL ( -- )
   [: RUNNER ;] TEST:RUNNER! ;

T-RESET
INSTALL
TEST:RESET

TEST:GROUP SEQ smoke
TEST:SUITE sample
   feature-test.f -- arg
TEST:;SUITE
TEST:;GROUP

TEST:RUN
RUN-N @ 1 T=
T-REPORT

;package
```

- Assert the specific outcome: inside checked definitions `[: WORD ;] TTHROWSQ`
  (it runs a `( -- )` quotation) or another `catch` with the
  exact code; top-level scripts that cannot push quotations use `' WORD
  TTHROWS`; diagnostics are captured and matched by substring.
- Property tests use `src/lib/property.f`; its header states how `PROP:CHECK`
  runs and reduces a property and how to write a generator.
- A claimed false reject is shown by a reduced program the checker rejects
  though its body keeps the declared effect.

### Diagnosing a checker miss

Reduce the failing checked program, identify the violated contract, decide
whether the defect is in a declaration, the checker, generated code or runtime,
fix that layer, and add a regression through the actual load path. A property
outside the type system's contract is stated as such and checked at the right
runtime or analysis layer.

## Comments & hygiene

- Comment rules: [forth-card.md](forth-card.md) "9 Comments".
- Remove scratch and debug prints before commit.
- A definition that fails to compile in raw engine mode reports the undefined
  word on stderr and may spill the rest of the definition through the
  interpreter. `tools/check.f --all-errors` and `--verify-only` report every
  rejected definition, each for the one fault the load rejects it for; the
  `src/core/rejection.f` header states the form of a rejection's record.

## Habu Native Tooling Gotchas

- **Native debugging**: [debugging.md](debugging.md) covers the stack display,
  breakpoints and the dump tools; `using DEBUG` opens the baked debugger.
- **Dictionary inspection is in-image**: `XREF`, `SEE` and `WORDS` read the
  live image's records; native inspection where runtime state matters.
- **`DYNAMIC-BUFFER NAME Type` for growing typed tables**: the stored types of
  `TYPED-BUFFER`, closed non-linear layouts included, **and `u8`, `u16`,
  `u32` and `char` at their own width**, the growable arrays of sub-cell integers; it
  and `ARENA` pack them. `count NAME-RESERVE` allocates at least that many elements
  and keeps contents; `index NAME` answers `^Type` and checks no index; a
  smaller reserve keeps the allocation; growth may move it, so retain indices
  and reacquire pointers. A growing reserve copies the whole old capacity, so
  stale cells beyond the old count survive: a column whose zero is a default is
  cleared over the newly exposed range by the reserving word.
  `NAME-RELEASE` frees the storage and is safe to repeat. The storage is
  transient: release before saving an image. Data a build keeps lives in
  dictionary storage: a fixed count in `TYPED-VARIABLE` or `TYPED-BUFFER`, a
  count a load sets in `DEFER-LAYOUT-BUFFER`. With `u8`, `index NAME` is `( n -- ^u8 )` at byte
  `index`, read and written with `c@`/`c!`, never cell `@`; with `char` it is
  `( n -- ^char )` and with `bool` `( n -- ^bool )` at byte `index`; with
  `u16` or `u32` it is `( n -- ^u16 )` or `( n -- ^u32 )` at byte `index`
  times 2 or 4. `@` and `!` through a `^char`, `^bool`, `^u16` or `^u32`
  element move its bytes, a fetch zero-extending, a bool's answering `true`
  for any byte but 0.
  `count NAME-RESERVE` counts
  elements, and the capacity is the request's bytes rounded up to a cell.
- **`DEFER-LAYOUT-BUFFER NAME Type` for a table a load sizes**: `index NAME` is
  `( n -- ^Type )` with no count in the declaration. `count NAME-GROW ( n -- )`
  sets the count and keeps the elements, zeroing those it exposes; past the
  capacity it moves the table to a region at least twice the old capacity.
  `count NAME-BIND ( n -- )` sets the count; past the capacity it moves to a
  fresh zeroed region of that count and drops the elements. Both allot in
  dictionary storage and declare the region's address and quotation cells, so a
  table a load grows, at top level or in a word top level runs, a later file
  included, is kept by a build with what those cells hold. A move leaves the old
  region zeroed and a pointer the accessor answered before it stale: keep
  indices. The type is one `LAYOUT-BUFFER` lays out, a `STRUCTURE` or a
  `NEWTYPE`; `n`, `bool`, a pointer or a quotation is rejected `E-BAD-STORAGE`
  ("no type a layout buffer can lay out"), so such a column is a one-field
  `STRUCTURE`. `NAME-BIND` and `NAME-GROW` must be free; the accessor checks no
  index.
- **An arena is a `^ARENA:arena` for records that share one lifetime**
  (`src/lib/arena.f`). `ARENA:NEW ( -- ^ARENA:arena )` makes one;
  `ARENA:NEW-IN ( ^ARENA:arena -- ^ARENA:arena )` makes a child, released
  with its parent or by itself first. `ARENA:ALLOC ( ^ARENA:arena n -- ^u8
  n )` answers zeroed, cell-aligned bytes that never move. The size must be
  positive; a request whose chunk of pages the OS cannot map throws
  `E-MEM-MAP` and leaves the arena unchanged. `ARENA:COPY ( str
  ^ARENA:arena -- str )` copies the bytes into the arena and answers them
  there; an empty string
  answers an empty string.
  `ARENA:ALLOC-DISPOSE (
  ^ARENA:arena n [ ^u8 -- ] -- ^u8 n )` answers such bytes and keeps an
  action the arena runs on them once, at its reset or release. `ARENA:RESET (
  ^ARENA:arena -- )` releases the children, runs the release actions newest
  first and empties the arena, whose handle stays valid; `ARENA:RELEASE` does
  the same and frees it, and a null handle is a no-op. An action that throws
  does not stop the others: the first code is rethrown after all have run.
  `ARENA:WITH ( R [ R &^ARENA:arena -- S ] -- S )` runs the body over a new
  arena, lent to it for the run, and releases it under `finally`. The handle is an ordinary pointer: a
  record field, a variable or a stack cell holds it, and copies share the arena.
  Not checked: a record or handle used after its arena is reset or released,
  and an arena shared between tasks, which take no lock and must serialise
  every call.
- **`ARENA NAME Type` for records in an arena**: the stored types of
  `DYNAMIC-BUFFER` that hand out no atom (an `xt` or a phantom index such as
  `extent-a`) and no `width<t>` in an introduction position, as `CAST:`
  defines them: the stored type is a pointee,
  so `[ -- xt ]`, `[ xt -- ]`, `[ -- extent-a ]` and `[ width<n> -- ]` all hand
  one out. It defines `NAME-NEW ( ^ARENA:arena -- ^Type )`, a fresh
  zeroed record, and `NAME-NEW-DISPOSE ( ^ARENA:arena [ ^Type -- ] --
  ^Type )`, whose action runs once when the arena is reset or released and
  must accept a zeroed record. The width is the declared type's, so a record's
  size always comes from the declaration. Both words must be free in both
  sections of the package they land in, Q for a qualified `Q:NAME`
  (`E-DUPLICATE-DEFINITION`). Nothing is defined when any check
  rejects, under `--all-errors` too.
- **`HEAP NAME Type` for a record with its own lifetime**: `NAME-NEW ( --
  ^Type )` answers a fresh zero-filled record and `NAME-RELEASE ( ^Type -- )`
  frees it. A pointer kept across NAME-RELEASE is stale, and releasing the
  same record twice corrupts the heap, so later NAME-NEWs can answer one
  record twice: a release is not safe to repeat. Nothing
  registers a record, so capture has no live-record check: release it before
  saving an image (a stripped image rejects a typed cell holding one). The
  declaration passes the storage definers' name gate and rejects an unknown
  type, defining nothing. The words
  that take and free a record are `DYNAMIC-STORAGE`'s private words, so a
  record's size always comes from the declared type; a record of a STRUCTURE
  type enters no other generic-pointer word.
- **Runtime-sized buffers use OS mappings.** `create … allot` consumes
  dictionary DATA; `src/lib/memory.f` allocates contiguous or separate 64K
  buffers and spans, bounded by cell-size overflow and OS allocation failure.
- **`create … allot`, `BUFFER:` and `TYPED-BUFFER` allot zeroed space on a
  cell-rounded address.** `create`, hence `variable`, rounds the data pointer to
  a cell before publishing, and `align` does on request. So a `create … allot`
  block and `src/lib/memory.f` memory are cell-aligned, and a block a foreign
  call reads as an aligned C object needs no alignment word of its own.
  `allot`, `c,` and `,` never realign: storage carved after byte-sized data is
  misaligned unless `align` precedes it. Every target's cells are eight
  little-endian bytes; `@` and `!` reach a cell at any byte address, and the
  cell of `atomic@`, `atomic!`, `atomic-add` or `atomic-cas` must be
  cell-aligned, the four bytes of `atomic-u32@` or `atomic-u32!` 4-byte-aligned.
- **The atomic words order memory for other threads; plain `@` and `!` do
  not.** On arm64 and x86-64 the atomic words are sequentially consistent
  with one another: every thread sees them in one order that keeps each
  thread's program order. Beside plain `@` and `!`:

  | Word | Order on both targets |
  |---|---|
  | `atomic@`, `atomic-u32@` | acquire: no access after it takes effect before it |
  | `atomic!`, `atomic-u32!` | release: every access before it takes effect before it |
  | `atomic-add`, `atomic-cas` | acquire and release; a failed `atomic-cas` acquires and writes nothing |
  | `fence` | every access before it takes effect before any after it |

  So a plain `!` before an `atomic!`, `atomic-add` or `atomic-cas` that writes
  is seen by a plain `@` on another thread once that thread's atomic word
  has read the value written, or one a later `atomic-add` or `atomic-cas` on
  that cell wrote. A plain `!` after an atomic store may be seen before it,
  and a plain `@` before an atomic load may answer an older value. x86-64
  orders more (each atomic write is a full barrier), which arm64 does not
  give. A Wasm module has one unshared memory, so no other thread reads it.
- **A created body's data follows its `create` before the next definition or
  datum.** A colon definition's `;`, a loaded file's end and `XREF:EFFECT$`
  may lay a facts text at `here`, a length cell then its bytes, then `align`;
  data written after one lands past the text instead of after the body.
- **Missing convenience words are not bugs in the standard.** Core lacks `pick`,
  `within`, `s>number?`, `move`, `fill`, `erase`, `bl`, `*/`, `0>`, `0>=`,
  `2*`, `hex`, `.r`, `value`, `to`, `cmove` and `bye`; each is
  `E-UNDEFINED` in a checked body (`: W ( -- ) bl ;`). Use cells, explicit
  increments and comparisons, and the checked byte and string helpers.
  `true`, `false`, `bool>n`, `U<`, `fdup`, `fover` and `fdrop` come from
  `src/lib/prelude.f`, which the engine already provides: writing `require
  src/lib/prelude.f` documents the dependency but is not load-bearing.
- **Escaped literals for readable snapshots**: `s"` reads no escapes; `S\"`,
  `C\"`, `.\"` accept C-style escapes (`\\`, `\"`/`\q`, `\n`, `\r`, `\t`,
  `\xNN`, `\z`, …) for direct JSON/source expected strings. `S\"` needs its
  delimiter space (`s\"\n"` is one undefined token) and reads `\u` as its own
  escape, so a fixture holding JSON writes `\\uXXXX`. Generated syntax from
  fields uses checked byte/field helpers or `src/lib/json/write.f`.
- **Emitter punctuation is semantic**: an assembler word ending in `,` emits,
  and differs from the bare name; source-shape regressions assert exact tokens;
  emitter stack comments describe the host stack (`( -- )`, `( n -- )`), and
  emitted runtime effects live in prose or the generated word's contract.

## Profiling

Where a program spends its time or holds its memory, each tool with where to
read how to run it:

- `src/habu/profiler.f`, the sampling profiler: counts timer ticks against the
  word whose code was running and its callers, on the thread that started it;
  built into hb on Linux and macOS, not Windows.
  [debugging.md](debugging.md#sampling-profiler) "Sampling profiler".
- `tools/build-profile.f`: hb's build, or a program's, under that profiler.
  [debugging.md](debugging.md#profiling-the-build) "Profiling the build".
- `tools/perf-map.f`: names the engine's words in Linux `perf script` output,
  which prints them as `[unknown]`.
  [debugging.md](debugging.md#cross-checking-with-external-perf)
  "Cross-checking with external perf".
- `tools/tier0-profile.f`: tier-0 compile time per definition, then the
  sampling profiler's report; its header gives the command.
- `tools/sparql-profile.f`: instructions, CPU time and peak arena bytes of
  `SPARQL:PARSE` and `SPARQL:COMPILE` for each query of a corpus, and the
  comparison of two such reports; its header gives the command.
- `hb --memory-profile FILE`, the memory profiler (`src/habu/memory-profiler.f`,
  Linux): records each mapping and heap call with the words that made it into
  FILE, which a kill leaves readable, and snapshots the resident pages;
  `tools/memory-report.f` prints FILE by allocating word and by table.
  [debugging.md](debugging.md#memory-profiler) "Memory profiler".

Comparing a change's run time: [debugging.md](debugging.md#timing-a-change)
"Timing a change".

## Native Forth Gotchas That Shape How We Write Code

- **Control words and ticks are compile-only**: `if`/`else`/`then`,
  `begin`/`while`/`repeat`, `[']`, `i`, `?do` and `;` live inside a `:`
  definition, never at top level; interpreted tests use `'` (`' WORD catch`).
  Both ticks resolve the name as a bare word does (the open scope, the globals,
  then the used publics), and a miss is `E-UNDEFINED`, catchable under
  `evaluate`. A tick is no presence probe: require the file that defines the
  word first.
- **A `begin <cond> while <body> repeat` condition may only add a flag.** The
  stack under the flag at `while` equals the stack at `begin`; a condition that
  net-produces carry values (`a u NEXT-TOKEN` leaving a span under the flag) is
  rejected at `repeat`. Establish loop-carried values before `begin`, or move
  the production into the body behind a peek-only flag.
- **A no-`else` `if` is stack-neutral**: a true branch that changes depth fails
  the merge at `then` (`expected: … actual:`); bind the consumed value in a
  local before the `if`, or add `else drop`.
- **Malformed control syntax is a rejection, not `uncheckable`**: orphan
  closers, unterminated frames, `i`/`j` outside enough loops and `leave` outside
  a loop reject the definition; `uncheckable` is for modeled-word gaps.
- **`case/of/endof/endcase`**: selector before `case`, key before `of`, arm
  before `endof`, default before `endcase`. `of` compares with the preserved
  selector; matched arms consume it; the default runs with it still on the stack
  until `endcase` drops it, so a value-producing default leaves the selector on
  top (`30 swap endcase`). Keys and selectors are integers; every live arm and
  the default unify to one data/return-stack effect.
- **`parse-name` answers a transient `( c-addr u )`** that the next
  `s"`/`."`/`refill` invalidates: copy the bytes into your own buffer at once
  with the checked byte helpers (there is no `move`); never hold the pointer
  across another parsing word.
- **`s" "` is empty**, not one space; emit byte `32` or a `*-SP` helper for a
  literal space.
- **Query a wordlist with `s" WORD" get-current search-wl`**: the xt, or zero.
  Habu has no `find-name`, `defined` or `[defined]`; `s" WORD" scope-find`
  answers the name's binding through the search order.
- **Fallible value-returning scanners validate first**: range and schema checks
  that `throw` go in a `--` helper, and the value-returning word's remaining
  path structurally returns its outputs; a final throw-only fallback in a `--
  value…` word confuses path-effect merging.

## Rules learned by rejection

These edge cases name the rejection at the boundary. The general rules are in the
sections above.

- **A file calls only what it requires itself.** `a.f` requires
  `src/lib/fs.f`; `b.f` requires `a.f` and calls `FS:EXISTS?`: that token is
  `E-UNREQUIRED`, help `add require src/lib/fs.f to b.f`, though a.f's
  require loaded fs.f. A type another file declares (a family, a linear type,
  a value record) is judged the same way at each token that names it. The rule is direct, not transitive, so a verdict rests
  on the file's own text and a facade that only requires others grants
  nothing. Text an `include` reads is the includer's. Text a word evaluates,
  or a definer renders, is no file's, since the file's own text does not show
  it: `: MAC ( -- ) s" PM:SEVEN drop" evaluate-closed ;` in a file that
  requires PM's file runs at the top level of one that does not, and
  `s" require pm.f" evaluate` leaves that file's own `PM:SEVEN` `E-UNREQUIRED`.
  A word such a text defines is the file's being read, and a file it loads is
  judged as itself. The boot prefix's words (the files
  `src/habu/boot-files.f` lists and those they load), a kernel primitive, a
  REPL or stdin definition and a word below a policy's seal, which its host
  admitted, are callable from any file, and a type declared before the seal
  is named from any file. A word or type of a file outside an open source root is
  callable or named from any file under it.

- **An immediate in a checked body runs while the body compiles.** Its effect
  is no step of the body, so it must be `( -- )`; it reads the tokens its
  `parses:` declaration states and writes nothing. `: V ( -- ) parse-name 2drop ;
  immediate` then `: F ( -- ) V x ;` is `E-UNMODELED-IMMEDIATE` at `V`; with
  `parses: V 1` after V's definition the checker takes F's body as if `V x`
  were not there, and F certifies. The newest declaration for a name wins. One whose
  effect is not `( -- )`, or that defines words or changes the definition it
  runs in, by text it evaluates there or an item it appends, is
  `E-UNMODELED-IMMEDIATE` at V, since the check never sees what it writes;
  so is one that may move the source root.

- **A ticked engine primitive is an opaque xt.** A primitive's effect is its
  `EPRIM:` entry at a call; no entry rides its xt, so `['] dup execute` and
  `['] NULL-PTR execute` are `E-EXEC-OPAQUE-XT`, and `['] NULL-PTR is W`
  is rejected at `is`. A quotation that calls the primitive carries its entry:
  `[: NULL-PTR ;] execute`. `: E ( -- xt ) ['] type ;` declares the token, and
  `E execute` is `E-EXEC-OPAQUE-XT` as well.

- **A callback's pass-through context is `a`, not `^a`.** `^a` is a
  pointer to cells, so a structure pointer does not fit it: with
  `: RUN ( ^a [ ^a -- ] -- ) execute ;`, `: GO ( ^box -- ) [: CB ;] RUN ;`
  over a `STRUCTURE box` is `E-MISMATCH` at `RUN` (`expected: ^a [ ^a --
  ] actual: ^box [ ^box -- ]`). Declared `( a [ a -- ] -- )`, the same
  call certifies.

- **`is` installs only a callable that works for every type its defer runs
  on.** A word's caller chooses the types of a callable the word takes, so
  with `defer D ( c -- c )`, `: K ( [ c -- c ] -- ) is D ;` is
  `E-CALLABLE-NARROW` at `is`: install a quotation or word made in `K`, or
  declare `D` with the types `K` takes. A parameter `[ R -- R ]` is chosen the
  same way; written `[ -- ]`, it runs on any stack. An unsigned word that
  installs its parameter takes `[ -- ]`, so a narrower callable is
  `E-MISMATCH` at the call. A loop installs again, on each pass, the callable
  the back edge leaves it, so a pass that leaves a narrower one,
  `[: drop 5 ;]` for `D` above, is `E-LOOP-CARRIED` at the back edge: install
  before the loop, or make the callable inside the pass.

- **`n` and `r` in a family argument are the integer and float types.**
  `: IN-FLOAT ( ALLOC:region<r> -- ) drop ;` takes no fresh region: the
  call is `E-MISMATCH`, with a note that `r` is the float type, not a type
  variable, and to name a type variable another letter; `n` gets the same
  note.

- **`OPAQUE` belongs in a package's field-bearing `STRUCTURE` header.** After
  the first field, it is `header clause after the first field`; twice, `a
  second OPAQUE clause in one declaration`; without fields, `opaque requires a
  family with fields`; outside a package, `OPAQUE requires a family declared
  in a package`. An `ENUM` rejects it as `unexpected token in enum
  declaration`. A rejected declaration rolls back.
- **A checker replay admits entries, never live namespace changes.** While one is
  open, a definer (`:`, `create`, `variable`, `constant`, `defer`, `TRUSTED:`,
  `CAST:`), `EXPORT`, a new `package` or `wordlist` throws
  `E-OVERLAY-OPEN` before the dictionary changes, and `undefine` throws it
  before retiring anything. Reopening an existing package is allowed. The
  throw is catchable; the replay still closes.
- **A literal `0 throw` is rejected (`E-THROW-ZERO`), and so is a literal 0 at
  a call of a word with a declared signature that throws that input, with only
  the tokens that carry a divisor (Integer arithmetic) before the `throw`, as
  `: FAIL ( n -- ) throw ;` does in `0 FAIL`; a computed 0, a caller bug,
  throws `E-THROW-ZERO`: a `catch` it reaches answers that code, so `catch`
  answers 0 only for a body that returned, and a text it unwinds stops with
  its record placed at the word that threw it in that text; out of a
  program's MAIN it prints that record with no place and exits 85.**
- **A caught code thrown in its own body throws on.** A `throw`, in the
  definition that caught it, of the code `catch` answered, moved by
  stack words or a local, tested, and through arms that all hold it,
  keeps the record the caught throw carried, placed where it was first
  thrown, unless a rejection has kept a record since, and the text it
  stated unless one has been stated since. So does a throw of that code
  that leaves a word the definition called with the cell as an input,
  whichever word inside threw it: `catch {: rc:n :} rc h SETTLE`. A code
  computed, joined with another value, returned from a word, stored in a
  field or a variable, or read in a quotation, and then thrown, is a new
  throw: its record is placed at the word that threw it in the innermost
  text it left.
- **A definition and a `(` comment close in the source that opened them.**
  Files, stdin and `evaluate` strings reject an open definition at their end
  (`E-VS-UNTERMINATED-DEFINITION`) or an open comment
  (`E-UNTERMINATED-COMMENT`).
  The first includes its stack comment, locals and quotations; a caught
  `evaluate` aborts the definition. A caught failed text begun outside a
  definition keeps its code and data and gives back its words' names and
  dictionary records (while a task runs, only their names): code or data it
  linked into older data stays valid, and a later `require` of a file it
  required loads the file again. Text evaluated while a definition is open
  may not close it with `;` (`E-VS-UNTERMINATED-DEFINITION`). Completed tokens in nested evaluations stay compiled in the
  outer definition after a caught rejection. The open-definition diagnostic
  locates the name (or `def-open` caller), the open-comment diagnostic its `(`,
  and the foreign-close diagnostic its `;`; stdin has no line location.
- **An output's fresh identity is minted per call, declared or inferred.** A
  name on a plain input is the argument's identity instead (**Rigid
  host-allocation identity domains**). With
  `defer RG-ONE ( -- fresh-region-a )`, `: USE-INF RG-ONE ;` records its
  region as a template slot, so `: T3 USE-INF USE-INF SAME-ID ;` (where
  `SAME-ID` is `( x x -- )`) compares two allocations:
  `E-RIGID-REGION-MISMATCH`, as two calls of `RG-ONE` are.
- **A rejected storage declaration defines nothing.** `LAYOUT-BUFFER`,
  `DEFER-LAYOUT-BUFFER`, `TYPED-BUFFER`, `TYPED-VARIABLE`, `DYNAMIC-BUFFER`,
  `ARENA` and `HEAP` require a valid storable type and name, plus a valid count
  where the definer takes one. Unknown, malformed or missing types; missing names; names
  with more than one `:`; and an invalid literal count are `E-BAD-STORAGE` at
  the offending token. The name is on the definer's line, the type starts on the
  name's line; a following-line token belongs to the next statement. A computed
  count below 1, or one whose elements do not fit in memory, is rejected
  `E-BAD-STORAGE` when the definer runs (status 70).
- **No storage is declared with a type that may hold a linear value.** A cell's
  type is believed at every read whatever bytes were written, so a cell over a
  token or a type variable, or over a quotation whose rows hold a token, a type
  variable or different tails, at any depth of the type, would mint the token
  for any package that writes the cell. `TYPED-VARIABLE HK [ -- Q:tok ]` is
  rejected `E-BAD-STORAGE`, as `^a`, `[ -- a ]`, `[ ^t ^t -- ]` and
  `[ R -- S ]` are; `[ n -- n ]` loads, and a `defer` names a quotation over a
  token or a type variable. Nor does a stored quotation type name a row:
  `TYPED-VARIABLE HK [ R -- R ]`, `[ R [ R -- R ] -- R ]` and a family
  argument `hook<[ R -- R ]>` are rejected `E-BAD-STORAGE` ("names a row");
  `[ -- ]` and `[ n -- n ]` run on any stack, and a `defer` names a callable
  that shares a row with its callback.
- **A saved cell holds one kind in every variant.** A build relocates each
  address cell of saved storage by its type, so a sum whose variants put an
  address in one variant's cell and a number or quotation in another's at the
  same cell cannot be relocated; a tag, an enum and a byte buffer's cells count
  as numbers. `SUMTYPE zmix VARIANT ref ^n ;VARIANT VARIANT num n ;VARIANT
  ;SUMTYPE` in `1 TYPED-BUFFER ZAM-BUF zmix` is rejected `E-BAD-STORAGE` ("holds
  an address and a number in cell 0 of an element, each in another variant");
  `option<^n>` loads, since `none` uses no cell. Scratch storage is not saved
  and takes any sum.
- **Fixed `TYPED-BUFFER` elements occupy whole cells.** A `bool`, `u16`,
  `u32` or `char` element or `TYPED-VARIABLE` sits at byte 0 of its cell.
  `2 TYPED-BUFFER TB u8` is rejected `E-BAD-STORAGE`. Use `n BUFFER: B` for fixed bytes, yielding
  `( -- ^u8 )`. `DYNAMIC-BUFFER` and `ARENA` store `u8`, `u16`, `u32`,
  `char` and `bool` (one byte each): `c@`/`c!` move a `u8`, and `@`/`!` move
  a `u16`, `u32`, `char` or `bool` at its width, a fetch zero-extending and a
  bool's answering `true` for any byte but 0. `create … allot`, `BUFFER:` and `TYPED-BUFFER`
  allocate zeroed, cell-aligned storage; `allot`, `c,` and `,` do not realign
  following storage (see **Habu Native Tooling Gotchas**).
- **A fixed buffer's count may be a literal, `( -- n )` word or expression.**
  The source pre-pass reads a literal without executing it: `0 TYPED-BUFFER B
  n` is `E-BAD-STORAGE`, while `$40
  TYPED-BUFFER B n` checks. A single nonliteral count token must resolve to a
  no-input word producing one `n`-compatible cell; an unknown, ambiguous or
  shadowed name, `variable`, or `( -- bool )` word is `E-BAD-STORAGE` (`count
  resolves to no ( -- n ) word`). Expressions such as `N 2 * TYPED-BUFFER B n`
  are evaluated by the load. A `( -- n )` word whose value is zero passes
  pre-verification, and the definer rejects it `E-BAD-STORAGE`. The same count
  rule applies to `LAYOUT-BUFFER`. A `STRUCTURE`'s `BUFFER` count is a
  literal or a `constant`'s name, never a colon word or an expression: a
  declaration runs no program code.
- **Parsing operands are data.** Top-level `'` and `char`, and body `[']` and
  `[char]`, consume the next blank-delimited token, even across lines, without
  treating its spelling as a comment, quote, definition or reserved name.
  Thus `char : constant COLON` and `: F ( -- n ) [char] ( ;` are valid.
  `char` and `[char]` take the operand's one byte: an operand of more bytes,
  as `[char] \"` or the UTF-8 `[char] é`, is `E-CHAR-TOO-LONG` at the
  operand, rc 70. A quote is `char "` or `[char] "`, and a backslash
  `char \` or `[char] \`. A lexical local takes precedence byte-for-byte
  over a keyword of the same spelling; `{: char :} char` reads the local and
  consumes no operand. A local declared in a block dies at its closer; an
  enclosing local in a quotation still binds and is read there. A dictionary
  word that parses, such as `require` or `SEE`, is resolved by scope and is not
  inferred to be a keyword from its spelling.
- **Definer names are raw `parse-name` operands.** `package (` names `(` and
  `: \ ( -- n ) 1 ;` names `\`; they do not open a comment or line
  comment. The type definers reject `(` or `\` as names (`E-BAD-NOMINAL-TYPE`
  for `DEFLINEAR` and `VALUE-RECORD`). A `MUTUAL`'s listed names and member
  headers are its body: comments there are skipped. A definer or parsing word without its
  operand is `E-MISSING-NAME` at the keyword in every `tools/check.f` mode,
  `--verify-only` included. A definer that declares an effect (`defer`,
  `TRUSTED:`, a `does>` clause, …) with no signature after its
  name, or one never closed, is `E-MISSING-SIGNATURE` (`add_signature`) at the
  definer, at `does>` for a clause. `--load` rejects `defer D` and such a
  clause the same way.
- **A `create … does>` clause declares its created words' effects.** The
  source pre-pass learns a scanned clause; for a resident definer, the checker
  latches the created-word effect at publication. A straight-line wrapper
  that calls exactly one definer and has no control frame, quotation, `exit`,
  `leave` or `recurse` inherits it. A `TRUSTED:` body's clause is a
  declaration even though its body is asserted. The same rule applies to a
  replacement clause (see **Structures And Enums**). A definer's `create`
  gives each word it makes `-- ^a` the moment it is made, at top level, in
  a package or under `evaluate`; a `does>` the definer then reaches replaces it
  with the clause effect, and a branch that `exit`s before `does>` leaves
  `-- ^a`.
- **Renderers can define words absent from source text.** A word whose body
  reaches `evaluate` or `evaluate-closed` marks the wordlist of its
  top-level call, and for types in a package's `global` section that
  package's public one. There, a later unresolved word or type name that may
  be its product is checked by the subsequent `bin/hb --load` run; in
  `--verify-only` it is `W-CHECK-DEFERRED` at the use and the verdict is
  `deferred`. A word that reaches `define-word` but no evaluate word, nominal
  registration, definition the check left to the run, or `defer` or quotation
  whose type states `renders` or `nominal` marks words alone: a later missing
  type is rejected. A top-level run of a word the check did not see, such as
  one a definer made, or of a definition the check left to the run, defers a
  later missing type, whether the statement runs it alone, in a structure's
  body or as a definer. A failure the check pins before that use decides the
  definition there, rejected or uncheckable; the load names the use instead
  when the run does not define it. Any call's mark covers every later name qualified by a
  package the check does not know, since a qualified definition, `DEFLINEAR`
  or `VALUE-RECORD` it renders may make it. The mark of a call outside every
  package covers every later bare use. The mark of a call in a package covers
  later uses anywhere in it and its parts, in its other section and after
  `;package` and a reopened `package` of it, and, when the mark is in the
  public wordlist, a use under `using` it and a qualified use from another
  package; an earlier use, a bare use in another package, or a qualified use
  of a product the private section holds still rejects, except that a call in
  the package's `global` section covers every later bare word.
  A `TRUSTED:` body carries
  bound calls' renderer facts, and a deferred body retains the facts of calls
  it binds. A call through a `defer` or an executed quotation has the facts
  its type states, and one stating `renders` may evaluate text. A quotation that makes one name has the type `[ -- creates ]`,
  and one that makes more or reads on has `[ -- parses creates ]`. A quotation
  that calls `recurse` has its definition's facts, as if run more than once. A word that
  runs a quotation it is handed, other than `execute`, `catch`, `finally` and a
  scope word given its callback, counts as running it more than once.
  A name already known to the checker resolves before any renderer mark, even
  if the generated product shadows it. A reached renderer without a read
  declaration group or `generates:` declaration is itself `W-CHECK-DEFERRED`, even
  without a later product use. A declared primary product closes that gap;
  other generated names remain deferred at their uses. Closing a read group with
  `;FUNCTION` or `;CALLBACK` is not a gap; a `;FUNCTION` with no declaration
  open is rejected as the load rejects it, unless a deferral before it left the
  declaration to the run.
  `EXPORT` preserves an engine-provided definer's coverage declaration; an
  export of a source-scanned definer remains deferred.
- **A word the check leaves to the run may keep its quotations, reject types its
  signature's type variables admit, throw, and divide by or throw what it takes.**
  Under `--verify-only` these are `W-CHECK-DEFERRED`, and the load decides each:
  handing it, or a word that hands its own parameter to it, a quotation that reads a
  local or does more than the parameter's type states; and, for it and for every
  word that calls it, a tick where its signature has a type variable, a call that
  leaves such a variable open, types it with anything but a plain scalar or hands a
  literal 0 to an integer it has not taken where the check stops, or hands on
  untaken to such an input of a word it calls, and a `catch` of a quotation that
  calls it.
- **A text-generating definer can declare its product with `generates:`.** At
  top level, after the definer, `generates: D ( effect )` assigns every word
  D makes that effect, as `does>` does. `FUNCTION:` and `CALLBACK:` instead
  supply their declaration groups. A `generates:` claim
  does not define the made word; the load judges its actual effect and any
  other products. An undefined D, a deferred D, a D no `parse-name` or `create`
  reaches through the words it calls (a `defer` or executed quotation counts only
  when its type states `parses` or `creates`), a duplicate declaration (including a clause or inherited
  definer effect), or an invalid effect is `E-GENERATES-DECL`. A used-scope
  conflict is `E-USING-SHADOW-GLOBAL` or `E-USING-AMBIGUOUS`. The
  name is one blank-delimited token; the signature opens at the first `(`
  after blanks, attached to a token or not, and closes at the first `)` byte;
  a line feed inside it stays in its token. The signature has a fixed byte
  cap. `undefine D` retires the declaration; `EXPORT` preserves the created-word
  effect. `--verify-only` reports an undeclared renderer product at its use as
  deferred. A declared product is checked against its declaration.
- **A definer can build a definition from words it found.**
  `define-word ( ^u8 n EFFECT:type -- )` opens, in the open package and
  section, the definition named by the string (one token, `E-MISSING-NAME`)
  with an effect the definer built from EFFECT's words (`EMPTY`, `IN`, `OUT`,
  `N`, `NAMED` (a built-in type's name, `n` or `bool`, else a family's
  spelling, `PKG:name` or a global family's bare name), `READ-TYPE` (one type of
  the text, `^u8` or `nullable<u8>`, read where the definer runs; a
  letter, a type variable's or a view's region's, is rejected at the line that
  ran the definer, since a definer's type takes its parameters from `NAMED`),
  `PTR`); a type that is no effect (given to `define-word`, `IN` or `OUT`), a
  definition whose effect and locals' types take more than 23 type parameters
  or a type a written signature could not state is `E-NOT-EFFECT`; a spelling that names no type is
  `E-UNKNOWN-SIGNATURE-TYPE`, and so is a name `READ-TYPE` meets that the running
  package does not know; with a definition open it is `E-DEFINITION-OPEN`.
  In the definer's body `postpone W` appends W bound to the record W names
  there, so no word the running package defines captures it, and is rejected
  where `['] W` is; when W is immediate it compiles a call of W, so
  `postpone ;` ends the definition as its `;` would. `literal ( n -- )`
  appends the number n, as its decimal text would. `compile, ( [ R -- S ]
  -- )` appends a call of the word whose entry
  the quotation is: a primitive's tick is an `xt`, which it rejects, and a
  quotation no named word enters is `E-NAMELESS-WORD`. `EFFECT:KEYWORD`,
  `EFFECT:OPERAND` (the variant an `of` arm or a `construct` takes),
  `EFFECT:TYPE-ITEM ( ^u8 n EFFECT:type -- )` and `EFFECT:CALL` append the
  item the string spells, as its text would; `EFFECT:CALL` binds the name where
  the definer runs, under that file's policy. Inside a `{:` group
  it appended with `EFFECT:KEYWORD`, `EFFECT:LOCAL ( EFFECT:type -- n )`
  declares a local of the type and answers its index, which
  `EFFECT:LOCAL@ ( n -- )` reads.
  `EFFECT:VARIABLE-OF ( ^u8 n EFFECT:type -- )` declares the variable the
  string names as `TYPED-VARIABLE` does; a type that may hold a linear value
  is rejected. An `EFFECT:type` ends with the load that built it and its
  node is then reused, so no storage, field or payload holds one (`a
  definer's type ends with the load that built it`): build it where it is
  used. `; ( -- )` ends the
  definition. Any of them with no definition open is `E-NO-DEFINITION`, and a
  throw a `catch` takes abandons a definition opened since that `catch` began.
  `postpone` is syntax, never a definition name. One limit: after `undefine W`,
  a definer compiled before rejects W, whose record is retired, instead of
  appending the new W.
- **Top-level source checking follows source order without executing it.** A
  token outside a known declaration is resolved as the loader would resolve
  it. Numbers use the engine's parser; `-3`, `$FF` and `1.5` are literals,
  an over-bound decimal is `E-LITERAL-RANGE`, and `1.`, `$GG`, other missing
  names and the compile-only words `if`, `does>`, `[char]`, `[']`, `[:` and
  `is` are `E-UNDEFINED` at their tokens before they run, and a compile-only
  word's record says to move it into a definition; `;` with no definition
  open is `E-NO-DEFINITION`. A malformed qualified name is
  `E-BAD-QUALIFIED-TOP-LEVEL`; ambiguous and global-shadowing `using` names
  get their body diagnostics. Top-level `PKG:tail` while PKG is open may find
  global `tail` if its public section lacks one; the selected word's own
  facts govern subsequent parsing and definitions. An uncertain resident
  immediate or loader may leave dependent source deferred rather than publish
  an uncertain definition.
- **A top-level step runs only when it is checked or deferred.** Each step
  takes the verdict the same token takes in a body: a checked step runs, as
  does one deferred to the run; a rejected or uncheckable one prints the body's
  diagnostic and throws the checker's rc before the word runs. A word the
  engine holds with no entry the step can see is `E-UNDEFINED`, as a body call
  to an unknown word is.
- **Unknown top-level parsers stop discovery unless declared.** A word whose
  body reaches `parse-name` or `create`, or a `defer`, may consume or define
  following tokens. A definer whose products' effect the check knows, and whose
  body has one `create` or definer call, outside a loop and with no `recurse`, and
  no other read, is checked through. So is one with no `create` or definer call
  whose body reaches `parse-name` once, outside a loop and with no `recurse`: it
  is taken to read only its name, and a call of it counts as a definer call. A
  quotation that creates counts as one
  such call under `execute`, `catch`, `finally` and a scope word's callback, and
  as several when handed to any other word that runs it. In `--verify-only`, any
  other word is
  `W-CHECK-STOPPED`; later text
  in the file or included file is not scanned because operands can cross
  lines. A reached renderer marks its wordlist under the rule above. A source
  declaration after a word's definition can bound its operands: `parses: W n`
  consumes `n` raw tokens, the first of them the name a definer makes;
  `parses-through: W n ( E1 E2 )` consumes those and
  through the first exact listed terminator. `n` is 1 or more in `parses:` and
  0 or more in `parses-through:`; parentheses
  and terminators are standalone tokens, terminators are case-sensitive and
  `)` cannot be one. The declaration is a source-prepass claim, never a
  runtime parser definition, compared with the bound the body gives: a word
  that reads at most one token takes only `parses: W 1`, and one not
  `TRUSTED:` that reads the same count on every path (no read inside a branch
  or loop or after an exit, each read of a known count) takes only that count.
  Bad target, no source-reading behavior, a declaration past a one-token
  reader or other than that count, bad count or malformed list is
  `E-PARSES-DECL`. Later declarations replace earlier ones;
  `undefine`/redefinition drops them; `EXPORT` copies them, but a calling
  wrapper does not inherit them. A declared call is still
  `W-CHECK-DEFERRED`; scanning resumes after its raw operands. EOF inside those operands leaves the call deferred.
  A `defer` and a primitive remain undeclared. A resident or cached
  dependency needs a declaration read by this check. A checked use must materialize a
  cold captured binding before a declaration can bound it.
  Calls through xts and defers remain opaque; a plain `create` wrapper without
  `does>` has no created-word effect in checked bodies; the `does>` clause's
  own parsing behavior gives its products no parser facts.
- **`names: W` marks literal references W resolves.** After W's definition,
  this declaration states that W looks up its top `str` input as a name. A
  directly preceding unescaped string literal in a body or at top level is
  then a use of the word spelled by its bytes. A bare name resolves globally;
  `PKG:TAIL` selects that package's public word, and only a word already
  visible at the literal binds. Computed strings, strings passed through a
  caller and escaped literals bind nothing. `EXPORT` copies the claim and
  redefinition drops it; a calling wrapper needs its own `names:` declaration. An
  absent target or one without a declared trailing `str` input is
  `E-NAMES-DECL`. The claim is not checked against W's body.
- **A `TRUSTED:` body may return loose cells as a declared family value.**
  Payload cells sit below the tag. A checked body must build the family value
  explicitly.
- **Binding follows the engine's selected word and its own metadata.** After
  `undefine dup  : dup ( n -- n ) 100 + ;`, `5 dup` answers 105 at either
  tier. Intrinsic typing belongs to the original engine word, not the new
  spelling; the same applies to package shadows and `EXPORT` aliases. A
  pending definition binds its own name before competing used publics. A
  checker-only entry with no engine word is `E-UNDEFINED` in compiled code,
  except that generated definitions in one checker scope may refer to entries
  recorded earlier in that scope (see **Naming**).
- **Literal and output punctuation matter.** `s"` does not interpret escapes;
  `S\"` does and needs its delimiter space (see **Habu Native Tooling
  Gotchas**). Native `.` prints a newline: `11 . 22 . cr` emits
  `11\n22\n\n`; use digit emitters for inline numbers.
- **Package `private` is visibility, not sealing.** Another file may reopen
  an application package and call its private words until its `seal-package`;
  an engine package is sealed by its build, and a sealed reopen is rejected.
  Multi-file owners seal only after their last file (see
  **Packages**).
- **A cast that introduces a pointer or xt requires a private package declaration.**
  `CAST: >BYTES ( n -- ^u8 )` and `CAST: >OP ( n -- [ n -- n ] )` are
  `E-CAST-MINT` at top level or under `public`. In a private section a
  type-variable pointee is admitted and rejects each type later bound to it
  that may hold a linear value, an atom or a width, at a recursive call too;
  `is` rejects a callable over such a variable into a cell over any type
  (`E-CAST-LINEAR`). A layout's fields carry
  the mint rule recursively: a `pfbox` whose field is `^u8` exposes that pointer through
  `PFBOX:UNMAKE` (see **Structures And Enums**). A `LINEAR:` token conversion
  similarly requires the declaring package's private section; bad payload,
  owner or scope is respectively `E-LINEAR-PAYLOAD`, `E-LINEAR-OWNER` or
  `E-LINEAR-SCOPE`. A checked body cannot declare one; outside callers use the
  owner's public words.

- **Fresh memory is bytes or numbers.** `map-anon`, `calloc` and `realloc`
  answer `^u8`; `MEM:ALLOC-BYTES` answers `^u8` and `MEM:ALLOC-CELLS` `^n`.
  `: NEWC ( -- ^a ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS ;` is
  `E-NONPARAMETRIC-EFFECT`, and `: T8 ( -- ^[ -- ] ) 8 MEM-ALLOC-PTR ;` is
  `E-MISMATCH`. A typed record comes from `ALLOC:NEW`, `VEC:NEW` or
  `MEM:WITH-RECORD`.
- **Nominal declaration placement and inference matter.** A `DEFTYPE` handed
  out by a definer's `does>` body must be public, so a reader can resolve the
  stored signature; a private one is `E-BAD-STORED-SIGNATURE`. A generated
  constructor takes each argument its payloads on the stack carry from them:
  in `( -- option<flag> ) 3 OPTION:SOME drop construct flag up OPTION:SOME`
  the first `OPTION:SOME` builds an `option<n>`. In a definition, an argument
  the family's width reads that no payload of the variant names takes the
  width of the value's consumer: the cell it is stored into, the local it
  binds, the call that takes it, the other arm or loop edge it joins or the
  declared output, so
  `( -- option<n> option<str> ) OPTION:NONE OPTION:NONE` builds one of each,
  and `5 RESULT:OK` bound to a `result<n,str>` local takes `str`. A stack
  word that moves, copies or drops the value (`drop`, `nip`, `swap`, `over`,
  `dup`, `>r`) decides nothing: the width stays open. One no
  consumer decides is one cell, as is one at top level, where the constructor
  runs before its consumer is read (`` `b` is one cell; `str` is 2 cells ``).
  A quotation body holds no payloads on its stack. An argument the width does
  not read never comes from the declared output: its use decides it, so
  `NULLABLE:NONE` passes where a `nullable<t>` of a three-cell record `t` is
  taken. Use
  a result family whose error alternatives are nullary, such as
  `ENUM foo-result<a>` with a payload-bearing success variant and nullary
  error variants. Spell an arity-one family with its argument in
  an effect (`family<PKG:t>`) and bare in `MATCH family`; the other form
  gives `wrong arity for type family`.
- **Atom prefixes and declaration keywords reserve family names.** An atom
  prefix such as `layout-` claims the whole lowercase `layout-*` namespace,
  so a conflicting enum variant is rejected. A grammar keyword such as
  `policy` and a value-record name already registered as `vr` similarly
  cannot name a family (`STRUCTURE vr` is rejected).
- **Nothing turns checking off.** `set-check` and `set-preflight` are private
  to `CHECK`, so a program that names them is `E-UNDEFINED`. A genuine missing
  primitive model is an `EPRIM:` entry in src/habu/prims.f.
- **A native build rejects a definition whose checker scan is rejected**, before
  publication. A failed native compile retracts only the pending definition's
  entries, preserving prior entries. If no entry supplies arity it rejects with the
  hook's reject status.
- **Native compile callbacks cannot change the checker store.** From scan
  completion through the last publication callback, a checker scan or a
  checker write (`generates:`, a linear, record or family declaration, a
  field owner, an extent mark) throws catchable `E-COMP-STATE` before
  mutation. The window closes on every exit, including throws, so a rejected
  definition cannot leave an orphaned type or entry. This applies to certified
  and hookless compilation.
- **`catch` requires a callable with a known effect.** Literal quotations,
  callable ticks, quotation parameters already on the stack and fetched
  typed quotations are admitted, whether they keep the stack, change it over
  the same tail or end their output row in another tail (`[ R -- S ]`, whose
  row only the success arm of the code gives back). At top level, where the
  engine's `catch` gives back the depth the body took, a body that changes the
  stack is `E-LAYOUT-VALUE` (`move the catch inside a definition`). `catch`
  leaves both stacks at its row's depths on throw, never their contents. Read
  the returned code; keep handles needed for cleanup in accessible storage or
  on proven-intact input cells.

- **A caught literal leaves possibly overwritten inputs stale.** In its
  fixed input window, a cell keeps its type only if every throw path leaves
  that exact value in place. Other cells become `stale<t>`;
  `E-STALE-READ` (`keep_value_before_catch`) rejects `@`, `c@`, arithmetic,
  typed locals, a declared output and other typed reads. A stale value may be
  moved, dropped (unless linear), or bound to an untyped local. A cell stale
  on either path into a join is stale after it: the join reads nothing. An
  open row in the caught window, one the body can reach through a declared row
  or a window cell typed over it, is stale like a fixed cell outside the evidence:
  every cell in it and its tail (`stale<A>`), on the data and the return
  stack. It may be moved whole; a declared output row, a typed read or a
  drop of a cell from it is rejected. So a helper that catches its quotation
  over an open row, `( R [ R -- R ] -- R )`, returns the row only on the
  success arm, as `catch {: code:n :} code 0<> if code throw then` does. The exact
  catch code proves normal output in the success arm of core `0=` (or false
  arm of core `0<>`); an unrelated zero, shadowed predicate or another
  catch's code proves nothing. A later catch still treats physically replaced
  values as replaced. Live loop back edges and `leave` keep each carried
  cell's proof and replacement status, except that a loop entered on the
  success arm may carry the cell through a word that drops its proof
  (catch-stale-suite.f A4). Quotation output carries replacement marks, but private success
  proofs do not escape its boundary; polymorphic effects transport types,
  not a particular catch's status.
- **Callee throw evidence follows the callable term.** A callee records which
  of its top declared input cells, up to a fixed depth, every throw path
  leaves untouched; deeper inputs count as not intact.
  A drop, swap or overwrite loses evidence even when the cell then holds
  another value of the same type, and so do a local pushed back in another
  input's place and a local read inside a quotation; a local pushed back in
  its own input's place keeps it (catch-stale-suite.f C16, C17).
  A cast, or a word whose body
  returns an input unchanged, hands that input's evidence to the output it
  becomes (`ERASE dup MINT swap` included). A called word that
  throws is assumed to overwrite its declared inputs unless its own body
  proves otherwise. The literal and `['] W` carry W's evidence in the cell
  that holds them, never in their type: stack words, `>r r>`, a local bound
  to it (read inside a quotation too) and a callee that passes that one input
  through carry it, and a quotation two paths pick from keeps the cells both
  keep. Any other quotation may throw and keeps no cell intact, so a catch of
  it leaves its window stale: a declared quotation parameter, a typed
  `xt<effect>` cell, a `defer`, a field or sum value it was taken out of, the
  result of a word that returns one of two inputs, and one a loop carries on
  either stack from the loop's entry, since a later pass may hold another
  quotation (catch-stale-suite.f CS-SECTION-INPUTS). Bind the literal to a
  local and run the local. A tick of a never-returning callee still fits
  against its declared output row.
- **Linear and multi-cell values respect the stale boundary.** A linear
  handle that a throw path of the caught body may replace or consume is
  stale: reading it is `E-STALE-READ`, and dropping it is a linear rejection.
  A callee whose every throw path keeps the handle leaves it live, through
  its quotation literal or `['] W` alike. Open the handle inside the caught
  body, or consume it before rethrowing. A body that changes the stack takes
  no cell that may be linear (`E-LINEAR-DROP`): a throw loses the cells it
  took. A linear output stays on the stack until the code is proved 0, and the
  other arm throws: dropping or binding a stale handle is `E-LINEAR-DROP`. A
  multi-cell value is one logical stale value (`stale<option<pt>>`): one `drop`
  removes it, an untyped local can transport it, and a typed use or `MATCH` is
  `E-STALE-READ`.
- **`depth` and `.s` count no value held in several cells.** They count raw
  cells, so over a layout value held in more than one cell, or one whose width
  is open in the word (`( option<a> -- ) depth`), both are `E-DEPTH-WIDE`,
  `count_values`: ``cannot count `option<n>`: it is one value held in 2
  cells``, or ``cannot count `option<a>`: it is one value, and how many cells
  it holds is not known here``. A one-cell enum or structure is counted. The
  rule judges the values the word's own row holds: a helper
  `: F ( -- n ) depth ;` called over `3 OPTION:SOME` answers its 2 cells. Take
  the value apart first (`MATCH` once its arguments are concrete, `UNMAKE`), or
  count the values another way.
- **`evaluate-closed ( str -- )` isolates a checked caller's stack.**
  A checked body calling `evaluate` is `E-UNSAFE`. Text under
  `evaluate-closed` starts at depth 0, cannot reach caller cells even through
  an xt, `catch` or `finally`, and must leave no cells or open definition.
  Underflow is catchable; residue is `E-EVAL-RESIDUE`; an unfinished
  definition is rejected as at the end of any source. Data-stack overflow
  exits, and on a task's thread evaluation exits before reading text. The open
  cases are under **Checked code and primitive boundaries**.
- **`TEST-EVAL` returns a measured value from text.** From
  `src/lib/test/eval.f`, `TEST-EVAL:N ( ^u8 n -- n )` takes exactly one cell,
  `TEST-EVAL:FLAG ( ^u8 n -- bool )` exactly one flag, and
  `TEST-EVAL:RC ( ^u8 n -- n )` returns the `evaluate-closed` throw code
  or zero. An empty N text underflows, `1 2` is `E-EVAL-RESIDUE`, `drop 1`
  underflows without touching caller cells, and an unfinished definition is
  rejected. N can run inside N's evaluated text. The value type remains
  checked at the caller: declaring bool for N's numeric result is
  `E-MISMATCH`.
- **A callable declared without an input row runs on any stack.** A
  declared `[ -- S ]`, `[ -- ]` or `[ n -- ]` names no row beneath its
  inputs, so the callee may run it on whatever stack it holds
  (`( R [ -- S ] -- S ) >r 5 r> execute`) and expects the declared rows
  back: `[ -- ]` and `[ n -- ]` give back the stack they ran on, so `[: ;]`
  is a `[ -- ]`. A callable that names the stack it runs on is not one, nor
  is one that keeps it where another row is declared back: `[: 1 ;]` or a
  forwarder's own `[ R -- B ]` passed as `[ -- S ]`, or one stored with `!`,
  installed with `is` or met at a branch join, is `E-MISMATCH`, reason
  `callable row escape: …; held row A would escape into B`, naming the
  declared row and the row it would escape into. A generic
  word such as `( a a -- a )` does not let one callable narrow another's
  declared row. Declare `[ R -- S ]` from the word's input row, as in
  `( R [ R -- S ] -- S )`, when the callable may read the stack beneath it.
- **A quotation a body ran keeps the type it ran at.** Running a quotation
  (`execute`, `catch`, `finally`) or handing it to a declared callable slot
  proves only what its type said then. A loop, a literal or an unsigned
  definition that narrows a quotation it received after running it is
  rejected: `[: ;] swap 0 ?do dup execute drop [: swap ;] loop` is
  `E-LOOP-CARRIED`, `this pass narrows a quotation the body ran on any
  stack`, and the end of a literal or an unsigned definition is
  `E-MISMATCH`, `the body narrows an input quotation after running it on any
  stack`. An unsigned word that runs an input quotation on any stack infers
  `[ -- ]` for it: `: T6 IF drop [: ;] THEN [: ;] swap execute execute ;`
  takes `[ -- ] bool`, so `5 [: drop 7 ;] false T6` is `E-MISMATCH`. A loop's
  back edge that carries a quotation with a fact (`creates`, `renders`) the one
  the loop started with lacks is `E-LOOP-CARRIED` where a pass keeps the
  quotation it starts on, as in `[: drop ;] begin dup XV ! drop [: create , ;]
  over 0 > until`: start the loop with a quotation whose type states the
  facts. A later pass starts on another value than the first, so a quotation
  kept before the loop, as in `[: drop ;] dup XV ! begin drop [: create , ;]
  over 0 > until`, or one only run or dropped, lets the carried one gain facts
  from pass to pass.
- **A quotation is bounded by every type that keeps it, where it is handed or
  wherever it is handed on.** Handing a quotation to a value hands it to every
  quotation the value may be. With `TYPED-VARIABLE FL bool` and
  `TYPED-VARIABLE KV [ -- ]`, `: R2 ( [ -- ] [ -- ] -- ) {: q k :} FL @ if k
  else q then KV ! ;` keeps both, so `[: parse-name drop ;] [: ;] R2` is
  `E-MISMATCH` at `R2`, `this quotation does more than the type that keeps it
  states`. So it is at `R3`, which stores only k but hands q on as k:
  `: R3 ( n [ -- ] [ -- ] -- ) {: a q k :} a 0 > if a 1- k q recurse else q
  execute k KV ! then ;`. A quotation that meets a kept one and is only run
  is not kept: `FL @ if k else q then execute k KV !` takes any q.
- **A quotation type inside a quotation type counts as kept.** In
  `: W ( [ [ -- ] -- ] -- )` the inner `[ -- ]` takes only a quotation with no
  facts, though W only runs the outer one: `: W ( [ [ -- ] -- ] -- ) [:
  parse-name type ;] swap execute ;` is `E-MISMATCH` at `execute`, `this
  quotation does more than the type that keeps it states`. A literal or ticked
  word a cell keeps is still judged by its own body where the program hands it
  a value: with `TYPED-VARIABLE XK [ [ -- ] -- ]`, `[: drop ;] dup XK ! [: x
  drop ;] swap execute` loads, as does running it first, or storing it in one
  arm of an `if` and running it in the other, since it drops what it is
  handed; `XK @ [: x drop ;] swap execute` is `E-LOCAL-ESCAPE`, as the cell's
  quotation may keep its input. A run charges only its own copy what it is
  handed: with `: RUNR ( [ -- renders ] -- ) execute ;` and `defer RW ( --
  renders )`, `['] RUNR dup XK ! ['] RW swap execute` loads, since what XK
  keeps is handed only a `[ -- ]`.
- **A family argument a field puts inside a quotation type counts as kept
  wherever it appears.** With `STRUCTURE two<a> FIELD x a FIELD y [ a -- ]
  ;STRUCTURE`, OPAQUE or not, the `[ -- ]` a `two<[ -- ]>`'s `y` takes accepts
  only a quotation with no facts: `: K ( two<[ -- ]> -- ) TWO:UNMAKE nip [:
  parse-name type ;] swap execute ;` is `E-MISMATCH` at `execute`, `this
  quotation does more than the type that keeps it states`. So is `[:
  parse-name type ;] [: drop ;] TWO:MAKE` in a word that returns a
  `two<[ -- ]>`, at `TWO:MAKE`, since `x` is kept the same.
- **Return-stack cells never cross a signature or quotation boundary.** The
  only admitted `|` notation is the same single row variable on both sides;
  cell entries, a bar on only one side, and such entries in quotation types
  are `E-BAD-SIGNATURE` (or `E-BAD-STORED-SIGNATURE` for `TRUSTED:`, `defer`
  and `CAST:`), repair `fix_return_stack`. A literal that pushes a
  cell for its caller to pop, or pops one the caller pushed, is `E-RETURN-STACK`
  at `;]`; an unsigned definition's `r@` or `r>` on an input it did not push
  is rejected at the token. Use `>r … r>` within one definition (see
  **Checker & type model**).
- **A string handed to the OS or a C library holds no 0 byte.** The byte
  would end it early. `FFI:CSTR` rejects it before writing a byte, as
  `E-FFI-NUL`; the engine's `PATHZ` and `PATH0` reject it as `E-PATH-NUL`. So
  `s\" a\zb"` is `E-FFI-NUL` at `FS:EXISTS?` and `E-PATH-NUL` at `required`.

## Spans: a pointer that carries its reach

A word reads bytes as `str` and writes them into a `^VEC:vector<u8>`, which
grows; a row never says `^u8 n`. A `SPAN:span<u8>` is for storage a word is
handed to index, within the reach it carries: the caller keeps every index,
narrowing and copy inside that reach, and nothing tests it at run time. Take
one from a producer — `n SPAN-BUFFER: NAME`, `n SPAN-CELLS: NAME`,
`MEM:ALLOC-SPAN`, whose length is positive (0 throws `E-MEM-MAP`: the
system maps no empty storage) — or narrow one with `SPAN:SKIP` / `SPAN:TAKE` /
`SPAN:SUB`.
`SPAN:BYTES` views a `SPAN:span<n>` as its bytes and `SPAN:>CELLS` views a
`SPAN:span<u8>` as cells.
`SPAN:MAKE` makes a reach from an address and a number the caller owes; it
belongs to library source,
and so does bare `BYTE-COPY`. The primitives `>span` and `span>` cross between
a span and `^a n` unchecked, as `>str` and `str>` do for `str`; code that
loads before `src/lib/span.f` uses them. `read`, `readlink`, `realpath` and
`getdirentries64` write into a `SPAN:span<u8>`. The reach is counted in bytes
whatever the element type.
