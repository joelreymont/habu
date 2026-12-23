# Habu in one card

Read this instead of [forth.md](forth.md). Every rejection below was measured
on `bin/hb`; every other claim condenses the forth.md
heading named at the end of its section; section 10 says which heading to open
when this runs out.

## Find and use a word

Pick the lookup for what you do not know:

- **Which file defines it?** Run `bin/hb --load tools/locate.f -- 'PG:CONNECT'`
  from the matching source tree. LOCATE gives the source file, package,
  visibility and declaration. That tells you what to `require` directly.
- **What is its checked stack effect or result type?** If you know the word
  but not its type, run **XREF before writing the call**. Load the defining
  file, then inspect the live word. XREF prints the checker's recorded effect
  when one exists; it does not find unloaded words.
- **How does a caller use the result?** Run
  `bin/hb --load tools/where.f -- 'PG:CONNECT'` and read one caller.
  Do not run every lookup if one has answered the question.

For example, in a shell:

```sh
printf '%s\n' 'require src/lib/process-command.f' \
  'XREF CMD:RUN-OUTCOME' 'XREF PROCESS:ENDING>RC' | bin/hb
```

The effects are `( CMD:command str ms -- CMD:command process:ending )`
and `( process:ending -- rc )`, respectively. Quote Forth names in shell
commands, especially names containing `>`, `<`, or `$`, so the shell
passes them as literal names.

Place a `[: … ;]` quotation inside a definition, not at file top level.
For a script, define the entry word, then call it at top level:

```forth
: MAIN ( -- ) [: 42 . ;] execute ;
MAIN
```

Run the smallest relevant check or test before rebuilding the full suite.

If XREF prints only a dictionary record, read the declaration and check a
small caller. The published Linux x86-64 v1.3.0 seed predates effect output;
building a newer engine is required to get it.

Two common native-code traps:

- A row range can be empty. Use `count 0 ?do … loop` for a runtime row or
  key count; plain `do` enters the body even when both bounds are zero.
- `TASK:+USERS` defines an indexed accessor, not a base address.
  After `8 TASK:+USERS SCRATCH-SLOT n`, `3 SCRATCH-SLOT` yields the address
  of slot three; `42 3 SCRATCH-SLOT !` writes that slot. Don't add a byte
  offset or call the accessor without an index.

## 1 Names and packages

Our words UPPER-CASE, generated words too (`TCP4-READ--RESULT:DATA`), built-ins
as-is (`dup`, `?do`). Lowercase is for keywords (`public`, `construct`) and for
type, field and variant names (`( -- TCP4:read-result )`, `data OF`). Hyphens,
never underscores, in word *and* file names. Predicates end `?`, conversions are
`>X`, fetch/store `X@` / `X!`, scope pairs are `FOO … ;FOO`. `$hex` for
machine-adjacent numbers. Every module is a package, a vocabulary named for its
subject, the thing its words operate on, as it is commonly called or by a short
form of its words (`NUMFMT`, OOXML's `numFmt`), never by initials coined for the
package, an operation or an adjective: `JSON:READ-NEXT`, not `JR:NEXT`;
`JSON:WRITE-OBJECT-START`, not `JSON-WRITE:OBJECT-START`; `HISTORY:SIMILAR`, not
`SIMILAR:LOTS`. To name one, list its words, say in a sentence what they operate
on and take that noun; if a package already has it, the words go there. A
subject's reading and writing words share it.
Names use standard programming terms (error, rejection), and helpers with
one meaning are one word. A library for a protocol names things in that
protocol's words (MCP's tool result and content blocks, not answers), stored
records included.

```forth
package HB
: HELPER ( n -- n ) 2 * ;        \ private: visible only while HB is open
public
: COUNT ( -- n ) 5 HELPER ;      \ callers write HB:COUNT
;package
```

- A file is one module (forth.md **Packages**): one package named after the
  file or, in a directory named after a package, that package reopened with
  one part named after the file (`app/core.f`: `APP`, part `CORE`).
- A qualified name is one non-edge colon, `HB:COUNT`, and selects a package's
  **public** wordlist: `HB:HELPER` is `E-UNDEFINED`, and so is a bare `COUNT`
  outside HB. Match the case of qualifier and tail. Qualify only *across*
  boundaries; in HB's own files reopen `package HB` and call bare.
- **A qualified name can never land in a private wordlist.** `: Q:Y ( -- n ) 5 ;`
  inside `package P private` publishes `Y` into wordlist `Q`, where `Q:Y`
  resolves it while `P:Y` stays `E-UNDEFINED`. Define into a package
  by being in it, never by qualifying.
- Call another package's public word as `NAME:WORD`, or import NAME's publics
  for bare calls with `using NAME … ;using`: pick whichever makes the source
  shorter and clearer, such as `using` in a file that calls one package
  throughout. A bare tail a global also owns is rejected (§ 3) — rename the
  public. A file loaded under a `using` resolves through it. Close a using
  opened before `package` after `;package`: a `;using` inside the package that
  would close it is rejected as `E-USING-OUTER`, status 70. A load file is a
  using scope too: a `;using` in an included file or `evaluate` buffer that
  would close its includer's using is rejected the same way.
- `package B` in package A's private section, in the file or string A is
  open in and under no `using` A opened, opens the **part** `A:B`; a part
  holds no parts. Inside A and its parts `B:X` in a word or a family type,
  `using B` and `: B:Q` name the part first, then a top-level B; outside A
  nothing reaches it, `A:B:X` included, and a top-level `package B` is another
  package. A `DEFLINEAR` or `VALUE-RECORD` name `B:X` is an exact global
  spelling no part shadows: it is rejected while top-level B or a part named B
  declares the family X (`checker: bad or duplicate signature type`, or
  `checker: bad or duplicate value-record type` for `VALUE-RECORD`, rc 70), and
  that family is rejected while the name exists (for `NEWTYPE x`, `bad newtype
  declaration 'x': reserved name`, rc 70). `;package` of a part returns to A's
  private section. `package` anywhere else inside a package is rejected
  `E-PKG-CONTEXT`, rc 70, and so is a `;package` in an included file or
  `evaluate` buffer that would close its includer's package.
- `global` in a package sends the definitions after it to the global
  wordlist; their bodies still call the package's private words (`: P-GO ( --
  n ) HELP ;` is called `P-GO`; `P:P-GO` is `E-UNDEFINED`). Outside a
  package it is rejected `E-PKG-CONTEXT`, rc 70.
- `[package] ( -- str )`: the open package's name in lower case (`hb`, a
  part's `hb:b`), empty outside one; a literal in a body, pushed at top level.
- `VOCABULARY:PACKAGE? ( str -- bool )` (`src/lib/vocabulary.f`): whether a
  top-level package of that name is defined, any case; it changes no search
  order and runs on any task, seeing the packages defined before it started.
- `EXPORT NAME` in a public section re-exports an existing word under its own
  tail: same xt, same effect, no body. `EXPORT PKG:NAME` also takes a private
  `NAME` of a package that is not sealed (`E-SEALED-PACKAGE` once sealed),
  an engine-owned primitive such as `BOOT:data-base` included; a global
  primitive (`dup`) is `E-EXPORT-PRIM`. A bare `NAME` only a `using` brings
  in is `E-EXPORT-UNDEFINED`: write `EXPORT U:NAME`.
- The package keyword `seal-package` seals the open package: a later
  `package` of it, or a definition or `EXPORT` into it, is
  `E-SEALED-PACKAGE`, rc 70, and `tools/check.f` rejects the same. A sealed
  package's private words are out of another package's `EXPORT`. Outside a
  package: `E-PKG-CONTEXT`, rc 70; in a body or after `'`, as
  `public` there, `E-UNDEFINED`. A multi-file owner seals after its last file.
  A build seals every package its engine files made before program source.
- At top level `host` and `target` are the section words
  ([xcomp.md](xcomp.md#host-and-target-words)). Where a word named `HOST` or
  `TARGET` is in scope the bare token is rejected, `E-KEYWORD-WORD`, rc 70:
  rename the word or call it qualified; a body or `'` names the word.
- A wordlist is a no-duplicate set, case-insensitively: a second `: R` is
  `E-DUPLICATE-DEFINITION`; `undefine R` first to replace one. A package's
  private and public sections share one set of names, so a public `R` beside
  a private `R` is rejected at the second, whichever came first, and so is a
  `global`-section `R` after either; `EXPORT R` of the package's own `R` is
  that word, not a second one. A `does>`
  definer `R` also claims `R;does` there, and so does `EXPORT R`. The new `R`
  is checked and called as itself even when it spells an engine word: the
  checker's rules for `@`, `!` and the like belong to the engine's
  own word, which a redefinition is not.
- A call binds a word the engine holds. A name only the checker knows, an entry
  recorded or scanned without a definition, is `E-UNDEFINED` in a body, except
  that generated definitions inside one checker replay may call entries recorded
  earlier in it. A definition (`:`, `create`, …), a new `package` or a
  `wordlist` made while a checker replay is open throws `E-OVERLAY-OPEN` where
  it is made, and so does an `undefine` run there, before it retires anything.
- Keywords (`I`, `DO`, `IF`, `;match`, `package`, `create`, `char`, `'`,
  `;`, `:}`, …) cannot be definition names: every definer rejects them,
  `E-RESERVED-DEFINITION`, rc 70. A number-shaped name (`: 42`, an
  overflowed `: 99999999999999999999` too) is rejected by every definer: rc 70.

forth.md: **Naming**, **Packages**, **Importing … with `using`**, **Rules
learned by rejection**.

## 2 Effects, locals, quotations

Every definition carries `( before -- after )` and the checker reads it as the
signature. Type tokens only (`n`, `u8`, `bool`, `xt`, `^a`, `^u8`, `idx`,
`len`, `fd`, `rc`), never role prose like `( got want -- )`. `n`, `f` and
`r` are the integer, flag and float types, never type variables:
`( ALLOC:region<r> -- )` takes no fresh region (`E-MISMATCH`).
`xt` is a ticked engine primitive's token (`['] type`), which checked code
cannot execute: `E-EXEC-OPAQUE-XT`.
`width<t>` is one cell holding the bytes `t` takes in storage; `width>n` reads
them, `width<u8>` is not `width<u32>` or `width<n>`, and no storage, field or
cast holds or yields one.
`[type] t` in a body makes one for a closed type `ARENA` stores; it rejects a
linear, `xt` or quotation type, or one open in a scope or of open
width (`E-BAD-STORAGE`, naming a linear, quotation, scope or open-width
cause). Of `node<q>`, a record open in `q`, it makes a `width-in<q,node<q>>`
(`width-in>n` reads it) when every other variable stands beneath a pointer in
its by-value members: `ALLOC:NEW-IN` and `VEC:NEW-IN` take it with the
`ALLOC:region<q>` `ALLOC:>REGION` names, so the record is made in that region
and a field typed with `q` takes only pointers made there.

- A row's `str` is one string value, which `s"` gives; a file whose first
  line is `split-str` reads it as `^u8 n`. Unmarked, `s" a" STR:LTRIM` passes
  (forth.md **Types**). `s" a\n"` is the four characters as written;
  `s\" a\n"` reads escapes: `\n`, `\t`, `\r`, `\"`, `\\`, `\xHH`, `\z` for
  a zero byte (`src/habu/escape.f`).
- A word reads bytes as `str` and writes them into a `^VEC:vector<u8>`; a
  row never says `^u8 n`. A pointer with an offset or an index is not a
  span; a block of cells or points is one, and passes as `str`.
- A cell address is `^a`, `n` only a genuine scalar.
  `^a` needs a body that keeps the pointee parametric — a `^` local admits
  `@` and `!`, but reading the cell specialises `a`; read it as a number and
  declare `( ^n -- n )`. `^u8` is a byte span — `c@`/`c!`; cell `@` on it
  is `E-MISMATCH`. `@` and `!` through a `^u16`, `^u32`, `^char` or `^bool`
  move its bytes, a fetch zero-extending, a bool's answering `true` for any
  byte but 0; the global `w@`/`w!` and `l@`/`l!` stay.

  ```forth
  : PEEK-A ( ^a -- n )    \ E-NONPARAMETRIC-EFFECT: a is specialised
     {: p:^ :}
     p @ ;

  : PEEK-N ( ^n -- n )    \ certifies
     {: p:^ :}
     p @ ;
  ```
- A type var named only behind `^`, a quotation's rows included, or in a
  family argument the family's width does not read, takes any stored type, a
  record of open width included: `: SAME ( ^t -- ^t ) ;` takes `^turn` and
  `^box<a>`. On a quotation's own row (`[ -- t ]`) it is one cell; moving,
  dropping or running the quotation keeps its `^t` stored. Fetching, storing
  or stepping through it, or passing it to
  a `defer`, `RECURSE` or any primitive but a distance, a pointer comparison,
  `PTR>N`, `byte-view`, `>span` and `span>`, makes it one cell: a record is
  `E-MISMATCH` at the call.
- A type var named on the stack, alone or as an argument a family's width
  reads (`( box<a> a -- a )`), and elsewhere only behind `^` or in a family
  argument the width does not read, whose body only moves it (stack words,
  locals, calls of words that only move theirs), also takes a one-cell enum,
  sum or structure; passing it, or a pointer to it, to a primitive, a `defer`
  or `RECURSE` makes it one plain cell, and a wider or possibly linear value
  is rejected at the call. An unsigned definition's or an undeclared quotation literal's
  input is moved whole by the stack words that take it once the body, or
  the word the literal is passed to, names its type: `[: dup USE ;]` moves
  a `str` when `USE` takes one, and `@` and `!` through a pointer it holds,
  or one read through it, read and write the whole value named the same
  way. An input nothing names is one cell, and so is one a locals group
  binds after a stack word moved it, and a pointee reached through a
  pointer a locals group binds. A literal's input that a run hands a plain
  cell is one cell for every run, and one a run hands a wider value takes
  that value's type. One that may be linear may be moved; a
  copy, drop or memory move of it is rejected once it binds linear.
- Concrete integers widen when lossless (`u8 → u16 → u32 → cell/i64`), in a
  quotation type's outputs too, and its inputs the other way: `[ -- u8 ]`
  passes as `[ -- i64 ]`, `[ i64 -- ]` as `[ u8 -- ]`. `n` and
  `cell` accept integer cells, but a computed `n` or `cell` doesn't prove a
  fixed width. For a computed in-memory count, use the vector's `-N` word
  rather than narrowing it just to call a `u32` entry. In a body or at top level, a
  number literal, `[char]` or `constant` passes into a fixed-width input or a
  declared output only when its value fits: `65` into `u8`, never `300`. Pointer pointees stay exact; roles
  (`idx`, `len`, `fd`) never widen. Booleans are real `bool`s: `true`, `false` or a
  comparison, never a raw `0`/`-1`; a `bool` never passes as `n`, so convert
  it with `bool>n` (-1 or 0).
- `=` and `<>` compare two values of one family one cell wide, opaque or of
  one field (`NEWTYPE meters n`), or two `nullable<a>` of one `a`, by their
  cell: `( ticket ticket -- bool ) =` certifies; two families, a family and its
  base, `bool bool`, ENUM, SUMTYPE and `BUFFER` records and wider values are
  `E-MISMATCH`.
- `nullable<a>` is built in, one cell, an address or zero:
  `NULLABLE:SOME ( ^a -- nullable<a> )` and `NULLABLE:NONE`
  (`src/lib/adt/nullable.f`), and `MATCH nullable` with `none` and `some` arms
  reaches the address. Zero-filled
  storage and a null `some` read as `none`. `=`, `<>`, `atomic@`, `atomic!` and
  `atomic-cas` take it.
- A `FUNCTION:` result or input declared `nullable<u8>` carries NULL as `none`.
- A `FUNCTION:` input declared `str` passes its base and its byte length as
  two C arguments.
- Locals `{: a b:^ :}` bind left to right from the deepest item, so
  `1 2 {: a:n b:n :}` gives `a`=1. A local binds **once**: a per-turn value
  lives on the stack or in a cell. Locals are block-scoped, bindable after a
  closed early-exit guard. A local hides the word of its spelling, the loop
  index included: `{: i:n :} 3 0 ?do i . loop` prints the local three times.
- Code is well-factored and its lines are short, about 60 columns at most,
  because people read it: a word does one thing in about five lines, and a repeat or
  a dense expression becomes a named word.
- A `{: … :}` group that binds at entry goes on its own line after the name
  and stack effect, indented three spaces as the body.
- Bind multi-cell values whole: `{: p :}` or `{: r:res<n,n> :}` (arity checked).
  Destructure only to compute; pass the whole local between words.
- Quotations `[: … ;]` are xts. The token `[ in -- out ]` works as
  a parameter, a `TYPED-VARIABLE` or `TYPED-BUFFER` element, a `STRUCTURE`
  or `ENUM` `FIELD` value and a `NEWTYPE` base. A derived field accessor returns `^[ in -- out ]`.
  `: A ( n [ n -- n ] -- n ) execute ;` certifies and `2 [: 1 + ;] A` runs. A
  `( … )` right after `[:` declares the literal's effect, checked as a `:`
  signature is: `7 [: ( n n -- n ) drop ;] execute`. A
  quotation may read the locals of the word it is written in while that word
  runs: `{: v :} [: v RENDER ;] [: v CLOSE ;] finally`. It may not outlive
  them (`E-LOCAL-ESCAPE`) and binds no group of its own.
- A quotation type or a `defer`'s effect states, after its outputs, each fact
  its quotation may have, once: `renders` (it may define words or a definition
  from text no source spells), `parses` (it may read the source after it, past
  the one name `creates` reads), `creates` (it may define the name it reads),
  `nominal` (it may register a nominal type), `roots` (it may move the source root):
  `TYPED-VARIABLE XV [ -- renders ]`, `defer DV ( -- renders creates )`. A
  quotation kept in a typed cell, field or buffer element, installed with `is`,
  returned, or passed to a callee that keeps it has a type stating each of its
  facts, else `E-MISMATCH` at the token that keeps it; a parameter the callee
  only runs takes any quotation and charges the caller with its facts. A
  quotation is bounded by every type that keeps it, where it is handed or
  wherever it is handed on; handing one to a value hands it to every quotation
  the value may be. Inside a quotation type, a quotation type always counts as
  kept: in
  `: W ( [ [ -- ] -- ] -- )` the inner `[ -- ]` takes only a quotation with no
  facts. A family argument a field puts inside a quotation type counts as kept
  wherever it appears: with `STRUCTURE two<a> FIELD x a FIELD y [ a -- ]
  ;STRUCTURE`, a `two<[ -- ]>`'s `x` too takes only a quotation with no facts
  that reads no local. Running one (`execute`, `catch`, `finally`) charges the
  runner with what its type states. A quotation from a type may throw; `throw`
  is never written.

forth.md: **Stack comments**, **Stack effects**, **Words & factoring**,
**Structures And Enums**.

## 3 What the checker rejects, and what it admits

Rejected; code from `tools/check.f --json-errors`.
Top-level code is checked too: each token is judged against the live stack's
cells as the same token in a colon body. A checked step runs, as does one
deferred to the run; a rejected or uncheckable one prints the body's diagnostic
before the word runs, and `--load` exits 70.

| you write | diagnostic |
|---|---|
| `evaluate` in a checked body (top level is fine) | `E-UNSAFE` — use `evaluate-closed` |
| `variable V  : F ( -- ) V @ execute ;` | `E-EXEC-OPAQUE-XT` |
| an `if` arm or loop body that changes depth | `E-MISMATCH` at `then`/`loop`/`repeat` |
| a local declared inside `[: … ;]` | `E-BAD-LOCAL-SHAPE` |
| a quotation that reads a local and is stored, installed with `is`, passed to a word that keeps it or to `RECURSE` where the signature declares a plain quotation, handed to a task, returned, or held past the local's block; a literal at a `forall` input of `RECURSE` is judged as the same call to the finished word is | `E-LOCAL-ESCAPE`, `a quotation that reads a local would outlive it` |
| a word with no declared effect whose effect would hold a `forall<…>` callback outside a callback input, as `: W [: WITH-SCOPE ;] ;` where `WITH-SCOPE ( forall<p,[ a -- ]> -- )` | `E-BINDER-PLACE`, `a callback binder would sit outside …` — call the scope operation directly |
| `--` or `\|` in a locals group: `{: a -- b :}`, `{: a \| :}` | `E-BAD-LOCAL-SHAPE` at the token, `a locals group names only locals; …` — the signature declares the outputs, and Habu has no uninitialised locals |
| a definition whose effect, a returned quotation's row included, is deeper than the ceiling | `E-UNCHECKABLE`, `effect too deep to record (more than <cap> levels)` |
| `: DOWN dup 0 > IF 1 - RECURSE THEN ;`: `recurse` in a definition with no signature | `E-UNCHECKABLE`, `recursion needs a declared stack effect` |
| `: MK ( n -- ) create , does> ( -- n ) @ dup 0 > IF RECURSE THEN ;`: `recurse` in a `does>` clause | `E-UNCHECKABLE`, `recurse in a does> clause would call the defining word` |
| `: P ( -- ) does> ( -- n ) @ ;`: a head that calls no `create` or definer before its `does>`, or calls one only after an `if`, loop or quotation | `E-DOES-UNCREATED` at `does>`, rc 70, `` `does>` needs a word this definition creates `` |
| a `TRUSTED:` or `defer` row past the depth ceiling | `E-BAD-STORED-SIGNATURE`, `fix_signature_size`, the same reason |
| a local's type nested past the depth ceiling: `{: x:[[[… :}` | `E-BAD-SIGNATURE`, `fix_signature_size`, the depth reason |
| `&` anywhere but before an input of a quotation type, a field's and a variant's included, or past its top 48 input cells: `( &str -- )`, `[ -- &str ]`, `{: s:&str :}`, `option<&str>` | `E-BAD-SIGNATURE`, `` `&` marks only an input of a quotation type, among its top 48 cells `` — write it as `[ R &str -- S ]`; `E-BAD-STORED-SIGNATURE` for `TRUSTED:`, `defer`, `CAST:`; `E-BAD-DECLARATION` in a field or a variant, whose limit is its top 48 inputs; `E-BAD-STORAGE` for `TYPED-VARIABLE`, `DYNAMIC-BUFFER`, `[type]`; `E-FFI-SYNTAX` for `FUNCTION:`, `CALLBACK:` |
| a return-stack cell in a signature or quotation type: `( n \| -- \| n )`, `( R n \| S -- R )`, `[ n -- \| U -- U n ]`; only `\| U -- U` (one row variable, both sides) is admitted | `E-BAD-SIGNATURE`, `fix_return_stack`; `E-BAD-STORED-SIGNATURE` for `TRUSTED:`, `defer`, `CAST:` — park a value with `>r … r>` inside one definition |
| a quotation literal that pushes a cell its caller pops: `[: >r ;] execute r>` | `E-RETURN-STACK` at `;]`, `fix_return_stack` |
| a body or quotation literal that reads or pops a return cell it did not push: `: X r@ ;`, `: X ( -- ) r> drop ;`, `>r [: r> ;] execute` | `E-RETURN-STACK` at the read, `fix_return_stack` |
| `: PKG:X ( -- ) ;`, `variable PKG:V` or `package PKG` where `PKG` is sealed, by its `seal-package` or as an engine package, and the open top-level package has no part `PKG`: a definition into, or the reopening of, a sealed package | `E-SEALED-PACKAGE` at the name |
| `( R [ R -- S ] -- S ) catch drop`: the row under the code of a `catch` whose body's output row ends in another tail than its input row, used before the success arm of that code; `catch {: code:n :} code 0<> if code throw then` gives it back | `E-STALE-READ`, `stale<S>` |
| a top-level `catch` of a body that changes the stack: `s" 1" [: JSON:PARSE ;] catch` | `E-LAYOUT-VALUE` at `catch`, `move the catch inside a definition` |
| a `catch` of a body that changes the stack and takes a cell that may be linear | `E-LINEAR-DROP` at `catch`, `open the handle inside the caught body` |
| `( -- n ) [: 1 ;] ONCE` with `ONCE ( R [ -- S ] -- S ) execute`: a callable that names its stack, or keeps it where `[ -- S ]` is declared, passed, stored, installed with `is` or joined | `E-MISMATCH`, `callable row escape: …; held row A would escape into B`; declare `[ R -- S ]` |
| `defer D ( c -- c )`, `: K ( [ c -- c ] -- ) is D ;`: `is` installing a callable whose types the word's caller, or a quotation's runner, chooses | `E-CALLABLE-NARROW`, `` `K`'s caller chooses this callable's types, so it may not work for every type `D` runs on ``; install a quotation or word made in `K`, or declare `D` with the types `K` takes; for a `[ R -- R ]` parameter, write `[ -- ]` |
| `[: ;] swap 0 ?do dup execute drop [: swap ;] loop`: a loop pass, `;]` or unsigned `;` that narrows a quotation the body ran | `E-LOOP-CARRIED`, `this pass narrows a quotation the body ran on any stack`; at `;]` or `;` `E-MISMATCH`, `the body narrows an input quotation after running it on any stack`; carry the type it ran at, or sign the word |
| `defer D ( c -- c )`, `: K ( n -- ) MK swap 0 ?do dup is D 3 over execute drop drop [: drop 5 ;] loop drop ;`: a loop pass that leaves the next pass's `is` a callable narrower than `D` runs on | `E-LOOP-CARRIED` at the back edge, `` the next pass installs in `D` a callable that no longer works for every type `D` runs on ``; install before the loop, or make the callable inside the pass |
| `[: drop ;] begin dup XV ! drop [: create , ;] over 0 > until`: a loop pass that leaves a quotation with a fact the one the loop started with lacks, where a pass keeps the quotation it starts on | `E-LOOP-CARRIED` at the back edge, `this pass leaves a quotation that does more than the one the loop started with`; start the loop with a quotation whose type states the facts |
| a read of what a throw left; `i`/`leave` outside a loop; `exit` in a loop, no `unloop` | `E-STALE-READ`; `E-NO-LOOP`, `no loop is open here`, or `E-EXIT-IN-LOOP`, `exit inside a loop needs unloop first`, both `fix_control_flow` |
| any token after a call to a word whose body ends in `die` or `throw`, or after `execute` of such a `[: … ;]` literal or a word like `MEM:WITH-BYTES` given one for its `[ … -- S ] -- S`, in the same branch: `: STOP ( -- ) 5 throw ; : AFTER ( -- n ) STOP 0 ;` | `E-DEAD-CODE` |
| a definer (`:`, `DEFTYPE`, `create`, `package`, …) or a parsing word (`char`, `'`, a field word) with nothing after it | `E-MISSING-NAME` from `tools/check.f` |
| `[char] \"`, `char é`: a `char` or `[char]` operand of more than one byte | `E-CHAR-TOO-LONG` at the operand, rc 70; `char` and `[char]` take one byte: a quote is `char "` or `[char] "`, and a backslash `char \` or `[char] \` |
| `: REQUIRED ( str -- ) drop ;  : GO ( -- ) s" x" REQUIRED ;`: a file that defines, or `undefine`s, a word spelled `include`, `included`, `require`, `required` or `provided`, in any case, then uses that spelling as a loader: anywhere at top level, and in a body `include` or `require`, or any of the five after an `s"` literal | `E-LOADER-FORM` from `tools/check.f`, `loader word used after the file defined its name` (`… retired it` after `undefine`); rename the file's word |
| `defer D`, `: MK ( n -- ) create , does> @ ;`: a definer that declares an effect with no signature after its name, or one never closed | `E-MISSING-SIGNATURE` at the definer, at `does>` for a clause, rc 70 |
| `4 TYPED-BUFFER B no-such-type`: a type, name or literal count `TYPED-*`, `*LAYOUT-BUFFER`, `DYNAMIC-BUFFER`, `ARENA` or `HEAP` rejects, or a name or type not on the definer's line, or a sum whose variants put an address and a number or quotation in one saved cell | `E-BAD-STORAGE` |
| `( -- ^a )` for a `variable` | `E-NONPARAMETRIC-EFFECT` |
| a structure pointer passed where a callback's context is `^a` (a pointer to cells): `: RUN ( ^a [ ^a -- ] -- ) execute ;`, `: GO ( ^box -- ) [: CB ;] RUN ;` | `E-MISMATCH` at `RUN`; declare a pass-through context `a` |
| a generic word whose code reads one cell through its pointer, called on a wider or structure instance: `: G ( ^held<b> -- ^bool ) HELD-SET ;` on a `^held<thing2>`, `: P ( ^t -- n ) @ drop 0 ;` on a `^thing2` | `E-MISMATCH` at the call, "`t` in `P`'s effect is one cell; `thing2` is 2 cells"; call it with a one-cell type, or do the work in a word whose effect names the type |
| `( R [ R -- S ] -- S ) drop`, `( R n -- ) drop`, `( R -- S ) 1`: a body that unifies two declared rows, a row with the unnamed row, or binds a row other than its own return row to fixed cells | `E-NONPARAMETRIC-EFFECT`, naming the rows — run the quotation on every path, or declare the row the body leaves |
| `2 3 DEMO:AT dup`: an engine stack primitive (`dup`, `swap`, `over`, `2>r`, their kin) at top level whose operands hold a multi-cell value, or `constant` over one; a word that takes or returns one runs there, and `drop` drops the whole value, rejecting one of open width; a width-generic family's field accessor or `AT` called at top level on an instance that moves its member: `0 HELDS HELD:SET` for `held<a>` over a two-cell `a` | `E-LAYOUT-VALUE`, rc 70, before it runs; for a primitive, pass the value to a word whose effect names its type, or move the primitive inside a definition; for `constant`, define a word that leaves the whole value, `: NAME ( -- TYPE ) ... ;`; for `drop`, name a concrete type in the effect that leaves the value, `option<n>` in place of `option<a>`; for a field accessor or `AT`, move the call inside a definition |
| `depth` or `.s` over a value held in more than one cell, or a layout value whose width is open there: `3 OPTION:SOME depth`, `( option<a> -- ) depth` | `E-DEPTH-WIDE`, `count_values`, ``cannot count `option<n>`: it is one value held in 2 cells``, or ``cannot count `option<a>`: it is one value, and how many cells it holds is not known here``; take the value apart first (`MATCH` needs a width no open argument decides, `E-MATCH-OPEN-ARGS`), or count another way |
| a bare `using` import a global also names, in a body, at top level or after `'` | `E-USING-SHADOW-GLOBAL`; at top level or after `'` `--load` exits with status 70 |
| a top-level word, or `'` of one, nothing defined before it, `1.` or `$GG` among them | `E-UNDEFINED` at the token |
| `' F execute` or `['] F execute` with F's inputs missing; `0 0 catch` or `0 execute`, a number where an xt belongs | `E-INPUT-UNDERFLOW` at `execute`; `E-MISMATCH` at `catch`, `execute` |
| `7 0 /`, `: F ( n -- n ) 0 dup drop mod ;`, `0 throw`, `7 0 HALVE` for `: HALVE ( n n -- n ) / ;` or `0 FAIL` for `: FAIL ( n -- ) throw ;`, in a body or at top level: a literal or constant 0 divisor of `/`, `mod` or `/mod`, one thrown, or one at an input a word with a signature divides by or throws with only stack words, locals, integer and string literals and calls before it; a 0 computed at run time is not rejected | `E-DIV-ZERO`, `fix_divisor`, at the word; `E-THROW-ZERO`, `fix_throw_code`, at `throw` or the call |
| outside the packages its private entries belong to, at top level or in a body, a call or tick of a primitive: `0 0 patch32`, `' patch32` | `E-UNDEFINED`, as an unknown word is; the word never runs |
| `: USE-INF RG-ONE ;  : T3 USE-INF USE-INF SAME-ID ;` with `RG-ONE ( -- fresh-region-a )`, `SAME-ID ( x x -- )`: two calls of an inferred producer are two regions | `E-RIGID-REGION-MISMATCH` |
| `: K ( mut-view<p,q,fresh-region-b,u8> -- mut-view<p,q,fresh-region-c,u8> ) ;`: a fresh name the body supplies holds an input's region, or one region under two such names (forth.md **Rigid host-allocation identity domains**) | `E-RIGID-REGION-MISMATCH` |
| `[: RG-ONE ;] dup execute swap execute SAME-ID`, or `[: RG-ONE ;] RUN` with `RUN ( [ -- x ] -- x )`: a fresh region a quotation's inputs do not carry is minted by each execution of the outermost quotation holding it at the top of its outputs or in a callback input's rows, and shared by the quotations that execution returns or hands on, at a direct call, a tick and an inferred effect alike; no callee or callback whose effect types one, generic or fresh, takes it | `E-RIGID-REGION-MISMATCH` |
| a checker scan, `generates:`, a type registration or another checker store write in a native compile callback | `E-COMP-STATE`, catchable, before anything changes |

Checked C2 views carry owner and loan lifetimes: shared `read-view<p,q,T>` and
exclusive `mut-view<p,q,a,T>`. They occupy two cells but form one logical value.
`WITH-READ` and `WITH-MUT-LOAN` lend a child view and restore the original
parent on return or throw. A child cannot escape its callback. forth.md
**Owners and views** builds an owner in a checked source example.
`C2-MEM:ALLOC-DISPOSE` allocates from the owner it is given and registers a
callback that consumes the new unique view at that owner's close, including
when an inner owner is active.
`PUBLISH` consumes a mutable view to make it shared. Ordinary raw pointers
remain lifetime-free, but for one exception: an input of a quotation type
marked `&` is lent for one run, `[ R &str -- S ]`, and the quotation may
neither return nor store it or a value made from it (`E-BORROW-ESCAPE`, not
yet raised: design.md **Ownership**). A field's and a variant's quotation
type take the mark too.

`C2-MEM:WITH-INIT` initializes a record in a byte view, `WITH-RECORDS` and
`WITH-RECORD` own a table of records and lend one element, and `WITH-FIELD
name` borrows one initialized field, each under a fresh scope nested in the
parent's that cannot escape its callback. `C2-MEM:BIND` takes only a view of
region `C2-MEM:root<a>`, which `C2-MEM:WITH-MUT` lends and `WITH-MUT-LOAN` and `PREFIX`
keep: a `WITH-INIT` handing a view of another region to a callback that takes
`C2-MEM:root<a>` is `E-MISMATCH`. The comments above each word in
`src/lib/c2-memory.f` state what it admits and rejects.

A caught result becomes readable on the success arm of core `code 0=` (or the
false arm of core `code 0<>`) only when `code` is that catch's own status, so
`[: JSON:PARSE ;] catch {: code:n :} code 0<> if code throw then` leaves the
value readable.
Another zero or a shadowed predicate proves nothing. The value remains marked
as replaced for a later outer catch; quotations retain that mark on their
explicit outputs. A loop's back edge or `leave` carries each cell's mark and
proof as the loop entered with them; entered on the success arm, a caught value
may also come back through a word, which drops its proof (catch-stale-suite.f
A4).

These classic words are absent — naming one is `E-UNDEFINED`.

| absent | instead |
|---|---|
| `pick`, `roll` | a `{: … :}` group, or factor a helper |
| `?dup` | `dup 0<> if … else drop then` |
| `within` | `{: v lo hi :} v lo >= v hi < and` |
| `move` | `BYTE-COPY`, `src/core/bytes.f` |
| `fill`, `erase` | `SPAN:FILL ( u8 SPAN:span<u8> -- )`, `src/lib/span.f` |
| `bl` | `STR:SPACE`, `src/lib/string.f` |
| `*/` | none; `*` then `/` |
| `s>number?` | `STR:>NUMBER?`, `src/lib/string-option.f` |
| `'` in a compiled body | `[: WORD ;]`; `'` is top level only |
| `0>` | `0 >` |
| `0>=` | `0 >=` |
| `2*` | `2 *` |
| `hex` | `$ff` literals; print with `SB-RESET n FMT:SB-HEX SB$ type`, `src/lib/fmt.f` |
| `.r` | none; `FMT:INT$`, `space` up to the width, then `type` |
| `value`, `to` | a `variable`: `5 V !`, `V @` |
| `cmove` | `BYTE-COPY ( src dst n -- )`, `src/core/bytes.f` |
| `bye` | none; a file ends at its last line, and `s" why" n die` exits with status n |
| `set-current` | the section keywords: `public`, `private` or `global` inside `package … ;package` |

A top-level word that parses, a definer that reads past the name it makes
included, or is a `defer` is `W-CHECK-STOPPED` at the word,
verdict `deferred`; `--verify-only` exits 1 unless something is rejected, and
the check discovers nothing after it: no definition, package, load or use in
this file or any file that loads it. A top-level call or tick
of a word that may move the source root (`SOURCE-ROOT:ROOT!`,
`SOURCE-ROOT:FILE-ROOT!`, `SOURCE-ROOT:CD`, `SOURCE-ROOT:POPPATH`,
`SOURCE-ROOT:ENGINE!`, or a word that calls or ticks one) ends the check the
same way, but for a call of `SOURCE-ROOT:ROOT!` or `SOURCE-ROOT:FILE-ROOT!`
right after an `s"` literal outside an open stretch: the check moves the root
as the load does and checks on, under it. For a word that parses, state what it
reads, after its definition, and the check goes on after its operands:

```forth
parses: PN 1                        \ PN reads one token
parses: GUID: 2                     \ a definer's count starts at the name it makes
parses-through: BLK 0 ( ;BLK )      \ BLK reads through the first ;BLK
parses-through: SUITE 1 ( ;SUITE TEST:;SUITE )
```

The count is of raw blank-delimited tokens, as `parse-name` reads them, 1 or
more in `parses:` and 0 or more in `parses-through:`; the
through form then reads through the first token that equals a listed one,
byte for byte, inclusive (`)` cannot be listed). A `:`, a definer, a comment or
string opener among the operands is data. The word is still
`W-CHECK-DEFERRED`. The declaration is compared with the bound its body gives:
a word that reads at most one token takes only `parses: W 1`, and one not
`TRUSTED:` that reads the same count on every path (no read inside a branch or
loop or after an exit, each read of a known count) takes only that count; any
other declaration of it is `E-PARSES-DECL`. The
engine keeps its own words' declarations, so a check knows how many tokens they read;
any other word whose declaration the check did not read in the source it checks, a
precompiled one among them, is undeclared;
`EXPORT` carries a declaration, a word that calls the declared one does not.

A word that looks its string operand up as a name states it after its
definition, and a string literal right before a call of it is then a use of
the word between its quotes, which references list:

```forth
names: LOOK                         \ LOOK finds ( str ) as a name
: SEEK ( -- ) s" ROOK" LOOK ;       \ ROOK between the quotes is a use of ROOK
```

The name resolves as a lookup does: `PKG:TAIL` a public word, a bare name the
global one. A computed operand, a literal a caller passes on and a literal with an
escape in it bind nothing. The declaration is trusted, never compared with the body;
`EXPORT` carries it, a word that calls the declared one declares its own. A
declaration with no target, naming no word or naming a word whose input row does not
end in the string `str`, as `names: dup` does, is `E-NAMES-DECL`.

A word that makes definitions at load time (anything reaching `define-word` or
an evaluate word: `FUNCTION:`/`;FUNCTION`, `FSM:DEFINE`) makes names
`tools/check.f` leaves to its run, which type-checks their uses there, unless
the source declares them: uses of a `FUNCTION:` or `CALLBACK:` word and of a
`generates:` declaration's word (§ 4) are checked before the run, `--verify-only`
included. A failure the check pins before a use it leaves to the run decides
that definition. At top level any other such name opens that stretch. The
definer reads none of the tokens after it, so they are checked. A reached
definer no declaration or group declares is `W-CHECK-DEFERRED` at its own token, so a
`deferred` verdict always locates its gap.

After a reached call that may register a nominal type, evaluate text, run a
deferred word or run a definition the check left to the run, verification defers
a later use of a missing type to the run; a check no run follows reports it as
`W-CHECK-DEFERRED` at that type. A call that only defines words (`define-word`,
`FSM:DEFINE`) defers uses of the words it defines; a top-level call of such a
word also defers a later missing type, whether it stands alone, in a structure's
body or as a definer. A run of a quotation or `defer` whose type states
`renders` counts as one that may evaluate text. Verification consumes a
declaration whose missing type it defers without publishing a type, layout,
signature or generated words. Known syntax, visibility, arity and count errors
still reject. Defining a provider, taking its tick or reading an uncalled body
does not create this uncertainty; ordinary loading keeps its existing rules.

An immediate V in a checked body runs while the body compiles: its effect is
`( -- )`, it reads the tokens its `parses: V N` declaration states (none when it reads
no source), it writes nothing, no word and nothing into the body, and it moves
no source root. Any other is `E-UNMODELED-IMMEDIATE` at V.

`keep-call`, written after a definition's `;` as `immediate` is, makes every
mention of the word a call: tier 0 copies none of it into a caller. After a
record that is no definition, or once any code follows the definition's, it
is `E-NO-DEFINITION`; where a word named `KEEP-CALL` is in scope the bare token
is `E-KEYWORD-WORD`, as `target` is.

After a top-level call other than a number or a string opener, `immediate`,
`undefine`, a non-native definer, a resident immediate in a body or a loader,
later ordering is uncertain: a trusted-only tick is then `W-CHECK-STOPPED` and
ends the check as above. A `require`/`include` can reach replaceable source
providers, so its spelling alone settles nothing.

Admitted and measured, the ones worth doubting: `tuck`, `+!`, `unloop exit`,
`>r r@ r> 2>r 2r>`, `RECURSE`, `['] W catch`, `finally`, `defer W ( n -- n )`
plus `[: IMPL ;] is W`, `parse-name`, `MATCH … ;MATCH`, `undefine`, and
`true false 0<> fdup` with no require. An `endcase` default arm producing a
value must leave the selector on top (`30 swap endcase`). `do` always takes its
first turn: `0 0 do … loop` and `-1 0 do … loop` run once. `?do … loop` enters
only while start < limit, signed, so `0 0`, `-1 0` and `$8000000000000000 0` run zero times
and `u 0 ?do` runs max(u,0); `?do … +loop` skips only equal bounds, so
`0 10 ?do … -1 +loop` counts down eleven turns. `evaluate-closed ( str -- )`
evaluates source in a body: the text's `depth` starts at 0, a token reaching
below it throws a stack underflow and a text that leaves cells throws
`E-EVAL-RESIDUE`, the caller's cells intact either way. An xt the text runs
cannot reach them: `' F execute` with F's input under the floor is
`E-INPUT-UNDERFLOW` at `execute`. A text that ends inside a definition it
opened is rejected as every source is, `E-VS-UNTERMINATED-DEFINITION` (`source
ended inside definition: NAME`), and the definition is aborted (forth.md **Checked code and primitive boundaries** states what `evaluate-closed` checks).
A caught failed text begun outside a definition keeps its code and data and
gives back its words' names and dictionary records (while a task runs, only
their names): code or data it linked into older data stays valid, and a later
`require` of a file it required loads the file again.

forth.md: **Checker & type model**, **Native Forth Gotchas …**.

## 4 Storage definers

Every form loaded and its accessor effect certified.

Storage for typed elements states the type (`n TYPED-BUFFER TB t`), never a
width, cell count or byte count worked out by hand: a type's width can change.

| form | for | accessor |
|---|---|---|
| `variable V` | a raw scalar, role or atom cell, moved whole: never `^bool`, `^char`, `^u16` or `^u32`; bytes through `byte-view` | `V @` / `V !` |
| `SCRATCH-VARIABLE V` | a `variable` whose value a build leaves out | `( -- ^a )` |
| `datum` | a nameless datum laid at top level | none: the datum's address is `here` after it |
| `create B 256 allot` | static dictionary storage | `B`, pointee bound by the use (`B 4 >str type`, `B @`) |
| `n BUFFER: B` | a fixed zeroed byte array | `( -- ^u8 )`; bytes are never a `TYPED-BUFFER` element |
| `n SCRATCH-BUFFER: B` | a `BUFFER:` whose bytes a build leaves out | `( -- ^u8 )` |
| `PTR-VARIABLE P` | a global slot holding an address | `( -- ^^a )`; callers declare the pointee: `: F ( -- ^u8 ) P @ ;` |
| `TYPED-VARIABLE V t` | one typed cell or record | `( -- ^t )` |
| `TYPED-VARIABLE V ^t` | a cell holding an address of `t` | `( -- ^^t )` |
| `n TYPED-BUFFER TB t` | a fixed array of `t`, a cell or more each; a `bool`, `u16`, `u32` or `char` element sits at byte 0 of its cell | `( n -- ^t )` |
| `DEFER-LAYOUT-BUFFER DB t` | a table of a type `LAYOUT-BUFFER` lays out (a `STRUCTURE` or `NEWTYPE`) whose count a load sets; a build keeps it with its address and quotation cells, a later file's growth included | `( n -- ^t )` plus `DB-GROW ( n -- )`, which sets the count and keeps the elements, zeroing those it exposes, and `DB-BIND ( n -- )`, which sets it and, past the capacity, starts a fresh zeroed table; either may move it — keep indices, reacquire ptrs; `n`, `bool`, a pointer or a quotation is `E-BAD-STORAGE`: put it in a one-field `STRUCTURE` |
| `TYPED-VARIABLE V t SCRATCH-ONLY`, `n TYPED-BUFFER TB t SCRATCH-ONLY` | typed storage a build leaves out, zero again in its next piece | `( -- ^t )`, `( n -- ^t )` |
| `n PTR-U8-TABLE TT` | a fixed table of byte pointers | `( -- ^^u8 )`, indexed with `ptr-field` |
| `n PERSISTED-PTR-U8-TABLE TT` | a `PTR-U8-TABLE` whose cells keep their addresses across a save | `( -- ^^u8 )`, indexed with `ptr-field` |
| `DYNAMIC-BUFFER DB t` | a growable array; `u8`, `char`, `bool`, `u16`, `u32` elements by their width | `( n -- ^t )` plus `DB-RESERVE` / `DB-RELEASE`; growth moves it — keep indices, reacquire ptrs, release before the file ends or loads another file (a build rejects one left reserved) |
| `ARENA AR t` | records of `t` in an arena the caller holds, never moved | `AR-NEW ( ^ARENA:arena -- ^t )` a zeroed record, `AR-NEW-DISPOSE ( ^ARENA:arena [ ^t -- ] -- ^t )` with an action run once at reset or release; `ARENA:NEW` or `ARENA:WITH` makes the arena, `ARENA:ALLOC` and `ARENA:ALLOC-DISPOSE` (with an action) answer raw bytes in it, `ARENA:RESET` or `ARENA:RELEASE` frees its records at once, and a pointer kept across either is stale; tasks sharing one arena serialise every call |
| `HEAP H t` | one record with its own lifetime, never moved | `H-NEW ( -- ^t )` a zero-filled record, `H-RELEASE ( ^t -- )` frees it; a pointer kept across it is stale, and a second RELEASE corrupts the heap (later NEWs can answer one record twice); nothing registers a record, so release it before an image save |
| `n LAYOUT-BUFFER LB fam` | capacity for a declared family | `( n -- ^fam )` |
| `STRUCTURE p … BUFFER b N … ;STRUCTURE` | N bytes inline in a record, N a number literal or a `constant`'s name above 0, from the next cell; a constant whose value only the run computes leaves the declaration to the run (`warning[W-CHECK-DEFERRED]`); the record stays whole cells; `MAKE` takes ceil(N / CELL) `n` for it; a record too wide to make is rejected (`error[E-BAD-DECLARATION]`), and one with a `BUFFER` rejects `DERIVE eq`, `hash` and `init` | under `DERIVE addr`, `P:B ( ^p -- SPAN:span<u8> )`, N bytes |
| `STRUCTURE p FIELD x n … ;STRUCTURE` | a by-value record; a `u8`, `char`, `bool`, `u16` or `u32` field takes its bytes at its alignment, the record ends at a whole cell, and `@` / `!` of the whole record move each field at its place | `P:MAKE` / `P:UNMAKE`; under `package PKG` the tail is `PKG-P:MAKE`, hyphens doubled in both names (`package A-B`, `STRUCTURE c-d` gives `A--B-C--D:MAKE`), in part `A:B` it is `B-P:MAKE`, reached inside A only; `STRUCTURE p OPAQUE …` keeps `PKG:p` public and makes the pair PKG's private `P-MAKE` / `P-UNMAKE`, as a `STRUCTURE` in a private section does; a private `ENUM` or `SUMTYPE` likewise gets `FAMILY-VARIANT` and its `DERIVE` words |
| `MUTUAL a b … ;MUTUAL` | structures that point at each other: one `STRUCTURE … ;STRUCTURE` per listed family, in any order, as one declaration; a member before its `;STRUCTURE` is named only as a pointee (`^b`, `nullable<b>`); no `ENUM` or `SUMTYPE` member | each member's `STRUCTURE` words |

A build tracks a compile-time read of storage as a read of the record whose
address it derives from, within that record's extent: `L 16 +` past
`create L 8 allot` reads the next record, whose edit a warm build misses.

A word a definer's `create` makes has `-- ^a` from the moment it is made, in
a package or under `evaluate`, until a `does>` the definer then
reaches replaces it with the clause effect; a branch that `exit`s before
`does>` leaves `-- ^a`.

Lay a created body's data right after its `create`, before the next definition
or datum: a definition's `;`, a file's end or `XREF:EFFECT$` may lay a facts
text at `here`, so data laid after it no longer follows the body.

Start a nameless datum laid at top level with `datum`, which aligns `here`: the
data up to the next definition or `datum` is kept only through an address a
declared cell holds, so a stripped program keeps the datum only when it reaches
that cell.

A definer that makes a word at load time (`ERROR:CODE`) states what it makes with
`generates: D ( effect )` after D's definition, so `tools/check.f` checks that
word's uses before the run; what no declaration states is left to the run (§ 3). A
deferred D, or one no `parse-name` or `create` reaches through the words it calls (a
`defer` or executed quotation counts only when its type states `parses` or
`creates`), is
`E-GENERATES-DECL`.
`FUNCTION:` and `CALLBACK:` need no declaration.

A definer that builds a word from words it found writes no text:
`name$ EFFECT:EMPTY EFFECT:N EFFECT:IN EFFECT:N EFFECT:OUT define-word` opens
the word (`s" bool" EFFECT:NAMED` names a built-in type or a family: a
qualified spelling, `ARENA:arena`, names that package's family whatever the
running package holds, and a bare one is looked up as source where the
definer runs would; `s" ^u8" EFFECT:READ-TYPE` reads one type with no
letters as that source would), `postpone W` appends the W found where the
definer was compiled, which no package the definer later runs in can shadow,
and `postpone ;` ends the word: `postpone` of an immediate W compiles a call
of W, and `postpone W` is rejected where `['] W` is. `EFFECT:KEYWORD`,
`EFFECT:OPERAND`, `EFFECT:TYPE-ITEM` and `EFFECT:CALL` append the keyword,
variant, type or call the string spells, the call bound where the definer
runs; `EFFECT:LOCAL` and `EFFECT:LOCAL@` declare and read a local, and
`EFFECT:VARIABLE-OF` declares a typed variable.
An `EFFECT:type` ends with the load that built it, so no storage, field or
payload holds one (`E-BAD-STORAGE`, a field or payload `E-BAD-DECLARATION`):
build it where it is used.
`literal ( n -- )` appends a number, `['] W compile, ( [ R -- S ] -- )`
appends a call of W, a word whose tick is a quotation (a primitive's tick is
an `xt`, which `compile,` rejects), and `; ( -- )` ends the word.

`PTR-U8-TABLE-VARIABLE` is a cell holding a `PTR-U8-TABLE`'s base
(`( -- ^^^u8 )`). An image save writes `PTR-VARIABLE`, `PTR-U8-TABLE` and
`PTR-U8-TABLE-VARIABLE` cells as null; their `PERSISTED-` siblings keep their
addresses, and so do the pointer fields of typed storage not declared
`SCRATCH-ONLY`. A pointer into memory
the build mapped is rejected at save, naming the cell. Scratch storage belongs to
the process that fills it: a build leaves it out and the program reads it as
zero, and it is declared where it is made, as `create R n SCRATCH-ALLOT` for a
definer's own scratch body (it aligns `here` first). Runtime-sized buffers come
from `src/lib/memory.f` (`MEM:ALLOC-BYTES`). `ptr-field` takes a **cell** index, not
a byte offset. Every target's cells are eight little-endian bytes; `@` and `!`
reach a cell at any byte address, and an atomic word's cell must be cell-aligned
(`atomic-u32@` and `atomic-u32!` need a 4-byte-aligned address). Their order
for other threads, and what it gives plain `@` and `!`, is in forth.md
**Habu Native Tooling Gotchas**.

forth.md: **Structures And Enums**, **Habu Native Tooling Gotchas**, **Rules
learned by rejection**.

## 5 A cell that holds an address is declared

`variable`, `create`, `here` and every `create … does>` definer publish raw
storage, and a `constant` takes what it holds: scalars, roles and atoms only. A
pointer in either direction, an execution token, and `ptr-field` over such a
base, is rejected. A constant has its value's type: `5 constant N` is `( -- n )`
and `5 >MS constant WAIT-MS` is `( -- ms )`.

```forth
variable V                    \ E-RAW-CELL-PTR at the fetch,
: PEEK ( n -- n ) V ! V @ @ ; \ repair class declare_pointer_cell

PTR-VARIABLE V                \ the declared twin certifies
: PEEK ( -- ^u8 ) V @ ;
```

The declared forms are the `PTR-*` and `TYPED-*` rows of § 4. Such a cell takes
the address it was declared for and rejects the address *of* one.

Top level obeys the same rule, before the word runs and with the cell left
unwritten: `variable V  here V !` is `E-RAW-CELL-PTR` at `!` and
`create T ' dup ,` is `E-MISMATCH` at `,`. Admitted at top level:
`5 V !`, `1 V +!`, `here PV !` with the pointer kept across a `:` definition or
a `require`, and `' X HK !` for `TYPED-VARIABLE HK [ -- ]`.

An `ENUM`'s `DERIVE name` adds `NAME$ ( family -- str )`, the variant's name
as declared.

An integer or an `xt` becomes an address or a quotation only through a private
`CAST:` (`CAST: >BYTES ( n -- ^u8 )` in a package's private section, else
`E-CAST-MINT`); `X NULL-PTR -` is the address-to-integer distance for any
pointer `X`, with no view: a distance against `NULL-PTR` binds neither
pointee, so `: D ( ^a -- n ) NULL-PTR - ;` keeps `a` free.
A cast may take an `xt` (`CAST: XT>N ( xt -- n )`) but never yields one
(`E-CAST-CLASS`), and no storage holds one (`E-BAD-STORAGE`, `xt in a stored
type`).
A layout's fields count as the bare type: a cast into a layout whose `FIELD`
holds a pointer or a quotation is the same mint. A cast that makes an `ENUM`
or `SUMTYPE` value from a cell, a `niche-null` one aside, is `E-CAST-CLASS`,
the family's own package included: use its `DERIVE tag` `TAG>` or a variant's constructor; a private
view of storage leaves the stored tags to its writer. A cast into another package's
cell family or `OPAQUE` structure is the writer's claim, which the checker does
not prove.

In checked code a `DEFLINEAR` token is minted and erased the same way, by the
package that declared the type: `LINEAR: MINT ( ^n -- PKG:tok )` and `LINEAR: ERASE
( PKG:tok -- ^n )` in its private section. Under `public` that is
`E-LINEAR-SCOPE`, as is a qualified `LINEAR:` name in the private section;
in any other package or for a top-level `DEFLINEAR`
`E-LINEAR-OWNER`, and an effect that is not one token and one non-linear con (or
pointer to one, or to a record holding no linear value, quotation, type
variable, atom or width) `E-LINEAR-PAYLOAD`. `CAST:` rejects a side that may
hold a linear value (`E-CAST-LINEAR`); a quotation whose rows end in different
tails (`[ R -- S ]`) counts as one, except in a cast's input outside a view's element,
where it is any quotation; where the output mints, an input row ending in a row
variable keeps that variable and its cell count in place (`E-CAST-CLASS`). A
type variable only where a type is stored is admitted (`CAST: >ELEM ( ^u8 --
^t )` mints a pointer, so only in a private section); a type bound to it
later that may hold a linear value is `E-CAST-LINEAR`, an atom or a width
`E-CAST-CLASS`, and `is` rejects a callable over it into a cell over any type
(`E-CAST-LINEAR`). Both identity declarers preserve the stack below their
operand: `LINEAR: MINT ( R n -- R PKG:tok )` is valid, but different tails are
`E-CAST-ARITY`.
A variable in a layout family's type behind a pointer or in a family argument
the family's width does not read (`nullable<a>`'s, a NEWTYPE's, a STRUCTURE's
phantom) in a word's, `defer`'s or quotation row's effect (`p` in
`( ^plan2<p> -- )`), a phantom one included, takes the restriction `[type]`
gives it: `@` and `!` reach the record, and a caller binding `p` to a type that
may hold a linear value is `E-CAST-LINEAR`, and one binding it to a type that
hands out an atom or a width, a bare region atom aside, is `E-CAST-CLASS`.
No storage is declared with a type that may hold a linear value (`E-BAD-STORAGE`,
`stored type may hold a linear value`): a token or a type variable, or a
quotation over a token, a type variable or different tails, at any depth
(`TYPED-VARIABLE HK [ -- PKG:tok ]`, `^a`, `[ ^t ^t -- ]`,
`[ R -- S ]`). A cell's type is believed at every read, so such a cell would
hand any package the token; a token stays on the stack and a `defer` names
such a quotation. Nor does a stored quotation type name a row (`E-BAD-STORAGE`,
`names a row`): `[ R -- R ]`, `hook<[ R -- R ]>`; write `[ -- ]`, which runs
on any stack, and name a callable that shares its callback's row with `defer`.

forth.md: **Structures And Enums**; the rule is forth.md **Raw storage never
holds an address**.

## 6 Errors

- External applications and separately distributed libraries allocate codes in
  `-999999..-100000`, inclusive; Habu's runtime, compiler, bundled libraries,
  tools and tests allocate outside it. Loaded dependencies need nonoverlapping
  blocks: package names do not distinguish thrown numbers. The application
  integrator resolves collisions; the checker does not enforce this convention.
- Library codes are named constants in `src/lib/error.f`; checker throws also use
  positive codes above 255 in their owning source. Codes 0..255 are exit
  statuses, each named once in `EXIT-STATUS` (`src/core/exit-status.f`). Every
  other code, negative or above 255, has one `E-` name across the tree; a file
  that needs it under its own name reads the owner's constant (`E-OWNER constant
  E-LOCAL`). A library owns one inclusive block bounded by its own `E-X-FIRST` /
  `E-X-LAST` (arrays, filesystem, strings, …) and reserves that whole range
  whether or not every code is minted.
- A code is declared with its text: `-9701 s" the provider rejected the key"
  ERROR:CODE E-KEY` defines the constant `E-KEY` and keeps its name, qualified
  by the open package (`MODEL:E-KEY`), and the text in the program's data.
  `ERROR:NAME$` and `ERROR:TEXT$` ( n -- ^u8 n ) answer them, empty for an
  undeclared code. `src/lib/error.f` states the rejections (CODE, CHECK).
- A block with codes in a package (`JSON:E-READ-SOURCE`) is minted, bounds and
  all, in the file that throws its codes and that every other file throwing
  them requires (`src/lib/json/read.f`, which `src/lib/json/value.f` requires;
  both reopen package JSON, which `src/lib/json.f` loads), and
  `src/lib/error.f` says where.
  The engine bakes `src/lib/error.f` and every other file of a package it
  bakes, and its build seals the package: loaded source that opens one is
  `E-SEALED-PACKAGE`, rc 70.
- A fallible word `throw`s a named code, never an out-of-band flag.
- A failure caused outside the program (a provider, the network, the OS) is
  logged once, with its text, by the library that saw it, just before it
  throws: `LOG:ERROR s" model" LOG:LINE … LOG:TEXT+ … LOG:;LINE`
  (`src/lib/log.f`), the tag its package name in lower case. `LOG:CODE+`
  appends a code with its declared name and text, `LOG:JSON+` a JSON text with
  its escapes as written. A failure its callers catch
  to go on is stated on the throw instead, with `REASON:STOP`, and not logged
  (`src/lib/fs.f`, `src/lib/spawn.f`).
- `throw` is catchable and belongs to the checker's exception edge. `die`
  (`str n --`, a real message and exit code) ends the process and is
  no-return (§ 3). `throw` for recoverable and interactive paths, `die` for
  build makers and CLI boundaries.
- A task's body and a callback's are kept by quotation types that state no
  facts (`TASK:ACTIVATE`'s `[ -- ]`, a `CALLBACK:` body cell typed from its
  effect): a body that defines a word, creates, evaluates or loads is
  rejected where it is kept (`E-MISMATCH`). A body that allots (`allot`, `,`,
  `c,`, `align`) is kept and exits 79 (`$4F`) on the task's thread
  (``error[E-TASK-COMPILE]: `allot` ran on a task's thread``, note `in`). The
  main thread compiles while tasks run.
- A literal `0 throw` is rejected (`E-THROW-ZERO`): 0 means no error; so is a
  literal 0 at an input a word with a signature throws with only stack words,
  locals, integer and string literals and calls before it. A computed 0
  throws `E-THROW-ZERO`: a `catch` it reaches answers that code, so `catch`
  answers 0 only for a body that returned, and a text it unwinds (a file,
  `evaluate`, `include`, a REPL line) stops with its record placed at the
  word that threw it in that text; out of a program's MAIN it prints that
  record with no place and exits 85.
- A caught code thrown in the body that caught it throws on: `throw` of
  the cell `catch` answered, moved by stack words, `>r` `r>` or a local,
  through arms that all hold it and after any tests and calls, keeps the
  record the caught throw carried, at its first place, unless a
  rejection has kept a record since, and its stated text unless a text
  has been stated since. `catch dup 0<>
  if CLEAN throw then drop` and `catch {: rc:n :} CLEAN rc 0<> if rc throw
  then` both throw on. So does a throw of the caught code that leaves a
  word the body called with the cell as an input, whichever word inside
  threw it: `catch {: rc:n :} rc h SETTLE`. A code that reaches `throw` any
  other way (computed, joined with another value, a word's output, a field,
  a variable, a local read in a quotation) is a new throw, placed at the
  word that threw it in the innermost text it left.
- Printing (`type`, `emit`, `cr`, `space`, `.`, `u.`, `f.`, `.s`, `."`,
  `.\"`) throws `E-FS-IO` when its write to the terminal fails, with the cause
  in `FS:ERRNO`. A program started with a standard descriptor closed, or on
  Windows without a console, has the null device there.
- A read, write or jump that faults in Habu code throws
  `EXIT-STATUS:MEMORY-FAULT` (110) on the faulting thread, after the record
  `error[E-MEMORY-FAULT]: a read or write faulted`, or for a jump `a jump to
  an address holding no code`, with notes `address` and `in` on fd 2: `catch`
  answers 110, and `REASON:TEXT$` of 110 there answers the kind, address and
  word; a task ends with 110, an uncaught one exits 110. A fault in C
  code, a jump made inside a foreign call and a fault while one is delivered
  still dump and die by the signal.
- Arithmetic is modular; a literal 0 divisor of `/`, `mod` or `/mod`, or at an
  input a word with a signature divides by with only stack words, locals,
  integer and string literals and calls before it, is rejected (`E-DIV-ZERO`),
  and a computed one's answer is undefined;
  `$8000000000000000 -1 /` wraps to `$8000000000000000`.
- `catch` only at explicit recovery boundaries — REPL and CLI wrappers, test
  assertions, adapters returning the code as data and the result only where
  the code is 0, and a boundary that restates a caught text and throws the
  code on (`REASON:CAUGHT$`, `REASON:STOP`). No `catch drop`. A test asserts a
  rejection by its exact code: `[: WORD ;] E-FS-PATH TTHROWSQ` in a checked
  body, `' WORD TTHROWS` at top level.

forth.md: **Errors**, **Integer arithmetic**.

## 7 require and load order

- `require src/lib/string.f` loads once per image, keyed by canonical path;
  `include` replays and records the path, so a later `require` of the
  file is a no-op. `s" path" required` / `included` are the string
  forms. A path resolves against the root
  that resolved the requiring file (for an entry, the `--load` entry's or
  `hb prog.f` program's own directory, or a stdin session's working
  directory), then the engine's source root
  (the working directory when it is a Habu tree and the program file does
  not start `#!`, else the tree above the running `bin/hb`), then the
  working directory, except in a command (a program file starting `#!`),
  which never searches it, so `require src/lib/…` names
  the tree root and a working-directory copy of a Habu library never loads in
  place of one a loaded file requires (a stdin session's own requires are the
  working directory's: it is their root). A file found through the working directory keeps that root for
  its own requires. An entry below its tree requires the tree's files
  relative to itself (`../src/…`): a tree-relative name Habu also has loads
  Habu's file. Every file requires its **own** dependencies.
- A file picks its target's file at its top level, `HB-TARGET-MACOS? [if]
  require src/lib/secret/macos.f [then]`, never from inside a word: a build
  rejects a load a word runs (`include: a word loaded or provided a file
  during a build`). The verifier follows a `[if]` only after target predicates
  and the flags `true` and `false`, joined by core `0=`, `or` and `and`. A
  file that builds for some targets only states them on its first code line,
  before its requires:
  `HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET`. Each predicate tests
  one axis: the OS (`HB-TARGET-LINUX?`, `HB-TARGET-MACOS?`,
  `HB-TARGET-WINDOWS?`) or the instruction set (`HB-TARGET-ARM64?`,
  `HB-TARGET-X86-64?`, `HB-TARGET-WASM?`); a pair is
  `HB-TARGET-LINUX? HB-TARGET-X86-64? and`. `HB-TARGET-OS$` and
  `HB-TARGET-ARCH$` name the two. On another target the load stops
  there with an E-TARGET rejection naming the target, throw 70. A file
  that requires it states nothing.
- A loaded file is a closed program: its top level starts at `depth` 0, a
  token reaching its loader's cells throws a stack underflow, a file that ends
  with cells on the stack is `E-EVAL-RESIDUE`, and one that ends inside a
  definition it opened is rejected there, as every source is. A load word
  called while a declaration is open (`FUNCTION:`, `CALLBACK:`,
  `BEGIN-STRUCTURE`) is `E-UNCLOSED` at the declaration's opener, so no
  declaration spans a load either. A value crosses a load only as a word the
  file defines. `here` is cell-aligned when a loaded file starts and when a
  `require` or `include` that ran a file returns: data never spans a load.
- The boot prefix provides each file `src/habu/boot-files.f` lists and the
  `src/` files those load: any file calls their words with no require, and a
  `require` of one is a no-op. Any other word or type (a family, a linear type, a value
  record), one in a file `hb` carries included, is called or named only from a
  file that requires its file itself: else the token is `E-UNREQUIRED`, on the
  load and in `tools/check.f`, even when another file's require loaded it.
  Text a file includes is that file's; a file that only requires others gives
  its requirers none of their words. Text a word evaluates, or a definer
  renders, is no file's: its calls and type names are not judged and a require
  it makes grants nothing, but a word it defines is the file's being read. A
  word below a policy's seal, which its host admitted, is called with no
  require, and a type declared before the seal is named with none; so, in a
  file under an open source root, is a word or type of a file outside it.
  `tools/check.f` answers `E-ENGINE-PROVIDED` for a file `hb` carries
  (rebuild `bin/hb` to check a change to it).
- Multi-file packages reopen `package NAME` per file; reopening shares scope and
  loads nothing. Run tools as `bin/hb --load src/lib/a.f tool.f -- args`;
  `SCRIPT-ARGV$` starts after `--`; a listed file still requires what it calls.
  `bin/hb --root NAME=DIR` (repeatable, before the command line) names a root
  `SOURCE-ROOT:NAMED ( str -- str bool )` answers at load time, a hb-build
  entry's compile included; a built program takes none.
  `bin/hb --check` before those arguments loads the program without running
  what acts outside the process; naming or storing the program's acting code
  runs, and a run that enters it is skipped there, or after a rejected
  definition stops the check, status 70, with nothing after it checked:
  status 0, or 70 for rejected code, with `E-CHECK-REJECTED` counting its
  rejections;
  the load's ending for a throw or `die` before a word was skipped;
  `E-CHECK-STOPPED`, status 1, at a skipped word with no rejection before it
  that reads text, runs as an immediate in a definition, or has more than
  blanks, comments and `;package` after it, or whose run entered acting code
  while an input open at it would end with cells on the stack or inside an
  unclosed `(` comment, or a `;package` after it closes no package open in its
  input;
  or
  `E-CHECK-STOPPED` where only a skipped word's run tells what follows, status
  70 after a rejected definition, else 1. After a rejected definition or a
  skipped word no exit action the program added runs.

forth.md: **Files**, **Packages**.

## 8 Tests

What to test: [test/AGENTS.md](../test/AGENTS.md) "Writing tests". Use
`require src/lib/test/assert.f` for assertions, `src/lib/test/suite.f` for a
suite and `src/lib/test/eval.f` for evaluated text, and keep fixtures
package-scoped.

`T=` / `T<>` scalars, `T$=` strings, `TTRUE` / `TFALSE` flags, `TTHROWSQ` /
`TTHROWS` throw codes. `TEST-EVAL:N` / `FLAG` / `RC` take one cell, a flag or
the throw code out of a source text. Register it as a `SUITE name … ;SUITE`
entry in `test/gate-stdlib-cases.f`; `bin/hb --load test/run.f` runs every
suite.

forth.md: **Testing**.

## 9 Comments

- A `\` comment is one or two lines and says only what the code does not
  show: units, an ownership or ordering invariant, a hardware encoding, a
  checker boundary, why a non-obvious choice is required. One that says what
  the code says is deleted. Design belongs in `docs/`.
- A complicated algorithm is described once, in its file's header.
- It states what is true now. No history: no "used to", "no longer", earlier
  designs, what was tried, dates, dot, commit or review ids, agent or person
  names. A failure behind a rule is a present fact: "a stage without X dies
  `E-UNDEFINED` at Y".
- A fact lives in one comment, on the code that owns it. No other comment
  repeats it or points at another file's word for it: nothing checks the
  name.
- An edit that touches a comment, a conflict merge or a moved definition
  included, brings it to these rules; a change that makes a comment false
  corrects it in the same change.

## 10 Open forth.md at this heading when …

| heading | open it when |
|---|---|
| Checked code and primitive boundaries | a new `EPRIM:`, what `evaluate-closed` checks |
| Naming | a collision, reserved names |
| Packages | reopening, include vs require, search roots and `SOURCE-ROOT` |
| Importing … with `using` | ambiguity, scope end, the limit |
| Structures And Enums | `NEWTYPE`/`SUMTYPE`/`STRUCTURE`/`ENUM`, `construct`, `MATCH`, `CAST:`, `LINEAR:`, `FSM:DEFINE` and when code must be a state machine |
| Words & factoring | word size, argument limits, splits |
| Files | one concern per file, script argv |
| Stack comments | the token list, real types |
| Stack effects | the effect grammar, the return-stack clause, types, widening, `DEFTYPE`/`DEFLINEAR`, pointers, escape hatches |
| Checker & type model | loop frames, higher-order effects, `defer` |
| Owners and views | C2 owners, `read-view`/`mut-view`, scope binders |
| Errors | the `EXIT-STATUS` statuses, `die` divergence |
| Integer arithmetic | the wrapping contract, the signed bounds |
| Engine limits … | the REPL-line, `[:` and control-flow nesting, effect-depth and data-space ceilings; a definition's text and name have none |
| Constants | hex versus decimal, where codes live |
| Testing | assertions, a suite example, runner and property rules |
| Diagnosing a checker miss | find the layer that is wrong |
| Comments & hygiene | debug prints, a rejected definition's report |
| Habu Native Tooling Gotchas | debugger, xref, `DYNAMIC-BUFFER`, `DEFER-LAYOUT-BUFFER`, `ARENA`, `HEAP`, alignment, absent words, escapes |
| Profiling | why a program is slow or large: the profilers and how to run each |
| Native Forth Gotchas … | compile-only words, `case`, `parse-name` |
