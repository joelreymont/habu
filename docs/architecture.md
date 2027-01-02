# Architecture

The structure Habu is built to, from the bottom up: what each part owns and the
rules that span files. [compilation.md](compilation.md) follows a definition
from source to native code and an image; [bootstrap.md](bootstrap.md) makes the
first `hb`; [xcomp.md](xcomp.md) holds platforms and cross-compilation. Each
rule states the target. Where the code does not follow one yet, the code is the
current state and its file headers describe it.

## Kernel

**The kernel is the words compiled before the type checker runs.** It is
untyped and implicitly trusted, and integration tests cover it; there is no
census and no certification. The checker is part of the kernel, and the kernel
ends where the checker is switched on. A kernel word that checked code calls
carries a trusted type declared at its definition. Every other kernel word has
no type and is private to the system package.

**One primitive table.** Each primitive is one entry that names it and states its
effect. Each platform supplies one body per entry, native code per instruction
set, and the build rejects a body without an entry or an entry without a body. Where
a primitive can be written without itself, a reference implementation in
checked Habu runs beside every body in tests.

## Dictionary

**One dictionary.** The engine's dictionary record is the only table of words.
A word's type hangs off its record: the checker's per-word data is reached from
the record, laid down with it, discarded with it and linked into the image with
it. A word's package and visibility come from its record's wordlist.

**A word's type comes from its definition.** The effect declared where a word
is defined is its type; nothing restates it elsewhere.

**A header is five cells, then its name, then its body.** The definer lays the
word's type at `HERE`, then its header, so one rewind discards both:

| Cell | Holds |
|---|---|
| link | the next header in the same wordlist chain, newest first |
| wordlist | the word's wordlist, which gives its package and visibility |
| code | the word's code entry; null for a package |
| type | the word's type; null for an untyped kernel word, which checked code cannot call |
| flags | the name's length (one byte), immediate, and the kind |

The name follows as written, padded to a cell, and the body starts at the next
cell. The first four cells are reference cells. The kind is the definer's fact
about a mention: compile a call, a constant's value read from its body, a
created word's body address, or nothing for a cast. An emission's site names a
record and, for a quotation or a `does>` clause, which function of that
record's emission it means. A package's body holds its public and private
wordlists and whether it is sealed.

**Each wordlist hashes its names into chains.** Lookup hashes the folded token
once and walks the matching chain of each wordlist in the search order. An
engine load reads hundreds of thousands of tokens, many of them numbers that
miss every wordlist, so a single chain per wordlist would cost seconds per
load.

## Memory

**Two spaces, each reserved once.** The dictionary and the code are two spaces.
Each is one reservation from the address space, far larger than any program,
and its pages fill as its pointer advances. Nothing is sized from a measured
program.

### Dictionary space

A word's data is laid down at `HERE` as it is defined, and `ALLOT` grows the
space. The words' records fill a range of their own that ends the space,
growing up from its start; an occurrence number and a profiler counter for each
record come after them. Records are writable memory: only code is protected.

### Code space

Code has its own space and pointer because a page is writable or executable,
never both ([xcomp.md](xcomp.md#linking-and-publication)). The engine maps
the code region twice: code runs from a read-execute view, and every store into
the region goes to a read-write alias of the same memory. Neither view changes
protection after boot: compiling a word never calls mprotect.

On Linux the region runs from the page after the image to where a branch's
reach back to the engine's text ends, or to the next fixed address when that
comes first. The image's own header states its address and size. Memory is
charged only for the pages code fills.

### Stacks

Each stack is its own mapping with an inaccessible page below and above it, so
the MMU enforces its bounds and compiled code carries no bounds check.

### Heap

Each region takes its blocks from a block heap of its own
(src/core/block-heap.f), and a task's goes back to the system when the task
ends, but for the 1 MiB regions that hold a block the task left another: they
stay mapped until that block is freed, and on Linux their free pages go back at
the end too. On Linux a large block's memory goes back as it is freed. The
library's `HEAP` is that heap on every target but macOS, where it is libc's
malloc. On Linux glibc's malloc serves only the C libraries a program loads;
src/os/linux/elf.f `HEAP-TRIM-BYTES` says what its arenas give back and what
they keep. Raising the mmap threshold as well makes idle memory depend on the
order of frees again.

## Packages and privacy

**Privacy is the only restriction.** A word not everyone may call is private to
its package. System words are private words of the system package. There are
no owner entries, caller checks or marks on records.

**A sealed package cannot be reopened.** `package NAME` on a sealed package is
rejected. A build seals every package its engine files made before it reads
program source.

**Stripping drops headers; reachability decides code.** `hb` keeps every
package's private headers, which its own builds read; an application image
keeps no header at all. A word's code and body stay in the image only while a
kept word reaches them through a site or a reference cell.

## Interpreter

**One interpreter.** The interpret loop, definers, packages and source loading
are written once in typed Habu.

**The loop is Forth's.** The loop reads a token and looks it up. Outside a
definition the word runs; inside one, an immediate word runs and any other word
goes to the checker as a call. A token that names no word is a number, which
is pushed or goes to the checker as a literal, or else an error. The state is
the pending definition, none while interpreting. Every construct (`if`, `{:`,
`s"`, `;` and the rest) is an immediate word that calls the checker's step for
it ([one reader](compilation.md#defining-a-word)). `evaluate`,
`evaluate-closed`, `include` and `require` run the loop over another source.

**The kernel holds what the typed interpreter needs to load.** That is:
- lookup over the hashed chains;
- the header writer and the publisher;
- `parse-name`, `parse` and `refill` over the current source;
- `execute`, `catch` and `throw`;
- `here`, `allot` and `,`;
- file reading;
- the checker and the codegen's hook cell.

When `hb` reads the kernel, its definitions go through the same definer and
codegen with checking off: the checker records each construct with every value
one cell wide, and the definer writes a null type.

**A failed definition leaves the dictionary as it was.** A throw before `;` or
a rejection at `;` rewinds `HERE` to the pending definition's type, drops its
events and clears the pending state. Its emission was never placed, so code
space is untouched. The loop restores the source, package scope and used
packages it saved on entry, then rethrows.

**At top level, a word's type guards the stack.** The interpreter supplies the
exact selected dictionary record to the checker, which applies that word's
input and output effects and rejects a mismatch before the call, including a
pointer or execution token stored in a numeric cell. See
[design.md](design.md#typed-top-level).

**The REPL runs the loop per line.** When standard input is a terminal, it
reads a line, interprets it under `catch` and answers `ok` or the error. A
definition still open at the end of a line continues on the next.

## Platforms and code generation

**T0 compiles on ARM64 and x86-64.** A definition compiles through the current
platform's tier 0 (T0) codegen. Hand-written code per platform is only the
kernel's primitives.

### Cross-compilation

**A build names the platform it runs on and the platform it produces.** Any
`hb` builds `hb` for every required host
([xcomp.md](xcomp.md#build-host-and-target)). The build runs any
word but one its source defines in a target section, and compiles every word
for the target ([xcomp.md](xcomp.md#host-and-target-words)).
Building for a platform never runs on it: `hb` on a macOS ARM64 machine
cross-compiles the x86-64 `hb`, and only running the product needs a machine of
its kind.

**Every codegen emits unplaced code.** A compiled definition is its bytes plus
a site for each call, outgoing branch, code address and data address in them;
an object names what each site reaches by its record ([header](#dictionary)),
not by an address. The
publisher places an emission in the running engine by resolving its sites
against that engine; the linker places it in an image by resolving them against
the image's layout. A build compiles a definition once when the product runs on
the host's platform or the definition is in a target section, and twice
otherwise: once to run on the host and once for the product.

**Build-time data is product data.** While a build loads the product's
sources, the dictionary space is the product's: a reservation the build owns,
where headers and data lie as they will in the image. `here`, `allot`, `,`,
`create` and the definers act on it; the build program's own state stays in
the build's dictionary space. The platform codegen compiles a created word like
any definition: its code pushes its data address and, under `does>`, calls the
clause. `defer` is a created cell that holds a function. Engine state the
product boots from, such as its checker hook, is product data that its sources
declare and store into; what build-time code does to the build's own state
never reaches the image. Main's task variables are the exception: the build's
code reads and writes them in hb's own area (bootstrap.md "Staged hosts").

**A cell's declared type says whether it holds a reference.** Raw storage
holds no address ([forth.md](forth.md), "Raw storage never holds an address"),
so product data that holds a pointer or a quotation is laid by a declared form,
and that form's record says which of its cells hold references. The linker
writes each such cell as a reference to the object or function its value names,
and copies every other cell as bytes. Nothing scans integers for pointers, and
no registry lists pointer cells. A reference cell whose value is neither null
nor inside the product's spaces is rejected, naming the cell.

## Builds

**A part of a file is the unit of compilation.** Packages stay namespaces that
any file can open or reopen. A file's source is cut into parts at each file it
requests, and each part has its own object. The loader reads source from disk
in its normal order, and each part decides at its own turn: it links its saved
object while the object still holds, and compiles otherwise, to its request or
the file's end, after linked parts too. Either way the file it requests loads
before the next part. Objects live in the tree's own out root
(src/lib/build-out.f); no build cache is shared between trees. The proof is a
warm build whose program equals the program of a build into an empty out root.

**A build decides from stamps and times, never from a hash.** A file's stamp
is its change time and size, read before the file is read. Its parts' objects
link only while the stamp is equal, so a file put back with an older time
compiles. Each word and each stretch of data carries the clock time its result
last changed; a word that compiles to the bytes its part's old object held
keeps its time, so the parts that depend on it link. A comment edit compiles
one file.

**A part depends on the earlier words and data it uses**, and links only while
each is in the build with the time the part's object recorded:

- a word or a stretch of data its compiled code refers to;
- each lookup the resolver actually makes while interpreting, checking and
  compiling, including missing names and all used public wordlists it probes;
  the part records a stable wordlist and folded-name key, not the source text;
  dictionary and type-family reads that do not pass through a native probe
  record the same observation. Comments and unread source do not invalidate a
  part. A hash collision can only add dependencies, and linking still checks
  the exact record identities and times;
- the name of each record it made, which no earlier word may hold;
- a type whose width sets a member offset or stride its code holds or its top
  level's member call is judged by, and that type's arguments;
- a part that changes a record an earlier part made, which counts as defining
  that record's name;
- when it ran an earlier word while it compiled, every word that word's code
  reaches, every stretch of data it reaches and what every part stored into
  that data, which carries its own time, those parts loading in the order they
  did then;
- the source root it starts in, each root its compile looked up, each
  environment variable it read and each name it asked `hb --root` for, which
  must answer as they did.

**hb's identity is its own file's stamp, which a hard link, chmod or rename
leaves.** Objects are saved under `<out>/obj/<hb's stamp>/`, so a new hb
compiles every file once. hb-build replaces its output only when the image
differs apart from its signature, and writes a file it generates only when the
text differs.

**A damaged object is a miss.** hb writes each object in its stage directory
(BUILD-OUT:STAGE$) and renames it into place as soon as it is written, without
syncing it (src/lib/fs-mutate.f FS:STAGE-CACHED, FS:PUBLISH-CACHED), so an
object appears when its part is written, a rejected build's finished parts
included, and a crash may leave one empty or torn. Each object carries a
SHA-256 of its bytes, checked before any of them is read. An object that fails
it is read as missing: its part compiles and the build's new object replaces
it. An object that passes but no longer fits the build, such as one whose
source was edited, compiles its part.

**A part links only when a link repeats its load exactly and its data ends
below the short-address line** (src/os/fixed-layout.f DATA-LOW); any other part
compiles on every build (src/habu/linker.f UNLINKABLE). Its object only keeps
its words' times, so the parts that depend on it link while those words compile
to the same bytes.

**An edit during a build is read in due course.** A file already compiled
keeps the version it read for that build and is rebuilt on the next; a file not
yet compiled is read when the loader reaches it. A build neither snapshots the
source tree nor stops because an editor changed a file.

## Images

**A stripped image carries only its entry's closure.** Without `--repl`, an
image has no compiler, dictionary or REPL: the code `MAIN` reaches and the data
that code reaches. It compiles nothing at run time, so it runs under
`MemoryDenyWriteExecute`.

**The program is the build's product, not the builder's memory.** hb-build loads
hb's startup files and then the application into a build space of their own and
links the program from it (`tools/hb-build-core.f`), so nothing the builder
loaded for itself reaches the image. A program that uses a library word without
requiring its module fails to compile, naming the word.

**Nothing is relocated because of its value.** A cell reaches the image as an
address only because a declaration, a claim or a code site names it; the linker
never reads an integer as a pointer. A value it cannot account for is rejected,
naming the word, the cell and the value.

## Tools

**Tools read source through the interpreter.** A tool that reports on source
runs `hb --check`, which loads the subject and writes one JSON line per fact.
A diagnostic carries the source position the interpreter is at when the checker
records the event. Each fact is an entry its owner records as it works:
- the publisher records each definition with its file and span;
- the checker records each use of a word;
- the loader records each file it reads or finds already loaded;
- the loader takes an editor's open text for a file in place of the disk;
- the interpreter lists the words visible at a cursor.

A definition's location is the tool's fact: the tool keeps it, and the record
does not.

Source navigation is the exception: LOCATE and WHERE
(`src/habu/source-search.f`) read the working tree's text with the shared lexer
(`src/lib/source-lex.f`), not through the interpreter. A check covers one
program's closure and cannot load hb's own engine files, and the record keeps
no location, so neither can say where every word of a tree is defined and used.

**Loading checks and runs; a check runs nothing that acts.** Loading a file is
the checker's regular use: the checker checks each definition at `;`, and the
interpreter runs everything else, effects included. A check, the editor's or
the check tool's, is that same load run by `hb --check`, with one setting: a word
that acts outside the process does not run. Until one was skipped everything
else runs, because running words decides which names exist: `ENUM` and the
sum-type definers generate definitions by `evaluate`, and `STRUCTURE` reads
ahead. The check's process exits, so what ran leaves nothing behind. Its verdict
on the text the load reads is the load's, or a stop, except where that rests on
the value of a constant a skip left unknown, on a throw or `die` of a word the
check did not run or on what a name it did not find reads or defines, or the
program writes memory it does not own, which may change what the check relies
on. A program that ends itself before its text ends, with `die` or a throw of a
status, ends the check there as it ends the load, and the warning `W-CHECK-ENDED`
says so. A tool runs the check with `--json`, which writes each rejection and fact
as one JSON object on one line of standard output. It judges the text by those
lines, as [forth.md](forth.md#files) says, not by the status, which is the program's
own when the program ends itself.
- **What acts.** A primitive acts when it changes a file, a process or a signal,
  or calls foreign code. A `FUNCTION:` word acts unless its declaration says
  `READ-ONLY`, which the checker trusts as it does the signature. A check's
  standard input and output are `/dev/null`, its result going to a copy of the
  output it was started with, it closes every other descriptor it inherited,
  and opening a file to write acts, so no descriptor
  a check holds reaches anything: reading, printing, `write`, `ioctl` and `poll`
  do not act.
- **A word acts when its body calls one that acts, or ticks a word of the
  engine's image that acts.** A word of the image also acts when it names one
  that acts, in a tick or a quotation literal: its code has no stop. Every
  routine a check compiles that acts begins with a stop, so naming or storing
  the program's acting code, in a tick or a quotation literal, runs, and a run
  that enters such code ends the check there, status 70 after a rejected
  definition, and nothing after it is checked. Once the program has ended, an
  exit action that enters it is skipped there, and the process ends with the
  status already decided, unless an error the action made may end the program,
  which stops the check. Image code has no stop: the image keeps a quotation
  that acts only where no check runs it, the program's entry, the profiler and
  the linker's exit, and no type says whether a quotation acts.
- **A top-level word runs only when it does not act, takes no unknown value and
  was not rejected.** The check reads on past one that does not run, taking it
  to return as its type says: text after a word that ends the process is
  checked, though the load never reads it. The checker applies the word's type
  and its outputs are unknown; a tick of an image word that acts is unknown too.
- **A rejected declaration is one rejection.** The checker records the names it would
  have made and the types it names, so a use of one is not reported. What a word of
  a rejected type or storage takes and leaves is unknown, so its skip at top level
  makes the whole stack unknown.
- **After a word was not run, memory is unknown, so none of the program's words
  runs**, neither as a step, nor as an immediate in a body, which takes nothing
  from it, nor from a word of the engine's, such as `execute`; a value an engine
  word leaves is unknown, and its throw is no verdict: that word counts as not
  run. No exit action the program added runs, nor after a rejected definition.
  A constant whose number is unknown is checked as 1, which every integer type
  holds.
- **A definer that is not run still makes its word.** When the program's own
  `create … does>` definer reads nothing but the name of the word it makes, and
  every path through its part before `does>` gets there, the check reads that
  name and declares it with the effect its `does>` states, a word the check
  knows and does not run. A name the definer could not take is rejected at the
  name, and the made word's own name is taken from then on. A `TRUSTED:` definer
  that was accepted, one a `parses:` names and an export of one stop the check.
- **A rejected definition has the facts of the words it names**: one that
  defines, loads or reads source is taken to do so when a step calls it, so the
  check makes its word or stops there, and one that names no such word is
  skipped as any other. A name it did not find is taken to read and define
  nothing, or to be the `create` its `does>` needs when no other word it names
  reads source.
- **The check stops, and says why, where what follows is not known**: when a
  word that does not run may define any other name, load a file, move the source
  root, change which names the source may use, read text of a length only a run
  can tell or never returns; when a source starts after a word that did not run,
  which may have written it; and when a run entered acting code, unless nothing
  but blanks, comments and `;package` is left after its step and the input there
  ends as the load requires.
  A stop at a word whose run was rejected gives the rejection's code and place.
- **An immediate word that acts is not run in a body**, and adds nothing to it,
  so the definition is checked whole.
- **Later rejections are listed** only in text the reader reads with none of the
  program's code running, where the load's throw would reach nothing but the
  reader.
- **The status** is 70 after a rejection, else 1 after a stop, else the load's:
  0 at the program's end, or that of a throw or `die` before any word was
  skipped.

No definer acts: `require`, `create`, `STRUCTURE`, `SUMTYPE`, `ENUM`,
`FUNCTION:` and the buffer and variable definers change no file, process or
signal and call no foreign code. The words that act are entry words such as
`RUN` and `MAIN`.

**A check reports every independent error.** When the check sets the
multi-error flag, a rejected definition is rewound as always and the
interpreter goes on after its `;`, or after the name and signature a definer
with no `;` reads. A check knows the name it defined, unless the name itself is
what was rejected: with its signature when that reads, else with an effect it does
not know. A definition that uses such a word is not made, and its own signature
stands for its later uses. Its own errors are reported, up to its first use of a
word of unknown effect, past which nothing of it is judged. One with none to
report is neither reported nor counted: the count at the end is the records'. At
top level a word of unknown effect stops the check. `parses:`, `parses-through:`
and `names:` of a rejected word mark nothing. An error outside a definition ends
the file.

**A lint that states a language rule is a rejection.** The definer rejects a
reserved name, a broad `TRUSTED:` and a global that shadows a primitive. Facts
about a whole program, such as the error codes it uses or its public
signatures, come from walking the dictionary after the program loads.
