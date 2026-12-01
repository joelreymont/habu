\ The stack-effect checker: the declaration owner and its arenas, the scan of
\ each definition, and the effect store and records the compiler reads.
\
\ Arenas: owners decide the lifetime. Scratch resets to its boot buffer or
\ takes from the scratch region. No process-local mmap address may enter an
\ image. Growth is geometric, so a store is copied O(log n) times per load.
\
\ The scratch region: per-definition scratch stores take storage from one
\ region that lives as long as the process; their counter, pointer and
\ capacity cells sit in DATA spans that CHECKER-REG:SCRATCH{ and
\ CHECKER-REG:}SCRATCH bracket and mark as scratch, so an image holds them at
\ none, NULL and 0.
\
\ The trail pin: ROWS-PIN marks the trail height at a rejection. Between AT-PIN
\ and ;AT-PIN every store made since the pin is undone, so the tables read as
\ they stood at the pin; ;AT-PIN takes back the view's own compression stores
\ before it restores. An unwind below the pin takes back bindings the pin saw,
\ so the pin falls with it, and AT-PIN still takes back every binding made
\ after the rejection.
\
\ Recursive calls: RECURSE instantiates the effect SIG-EFF-CACHE! built
\ before the body ran, so the kind and restrictions the body later gives a
\ declared quantifier reach no instance. RECUR-CHECK meets each instance with
\ them after the body and pins a failure on the RECURSE that made it.
\
\ Quotation pairs: each is one of five kinds, decided before its rows are paired.
\ Invariant: demanded on both sides (a pointee, a store slot); both state the
\ same facts. Kept: a demanded slot that keeps the quotation (a declared output,
\ a block that keeps its scope); it states every fact the quotation has and
\ every fact of a quotation the slot hands it to run, and the quotation is
\ charged with them. Handed: an input the open kept pair's slot hands its
\ quotation; its facts charge that quotation. Join: neither side demanded; each
\ takes both sides' facts. Run: the rest; the wanted side takes the quotation's
\ facts, as a literal's input term is also its output, and a callee that only
\ runs the quotation charges the caller.
\
\ Divisor inputs: SIG-INSTALL seeds each of the top NONZERO-INPUTS declared
\ inputs that is one integer cell with a CP-ARG fact, its id the input's index
\ j from the top. A machine over the body's tokens then learns which seeded
\ inputs reach a divisor or `throw` unchanged on every path. State: NZ-TAKEN,
\ the inputs something other than a move took; NZ-DIV and NZ-THROW, the inputs
\ a marking call took while untaken. Each token is one input, NZ-IN:
\ DO-TOK-HEAD sets NZ-OTHER, the step names a move, and DO-TOK-TAIL applies it:
\   NZ-MOVE   a locals group's token, a local read, an integer literal, a
\             data stack word the transport step took, or a call: no change.
\   NZ-OTHER  any other token, the default: NZ-TAKEN becomes all ones.
\ A call steps the machine as it is walked (NZ-CALL-CELLS): each cell it popped
\ that holds CP-ARG j, paired with the callee's input at its place, sets bit j
\ of NZ-DIV or NZ-THROW where the callee's NORET.NONZERO marks that input and
\ bit j of NZ-TAKEN is clear; otherwise it sets bit j of NZ-TAKEN. A cell at or
\ under a value wider than one cell pairs inexactly: taken. A check starts with
\ every input taken; SIG-INSTALL clears NZ-TAKEN as it seeds, so only a
\ declared signature's inputs are ever marked.
\
\ The linear discipline: counting concrete linear types on the stack misses a
\ value copied or dropped while its type is still a var that later unifies
\ with a linear type (KEEP's `over`, a quotation's `dup FREE`). Two rules close
\ that gap. LIN-EFF-PASS: a var in an applied effect that binds to a linear
\ type must occur equally on the input and output sides of the whole effect,
\ quotation sub-effects included (KEEP, one in and two out, is rejected; DIP
\ and swap pass). A generated constructor, MAKE or UNMAKE row moves exactly
\ its payload, so `LQ2:ERR ( b -- lq2<a,b> )` mints an err without an `a`; an
\ ordinary word with the same effect is still counted. LIN-TAINT and
\ LIN-TAINT-SCAN: a var copied or dropped while polymorphic is tainted, and
\ rejected if it later resolves to a linear type (`[: dup FREE ;]`). The
\ discipline runs once a DEFLINEAR type is declared, and also while a type
\ entry may be unread, since a body checked before the read would escape it.
\
\ Rigid identities: a host allocation is stamped by fresh, rigid, never-reused
\ identities that ^T and type vars cannot express: its REGION (which
\ allocation), EXTENT (bounds) and GENERATION (mutation epoch). Each domain
\ owns a private per-check counter (RGN-N, EXT-N, GEN-N); the atom's domain
\ qualifies the id in ATOM-OK?, so equal ids from different domains never
\ unify. Counters reset per check (RIGID-RESET); no check mints the 2^60 ids
\ a term's payload holds, so no id wraps to re-grant a live one.
\
\ The compile window: a callback that runs while a definition compiles changes
\ nothing. After the native compiler's scan returns, it opens WRITE-WINDOW with
\ the code a write is rejected with, and shuts it with 0 before its own writes
\ and on every exit. Each rejection comes before the first state the pending
\ definition reads moves, so WRITE-WINDOW-CK stands at the only appenders of
\ the checker's stores and type registries, and before any writer that moves a
\ latch or the record symbol first.
\
\ Barrier uniformity: a block collective, a tile-to-uniform reduction or a
\ cp.async wait from committed to ready, lowers to `bar.sync` and deadlocks
\ under divergent predication. E-ADD-EFFECT detects the shape from the
\ recorded din and dout rows (PTX-BARRIER-ROWS?) and flags CTL-BARRIER; the
\ call-site check rejects such a call inside an open control frame.
\
\ Term-walk depth: the recursive term walkers bracket each RECURSE with
\ TWALK-DEEPER and TWALK-SHALLOWER, and each public wrapper resets the depth
\ first. The bound counts depth, not steps, since the native stack is what
\ overflows; a cyclic or mis-indexed term dies with a named diagnostic instead
\ of a SIGSEGV.
\
\ Per-execution identities: `;]`, `[']` (MARK) and a direct call (CALLED) list
\ each rigid identity a quotation mints; each execution pairs those with new
\ identities (START) and renews them in its outputs and callbacks' rows
\ (RENEW). A binding that takes such an identity out of its quotation fails as
\ a mismatch in that identity's domain (HELD); a declared fresh name may take
\ one, which FRESH-CLAIM judges against its signature.
\
\ Hidden layout fields: a layout value of known width W, linear included,
\ stands in a row as W hidden physical field terms (PUSH-LOGICAL), payload
\ slots 0 to W-2 and the tag at W-1 on top. Each reuses the logical family id,
\ name and argument terms and carries its slot plus one in PARAMHID, 0 meaning
\ logical. A hidden term pairs only with the same family and slot and binds
\ no con, pointer or atom, and no var but a MOVED or UNSIZED one when the value
\ is one cell wide. An unsigned definition's or a quotation literal's input
\ is moved whole once its type is named: its UNSIZED var meeting a group's tag
\ takes the logical value (U-ROW). A call expands a logical cell whose width
\ it resolved the same way (OUTPUT-COPY). Whole-bundle transports (dup, swap,
\ >r and kin) move the group by row surgery (XPORT-STEP?). A layout whose
\ width reads an open argument (LAYOUT-WIDTH-OPEN?) stays one logical cell: a
\ transport would bind it to a fresh var, which LAYOUT-XPORT-ALLOW? rejects
\ because an open layout may be linear, and LOC-BIND rejects a locals capture
\ of one; every other touch fails closed. The width and group questions see
\ through a stale wrapper and the type question does not: `catch` stales a
\ window one cell at a time, and a group walker asked on the wrapper would
\ stop seeing the group, leaving W cells no single `drop` removes. A stale
\ cell pairs only with a var or an equally stale cell, so every typed use of
\ the group is still E-STALE-READ.
\
\ Root regions: a made `root<x>` needs a given `root<x>` in a word input or in
\ an enclosing made quotation's input: no checked body makes one, and `x` alone
\ would forge one. A given quotation's outputs meet its inputs' needs only in
\ regions its forall chain binds. ROOT-NEEDS* builds each node's record from its
\ children's, bottom-up: per polarity, what its made roots need when a source
\ above reaches it through no `±` slot (NEED) and when none does (LONE), and
\ what it holds given (HOLD). A layout value's hidden cells count once.
\
\ Raw cells: a raw storage definer (create, variable, constant) mints a RAW
\ type var, and a fetch from the cell yields that var. RAW-OK? admits a plain
\ scalar, a role con or an atom and raises a var argument to RAW; it rejects a
\ nominal family or layout value, which would forge an arity-0 family
\ identity, a linear con, a pointer and an executable value. Role cons stay
\ admitted because the engine's code generator raw-stores them. Each mention
\ of an undeclared cell re-freshens its scheme's var, so an admitted pointer
\ would launder an integer into an address (`V ! V @ @`); rejecting the value
\ at the binding fences every consumer at once. A cell that holds an address
\ or code is declared (PTR-VARIABLE, TYPED-VARIABLE, TYPED-BUFFER,
\ DYNAMIC-BUFFER, `defer`, `xt!`) and its storage word mints the type, so
\ nothing else writes the cell at another type. TVK-ANY vars are unaffected,
\ so a typed fetch, a constructor and role or converter words still bind a
\ family. FENCE-WHY answers for every fenced kind, so the base addresses keep
\ TVK-RAW's admissibility; it meets a var with the kind instead of judging
\ it, which carries the kind through `+`, `cell+`, `1+` and out through `@`.
\
\ Base addresses: neither the null nor the DATA base addresses a declared
\ element, so nothing read through one may be a nominal identity or an
\ address. The null keeps a permissive pointee arm under CUR-STRICT: `^
\ thing NULL-PTR =`, the store, the distance and `0=` certify, and only the
\ value position is fenced. The DATA base has no permissive arm: NOMPTR-BLOCK?
\ stops a nominal only at the first pointee, so blocking the pointer term
\ itself closes every depth. The permissive arm still meets, so a wrapper
\ that publishes a derived pointer as `( -- ^a )` restricts its own
\ quantifier and NP-CHECK rejects it. An executable value is fenced before
\ the null's permissive arm, or `( -- ^[ -- n ] ) NULL-PTR 8 +` would run
\ at address 8; so a declared code cell cannot be compared with the null, and
\ an empty one is read through a number-typed accessor of the same address.
\ That rejection records FENCE-EXEC in RAW-FENCE: at every base the repair is to
\ declare the cell that holds the xt.
\
\ Hold frames: while a quotation is compared with a declared callable, the
\ callable's implicit data tail is rigid. The callee runs it on whatever
\ stack it holds and expects the declared rows back, so no row that outlives
\ the comparison may come to equal the tail or hold it. Each comparison
\ pushes a hold frame (HOLD-PUSH): its trail mark, its var floor (a var at or
\ above it was made by the comparison) and K, the unbound implicit tails of
\ the data input and output it holds rigid. The instantiable tails of one
\ UNIFY share one list, which a popped frame leaves in place. By side role, a
\ demanded side's declared tails are rigid; a value's own tails (a literal's
\ or a tick's) are instantiable on either side, since the value runs on any
\ stack; a provided side's tails, declared or inferred, are instantiated on a
\ copy when the other side is demanded, never bound in place, since another
\ value may share the declared var; in a join both sides' declared tails are
\ rigid. A tail already held keeps its role. Return rows are exempt: a
\ quotation literal's return rows are its enclosing definition's. execute,
\ catch, finally and c2-invoke instantiate every implicit tail on a copy the
\ same way (QUOT-APPLY-INST) and renew the per-execution identities in its
\ value types; named rows stay shared.
\
\ Run records: a quotation run (QUOT-APPLY-INST) or handed to a declared
\ callable slot is used at a copy of its implicit tails, and QAPP-TAIL records
\ each copied tail on the trail (tag 4). The use proved only
\ what the type said then, so a region may not afterwards narrow a used
\ quotation its entry rows held at the use (RUNS-CHECK): a loop at each live
\ back edge, a literal at `;]`, an unsigned definition at `;`. A recorded tail
\ the entry rows still reach there, still free, becomes a declared callback
\ tail (RUNS-PROMOTE), so callers are held to the type the body ran.
\
\ Logical and hidden layout cells: a stored effect keeps a layout value as one
\ logical cell only when its width reads an open argument. At a boundary, a
\ call site, a join or a loop's back edge that cell can meet the hidden
\ expansion of the same family, W cells wide with a known width. The logical
\ cell expands into hidden fields at its own width (an open argument measures
\ one cell) and the rows pair cell for cell, so a width that disagrees fails
\ the slot pairing; at a join the edge binds the width and both sides join as
\ the W-cell group. A linear payload is counted once, at the group's tag.
\ Transport mode keeps its own group surgery and takes no part.
\
\ Input underflow: the cells below a definition's declared inputs are the
\ caller's. The declared base is an open row, so a step that reaches under it
\ binds it and checking goes on; the boundary check alone would pin the last
\ token, so the token that spends the frame is asked instead. Both depths are
\ read before that step's unify, since afterwards a bound tail makes the two
\ rows one, and the rejection waits for the unify to succeed, so a step both
\ short and mistyped is answered as a mismatch.
\
\ Throw masks: `catch` restores both stacks' depth, never their contents, so a
\ cell of the caught quotation's window (its declared fixed input prefix) keeps
\ its input type only if every throw path of the body left it alone. Each body
\ records one intact mask per stack: bit j, counted from the top of the window,
\ is set while every edge so far left window cell j alone. Bits count from the
\ top because the window grows downward as the body pops and is final only at
\ `;]`: a cell popped after an edge lay below that edge's stack pointer and is
\ intact there, and top-relative bits keep naming the same cell as the window
\ deepens. Bits above the recorded width mean intact too, so a window wider
\ than the mask, or a row an edge cannot be compared against, records zero. A
\ cell is intact only when the edge holds the same term, not one that unifies
\ with it: a quotation literal's window cells are unbound until the catch site
\ fits them, and binding one would choose a type for the caller.
\
\ Engine-word identity: a rule that types an engine word by what it does may
\ judge a token only when the token binds that word, since `@` in a package
\ that defines `@`, or `dup` after `undefine dup`, is another word of the same
\ spelling. The identity is kept apart from the effect, registered where the
\ engine defines the word, and travels with the control flags in two forms:
\ CTL-CORE-OP marks the engine's own word of a spelling within a family a rule
\ chooses by spelling, and CTL-INTRINSIC holds a five-bit id naming one engine
\ word, for the rules that dispatch on the word itself. `undefine` retires
\ both, a redefinition records none, and an export does not copy them.
\
\ Unjudged scans: a TRUSTED: body's scan is the width authority tier 0 lowers
\ from whatever its verdict, so a rejected token there still leaves the rows
\ its runtime leaves. DO-TOK1 arms UNJ-TOK for each unjudged token. A failed
\ committed step (never inside a TRY-EFF trial), or a failed token no step
\ settled, applies its declared effect to the pre-token rows: pop exactly the
\ input's physical cells and push the declared outputs over the remainder. A
\ failure that cannot be spliced while a row holds a wide or open-width cell
\ records a lost width (SCAN-LOST), and so does a lost local bind with a local
\ declared wide (LOC-UNJ-BIND). Otherwise the unspliced result stands and
\ every cell lowers at the default width. A
\ spliced call whose unify never reached the row tail freezes its declared
\ rows there, so its call record states the cells the splice popped and
\ pushed; CHECK finalizes an unjudged scan's call records whatever its
\ verdict.
\
\ The return row: >r, r> and r@ move types between DCUR and RCUR, and a
\ definition must leave the return row exactly as it found it (ANS 3.2.3.3).
\ The row's base is the definition's SGRBASE (SGRIN, the row its `|` clause
\ carries, else RBROW), or inside a quotation literal the literal's own RBROW.
\ A read short of cells does not fail where it reads: the base is an open row,
\ so the unify binds it. So a read measures the row before the unify, as
\ STEP-BORROWS? measures the data row, and is rejected at its own token once
\ the unify has fit (RS-BORROWS?). The final balance check rejects net growth,
\ and a return base bound with no read (CHECK-NO-BORROW, QUOT-RSEAL); loop
\ joins unify RCUR too.
\
\ What a catch site hands back: the fit check proves the caught body takes and
\ leaves the same stack, not that the throw paths leave the cells they were
\ given. Each window cell the folded mask does not vouch for becomes
\ `stale<t>` on the live row; the throw code `catch` pushes is a plain `n`
\ added after. Mask bits count from the top, so the rewrite walks down to the
\ window's bottom and rebuilds the entries above it: the entry at depth d
\ takes bit d, and a depth past the mask's reach was never vouched for. The
\ walk ends at the counted window or a non-push term (the row's tail); it is
\ as deep as the window is wide, so it needs no scratch row and declines no
\ width. A body whose output row does not fit its input row but ends in the
\ same tail is applied as `execute` applies it: a throw leaves none of its
\ outputs, so each is `stale<t>` whose normal view is itself, and none of the
\ cells it took may be linear. At top level the engine's `catch` gives back
\ the depth the body took, so there such a catch is rejected.
\
\ The signature parser: a single lowercase letter is a type variable shared
\ across in/out of one signature; `n` = int (con 1), `f` = flag (CC-BOOL); an
\ unknown multi-char token marks the signature malformed. Row variables are
\ shared, so the effect is row-polymorphic. Quantifiers keep their source
\ letter; this is not the declaration parameter alphabet. Facts text names a
\ variable past the letters by its ordinal.
\
\ The rejection a definition's diagnostic names: one failure rejects a
\ definition, and every diagnostic field describes that one, chosen by load
\ order. The body compiles before `;` checks anything, so the first body token
\ the load cannot compile (undefined word, retired global, unbindable local,
\ unmodeled immediate, unreadable construct or match) rejects it (CREJECT,
\ taken by REJECTION-STEP). A name `using` makes the walk reject
\ (CHECKER-RESOLVE:RAISE) is such a token when ticked or when no global binds
\ it. Otherwise, in order: the first name a used public shadows a global for
\ or makes ambiguous beside one (CUSING); a signature that does not parse
\ (SGBAD-FAIL!); the first token whose check fails (REJECTION-OF); the checks at
\ `;` (REJECTION@).
\
\ Stored type spans: a storage declaration's stored type is read token by
\ token at run time and at the gate. The spelling ends at the first token
\ other than a `^` prefix that leaves no bracket open, counting the `<` `[`
\ `>` `]` NEXT-SIG-TOK splits out, so a pointer chain, family application and
\ spaced quotation or scheme reach SIG-TYPE whole; a stray closer ends it and
\ SIG-TYPE rejects it. The name stands on the definer's line and the type's
\ first token on the name's: a missing name or type is rejected by name
\ (CHECKER-STORAGE-NAME-REJECT, CHECKER-STORAGE-TYPE-REJECT). While a `<` or
\ `[` is open the spelling reads on across lines; with none open it ends at
\ its line, and SIG-TYPE rejects a span the source leaves open.
\
\ Callable contracts: a stored callable must implement every instantiation its
\ declared quotation admits. QCON-BEGIN saves the contract's type and row
\ variables before ordinary unification; QCON-OK? then checks that fitting the
\ implementation did not specialize, narrow, or merge them, nor restrict a type
\ variable to stored types (NLINEAR). Both `is` and a typed quotation
\ cell use this same contract rule.
\
\ Declaration locations: the armed location (CHECKER-DECL-AT!) is the declaring
\ token of the statement being registered: its name, borrowed from the arming
\ caller, its file visit and its byte range. A named registrar attaches it to
\ the record it retained (DL-TAKE), copying the name; DL-NEW is that record when
\ the registrar's own step built one, and the registrar zeroes it before a step
\ that may retain nothing. While the verifier's window is open, a registrar
\ that runs unarmed, as a generated one does, gives its record a row with the
\ name it registered and location 0 0 0, which reads as none. DECL-LOCS holds
\ one row per named record, ascending by offset, its names appended in row order
\ to their own bytes; a use copies a row out when it binds (NAV-USE). The tables
\ are process-local: no record field, wire format, unit file or image carries
\ them.
\
\ The symbol hash index: a process-local mmap cache; SYMS and the
\ USIGS/NORETS/DFERS/PES stores stay authoritative. Buckets map folded
\ (pkg,vis,name) to a symbol id and mirror SYMS exactly: SYM-INTERN pushes new
\ rows front, scope exit retires rows newest-first (each retired row is at its
\ bucket head), anything else rebuilds from SYMS. The table is sized and masked
\ by SYM-CAP and is rehashed at a new cap on the next lookup. Per-symbol cells
\ memoize the current effect record offset, control flags, defer flag and first
\ prim slot, valid only while their epoch cell equals HIDX-EPOCH; the sync
\ words catch every store rewind or swap (UEND/USIGS-P, NORET-END) and bump the
\ epoch, invalidating the whole cache at once. Snapshot prepare drops the
\ mapping; a restored image rebuilds lazily.
\
\ The interpret row: CHECKER-TOP-SAVE and CHECKER-TOP-LOAD copy it with the
\ same node copier as stored effects, but into two process-owned buffers instead
\ of USIGS, while TOP-COPYING is set. A save writes the write buffer from terms
\ whose atom and family names still borrow the read buffer, then the two swap.
\ A literal event appends to the read buffer at TOP-READ-END. While TOP-COPYING,
\ a cell's lost flag and literal value ride in its push node's EN.D, EN.E and EN.F.
\
\ Node interning: when E-COPY* finishes a subterm at the top of the arena, an
\ identical node below wins: UEND rewinds over the fresh copy and the older
\ offset is answered. The hash only chooses a chain; every hit compares the
\ nodes, since a hash collision would certify a word against another word's
\ signature. Children are interned before their parent, so equal tags and key
\ cells at the roots mean equal subterms; only an atom's or param's name bytes,
\ written per copy, are compared by content. E-KEY-N and E-KEY are the one
\ description of a node's identity, read by both hash and compare. Var ids are
\ the stored ones: E-COPY* renumbers vars in first-appearance order, and
\ E-TV-ID/E-RV-ID still run for a subterm interned away, since it is built
\ before it is discarded. The rewind is safe: a finished subterm spans its root
\ to UEND and names only offsets below that top, so no surviving node names a
\ byte above a truncation point. A forgotten intern (rewind, snapshot) costs
\ hits, never correctness.
\
\ The intern index is made exact before each lookup (UIX-EXACT). With no table,
\ in a fresh process or after a snapshot boot, it is allocated and built from
\ the store, which may already be full. After a rewind this file did not
\ perform (UEND below the mark), or under a base no relocation carried the
\ stamp to (a fresh mapping, an arena swapped in), the entries are forgotten
\ and rebuilt from the current store. Otherwise the store only grew and the new
\ end is marked. A verbatim relocation is no move: USIGS-GROW carries the stamp.
\ The rebuild walks the store's records, and the store's layout is the visited
\ set: a record owns the bytes up to the next record, exactly the nodes, name
\ bytes and arg runs E-COPY wrote for its rows (a discarded node was rewound
\ before the next append), so each span is reachable from its record's four row
\ roots and a child outside it is an older record's, already visited. Each span
\ is walked once with a range test per older reference; a record that appended
\ nothing is skipped whole. The table's lookup still gates the span, since a
\ record may name one of its nodes twice.
\
\ Var letters: before E-COPY* stores an effect, E-LET-PLAN gives each type
\ variable the letter its text will name it by. A letter a signature or a
\ callee's record spells goes to the first variable spelling it; each other
\ variable, in text order, takes the first letter by name index that no
\ variable of the effect owns, none when all are. A quotation's block part
\ takes none: no text names it.
\
\ The per-symbol effect-record index (USX): a symbol lookup needs one record,
\ the newest carrying that symbol; older ones are shadowed and its state
\ (active or deleted) is the answer. HT-USX keeps its offset+1 per symbol id.
\ It is exact, not a memo, kept by three seams. On append, E-REC-START links the
\ new record (ER.SYMPREV = old head) and makes it the head. On truncation,
\ USIGS-RESTORE-END walks only the discarded records and resets each affected
\ head to the surviving record below. An arena swap, a foreign rewind or a
\ symbol-table grow is detected structurally (non-monotone UEND, changed store
\ identity, dropped mapping) and the index is rebuilt. The append seam syncs
\ before it writes, so regrowth over truncated offsets cannot mask a rewind.
\
\ Source-order visibility under the binding horizon: a replay checks a
\ definition as the engine compiles it and sees exactly the records that existed
\ then. A reconstruction checks recorded source in an engine already holding it
\ and everything after, so a token would bind the newest record of its
\ spelling, maybe a later shadow (a package word declared after a definition
\ that named its global twin). Inside a verifier scope CHECK latches the
\ definition's own record as BIND-HORIZON and lookups see only records before
\ it. Outside one (the live load path, a candidate probe whose name is a label)
\ the whole store is seen, and so is it for a definition the store does not
\ know. Nothing is hidden by name or for being older, so a package dependency
\ still binds. Always visible: what the pass itself recorded (PASS-FLOOR), since
\ the text verified may differ from the text on record and a word it defined
\ earlier is what a cold compile would see.
\
\ Navigation, what a use bound: a use is reported at the five places one source
\ occurrence resolves: a body token (BIND-TOK), a swallowed `[']` or `is` target
\ (IS-TARGET-SYM), a top-level token or tick (TOP-ANSWER), an export operand
\ (EXPORT-RESOLVE) and a `generates:` definer (CHECKER-GENERATES), never from
\ CHECKER-BIND itself. It takes the location of the record the binding selects
\ at that moment, the newest one under BIND-HORIZON, never an older row's, and
\ 0 0 0 when that record has none: a word the image holds has none. A primitive
\ has no record, but its binding still reports its symbol. A tombstone reports
\ nothing. The use is the spelling's byte range in its source
\ (REJECTION:>SOURCE); a spelling the source map does not hold reports nothing.
\
\ The completion cursor: the verifier arms a cursor's offset in the next text
\ it checks, with the visitor its candidates go to (CHECKER-CURSOR!). The check
\ that takes the arm (CUR-TAKE) owns it for its whole run: reaching the cursor,
\ it keeps the spellings that bind there in the pending table, and at its exit
\ it publishes them with its uses and disarms (PUBLISH-EXIT). A
\ visitor gets a spelling, borrowed for the call, and the file visit and
\ half-open byte range of the declaration row that gave it, or 0 0 0 when no
\ row locates it. One arm at a time: arming over an arm, and arming, disarming
\ or enumerating while a check owns one or a visitor runs, is rejected before
\ it touches either.
\
\ Created effects: DOESEFF carries the effect a `create … does>` definer gives
\ its created words from the clause check, which sees the clause but not the
\ definer's name, to the definer's body check, which sees the name but not the
\ clause. The native compiler checks the definer first and sets the latch at
\ its publication. The latch (DOESPEND) fails closed, since the two checks also
\ run in the other order and a latch left armed would teach the next record
\ that an ordinary word creates something. Every body check steps it: a
\ certified clause becomes a body check under way, and any other state clears.
\ Only that body check's record takes it (DOES-EFF-TAKE); a rejected clause
\ clears instead of arming, and a publication clears what it left. The
\ unjudged scan is no body check: on return it restores the latch, a TRUSTED:
\ definer's publication steps it, and on a throw it clears. A wrapper of a
\ definer inherits the same effect when its body makes exactly one definer call
\ on a straight line, with no control frame, quotation, `exit`, `leave` or
\ `recurse`: the walk of every certified body counts the calls (WRAPN, WRAPC)
\ and notes any bend (WRAPBENT), since a wrapper compiled in this process has
\ no text. Every walk that is not a definition's own body clears these, and a
\ candidate never inherits: its record is truncated when the scope ends. The
\ same walk notes a `create` or definer call made before any bend (WRAPMADE):
\ a head that reaches `does>` without one is rejected there, since the clause
\ would have no word of this definition's to act for. Only a scan's start
\ clears WRAPMADE. A facts read inside the walk keeps all of this state for
\ the definition's own record (READ-ENTER).
\
\ The checker overlay: a replay binds every name through the engine's own
\ lookup, so while it runs the engine's dictionary holds what a compile of the
\ replayed text would have defined, kept through the replay writers only
\ CHECKER-OVERLAY may call. replay-open saves NDICT, CP, WIDN, CURRENT, the
\ package cells and the using band; on every exit, clean or thrown, the log is
\ undone newest first, CLOSE lowers NDICT and CP back with ndict! and cp!, or
\ while a task is live retires the overlay's records and keeps both, and
\ replay-close zeroes the dropped records and restores the rest. A definition
\ pending at the open is parked across the replay. The outermost asking scope
\ opens the overlay: the verifier window (tag -1) or a package-neutral rollback
\ scope (its frame depth). A scope opened inside it saves the engine scope in a
\ snapshot row and restores it on close, so names a scope publishes bind until
\ the overlay closes. Between a logged record's restore and the drop of a
\ replay record of the same name, one wordlist holds two live records of it:
\ CLOSE and ROLLBACK end that window by lowering NDICT or retiring, each before
\ any lookup. Every writer rejection ends the process, so each rejection a
\ replay can meet is checked in CHECKER-OVERLAY first and thrown by name.
\
\ Replayed package scope: live compilation splits each package and using word
\ between the engine and the checker. The engine's keyword moves its scope and
\ notifies the checker, which records the name. A replay reads source as text
\ and compiles nothing, so inside the verifier window the checker overlay moves
\ the engine's scope first.
\
\ Storage declaration rejections: a storage definer rejects a declaration whose
\ type it cannot size, that has no name or one it cannot publish, or whose
\ count is a literal outside its extent or a token the gate cannot certify.
\ The gate pre-pass and the run-time definers reject through the same words,
\ which print the record at the rejected token.
\ It is a hard stop on the ordinary load path, and is printed and counted under
\ a MULTI-ERROR load; either way nothing is registered or defined.
\
\ Name binding: one lookup binds a name, and it is the engine's. `scope-find`
\ runs what the compiler's call site runs, so the checker certifies the record
\ the compiler calls; the checker only answers which of its symbols that record
\ is (the wordlist names the scope, the tail names the row). A record with no
\ checker symbol is not certifiable: 0, and E-UNDEFINED at the call site. A
\ token binds the record the lookup binds, a definition recorded and not yet
\ published (CK-PENDING-SYM), or a keyword's axiom (CK-AXIOM-SYM). Other
\ symbols with no engine record (a name only the source pre-verifier
\ registered) bind nowhere, bare or qualified. An owner-private
\ primitive row binds only as the owner's view of the engine's global record,
\ which the engine holds once (CK-REC-BIND). The engine finds a bare name in
\ the open package whatever current is, so the binding asks PKG-LIVE-XT for
\ the open package.
\
\ The pending window: the store is one definition ahead of the dictionary. A
\ definition is recorded when its check certifies it or TRUST-DECL registers
\ it, and published only after compiling, yet both compilers ask about it by
\ name in between. So the definition recorded last answers a token whose
\ record path in the current scope is its symbol, ahead of the lookup. The
\ stores state the window, not a flag: `ndict@` has not moved since the
\ record, and the record is still its symbol's newest (CK-PEND-SYM). Only a
\ check run while the engine holds the definition unpublished opens it
\ (CK-LIVE-PEND?, CK-CLOSE!); a publication, a truncation, a rollback and
\ `undefine` each end it. A recovery record opens no window: under a hook the
\ native compiler abandons its definition and leaves `ndict@`, so the window
\ would outlive it. A replay compiles nothing, so it opens no window either:
\ inside the verifier window the checker overlay makes the engine's dictionary
\ answer for text it has not compiled, and every exit closes the overlay.
\
\ Candidate scopes: a candidate scope (CHECKER-CANDIDATE-SCOPE-START) checks
\ definitions published together after it closes or not at all, and a row may
\ call an earlier one (a product's derived HASH calls its UNMAKE). While one
\ is open, a symbol whose newest record lies past the outermost scope's floor,
\ with nothing published since, is pending (CK-SCOPE-PENDING?). A scope's
\ close rewinds its records, so a row pends only in its scope and those nested
\ in it. Nothing inside a candidate scope writes the live window.
\
\ The lookup under a binding horizon: in a reconstruction the engine's lookup
\ can return a record of a word defined after the definition being checked, a
\ later package twin, used public or global. HORIZON-FIND hides that record
\ for the time of the lookup and asks again, until every record it reports is
\ visible, so the token binds what a compile at that point bound; `finally`
\ gives the hidden records back on every exit. A record lies beyond the
\ horizon when every record of its symbol does (SYM-BEYOND?); one the store
\ never recorded is the engine's own word and stays. NAME-TOK sets a horizon
\ only inside the verifier window, so the overlay is open whenever one is set.
\
\ The binder's answers: LIVE-BIND answers its rejections rather than raising
\ them. It leaves ( sym why ), why 0 or the code of the rejection it reached:
\ EXIT-STATUS:REJECTED when no authority names a package context for a bare
\ token, E-USING-SHADOW-GLOBAL when a used public also exports the tail a
\ global binds, E-USING-AMBIGUOUS when two used publics export it and nothing
\ earlier binds it or the global does. Under a rejection sym is no answer. It
\ renders nothing: a using rejection leaves the used packages holding the tail
\ marked in CK-USED-MASK for the raise to name. CHECKER-BIND raises the
\ rejection (CHECKER-RESOLVE:RAISE); a caller that only asks reads why. A name
\ the split rejects (a malformed qualified name, or a length that describes no
\ memory) binds nothing. A sym of 0 without a rejection does not prove the load
\ cannot bind the name, since the engine holds words no checker symbol names
\ (one defined while checking was off); LIVE-BIND sets WALK-REC when
\ its answer is the record the engine's lookup found.
\
\ Native multi-error recovery: under a hook the native compiler abandons a
\ rejected definition instead of publishing it, so in a multi-error run the
\ engine's lookup cannot see the recovery row (RECOVERY-ROW?) of a word a
\ later definition calls; on x86-64 every definition is native. A recovery row
\ is sound only while a body is checked or compiled: the native compiler
\ withholds publication of any body that used one. In the compile window the
\ compiler asks only about the definition and the words its body names; a
\ body name binds what the walk bound, so its use already withheld the
\ definition. The definition's own name binds its own recovery row, which
\ opens no pending window. A top-level step runs what it binds, and EXPORT
\ publishes it, at once. So only under MULTI-ERR? inside a body's walk
\ (BODY-WALK) or the compile window does a recovery row bind ahead of the
\ lookup's record (RECOVERY-BIND), in the engine's search order: the open
\ package's private then public wordlist, inside a part its package's private
\ then public one, the globals, then the used publics in import order. A
\ qualified name asks its package's public row, and the global row when that
\ package is open. A hookless compile finds a rejected definition by this bind.
\
\ Rendering marks: a top-level statement that calls a CTL-RENDERS word defines
\ words, and may register nominal types, from text the source pre-pass never
\ reads. The pre-pass marks the wordlist current then with a symbol whose name
\ holds a space, which no token can spell; the mark carries no effect and
\ retires with its scope's symbols. A body token that resolves nowhere defers
\ its definition to the run only when its lookup walks a marked wordlist, and
\ an unresolved nominal type defers when its resolution reaches a type mark.
\ A direct type registrar marks its own declaration section; rendered source
\ can open any package, so its type mark is global. The limit: a word the
\ checker already holds resolves first, so a definition shadowing it is judged
\ against it; deferring every name behind a mark would defer every global a
\ marked section calls.
\
\ Instantiated layout widths: a parametric family instantiated with a
\ multi-cell argument occupies more cells than its declaration reserves
\ (`option<obj:line>` needs two payload cells), and the instantiated width is a
\ function of a resolved type term. So the checker records it per token in the
\ call-fact table under its own kind, which the definition reset and capture
\ cleanup cover. A MATCH family token records its instantiated bundle width, an
\ arm's `of` token its instantiated pad count, and a construction's token the
\ cells its instantiation adds beyond the declared width: a difference, since
\ the construction's lowering already pushes the declared pads. Dispatch
\ requires a fact; a construction needs none unless its instantiation adds
\ cells.
\
\ Shadowed arity: while a package is open, the engine and the checker resolve
\ a bare tail private-first, so a public definition whose bare tail a private
\ word of the same package claims does not bind its own name, and the native
\ compiler would elaborate the public word against the private word's arity.
\ The pair stays legal; E-SHADOWED-ARITY rejects only two declared effects that
\ move different numbers of cells, at the second definition, and only for a
\ colon definition with a declared signature. A pair whose widths cannot be
\ judged is left to the native compiler's own arity rejection.
\
\ Buffer counts: a buffer definer's count is the token before the definer,
\ read and never run, since no static pass models the interpret stack. An
\ integer token is the count, held to the definer's extent bound; no token is
\ no count. A count named by a word certifies by that word's effect, and a
\ rejected or undefined name rejects. A word that takes input ends an
\ expression the line computes, which the definer bounds at load. A word that
\ takes none must hand a `( n -- )` consumer its value: return stack untouched
\ and an output row that unifies with its input row plus one `n`. So a
\ `constant`, an engine-held constant and a colon `( -- n )` qualify, and a
\ `variable` and a `bool` do not. The definer bounds the value at load, so a
\ constant of 0 certifies here and fails there. The unification binds only in
\ per-definition scratch that NEW clears.
\
\ Width facts: per checked definition the checker records one row for every
\ operation whose lowering needs a logical layout width, keyed by the
\ operation's raw source-byte offset and an operand position. Transport and
\ locals rows use logical operand positions; layout-memory rows use position 0
\ for the operation's bundle width, the address itself staying one cell. An
\ absent row means scalar lowering. A stack word over an unsigned
\ definition's or a quotation literal's input that the body or the literal's
\ consumer names only later gets its row when the check ends (WF-NOTE-SCAN); an
\ input nothing names is one cell. The compiler queries the table before
\ emitting the operation. The table is per-check scratch.
\
\ Storable layouts: `!` and `@` through a `^family<..>` address move the
\ pointee's whole logical value, and the address type picks the arm: a bare
\ `^a` store of a layout value stays rejected, a mismatched family fails
\ ordinary unification, an `n` cannot enter an enum slot, and a fetched value
\ is born typed. Every closed non-linear layout width is admitted, and its
\ registry width is recorded as a width fact before the step changes the row.
\ The effect rows push the family's hidden expansion, so the value side pairs
\ hidden to hidden. A nominal-scalar pointee (an arity-0 cell parameter) takes
\ the same arm with parameter-to-parameter rows but records no width fact:
\ every raw cell is a valid value of the family, so it lowers as a scalar.
\
\ Layout transport: a layout value is W consecutive hidden cells, tag on top
\ and slot 0 deepest. A stack op (`swap`, `rot`, `>r` and the rest) whose top
\ k logical operands include such a group cannot use the primitive's
\ variable-based effect, since a hidden field binds no plain variable, so the
\ checker reads k logical groups off the row and pushes them back in the op's
\ output order. A hidden tag opens a group of exactly W cells, checked from
\ slot W-1 down to 0 as one family; a malformed group dies 89. Any other cell
\ is a one-cell group, and a row variable yields a fresh one-cell variable
\ group. A read below the declared inputs, or below the return cells the
\ definition pushed, is an underflow measured as a plain step measures it. An
\ operand carrying a proof or lost metadata takes this path too, scalars
\ included. An operand that is a layout cell of open width sends the whole op
\ to the one-cell path, which rejects it: an open width reads a payload
\ variable that may bind linear. A group moves whole, and the op's linear
\ count is taken before and checked after: a move keeps it, while a copy
\ raises it and a drop lowers it, both rejected. A hidden group's linear
\ payload counts once, at its tag. A one-cell variable group the op copies or
\ drops may launder a linear value, so it is tainted. An argument still open
\ in an expanded group is one the width does not read: it occurs only under a
\ pointer, a quotation or an unread slot, owns no payload, and has nothing to
\ launder. A linear group captured into a local leaves the counted rows, so
\ the same check rejects the bind.
\
\ Locals: `{: a b :}` pops and binds names to type variables, and a reference
\ pushes its binding; a later group binds only its own names. A local is known
\ by its declared spelling: a reference must match the declaration's raw bytes
\ byte for byte, while word lookup stays case-insensitive, so a body that
\ declares `text` and writes `TEXT` names the word TEXT. The token reader hands
\ the locals words the raw token beside the folded one; folding changes no
\ byte count and moves no `:`, so one colon position serves both.
\
\ Unjudged local binds: a local bind rejected in an unjudged scan still binds at
\ run time, so each local takes the cells the run binds into it. A declared
\ local takes its type's cells, and a layout its full group, though the local
\ holds the group's one-cell tag term; an undeclared local takes the cell group
\ it lies over in the row before the token, one cell or a whole hidden group,
\ read as a transport reads a group. That row is read from the top local down,
\ before the bind unifies anything, and reads no width for a declared layout
\ of open width, or for an undeclared local over a logical layout cell, part
\ of a hidden group, or the row's open tail. A later reference then pushes the
\ cells the run bound, and the lowering binds the widths recorded here. The
\ token's width facts state the declared groups instead, and the second
\ compile pass checks them against those widths. One splice pops the declared
\ row's cells off the rows before the token. A bind with an unknown width is
\ lost, since what the run bound is unknown, and leaves the scan incomplete
\ where a width is at stake: a wide cell in the rows before the token, or a
\ local declared wide, hidden or of open width, which binds more cells than
\ the row shows. An undeclared local is one cell unless those rows hold a wide
\ one.
\
\ MATCH: `MATCH family variant OF ... ENDOF ... ;MATCH` is a checker control
\ form. The family and variant tokens are captured before locals, control and
\ word dispatch. OF and ENDOF are shared with CASE and told apart by the
\ control frame's kind: 9 is a match and 10 a match branch, where CASE is 7
\ and 8. MATCH pops the scrutinee's hidden-field bundle, slot 0 through the
\ tag, checking each cell against the resolved family, and recovers the
\ family's type arguments from the tag term. Each branch checks from the base
\ row plus that variant's instantiated payload. Branch outputs unify at ENDOF.
\ ;MATCH checks that every variant has a branch, against a tag bitset in
\ declaration order since there is no default branch, and installs the joined
\ rows. Match frames live in a growable side arena with a growable pool of
\ seen bitsets. Every structural failure latches MREJ, a hard reject ranked
\ above uncheckable. Only a width-expanded bundle matches, linear included; a
\ layout whose width reads an open argument is one logical cell with no
\ payload cells, and is rejected.
\
\ String payloads: the reader spends a string literal's payload without
\ tokenising it and reports the bytes to the stage that compiles the literal.
\ The span is raw, while an escaped body is what its escapes decode to and is
\ shorter than its text, so span and bytes are recorded apart. A payload was
\ spent exactly when SKF, the skip's close flag, is set: only the two loops
\ that walk a payload to its closing quote set it, so neither the token's
\ spelling nor the verdict decides (the reader may never reach the payload of
\ a name token, a match arm or a token in a locals group). A recorded span was
\ consumed and its escapes validated; an invalid escape spends the rest of the
\ payload and leaves SKF clear.
\
\ Source map: a rejection packet names where its token lies in the checked file.
\ A driver that checks text it copied out of a file arms REJECTION:SOURCE! with
\ the scanned bytes and the file line, column and byte of their first byte, and
\ before each check hands REJECTION:MAP! the text it built with a table of the
\ runs it copied: one two-cell row per run (text offset, source offset),
\ ascending from text offset 0. REJECTION:LOCATE maps a pointer into that
\ text, or into the source, to a file position. The engine arms the map for a
\ definition it captured from a file buffer, from the rows the capture records,
\ and gives each body it checks its closer, mapped or not. With no map,
\ REJECTION places a token of the body text the engine captured in the buffer
\ it was read from, through the same rows, while the definition's name lies in
\ that buffer; the definitions the checker generates for a declaration have no
\ place. A definition's closer is its `;` or a definer's `does>`.
\
\ Completion: CHECKER-RESOLVE:EACH-VISIBLE visits, once each, every folded
\ spelling that starts with a prefix and that a position's own selection binds:
\ a body token's walk (VISIBLE-BODY), a top-level token's (VISIBLE-TOP), or a
\ body's named operand, a tick or `is` target no local answers
\ (VISIBLE-NAMED). A word comes with its selected record's DECL-LOCS row
\ (visit, start, end; 0 0 0 for none), a local with 0 0 0. A spelling is taken
\ only when its walk answers why = 0 and binds a symbol or, under live
\ authority, the record the engine's lookup found. Every walk output is put
\ back after the walk, so the token at the cursor binds as it would unasked;
\ nothing is interned or kept. Candidates are every dictionary record's and
\ every live symbol's name. A prefix PKG:tail asks each behind its PKG. Any
\ other prefix asks each bare, behind the open package's name (the engine's
\ top-level find takes PKG:TAIL for a global TAIL while PKG is open), and each
\ public symbol and public-wordlist record behind its package. The whole
\ spelling is compared with the whole prefix, so L, LSP and LSP: each reach
\ LSP:MAIN. The selection decides, not the source.
\
\ The cast walk: CAST-INTRO? and CAST-MAY-LINEAR? walk a cast's terms through
\ pointees, quotation rows and layout members. A layout's members can name the
\ layout again (an ENUM variant may hold a pointer to its own family), and they
\ are built over the layout's own argument terms, which the walk visits too. So
\ each walk keeps every instance it has expanded, with the sign it was reached
\ at, and expands an instance once: the same family over the same argument
\ terms, reached at the same sign, has the same members and gives the same
\ answer, and a walk ends at its first hit, so an instance met again adds
\ nothing. A member is instantiated over its owner's own argument terms, so a
\ recursive member names the same terms, not copies. Each walk starts empty.
\ CAST-MAY-LINEAR? counts a type variable without NLINEAR, as TV! checks each
\ binding of one with it, and walks pointees, quotation rows and layout
\ members, since a projection hands out what they reach; cell-family arguments
\ are phantom, and a scope or region variable binds no value. A quotation whose
\ in and out rows end in one tail passes that tail through; one whose tails
\ differ hands out values it never took.
\
\ Rollback frames: every checker scope and candidate probe pushes a frame
\ holding every mutable high-water mark, and its end pops it, so nested
\ candidates and scopes cannot overwrite a parent's marks. Registries loaded
\ after the checker keep parallel marks through the REG-EXT-RB words, in
\ lockstep since every push pairs with one pop.
\
\ Rejecting a definition: a body, a does> clause or a top-level token is
\ checking, rejected or stopped. Every writer prints its record and throws
\ EXIT-STATUS:REJECTED; the definition's catcher decides by DEF-RESUMES?. Caught
\ under MULTI-ERR? it takes checking to rejected: what the walk left set is
\ cleared, the record step runs as for a rejected verdict, and the load goes on
\ at the next definition.
\ Caught otherwise, or any other code, takes it to stopped: it is thrown on.
\
\ The interpret row: a segment is a saved row and the row's two buffers, keyed
\ by the evaluator stack base (a closed `evaluate` reads a different floor) and
\ the evaluate levels ENTRY..LEVEL it spans (the engine's EVALD). Text a running
\ word evaluates on the same base fires one level deeper, before the word's
\ outputs exist, so it gets its own segment: the word's step already saved
\ them. A top-level `evaluate` step widens its segment one level
\ (TOP-WORD-STEP), so the text it reads continues the row. The live segment
\ sits in TOP-READ-P / TOP-WRITE-P and their kin; the enclosing segments are
\ parked in TOP-SEG rows, newest last. EVALD is process-wide, so an event at
\ level lvl means no evaluate frame deeper than lvl is linked: a segment that
\ entered deeper is dead and is released (TOP-SEG-PRUNE). A fresh segment
\ enters at the event's level, which no surviving segment exceeds, so the
\ parked rows and the live one are ordered by ENTRY and the dead ones are
\ always on top. An event selects the segment spanning its stack base at its
\ evaluate level, once the dead ones are gone: the live one, a parked one
\ (dropping the segments above it), or a fresh empty one parked over the live
\ one (CHECKER-TOP-SEGMENT).
\
\ A capture keeps every checker symbol the engine holds.
package CHECKER-REG
\ DECL-CELL is the record the engine certifies through; TARGET-DECL-CELL is the
\ image's own record: inside a build a store to it reaches the image being
\ written, never the builder's checker.
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
NCOMP-DISPATCH:DECL-CELL RESERVED-PTR-U8-CELL SOURCE-OWNER-A
NCOMP-DISPATCH:TARGET-DECL-CELL RESERVED-PTR-U8-CELL TARGET-OWNER-A
CHECKER-OWNER-ABI:RAW-OFF constant RAW-OFF
CHECKER-OWNER-ABI:EFFECT-OFF constant EFFECT-OFF
CHECKER-OWNER-ABI:DEFER-OFF constant DEFER-OFF
CHECKER-OWNER-ABI:CAST-OFF constant CAST-OFF
CHECKER-OWNER-ABI:LINEAR-OFF constant LINEAR-OFF
CHECKER-OWNER-ABI:USING-OFF constant USING-OFF
CHECKER-OWNER-ABI:PACKAGE-OFF constant PACKAGE-OFF
CHECKER-OWNER-ABI:PUBLIC-OFF constant PUBLIC-OFF
CHECKER-OWNER-ABI:PRIVATE-OFF constant PRIVATE-OFF
CHECKER-OWNER-ABI:END-PACKAGE-OFF constant END-PACKAGE-OFF
CHECKER-OWNER-ABI:EXPORT-OFF constant EXPORT-OFF
CHECKER-OWNER-ABI:REC-WIDE-PUBLISH-OFF constant REC-WIDE-PUBLISH-OFF
\ One cell per offset through the last field, freed fields included.
CHECKER-OWNER-EXT:OWNER-BYTES constant OWNER-BYTES
\ A record whose header cells lie in its own datum, before the address its name
\ answers.
: HEADED ( -- ) create does> ( -- ^a ) CHECKER-OWNER-ABI:HEADER-BYTES + ;
public
\ The captured declaration owner is validated by address and descriptor, not by
\ its dictionary name.
HEADED DECLARATIONS
private
   CHECKER-OWNER-ABI:MAGIC , OWNER-BYTES ,
   OWNER-BYTES allot
;package

package CHECK
global
0 constant T-CON
private
1 constant T-VAR
global
2 constant T-PTR
private
3 constant S-ROW
global
4 constant S-PUSH
5 constant T-QUOT  6 constant T-ATOM  7 constant T-PARAM
\ T-STALE wraps the type a cell had before a caught throw path may have
\ overwritten it (`catch` restores stack depth, never contents). Twelve tags
\ need a four-bit field: every term id is `payload << TAG-SHIFT | tag`, and
\ TAG-SHIFT/TAG-MASK are the only places that width is written.
8 constant T-STALE
private
9 constant T-FORALL  10 constant T-BVAR  11 constant T-SCOPE
global
4 constant TAG-SHIFT
private
$F constant TAG-MASK
\ Trusted checker internals below are confined to typed views and nulls over
\ checker arenas and one raw effect query.
: REG-GROW1 ( ^^a n n -- ) {: pv:^ ob:n nb:n :}
   pv @ ob nb ARENA-BYTES-GROW pv ! ;

;package
package CHECKER-REG
EXPORT BOOT:data-base
EXPORT CHECK:REG-GROW1
\ Grows a store whose boot buffer lies in DATA, so it holds numbers and no
\ address. One in an open build's space is the program's: it grows there at
\ `here`, so the linker writes it with the file that grew it. Any other grows
\ into fresh pages (REG-GROW1), which a written program cannot name.
: GROW ( ^^u8 n n -- ) {: pv:^ ob:n nb:n :}
   data-base BOOT:IMAGE-BASE-CELL + @ {: image:n :}
   pv @ NULL-PTR - {: at:n :}
   image 0 =  at image < or  at here NULL-PTR - >= or IF pv ob nb REG-GROW1 EXIT THEN
   align here {: dst:^ :}
   nb CELL + 1- CELL / cells allot
   pv @ dst ob CELL + 1- CELL / ARENA-CELLS-COPY
   pv @ ob ARENA-ABANDON
   dst pv ! ;
;package
package CHECK

: ARENA-ROWS-ENSURE ( ^^a ^n n n -- )
   {: pv:^ capv:^ need:n row:n :}
   need capv @ <= IF EXIT THEN
   need capv @ 2 * max 64 max {: nc:n :}
   pv capv @ row * cells nc row * cells REG-GROW1
   nc capv ! ;

\ Room for need bytes in the scratch store pv points at, its cap in bytes at
\ capv.
: ARENA-BYTES-ENSURE ( ^^a ^n n -- ) {: pv:^ capv:^ need:n :}
   need capv @ <= IF EXIT THEN
   need capv @ 2 * max 64 max {: nc:n :}
   pv capv @ nc REG-GROW1
   nc capv ! ;

: ARENA-ROWS-RELEASE ( ^^n ^n n -- )
   {: pv:^ capv:^ row:n :}
   pv @ capv @ row * cells ARENA-UNMAP
   NULL-PTR pv !  0 capv ! ;

\ --- the scratch region ------------------------------------------------------
PTR-VARIABLE SCRATCH-OPEN   \ the open span's start, NULL when none

;package
package CHECKER-REG
EXPORT CHECK:SCRATCH-OPEN
\ Rejects with message m, label l and help h; given no token, the record
\ stands at the token being read.
: SCRATCH-REJECT ( str str str -- )
   {: m:str l:str h:str :}
   s" E-SCRATCH" REJECTION:OPEN  m REJECTION:EMIT-STR
   NULL-PTR 0 >str REJECTION:AT  l REJECTION:EMIT-STR
   REJECTION:HELP  h REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: SCRATCH{ ( -- )
   SCRATCH-OPEN @ NULL-PTR <> IF
      s" `SCRATCH{` inside an open scratch span"
      s" a span is already open"
      s" close the open span with `}SCRATCH` first" SCRATCH-REJECT
   THEN
   align here SCRATCH-OPEN ! ;

: }SCRATCH ( -- )
   SCRATCH-OPEN @ {: start:^ :}
   start NULL-PTR = IF
      s" `}SCRATCH` with no open scratch span"
      s" no `SCRATCH{` before this"
      s" open the span with `SCRATCH{`" SCRATCH-REJECT
   THEN
   here NULL-PTR - start NULL-PTR - - CELL / 0 ?do
      start i cells + scratch-cell-mark
   loop
   NULL-PTR SCRATCH-OPEN ! ;
;package
package CHECK

\ The region's chunks come from ARENA-ALLOC and are never reused or unmapped,
\ so a take answers zero bytes as map-anon does.
1024 1024 * constant SR-GRAIN

EXPORT CHECKER-REG:SCRATCH{
EXPORT CHECKER-REG:}SCRATCH

SCRATCH{
PTR-VARIABLE SR-CHUNK   variable SR-USED   variable SR-SIZE
}SCRATCH

\ SR-CHUNK holds the chunk through a cell view, so the payload's element type
\ stays the caller's.
: SR-CHUNK-NEW ( n n -- ^a ) {: need:n bytes:n :}
   bytes ARENA-ALLOC {: c:^ :}
   c BYTE-VIEW CELL-VIEW SR-CHUNK !  bytes SR-SIZE !  need SR-USED !
   c ;

: SR-TAKE ( n -- ^n ) {: need:n :}
   SR-USED @ 7 + -8 and {: at:n :}
   SR-CHUNK @ NULL-PTR <>  at need + SR-SIZE @ <=  and IF
      at need + SR-USED !
      SR-CHUNK @ at + EXIT
   THEN
   need  need SR-GRAIN max  SR-CHUNK-NEW ;

\ The old bytes stay mapped: the region gives nothing back.
: SR-GROW ( ^n n n -- ^n ) {: base:^ oldbytes:n newbytes:n :}
   newbytes SR-TAKE {: nb:^ :}
   base nb oldbytes CELL + 1- CELL / ARENA-FRESH-COPY
   nb ;

\ TVT, RVT, EC-TV and EC-RV store logical values plus one: zero means UNBOUND.
\ A saved program starts with none: the planes and TV-CAP are scratch, so
\ TV-ENSURE maps the arena on first use.
1280 constant MAXTV-INIT
22 constant TV-PLANES
$7FFFFFFFFFFFFFFF TV-PLANES CELL * / constant TV-MAX-CAP
variable TV-CAP   TV-CAP scratch-cell-mark   0 TV-CAP !
: MAXTV ( -- n ) TV-CAP @ ;

\ TVK-RAW marks a var minted by a raw storage definer
\ (here , create variable constant): its cell admits only a plain scalar and
\ never absorbs a nominal atom, arity-0 family, layout or nominal-bearing
\ pointer. TVK is zeroed (TVK-ANY) on grow, reset and trial rollback, and
\ persists on stored effect records (EN.B on var nodes) across snapshot and AOT.
PTR-VARIABLE TVT-P     PTR-VARIABLE RVT-P
PTR-VARIABLE VRC-TV-P  PTR-VARIABLE VRC-RV-P   PTR-VARIABLE VRI-TV-P  PTR-VARIABLE VRI-RV-P
PTR-VARIABLE EC-TV-P   PTR-VARIABLE EC-RV-P    PTR-VARIABLE EI-TV-P   PTR-VARIABLE EI-RV-P
PTR-VARIABLE TVK-P
PTR-VARIABLE NSCOPE-P   \ orthogonal storage restriction for type and row vars
PTR-VARIABLE NLINEAR-P  \ a type var binds only a type a cast's stored position may name
PTR-VARIABLE TVP-P      \ a bound type var was bound from a provided side (TV-BIND)
PTR-VARIABLE QCON-IDS-P   PTR-VARIABLE QCON-KINDS-P
PTR-VARIABLE QCON-RIDS-P  PTR-VARIABLE QCON-NLIN-P
\ A var E-I-TV minted: its record's offset + 1 (0 for none) and its id there.
PTR-VARIABLE TVO-P  PTR-VARIABLE TVI-P
\ A var's letter, the one its signature or stored effect names it by; 0 for none.
PTR-VARIABLE TVS-P
\ The letter E-LET-PLAN gives a var of the effect being stored, plus one; 0 for none.
PTR-VARIABLE EC-LET-P

: TV-BYTES ( n -- n ) TV-PLANES * cells ;
: TV-PLANE ( ^a n n -- ^a ) {: base:^ cap:n plane:n :}
   base plane cap * cells + ;

: TV-UNMAP-RC ( ^a n -- n ) {: base:^ cap:n :}
   cap 0= IF 0 EXIT THEN
   base cap TV-BYTES munmap ;

: TV-COPY-AT ( n ^a ^a n n -- )
   {: plane:n old:^ next:^ oc:n nc:n :}
   old oc plane TV-PLANE next nc plane TV-PLANE oc ARENA-FRESH-COPY ;

: TV-FILL-AT ( ^n n n n -- ) {: base:^ cap:n plane:n from:n :}
   base cap plane TV-PLANE from cap ARENA-CELLS-UNBOUND ;


: TV-PUBLISH ( ^n n -- )
   {: base:^ cap:n :}
   base cap 0 TV-PLANE TVT-P !       base cap 1 TV-PLANE RVT-P !
   base cap 2 TV-PLANE VRC-TV-P !    base cap 3 TV-PLANE VRC-RV-P !
   base cap 4 TV-PLANE VRI-TV-P !    base cap 5 TV-PLANE VRI-RV-P !
   base cap 6 TV-PLANE EC-TV-P !     base cap 7 TV-PLANE EC-RV-P !
   base cap 8 TV-PLANE EI-TV-P !     base cap 9 TV-PLANE EI-RV-P !
   base cap 10 TV-PLANE TVK-P !
   base cap 11 TV-PLANE NSCOPE-P !
   base cap 12 TV-PLANE QCON-IDS-P !
   base cap 13 TV-PLANE QCON-KINDS-P !
   base cap 14 TV-PLANE QCON-RIDS-P !
   base cap 15 TV-PLANE TVP-P !
   base cap 16 TV-PLANE NLINEAR-P !
   base cap 17 TV-PLANE QCON-NLIN-P !
   base cap 18 TV-PLANE TVO-P !
   base cap 19 TV-PLANE TVI-P !
   base cap 20 TV-PLANE TVS-P !
   base cap 21 TV-PLANE EC-LET-P !
   cap TV-CAP ! ;


: TV-CLEAR ( -- )
   NULL-PTR TVT-P !      NULL-PTR RVT-P !
   NULL-PTR VRC-TV-P !   NULL-PTR VRC-RV-P !
   NULL-PTR VRI-TV-P !   NULL-PTR VRI-RV-P !
   NULL-PTR EC-TV-P !    NULL-PTR EC-RV-P !
   NULL-PTR EI-TV-P !    NULL-PTR EI-RV-P !
   NULL-PTR TVK-P !      NULL-PTR NSCOPE-P !
   NULL-PTR QCON-IDS-P !   NULL-PTR QCON-KINDS-P !
   NULL-PTR QCON-RIDS-P !   NULL-PTR TVP-P !
   NULL-PTR NLINEAR-P !   NULL-PTR QCON-NLIN-P !
   NULL-PTR TVO-P !   NULL-PTR TVI-P !
   NULL-PTR TVS-P !   NULL-PTR EC-LET-P !
   0 TV-CAP ! ;
TV-CLEAR

: TV-GROW-CAP ( n -- n ) {: need:n :}
   need MAXTV-INIT max
   TV-CAP @ TV-MAX-CAP 2 / <= IF TV-CAP @ 2 * max THEN ;

: TV-GROW ( n -- ) {: need:n :}
   need TV-GROW-CAP {: nc:n :}
   TV-CAP @ {: oc:n :}
   nc TV-BYTES ARENA-ALLOC {: next:^ :}
   oc 0 > IF
      0 BEGIN dup TV-PLANES < WHILE
         dup TVT-P @ next oc nc TV-COPY-AT
         1 +
      REPEAT drop
   THEN
   next nc 2 oc TV-FILL-AT    next nc 3 oc TV-FILL-AT
   next nc 4 oc TV-FILL-AT    next nc 5 oc TV-FILL-AT
   next nc 8 oc TV-FILL-AT    next nc 9 oc TV-FILL-AT
   TVT-P @ oc TV-UNMAP-RC 0 <> IF
      next nc TV-UNMAP-RC 0 <> IF
         s" checker: typevar cleanup munmap failed" EXIT-STATUS:SYSTEM die
      THEN
      s" checker: typevar munmap failed" EXIT-STATUS:SYSTEM die
   THEN
   next nc TV-PUBLISH ;

: TV-ENSURE ( n -- ) {: need:n :}
   need TV-CAP @ <= IF EXIT THEN
   need TV-GROW ;

: TV-ENSURE-MAX ( n n -- ) {: tvn:n rvn:n :}
   tvn rvn max TV-ENSURE ;

: TV-READY ( -- ) 1 TV-ENSURE ;
: TVT ( -- ^n ) TV-READY TVT-P @ ;       : RVT ( -- ^n ) TV-READY RVT-P @ ;
: TVK ( -- ^n ) TV-READY TVK-P @ ;
: TVO ( -- ^n ) TV-READY TVO-P @ ;       : TVI ( -- ^n ) TV-READY TVI-P @ ;
: TVS ( -- ^n ) TV-READY TVS-P @ ;       : EC-LET ( -- ^n ) TV-READY EC-LET-P @ ;
: NSCOPE ( -- ^n ) TV-READY NSCOPE-P @ ;
: TVP ( -- ^n ) TV-READY TVP-P @ ;
: QCON-IDS ( -- ^n ) TV-READY QCON-IDS-P @ ;
: QCON-KINDS ( -- ^n ) TV-READY QCON-KINDS-P @ ;
: QCON-RIDS ( -- ^n ) TV-READY QCON-RIDS-P @ ;
: QCON-NLIN ( -- ^n ) TV-READY QCON-NLIN-P @ ;
\ A variable's NSCOPE cell: 0 takes any scope, NS-KEPT none; NS-LEFT is a block part
\ only the run can judge.
-1 constant NS-KEPT
1 constant NS-LEFT
: NSCOPE-OF ( n -- n ) cells NSCOPE + @ ;
: NSCOPE-SET ( n n -- ) {: state:n id:n :} state id cells NSCOPE + ! ;
: NSCOPE@ ( n -- bool ) NSCOPE-OF 0 <> ;
: NSCOPE! ( n -- ) NS-KEPT swap NSCOPE-SET ;
: NLINEAR ( -- ^n ) TV-READY NLINEAR-P @ ;
: NLINEAR@ ( n -- bool ) cells NLINEAR + @ 0 <> ;
: NLINEAR! ( n -- ) -1 swap cells NLINEAR + ! ;
: TV-PROV? ( n -- bool ) cells TVP + @ 0 <> ;
: TV-PROV! ( n bool -- ) IF -1 ELSE 0 THEN swap cells TVP + ARENA-CELL! ;
: VRC-TV ( -- ^n ) TV-READY VRC-TV-P @ ; : VRC-RV ( -- ^n ) TV-READY VRC-RV-P @ ;
: VRI-TV ( -- ^n ) TV-READY VRI-TV-P @ ; : VRI-RV ( -- ^n ) TV-READY VRI-RV-P @ ;
: EC-TV ( -- ^n ) TV-READY EC-TV-P @ ;   : EC-RV ( -- ^n ) TV-READY EC-RV-P @ ;
: EI-TV ( -- ^n ) TV-READY EI-TV-P @ ;   : EI-RV ( -- ^n ) TV-READY EI-RV-P @ ;

0 constant TVK-ANY
1 constant TVK-RAW
2 constant RVK-QUOT  \ implicit callback tail: fixed window when compared as a value
3 constant RVK-INFERRED  \ literal tail: fresh per call, extensible to a declared window
\ The two BASE-ADDRESS pointees: a pointer that is not the address of anything.
\
\ TVK-NULL is `NULL-PTR`. Fenced in value position, permissive inside a pointee:
\ `^thing NULL-PTR =`, `NULL-PTR X !` and `NULL-PTR 0=` each bind the pointee
\ inside a `^`, and the null is the one address all of them mean literally.
\ Nothing read through it is a nominal identity or an address.
\
\ TVK-DBASE is `data-base`, the start of the running task's DATA region, fenced
\ at every pointee depth: a cell reached from DATA holds a plain value at any
\ depth.
4 constant TVK-NULL
5 constant TVK-DBASE
\ TVK-OFF: provenance of a pointer stepped by an offset, not a fence: a stepped
\ null is a computed address, and a stepped pointer addresses no whole value.
6 constant TVK-OFF
7 constant TVK-SCOPE   \ a non-value scope parameter, never an allocation identity
8 constant TVK-REGION  \ a rigid allocation domain, never a value or scope
9 constant TVK-CELL    \ a declared or fetched physical cell; cannot later become wide
\ TVK-BASE-ONLY is a pattern, not a fence: the base operand of a pointer-distance
\ row. It binds only the pointee of a base address (BASE-KIND?) and rejects
\ every other term, so that row matches
\ `X NULL-PTR -` without equating X's pointee with the null's: a distance reads
\ no storage. It never outlives its row: RAW-BLOCK? either binds it into the
\ base address's class or raises it to that class's kind, and TRY-EFF fails the
\ row when it did neither.
10 constant TVK-BASE-ONLY
global
\ TVK-STORED: any stored type, a wide record included, for a declared variable
\ in stored positions only, and for `byte-view`'s pointee; a one-cell use meets
\ it away, a step makes it ANY.
11 constant TVK-STORED
private
\ TVK-ADDR: the pointee of a row that reads, writes and sizes nothing through
\ the pointer, so any type, any family included; an inferred signature keeps it.
12 constant TVK-ADDR
\ TVK-MOVED: a var moved at one cell, a signed word's or a call's copy of one:
\ it takes a one-cell layout value; any other use makes it TVK-CELL.
13 constant TVK-MOVED
\ TVK-UNSIZED: an open input's var the body only moves, its width open: it
\ takes the whole value the body or the literal's consumer names.
14 constant TVK-UNSIZED
: TVK@ ( n -- n ) cells TVK + @ ;
: TVK! ( n n -- ) cells TVK + ! ;
: TVO@ ( n -- n ) cells TVO + @ ;
: TVO! ( n n -- ) cells TVO + ! ;
: TVI@ ( n -- n ) cells TVI + @ ;
: TVI! ( n n -- ) cells TVI + ARENA-CELL! ;
: TVS@ ( n -- n ) cells TVS + @ ;
: TVS! ( n n -- ) cells TVS + ! ;
: TVK-RAW? ( n -- bool ) TVK@ TVK-RAW = ;
: BASE-KIND? ( n -- bool )
   dup TVK-NULL = swap TVK-DBASE = or ;
: ANY-KIND? ( n -- bool )
   dup TVK-ANY = over TVK-STORED = or swap TVK-ADDR = or ;
\ Permanent (untrailed) marks for build-time contexts (prim and signature build,
\ freshening); unification uses the trailed TVK-RAISE-TO.
: TVK-RAW! ( n -- ) TVK-RAW swap cells TVK + ! ;
: TVK-NULL! ( n -- ) TVK-NULL swap cells TVK + ! ;
: TVK-DBASE! ( n -- ) TVK-DBASE swap cells TVK + ! ;
: TVK-OFF! ( n -- ) TVK-OFF swap cells TVK + ! ;
: TVK-SCOPE! ( n -- ) TVK-SCOPE swap cells TVK + ! ;
: TVK-REGION! ( n -- ) TVK-REGION swap cells TVK + ! ;
: TVK-CELL! ( n -- ) TVK-CELL swap cells TVK + ! ;
: TVK-BASE-ONLY! ( n -- ) TVK-BASE-ONLY swap cells TVK + ! ;
: TVK-STORED! ( n -- ) TVK-STORED swap cells TVK + ! ;
: TVK-ADDR! ( n -- ) TVK-ADDR swap cells TVK + ! ;
: TVK-MOVED! ( n -- ) TVK-MOVED swap cells TVK + ! ;
: MOVE-KIND? ( n -- bool ) dup TVK-MOVED = swap TVK-UNSIZED = or ;
\ The kind an effect stores: an UNSIZED var nothing named is one cell.
: PUBLISH-KIND ( n -- n ) dup TVK-UNSIZED = IF drop TVK-MOVED THEN ;

\ The fence lattice: ADDR < STORED < ANY < CELL < NULL < DBASE < RAW. A meet
\ keeps the stricter kind. Row kinds are not on this lattice and rank 0 (a row
\ var never meets a type var). UNSIZED meets UNSIZED as itself, the two move
\ kinds meet as MOVED, and either meets any other kind as CELL.
: TVK-RANK ( n -- n )
   dup TVK-RAW = IF drop 4 EXIT THEN
   dup TVK-DBASE = IF drop 3 EXIT THEN
   dup TVK-NULL = IF drop 2 EXIT THEN
   dup TVK-STORED = IF drop -1 EXIT THEN
   dup TVK-ADDR = IF drop -2 EXIT THEN
   dup TVK-CELL = swap MOVE-KIND? or IF 1 EXIT THEN
   0 ;
: MOVED>CELL ( n -- n ) dup MOVE-KIND? IF drop TVK-CELL THEN ;
: TVK-MEET ( n n -- n ) {: m1:n m2:n :}
   m1 TVK-UNSIZED = m2 TVK-UNSIZED = and IF TVK-UNSIZED EXIT THEN
   m1 MOVE-KIND? m2 MOVE-KIND? and IF TVK-MOVED EXIT THEN
   m1 MOVED>CELL m2 MOVED>CELL {: k1:n k2:n :}
   k1 TVK-SCOPE = k2 TVK-SCOPE = or IF TVK-SCOPE EXIT THEN
   k1 TVK-REGION = k2 TVK-REGION = or IF TVK-REGION EXIT THEN
   k1 TVK-OFF = k2 TVK-RANK 0 < and  k2 TVK-OFF = k1 TVK-RANK 0 < and  or IF
      TVK-ANY EXIT
   THEN
   k1 TVK-OFF = IF k2 TVK-NULL = IF TVK-DBASE ELSE k2 THEN EXIT THEN
   k2 TVK-OFF = IF k1 TVK-NULL = IF TVK-DBASE ELSE k1 THEN EXIT THEN
   k1 TVK-RANK k2 TVK-RANK >= IF k1 ELSE k2 THEN ;

: TAG TAG-MASK and ;

: PAY TAG-SHIFT rshift ;

: MK-CON TAG-SHIFT lshift ;

: MK-VAR TAG-SHIFT lshift T-VAR or ;

: MK-ROW TAG-SHIFT lshift S-ROW or ;


: RVK-QUOT? ( n -- bool ) TVK@ RVK-QUOT = ;


: RVK-QUOT! ( n -- ) RVK-QUOT swap cells TVK + ! ;

: RVK-INFERRED! ( n -- ) RVK-INFERRED swap cells TVK + ! ;

: RVK-IMPLICIT? ( n -- bool )
   dup RVK-QUOT? swap TVK@ RVK-INFERRED = or ;

: MK-QROW ( n -- n ) dup RVK-QUOT! MK-ROW ;

\ The facts tag of a kind, empty for one the type syntax decides: TVK-ANY,
\ TVK-SCOPE, TVK-REGION.
: KIND>TAG$ ( n -- str ) {: kind:n :}
   kind TVK-RAW = IF s" raw" EXIT THEN
   kind RVK-QUOT = IF s" quot" EXIT THEN
   kind RVK-INFERRED = IF s" inferred" EXIT THEN
   kind TVK-NULL = IF s" null" EXIT THEN
   kind TVK-DBASE = IF s" dbase" EXIT THEN
   kind TVK-OFF = IF s" offset" EXIT THEN
   kind TVK-CELL = IF s" cell" EXIT THEN
   kind TVK-BASE-ONLY = IF s" base-only" EXIT THEN
   kind TVK-STORED = IF s" stored" EXIT THEN
   kind TVK-ADDR = IF s" addr" EXIT THEN
   kind TVK-MOVED = IF s" moved" EXIT THEN
   s" " ;

: TAG>KIND ( str -- n ) {: s:str :}
   s STR:LEN 0 = IF TVK-ANY EXIT THEN
   TVK-MOVED 1 + 1 ?do
      i KIND>TAG$ s STR:= IF i unloop EXIT THEN
   loop
   TVK-ANY ;

1024 constant MAXPTR-INIT
SCRATCH{
variable PTRN   PTR-VARIABLE PTRA-P   variable PTR-CAP
}SCRATCH
: PTRA ( -- ^n ) PTRA-P @ ;

: PTR-ENSURE ( n -- ) {: need:n :}
   need PTR-CAP @ <= IF exit THEN
   need PTR-CAP @ 2 * max MAXPTR-INIT max {: nc:n :}
   PTRA-P @ PTR-CAP @ cells nc cells SR-GROW PTRA-P !
   nc PTR-CAP ! ;

: MK-PTR ( n -- n )
   PTRN @ 1 + PTR-ENSURE
   PTRN @ cells PTRA + !
   PTRN @ TAG-SHIFT lshift T-PTR or
   PTRN @ 1 + PTRN ! ;

: PTR>INNER PAY cells PTRA + @ ;

\ --- stale terms: the wrapper a caught throw leaves behind ---------------------
\ `stale<t>` types a cell that sat in a caught quotation's window and that some
\ throw path of that body may have overwritten: `catch` restores stack depth,
\ never contents. It wraps its old type as T-PTR wraps a pointee, so a
\ diagnostic can name the lost type. Its arena is per-definition scratch like
\ PTRA: counter reset in NEW, height saved and restored by a prim-overload
\ trial.
\ A stale row (MK-STALE-ROW) wraps a caught window's open tail; STLC holds the
\ catch whose success arm gives it back, 0 for a stale cell.
1024 constant MAXSTALE-INIT
SCRATCH{
variable STLN   PTR-VARIABLE STLA-P   PTR-VARIABLE STLC-P   variable STL-CAP
}SCRATCH
: STLA ( -- ^n ) STLA-P @ ;
: STLC ( -- ^n ) STLC-P @ ;

: STL-ENSURE ( n -- ) {: need:n :}
   need STL-CAP @ <= IF exit THEN
   need STL-CAP @ 2 * max MAXSTALE-INIT max {: nc:n :}
   STLA-P @ STL-CAP @ cells nc cells SR-GROW STLA-P !
   STLC-P @ STL-CAP @ cells nc cells SR-GROW STLC-P !
   nc STL-CAP ! ;

: STALE>INNER ( n -- n ) PAY cells STLA + @ ;
: STALE-ROW? ( n -- bool )
   dup TAG T-STALE <> IF drop 0 0= 0= EXIT THEN
   PAY cells STLC + @ 0 <> ;
: STALE-ROW-CATCH ( n -- n ) PAY cells STLC + @ ;

\ The one stale term the interpret row gives every cell beneath the cells it
\ knows (TOP-ROW-PAD), minted per top-level load (CHECKER-TOP-LOAD) and marked in
\ the saved row (EN-STALE EN.B), so a read of such a cell is named apart from a
\ cell `catch` left stale (STALE-WHY).
variable TOP-UNKNOWN

global
\ Why the check left a stretch or definition to the run, each with its own
\ message and help; 0 is no cause recorded.
1 constant DW-PARSER         \ a top-level word or primitive that parses with no `parses:` row
2 constant DW-DEFER          \ a top-level call of a deferred word
3 constant DW-PARSES         \ a top-level word whose `parses:` row bounds what it reads
4 constant DW-RENDERER       \ a renderer whose text no `generates:` row or group declares
5 constant DW-CATCH          \ a catch of a quotation only the run can tell throws
6 constant DW-TYPE           \ a type that may arrive with rendered text
7 constant DW-RENDERED       \ a word whose meaning rendered source may change
8 constant DW-ROOTS          \ a top-level call that may move the source root
9 constant DW-COUNT          \ a buffer byte count naming a constant only the run defines
10 constant DW-QUOT          \ a quotation only the run can judge: whether it is kept, or what it does
11 constant DW-TAKES         \ a type only the run can tell a word takes
12 constant DW-ZERO          \ a literal 0 only the run can tell a word divides by or throws
13 constant DW-MAYDIE        \ a token after a call only the run can tell returns
private
14 constant DW-MAYJOIN       \ a join or end of a path on which only the run can tell a call returns

\ Unification trail: one entry (id << 4 | tag) per binding, compression link, provenance,
\ kind or scope raise, run record or left call.
4096 constant TRAIL-INIT
SCRATCH{
PTR-VARIABLE TRAIL-P   variable TRAIL-CAP   variable TRAIL-N
PTR-VARIABLE TRAIL-OLD-P   \ by trail index: the value a kind, scope, link or provenance entry replaced
variable TRAIL-PIN   \ trail height + 1 where the rejection's rows were pinned (ROWS-PIN), 0 none
variable LEFT-CALL   \ 1 + the start of the first token only the run can judge, 0 none
variable LEFT-END    \ that token's end
variable LEFT-WHY    \ its DW- code
PTR-VARIABLE LEFT-NAME-A  variable LEFT-NAME-U   \ the call it names, empty for none
PTR-VARIABLE MAY-CALL-A  variable MAY-CALL-U     \ the call that made the path PATH-MAY
variable TAKES-LEFT  \ -1 once a token is left for DW-TAKES, though LEFT-CALL holds an earlier one
}SCRATCH
: TRAIL ( -- ^n ) TRAIL-P @ ;
: TRAIL-OLD ( -- ^n ) TRAIL-OLD-P @ ;
: TRAIL-RESET ( -- ) 0 TRAIL-N !  0 TRAIL-PIN ! ;
: TRAIL-ENSURE ( n -- ) {: need:n :}
   need TRAIL-CAP @ <= IF exit THEN
   need TRAIL-CAP @ 2 * max TRAIL-INIT max {: nc:n :}
   TRAIL-P @ TRAIL-CAP @ cells nc cells SR-GROW TRAIL-P !
   TRAIL-OLD-P @ TRAIL-CAP @ cells nc cells SR-GROW TRAIL-OLD-P !
   nc TRAIL-CAP ! ;


\ Tags: 0 TVT, 1 RVT, 2 kind, 3 NLINEAR, 4 run record (TRAIL-RAN), 5 a run's
\ first record, 6 LEFT-CALL, 8 NSCOPE, 12 TVT link, 13 RVT link, 14 TVP.
: TRAIL-PUSH ( n n -- )
   {: id:n tag:n :}
   TRAIL-N @ 1 + TRAIL-ENSURE
   id 16 * tag +  TRAIL-N @ cells TRAIL + !
   TRAIL-N @ 1 + TRAIL-N ! ;


: TRAIL-LINK ( n n n -- )
   {: old:n id:n tag:n :}
   id tag TRAIL-PUSH
   old  TRAIL-N @ 1 - cells TRAIL-OLD + ! ;

\ Quotation term q was run or handed on at a copy of its tail var id.
: TRAIL-RAN ( n n -- ) 4 TRAIL-LINK ;

\ Retags the first run record at or above trail index mark as its run's first.
: TRAIL-RAN-FIRST ( n -- )
   {: mark:n :}
   TRAIL-N @ mark ?do
      i cells TRAIL + {: e:^ :}
      e @ 15 and 4 = IF  e @ 1 + e !  unloop EXIT  THEN
   loop ;


: TRAIL-SLOT ( n -- ^n )
   {: e:n :}
   e 15 and {: tag:n :}   e 4 rshift cells {: off:n :}
   tag 0=  tag 12 = or IF TVT off + EXIT THEN
   tag 1 =  tag 13 = or IF RVT off + EXIT THEN
   tag 8 = IF NSCOPE off + EXIT THEN
   tag 6 = IF LEFT-CALL EXIT THEN
   tag 3 = IF NLINEAR off + EXIT THEN
   tag 14 = IF TVP off + EXIT THEN
   TVK off + ;


\ Restores a raise's old kind, not ANY, so fences survive; a run record has no
\ slot to restore.
: TRAIL-UNDO ( n -- )
   {: i:n :}
   i cells TRAIL + @ {: e:n :}
   e 15 and {: tag:n :}
   tag 4 =  tag 5 = or IF EXIT THEN
   tag 2 =  tag 8 = or  tag 12 = or  tag 13 = or  tag 14 = or IF
      i cells TRAIL-OLD + @  e TRAIL-SLOT !  EXIT
   THEN
   0 e TRAIL-SLOT ! ;


: TRAIL-UNWIND ( n -- ) {: mark:n :}
   TRAIL-PIN @ mark 1 + > IF mark 1 + TRAIL-PIN ! THEN
   BEGIN TRAIL-N @ mark > WHILE
      TRAIL-N @ 1 - TRAIL-N !
      TRAIL-N @ TRAIL-UNDO
   REPEAT ;


SCRATCH{
PTR-VARIABLE PIN-SAVE-P   variable PIN-SAVE-CAP   variable PIN-TOP
}SCRATCH
: PIN-SAVE ( -- ^n ) PIN-SAVE-P @ ;
: PIN-SAVE-ENSURE ( n -- ) {: need:n :}
   need PIN-SAVE-CAP @ <= IF EXIT THEN
   need PIN-SAVE-CAP @ 2 * max TRAIL-INIT max {: nc:n :}
   PIN-SAVE-P @ PIN-SAVE-CAP @ cells nc cells SR-GROW PIN-SAVE-P !
   nc PIN-SAVE-CAP ! ;

: ROWS-PIN ( -- ) TRAIL-N @ 1 + TRAIL-PIN ! ;

\ A view of the bindings before trail index mark: undo the entries at or above
\ it, saving their slots; ;AT-MARK drops the view's entries and puts them back.
: AT-MARK ( n -- )
   {: mark:n :}
   TRAIL-N @ PIN-TOP !
   PIN-TOP @ mark - PIN-SAVE-ENSURE
   PIN-TOP @ BEGIN dup mark > WHILE
      1 -
      dup cells TRAIL + @ {: e:n :}
      e TRAIL-SLOT @  over mark - cells PIN-SAVE + !
      dup TRAIL-UNDO
   REPEAT drop ;

: ;AT-MARK ( n -- )
   {: mark:n :}
   PIN-TOP @ TRAIL-UNWIND
   mark BEGIN dup PIN-TOP @ < WHILE
      dup mark - cells PIN-SAVE + @  over cells TRAIL + @ TRAIL-SLOT !
      1 +
   REPEAT drop ;

: AT-PIN ( -- ) TRAIL-PIN @ 0= IF EXIT THEN  TRAIL-PIN @ 1 - AT-MARK ;
: ;AT-PIN ( -- ) TRAIL-PIN @ 0= IF EXIT THEN  TRAIL-PIN @ 1 - ;AT-MARK ;

: TVK-RAISE-TO ( n n -- ) {: id:n kind:n :}
   id TVK@ kind TVK-MEET
   dup id TVK@ = IF drop EXIT THEN
   id TVK@  id 2 TRAIL-LINK
   id cells TVK + ! ;

\ Sets var id's kind, trailed, even below its meet.
: TVK-LOWER-TO ( n n -- ) {: id:n kind:n :}
   id TVK@ kind = IF EXIT THEN
   id TVK@  id 2 TRAIL-LINK
   kind id cells TVK + ! ;

: NSCOPE-RAISE-TO ( n n -- ) {: id:n state:n :}
   id NSCOPE-OF {: old:n :}
   old NS-KEPT =  old state = or IF EXIT THEN
   old id 8 TRAIL-LINK
   state id NSCOPE-SET ;
: NSCOPE-RAISE ( n -- ) NS-KEPT NSCOPE-RAISE-TO ;

: NLINEAR-RAISE ( n -- )
   dup NLINEAR@ IF drop EXIT THEN
   dup 3 TRAIL-PUSH NLINEAR! ;

\ --- linear/affine kind discipline ---------------------------------------------
variable LIN-NDECL   0 LIN-NDECL !     \ count of declared DEFLINEAR types (in scope)

\ Set while the program's types wordlist may hold an entry the family registry or
\ the type table lacks: a program starts with its entries unread.
variable ENTRIES-PENDING   -1 ENTRIES-PENDING !

: LIN-ANY? ( -- bool ) LIN-NDECL @ 0 <> ENTRIES-PENDING @ 0 <> or ;

\ Taint list: canonical var ids duplicated/dropped while still polymorphic. Only
\ appended on a COMMITTED step (LIN-EFF-PASS runs at OK true), so no failed prim
\ trial ever taints a rolled-back id. Reset per definition (NEW).
4096 constant LTNT-INIT
SCRATCH{
PTR-VARIABLE LTNT-P   variable LTNT-CAP   variable LTNT-N
}SCRATCH
: LTNT ( -- ^n ) LTNT-P @ ;
: LIN-TAINT-RESET ( -- ) 0 LTNT-N ! ;
: LTNT-ENSURE ( n -- ) {: need:n :}
   need LTNT-CAP @ <= IF exit THEN
   need LTNT-CAP @ 2 * max LTNT-INIT max {: nc:n :}
   LTNT-P @ LTNT-CAP @ cells nc cells SR-GROW LTNT-P !
   nc LTNT-CAP ! ;
: LIN-TAINT ( n -- )
   LTNT-N @ 1 + LTNT-ENSURE
   LTNT-N @ cells LTNT + !
   LTNT-N @ 1 + LTNT-N ! ;

\ TRIAL-DEPTH counts open trials, HOLD-N open QUOT-PAIR comparisons.
variable TRIAL-DEPTH   0 TRIAL-DEPTH !
SCRATCH{
variable HOLD-N
}SCRATCH
\ Cost only: every compression store is trailed, but the unwind that ends a failed
\ trial or rejected comparison undoes it, so compression waits until both close.
: COMPRESS? ( -- bool ) TRIAL-DEPTH @ HOLD-N @ or 0= ;
variable TCMP                            \ path-compression walk cursor

\ Only storage uses the +1 encoding. Logical terms (including term zero) and
\ UNBOUND stay unchanged in unification and persisted effect records.
: TV@ cells TVT + @ 1- ;

: RV@ cells RVT + @ 1- ;
256 constant MAXQE-INIT
SCRATCH{
variable QEN
PTR-VARIABLE QEA-P   PTR-VARIABLE QXDA-P   PTR-VARIABLE QXRA-P
PTR-VARIABLE QXBA-P   PTR-VARIABLE QXFA-P
variable QE-CAP
}SCRATCH
: QEA ( -- ^n ) QEA-P @ ;
: QXDA ( -- ^n ) QXDA-P @ ;   : QXRA ( -- ^n ) QXRA-P @ ;
\ QXBA: each quotation's block part, a type variable whose NSCOPE cell says whether it
\ may read locals; bound to a T-SCOPE term, it reads that block's.
: QXBA ( -- ^n ) QXBA-P @ ;
\ QXFA: what running each quotation adds to its runner's facts (a literal's body's, `['] W`'s W's,
\ else its type's), CTL-THROW if it may throw; unified terms share them unless one keeps the other.
: QXFA ( -- ^n ) QXFA-P @ ;

: QE-ENSURE ( n -- ) {: need:n :}
   need QE-CAP @ <= IF exit THEN
   need QE-CAP @ 2 * max MAXQE-INIT max {: nc:n :}
   QEA-P @ QE-CAP @ 32 * nc 32 * SR-GROW QEA-P !
   QXDA-P @ QE-CAP @ cells nc cells SR-GROW QXDA-P !
   QXRA-P @ QE-CAP @ cells nc cells SR-GROW QXRA-P !
   QXBA-P @ QE-CAP @ cells nc cells SR-GROW QXBA-P !
   QXFA-P @ QE-CAP @ cells nc cells SR-GROW QXFA-P !
   nc QE-CAP ! ;

variable FV   0 FV !   \ the next var id FRESH hands out


: FRESH ( -- n )
   FV @ 1 + TV-ENSURE
   FV @ dup 1 + FV ! ;

\ Control-effect flags are append-only and later-wins. CTL-DEAD: a call has no
\ normal continuation. CTL-THROW: a call may reach a catchable throw edge.
1 constant CTL-DEAD
2 constant CTL-THROW
4 constant CTL-BARRIER
\ CTL-OPAQUE: a call may run a body the check deferred, which the load reads.
1 61 lshift constant CTL-OPAQUE
\ CTL-MAYDEAD: a call may have no normal continuation, which only the load can tell.
1 62 lshift constant CTL-MAYDEAD
global
\ CTL-RENDERS means a call may define words, or open, add to or close a
\ definition, at run time that no source text spells.
$80 constant CTL-RENDERS
private
\ CTL-PARSES means a call may read the source after it, so which tokens it takes
\ cannot be known without running it.
CHECKER-OWNER-ABI:BINDING-PARSES constant CTL-PARSES
global
\ CTL-CREATES means a call may define the name it reads. Unlike rendered text it
\ defines exactly that name.
$4000 constant CTL-CREATES
\ A call may register a nominal type without rendering source. The flag grants
\ no registration authority to checked code.
$8000 constant CTL-NOMINAL
private
\ CTL-ROOTS means a call may move the source root, so which files later requires
\ load cannot be known without running it.
CHECKER-OWNER-ABI:BINDING-ROOTS constant CTL-ROOTS
CTL-RENDERS CTL-PARSES or CTL-CREATES or CTL-NOMINAL or CTL-ROOTS or CTL-OPAQUE or constant CTL-INHERITED
\ The facts a quotation type may state after its outputs.
CTL-RENDERS CTL-PARSES or CTL-CREATES or CTL-NOMINAL or CTL-ROOTS or constant CTL-STATABLE

\ A term and its block variable are made together: a trial's rollback restores
\ FV and QEN together (TRIAL-REST).
: MK-QUOT {: din dout rin rout :}
   QEN @ 1 + QE-ENSURE
   QEN @ 32 * QEA + {: a :}
   din a !  dout a 8 + !  rin a 16 + !  rout a 24 + !
   0 QEN @ cells QXDA + !
   0 QEN @ cells QXRA + !
   CTL-THROW QEN @ cells QXFA + !
   FRESH MK-VAR QEN @ cells QXBA + !
   QEN @ TAG-SHIFT lshift T-QUOT or  QEN @ 1 + QEN ! ;
\ A scheme owns one quotation term. Bound scope variables use lexical depth,
\ so two independently parsed schemes have the same shape under alpha-renaming.
0 constant BIND-SCOPE
1 constant BIND-REGION
2 constant BIND-CHILD
: MK-FORALL-IN ( n n n n -- n ) {: parent:n second:n domain:n body:n :}
   QEN @ 1 + QE-ENSURE
   body QEN @ 32 * QEA + !
   parent QEN @ 32 * QEA + 8 + !
   second QEN @ 32 * QEA + 16 + !
   domain QEN @ 32 * QEA + 24 + !
   QEN @ TAG-SHIFT lshift T-FORALL or  QEN @ 1 + QEN ! ;
: F>BODY ( n -- n ) PAY 32 * QEA + @ ;
: F>PARENT ( n -- n ) PAY 32 * QEA + 8 + @ ;
: F>SECOND ( n -- n ) PAY 32 * QEA + 16 + @ ;
: F>DOMAIN ( n -- n ) PAY 32 * QEA + 24 + @ ;
$10000 constant BVAR-REGION-BIT
: MK-BVAR ( n -- n ) TAG-SHIFT lshift T-BVAR or ;
: MK-BVAR-DOMAIN ( n n -- n )
   BIND-REGION = IF BVAR-REGION-BIT or THEN MK-BVAR ;
: B>DEPTH ( n -- n ) PAY BVAR-REGION-BIT invert and ;
: B>DOMAIN ( n -- n ) PAY BVAR-REGION-BIT and 0= IF BIND-SCOPE EXIT THEN BIND-REGION ;
: MK-SCOPE ( n -- n ) TAG-SHIFT lshift T-SCOPE or ;
: Q>DIN  PAY 32 * QEA + @ ;
: Q>DOUT PAY 32 * QEA + 8 + @ ;
: Q>RIN  PAY 32 * QEA + 16 + @ ;
: Q>ROUT PAY 32 * QEA + 24 + @ ;
: Q>BLOCK ( n -- n ) PAY cells QXBA + @ ;
: Q-BLOCK! ( n n -- ) PAY cells QXBA + ! ;
: Q>FACTS ( n -- n ) PAY cells QXFA + @ ;
: Q-FACTS! ( n n -- ) PAY cells QXFA + ! ;
SCRATCH{
\ The CTL-INHERITED facts of what the body calls or runs, sticky per body; an open
\ literal's body has its own.
variable INHSET
}SCRATCH
\ Running a quotation charges the runner with its facts.
: INH-CHARGE ( n -- ) Q>FACTS CTL-INHERITED and INHSET @ or INHSET ! ;

\ A slot holds the window's intact mask (THROW-EDGE) tagged XMASK-MARK, a zero
\ mask as 0; no row term carries T-QUOT's tag, so any other field reads as 0.
T-QUOT constant XMASK-MARK
: XMASK ( n -- n ) TAG-SHIFT lshift XMASK-MARK or ;
: XMASK> ( n -- n ) dup TAG XMASK-MARK = IF PAY ELSE drop 0 THEN ;

: Q>XDFIELD ( n -- n ) PAY cells QXDA + @ ;   \ the slots verbatim, for the copies
: Q>XRFIELD ( n -- n ) PAY cells QXRA + @ ;
: Q>XDMASK ( n -- n ) Q>XDFIELD XMASK> ;      \ window cells every throw path left intact
: Q>XRMASK ( n -- n ) Q>XRFIELD XMASK> ;
: Q-FLAG>N ( bool -- n ) IF -1 ELSE 0 THEN ;
: QX! ( n n n -- ) {: q:n xd:n xr:n :}
   xd XMASK> 0 = IF 0 ELSE xd THEN q PAY cells QXDA + !
   xr XMASK> 0 = IF 0 ELSE xr THEN q PAY cells QXRA + ! ;

512 constant MAXATOM-INIT
\ An atom or param term owns its name: MK-ATOM-K and MK-PARAM copy the bytes
\ into the TERM-NAMES pool, and the name columns hold their offset there, so
\ the store a term was named from (USIGS, TOP-READ, VREC, source text) may grow
\ and abandon its old bytes. The pool is pointer-free, so a grow is a plain
\ copy, and it resets in NEW alongside ATOMN and PARAMN.
1024 constant TERM-NAME-INIT
create ATOMA-BOOT MAXATOM-INIT cells allot
create ATOMU-BOOT MAXATOM-INIT cells allot
create ATOMK-BOOT MAXATOM-INIT cells allot
SCRATCH{
variable ATOMN
PTR-VARIABLE TERM-NAME-P   variable TERM-NAME-N   variable TERM-NAME-CAP
}SCRATCH
variable RIGID-N
variable RGN-N   variable EXT-N   variable GEN-N
variable RGN-MARK   \ the first region id a definition body mints (SIG-INPUT-FRESH)
variable FB-N       \ fresh-name keys below FB-N may be body-supplied (SIG-BODY-FRESH)
\ One row per fresh-name key: the body's variable, 0 if none, and one atom
\ spelling the name.
SCRATCH{
PTR-VARIABLE FB-P   variable FB-CAP
}SCRATCH
2 constant FB-ROW
: FB-VAR ( n -- ^n ) FB-ROW * cells FB-P @ + ;
: FB-NAME ( n -- ^n ) FB-ROW * 1 + cells FB-P @ + ;
variable SCOPE-N   1 SCOPE-N !
256 constant SCOPE-PARENT-INIT
create SCOPE-PARENT-BOOT SCOPE-PARENT-INIT cells allot
PERSISTED-PTR-VARIABLE SCOPE-PARENT-P
create SCOPE-SECOND-BOOT SCOPE-PARENT-INIT cells allot
PERSISTED-PTR-VARIABLE SCOPE-SECOND-P
variable SCOPE-PARENT-CAP
SCOPE-PARENT-BOOT SCOPE-PARENT-P !  SCOPE-PARENT-INIT SCOPE-PARENT-CAP !
SCOPE-SECOND-BOOT SCOPE-SECOND-P !
: SCOPE-PARENTS ( -- ^n ) SCOPE-PARENT-P @ ;
: SCOPE-SECONDS ( -- ^n ) SCOPE-SECOND-P @ ;
: SCOPE-PARENT-ENSURE ( n -- ) {: need:n :}
   need SCOPE-PARENT-CAP @ <= IF EXIT THEN
   need SCOPE-PARENT-CAP @ 2 * max {: cap:n :}
   SCOPE-PARENT-P @ SCOPE-PARENT-CAP @ cells cap cells ARENA-BYTES-GROW SCOPE-PARENT-P !
   SCOPE-SECOND-P @ SCOPE-PARENT-CAP @ cells cap cells ARENA-BYTES-GROW SCOPE-SECOND-P !
   cap SCOPE-PARENT-CAP ! ;
: SCOPE-PARENT@ ( n -- n ) PAY cells SCOPE-PARENTS + @ ;
: SCOPE-SECOND@ ( n -- n ) PAY cells SCOPE-SECONDS + @ ;
PERSISTED-PTR-VARIABLE ATOMA-P
PERSISTED-PTR-VARIABLE ATOMU-P   PERSISTED-PTR-VARIABLE ATOMK-P   variable ATOM-CAP
ATOMA-BOOT ATOMA-P !   ATOMU-BOOT ATOMU-P !   ATOMK-BOOT ATOMK-P !   MAXATOM-INIT ATOM-CAP !
: ATOMA ( -- ^n ) ATOMA-P @ ;
: ATOMU ( -- ^n ) ATOMU-P @ ;
: ATOMK ( -- ^n ) ATOMK-P @ ;
: ATOM-ENSURE ( n -- ) {: need:n :}
   need ATOM-CAP @ <= IF exit THEN
   need ATOM-CAP @ 2 * max {: nc:n :}
   ATOMA-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMA-P !
   ATOMU-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMU-P !
   ATOMK-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMK-P !
   nc ATOM-CAP ! ;
: ATOMA-FIELD ( n -- ^n )
   cells ATOMA + ;
: TERM-NAMES ( -- ^u8 ) TERM-NAME-P @ ;
\ A source inside the pool stays readable across the grow: SR-GROW keeps the
\ old bytes.
: TERM-NAME+ ( str -- n ) {: s:str :}
   TERM-NAME-N @ s STR:LEN + TERM-NAME-CAP @ > IF
      TERM-NAME-N @ s STR:LEN + TERM-NAME-CAP @ 2 * max TERM-NAME-INIT max {: nc:n :}
      TERM-NAME-P @ TERM-NAME-CAP @ nc SR-GROW TERM-NAME-P !
      nc TERM-NAME-CAP !
   THEN
   s STR:DATA TERM-NAMES TERM-NAME-N @ + s STR:LEN >span ARENA-COPY
   TERM-NAME-N @ dup s STR:LEN + TERM-NAME-N ! ;
: RIGID-RESET ( -- )
   1 RIGID-N !   1 RGN-N !   1 EXT-N !   1 GEN-N !   1 RGN-MARK !   0 FB-N ! ;
\ Shared catch-all domain: fresh-mask-* and every non-domain fresh atom mint
\ here.
: RIGID-FRESH ( -- n )
   RIGID-N @ dup 1+ RIGID-N ! ;
\ Never rewind this counter for speculative unification or a failed definition.
: SCOPE-FRESH ( -- n )
   SCOPE-N @ 1+ SCOPE-PARENT-ENSURE
   0 SCOPE-N @ cells SCOPE-PARENTS + !
   0 SCOPE-N @ cells SCOPE-SECONDS + !
   SCOPE-N @ dup 1+ SCOPE-N ! MK-SCOPE ;
: SCOPE-CHILD-FRESH ( n -- n ) {: parent:n :}
   SCOPE-FRESH dup PAY cells SCOPE-PARENTS + parent swap ! ;
: SCOPE-DOUBLE-FRESH ( n n -- n ) {: parent:n second:n :}
   parent SCOPE-CHILD-FRESH dup PAY cells SCOPE-SECONDS + second swap ! ;
: RGN-FRESH ( -- n )
   RGN-N @ dup 1+ RGN-N ! ;
: EXT-FRESH ( -- n )
   EXT-N @ dup 1+ EXT-N ! ;
: GEN-FRESH ( -- n )
   GEN-N @ dup 1+ GEN-N ! ;
\ A fresh name's domain past its stripped `fresh-` prefix: 1 region, 2 extent,
\ 3 generation, 0 for mask- and any other name (the RIGID-FRESH space).
: RIGID-NAME-DOMAIN ( str -- n ) {: s:str :}
   s STR:LEN 7 >= IF s STR:DATA 7 >str s" region-" STR:= IF 1 EXIT THEN THEN
   s STR:LEN 7 >= IF s STR:DATA 7 >str s" extent-" STR:= IF 2 EXIT THEN THEN
   s STR:LEN 4 >= IF s STR:DATA 4 >str s" gen-"    STR:= IF 3 EXIT THEN THEN
   0 ;
: RIGID-AK-MINT ( str -- n )
   RIGID-NAME-DOMAIN {: d:n :}
   d 1 = IF RGN-FRESH EXIT THEN
   d 2 = IF EXT-FRESH EXIT THEN
   d 3 = IF GEN-FRESH EXIT THEN
   RIGID-FRESH ;
: MK-ATOM-K ( str n -- n ) {: s:str k:n :}
   ATOMN @ 1 + ATOM-ENSURE
   s TERM-NAME+ ATOMN @ ATOMA-FIELD !
   s STR:LEN ATOMN @ cells ATOMU + !
   k ATOMN @ cells ATOMK + !
   ATOMN @ TAG-SHIFT lshift T-ATOM or
   ATOMN @ 1 + ATOMN ! ;
: MK-ATOM ( str -- n )
   0 MK-ATOM-K ;
: ATOM>A ( n -- ^u8 ) TERM-NAMES swap PAY ATOMA-FIELD @ + ;
: ATOM>U ( n -- n ) PAY cells ATOMU + @ ;
: ATOM>K ( n -- n ) PAY cells ATOMK + @ ;

512 constant MAXPARAM-INIT
\ PARGP is the flat per-param arg pool: each param term stores its args as the
\ run [PARAMOFF[p], PARAMOFF[p]+argc), so any arity fits. Cells hold term codes
\ (pointer-free), so a grow is a byte copy; it resets in NEW with PARAMN.
2048 constant PARG-INIT
\ PARAM-SCR is the reentrant parse and replay scratch: it holds the args pushed
\ across all open nesting levels, so its depth is a nesting peak, not an arity.
32 constant PARAM-SCR-INIT
SCRATCH{
variable PARAMN
variable PARAM-SCR-N
PTR-VARIABLE PARAMA-P   \ name offsets in TERM-NAMES
PTR-VARIABLE PARAMU-P   PTR-VARIABLE PARAMC-P
PTR-VARIABLE PARAMFAM-P   \ resolved family-id per param term (identity)
PTR-VARIABLE PARAMOFF-P   \ arg-run start index into the flat PARGP pool
PTR-VARIABLE PARAMHID-P   \ hidden physical-field slot+1 per param term (0 = logical)
PTR-VARIABLE PARAMCPG-P   \ the TWALK-GEN of the E-COPY that last copied each param term
PTR-VARIABLE PARAMCPO-P   \ the node offset that copy answered
variable TWALK-GEN   \ bumped by TWALK-RESET, so the walk stamps need no clearing
PTR-VARIABLE PARAMWG-P   \ the TWALK-GEN of the walk that last passed each param term
PTR-VARIABLE PARAMWC-P   \ the context that walk passed it with
\ A param term's stamp: the term, context and CUR-LIT this UNIFY-GEN paired it
\ with. A repeat is dropped: a drive stops at its first failure, so that passed.
variable UNIFY-GEN
PTR-VARIABLE PARAMUG-P   \ the UNIFY-GEN that last paired each param term
PTR-VARIABLE PARAMUB-P   \ the term it was paired with
PTR-VARIABLE PARAMUC-P   \ the packed context of that pair
PTR-VARIABLE PARAMUL-P   \ the CUR-LIT of that pair
PTR-VARIABLE PARGP-P   variable PARG-N   variable PARG-CAP-V
PTR-VARIABLE PARAM-SCR-P
variable PARAM-CAP     variable PARAM-SCR-CAP-V
}SCRATCH
: PARAMA ( -- ^n ) PARAMA-P @ ;
: PARAMU ( -- ^n ) PARAMU-P @ ;
: PARAMC ( -- ^n ) PARAMC-P @ ;
: PARAMFAM ( -- ^n ) PARAMFAM-P @ ;
: PARAMOFF ( -- ^n ) PARAMOFF-P @ ;
: PARAMHID ( -- ^n ) PARAMHID-P @ ;
: PARAMCPG ( -- ^n ) PARAMCPG-P @ ;
: PARAMCPO ( -- ^n ) PARAMCPO-P @ ;
: PARAMWG ( -- ^n ) PARAMWG-P @ ;
: PARAMWC ( -- ^n ) PARAMWC-P @ ;
: PARAMUG ( -- ^n ) PARAMUG-P @ ;
: PARAMUB ( -- ^n ) PARAMUB-P @ ;
: PARAMUC ( -- ^n ) PARAMUC-P @ ;
: PARAMUL ( -- ^n ) PARAMUL-P @ ;
: PARGP ( -- ^n ) PARGP-P @ ;
: PARG-ENSURE ( n -- ) {: need:n :}
   PARG-N @ need + PARG-CAP-V @ <= IF exit THEN
   PARG-N @ need + PARG-CAP-V @ 2 * max PARG-INIT max {: nc:n :}
   PARGP-P @ PARG-CAP-V @ cells nc cells SR-GROW PARGP-P !
   nc PARG-CAP-V ! ;
: PARAM-SCR ( -- ^n ) PARAM-SCR-P @ ;
: PARAM-SCR-ENSURE ( -- )
   PARAM-SCR-N @ PARAM-SCR-CAP-V @ < IF exit THEN
   PARAM-SCR-N @ 1 + PARAM-SCR-CAP-V @ 2 * max PARAM-SCR-INIT max {: nc:n :}
   PARAM-SCR-P @ PARAM-SCR-CAP-V @ cells nc cells SR-GROW PARAM-SCR-P !
   nc PARAM-SCR-CAP-V ! ;
: PARAM-ENSURE ( n -- ) {: need:n :}
   need PARAM-CAP @ <= IF exit THEN
   need PARAM-CAP @ 2 * max MAXPARAM-INIT max {: nc:n :}
   PARAMA-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMA-P !
   PARAMU-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMU-P !
   PARAMC-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMC-P !
   PARAMFAM-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMFAM-P !
   PARAMOFF-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMOFF-P !
   PARAMHID-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMHID-P !
   PARAMCPG-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMCPG-P !
   PARAMCPO-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMCPO-P !
   PARAMWG-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMWG-P !
   PARAMWC-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMWC-P !
   PARAMUG-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMUG-P !
   PARAMUB-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMUB-P !
   PARAMUC-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMUC-P !
   PARAMUL-P @ PARAM-CAP @ cells nc cells SR-GROW PARAMUL-P !
   nc PARAM-CAP ! ;

\ --- resolved type-family (TFAM) identity for T-PARAM terms. The registry
\ lives in src/core/type-family.f, loaded after checker.f, so its queries are
\ friend hooks. Each gets a registry-not-loaded default here and is rebound by
\ type-family.f at prefix load. The TFAM-CON-LIN, TFAM-MEMBERS, TFAM-LIN-N
\ and TFAM-MAY-LIN hooks have no default: their call sites never run before
\ type-family.f installs them, and an unset one fails closed (DEFER-UNSET).
defer TFAM-RESOLVE-XT ( str str -- n bool nominal )   \ pkg + name -> family id, true | false
defer TFAM-CLAIMED?-XT ( str -- bool nominal )             \ some scope reads the token as a family (any package, either visibility)
defer TFAM-ARITY-XT ( n -- n )                          \ family id -> declared arity
defer TFAM-LAYOUT?-XT ( n -- bool )                     \ family id occupies an ADT layout
defer TFAM-CELL?-XT ( n -- bool )                       \ family id is a scalar cell kind (TK-CELL)
defer TFAM-PKG-XT ( n -- str )                     \ family id -> declaring package
defer REG-EXT-AOT-FAMILY-NAME-XT ( n -- str )      \ canonical persisted family spelling
defer PKG-LIVE-XT ( -- str bool )                  \ authenticated engine open package name
defer TFAM-WIDTH-XT ( n -- n )                           \ declared logical width in stack cells, params-as-cells
defer TFAM-INST-WIDTH-XT ( n -- n )                     \ INSTANTIATED logical width of a resolved layout term, arg-aware
defer TFAM-WIDTH-SLOT-XT ( n n -- bool )                \ family id + arg slot -> the instantiated width READS that slot
defer TFAM-SCOPE-SLOT-XT ( n n -- bool )                \ family id + arg slot -> a scope parameter
defer TFAM-REGION-SLOT-XT ( n n -- bool )               \ family id + arg slot -> a region identity
defer TFAM-TYPE-SLOT-XT ( n n -- bool )                 \ family id + arg slot -> a phantom element type
defer TFAM-STORE-SLOT-XT ( n n -- bool )                \ family id + arg slot -> the argument reaches storage (PARAM-PAIR-SLOT)
defer TFAM-CON-LIN-XT ( n -- bool )                     \ family schemas contain a concrete linear value
defer TFAM-MEMBERS-XT ( n -- n )                        \ layout term -> row of its field and variant payload types, instantiated over its args
defer TFAM-LIN-N-XT ( n -- n )                         \ instantiated owning schema's linear capability count
defer TFAM-MAY-LIN-XT ( n -- bool )                    \ possible ownership in an open schema
defer CTOR-ROW?-XT ( n -- bool )                       \ symbol is a generated constructor row (sum variant, product make/unmake)
variable FIELD-FAM   -1 FIELD-FAM !              \ reserved family-id of the internal `field` ctor
variable LOAN-FIELD-FAM -1 LOAN-FIELD-FAM !
variable C2-READ-FAM   -1 C2-READ-FAM ! \ reserved bounded shared-view family
variable C2-MUT-FAM    -1 C2-MUT-FAM ! \ reserved bounded exclusive-view family
variable C2-INIT-FAM   -1 C2-INIT-FAM ! \ reserved initialized-storage element family
variable C2-ROOT-FAM   -1 C2-ROOT-FAM ! \ reserved region term of the view WITH-MUT lends
variable WIDTH-FAM  -1 WIDTH-FAM !
variable WIDTH-IN-FAM  -1 WIDTH-IN-FAM !
variable EFFECT-TYPE-FAM  -1 EFFECT-TYPE-FAM !
variable C2-RECORDS-FAM -1 C2-RECORDS-FAM ! \ reserved initialized table control
variable C2-STOW-FAM -1 C2-STOW-FAM ! \ package C2-MEM's stow-layout
variable SPAN-FAM -1 SPAN-FAM ! \ package SPAN's span
0 constant STR-FAM          \ `str`, a string as one value: the first family
\ Set while a file whose first line is split-str runs, and what it evaluates:
\ rows a token is checked against read each str as ^u8 n.
variable CHECKER-SPLIT-STR  0 CHECKER-SPLIT-STR !
\ Whether a file's source begins with the line split-str, which marks the file.
: SPLIT-STR-FILE? ( str -- bool ) {: s:str :}
   s STR:LEN 9 < IF 0 0= 0= EXIT THEN
   s STR:DATA 9 >str s" split-str" STR:= 0= IF 0 0= 0= EXIT THEN
   s STR:LEN 9 = IF 0 0= EXIT THEN
   s STR:DATA 9 + c@ 10 = ;

\ The `tile` and `uniform` family ids, captured by type-family.f at
\ registration. A word whose declared effect consumes a `tile` and produces a
\ `uniform` is a block reduction lowered with `bar.sync`, sound only under
\ block-uniform control. 0 means the registry is not loaded: no detection.
variable PTX-TILE-FAM      0 PTX-TILE-FAM !
variable PTX-UNIFORM-FAM   0 PTX-UNIFORM-FAM !
\ cp.async pipeline-slot typestate: the `cpp-committed` and `cpp-ready` family
\ ids, captured with tile and uniform. The WAIT step ( cpp-committed<p> --
\ cpp-ready<p> ) retires the copy group and fences with `bar.sync`; as the only
\ sound way to make a ready slot it is the same block-uniform barrier as the
\ tile->uniform reduction, and meets CTL-BARRIER at the same choke
\ (PTX-BARRIER-ROWS?/BARRIER-CUR?). 0 means no detection.
variable PTX-CPCOMMITTED-FAM   0 PTX-CPCOMMITTED-FAM !
variable PTX-CPREADY-FAM       0 PTX-CPREADY-FAM !
\ OR CTL-BARRIER into a symbol's control flags. A `defer` so
\ E-ADD-EFFECT calls it with a known effect; the default drops the sym until
\ PTX-BARRIER-SET installs.
defer PTX-BARRIER-SET-XT ( n -- )

\ A successful scan used only for native call shapes grants no source authority.
\ Its recovery use stands, as every check's does: the native compiler withholds
\ the definition the scan checked for it.
\ The scope and the late publication hook belong to this checker instance. The
\ private hook is armed after NORETS is available; declaration dispatch still
\ belongs to the retained source owner before that point.
;package
package CHECKER-EFFECT-AUTHORITY
variable ABI-DEPTH
variable RECOVERY-FLOOR
variable RECOVERY-USED
defer PUBLISH-XT ( n bool -- )
: DEFAULT ( -- ) [: 2drop ;] is PUBLISH-XT ;
DEFAULT

: ENFORCED? ( -- bool ) ABI-DEPTH @ 0 = ;
: SCAN ( n [ n -- n ] -- n n )
   1 ABI-DEPTH +! catch {: v rc:n :} -1 ABI-DEPTH +!
   rc 0= IF v ELSE 0 THEN rc ;
: PUBLISH ( n bool -- ) PUBLISH-XT ;

\ A run may borrow failed declarations for diagnostics, never for executable
\ authority. The store's real rewind also moves this floor: all rows it removes
\ are gone, and a replacement row must not inherit an earlier run's tag.
: RECOVERY-START ( n -- ) RECOVERY-FLOOR ! ;
: RECOVERY-REWIND ( n -- ) RECOVERY-FLOOR @ min RECOVERY-FLOOR ! ;
: RECOVERY-NEW? ( n -- bool ) RECOVERY-FLOOR @ >= ;
: RECOVERY-USED? ( -- bool ) RECOVERY-USED @ 0 <> ;
: RECOVERY-USED! ( bool -- ) RECOVERY-USED ! ;
: CERTIFIED? ( -- bool ) ENFORCED? RECOVERY-USED? 0= and ;

;package
package CHECK

global
\ --- checker package scope state, declared here so signature parsing (SIG-FAM?)
\ resolves family tokens through the active package scope.
0 constant CHECKER-PACKAGE-NONE
1 constant CHECKER-PACKAGE-PRIVATE
2 constant CHECKER-PACKAGE-PUBLIC
\ A package's `global` section: its definitions are global words, their bodies
\ in the package's scope.
3 constant CHECKER-PACKAGE-GLOBAL
private

\ The symbol string store: every name the checker keeps, folded, by offset.
\ Keep the boot pool above the self-build's live span.
$60000 constant SYM-STR-INIT
variable SYM-STR-CAP-V   SYM-STR-INIT SYM-STR-CAP-V !
: SYM-STR-CAP ( -- n ) SYM-STR-CAP-V @ ;
create SYM-STR-BOOT SYM-STR-INIT allot
PERSISTED-PTR-VARIABLE SYM-STR-P  SYM-STR-BOOT SYM-STR-P !
variable SYM-STR-U
: SYM-STR ( -- ^u8 ) SYM-STR-P @ ;
0 SYM-STR-U !

\ The open package's folded name: its offset in SYM-STR and its length. Growth
\ moves the store, so a reader makes the address when it reads.
variable CHECKER-PACKAGE-NAME
variable CHECKER-PACKAGE-U
variable CHECKER-PACKAGE-MODE

: CHECKER-PACKAGE-ACTIVE? ( -- bool )
   CHECKER-PACKAGE-MODE @ CHECKER-PACKAGE-NONE <> ;

\ The using depth the replayed source may close down to: the depth it starts at,
\ as for an engine buffer.
;package
package CHECKER-USE
variable SOURCE-FLOOR
0 SOURCE-FLOOR !
;package
package CHECK
EXPORT BOOT:data-base
EXPORT ARENA-PAGES:DATA-OFF

\ Import row storage is shared by the live compiler and the verifier window.
\ Row n holds slot n's folded package name: its offset in SYM-STR, then its
\ length. A savepoint keeps the rows with their count (CK-USE-SAVE).
create CK-USE-NAMES USE-MAX 2 * cells allot
CELL USE-MAX 2 * cells + constant CK-USE-SNAP-BYTES

\ The mirror above records parser state and is rollback-aware. Every check, the
\ verifier window's included, reads the engine's protected package record and
\ WIDs through PKG-LIVE-XT, which names the open package, and the current target
\ through CHECKER-RESOLVE:AUTHORITY; inside the window the checker overlay
\ drives the engine's scope (CHECKER-OVERLAY). The boot provider reads
\ layout.f's fixed DATA offsets; xref.f replaces it with full record validation
\ before user source.
: CK-USE-ENGINE-DEPTH ( -- n )  data-base USE-DEPTH-CELL + @ ;
\ The verifier window's state: none open, open inside the caller's scope (the
\ overlay was open), or owning a scope of its own (check-walk.f's window).
0 constant VERIFY-WINDOW-NONE
1 constant VERIFY-WINDOW-SHARED
2 constant VERIFY-WINDOW-OWNED
variable CHECKER-VERIFY-WINDOW
VERIFY-WINDOW-NONE CHECKER-VERIFY-WINDOW !

: CHECKER-PKG-MIRROR ( -- str bool )
   CHECKER-PACKAGE-MODE @ {: mode:n :}
   mode CHECKER-PACKAGE-PRIVATE <>
   mode CHECKER-PACKAGE-PUBLIC <> and
   mode CHECKER-PACKAGE-GLOBAL <> and IF
      s" " 0 0= 0= EXIT
   THEN
   CHECKER-PACKAGE-U @ 0= IF
      s" " 0 0= 0= EXIT
   THEN
   SYM-STR CHECKER-PACKAGE-NAME @ + CHECKER-PACKAGE-U @ >str 0 0= ;

\ The boot provider names the open package from the mirror: the engine's
\ package cells only say whether one is open.
: CHECKER-PKG-BOOT-LIVE ( -- str bool )
   data-base PKG-REC-CELL + @ {: rec:n :}
   data-base PKG-PUB-CELL + @ {: pub:n :}
   data-base PKG-PRI-CELL + @ {: pri:n :}
   rec 0= pub 0= and pri 0= and IF
      s" " 0 0= EXIT
   THEN
   rec 0= pub 0= or pri 0= or pub pri = or IF
      s" " 0 0= 0= EXIT
   THEN
   CHECKER-PKG-MIRROR ;

: CHECKER-PKG-LIVE-DEFAULT ( -- )
   [: CHECKER-PKG-BOOT-LIVE ;] is PKG-LIVE-XT ;
CHECKER-PKG-LIVE-DEFAULT

\ Given no token, the record stands at the token being read.
: CHECKER-PKG-CONTEXT-REJECT ( -- )
   s" E-PKG-CONTEXT" REJECTION:OPEN
   s" no authenticated package context: the current wordlist is neither the open package's public nor its private one, nor the top level's"
   REJECTION:EMIT-STR
   NULL-PTR 0 >str REJECTION:AT  s" no package context" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define and verify at top level or in a `public`, `private` or `global` section inside `package ... ;package`"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

;package
package CHECKER-RESOLVE
EXPORT BOOT:data-base
EXPORT CHECK:ARENA-ROWS-ENSURE
EXPORT CHECK:CHECKER-PKG-CONTEXT-REJECT
EXPORT CHECK:CK-USE-ENGINE-DEPTH
EXPORT CHECK:PKG-LIVE-XT
\ The open package's name and section, and whether the current wordlist is a
\ definition context: one of its sections, or the global wordlist outside one.
: AUTHORITY ( -- str n bool )
   PKG-LIVE-XT {: s:str ok:bool :}
   ok 0= IF s" " CHECKER-PACKAGE-NONE 0 0= 0= EXIT THEN
   get-current {: cur:n :}
   s STR:LEN 0= IF s" " CHECKER-PACKAGE-NONE cur BOOT:GLOBAL-WL = EXIT THEN
   cur data-base PKG-PUB-CELL + @ = IF s CHECKER-PACKAGE-PUBLIC 0 0= EXIT THEN
   cur data-base PKG-PRI-CELL + @ = IF s CHECKER-PACKAGE-PRIVATE 0 0= EXIT THEN
   cur BOOT:GLOBAL-WL = IF s CHECKER-PACKAGE-GLOBAL 0 0= EXIT THEN
   s" " CHECKER-PACKAGE-NONE 0 0= 0= ;
;package
package CHECK

\ On while a top-level step runs: it applies a body's type, storage and
\ trusted-only rules, takes top-only rows, binds names outside a package context.
variable TOP-STEP

variable WALK-ITEMS   \ the items of the text walked, 0 when it has none

EXPORT CHECKER-RESOLVE:AUTHORITY

\ Outside a package context a top step names no package: every name binds as the
\ engine's top-level find selects it.
: CHECKER-PKG-CONTEXT ( -- str n )
   AUTHORITY IF EXIT THEN
   TOP-STEP @ 0= IF CHECKER-PKG-CONTEXT-REJECT THEN
   drop drop s" " CHECKER-PACKAGE-NONE ;

: CHECKER-AUTH-PACKAGE$ ( -- str )
   CHECKER-PKG-CONTEXT drop ;

: CHECKER-AUTH-PACKAGE-MODE@ ( -- n )
   CHECKER-PKG-CONTEXT >r drop r> ;

: CHECKER-AUTH-PACKAGE-ACTIVE? ( -- bool )
   CHECKER-AUTH-PACKAGE-MODE@ CHECKER-PACKAGE-NONE <> ;

\ The binding horizon of the definition being checked: a record offset + 1, and
\ 0 when every record is visible.
SCRATCH{
variable BIND-HORIZON   0 BIND-HORIZON !
}SCRATCH

\ Whether the definition being checked is a probe: its name is a label, so it
\ latches no horizon even inside a verifier scope.
variable CHK-PROBE   0 CHK-PROBE !

\ The pass floor: the first record the running verifier scope appended, as
\ offset + 1. -1 is a scope that has recorded nothing yet and 0 no scope at all.
variable PASS-FLOOR   0 PASS-FLOOR !
variable VERIFY-FLOOR0

0 constant UK-EXACT
1 constant UK-INPUT
2 constant UK-COERCE
3 constant UK-JOIN     \ two branches' stacks meet: both sides are provided
4 constant UK-CALL     \ a call's input: UK-INPUT's rules, and a row cycle is named (CALL-CYCLE?)
variable UNIFY-KIND
UK-EXACT UNIFY-KIND !
: INPUT-KIND? ( -- bool ) UNIFY-KIND @ dup UK-INPUT = swap UK-CALL = or ;

: PARAMA-FIELD ( n -- ^n )
   cells PARAMA + ;
: PARAM>NAME-A ( n -- ^u8 ) TERM-NAMES swap PAY PARAMA-FIELD @ + ;
: PARAM>NAME-U ( n -- n ) PAY cells PARAMU + @ ;
: PARAM>ARGC ( n -- n ) PAY cells PARAMC + @ ;
: PARAM>FAM ( n -- n ) PAY cells PARAMFAM + @ ;
: PARAM>OFF ( n -- n ) PAY cells PARAMOFF + @ ;
: PARAM>HID ( n -- n ) PAY cells PARAMHID + @ ;   \ hidden physical-field slot+1 (0 = logical)
: PARAM-ARG-IDX ( n n -- ^n ) {: p idx :}
   p PARAM>OFF idx + cells PARGP + ;
: PARAM>ARG ( n n -- n ) PARAM-ARG-IDX @ ;
: PARAM-SCR+ ( n -- )
   PARAM-SCR-ENSURE
   PARAM-SCR-N @ cells PARAM-SCR + !
   PARAM-SCR-N @ 1 + PARAM-SCR-N ! ;
\ `base` is the caller's scratch mark: MK-PARAM rewinds the shared scratch to
\ `base`, never to 0, so nested and replayed builds keep a parent's pushed args.
: MK-PARAM {: base:n s:str fam:n :}
   PARAMN @ 1 + PARAM-ENSURE
   PARAM-SCR-N @ base - {: argc:n :}
   argc PARG-ENSURE
   PARG-N @ {: start:n :}
   s TERM-NAME+ PARAMN @ PARAMA-FIELD !
   s STR:LEN PARAMN @ cells PARAMU + !
   fam PARAMN @ cells PARAMFAM + !
   argc PARAMN @ cells PARAMC + !
   start PARAMN @ cells PARAMOFF + !
   0 PARAMN @ cells PARAMHID + !

   0 BEGIN dup argc < WHILE          \ data-stack index (RECURSE-safe; ?do clobbers locals)
      dup base + cells PARAM-SCR + @
      over start + cells PARGP + !
      1 +
   REPEAT drop
   argc PARG-N @ + PARG-N !
   base PARAM-SCR-N !
   PARAMN @ TAG-SHIFT lshift T-PARAM or
   PARAMN @ 1 + PARAMN ! ;

4096 constant MAXPUSH-INIT     \ push records
$7FFFFFFFFFFFFFFF 32 / constant MAXPUSH
SCRATCH{
variable SPN   PTR-VARIABLE SPA-P   variable SPA-CAP
}SCRATCH
: SPA ( -- ^n ) SPA-P @ ;

\ Every nonnull SPA base lives in the scratch region. Terms carry indices;
\ growth preserves the full capacity, including rows saved by a trial.
: SPA-ENSURE ( n -- ) {: need:n :}
   need SPA-CAP @ <= IF exit THEN
   need MAXPUSH-INIT max
   SPA-CAP @ MAXPUSH 2 / <= IF SPA-CAP @ 2 * max THEN {: nc:n :}
   SPA-P @ SPA-CAP @ 32 * nc 32 * SR-GROW SPA-P !
   nc SPA-CAP ! ;

: MK-PUSH ( n n -- n )
   SPN @ 1 + SPA-ENSURE
   SPN @ 4 * cells SPA + {: a:^ :}
   a 8 + !
   a !
   0 a 16 + !
   0 a 24 + !
   SPN @ TAG-SHIFT lshift S-PUSH or
   SPN @ 1 + SPN ! ;

: P>TYPE PAY 4 * cells SPA + @ ;

: P>REST PAY 4 * cells SPA + 8 + @ ;

: P>PROOF PAY 4 * cells SPA + 16 + @ ;
: P>LOST PAY 4 * cells SPA + 24 + @ ;
: P-PROOF! PAY 4 * cells SPA + 16 + ! ;
: P-LOST! PAY 4 * cells SPA + 24 + ! ;
: P-REST! ( n n -- ) PAY 4 * cells SPA + 8 + ! ;   \ rest node: a fresh push built top-down
: P-TYPE! ( n n -- ) PAY 4 * cells SPA + ! ;

: P-COPY ( n n -- n ) {: source:n rest:n :}
   source P>TYPE rest MK-PUSH {: node:n :}
   source P>PROOF node P-PROOF!
   source P>LOST node P-LOST!
   node ;

\ Value facts are private to one CHECK. A push holds an immutable proof handle
\ and independent lost lineage; neither is a type term or an effect field.
256 constant CP-INIT
SCRATCH{
PTR-VARIABLE CP-P   variable CP-CAP   variable CATCH-PF-N
variable CATCH-N  variable FACTS
}SCRATCH
1 constant CP-CODE
2 constant CP-TEST
3 constant CP-NORMAL
4 constant CP-FACT
5 constant CP-LOCAL
\ A number token's cell holds its value in CP-ID; stack words and equal joins
\ carry it, and of the stores only the interpret row keeps it.
6 constant CP-LIT
\ A declared one-cell integer input's cell holds its index from the top in
\ CP-ID; the moves that carry a literal carry it, and no store keeps it.
7 constant CP-ARG
\ A quotation literal whose body ends dead with no `exit`: the cell holds the
\ quotation compiled from it, whose term is CP-TYPE, so the cell never returns.
8 constant CP-NORET
: CP-BASE ( -- ^n ) CP-P @ ;
: CP-AT ( n -- ^n ) 1- 32 * CP-BASE + ;
: CP-KIND ( n -- n ) CP-AT @ ;
: CP-ID ( n -- n ) CP-AT 8 + @ ;
: CP-TYPE ( n -- n ) CP-AT 16 + @ ;
: CP-OTHER ( n -- n ) CP-AT 24 + @ ;
: CP-ENSURE ( n -- ) {: need:n :}
   need CP-CAP @ <= IF EXIT THEN
   need CP-CAP @ 2 * max CP-INIT max {: cap:n :}
   CP-P @ CP-CAP @ 32 * cap 32 * SR-GROW CP-P !
   cap CP-CAP ! ;
: CP-NEW ( n n n n -- n ) {: kind:n id:n type:n other:n :}
   CATCH-PF-N @ 1 + CP-ENSURE
   CATCH-PF-N @ 1 + {: handle:n :}
   handle CP-AT {: p:^ :}
   kind p !  id p 8 + !  type p 16 + !  other p 24 + !
   handle CATCH-PF-N !  handle ;
: FACT-HAS ( n n -- bool ) {: id:n :}
   BEGIN dup 0 <> WHILE
      dup CP-ID id = IF drop 0 0= EXIT THEN
      CP-OTHER
   REPEAT drop 0 0= 0= ;
: FACT-ADD ( n n -- n ) {: head:n id:n :}
   head id FACT-HAS IF head EXIT THEN
   CP-FACT id 0 head CP-NEW ;
variable FM-CUR  variable FM-ACC
: FACT-MEET ( n n -- n ) {: a:n b:n :}
   a FM-CUR !  0 FM-ACC !
   BEGIN FM-CUR @ 0 <> WHILE
      b FM-CUR @ CP-ID FACT-HAS IF FM-ACC @ FM-CUR @ CP-ID FACT-ADD FM-ACC ! THEN
      FM-CUR @ CP-OTHER FM-CUR !
   REPEAT FM-ACC @ ;
: P-VIEW-TYPE ( n n -- n ) {: node:n facts:n :}
   node P>PROOF {: proof:n :}
   proof 0= IF node P>TYPE EXIT THEN
   proof CP-KIND CP-NORMAL <> IF node P>TYPE EXIT THEN
   facts proof CP-ID FACT-HAS IF proof CP-TYPE ELSE proof CP-OTHER THEN ;
: ISVAR TAG T-VAR = ;

: ISROW TAG S-ROW = ;

: ROW-NODE? ( n -- bool )
   TAG dup S-ROW = swap S-PUSH = or ;

global
: RES-TRUE ( -- bool )
   0 0= ;

: RES-FALSE ( -- bool )
   0 0= 0= ;
private

\ A stale tail (MK-STALE-ROW) is a row value: a row variable may take it whole.
: ROW-VALUE? ( n -- bool )
   dup 0= IF drop RES-TRUE EXIT THEN
   dup STALE-ROW? IF drop RES-TRUE EXIT THEN
   ROW-NODE? ;

: CP-LIT? ( n -- bool ) {: pf:n :}
   pf 0= IF RES-FALSE EXIT THEN
   pf CP-KIND CP-LIT = ;

: CP-ARG? ( n -- bool ) {: pf:n :}
   pf 0= IF RES-FALSE EXIT THEN
   pf CP-KIND CP-ARG = ;

: CP-NORET? ( n -- bool ) {: pf:n :}
   pf 0= IF RES-FALSE EXIT THEN
   pf CP-KIND CP-NORET = ;

\ The facts a loop entry drops: a literal's, a declared input's and a
\ never-returning quotation's.
: CP-VALUE? ( n -- bool ) {: pf:n :}
   pf CP-LIT?  pf CP-ARG? or  pf CP-NORET? or ;

\ A loop's carried-cell comparison reads a CP-VALUE? fact as none: a
\ loop entry drops every such fact (ROW-NO-LIT).
: PF-NO-LIT ( n -- n ) dup CP-VALUE? IF drop 0 THEN ;

: CP-SAME? ( n n -- bool ) {: a:n b:n :}
   a b = IF RES-TRUE EXIT THEN
   a 0= b 0= or IF RES-FALSE EXIT THEN
   a CP-KIND b CP-KIND =
   a CP-ID b CP-ID = and
   a CP-TYPE b CP-TYPE = and
   a CP-OTHER b CP-OTHER = and ;

variable WRITE-WINDOW   0 WRITE-WINDOW !   \ 0 shut, else the code a write throws

: WRITE-WINDOW-CK ( -- )
   WRITE-WINDOW @ {: code:n :}
   code 0 <> IF code throw THEN ;

\ Sealed as CHECKER-RETRACT-ROWS is: from top level it would open or shut the
\ window under a compilation.
: CHECKER-WRITE-WINDOW! ( n -- ) WRITE-WINDOW ! ;

\ EXT-PROD-FAM and EXT-REDX-FAM are the built-in `extprod` and `redx` family
\ ids (0: registry not loaded).
variable EXT-PROD-FAM   0 EXT-PROD-FAM !
variable EXT-REDX-FAM   0 EXT-REDX-FAM !

: TFAM-RESOLVE* ( str str -- n bool ) TFAM-RESOLVE-XT ;
: TFAM-ARITY* ( n -- n ) TFAM-ARITY-XT ;
: TFAM-LAYOUT?* ( n -- bool ) TFAM-LAYOUT?-XT ;
: TFAM-CELL?* ( n -- bool ) TFAM-CELL?-XT ;
: TFAM-PKG$* ( n -- str ) TFAM-PKG-XT ;
: TFAM-WIDTH@* ( n -- n ) TFAM-WIDTH-XT ;


\ Every argument slot answers width-bearing, the conservative answer, which
\ keeps an open instance unexpanded.
: TFAM-QUERY-DEFAULTS ( -- )
   [: drop drop 0 RES-FALSE ;] is TFAM-RESOLVE-XT
   [: drop RES-FALSE ;] is TFAM-CLAIMED?-XT
   [: drop 0 ;] is TFAM-ARITY-XT
   [: drop RES-FALSE ;] is TFAM-LAYOUT?-XT
   [: drop RES-FALSE ;] is TFAM-CELL?-XT
   [: drop s" " ;] is TFAM-PKG-XT
   [: drop s" " ;] is REG-EXT-AOT-FAMILY-NAME-XT
   [: drop 1 ;] is TFAM-WIDTH-XT
   [: PARAM>FAM TFAM-WIDTH@* ;] is TFAM-INST-WIDTH-XT
   [: 2drop RES-TRUE ;] is TFAM-WIDTH-SLOT-XT
   [: 2drop RES-FALSE ;] is TFAM-SCOPE-SLOT-XT
   [: 2drop RES-FALSE ;] is TFAM-REGION-SLOT-XT
   [: 2drop RES-FALSE ;] is TFAM-TYPE-SLOT-XT
   [: 2drop RES-TRUE ;] is TFAM-STORE-SLOT-XT
   [: drop RES-FALSE ;] is CTOR-ROW?-XT ;
TFAM-QUERY-DEFAULTS

\ Rebound once PTX-BARRIER-SET is defined below.
: PTX-BARRIER-DEFAULT ( -- ) [: drop ;] is PTX-BARRIER-SET-XT ;
PTX-BARRIER-DEFAULT

: TV-NEXT? ( n -- n bool )
   dup ISVAR 0= IF RES-FALSE EXIT THEN
   dup PAY TV@ dup UNBOUND = IF
      drop RES-FALSE
   ELSE
      nip RES-TRUE
   THEN ;

: RV-NEXT? ( n -- n bool )
   dup ISROW 0= IF RES-FALSE EXIT THEN
   dup PAY RV@ dup UNBOUND = IF
      drop RES-FALSE
   ELSE
      nip RES-TRUE
   THEN ;

: T-RES-WALK ( n -- n )
   BEGIN TV-NEXT? WHILE REPEAT ;

: T-BOUND-VAR? ( n -- bool ) {: v:n :}
   v ISVAR 0= IF RES-FALSE EXIT THEN
   v PAY TV@ UNBOUND <> ;

\ A bound var's chain is provided as its last bound var is: the one bound to a
\ term that is not a var, or to a var still unbound (TV-BIND).
: T-PROV? ( n -- bool )
   BEGIN dup PAY TV@ dup T-BOUND-VAR? WHILE nip REPEAT drop PAY TV-PROV? ;

\ Each link and each provenance that changes is trailed (TRAIL-LINK), so an
\ unwind or AT-PIN puts it back.
: T-COMPRESS ( n n -- ) {: root:n :}
   dup T-BOUND-VAR? IF dup T-PROV? ELSE RES-FALSE THEN {: prov:bool :}
   TCMP !
   BEGIN TCMP @ T-BOUND-VAR? WHILE
      TCMP @ PAY {: id:n :}
      id TV@ {: nxt:n :}
      nxt root <> IF
         id cells TVT + @  id 12 TRAIL-LINK
         root 1+ id cells TVT + !
         id TV-PROV? prov xor IF
            id cells TVP + @  id 14 TRAIL-LINK
            id prov TV-PROV!
         THEN
      THEN
      nxt TCMP !
   REPEAT ;


: T-RES ( n -- n )
   COMPRESS? 0= IF T-RES-WALK EXIT THEN
   dup T-RES-WALK {: root:n :}
   root T-COMPRESS
   root ;


: R-RES-WALK ( n -- n )
   BEGIN RV-NEXT? WHILE REPEAT ;

: R-BOUND-VAR? ( n -- bool ) {: v:n :}
   v ISROW 0= IF RES-FALSE EXIT THEN
   v PAY RV@ UNBOUND <> ;

: R-COMPRESS ( n n -- ) {: root:n :}
   TCMP !
   BEGIN TCMP @ R-BOUND-VAR? WHILE
      TCMP @ PAY {: id:n :}
      id RV@ {: nxt:n :}
      nxt root <> IF
         id cells RVT + @  id 13 TRAIL-LINK
         root 1+ id cells RVT + !
      THEN
      nxt TCMP !
   REPEAT ;


: R-RES ( n -- n )
   COMPRESS? 0= IF R-RES-WALK EXIT THEN
   dup R-RES-WALK {: root:n :}
   root R-COMPRESS
   root ;


: ROW-VIEW-AT ( n n -- n ) {: row:n facts:n :}
   row R-RES {: node:n :}
   node STALE-ROW? IF
      facts node STALE-ROW-CATCH FACT-HAS IF node STALE>INNER facts RECURSE EXIT THEN
   THEN
   node TAG S-PUSH <> IF node EXIT THEN
   node P>REST facts RECURSE {: rest:n :}
   node facts P-VIEW-TYPE rest MK-PUSH {: copy:n :}
   node P>PROOF copy P-PROOF!
   node P>LOST copy P-LOST!
   copy ;
: ROW-VIEW ( n -- n ) FACTS @ ROW-VIEW-AT ;
: ROW-NORET? ( n -- bool )
   R-RES dup TAG S-PUSH <> IF drop RES-FALSE EXIT THEN
   P>PROOF CP-NORET? ;
: ROW-NO-PROOF ( n -- n )
   R-RES {: node:n :}
   node TAG S-PUSH <> IF node EXIT THEN
   node P>REST RECURSE node swap P-COPY {: copy:n :}
   0 copy P-PROOF!
   copy ;
: ROW-NO-LIT ( n -- n )
   R-RES {: node:n :}
   node TAG S-PUSH <> IF node EXIT THEN
   node P>REST RECURSE {: rest:n :}
   node P>PROOF CP-VALUE? 0=  rest node P>REST R-RES =  and IF node EXIT THEN
   node rest P-COPY {: copy:n :}
   node P>PROOF CP-VALUE? IF 0 copy P-PROOF! THEN
   copy ;

SCRATCH{
variable JOIN-FACTS
}SCRATCH

\ Idempotent: a cell two nested catches both leave stale is stale once, so the
\ wrapper never nests and one STALE>INNER always reaches the real type.
: STALE-NEW ( n n -- n ) {: inner:n catch:n :}
   STLN @ 1 + STL-ENSURE
   inner STLN @ cells STLA + !
   catch STLN @ cells STLC + ARENA-CELL!
   STLN @ TAG-SHIFT lshift T-STALE or
   STLN @ 1 + STLN ! ;
: MK-STALE ( n -- n )
   T-RES dup TAG T-STALE = IF EXIT THEN
   0 STALE-NEW ;
\ The open tail of a caught window that a throw path may have changed: catch
\ n's success arm (ROW-VIEW-AT) gives the tail back. Idempotent as MK-STALE.
: MK-STALE-ROW ( n n -- n ) {: row:n catch:n :}
   row R-RES {: t:n :}
   t TAG T-STALE = IF t EXIT THEN
   t catch STALE-NEW ;

: T-UNSTALE ( n -- n )
   T-RES dup TAG T-STALE = IF STALE>INNER T-RES THEN ;

\ The unify worklist: one row per queued pair, USP rows in use. A row holds the
\ actual term, the expected term, then the pair's CUR- cells declared below.
SCRATCH{
PTR-VARIABLE UWL   variable UWL-CAP   variable USP
}SCRATCH
9 constant UWL-ROW
: UWL-AT ( n -- ^n ) UWL-ROW * cells UWL @ + ;
variable UOK
variable UF-ACT   variable UF-EXP   variable UF-SET
variable TAIL-HIT   \ this unify let a declared callable's implicit tail escape
variable TAIL-SKOLEM   variable TAIL-ROW   \ TAIL-HIT: the held tail and the row it escaped into (HOLD-ESCAPE?)
variable LIT-HIT   \ this unify met a literal that does not fit its type
variable LIT-V   variable LIT-T   \ LIT-HIT: the literal's value and the type code it did not fit
variable CYCLE-HIT   \ this unify met a row cycle at a call's input (U-ROW CALL-CYCLE?)
\ Row cell 2. Strict pairs (pointer pointees) unify by equality/var-binding
\ only, so a concrete `^u8` never satisfies `^cell`/`^u32`.
variable CUR-STRICT
\ Row cell 3. >= 0 is a slot counted from the TOP of the root expected row; -1
\ is no position; <= -2 is the root-spine cursor c encoded as -(c+2).
variable CUR-UPOS
variable UF-POSN

\ Row cell 4. A recorded call freezes its specialized rows when the input
\ spine reaches its open tail, before that tail is bound to the caller's
\ untouched stack. Keep this bit separate from diagnostic positions: layout
\ expansion may lose a source slot while still descending the same input spine.
variable CUR-CALL
\ Row cells 5 and 6.
variable CUR-QUOT   variable CUR-ARG
\ Row cell 7, the pair's roles: bit 0 the first (actual) term's, bit 1 the
\ second's; a set bit is demanded (a declaration), a clear one provided (a value).
variable CUR-ROLE
\ Row cell 8, the pair's literal fact: the actual cell's CP-LIT proof, 0 for
\ none or when the wanted side's chain is provided (U-TYPE); LIT-FITS? reads it.
variable CUR-LIT
1 constant ROLE-D1   2 constant ROLE-D2
\ Set on a pair inside a quotation's inputs: its first term comes from the
\ quotation's runner. A quotation pair's input pairs toggle it.
4 constant ROLE-NEG
variable CALL-DIN   variable CALL-DOUT
SCRATCH{
variable CALL-ARMED   variable CALL-HIT
}SCRATCH
variable REC-ON
variable REC-IX                      \ the ordinal the next reported token takes
defer CALL-FREEZE-XT ( -- )
defer CWIN-STATE ( -- ^^n ^n ^n )

\ The bootstrap call-window store: the scan records a row per call site through
\ CWIN-STATE until the checked storage loads and takes these without copying.
PTR-VARIABLE CWIN-BOOT  variable CWIN-BOOT-N  variable CWIN-BOOT-CAP
: CWIN-BOOT-DEFAULT ( -- ) [: CWIN-BOOT CWIN-BOOT-N CWIN-BOOT-CAP ;] is CWIN-STATE ;
CWIN-BOOT-DEFAULT

: PAIR ( n n -- ) {: a:n b:n :}
   UWL UWL-CAP USP @ 1 + UWL-ROW ARENA-ROWS-ENSURE
   USP @ UWL-AT {: row:^ :}
   a row !  b row cell+ !
   CUR-STRICT @ row 2 cells + !  CUR-UPOS @ row 3 cells + !
   CUR-CALL @ row 4 cells + !  CUR-QUOT @ row 5 cells + !
   CUR-ARG @ row 6 cells + !  CUR-ROLE @ row 7 cells + !
   CUR-LIT @ row 8 cells + !
   USP @ 1 + USP ! ;


: PAIR-STRICT ( n n -- ) {: a:n b:n :}
   UWL UWL-CAP USP @ 1 + UWL-ROW ARENA-ROWS-ENSURE
   USP @ UWL-AT {: row:^ :}
   a row !  b row cell+ !
   -1 row 2 cells + !  CUR-UPOS @ row 3 cells + !
   0 row 4 cells + !  CUR-QUOT @ row 5 cells + !
   CUR-ARG @ row 6 cells + !  CUR-ROLE @ row 7 cells + !
   0 row 8 cells + !
   USP @ 1 + USP ! ;


: PAIR-QUOT ( n n n -- )
   {: a:n b:n role:n :}
   CUR-QUOT @ {: q0:n :}   CUR-ARG @ {: g0:n :}   CUR-ROLE @ {: r0:n :}
   -1 CUR-QUOT !  0 CUR-ARG !  role CUR-ROLE !  a b PAIR
   q0 CUR-QUOT !  g0 CUR-ARG !  r0 CUR-ROLE ! ;


: UNPAIR ( -- n n )
   USP @ 1 - USP !
   USP @ UWL-AT {: row:^ :}
   row 2 cells + @ CUR-STRICT !  row 3 cells + @ CUR-UPOS !
   row 4 cells + @ CUR-CALL !  row 5 cells + @ CUR-QUOT !
   row 6 cells + @ CUR-ARG !  row 7 cells + @ CUR-ROLE !
   row 8 cells + @ CUR-LIT !
   row @  row cell+ @ ;


: U-FAIL ( n n -- ) {: act:n exp:n :}
   UF-SET @ 0= IF
      act UF-ACT !  exp UF-EXP !  -1 UF-SET !
      CUR-UPOS @ dup 0 < IF drop -1 THEN UF-POSN !
   THEN
   RES-FALSE UOK ! ;

: FIELD-PARAM? ( n -- bool ) {: t:n :}
   FIELD-FAM @ 0 < IF RES-FALSE EXIT THEN   \ field family not registered
   t T-RES TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t T-RES PARAM>FAM FIELD-FAM @ = ;   \ identity by reserved family-id, not spelling

: ROW-ELT-FAM? ( n n -- bool ) {: t:n fam:n :}
   t T-RES TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t T-RES PARAM>FAM fam = ;

: ROW-HAS-FAM? ( n n -- bool ) {: fam:n :}
   fam 0= IF drop RES-FALSE EXIT THEN
   BEGIN dup R-RES TAG S-PUSH = WHILE
      dup R-RES P>TYPE fam ROW-ELT-FAM? IF drop RES-TRUE EXIT THEN
      R-RES P>REST
   REPEAT
   drop RES-FALSE ;

: PTX-REDUCE-ROWS? ( n n -- bool ) {: din:n dout:n :}
   PTX-UNIFORM-FAM @ 0= IF RES-FALSE EXIT THEN
   dout PTX-UNIFORM-FAM @ ROW-HAS-FAM? 0= IF RES-FALSE EXIT THEN
   din PTX-TILE-FAM @ ROW-HAS-FAM? ;

: PTX-CPWAIT-ROWS? ( n n -- bool ) {: din:n dout:n :}
   PTX-CPREADY-FAM @ 0= IF RES-FALSE EXIT THEN
   dout PTX-CPREADY-FAM @ ROW-HAS-FAM? 0= IF RES-FALSE EXIT THEN
   din PTX-CPCOMMITTED-FAM @ ROW-HAS-FAM? ;

: PTX-BARRIER-ROWS? ( n n -- bool ) {: din:n dout:n :}
   din dout PTX-REDUCE-ROWS? IF RES-TRUE EXIT THEN
   din dout PTX-CPWAIT-ROWS? ;

: FIELD-REC ( n -- n )
   0 PARAM>ARG ;

: FIELD-NAME ( n -- n )
   1 PARAM>ARG ;

: FIELD-INNER ( n -- n )
   2 PARAM>ARG ;

: LOAN-FIELD? ( n -- bool )
   T-RES dup TAG T-PARAM <> IF drop RES-FALSE EXIT THEN
   PARAM>FAM LOAN-FIELD-FAM @ = ;

: ROOT-REGION? ( n -- bool )
   T-RES dup TAG T-PARAM <> IF drop RES-FALSE EXIT THEN
   PARAM>FAM C2-ROOT-FAM @ = ;

: FIELD-ATOM-SAME? ( n n -- bool ) {: a:n b:n :}
   a T-RES TAG T-ATOM <> IF RES-FALSE EXIT THEN
   b T-RES TAG T-ATOM <> IF RES-FALSE EXIT THEN
   a T-RES ATOM>A a T-RES ATOM>U >str
   b T-RES ATOM>A b T-RES ATOM>U >str STR:= ;

: FIELD-ID-SAME? ( n n -- bool ) {: a:n b:n :}
   a T-RES FIELD-REC b T-RES FIELD-REC FIELD-ATOM-SAME? 0= IF RES-FALSE EXIT THEN
   a T-RES FIELD-NAME b T-RES FIELD-NAME FIELD-ATOM-SAME? ;

: FIELD-PAIR? ( n n -- bool ) {: got:n want:n :}
   got FIELD-PARAM? want FIELD-PARAM? and 0= IF RES-FALSE EXIT THEN
   got want FIELD-ID-SAME? 0= IF got want U-FAIL RES-TRUE EXIT THEN
   got FIELD-INNER want FIELD-INNER PAIR
   RES-TRUE ;

: LOAN-FIELD-PAIR? ( n n -- bool ) {: got:n want:n :}
   got LOAN-FIELD? want LOAN-FIELD? and 0= IF RES-FALSE EXIT THEN
   got 0 PARAM>ARG want 0 PARAM>ARG PAIR-STRICT
   got 1 PARAM>ARG {: gf:n :}
   want 1 PARAM>ARG {: wf:n :}
   gf FIELD-PARAM? wf FIELD-PARAM? and 0= IF got want U-FAIL RES-TRUE EXIT THEN
   gf FIELD-NAME wf FIELD-NAME FIELD-ATOM-SAME? 0= IF
      got want U-FAIL RES-TRUE EXIT THEN
   gf FIELD-REC wf FIELD-REC PAIR-STRICT
   gf FIELD-INNER wf FIELD-INNER PAIR-STRICT
   RES-TRUE ;

: FIELD-COERCE? ( n n -- bool ) {: got:n want:n :}
   UNIFY-KIND @ UK-COERCE <> IF RES-FALSE EXIT THEN
   got FIELD-PARAM? IF got FIELD-INNER want PAIR RES-TRUE EXIT THEN
   want FIELD-PARAM? IF got want FIELD-INNER PAIR RES-TRUE EXIT THEN
   RES-FALSE ;


\ Occurs check of row var r in x, a row when row? is set, else a type: a held
\ tail must not hide in a var (HOLD-ESCAPE?), whatever holds the occurrence.
: OCC-WALK ( n n bool -- bool )
   {: r:n x:n row?:bool :}
   row? IF
      x R-RES
      BEGIN dup TAG S-PUSH = WHILE
         r over P>TYPE RES-FALSE RECURSE IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT
      dup STALE-ROW? IF r swap STALE>INNER RES-TRUE RECURSE EXIT THEN
      r = EXIT
   THEN
   x T-RES {: t:n :}
   t TAG T-PTR = IF r t PTR>INNER RES-FALSE RECURSE EXIT THEN
   t TAG T-FORALL = IF r t F>BODY RES-FALSE RECURSE EXIT THEN
   t TAG T-PARAM = IF
      0 BEGIN dup t PARAM>ARGC < WHILE
         t over PARAM>ARG  r swap RES-FALSE RECURSE IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
      RES-FALSE EXIT
   THEN
   t TAG T-QUOT <> IF RES-FALSE EXIT THEN
   r t Q>DIN RES-TRUE RECURSE IF RES-TRUE EXIT THEN
   r t Q>DOUT RES-TRUE RECURSE IF RES-TRUE EXIT THEN
   r t Q>RIN RES-TRUE RECURSE IF RES-TRUE EXIT THEN
   r t Q>ROUT RES-TRUE RECURSE ;


: ROW-OCC? ( n n -- bool ) RES-TRUE OCC-WALK ;

\ Whether row var r occurs within one of row x's cells, not only as its tail.
: CELL-OCC? ( n n -- bool ) {: r:n x:n :}
   x R-RES
   BEGIN dup TAG S-PUSH = WHILE
      r over P>TYPE RES-FALSE OCC-WALK IF drop RES-TRUE EXIT THEN
      P>REST R-RES
   REPEAT
   drop RES-FALSE ;

global
1 constant CC-N
private
2 constant CC-F
global
3 constant CC-R
private
4 constant CC-I64
global
5 constant CC-U8
private
6 constant CC-U32
7 constant CC-CELL
8 constant CC-CHAR
10 constant CC-ADDR
global
11 constant CC-BOOL
private
12 constant CC-IDX
global
13 constant CC-LEN
private
14 constant CC-COUNT
15 constant CC-OFF
16 constant CC-FD   17 constant CC-RC   18 constant CC-PID   19 constant CC-MS
20 constant CC-NS   21 constant CC-TOK  22 constant CC-REG   23 constant CC-LABEL
24 constant CC-VA   25 constant CC-SYMIDX 26 constant CC-ASM
27 constant CC-IMG  28 constant CC-SNAP  29 constant CC-F32
30 constant CC-U16
256 constant CT-CAP-INIT       \ signature type table records
4096 constant CT-STR-INIT       \ signature type string pool
variable CT-CAP-V   CT-CAP-INIT CT-CAP-V !
: CT-CAP ( -- n ) CT-CAP-V @ ;
variable CT-STR-CAP-V   CT-STR-INIT CT-STR-CAP-V !
: CT-STR-CAP ( -- n ) CT-STR-CAP-V @ ;

1 constant CT-INT
2 constant CT-ROLE
3 constant CT-BOOL
4 constant CT-FLOAT
6 constant CT-LINEAR

0 constant CS-NONE
1 constant CS-GENERIC
2 constant CS-SIGNED
3 constant CS-UNSIGNED
4 constant CS-ADDR

\ A store registers an arena row where it holds only its prefix, the rows every
\ program starts with; CHECK:STORES-OPEN and CHECK:STORES-CLOSE walk the rows.
private
64 constant ROW-CAP
4 constant ROW-WIDTH
create ROWS ROW-CAP ROW-WIDTH * cells allot
variable ROW-N   0 ROW-N !
\ Each row's saved pointer, null outside a build:
\ a `create` cell holds no address.
ROW-CAP PTR-U8-TABLE SAVED-PTRS
\ The link columns hold addresses, not DATA offsets: a warm build replays a
\ later file's store here, relocating a pointer cell and copying an integer as
\ is.
ROW-CAP PERSISTED-PTR-U8-TABLE PTR-LINKS
ROW-CAP PERSISTED-PTR-U8-TABLE CAP-LINKS
ROW-CAP PERSISTED-PTR-U8-TABLE COUNT-LINKS


: ROW-CELL ( n n -- ^n )
   {: row:n at:n :}
   ROWS row ROW-WIDTH * at + cells + ;


: ROW.PTR ( n -- ^^u8 ) cells PTR-LINKS + 0 ptr-field ;
: ROW.CAP ( n -- ^^u8 ) cells CAP-LINKS + 0 ptr-field ;
: ROW.BYTES ( n -- ^n ) 0 ROW-CELL ;
: ROW.COUNT ( n -- ^^u8 ) cells COUNT-LINKS + 0 ptr-field ;
: ROW.PREFIX ( n -- ^n ) 1 ROW-CELL ;
: ROW.SAVED-CAP ( n -- ^n ) 2 ROW-CELL ;
: ROW.SAVED-COUNT ( n -- ^n ) 3 ROW-CELL ;
: ROW.SAVED-PTR ( n -- ^^u8 ) cells SAVED-PTRS + 0 ptr-field ;


\ Records a store's pointer and capacity cells, with its bytes per unit of
\ capacity, and no count; answers the row.
: ROW+ ( ^^a ^n n -- n )
   {: pv:^ capv:^ bytes:n :}
   ROW-N @ ROW-CAP >= IF s" checker: store rows full" EXIT-STATUS:INTERNAL die THEN
   ROW-N @ {: row:n :}
   pv BYTE-VIEW row ROW.PTR !
   capv BYTE-VIEW row ROW.CAP !
   bytes row ROW.BYTES !
   NULL-PTR row ROW.COUNT !
   0 row ROW.PREFIX !
   0 row ROW.SAVED-CAP !
   0 row ROW.SAVED-COUNT !
   NULL-PTR row ROW.SAVED-PTR !
   row 1 + ROW-N !
   row ;


\ Records a store with a count cell; the count now is the store's prefix.
: STORE+ ( ^^a ^n n ^n -- )
   {: countv:^ :}
   ROW+ {: row:n :}
   countv BYTE-VIEW row ROW.COUNT !
   countv @ row ROW.PREFIX ! ;


\ A table has no count and no prefix: its count field holds the null link.
: TABLE+ ( ^^a ^n n -- ) ROW+ drop ;
: COUNTED? ( n -- bool ) ROW.COUNT @ NULL-PTR <> ;

64 constant CELL-ROW-CAP
2 constant CELL-ROW-WIDTH
create CELL-ROWS CELL-ROW-CAP CELL-ROW-WIDTH * cells allot
variable CELL-ROW-N   0 CELL-ROW-N !
CELL-ROW-CAP PERSISTED-PTR-U8-TABLE CELL-LINKS


: CELL-ROW ( n n -- ^n )
   {: row:n at:n :}
   CELL-ROWS row CELL-ROW-WIDTH * at + cells + ;


: CELL-ROW.CELL ( n -- ^^u8 ) cells CELL-LINKS + 0 ptr-field ;
: CELL-ROW.VALUE ( n -- ^n ) 0 CELL-ROW ;
: CELL-ROW.SAVED ( n -- ^n ) 1 CELL-ROW ;


\ Records a cell that holds V during every build.
: CELL-ROW+ ( ^n n -- )
   {: cv:^ v:n :}
   CELL-ROW-N @ CELL-ROW-CAP >= IF s" checker: cell rows full" EXIT-STATUS:INTERNAL die THEN
   CELL-ROW-N @ {: row:n :}
   cv BYTE-VIEW row CELL-ROW.CELL !
   v row CELL-ROW.VALUE !
   0 row CELL-ROW.SAVED !
   row 1 + CELL-ROW-N ! ;

\ The name column holds offsets into CT-STR, not pointers; every reader adds
\ the pool base at use (CT-NAME$). An offset survives a pool relocation and a
\ snapshot bake.
\
\ The owner column is the package that declared a DEFLINEAR type, interned the
\ same way: `linear:` mints and erases only in that package.
create CT-NAME-A-BOOT CT-CAP-INIT cells allot
create CT-NAME-U-BOOT CT-CAP-INIT cells allot
create CT-CLASS-BOOT CT-CAP-INIT cells allot
create CT-WIDTH-BOOT CT-CAP-INIT cells allot
create CT-SIGN-BOOT CT-CAP-INIT cells allot
create CT-PKG-A-BOOT CT-CAP-INIT cells allot
create CT-PKG-U-BOOT CT-CAP-INIT cells allot
create CT-STR-BOOT CT-STR-INIT allot
PERSISTED-PTR-VARIABLE CT-NAME-A-P   PERSISTED-PTR-VARIABLE CT-NAME-U-P   PERSISTED-PTR-VARIABLE CT-CLASS-P
PERSISTED-PTR-VARIABLE CT-WIDTH-P    PERSISTED-PTR-VARIABLE CT-SIGN-P     PERSISTED-PTR-VARIABLE CT-STR-P
PERSISTED-PTR-VARIABLE CT-PKG-A-P    PERSISTED-PTR-VARIABLE CT-PKG-U-P
variable CTN
variable CT-STR-U
variable CT-J
SCRATCH{
variable CT-I
PTR-VARIABLE CT-DST
}SCRATCH

: CT-ARENA-BOOT ( -- )
   CT-NAME-A-BOOT CT-NAME-A-P !   CT-NAME-U-BOOT CT-NAME-U-P !
   CT-CLASS-BOOT CT-CLASS-P !     CT-WIDTH-BOOT CT-WIDTH-P !
   CT-SIGN-BOOT CT-SIGN-P !       CT-STR-BOOT CT-STR-P !
   CT-PKG-A-BOOT CT-PKG-A-P !     CT-PKG-U-BOOT CT-PKG-U-P ! ;
CT-ARENA-BOOT
: CT-NAME-A ( -- ^n ) CT-NAME-A-P @ ;
: CT-NAME-U ( -- ^n ) CT-NAME-U-P @ ;
: CT-CLASS ( -- ^n ) CT-CLASS-P @ ;
: CT-WIDTH ( -- ^n ) CT-WIDTH-P @ ;
: CT-SIGN ( -- ^n ) CT-SIGN-P @ ;
: CT-PKG-A ( -- ^n ) CT-PKG-A-P @ ;
: CT-PKG-U ( -- ^n ) CT-PKG-U-P @ ;
: CT-STR ( -- ^u8 ) CT-STR-P @ ;

1 CTN !
0 CT-STR-U !

: CT-NAME-PTR ( n -- ^u8 )
   cells CT-NAME-A + @ CT-STR swap + ;

: CT-DST@ ( -- ^u8 )
   CT-DST @ ;

: CT-DST! ( ^u8 -- )
   CT-DST ! ;

EXPORT CHECKER-REG:GROW

: CT-GROW ( n -- ) {: need:n :}
   need CT-CAP-V @ 2 * max {: nc:n :}
   CT-CAP-V @ cells {: ob:n :}   nc cells {: nb:n :}
   CT-NAME-A-P ob nb GROW   CT-NAME-U-P ob nb GROW
   CT-CLASS-P ob nb GROW    CT-WIDTH-P ob nb GROW
   CT-SIGN-P ob nb GROW
   CT-PKG-A-P ob nb GROW    CT-PKG-U-P ob nb GROW
   nc CT-CAP-V ! ;

: CT-ENSURE ( n -- ) {: need:n :}
   need CT-CAP-V @ < IF exit THEN
   need 1 + CT-GROW ;

: CT-STR-GROW ( n -- ) {: need:n :}
   need CT-STR-CAP-V @ 2 * max {: nc:n :}
   CT-STR-P CT-STR-CAP-V @ nc GROW
   nc CT-STR-CAP-V ! ;

: CT-STR-ENSURE ( n -- ) {: add:n :}
   CT-STR-U @ add + CT-STR-CAP-V @ <= IF exit THEN
   CT-STR-U @ add + CT-STR-GROW ;

: CT-ROOM ( n -- )
   CT-STR-ENSURE ;

\ CT-ROOM may relocate the pool, so the base is read after it.
: CT-COPY ( str -- n n ) {: s:str :}
   s STR:LEN CT-ROOM
   CT-STR-U @ {: off:n :}
   CT-STR off + CT-DST!
   0 CT-J !
   begin CT-J @ s STR:LEN < while
      s STR:DATA CT-J @ + c@ CT-DST@ CT-J @ + c!
      CT-J @ 1 + CT-J !
   repeat
   CT-STR-U @ s STR:LEN + CT-STR-U !
   off s STR:LEN ;

: CT-ADVANCE ( n -- )
   1 + dup CTN @ > IF CTN ! ELSE drop THEN ;

: CT-SET ( str n n n n -- ) {: s:str code:n class:n width:n sign:n :}
   WRITE-WINDOW-CK
   code CT-ENSURE
   s CT-COPY {: off:n len:n :}
   off code cells CT-NAME-A + !
   len code cells CT-NAME-U + !
   class code cells CT-CLASS + !
   width code cells CT-WIDTH + !
   sign code cells CT-SIGN + !
   0 code cells CT-PKG-A + !
   0 code cells CT-PKG-U + !
   code CT-ADVANCE ;

\ It zeroes what it retires, so an image bakes no retired type, and sets
\ ENTRIES-PENDING for a retired linear row, which an entry may still hold.
: CT-REWIND ( n n -- ) {: ctn:n ctu:n :}
   CTN @ ctn ?do
      i cells CT-CLASS + @ CT-LINEAR = IF -1 ENTRIES-PENDING ! THEN
   loop
   CT-NAME-A ctn CTN @ ARENA-CELLS-ZERO   CT-NAME-U ctn CTN @ ARENA-CELLS-ZERO
   CT-CLASS ctn CTN @ ARENA-CELLS-ZERO    CT-WIDTH ctn CTN @ ARENA-CELLS-ZERO
   CT-SIGN ctn CTN @ ARENA-CELLS-ZERO
   CT-PKG-A ctn CTN @ ARENA-CELLS-ZERO    CT-PKG-U ctn CTN @ ARENA-CELLS-ZERO
   CT-STR ctu +  CT-STR-U @ ctu - >span ARENA-ZERO
   ctn CTN !
   ctu CT-STR-U ! ;

\ A new type token needs a checker-only bootstrap stage: an older bin/hb rejects
\ an unknown stack-comment token.
: CT-INIT ( -- )
   s" n"       CC-N      CT-INT   64 CS-GENERIC CT-SET
   s" f"       CC-F      CT-BOOL   1 CS-NONE    CT-SET
   s" r"       CC-R      CT-FLOAT 64 CS-NONE    CT-SET
   s" i64"     CC-I64    CT-INT   64 CS-SIGNED  CT-SET
   s" u8"      CC-U8     CT-INT    8 CS-UNSIGNED CT-SET
   s" u32"     CC-U32    CT-INT   32 CS-UNSIGNED CT-SET
   s" cell"    CC-CELL   CT-INT   64 CS-GENERIC CT-SET
   s" char"    CC-CHAR   CT-INT    8 CS-UNSIGNED CT-SET
   s" addr"    CC-ADDR   CT-INT   64 CS-ADDR    CT-SET
   s" bool"    CC-BOOL   CT-BOOL   1 CS-NONE    CT-SET
   s" idx"     CC-IDX    CT-ROLE  64 CS-NONE    CT-SET
   s" len"     CC-LEN    CT-ROLE  64 CS-NONE    CT-SET
   s" count"   CC-COUNT  CT-ROLE  64 CS-NONE    CT-SET
   s" off"     CC-OFF    CT-ROLE  64 CS-NONE    CT-SET
   s" fd"      CC-FD     CT-ROLE  64 CS-NONE    CT-SET
   s" rc"      CC-RC     CT-ROLE  64 CS-NONE    CT-SET
   s" pid"     CC-PID    CT-ROLE  64 CS-NONE    CT-SET
   s" ms"      CC-MS     CT-ROLE  64 CS-NONE    CT-SET
   s" ns"      CC-NS     CT-ROLE  64 CS-NONE    CT-SET
   s" tok"     CC-TOK    CT-ROLE  64 CS-NONE    CT-SET
   s" reg"     CC-REG    CT-ROLE  64 CS-NONE    CT-SET
   s" label"   CC-LABEL  CT-ROLE  64 CS-NONE    CT-SET
   s" va"      CC-VA     CT-ROLE  64 CS-NONE    CT-SET
   s" symidx"  CC-SYMIDX CT-ROLE  64 CS-NONE    CT-SET
   s" asm"     CC-ASM    CT-ROLE  64 CS-NONE    CT-SET
   s" img"     CC-IMG    CT-ROLE  64 CS-NONE    CT-SET
   s" snap"    CC-SNAP   CT-ROLE  64 CS-NONE    CT-SET
   s" f32"     CC-F32    CT-FLOAT 32 CS-NONE    CT-SET
   s" u16"     CC-U16    CT-INT   16 CS-UNSIGNED CT-SET ;

CT-INIT

\ A build's type table starts with CT-INIT's rows: a target declares its own
\ linear types, so a name hb declared is free there and none stays in hb.
CT-NAME-A-P CT-CAP-V CELL CTN STORE+
CT-NAME-U-P CT-CAP-V CELL CTN STORE+
CT-CLASS-P CT-CAP-V CELL CTN STORE+
CT-WIDTH-P CT-CAP-V CELL CTN STORE+
CT-SIGN-P CT-CAP-V CELL CTN STORE+
CT-PKG-A-P CT-CAP-V CELL CTN STORE+
CT-PKG-U-P CT-CAP-V CELL CTN STORE+
CT-STR-P CT-STR-CAP-V 1 CT-STR-U STORE+
LIN-NDECL 0 CELL-ROW+
ENTRIES-PENDING 0 CELL-ROW+

: CT-CLASS@ ( n -- n )
   cells CT-CLASS + @ ;

: CT-WIDTH@ ( n -- n )
   cells CT-WIDTH + @ ;

: CT-SIGN@ ( n -- n )
   cells CT-SIGN + @ ;

: CT-LIVE? ( n -- bool ) {: code:n :}
   code 0 > code CTN @ < and ;

: CT-INT? ( n -- bool )
   CT-CLASS@ CT-INT = ;

: CT-LINEAR? ( n -- bool )
   CT-CLASS@ CT-LINEAR = ;

: CT-NAME$ ( n -- str )
   dup CT-NAME-PTR
   swap cells CT-NAME-U + @ >str ;

: CT-PKG$ ( n -- str ) {: code:n :}
   code cells CT-PKG-A + @ CT-STR swap +
   code cells CT-PKG-U + @ >str ;

: CT-PKG! ( str n -- ) {: s:str code:n :}
   s CT-COPY {: off:n len:n :}
   off code cells CT-PKG-A + !
   len code cells CT-PKG-U + ! ;

: CT-NAME= ( str n -- bool ) {: s:str code:n :}
   code CT-NAME$ s STR:= ;

;package
package CHECKER-RESOLVE
public
\ The record a wordlist holds under a name, NULL-PTR for none. The lookup is a
\ dependency of the part that asks, as if its source spelled the name.
: WL-PROBE ( str n -- ^n ) {: s:str wid:n :}
   s wid COMPILE-READS:NAME+  s wid xref-search-wl ;
;package
package CHECK

\ A dictionary record's cell at a slot. No record is NULL-PTR, whose cells
\ would be read from the page at address 0, so reading one is rejected; a
\ caller that may hold no record tests for it first.
: DICT-CELL@ ( ^n n -- n )
   over NULL-PTR = IF
      s" E-XREF-NULL" REJECTION:OPEN
      s" a dictionary record read was given `XREF-NULL`, the record a failed lookup answers"
      REJECTION:EMIT-STR
      REJECTION:HELP
      s" test the lookup's answer with `XREF-FOUND?` before reading its record"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   cells + @ ;

: CK-REC-WID ( ^n -- n ) DICT-WORDLIST-SLOT DICT-CELL@ ;

global
1 constant CK-REC-PRIVATE-SLOT              \ a namespace row's private wid, 0 for none
2 constant CK-REC-FLAGS-SLOT                \ = xref.f XREF-FLAGS-SLOT
3 constant CK-REC-NAME-SLOT                 \ = xref.f XREF-NAME-SLOT
\ The facts text's offset from its DATA, 0 for none; in a linked image an
\ export's holds -1 minus its source's index instead (READ-BOUND).
4 constant CK-REC-FACTS-SLOT
private

\ The dictionary record at index IX; a record spans DICT-WORDLIST-SLOT and the
\ slots before it.
;package
package CHECKER-RESOLVE
EXPORT CHECK:DICT-CELL@
CAST: N>REC ( n -- ^n )
\ A DNAME-EXT record's name cell holds the byte address of its name.
CAST: REC-CELLS ( ^n -- ^^u8 )
: REC-AT ( n -- ^n ) DICT-WORDLIST-SLOT 1+ cells * dbase@ + N>REC ;
\ Every index from 0 names a record; -1 names none.
: REC>INDEX ( ^n -- n )
   {: rec:^ :}
   rec NULL-PTR = IF -1 EXIT THEN
   rec NULL-PTR - dbase@ - DICT-WORDLIST-SLOT 1+ cells / ;
: CK-REC-NAME$ ( ^n -- str )
   {: rec:^ :}
   rec CK-REC-FLAGS-SLOT DICT-CELL@ {: flags:n :}
   flags DNAME-LEN-MASK and {: u:n :}
   flags DNAME-EXT and 0 <> IF rec REC-CELLS CK-REC-NAME-SLOT ptr-field @ u >str EXIT THEN
   rec CK-REC-NAME-SLOT cells + BYTE-VIEW u >str ;
CAST: AS-VALUE ( n -- [ -- n ] )
\ A cell, not a local: a local bound after the body ran would read what it left.
variable VALUE-BASE   0 VALUE-BASE !
\ Whether the record is a live `constant`. A retired record or a package row
\ has a negative wordlist cell; a record with no code has a zero code cell.
: CONSTANT-REC? ( ^n -- bool )
   {: rec:^ :}
   rec NULL-PTR = IF RES-FALSE EXIT THEN
   rec DICT-WORDLIST-SLOT DICT-CELL@ 0 < IF RES-FALSE EXIT THEN
   rec 0 DICT-CELL@ 0= IF RES-FALSE EXIT THEN
   rec CK-REC-FLAGS-SLOT DICT-CELL@ DKIND:MASK and
   DKIND:VAL = ;
\ The value a stamped record's code pushes, entered at entry. The caller has
\ read the definer's stamp, so any other depth is the engine's own fault.
: CK-ENTRY-VALUE ( n -- n )
   {: entry:n :}
   depth VALUE-BASE !
   entry AS-VALUE execute
   depth VALUE-BASE @ 1 + <> IF
      s" checker: a stamped word left other than one value"
      EXIT-STATUS:INTERNAL die THEN ;
\ A constant's value and true; 0 and false for any other record.
: CK-REC-VALUE ( ^n -- n bool )
   {: rec:^ :}
   rec CONSTANT-REC? 0= IF 0 RES-FALSE EXIT THEN
   rec 0 DICT-CELL@ CK-ENTRY-VALUE RES-TRUE ;
;package
package CHECK

\ A new linear type `s` owned by package `ps` ("" for none).
: CT-LINEAR-SET ( str str -- ) {: s:str ps:str :}
   CTN @ {: code:n :}
   s code CT-LINEAR 64 CS-NONE CT-SET
   ps code CT-PKG!
   LIN-NDECL @ 1 + LIN-NDECL ! ;   \ un-gate the linear kind discipline

private
\ ndict@ at the open: records from here on are the build's, their facts in its space.
variable BUILD-FIRST   0 BUILD-FIRST !
\ hb's DP ceiling at the open: it bounds hb's records' facts while a build's
\ space is open, when DP-CEILING-CELL holds the build's.
variable HB-CEILING   0 HB-CEILING !
: IMAGE-BASE ( -- n ) data-base BOOT:IMAGE-BASE-CELL + @ ;
\ While a build's space is open the facts words hold each write for the linker:
\ a text laid then lands in DATA only if no earlier file of the build has it.
: BUILDING? ( -- bool ) IMAGE-BASE 0 <> ;
\ A linear type's type entry is named for the type, its text `linear pkg`, `-`
\ for none; a family's text starts with a number.
: HEAD$ ( -- str ) s" linear " ;
: ENTRY-PKG$ ( str -- str ) {: s:str :}
   HEAD$ STR:LEN {: hu:n :}
   s STR:DATA hu + s STR:LEN hu - >str {: p:str :}
   p s" -" STR:= IF p STR:DATA 0 >str EXIT THEN
   p ;

EXPORT CHECKER-RESOLVE:REC-AT

\ Record ix's own facts text, empty for none: bytes 32-39 hold its offset in the
\ DATA owning it, and a text outside that DATA dies: the kernel bounds only writes.
: FACTS@ ( n -- str )
   {: ix:n :}
   ix REC-AT CK-REC-FACTS-SLOT cells + @ {: off:n :}
   off 0 <= IF NULL-PTR BYTE-VIEW 0 >str EXIT THEN
   data-base BOOT:DP-CEILING-CELL + @ {: ceiling:n :}
   BUILDING? ix BUILD-FIRST @ >= and IF
      IMAGE-BASE ceiling
   ELSE
      data-base NULL-PTR -  BUILDING? IF HB-CEILING @ ELSE ceiling THEN
   THEN {: base:n top:n :}
   top base - {: size:n :}
   off CELL < off size >= or IF s" checker: facts text outside DATA" EXIT-STATUS:INTERNAL die THEN
   NULL-PTR BYTE-VIEW base + off + {: a:^ :}
   a CELL - CELL-VIEW @ {: u:n :}
   u 0 < u size off - > or IF s" checker: facts text outside DATA" EXIT-STATUS:INTERNAL die THEN
   a u >str ;

: LINEAR-TEXT? ( str -- bool ) {: s:str :}
   HEAD$ STR:LEN {: hu:n :}
   s STR:LEN hu < IF RES-FALSE EXIT THEN
   s STR:DATA hu >str HEAD$ STR:= ;

EXPORT CHECKER-RESOLVE:CK-REC-NAME$
EXPORT CHECKER-RESOLVE:REC>INDEX
EXPORT CHECKER-RESOLVE:xref-search-wl

EXPORT BOOT:TYPES-WL

\ The probe is no dependency of the part: the part that reads every pending entry
\ probes each one's name, which its source need not spell.
: LINEAR-ENTRY ( str -- n ) {: s:str :}
   TYPES-WL {: wid:n :}
   wid 0= IF -1 EXIT THEN
   s wid xref-search-wl {: rec:^ :}
   rec NULL-PTR = IF -1 EXIT THEN
   rec CK-REC-NAME$ s STR:= 0= IF -1 EXIT THEN
   rec REC>INDEX {: ix:n :}
   ix FACTS@ LINEAR-TEXT? 0= IF -1 EXIT THEN
   ix ;

\ The compile that wrote the entry checked the name.
: READ-LINEAR ( str -- n ) {: s:str :}
   s LINEAR-ENTRY {: ix:n :}
   ix -1 = IF 0 EXIT THEN
   CTN @ {: code:n :}
   s ix FACTS@ ENTRY-PKG$ CT-LINEAR-SET
   code ;

: CT-FIND ( str -- n ) {: s:str :}
   1 CT-I !
   begin CT-I @ CTN @ < while
      s CT-I @ CT-NAME= IF CT-I @ exit THEN
      CT-I @ 1 + CT-I !
   repeat
   ENTRIES-PENDING @ 0= IF 0 EXIT THEN
   s READ-LINEAR ;

: INT-FAM? ( n -- bool ) {: code:n :}
   code CT-INT? ;

: INT-WIDENS? ( n n -- bool ) {: got:n want:n :}
   got want = IF RES-TRUE EXIT THEN
   got INT-FAM? want INT-FAM? and 0= IF RES-FALSE EXIT THEN
   got CC-N = IF RES-TRUE EXIT THEN
   want CC-N = IF RES-TRUE EXIT THEN
   got CT-WIDTH@ want CT-WIDTH@ <= 0= IF RES-FALSE EXIT THEN
   got CT-SIGN@ CS-GENERIC = IF RES-TRUE EXIT THEN
   want CT-SIGN@ CS-GENERIC = IF RES-TRUE EXIT THEN
   got CT-SIGN@ want CT-SIGN@ = IF RES-TRUE EXIT THEN
   got CT-SIGN@ CS-UNSIGNED = want CT-SIGN@ CS-SIGNED = and
   got CT-WIDTH@ want CT-WIDTH@ < and ;

: UNIFY-WIDEN? ( -- bool )
   INPUT-KIND? IF RES-TRUE EXIT THEN
   UNIFY-KIND @ UK-COERCE = ;

: LIT-HI ( n -- n ) {: code:n :}
   code CC-U8 =  code CC-CHAR =  or IF 255 EXIT THEN
   code CC-U16 = IF 65535 EXIT THEN
   code CC-U32 = IF 4294967295 EXIT THEN
   -1 ;

: LIT-FITS? ( n -- bool ) {: want:n :}
   CUR-LIT @ 0= IF RES-TRUE EXIT THEN
   want LIT-HI {: hi:n :}
   hi 0 < IF RES-TRUE EXIT THEN
   CUR-LIT @ CP-ID {: v:n :}
   v 0 >=  v hi <=  and IF RES-TRUE EXIT THEN
   v LIT-V !  want LIT-T !  -1 LIT-HIT !
   RES-FALSE ;

\ A pointee or a phantom argument (CUR-STRICT) admits neither relaxation: its
\ type is part of the identity of the pointer or family that names it, and `n`
\ is the generic stack cell, not a wildcard.
: CON-OK? ( n n -- bool ) {: t1:n t2:n :}
   t1 PAY t2 PAY = IF RES-TRUE EXIT THEN
   CUR-STRICT @ 0 <> IF RES-FALSE EXIT THEN
   UNIFY-WIDEN? IF
      t2 PAY LIT-FITS? 0= IF RES-FALSE EXIT THEN
      t1 PAY t2 PAY INT-WIDENS? EXIT
   THEN
   t1 PAY CC-N = t2 PAY INT-FAM? and IF RES-TRUE EXIT THEN
   t2 PAY CC-N = t1 PAY INT-FAM? and IF RES-TRUE EXIT THEN
   RES-FALSE ;

: ATOM-OK? ( n n -- bool ) {: t1:n t2:n :}
   t1 ATOM>K t2 ATOM>K <> IF RES-FALSE EXIT THEN
   t1 ATOM>K 0 < IF RES-FALSE EXIT THEN              \ rigid template slot -> never unify
   t1 ATOM>A t1 ATOM>U >str t2 ATOM>A t2 ATOM>U >str STR:= ;

: FRESH-REGION-NAME? ( str -- bool ) {: name:str :}
   name STR:LEN 7 < IF RES-FALSE EXIT THEN
   name STR:DATA 7 >str s" region-" STR:= ;

: FRESH-REGION-TEMPLATE? ( n -- bool ) {: term:n :}
   term T-RES {: t:n :}
   t TAG T-ATOM <> IF RES-FALSE EXIT THEN
   t ATOM>K 0 >= IF RES-FALSE EXIT THEN
   t ATOM>A t ATOM>U >str FRESH-REGION-NAME? ;

64 constant FO-INIT-CAP
create FO-BOOT FO-INIT-CAP cells allot
PERSISTED-PTR-VARIABLE FO-P
variable FO-CAP
FO-BOOT FO-P !  FO-INIT-CAP FO-CAP !

: FO-ENSURE ( n -- ) {: need:n :}
   need FO-CAP @ <= IF EXIT THEN
   FO-CAP @ BEGIN dup need < WHILE 2 * REPEAT {: cap:n :}
   FO-P @ FO-CAP @ cells cap cells ARENA-BYTES-GROW FO-P !
   cap FO-CAP ! ;

: FO-RESET ( -- )
   FO-P @ 0 FO-CAP @ ARENA-CELLS-ZERO ;

: FO-MATCH? ( n n -- bool )
   {: id:n idx:n :}
   idx cells FO-P @ + @ {: prior:n :}
   prior 0= 0= IF prior id = EXIT THEN
   0 0= 0=
   FO-CAP @ 0 ?do
      i cells FO-P @ + @ id = or
   loop
   IF 0 0= 0= EXIT THEN
   id idx cells FO-P @ + !
   0 0= ;

$2000 constant TWALK-MAX-DEPTH

global
\ The deepest effect a record holds: per level a walk keeps at most two data
\ cells, two return cells and one loop frame, and half of each stack stays free.
STACK-ABI:BOOT-BYTES 1 cells / 4 /
STACK-ABI:RETURN-CELLS 4 / min
STACK-ABI:LOOP-FRAMES 2 / min constant EFFECT-DEPTH-MAX
private
variable TWALK-D
: TWALK-RESET ( -- ) 0 TWALK-D !  TWALK-GEN @ 1 + TWALK-GEN ! ;
: TWALK-DEEPER ( -- )
   TWALK-D @ 1 + dup TWALK-D !
   TWALK-MAX-DEPTH > IF
      s" checker: term walk too deep (cyclic term)" EXIT-STATUS:INTERNAL die
   THEN ;
: TWALK-SHALLOWER ( -- ) TWALK-D @ 1 - TWALK-D ! ;

\ A walk stamps a param term only after its arguments' visit finished without
\ an early exit, so a repeat visit in that context answers as that one did.
: TWALK-PASSED? ( n n -- bool ) {: x:n ctx:n :}
   x PAY {: pid:n :}
   pid cells PARAMWG + @ TWALK-GEN @ =  pid cells PARAMWC + @ ctx =  and ;
: TWALK-PASS ( n n -- ) {: x:n ctx:n :}
   x PAY {: pid:n :}
   TWALK-GEN @ pid cells PARAMWG + !  ctx pid cells PARAMWC + ! ;
\ The context this walk passed x with; -1 when it has not.
: TWALK-CTX ( n -- n ) {: x:n :}
   x PAY {: pid:n :}
   pid cells PARAMWG + @ TWALK-GEN @ <> IF -1 EXIT THEN
   pid cells PARAMWC + @ ;

\ Whether t holds v (any? false: the occurs check) or any unresolved variable;
\ rep skips variables no layout depends on: scopes, fixed read views, quotations.
: TYPE-VAR-WALK ( n n bool bool -- bool ) {: v:n t:n any:bool rep:bool :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE v swap any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT
      dup ISROW IF drop any ELSE drop RES-FALSE THEN
      EXIT
   THEN
   dup ISROW IF drop any EXIT THEN
   drop
   t T-RES {: x:n :}
   x TAG T-VAR = IF any IF
      rep x PAY TVK@ dup TVK-SCOPE = swap TVK-REGION = or and 0=
      ELSE x PAY v = THEN EXIT THEN
   x TAG T-SCOPE = IF
      v x SCOPE-PARENT@ any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      v x SCOPE-SECOND@ any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF v x STALE>INNER any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF v x PTR>INNER any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-FORALL = IF
      v x F>PARENT any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      v x F>SECOND any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      v x F>BODY any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      rep IF RES-FALSE EXIT THEN
      \ A block part is no type argument: an unbound one leaves the type closed.
      v x Q>DIN any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      v x Q>DOUT any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      v x Q>RIN any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      v x Q>ROUT any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER
      EXIT
   THEN
   x TAG T-PARAM = IF
      rep IF
         x PARAM>FAM C2-READ-FAM @ =
         x PARAM>FAM C2-MUT-FAM @ = or IF RES-FALSE EXIT THEN
      THEN
      0 BEGIN dup x PARAM>ARGC < WHILE       \ data-stack index (RECURSE-safe)
         x over PARAM>ARG                    \ ( i arg )
         v swap any rep TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
      RES-FALSE EXIT
   THEN
   RES-FALSE ;
: TYPE-VAR?* ( n n bool -- bool ) RES-FALSE TYPE-VAR-WALK ;
: TY-OCC? ( n n -- bool ) TWALK-RESET RES-FALSE TYPE-VAR?* ;
: TYPE-CLOSED? ( n -- bool ) TWALK-RESET 0 swap RES-TRUE TYPE-VAR?* 0= ;
: TYPE-REP-CLOSED? ( n -- bool ) TWALK-RESET 0 swap RES-TRUE RES-TRUE TYPE-VAR-WALK 0= ;

: READ-VIEW? ( n -- bool )
   T-UNSTALE dup TAG T-PARAM <> IF drop RES-FALSE EXIT THEN
   PARAM>FAM C2-READ-FAM @ = ;

: MUT-VIEW? ( n -- bool )
   T-UNSTALE dup TAG T-PARAM <> IF drop RES-FALSE EXIT THEN
   PARAM>FAM C2-MUT-FAM @ = ;

: RECORDS? ( n -- bool )
   T-UNSTALE dup TAG T-PARAM <> IF drop RES-FALSE EXIT THEN
   PARAM>FAM C2-RECORDS-FAM @ = ;

\ Scopes travel with the whole type: phantom wrappers, quotation rows and block parts. Linear
\ ownership is a separate fact: a copied shared view keeps its scopes and copies no owner.
: SCOPED-TYPE?* ( n -- bool ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-FALSE EXIT
   THEN drop
   t T-RES {: x:n :}
   x ISVAR IF x PAY TVK@ dup TVK-SCOPE = swap TVK-REGION = or EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-BVAR = x TAG T-SCOPE = or IF RES-TRUE EXIT THEN
   x TAG T-FORALL = IF
      x F>PARENT dup 0 <> IF
         TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      ELSE drop THEN
      x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>BLOCK T-RES TAG T-SCOPE = IF RES-TRUE EXIT THEN
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x READ-VIEW? x MUT-VIEW? or x LOAN-FIELD? or x ROOT-REGION? or IF RES-TRUE EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;
: SCOPED-TYPE? ( n -- bool ) TWALK-RESET SCOPED-TYPE?* ;

: SCHEME-TYPE?* ( n -- bool ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-FALSE EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-FORALL = IF RES-TRUE EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;
: SCHEME-TYPE? ( n -- bool ) TWALK-RESET SCHEME-TYPE?* ;

SCRATCH{
variable SCOPE-HIT       \ 1 = scoped storage, 2 = scope used as a value type, 3 = a quotation's block part,
\ 4 = a stored type may hold a linear value, 5 = it hands out an atom or a width
variable QUOT-HIT        \ true when the last NO-SCOPE? walk failed at a quotation's block part
}SCRATCH

\ Storage constrains the complete pointee, including unresolved quotation rows.
\ The restriction survives generic helpers: each later binding must preserve it.
: NO-SCOPE?* ( n -- bool ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         P>REST R-RES
      REPEAT
      dup ISROW IF PAY NSCOPE-RAISE ELSE drop THEN
      RES-TRUE EXIT
   THEN
   dup ISROW IF PAY NSCOPE-RAISE RES-TRUE EXIT THEN drop
   t T-RES {: x:n :}
   x ISVAR IF
      x PAY TVK@ TVK-SCOPE = IF RES-FALSE EXIT THEN
      \ A region names where an allocation lives, so memory may hold it.
      x PAY TVK@ TVK-REGION = IF RES-TRUE EXIT THEN
      x PAY NSCOPE-RAISE RES-TRUE EXIT
   THEN
   x READ-VIEW? x MUT-VIEW? or IF RES-FALSE EXIT THEN
   x TAG T-BVAR = x TAG T-SCOPE = or IF RES-FALSE EXIT THEN
   x TAG T-FORALL = IF RES-FALSE EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>BLOCK T-RES dup ISVAR IF PAY NSCOPE-RAISE ELSE drop -1 QUOT-HIT ! RES-FALSE EXIT THEN
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-TRUE ;
: NO-SCOPE? ( n -- bool ) TWALK-RESET 0 QUOT-HIT ! NO-SCOPE?* ;
: STORE-HIT ( -- n ) QUOT-HIT @ IF 3 ELSE 1 THEN ;
: NO-SCOPE-PTR? ( n -- bool )
   T-RES dup TAG T-PTR <> IF drop RES-TRUE EXIT THEN
   PTR>INNER NO-SCOPE? ;

SCRATCH{
variable QUOT-STATE   \ the NSCOPE state KEEP-QUOTS* gives each block
}SCRATCH
\ A kept quotation may outlive its caller, so its block reads no local. A signature with
\ no body counts each as kept; one whose body is left to the run leaves each.
: KEEP-QUOTS* ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>BLOCK T-RES dup ISVAR IF PAY QUOT-STATE @ NSCOPE-RAISE-TO ELSE drop THEN
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x 0 TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      x 0 TWALK-PASS
   THEN ;
: KEEP-QUOTS ( n -- ) NS-KEPT QUOT-STATE !  TWALK-RESET KEEP-QUOTS* ;
: LEAVE-QUOTS ( n -- ) NS-LEFT QUOT-STATE !  TWALK-RESET KEEP-QUOTS* ;

\ A quotation type written inside a quotation type is kept at every depth: only
\ a word's own parameter and a literal's own input are judged by a body.
: KEEP-INNER* ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      TWALK-DEEPER
      x Q>DIN KEEP-QUOTS*  x Q>DOUT KEEP-QUOTS*
      x Q>RIN KEEP-QUOTS*  x Q>ROUT KEEP-QUOTS*
      TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      \ Context 1: KEEP-QUOTS* stamps 0 under this walk's TWALK-RESET.
      x 1 TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      x 1 TWALK-PASS
   THEN ;
: KEEP-INNER ( n -- )
   dup 0= IF drop EXIT THEN
   NS-KEPT QUOT-STATE !  TWALK-RESET KEEP-INNER* ;


: E-AK-SAME? ( n n -- bool ) {: t1:n t2:n :}
   t1 ATOM>K t2 ATOM>K <> IF RES-FALSE EXIT THEN
   t1 ATOM>A t1 ATOM>U >str t2 ATOM>A t2 ATOM>U >str STR:= ;
: FB-MINT ( n -- n ) {: name:n :}
   name ATOM>A name ATOM>U >str  name ATOM>A name ATOM>U >str RIGID-AK-MINT  MK-ATOM-K ;

;package
package CHECKER-QUOT-FRESH
EXPORT CHECKER-REG:SCRATCH{
EXPORT CHECKER-REG:}SCRATCH

SCRATCH{
PTR-VARIABLE LIST-P   variable LIST-CAP   variable LIST-N
PTR-VARIABLE PAIR-P   variable PAIR-CAP   variable PAIR-N   \ one execution's (own, new) pairs
PTR-VARIABLE TAILS-P  variable TAILS-CAP  variable TAILS-N  \ one instantiation's (tail, copy) pairs
}SCRATCH
EXPORT CHECK:ATOM>K
EXPORT CHECK:ATOMK
EXPORT CHECK:ATOMN
EXPORT CHECK:E-AK-SAME?
EXPORT CHECK:FB-MINT
EXPORT CHECK:MK-PARAM
EXPORT CHECK:MK-PTR
EXPORT CHECK:MK-QUOT
EXPORT CHECK:MK-STALE
EXPORT CHECK:P-COPY
EXPORT CHECK:P-TYPE!
EXPORT CHECK:P>REST
EXPORT CHECK:P>TYPE
EXPORT CHECK:PARAM-SCR
EXPORT CHECK:PARAM-SCR+
EXPORT CHECK:PARAM-SCR-N
EXPORT CHECK:PARAM>ARG
EXPORT CHECK:PARAM>ARGC
EXPORT CHECK:PARAM>FAM
EXPORT CHECK:PARAM>HID
EXPORT CHECK:PARAM>NAME-A
EXPORT CHECK:PARAM>NAME-U
EXPORT CHECK:PARAMHID
EXPORT CHECK:PAY
EXPORT CHECK:PTR>INNER
EXPORT CHECK:Q-BLOCK!
EXPORT CHECK:Q-FACTS!
EXPORT CHECK:Q>BLOCK
EXPORT CHECK:Q>DIN
EXPORT CHECK:Q>DOUT
EXPORT CHECK:Q>FACTS
EXPORT CHECK:Q>RIN
EXPORT CHECK:Q>ROUT
EXPORT CHECK:Q>XDFIELD
EXPORT CHECK:Q>XRFIELD
EXPORT CHECK:QX!
EXPORT CHECK:R-RES
EXPORT CHECK:SR-GROW
EXPORT CHECK:STALE-NEW
EXPORT CHECK:STALE-ROW-CATCH
EXPORT CHECK:STALE-ROW?
EXPORT CHECK:STALE>INNER
EXPORT CHECK:T-RES
EXPORT CHECK:TAG
EXPORT CHECK:TWALK-DEEPER
EXPORT CHECK:TWALK-RESET
EXPORT CHECK:TWALK-SHALLOWER
: LIST+ ( n -- )
   LIST-N @ 1+ LIST-CAP @ > IF
      LIST-CAP @ 2 * 16 max {: nc:n :}
      LIST-P @ LIST-CAP @ cells nc cells SR-GROW LIST-P !
      nc LIST-CAP !
   THEN
   LIST-N @ cells LIST-P @ + !
   LIST-N @ 1+ LIST-N ! ;
: LISTED? ( n -- bool ) {: t:n :}
   t ATOM>K 0 <= IF RES-FALSE EXIT THEN
   0 BEGIN dup LIST-N @ < WHILE
      dup cells LIST-P @ + @ t E-AK-SAME? IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;


\ Whether input type or row t carries identity a outside a nested quotation, as
\ E-AK-BIND binds a direct call's plain inputs and never into a quotation.
: HOLDS? ( n n -- bool ) {: a:n t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         a over P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-FALSE EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-ATOM = IF x a E-AK-SAME? EXIT THEN
   x TAG T-PTR = IF a x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF a x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG a swap TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;


\ List each rigid identity in type or row t, inside nested quotations too, unless
\ quotation q's inputs carry it (HOLDS?): the caller's.
: OUT* ( n n -- ) {: q:n t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         q over P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-ATOM = IF
      x ATOM>K 0 <= IF EXIT THEN
      x LISTED? IF EXIT THEN
      x q Q>DIN HOLDS? x q Q>RIN HOLDS? or IF EXIT THEN
      x LIST+ EXIT
   THEN
   x TAG T-QUOT = IF
      q x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      q x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      q x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      q x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      EXIT
   THEN
   x TAG T-PTR = IF q x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF q x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG q swap TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
   THEN ;


: HELD* ( n -- n ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         dup 0 <> IF nip EXIT THEN drop
         P>REST R-RES
      REPEAT drop 0 EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-ATOM = IF x LISTED? IF x EXIT THEN 0 EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         dup 0 <> IF nip EXIT THEN drop
         1 +
      REPEAT drop
   THEN
   0 ;


: NEW ( n -- n ) {: a:n :}
   0 BEGIN dup PAIR-N @ < WHILE
      dup 2 * cells PAIR-P @ + @ a E-AK-SAME? IF 2 * 1+ cells PAIR-P @ + @ EXIT THEN
      1 +
   REPEAT drop 0 ;
: PAIR+ ( n -- ) {: a:n :}
   PAIR-N @ 1+ PAIR-CAP @ > IF
      PAIR-CAP @ 2 * 8 max {: nc:n :}
      PAIR-P @ PAIR-CAP @ 2 * cells nc 2 * cells SR-GROW PAIR-P !
      nc PAIR-CAP !
   THEN
   a PAIR-N @ 2 * cells PAIR-P @ + !
   a FB-MINT PAIR-N @ 2 * 1+ cells PAIR-P @ + !
   PAIR-N @ 1+ PAIR-N ! ;


\ Pair each listed identity in type or row t, and one level into a quotation's
\ rows when deep; one renewed on an input is a new identity no value holds.
: OWN* ( n bool -- ) {: t:n deep:bool :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE deep TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-ATOM = IF
      x LISTED? IF x NEW 0= IF x PAIR+ THEN THEN EXIT
   THEN
   x TAG T-QUOT = IF
      deep 0= IF EXIT THEN
      x Q>DIN RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER
      EXIT
   THEN
   x TAG T-PTR = IF x PTR>INNER deep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF x STALE>INNER deep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG deep TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
   THEN ;


\ Where type or row t holds identity a: 1 where OWN* reaches when own, 2 inside
\ a quotation it leaves closed, 3 at both, 0 nowhere.
: SITES ( n n bool bool -- n ) {: a:n t:n own:bool deep:bool :}
   t 0= IF 0 EXIT THEN
   t R-RES dup TAG S-PUSH = IF
      0 swap BEGIN dup TAG S-PUSH = WHILE
         a over P>TYPE own deep TWALK-DEEPER RECURSE TWALK-SHALLOWER rot or swap
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-ATOM = IF
      x a E-AK-SAME? 0= IF 0 EXIT THEN
      own IF 1 ELSE 2 THEN EXIT
   THEN
   x TAG T-QUOT = IF
      own deep and {: in:bool :}
      a x Q>DIN in RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER
      a x Q>DOUT in RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER or
      a x Q>RIN in RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER or
      a x Q>ROUT in RES-FALSE TWALK-DEEPER RECURSE TWALK-SHALLOWER or
      EXIT
   THEN
   x TAG T-PTR = IF a x PTR>INNER own deep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF a x STALE>INNER own deep TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG a swap own deep TWALK-DEEPER RECURSE TWALK-SHALLOWER rot or swap
         1 +
      REPEAT drop EXIT
   THEN
   0 ;
\ The SITES of identity a in rows din dout rin rout, read as START reads them.
: ROW-SITES ( n n n n n -- n ) {: a:n din:n dout:n rin:n rout:n :}
   TWALK-RESET
   a din RES-TRUE RES-TRUE SITES  a dout RES-TRUE RES-FALSE SITES or
   a rin RES-TRUE RES-TRUE SITES or  a rout RES-TRUE RES-FALSE SITES or ;
: CALLED-ATOM ( n n n n n -- ) {: a:n din:n dout:n rin:n rout:n :}
   a LISTED? IF EXIT THEN
   a din dout rin rout ROW-SITES 2 = IF a LIST+ THEN ;


: ARGS-SAME? ( n n -- bool ) {: x:n base:n :}
   0 BEGIN dup x PARAM>ARGC < WHILE
      dup base + cells PARAM-SCR + @  over x swap PARAM>ARG <> IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop RES-TRUE ;

: REPUSH ( n n n n -- n ) {: t:n r:n rest:n ty:n :}
   rest r P>REST =  ty r P>TYPE = and IF t EXIT THEN
   r rest P-COPY {: node:n :}
   ty node P-TYPE!
   node ;

: REQUOT ( n n n n n n -- n ) {: t:n x:n din:n dout:n rin:n rout:n :}
   din x Q>DIN =  dout x Q>DOUT = and  rin x Q>RIN = and  rout x Q>ROUT = and IF t EXIT THEN
   din dout rin rout MK-QUOT {: copy:n :}
   x Q>BLOCK copy Q-BLOCK!
   copy x Q>XDFIELD x Q>XRFIELD QX!
   x Q>FACTS copy Q-FACTS!
   copy ;


: TAIL-MAP ( n -- n ) {: t:n :}   \ tail t's copy, 0 when it has none
   0 BEGIN dup TAILS-N @ < WHILE
      dup 2 * cells TAILS-P @ + @ t = IF 2 * 1+ cells TAILS-P @ + @ EXIT THEN
      1 +
   REPEAT drop 0 ;
: TAIL-MAP+ ( n n -- ) {: old:n new:n :}   \ map tail old to its copy new
   TAILS-N @ 1+ TAILS-CAP @ > IF
      TAILS-CAP @ 2 * 8 max {: nc:n :}
      TAILS-P @ TAILS-CAP @ 2 * cells nc 2 * cells SR-GROW TAILS-P !
      nc TAILS-CAP !
   THEN
   old TAILS-N @ 2 * cells TAILS-P @ + !
   new TAILS-N @ 2 * 1+ cells TAILS-P @ + !
   TAILS-N @ 1+ TAILS-N ! ;
: TAIL-COPY? ( n -- bool ) {: t:n :}   \ whether row t resolves to a copy
   0 BEGIN dup TAILS-N @ < WHILE
      dup 2 * 1+ cells TAILS-P @ + @ R-RES t = IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;


\ Type or row t with each paired identity renewed and each mapped tail renamed
\ at every depth; a stale row over a renamed tail maps to one copy, catch kept.
: RENEW* ( n -- n ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      t swap  dup P>REST RECURSE  over P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
      REPUSH EXIT
   THEN
   dup TAIL-MAP dup 0 <> IF nip EXIT THEN drop
   dup STALE-ROW? IF
      dup STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER
      over STALE>INNER over = IF 2drop t EXIT THEN
      over STALE-ROW-CATCH STALE-NEW  tuck TAIL-MAP+ EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-ATOM = IF x NEW dup 0= IF drop t THEN EXIT THEN
   x TAG T-PTR = IF
      x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER {: in:n :}
      in x PTR>INNER = IF t EXIT THEN
      in MK-PTR EXIT
   THEN
   x TAG T-STALE = IF
      x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER {: in:n :}
      in x STALE>INNER = IF t EXIT THEN
      in MK-STALE EXIT
   THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER {: din:n :}
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER {: dout:n :}
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER {: rin:n :}
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER {: rout:n :}
      t x din dout rin rout REQUOT EXIT
   THEN
   x TAG T-PARAM <> IF t EXIT THEN
   PARAM-SCR-N @ {: base:n :}
   0 BEGIN dup x PARAM>ARGC < WHILE
      x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER PARAM-SCR+
      1 +
   REPEAT drop
   x base ARGS-SAME? IF base PARAM-SCR-N !  t EXIT THEN
   base x PARAM>NAME-A x PARAM>NAME-U >str x PARAM>FAM MK-PARAM {: copy:n :}
   x PARAM>HID copy PAY cells PARAMHID + !
   copy ;


: CLEAR ( -- ) 0 LIST-N ! ;
: MARK ( n -- ) {: q:n :}
   TWALK-RESET
   q q Q>DIN OUT*  q q Q>DOUT OUT*  q q Q>RIN OUT*  q q Q>ROUT OUT* ;
\ The first listed identity t holds outside a quotation, 0 for none: a binding
\ to t would take it out of its quotation.
: HELD ( n -- n ) {: t:n :}
   LIST-N @ 0= IF 0 EXIT THEN
   TWALK-RESET t HELD* ;
: UNLIST ( -- ) 0 PAIR-N !  0 TAILS-N ! ;
: START ( n -- ) {: q:n :}
   UNLIST
   LIST-N @ 0= IF EXIT THEN
   TWALK-RESET
   q Q>DIN RES-TRUE OWN*  q Q>DOUT RES-FALSE OWN*
   q Q>RIN RES-TRUE OWN*  q Q>ROUT RES-FALSE OWN* ;
\ RENEW* of t; t itself when nothing is paired or copied.
: RENEW ( n -- n ) {: t:n :}
   PAIR-N @ 0=  TAILS-N @ 0= and IF t EXIT THEN
   TWALK-RESET t RENEW* ;
\ List each identity a direct call minted that its rows hold only in quotations
\ its execution leaves closed.
: CALLED ( n n n n n -- ) {: mark:n din:n dout:n rin:n rout:n :}
   ATOMN @ mark ?do
      i cells ATOMK + @ 0 > IF
         i TAG-SHIFT lshift T-ATOM or din dout rin rout CALLED-ATOM
      THEN
   loop ;
\ Whether identity a, bound to a declared fresh name, is listed exactly when the
\ signature rows hold it only inside quotations, which mint it per execution.
: FITS? ( n n n n n -- bool ) {: a:n din:n dout:n rin:n rout:n :}
   a din dout rin rout ROW-SITES 2 = IF a LISTED? EXIT THEN
   a LISTED? 0= ;
;package
package CHECK


\ A var that would bind or consume a layout cell outside a transport step fails
\ closed in U-TYPE unless LAYOUT-BLOCK? admits the pairing; only a var, con, ptr
\ or atom pairing reaches this guard.
: LAYOUT-PARAM? ( n -- bool ) {: t:n :}
   t T-UNSTALE {: r:n :}                    \ a stale cell is still a cell of its family
   r TAG T-PARAM <> IF RES-FALSE EXIT THEN
   r PARAM>FAM dup 0 < IF drop RES-FALSE EXIT THEN
   TFAM-LAYOUT?* ;
: LAYOUT-EITHER? ( n n -- bool ) {: t1:n t2:n :}
   t1 LAYOUT-PARAM? IF RES-TRUE EXIT THEN
   t2 LAYOUT-PARAM? ;

: ATOM-HIT? ( n -- bool ) TAG T-ATOM = ;
: WIDTH-FAM? ( n -- bool ) {: fam:n :}
   fam WIDTH-FAM @ =  fam WIDTH-IN-FAM @ =  or ;
: WIDTH-HIT? ( n -- bool ) {: t:n :}
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t PARAM>FAM WIDTH-FAM? ;
\ A pointer or a quotation asserts that a cell is an address or code, which no
\ check can see: a class mint, declared only where its package's own words are
\ its callers.
: MINT-HIT? ( n -- bool ) {: t:n :}
   t TAG T-PTR =  t TAG T-QUOT =  or ;
\ One row per layout instance the walk has expanded and the sign it was reached
\ at. Row i's head cell is bucket i; a link is a row plus one, 0 ends a chain.
SCRATCH{
PTR-VARIABLE CAST-SEEN-P   variable CAST-SEEN-CAP   variable CAST-SEEN-N
}SCRATCH
5 constant CAST-SEEN-ROW
: CAST-SEEN-CELL ( n n -- ^n )
   swap CAST-SEEN-ROW * + cells CAST-SEEN-P @ + ;
: CAST-SEEN-TERM ( n -- ^n ) 0 CAST-SEEN-CELL ;
: CAST-SEEN-SIGN ( n -- ^n ) 1 CAST-SEEN-CELL ;
: CAST-SEEN-HASH ( n -- ^n ) 2 CAST-SEEN-CELL ;
: CAST-SEEN-NEXT ( n -- ^n ) 3 CAST-SEEN-CELL ;
: CAST-SEEN-HEAD ( n -- ^n ) 4 CAST-SEEN-CELL ;
\ CAST-SEEN+ adds one row at a time, so CAST-SEEN-CAP doubles from 64 and the
\ mask reaches every bucket.
: CAST-SEEN-BKT ( n -- ^n ) CAST-SEEN-CAP @ 1 - and CAST-SEEN-HEAD ;
: CAST-SEEN-LINK ( n -- ) {: i:n :}
   i CAST-SEEN-HASH @ CAST-SEEN-BKT {: b:^ :}
   b @ i CAST-SEEN-NEXT !
   i 1 + b ! ;
: CAST-SEEN-REHASH ( -- )
   CAST-SEEN-CAP @ 0 ?do 0 i CAST-SEEN-HEAD ! loop
   CAST-SEEN-N @ 0 ?do i CAST-SEEN-LINK loop ;
: CAST-WALK-RESET ( -- )
   TWALK-RESET
   CAST-SEEN-N @ 0 ?do 0 i CAST-SEEN-HASH @ CAST-SEEN-BKT ! loop
   0 CAST-SEEN-N ! ;
\ Hashes what CAST-SAME-INSTANCE? and the sign compare.
: CAST-INST-HASH ( n n -- n ) {: t:n sign:n :}
   FNV:BASIS sign FNV:STEP  t PARAM>FAM FNV:STEP
   t PARAM>ARGC 0 ?do t i PARAM>ARG FNV:STEP loop ;
: CAST-SAME-INSTANCE? ( n n -- bool ) {: a:n b:n :}
   a PARAM>FAM b PARAM>FAM <> IF RES-FALSE EXIT THEN
   a PARAM>ARGC b PARAM>ARGC <> IF RES-FALSE EXIT THEN
   0 BEGIN dup a PARAM>ARGC < WHILE
      a over PARAM>ARG  over b swap PARAM>ARG  <> IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop RES-TRUE ;
0 constant CAST-NEG
1 constant CAST-POS
2 constant CAST-BOTH
\ Set on a layout argument's walk: its members reach each by-value use.
4 constant CAST-ARG
: CAST-FLIP ( n -- n )
   {: sign:n :}
   sign CAST-ARG invert and
   dup CAST-NEG = IF drop CAST-POS ELSE
      dup CAST-POS = IF drop CAST-NEG THEN
   THEN
   sign CAST-ARG and or ;
: CAST-SEEN-ROW? ( n n n -- bool ) {: i:n t:n sign:n :}
   i CAST-SEEN-SIGN @ sign <> IF RES-FALSE EXIT THEN
   i CAST-SEEN-TERM @ t CAST-SAME-INSTANCE? ;
: CAST-SEEN? ( n n -- bool ) {: t:n sign:n :}
   CAST-SEEN-N @ 0= IF RES-FALSE EXIT THEN
   t sign CAST-INST-HASH CAST-SEEN-BKT @
   BEGIN dup 0 <> WHILE
      1 - dup t sign CAST-SEEN-ROW? IF drop RES-TRUE EXIT THEN
      CAST-SEEN-NEXT @
   REPEAT drop RES-FALSE ;
: CAST-SEEN+ ( n n -- ) {: t:n sign:n :}
   CAST-SEEN-N @ {: i:n :}
   CAST-SEEN-CAP @ {: cap:n :}
   CAST-SEEN-P CAST-SEEN-CAP i 1 + CAST-SEEN-ROW ARENA-ROWS-ENSURE
   t i CAST-SEEN-TERM !  sign i CAST-SEEN-SIGN !
   t sign CAST-INST-HASH i CAST-SEEN-HASH !
   i 1 + CAST-SEEN-N !
   CAST-SEEN-CAP @ cap = IF i CAST-SEEN-LINK EXIT THEN
   CAST-SEEN-REHASH ;
\ A destination position introduces unless negative; consumed rows flip the sign
\ and a pointee counts at both. Cell-family arguments and row bases yield none.
\ A layout argument is walked with CAST-ARG set.
: CAST-INTRO* ( n n [ n n -- bool ] -- bool ) {: t0:n sign:n hit :}
   t0 R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE sign hit TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT
   THEN
   ISROW IF RES-FALSE EXIT THEN
   t0 T-RES {: t:n :}
   sign CAST-ARG invert and CAST-NEG <> IF t sign hit execute IF RES-TRUE EXIT THEN THEN
   t TAG T-PTR = IF t PTR>INNER CAST-BOTH sign CAST-ARG and or hit TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-STALE = IF t STALE>INNER sign hit TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-QUOT = IF
      t Q>DIN sign CAST-FLIP hit TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      t Q>RIN sign CAST-FLIP hit TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      t Q>DOUT sign hit TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      t Q>ROUT sign hit TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   t LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
   t sign CAST-SEEN? IF RES-FALSE EXIT THEN
   t sign CAST-SEEN+
   0 BEGIN dup t PARAM>ARGC < WHILE               \ data-stack index (RECURSE-safe)
      t over PARAM>ARG sign CAST-ARG or hit TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop
   t TFAM-MEMBERS-XT sign hit TWALK-DEEPER RECURSE TWALK-SHALLOWER ;
: CAST-INTRO? ( n n [ n n -- bool ] -- bool ) CAST-WALK-RESET CAST-INTRO* ;
: CAST-INTRODUCES? ( n [ n n -- bool ] -- bool ) {: t:n hit :} t CAST-POS hit CAST-INTRO? ;
\ Two rows are the same stack only if they share this tail.
: ROW-TAIL ( n -- n )
   R-RES BEGIN dup TAG S-PUSH = WHILE P>REST R-RES REPEAT ;
\ Whether term t may hold a linear value; it fails closed, as a cast is an
\ authority boundary, and with split counts a quotation whose tails differ.
: CAST-MAY-LINEAR* ( n bool -- bool ) {: t0:n split:bool :}
   t0 R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE split TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT
   THEN
   ISROW IF RES-FALSE EXIT THEN
   t0 T-RES {: t:n :}
   t TAG T-VAR = IF
      t PAY NLINEAR@ IF RES-FALSE EXIT THEN
      t PAY TVK@ dup TVK-SCOPE = swap TVK-REGION = or 0= EXIT
   THEN
   t TAG T-CON = IF t PAY CT-LINEAR? EXIT THEN
   t TAG T-PTR = IF t PTR>INNER split TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-STALE = IF t STALE>INNER split TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-QUOT = IF
      split IF
         t Q>DIN ROW-TAIL t Q>DOUT ROW-TAIL <> IF RES-TRUE EXIT THEN
         t Q>RIN ROW-TAIL t Q>ROUT ROW-TAIL <> IF RES-TRUE EXIT THEN
      THEN
      t Q>DIN split TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      t Q>DOUT split TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      t Q>RIN split TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      t Q>ROUT split TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   t TAG T-PARAM = IF
      t PARAM>FAM dup 0 < IF drop RES-TRUE EXIT THEN
      TFAM-CON-LIN-XT IF RES-TRUE EXIT THEN
      t LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
      t CAST-POS CAST-SEEN? IF RES-FALSE EXIT THEN  t CAST-POS CAST-SEEN+
      0 BEGIN dup t PARAM>ARGC < WHILE
         t over PARAM>ARG split TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
      t TFAM-MEMBERS-XT split TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   RES-FALSE ;
: CAST-MAY-LINEAR? ( n bool -- bool ) CAST-WALK-RESET CAST-MAY-LINEAR* ;
\ Whether term t holds a row variable the signature names; a quotation's
\ unnamed tail is closed.
: CAST-HOLDS-ROW? ( n -- bool ) {: t0:n :}
   t0 R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT
   THEN
   dup ISROW IF PAY RVK-QUOT? 0= EXIT THEN
   drop
   t0 T-RES {: t:n :}
   TWALK-DEEPER
   t TAG T-PTR = IF t PTR>INNER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-QUOT = IF
      t Q>DIN RECURSE  t Q>DOUT RECURSE or
      t Q>RIN RECURSE or  t Q>ROUT RECURSE or
      TWALK-SHALLOWER EXIT
   THEN
   t TAG T-PARAM <> IF TWALK-SHALLOWER RES-FALSE EXIT THEN
   RES-FALSE
   0 BEGIN dup t PARAM>ARGC < WHILE
      t over PARAM>ARG RECURSE rot or swap
      1 +
   REPEAT drop TWALK-SHALLOWER ;
\ Whether b keeps a's row variables in place: a row of a ending in one pairs
\ with a row of b ending in it, cell for cell; a part unlike its pair has none.
: CAST-ROWS-KEPT? ( n n -- bool ) {: a0:n b0:n :}
   a0 R-RES ROW-NODE?  b0 R-RES ROW-NODE?  or IF
      a0 R-RES b0 R-RES
      BEGIN over TAG S-PUSH =  over TAG S-PUSH =  and WHILE
         over P>TYPE over P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         0= IF 2drop RES-FALSE EXIT THEN
         P>REST R-RES swap P>REST R-RES swap
      REPEAT
      over ROW-TAIL CAST-HOLDS-ROW? IF = EXIT THEN
      2drop RES-TRUE EXIT
   THEN
   a0 T-RES b0 T-RES {: a:n b:n :}
   TWALK-DEEPER
   a TAG T-QUOT =  b TAG T-QUOT =  and IF
      a Q>DIN b Q>DIN RECURSE  a Q>DOUT b Q>DOUT RECURSE and
      a Q>RIN b Q>RIN RECURSE and  a Q>ROUT b Q>ROUT RECURSE and
      TWALK-SHALLOWER EXIT
   THEN
   a TAG T-PTR =  b TAG T-PTR =  and IF
      a PTR>INNER b PTR>INNER RECURSE TWALK-SHALLOWER EXIT
   THEN
   TWALK-SHALLOWER
   a LAYOUT-PARAM?  b LAYOUT-PARAM?  and IF
      a PARAM>FAM b PARAM>FAM =  a PARAM>ARGC b PARAM>ARGC =  and IF
         RES-TRUE
         0 BEGIN dup a PARAM>ARGC < WHILE
            dup a swap PARAM>ARG  over b swap PARAM>ARG
            TWALK-DEEPER RECURSE TWALK-SHALLOWER rot and swap
            1 +
         REPEAT drop EXIT
      THEN
   THEN
   a CAST-HOLDS-ROW? 0= ;

: REGION-ATOM? ( n -- bool ) {: t:n :}
   t TAG T-ATOM <> IF RES-FALSE EXIT THEN
   t ATOM>K 0 <= IF RES-FALSE EXIT THEN
   t ATOM>U 7 < IF RES-FALSE EXIT THEN
   t ATOM>A 7 >str s" region-" STR:= ;
\ A CAST-INTRO? hit for an atom handed out; a region atom in a layout family's
\ argument is none, as memory may hold a region's name.
: ATOM-OUT? ( n n -- bool ) {: t:n sign:n :}
   t ATOM-HIT? 0= IF RES-FALSE EXIT THEN
   sign CAST-ARG and 0= IF RES-TRUE EXIT THEN
   t REGION-ATOM? 0= ;

\ 0 when a cast's stored position may name term t, 4 when t may hold a linear
\ value, 5 when it hands out an atom or a width (SCOPE-HIT's codes).
: STORED-TERM-HIT ( n -- n ) {: t:n :}
   t RES-TRUE CAST-MAY-LINEAR? IF 4 EXIT THEN
   t CAST-BOTH [: ATOM-OUT? ;] CAST-INTRO? IF 5 EXIT THEN
   t CAST-BOTH [: drop WIDTH-HIT? ;] CAST-INTRO? IF 5 EXIT THEN
   0 ;

\ Whether variable id is a body-supplied fresh name's (SIG-BODY-FRESH).
: FB-VAR? ( n -- bool ) {: id:n :}
   0 BEGIN dup FB-N @ < WHILE
      dup FB-VAR @ dup 0 <> IF PAY id = IF drop RES-TRUE EXIT THEN ELSE drop THEN
      1 +
   REPEAT drop RES-FALSE ;

\ Raises NLINEAR on every type variable in term t; row variables pass through.
: NLINEAR-SPREAD* ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN
   ISROW IF EXIT THEN
   t T-RES {: x:n :}
   x ISVAR IF x PAY NLINEAR-RAISE EXIT THEN
   x TAG T-STALE = IF
      x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
   THEN ;

EXPORT CHECKER-QUOT-FRESH:HELD

SCRATCH{
variable FAILSET   \ a failure is pinned
}SCRATCH
variable FAILB  variable FAILE   \ the pin's span, the current token's while no failure is pinned

\ The trail holds the record, so a trial taken back takes it back. A pinned
\ failure decides the body, so a call after it records nothing. The record
\ names the call NS, empty for none.
: LEFT-NAMED! ( str n -- ) {: ns:str why:n :}
   LEFT-CALL @ 0 <>  FAILSET @ 0 <>  or IF EXIT THEN
   0 6 TRAIL-PUSH
   FAILB @ 1+ LEFT-CALL !  FAILE @ LEFT-END !  why LEFT-WHY !
   ns STR:DATA LEFT-NAME-A !  ns STR:LEN LEFT-NAME-U ! ;

: LEFT-CALL! ( n -- ) {: why:n :} NULL-PTR 0 >str why LEFT-NAMED! ;

: MAY-CALL! ( str -- ) {: s:str :}
   s STR:DATA MAY-CALL-A !  s STR:LEN MAY-CALL-U ! ;
: MAY-CALL$ ( -- str ) MAY-CALL-A @ MAY-CALL-U @ >str ;

\ An NS-LEFT variable is a block part: it binds a variable, which takes its
\ state, or a block's scope, which only the run can judge.
: LEFT-BIND ( n -- )
   T-RES dup ISVAR IF PAY NS-LEFT NSCOPE-RAISE-TO ELSE drop DW-QUOT LEFT-CALL! THEN ;

: TV! ( n n -- )
   {: term:n id:n :}
   id NSCOPE-OF NS-LEFT = IF term LEFT-BIND ELSE
      id NSCOPE@ IF term NO-SCOPE? 0= IF
         STORE-HIT SCOPE-HIT ! term id MK-VAR U-FAIL EXIT
      THEN THEN
   THEN
   id NLINEAR@ IF
      TWALK-RESET term NLINEAR-SPREAD*
      \ A region atom passes the stored check as a region variable does in
      \ CAST-MAY-LINEAR*.
      term REGION-ATOM? IF 0 ELSE term STORED-TERM-HIT THEN dup 0 <> IF
         SCOPE-HIT ! term id MK-VAR U-FAIL EXIT
      THEN drop
   THEN
   term HELD {: held:n :}
   held 0 <> IF id FB-VAR? 0= IF held  held FB-MINT  U-FAIL EXIT THEN THEN
   id 0 TRAIL-PUSH term 1+ id cells TVT + !  0 id cells TVP + ARENA-CELL! ;


: RV! ( n n -- ) {: row:n id:n :}
   id NSCOPE@ IF row NO-SCOPE? 0= IF
      STORE-HIT SCOPE-HIT ! row id MK-ROW U-FAIL EXIT
   THEN THEN
   row HELD {: held:n :}
   held 0 <> IF held  held FB-MINT  U-FAIL EXIT THEN
   id 1 TRAIL-PUSH row 1+ id cells RVT + ! ;


\ The var is provided when the side it takes its term from (CUR-ROLE bit mask)
\ is.
: TV-BIND ( n n n -- )
   {: term:n id:n mask:n :}
   term id TV!  id CUR-ROLE @ mask and 0= TV-PROV! ;


\ Every bit pattern is a valid value, so it lowers as a plain scalar cell;
\ LAYOUT-BUFFER is the only checked source of `^<nominal-scalar>`.
: NOM-SCALAR? ( n -- bool ) {: t0:n :}
   t0 T-RES {: t:n :}
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t PARAM>HID 0 > IF RES-FALSE EXIT THEN
   t PARAM>FAM dup 0 < IF drop RES-FALSE EXIT THEN
   dup TFAM-CELL?* 0= IF drop RES-FALSE EXIT THEN
   TFAM-ARITY* 0 = ;

\ Logical width in stack cells of a resolved type term. The registry-not-loaded
\ default answers the declared family width.
: T-WIDTH ( n -- n ) {: t:n :}
   t T-UNSTALE {: r:n :}
   r TAG T-PARAM <> IF 1 EXIT THEN
   r PARAM>FAM {: fam:n :}
   fam 0 < IF 1 EXIT THEN
   fam TFAM-LAYOUT?* 0= IF 1 EXIT THEN
   r TFAM-INST-WIDTH-XT ;

: HIDDEN-PARAM? ( n -- bool ) {: t:n :}
   t T-UNSTALE {: r:n :}
   r TAG T-PARAM <> IF RES-FALSE EXIT THEN
   r PARAM>HID 0 > ;
: HIDDEN-SLOT@ ( n -- n ) {: t:n :}
   t T-UNSTALE PARAM>HID 1 - ;
\ The family a row cell belongs to, stale or not: a raw PARAM>FAM on a wrapper
\ reads the stale arena index as a param index (a fail-open garbage family).
: CELL>FAM ( n -- n ) T-UNSTALE PARAM>FAM ;

\ A hidden layout parameter already denotes one physical cell; charging its
\ family's full logical width again would turn a W-cell bundle into W^2 cells.
: ROW-TERM-CELLS ( n -- n ) {: t:n :}
   t T-RES dup HIDDEN-PARAM? if drop 1 exit then
   T-WIDTH ;

\ The minimum depth any call must provide. It follows a bound tail: a caller
\ that wants a row's own entries asks before the check binds the tail.
: ROW-CELLS ( n -- n ) {: s:n :}
   0 s                                   \ ( acc cur )
   BEGIN R-RES dup TAG S-PUSH = WHILE
      dup P>TYPE ROW-TERM-CELLS rot + swap
      P>REST
   REPEAT drop ;

\ A value is one entry of a row as a program sees it: a hidden group whole, its
\ tag on top (slot W-1 of W cells), or one other cell.
: VALUE-CELLS ( n -- n )
   {: p:n :}
   p P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? 0= IF 1 EXIT THEN
   t T-WIDTH {: w:n :}
   t HIDDEN-SLOT@ w 1 - <> IF 1 EXIT THEN
   w ;

\ The row below the value on top of row s; false when s holds no push or ends
\ inside that value's group.
: VALUE-REST ( n -- n bool )
   {: s:n :}
   s R-RES dup TAG S-PUSH <> IF RES-FALSE EXIT THEN
   dup VALUE-CELLS 0 ?do
      R-RES dup TAG S-PUSH <> IF RES-FALSE unloop EXIT THEN
      P>REST
   loop RES-TRUE ;

\ The values in a row's fixed entries, following a bound tail; a group the tail
\ cuts counts as one.
: ROW-VALUES ( n -- n )
   {: s:n :}
   0 s R-RES
   BEGIN dup TAG S-PUSH = WHILE
      swap 1 + swap  VALUE-REST drop R-RES
   REPEAT drop ;

\ The width vocabulary's absent answer: a row nothing can state a width for.
-1 constant CELLS-NONE

\ Cell slot of param src's cells, which share its argument tree.
: HIDDEN-OF ( n n -- n ) {: src:n slot:n :}
   PARAM-SCR-N @ {: base:n :}
   0 BEGIN dup src PARAM>ARGC < WHILE
      src over PARAM>ARG PARAM-SCR+
      1 +
   REPEAT drop
   base src PARAM>NAME-A src PARAM>NAME-U >str src PARAM>FAM MK-PARAM {: t:n :}
   slot 1 + t PAY cells PARAMHID + !
   t ;
\ Slots 0..W-2 are payload, W-1 the tag.
: MK-HIDDEN ( n n -- n ) {: src0:n slot:n :}
   src0 T-RES slot HIDDEN-OF ;
\ Renderer compaction folds a full hidden run back to this logical type. The
\ wrapper belongs to the value.
: MK-LOGICAL ( n -- n ) {: src0:n :}
   src0 T-UNSTALE {: src:n :}
   PARAM-SCR-N @ {: base:n :}
   0 BEGIN dup src PARAM>ARGC < WHILE
      src over PARAM>ARG PARAM-SCR+
      1 +
   REPEAT drop
   base src PARAM>NAME-A src PARAM>NAME-U >str src PARAM>FAM MK-PARAM {: lg:n :}
   src0 T-RES TAG T-STALE = IF lg MK-STALE ELSE lg THEN ;
\ Physical order: slot 0 deepest, tag (W-1) on top.
: LAYOUT-PUSH-FIELDS ( n n -- n ) {: type:n row:n :}
   type T-RES {: src:n :}
   src T-WIDTH {: w:n :}
   row 0 BEGIN dup w < WHILE                 \ ( row slot )
      dup src swap MK-HIDDEN                 \ ( row slot hid )
      rot MK-PUSH swap                       \ push hid onto row -> ( row' slot )
      1 +
   REPEAT drop ;
\ PARAM-PAIR-ARGS still enforces family equality.
: PARAM-HID-OK? ( n n -- bool ) {: t1:n t2:n :}
   t1 PARAM>HID t2 PARAM>HID {: h1:n h2:n :}
   h1 h2 or 0= IF RES-TRUE EXIT THEN
   h1 0 > h2 0 > and 0= IF RES-FALSE EXIT THEN
   h1 h2 = ;

SCRATCH{
variable LAYOUT-XPORT
PTR-VARIABLE NMA  variable NMU           \ current definition name (set by DO-TOK1)
}SCRATCH
variable NMOFF                           \ its token's offset in the checked text (NAME-TOK)

\ An unresolved value parameter is possibly linear for a guard, but contributes
\ nothing to the concrete count until it binds.
: OWN-TYPE-N ( n bool -- n ) {: t:n maybe:bool :}
   t T-RES {: r:n :}
   r ISVAR IF
      maybe r PAY TVK@ TVK-SCOPE <> and IF 1 ELSE 0 THEN EXIT
   THEN
   r TAG T-STALE = IF r STALE>INNER maybe RECURSE EXIT THEN
   r TAG T-CON = IF r PAY CT-LINEAR? IF 1 ELSE 0 THEN EXIT THEN
   r TAG T-PARAM = IF
      maybe IF r TFAM-MAY-LIN-XT IF 1 ELSE 0 THEN
      ELSE r TFAM-LIN-N-XT THEN EXIT
   THEN
   0 ;


: LAYOUT-MAYBE-LINEAR? ( n -- bool ) TFAM-MAY-LIN-XT ;
: LAYOUT-LINEAR-COUNT ( n -- n ) TFAM-LIN-N-XT ;

\ A parameter only under a pointer, a quotation or an unread slot cannot move
\ the width; the registry owns that occurrence question.
: LAYOUT-WIDTH-OPEN? ( n -- bool ) {: p:n :}
   0 BEGIN dup p PARAM>ARGC < WHILE
      p PARAM>FAM over TFAM-WIDTH-SLOT-XT IF
         p over PARAM>ARG T-UNSTALE {: arg:n :}
         arg ISVAR IF drop RES-TRUE EXIT THEN
         arg LAYOUT-PARAM? IF
            arg TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         THEN
      THEN
      1 +
   REPEAT drop RES-FALSE ;


: LOGICAL-KNOWN? ( n -- bool )
   {: t:n :}
   t T-RES {: r:n :}
   r HIDDEN-PARAM? IF RES-FALSE EXIT THEN
   r LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
   r T-UNSTALE LAYOUT-WIDTH-OPEN? 0= ;


\ A field's proof from its cell's: a normal proof names the field's own type.
\ A catch does not reach that branch: each field gets a normal proof of its own.
: FIELD-PROOF ( n n -- n )
   {: pf:n t:n :}
   pf 0= IF 0 EXIT THEN
   pf CP-KIND CP-NORMAL <> IF pf EXIT THEN
   CP-NORMAL pf CP-ID t dup MK-STALE CP-NEW ;


: FIELDS-LINEAGE! ( n n n -- )
   {: src:n top:n base:n :}
   top BEGIN dup base <> WHILE
      src P>PROOF over P>TYPE T-UNSTALE FIELD-PROOF over P-PROOF!
      src P>LOST over P-LOST!  P>REST
   REPEAT drop ;


: CELL-FIELDS ( n n -- n )
   {: node:n rest:n :}
   node P>TYPE T-RES {: t:n :}
   t T-UNSTALE {: src:n :}
   t TAG T-STALE = {: stale:bool :}
   src T-WIDTH {: w:n :}
   rest  w 0 ?do
      src i MK-HIDDEN  stale IF MK-STALE THEN  swap MK-PUSH
   loop
   node over rest FIELDS-LINEAGE! ;


: OUTPUT-COPY ( n n n -- n )
   {: node:n rest:n lost:n :}
   node P>TYPE LOGICAL-KNOWN? IF node rest CELL-FIELDS ELSE node rest P-COPY THEN
   {: top:n :}
   lost node P>LOST or {: l:n :}
   top BEGIN dup rest <> WHILE  0 over P-PROOF!  l over P-LOST!  P>REST  REPEAT drop
   top ;


: CELL-TERMS ( n -- n ) dup LOGICAL-KNOWN? IF T-WIDTH ELSE drop 1 THEN ;


\ The row with its top cells expanded, down to `want` terms of the expanded row;
\ an unchanged row comes back as itself.
: ROW-EXPAND-TERMS ( n n -- n )
   {: row:n want:n :}
   want 1 < IF row EXIT THEN
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF row EXIT THEN
   node P>REST  want node P>TYPE CELL-TERMS -  RECURSE {: rest:n :}
   node P>TYPE LOGICAL-KNOWN? IF node rest CELL-FIELDS EXIT THEN
   rest node P>REST = IF row EXIT THEN
   node rest P-COPY ;


\ Typed memory keeps the fail-closed rule for every family argument, phantom
\ ones included; a variable passes when NLINEAR restricts it.
: LAYOUT-MEM-ARG-BLOCK? ( n -- bool ) {: t:n :}
   t T-RES {: r:n :}
   r ISVAR IF r PAY TVK@ TVK-SCOPE <> r PAY NLINEAR@ 0= and EXIT THEN
   r READ-VIEW? IF RES-FALSE EXIT THEN
   r MUT-VIEW? IF RES-TRUE EXIT THEN
   r TAG T-PARAM = IF
      0 BEGIN dup r PARAM>ARGC < WHILE
         r over PARAM>ARG RECURSE IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
      r LAYOUT-MAYBE-LINEAR? EXIT
   THEN
   r TAG T-CON <> IF RES-FALSE EXIT THEN
   r PAY CT-LINEAR? ;

\ The reasons LAYOUT-MEM-WHY answers, numbered with the MD- block below.
33 constant MD-SCOPE-STORE    \ a scope dependency reached an ordinary pointer/location
82 constant MD-LINEAR-MEMORY \ a value that may be linear reached `@` or `!`
83 constant MD-MEMORY-ARG    \ a family argument may be linear or exclusive
84 constant MD-MEMORY-EMPTY  \ a value of width 0 reached `@` or `!`

\ W=1 uses scalar lowering; W>1 lowers from the token's WF fact. W=0 products
\ have no addressable representation and reject. Answers 0 for a value typed
\ memory holds.
: LAYOUT-MEM-WHY ( n -- n ) {: t:n :}        \ resolved logical layout T-PARAM
   t SCOPED-TYPE? IF MD-SCOPE-STORE EXIT THEN
   t LAYOUT-MAYBE-LINEAR? IF MD-LINEAR-MEMORY EXIT THEN
   0 BEGIN dup t PARAM>ARGC < WHILE
      t over PARAM>ARG LAYOUT-MEM-ARG-BLOCK? IF drop MD-MEMORY-ARG EXIT THEN
      1 +
   REPEAT drop
   t T-WIDTH 0 > IF 0 ELSE MD-MEMORY-EMPTY THEN ;

: LAYOUT-MEM-OK? ( n -- bool )
   LAYOUT-MEM-WHY 0 = ;

: LAYOUT-XPORT-ALLOW? ( n n -- bool ) {: a:n b:n :}
   LAYOUT-XPORT @ 0= IF RES-FALSE EXIT THEN
   a HIDDEN-PARAM? b HIDDEN-PARAM? or IF RES-FALSE EXIT THEN
   a LAYOUT-PARAM? IF
      a T-UNSTALE LAYOUT-MAYBE-LINEAR? IF RES-FALSE EXIT THEN
      b ISVAR EXIT THEN
   b LAYOUT-PARAM? IF
      b T-UNSTALE LAYOUT-MAYBE-LINEAR? IF RES-FALSE EXIT THEN
      a ISVAR EXIT THEN
   RES-FALSE ;

\ A call may instantiate its generic pointee from an existing nominal input.
\ The reverse direction would introduce an identity through an untyped pointer.
: NOMPTR-BLOCK? ( n n -- bool ) {: actual:n expected:n :}
   CUR-STRICT @ 0= IF RES-FALSE EXIT THEN
   actual NOM-SCALAR? expected ISVAR and IF
      INPUT-KIND? IF RES-FALSE EXIT THEN
      RES-TRUE EXIT
   THEN
   expected NOM-SCALAR? actual ISVAR and ;

: ADDR-VAR? ( n -- bool )
   dup ISVAR IF PAY TVK@ TVK-ADDR = ELSE drop RES-FALSE THEN ;

\ A stored v takes a closed-width layout t typed memory holds. LAYOUT-BLOCK?
\ precedes TV-BIND, so TV!'s NLINEAR spread of a restricted v runs here first.
: STORED-TAKES? ( n n -- bool ) {: v:n t:n :}
   v ISVAR 0= IF RES-FALSE EXIT THEN
   v PAY TVK@ TVK-STORED <> IF RES-FALSE EXIT THEN
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t HIDDEN-PARAM? IF RES-FALSE EXIT THEN
   t LAYOUT-WIDTH-OPEN? IF RES-FALSE EXIT THEN
   v PAY NLINEAR@ IF TWALK-RESET t NLINEAR-SPREAD* THEN
   t LAYOUT-MEM-OK? ;

SCRATCH{
\ Why an undeclared cell or a base address rejected this token's value: a FENCE-
\ reason, FENCE-OK for none.
variable RAW-FENCE
\ Why a variable met a type it may not take in this token's unify: one of these
\ MD- codes, numbered with the MD- block below; 0 for none.
102 constant MD-ONE-CELL     \ a one-cell variable met a declared (T-PARAM) type
103 constant MD-OFF-STEP     \ a stepped pointee's variable met a layout type
110 constant MD-MOVED-LINEAR \ a MOVED variable met a one-cell type, or an UNSIZED one a type, that may be linear
variable CELL-HIT
\ The type the variable met, set with CELL-HIT.
variable CELL-HIT-TYPE
\ The id of the variable that met it, set with CELL-HIT.
variable ONE-CELL-VAR
\ The facts a kept quotation has and its slot's type lacks.
variable FACT-HIT
\ The type the fact record names, 0 for none: the kept quotation's input type
\ that lacks FACT-HIT's facts, or a quotation its slot hands it to run.
variable FACT-TERM
\ The kinds of fact record FACT-KIND holds, numbered with the MD- block below.
104 constant MD-FACT-UNSTATED \ a kept quotation has facts its slot's type does not state (FACT-HIT)
105 constant MD-FACT-INPUT   \ a kept quotation is handed facts its input type does not state (FACT-HIT, FACT-TERM)
106 constant MD-FACT-PASSED  \ a quotation is passed a quotation its input type does not state, with no type that keeps it (FACT-HIT, FACT-TERM)
\ The fact record's kind, set with FACT-HIT.
variable FACT-KIND
\ Which base address rejected a nominal or a pointer in this token's unify:
\ 0 none, TVK-NULL the null, TVK-DBASE the DATA region.
variable BASE-PTR-HIT
\ A `stale<t>` met a type this token's unify demanded. It holds the stale term
\ read, 0 for none.
variable STALE-HIT
\ -1 when STALE-HIT is the stale row a row var met whole: a step took that
\ row itself, not a cell of it.
variable STALE-SELF
\ Records a stale hit as a cell read; only SELF-STALE-NOTE marks it the row.
: STALE-HIT! ( n -- ) STALE-HIT !  0 STALE-SELF ! ;

\ `xt!` is the sanctioned code-cell mint: DO-TOK1 opens the window on the
\ token and the token's latches close it.
variable XT-DECL
}SCRATCH

: CELL-HIT! ( n n n -- ) {: code:n t:n vid:n :}
   code CELL-HIT !  t CELL-HIT-TYPE !  vid ONE-CELL-VAR ! ;

\ A move var takes a one-cell layout value, the hidden cell included; an
\ UNSIZED one also takes a logical value of any width outside a step.
: MOVED-TAKES? ( n n -- bool ) {: v:n t:n :}
   v ISVAR 0= IF RES-FALSE EXIT THEN
   v PAY TVK@ {: k:n :}
   k MOVE-KIND? 0= IF RES-FALSE EXIT THEN
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t TYPE-CLOSED? 0= IF RES-FALSE EXIT THEN
   t LAYOUT-MAYBE-LINEAR? IF RES-FALSE EXIT THEN
   t T-WIDTH 1 = IF RES-TRUE EXIT THEN
   k TVK-UNSIZED =  t HIDDEN-PARAM? 0= and  LAYOUT-XPORT @ 0= and ;

\ A one-cell var met declared type t: latch t. A move var latches a wider t,
\ and one that may be linear apart: MOVED at one cell, UNSIZED at any width.
: ONE-CELL-MET ( n n -- ) {: v:n t:n :}
   v ISVAR 0= IF EXIT THEN
   t TAG T-PARAM <> IF EXIT THEN
   v PAY TVK@ {: k:n :}
   k TVK-MOVED =  t T-WIDTH 1 = and  k TVK-UNSIZED = or
   t LAYOUT-MAYBE-LINEAR? and IF
      MD-MOVED-LINEAR t v PAY CELL-HIT!  EXIT
   THEN
   k TVK-CELL =  k TVK-ANY = or
   k MOVE-KIND?  t T-WIDTH 1 >  and  or 0= IF EXIT THEN
   MD-ONE-CELL t v PAY CELL-HIT! ;

\ A stepped pointee's var met layout type t: latch t. A fixed step is one
\ element of a plain cell type only, never of a layout type.
: OFF-STEP-MET ( n n -- ) {: v:n t:n :}
   v ISVAR 0= IF EXIT THEN
   t TAG T-PARAM <> IF EXIT THEN
   v PAY TVK@ TVK-OFF <> IF EXIT THEN
   MD-OFF-STEP t v PAY CELL-HIT! ;

: LAYOUT-BLOCK? ( n n -- bool ) {: a:n b:n :}
   a b LAYOUT-EITHER? 0= IF a b NOMPTR-BLOCK? EXIT THEN
   \ Let RAW-BLOCK? apply the literal null's existing pointee exception.
   CUR-STRICT @ 0 <> IF
      a ISVAR IF a PAY TVK@ TVK-NULL = IF RES-FALSE EXIT THEN THEN
      b ISVAR IF b PAY TVK@ TVK-NULL = IF RES-FALSE EXIT THEN THEN
   THEN
   a b LAYOUT-XPORT-ALLOW? IF RES-FALSE EXIT THEN
   a ADDR-VAR? b ADDR-VAR? or IF RES-FALSE EXIT THEN
   a b STORED-TAKES? IF RES-FALSE EXIT THEN
   b a STORED-TAKES? IF RES-FALSE EXIT THEN
   a b MOVED-TAKES? IF RES-FALSE EXIT THEN
   b a MOVED-TAKES? IF RES-FALSE EXIT THEN
   a b ONE-CELL-MET  b a ONE-CELL-MET
   a b OFF-STEP-MET  b a OFF-STEP-MET
   \ RAW-BLOCK? judges an undeclared cell's var, with its reason.
   a ISVAR IF a PAY TVK-RAW? IF RES-FALSE EXIT THEN THEN
   b ISVAR IF b PAY TVK-RAW? IF RES-FALSE EXIT THEN THEN
   RES-TRUE ;


0 constant FENCE-OK       \ the cell may absorb the term
1 constant FENCE-FAMILY   \ a nominal family or a layout value (the mint)
2 constant FENCE-PTR      \ a pointer, in either direction
3 constant FENCE-LINEAR
4 constant FENCE-EXEC     \ an executable value: a quotation or opaque tick
5 constant FENCE-STALE    \ a caught throw may have overwritten this cell

\ A selected tick without a usable effect is still code.
: OPAQUE-XT ( -- n ) s" xt" MK-ATOM ;
: OPAQUE-XT? ( n -- bool )
   T-RES {: t:n :}
   t TAG T-ATOM <> IF RES-FALSE EXIT THEN
   t ATOM>K 0= IF t ATOM>A t ATOM>U >str s" xt" STR:= ELSE RES-FALSE THEN ;

: FENCE-WHY ( n n -- n ) {: t:n kind:n :}
   t ISVAR IF t PAY kind TVK-RAISE-TO FENCE-OK EXIT THEN
   t TAG T-PARAM = IF FENCE-FAMILY EXIT THEN
   t TAG T-CON = IF t PAY CT-LINEAR? IF FENCE-LINEAR ELSE FENCE-OK THEN EXIT THEN
   t TAG T-PTR = IF FENCE-PTR EXIT THEN
   t TAG T-STALE = IF FENCE-STALE EXIT THEN
   t TAG T-QUOT = IF XT-DECL @ IF FENCE-OK ELSE FENCE-EXEC THEN EXIT THEN
   t OPAQUE-XT? IF XT-DECL @ IF FENCE-OK ELSE FENCE-EXEC THEN EXIT THEN
   FENCE-OK ;                                         \ other atoms have no code-cell provenance

\ RAW-FENCE keeps the strongest reason, as the FENCE- numbers rank them: an
\ executable value, the one rule that names a base and a raw cell alike, then a
\ pointer, then a family.
: RAW-FENCE-HIT ( n -- ) RAW-FENCE @ max RAW-FENCE ! ;

: RAW-OK? ( n -- bool )
   T-RES {: t:n :}
   t TVK-RAW FENCE-WHY
   dup FENCE-FAMILY = over FENCE-PTR = or over FENCE-EXEC = or IF dup RAW-FENCE-HIT THEN
   dup FENCE-STALE = IF t STALE-HIT! THEN
   0= ;

: BASE-BLOCK? ( n n -- bool )
   {: t:n kind:n :}
   t kind FENCE-WHY
   dup FENCE-OK   = IF drop RES-FALSE EXIT THEN
   dup FENCE-EXEC = IF RAW-FENCE-HIT RES-TRUE EXIT THEN
   dup FENCE-STALE = IF drop t STALE-HIT! RES-TRUE EXIT THEN
   drop
   kind TVK-NULL =  CUR-STRICT @ 0 <> and IF RES-FALSE EXIT THEN   \ the null inside a pointee: the pointer, not the cell
   kind BASE-PTR-HIT ! RES-TRUE ;
: OFF-RIDE ( n -- ) T-RES dup ISVAR IF PAY TVK-OFF TVK-RAISE-TO ELSE drop THEN ;
: SCOPE-BLOCK? ( n n -- bool ) {: vid:n term:n :}
   term T-RES {: t:n :}
   t TAG T-SCOPE = IF
      vid TVK@ TVK-SCOPE <> vid t TY-OCC? or IF
         2 SCOPE-HIT ! RES-TRUE ELSE RES-FALSE THEN EXIT THEN
   vid TVK@ TVK-SCOPE = IF
      t ISVAR 0= IF 2 SCOPE-HIT ! RES-TRUE EXIT THEN
      t PAY TVK@ dup ANY-KIND? 0= swap TVK-SCOPE <> and IF 2 SCOPE-HIT ! RES-TRUE EXIT THEN
      t PAY TVK-SCOPE TVK-RAISE-TO RES-FALSE EXIT
   THEN
   vid TVK@ TVK-REGION = IF
      t REGION-ATOM? t LOAN-FIELD? or t ROOT-REGION? or IF RES-FALSE EXIT THEN
      t ISVAR 0= IF 2 SCOPE-HIT ! RES-TRUE EXIT THEN
      t PAY TVK@ dup ANY-KIND? 0= swap TVK-REGION <> and IF 2 SCOPE-HIT ! RES-TRUE EXIT THEN
      t PAY TVK-REGION TVK-RAISE-TO RES-FALSE EXIT
   THEN
   t ISVAR IF t PAY TVK@ TVK-SCOPE = IF
      vid TVK@ ANY-KIND? 0= IF 2 SCOPE-HIT ! RES-TRUE EXIT THEN
      vid TVK-SCOPE TVK-RAISE-TO
   ELSE t PAY TVK@ TVK-REGION = IF
      vid TVK@ ANY-KIND? 0= IF 2 SCOPE-HIT ! RES-TRUE EXIT THEN
      vid TVK-REGION TVK-RAISE-TO
   THEN
   THEN THEN
   RES-FALSE ;
\ A distance row's base operand pairs only with a base address's own pointee.
\ Any other pairing fails the row, and the overload trial moves on.
: BASE-ONLY-VAR? ( n -- bool ) T-RES dup ISVAR IF PAY TVK@ TVK-BASE-ONLY = ELSE drop RES-FALSE THEN ;
: BASE-VAR? ( n -- bool ) T-RES dup ISVAR IF PAY TVK@ BASE-KIND? ELSE drop RES-FALSE THEN ;
: BASE-ONLY-BLOCK? ( n n -- bool ) {: vid:n term:n :}
   vid TVK@ TVK-BASE-ONLY = IF term BASE-VAR? 0= EXIT THEN
   vid TVK@ BASE-KIND? 0= IF RES-TRUE EXIT THEN
   term T-RES PAY vid TVK@ TVK-RAISE-TO RES-FALSE ;

\ Raises the term's STORED or ADDR var to `kind`, the bound var's, when below it.
: STORED-LIFT ( n n -- ) {: kind:n term:n :}
   term T-RES {: t:n :}
   t ISVAR 0= IF EXIT THEN
   t PAY TVK@ TVK-RANK kind TVK-RANK < IF t PAY kind TVK-RAISE-TO THEN ;

\ True for a move: a move var meets its own kind, the other move kind (both
\ become MOVED), a plain var in a step, or, UNSIZED, what MOVED-TAKES? admits.
: MOVED-KEEP? ( n n -- bool ) {: vid:n term:n :}
   term T-RES {: t:n :}
   t ISVAR IF t PAY TVK@ ELSE -1 THEN {: tk:n :}
   vid TVK@ {: vk:n :}
   vk MOVE-KIND? 0= tk MOVE-KIND? 0= and IF RES-FALSE EXIT THEN
   vk tk = IF RES-TRUE EXIT THEN
   vk MOVE-KIND? tk MOVE-KIND? and IF
      vid TVK-MOVED TVK-RAISE-TO  t PAY TVK-MOVED TVK-RAISE-TO  RES-TRUE EXIT
   THEN
   LAYOUT-XPORT @ 0 <> t ISVAR and IF
      vk TVK-ANY = IF RES-TRUE EXIT THEN
      tk TVK-ANY = IF t PAY vk TVK-LOWER-TO RES-TRUE EXIT THEN
   THEN
   vk TVK-UNSIZED = IF vid MK-VAR t MOVED-TAKES? IF RES-TRUE EXIT THEN THEN
   vk MOVE-KIND? IF vid TVK-CELL TVK-RAISE-TO THEN
   tk MOVE-KIND? IF t PAY TVK-CELL TVK-RAISE-TO THEN
   RES-FALSE ;

: RAW-BLOCK? ( n n -- bool )
   {: vid:n term:n :}
   vid TVK@ TVK-BASE-ONLY =  term BASE-ONLY-VAR? or IF vid term BASE-ONLY-BLOCK? EXIT THEN
   vid term SCOPE-BLOCK? IF RES-TRUE EXIT THEN
   vid term MOVED-KEEP? IF RES-FALSE EXIT THEN
   vid TVK@ TVK-CELL = IF
      term T-RES dup ISVAR IF PAY TVK-CELL TVK-RAISE-TO RES-FALSE EXIT THEN
      \ A generic ! or atomic! still reads its one-cell value.
      dup TAG T-STALE = IF STALE-HIT! RES-TRUE EXIT THEN
      dup T-WIDTH 1 = IF drop RES-FALSE EXIT THEN
      MD-ONE-CELL swap vid CELL-HIT!  RES-TRUE EXIT
   THEN
   vid TVK-RAW? IF term RAW-OK? 0= EXIT THEN
   vid TVK@ TVK-OFF = IF term OFF-RIDE RES-FALSE EXIT THEN   \ offset row's pointee: provenance, never a fence
   vid TVK@ dup ANY-KIND? IF term STORED-LIFT RES-FALSE EXIT THEN drop
   vid TVK@ dup BASE-KIND? 0= IF drop RES-FALSE EXIT THEN
   term T-RES swap BASE-BLOCK? ;

\ A generated constructor's result can ground one of its effect variables before
\ that same variable meets the payload value.
: PARAM-BIND-OK? ( n n n n -- bool ) {: v:n p:n fam:n slot:n :}
   v ISVAR 0= IF RES-FALSE EXIT THEN
   p LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
   p HIDDEN-PARAM? IF RES-FALSE EXIT THEN
   CUR-STRICT @ 0 <> IF RES-FALSE EXIT THEN
   v PAY TVK-RAW? IF RES-FALSE EXIT THEN
   \ A type whose width is closed binds though open, such as in a region.
   p LAYOUT-WIDTH-OPEN? IF RES-FALSE EXIT THEN
   p LAYOUT-MAYBE-LINEAR? IF RES-FALSE EXIT THEN
   p T-WIDTH 1 <> IF
      v PAY TVK@ ANY-KIND? 0= IF RES-FALSE EXIT THEN
      fam slot TFAM-TYPE-SLOT-XT 0= IF RES-FALSE EXIT THEN
   THEN
   v PAY p TY-OCC? IF RES-FALSE EXIT THEN
   RES-TRUE ;


\ A family argument's variance: one that reaches storage is read and written,
\ so both sides are demanded; one held only by value takes the pair's roles.
\ One that names a scope, a region or a phantom element type pairs exactly.
: PARAM-PAIR-SLOT ( n n n -- )
   {: t1:n t2:n slot:n :}
   t1 slot PARAM>ARG T-RES {: a:n :}
   t2 slot PARAM>ARG T-RES {: b:n :}
   t1 PARAM>FAM {: fam:n :}
   a b fam slot PARAM-BIND-OK? IF
      b a PAY TV!
   ELSE b a fam slot PARAM-BIND-OK? IF
      a b PAY TV!
   ELSE
      CUR-ARG @ >r 0 CUR-ARG !   CUR-ROLE @ >r
      fam slot TFAM-STORE-SLOT-XT IF CUR-ROLE @ ROLE-NEG and ROLE-D1 or ROLE-D2 or CUR-ROLE ! THEN
      fam slot TFAM-SCOPE-SLOT-XT  fam slot TFAM-REGION-SLOT-XT or
      fam slot TFAM-TYPE-SLOT-XT or IF a b PAIR-STRICT ELSE a b PAIR THEN
      r> CUR-ROLE !  r> CUR-ARG !
   THEN THEN ;


: PARAM-PAIR-ARGS ( n n -- )
   {: t1:n t2:n :}
   t1 PARAM>ARGC t2 PARAM>ARGC <> IF t1 t2 U-FAIL EXIT THEN
   t1 PARAM>FAM t2 PARAM>FAM <> IF t1 t2 U-FAIL EXIT THEN
   0 BEGIN dup t1 PARAM>ARGC < WHILE
      dup t1 t2 rot PARAM-PAIR-SLOT
      1 +
   REPEAT drop ;

variable SCOPE-INTRO-ON
defer SCOPE-INTRO-PAIR-XT ( n n -- )
defer SCOPE-INTRO-FENCE-XT ( n n n n n n -- )
defer FORALL-OPEN-XT ( n n -- )
variable FORALL-OPEN-N
variable FORALL-OPEN-ON
: SCOPE-INTRO-READY? ( n n -- bool ) {: actual:n required:n :}
   SCOPE-INTRO-ON @ 0= IF RES-FALSE EXIT THEN
   FORALL-OPEN-ON @ IF RES-FALSE EXIT THEN
   CUR-ARG @ 0= CUR-QUOT @ 0 <> or IF RES-FALSE EXIT THEN
   actual TAG T-QUOT = required TAG T-FORALL = and ;

: FORALL-PREFIX-LEN ( n -- n )
   0 swap T-RES
   BEGIN dup TAG T-FORALL = WHILE F>BODY T-RES swap 1+ swap REPEAT drop ;
: FORALL-OPEN-READY? ( n n -- bool ) {: actual:n required:n :}
   SCOPE-INTRO-ON @ 0= IF RES-FALSE EXIT THEN
   CUR-ARG @ 0= CUR-QUOT @ 0 <> or IF RES-FALSE EXIT THEN
   actual TAG T-FORALL <> IF RES-FALSE EXIT THEN
   required TAG T-QUOT <> required TAG T-FORALL <> and IF RES-FALSE EXIT THEN
   actual FORALL-PREFIX-LEN required FORALL-PREFIX-LEN > ;

SCRATCH{
PTR-VARIABLE FORALL-OPEN-RECS   variable FORALL-OPEN-CAP
variable FORALL-INPUT-ROOT
}SCRATCH
: FORALL-OPEN-REC ( n -- ^n ) 4 * cells FORALL-OPEN-RECS @ + ;
: FORALL-OPEN-ADD ( n n n n -- ) {: var:n parent:n second:n domain:n :}
   FORALL-OPEN-RECS FORALL-OPEN-CAP FORALL-OPEN-N @ 1 + 4 ARENA-ROWS-ENSURE
   FORALL-OPEN-N @ FORALL-OPEN-REC {: rec:^ :}
   var rec !  parent rec cell+ !  second rec 2 cells + !
   domain rec 3 cells + !
   FORALL-OPEN-N @ 1 + FORALL-OPEN-N ! ;
: FORALL-BOUND-OK? ( n n -- bool ) {: got:n want:n :}
   got T-RES want T-RES {: a:n b:n :}
   a b = IF RES-TRUE EXIT THEN
   a TAG b TAG <> IF RES-FALSE EXIT THEN
   a TAG T-ATOM = IF a b ATOM-OK? EXIT THEN
   a TAG T-CON = IF a PAY b PAY = EXIT THEN
   a TAG T-PTR = IF a PTR>INNER b PTR>INNER RECURSE EXIT THEN
   a TAG T-STALE = IF a STALE>INNER b STALE>INNER RECURSE EXIT THEN
   a TAG T-PARAM <> IF RES-FALSE EXIT THEN
   a PARAM>FAM b PARAM>FAM <>
   a PARAM>ARGC b PARAM>ARGC <> or IF RES-FALSE EXIT THEN
   a PARAM>ARGC 0 ?do
      a i PARAM>ARG b i PARAM>ARG RECURSE 0= IF RES-FALSE unloop EXIT THEN
   loop
   RES-TRUE ;
\ Read the source terms without resolving their nodes: a callback's own binder
\ and a variable created only while matching its quotation are not authority.
: FORALL-INPUT-VAR* ( n n -- bool ) {: scope:n term:n :}
   term TAG S-PUSH = IF
      scope term P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope term P>REST TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   term TAG T-VAR = IF
      term PAY TVK@ scope PAY TVK@ = term T-RES scope = and EXIT
   THEN
   term TAG T-PARAM = IF
      term PARAM>ARGC 0 ?do
         scope term i PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER IF
            RES-TRUE unloop EXIT
         THEN
      loop
   THEN
   RES-FALSE ;
: FORALL-INPUT-VAR? ( n -- bool ) {: scope:n :}
   TWALK-RESET scope FORALL-INPUT-ROOT @ FORALL-INPUT-VAR* ;
: FORALL-OPEN-VALID? ( n -- bool ) FORALL-OPEN-REC {: rec:^ :}
   rec @ T-RES {: scope:n :}
   rec 3 cells + @ BIND-REGION = IF
      scope ISVAR IF
         scope PAY TVK@ TVK-REGION =
         scope FORALL-INPUT-VAR? and EXIT
      THEN
      scope REGION-ATOM? scope LOAN-FIELD? or scope ROOT-REGION? or EXIT
   THEN
   scope ISVAR IF
      scope PAY TVK@ TVK-SCOPE =
      rec cell+ @ 0= and rec 2 cells + @ 0= and
      scope FORALL-INPUT-VAR? and EXIT
   THEN
   scope TAG T-SCOPE <> IF RES-FALSE EXIT THEN
   scope SCOPE-PARENT@ rec cell+ @ FORALL-BOUND-OK? 0= IF RES-FALSE EXIT THEN
   scope SCOPE-SECOND@ rec 2 cells + @ FORALL-BOUND-OK? ;
: FORALL-OPEN-CHECK ( -- bool )
   FORALL-OPEN-N @ {: count:n :}
   0 FORALL-OPEN-N !
   UOK @ 0= IF RES-TRUE EXIT THEN
   count 0 ?do i FORALL-OPEN-VALID? 0= IF RES-FALSE unloop EXIT THEN loop
   RES-TRUE ;

\ Reaching this last arm with a stale on either side is a READ of the cell, and
\ it is named rather than reported as a shape mismatch.
: STALE-NOTE ( n n -- n n ) {: a:n b:n :}
   a TAG T-STALE = IF a STALE-HIT! ELSE
   b TAG T-STALE = IF b STALE-HIT! THEN THEN
   a b ;

: FORALL-CEILING-PAIR ( n n -- ) {: got:n want:n :}
   got want PAIR-STRICT ;

: FORALL-PAIR ( n n -- ) {: got:n want:n :}
   got F>DOMAIN want F>DOMAIN <> IF got want U-FAIL EXIT THEN
   got F>PARENT want F>PARENT FORALL-CEILING-PAIR
   got F>SECOND want F>SECOND FORALL-CEILING-PAIR
   got F>BODY want F>BODY PAIR-STRICT ;


8 constant HOLD-FRAME   \ cells: mark, floor, K count, 4 K ids, I start
2 constant HF-NK   7 constant HF-IS
8 HOLD-FRAME * constant HOLD-INIT
32 constant HOLD-I-INIT
SCRATCH{
PTR-VARIABLE HOLD-P   variable HOLD-CAP
PTR-VARIABLE HOLD-I-P   variable HOLD-I-CAP   variable HOLD-I-N
PTR-VARIABLE HOLD-IX-P   variable HOLD-IX-CAP
PTR-VARIABLE HOLD-KF-P   variable HOLD-KF-CAP
}SCRATCH
: HOLD-I ( -- ^n ) HOLD-I-P @ ;
\ HOLD-IX: per var id, the HOLD-I index HOLD-PUT put it at. HOLD-I-N only
\ grows within a unify, so a stale or unwritten cell fails a bound or the match.
: HOLD-IX ( -- ^n ) HOLD-IX-P @ ;
\ HOLD-KF: per var id, the frame HOLD-PUT last held it rigid in. HOLD-TAIL
\ holds no id an active frame holds, so that frame is the only one.
: HOLD-KF ( -- ^n ) HOLD-KF-P @ ;


: HOLD-ENSURE ( n -- )
   {: need:n :}
   need HOLD-CAP @ <= IF exit THEN
   need HOLD-CAP @ 2 * max HOLD-INIT max {: nc:n :}
   HOLD-P @ HOLD-CAP @ cells nc cells SR-GROW HOLD-P !
   nc HOLD-CAP ! ;


: HOLD-I-ENSURE ( n -- )
   {: need:n :}
   need HOLD-I-CAP @ <= IF exit THEN
   need HOLD-I-CAP @ 2 * max HOLD-I-INIT max {: nc:n :}
   HOLD-I-P @ HOLD-I-CAP @ cells nc cells SR-GROW HOLD-I-P !
   nc HOLD-I-CAP ! ;


: HOLD-IX-ENSURE ( -- )   \ a cell per var id
   TV-CAP @ {: nc:n :}
   nc HOLD-IX-CAP @ <= IF exit THEN
   HOLD-IX-P @ HOLD-IX-CAP @ cells nc cells SR-GROW HOLD-IX-P !
   nc HOLD-IX-CAP ! ;


: HOLD-KF-ENSURE ( -- )   \ a cell per var id
   TV-CAP @ {: nc:n :}
   nc HOLD-KF-CAP @ <= IF exit THEN
   HOLD-KF-P @ HOLD-KF-CAP @ cells nc cells SR-GROW HOLD-KF-P !
   nc HOLD-KF-CAP ! ;


: HF ( n n -- ^n ) swap HOLD-FRAME * + cells HOLD-P @ + ;   \ frame f's cell k


: HF-K? ( n n -- bool )   \ frame f holds id rigid
   {: f:n id:n :}
   f HF-NK HF @ 0 ?do
      f HF-NK 1 + i + HF @ id = IF RES-TRUE unloop EXIT THEN
   loop
   RES-FALSE ;


: HOLD-OF ( n -- n )   \ the active frame holding id rigid, else -1
   {: id:n :}
   id HOLD-KF-CAP @ < 0= IF -1 EXIT THEN
   id cells HOLD-KF + @ {: f:n :}
   f 0 >=  f HOLD-N @ < and  0= IF -1 EXIT THEN
   f id HF-K? IF f ELSE -1 THEN ;


: HOLD-I-FROM? ( n n -- bool )   \ id is instantiable at list index from or later
   {: from:n id:n :}
   id HOLD-IX-CAP @ < 0= IF RES-FALSE EXIT THEN
   id cells HOLD-IX + @ {: at:n :}
   at from >=  at HOLD-I-N @ < and  0= IF RES-FALSE EXIT THEN
   at cells HOLD-I + @ id = ;


: HOLD-I? ( n -- bool ) 0 swap HOLD-I-FROM? ;


: HOLD-PUT ( n bool -- )   \ hold id rigid in the top frame, else instantiable
   {: id:n k?:bool :}
   k? IF
      HOLD-N @ 1 - {: f:n :}
      f HF-NK HF @ {: k:n :}
      id  f HF-NK 1 + k + HF !
      k 1 + f HF-NK HF !
      HOLD-KF-ENSURE  f id cells HOLD-KF + ARENA-CELL!  EXIT
   THEN
   HOLD-I-N @ 1 + HOLD-I-ENSURE   HOLD-IX-ENSURE
   id HOLD-I-N @ cells HOLD-I + !
   HOLD-I-N @ id cells HOLD-IX + !
   1 HOLD-I-N +! ;


EXPORT CHECKER-QUOT-FRESH:TAILS-N
EXPORT CHECKER-QUOT-FRESH:TAIL-MAP
EXPORT CHECKER-QUOT-FRESH:TAIL-MAP+
EXPORT CHECKER-QUOT-FRESH:TAIL-COPY?


\ Whether to instantiate tail row on the copy; a stale row as its inner's tail,
\ which a binding may have made a push.
: QAPP-FRESH? ( n bool -- bool )
   {: row:n pair?:bool :}
   row STALE-ROW? IF row STALE>INNER ROW-TAIL pair? RECURSE EXIT THEN
   row ISROW 0= IF RES-FALSE EXIT THEN
   pair? 0= IF row PAY RVK-IMPLICIT? EXIT THEN
   row PAY {: id:n :}
   id RVK-IMPLICIT?  id HOLD-OF -1 = and  id HOLD-I? 0= and ;


EXPORT CHECKER-QUOT-FRESH:RENEW

\ Row row's pushes copied over tail, each cell renewed.
: QAPP-PUSHES ( n n -- n )
   {: row:n tail:n :}
   row R-RES {: r:n :}
   r TAG S-PUSH <> IF tail EXIT THEN
   r  r P>REST tail RECURSE  P-COPY {: node:n :}
   node P>TYPE RENEW node P-TYPE!
   node ;


\ Tail row, or its one copy per instantiation when QAPP-FRESH?, a fresh one
\ recorded as run in q; a copy keeps the tail's kind: a literal's stays inferred.
: QAPP-TAIL ( n n bool -- n )
   {: row:n q:n pair?:bool :}
   row pair? QAPP-FRESH? 0= IF row EXIT THEN
   row TAIL-MAP dup 0 <> IF EXIT THEN drop
   row STALE-ROW? IF
      row STALE>INNER  dup ROW-TAIL q pair? RECURSE  QAPP-PUSHES
      row STALE-ROW-CATCH STALE-NEW
   ELSE
      FRESH dup row PAY TVK@ swap TVK!  MK-ROW
      q row PAY TRAIL-RAN
   THEN {: copy:n :}
   row copy TAIL-MAP+
   copy ;


: QAPP-ROW ( n n bool -- n )
   {: row:n q:n pair?:bool :}
   row  row ROW-TAIL q pair? QAPP-TAIL  QAPP-PUSHES ;


EXPORT CHECKER-QUOT-FRESH:START
EXPORT CHECKER-QUOT-FRESH:UNLIST

\ Copy the tail of each of q's rows before any row is copied, so RENEW meets
\ a tail's copy in a cell of any row.
: QAPP-REG ( n bool -- ) {: q:n pair?:bool :}
   TRAIL-N @ {: mark:n :}
   q Q>DIN ROW-TAIL q pair? QAPP-TAIL drop
   q Q>DOUT ROW-TAIL q pair? QAPP-TAIL drop
   q Q>RIN ROW-TAIL q pair? QAPP-TAIL drop
   q Q>ROUT ROW-TAIL q pair? QAPP-TAIL drop
   mark TRAIL-RAN-FIRST ;


\ A copy of quotation q whose rows end in QAPP-TAIL's copies and whose cells
\ name them; unless pair?, its cells also renew their identities (START, RENEW).
: QUOT-INST ( n bool -- n )
   {: q:n pair?:bool :}
   pair? IF UNLIST ELSE q START THEN
   q pair? QAPP-REG
   q Q>DIN q pair? QAPP-ROW  q Q>DOUT q pair? QAPP-ROW
   q Q>RIN q pair? QAPP-ROW  q Q>ROUT q pair? QAPP-ROW  MK-QUOT {: fresh:n :}
   q Q>BLOCK fresh Q-BLOCK!
   fresh q Q>XDFIELD q Q>XRFIELD QX!
   q Q>FACTS fresh Q-FACTS!
   fresh ;


: QUOT-APPLY-INST ( n -- n ) RES-FALSE QUOT-INST ;
: QUOT-PROV-INST ( n -- n ) RES-TRUE QUOT-INST ;


: HOLD-TAIL ( n bool bool -- )
   {: row:n d?:bool join?:bool :}
   row ROW-TAIL {: t:n :}
   t ISROW 0= IF EXIT THEN
   t PAY {: id:n :}
   id HOLD-OF -1 <>  id HOLD-I? or IF EXIT THEN
   id RVK-QUOT? IF id  d? join? or  HOLD-PUT EXIT THEN
   id TVK@ RVK-INFERRED = IF id RES-FALSE HOLD-PUT THEN ;


: HOLD-SIDE ( n bool bool -- )
   {: q:n d?:bool join?:bool :}
   q Q>DIN d? join? HOLD-TAIL  q Q>DOUT d? join? HOLD-TAIL ;


: HOLD-PUSH ( n n n -- n n )   \ the sides to pair: a provided one copied
   {: got:n want:n role:n :}
   HOLD-N @ 1 + HOLD-FRAME * HOLD-ENSURE
   HOLD-N @ {: f:n :}   1 HOLD-N +!
   TRAIL-N @ f 0 HF !   FV @ f 1 HF !   0 f HF-NK HF !   HOLD-I-N @ f HF-IS HF !
   role ROLE-D1 and 0 <> {: d1:bool :}   role ROLE-D2 and 0 <> {: d2:bool :}
   role ROLE-D1 ROLE-D2 or and 0= {: join:bool :}
   \ demanded sides first, so a tail both sides share is held rigid
   d1 IF got RES-TRUE join HOLD-SIDE THEN
   d2 IF want RES-TRUE join HOLD-SIDE THEN
   d1 join or IF got ELSE got QUOT-PROV-INST THEN {: g:n :}
   d2 join or IF want ELSE want QUOT-PROV-INST THEN {: w:n :}
   d1 0= IF g RES-FALSE join HOLD-SIDE THEN
   d2 0= IF w RES-FALSE join HOLD-SIDE THEN
   g w ;


\ Which var of an unbound var-to-var row pair binds while frames hold. Any other
\ pair binds as it comes and the post-drain check judges it.
: HOLD-SECOND? ( n n -- bool )   \ bind b rather than a
   {: a:n b:n :}
   HOLD-N @ 0= IF RES-FALSE EXIT THEN
   a ISROW b ISROW and 0= IF RES-FALSE EXIT THEN
   a PAY {: ia:n :}   b PAY {: ib:n :}
   ib HOLD-I? IF ia HOLD-I? 0= EXIT THEN
   ia HOLD-I? IF RES-FALSE EXIT THEN
   ia HOLD-OF {: fa:n :}
   fa -1 = IF RES-FALSE EXIT THEN
   ib HOLD-OF fa = IF RES-FALSE EXIT THEN
   ib  fa 1 HF @ >= ;


\ id is frame f's: made above its floor, held rigid by it, or instantiable
\ from its start on (an ancestor's instantiable tail is not f's own).
: HF-OWN? ( n n -- bool )
   {: f:n id:n :}
   id f 1 HF @ >= IF RES-TRUE EXIT THEN
   f id HF-K? IF RES-TRUE EXIT THEN
   f HF-IS HF @ id HOLD-I-FROM? ;


\ The check reads the drained graph, so the order the rows bound in cannot hide
\ the escape.
: HOLD-ESCAPE? ( -- bool )
   HOLD-N @ 1 - {: f:n :}
   f HF-NK HF @ 0 ?do
      f HF-NK 1 + i + HF @ MK-ROW {: k:n :}
      k R-RES {: kr:n :}
      kr ISROW IF f kr PAY HF-OWN? ELSE RES-FALSE THEN 0= IF
         k TAIL-SKOLEM !  kr TAIL-ROW !  RES-TRUE unloop EXIT
      THEN
   loop
   f 0 HF @ {: mark:n :}
   TRAIL-N @ mark ?do
      i cells TRAIL + @ {: e:n :}
      e 15 and {: tag:n :}   e 4 rshift {: id:n :}
      tag 2 <  f id HF-OWN? 0= and IF
         tag 1 = {: row?:bool :}
         row? IF id MK-ROW ELSE id MK-VAR THEN {: x:n :}
         f HF-NK HF @ 0 ?do
            f HF-NK 1 + i + HF @ MK-ROW {: k:n :}
            k R-RES {: kr:n :}
            kr x row? OCC-WALK IF
               k TAIL-SKOLEM !  x TAIL-ROW !  RES-TRUE unloop unloop EXIT
            THEN
         loop
      THEN
   loop
   RES-FALSE ;


\ A quotation's input rows flow in from whoever executes it, so their pairs are
\ pushed flipped; a pair demanded on both sides stays so at every depth.
defer U-DRAIN-XT ( n -- )
: ROLE-FLIP ( n -- n )
   dup 3 and  dup 0= IF drop 3 THEN  swap ROLE-NEG and ROLE-NEG xor or ;


\ A block part that must read no local rejects a block's scope as a local's
\ escape (SCOPE-HIT 3).
: BLOCK-PAIR ( n n -- ) {: got:n want:n :}
   got Q>BLOCK T-RES {: a:n :}   want Q>BLOCK T-RES {: b:n :}
   a ISVAR b ISVAR and IF
      a PAY b PAY <> IF a b PAY TV! THEN EXIT
   THEN
   a ISVAR IF
      a PAY NSCOPE-OF NS-KEPT = IF 3 SCOPE-HIT ! a b U-FAIL EXIT THEN
      b a PAY TV! EXIT
   THEN
   b ISVAR IF
      b PAY NSCOPE-OF NS-KEPT = IF 3 SCOPE-HIT ! a b U-FAIL EXIT THEN
      a b PAY TV! EXIT
   THEN
   a b <> IF 3 SCOPE-HIT ! a b U-FAIL THEN ;


\ The innermost open kept pair's role, 0 for none, and its wanted facts; the facts
\ of the quotations its slot hands it to run; the last of those with a fact it lacks.
variable KEPT-ROLE   variable KEPT-WANT   variable KEPT-RUN   variable KEPT-RUN-T

\ The stated facts F certainly has and G certainly lacks: only the run can tell an
\ opaque body's.
: FACTS-LACKED ( n n -- n ) {: f:n g:n :}
   f g or CTL-OPAQUE and 0 <> IF 0 EXIT THEN
   f g invert and CTL-STATABLE and ;

\ F or G is opaque, so only the run can tell whether they state the same facts.
: FACTS-LEFT? ( n n -- bool ) {: f:n g:n :}
   f g or CTL-OPAQUE and 0 <>  f g and CTL-STATABLE and CTL-STATABLE <>  and ;

\ F or G is opaque, so only the run can tell whether F has a stated fact G lacks.
: KEPT-LEFT? ( n n -- bool ) {: f:n g:n :}
   f g or CTL-OPAQUE and 0= IF RES-FALSE EXIT THEN
   f CTL-OPAQUE and 0 <> IF CTL-STATABLE ELSE f THEN
   g invert and CTL-STATABLE and 0 <> ;

\ UNIFY-GEN moves on entry and exit: no stamp holds the facts, holds and kept
\ roles a quotation pair changes.
: QUOT-PAIR ( n n -- )
   {: got:n want:n :}
   CUR-ROLE @ {: role:n :}   role ROLE-FLIP {: flip:n :}
   TRAIL-N @ {: mark:n :}   USP @ {: base:n :}   CUR-UPOS @ {: upos:n :}
   KEPT-ROLE @ {: kr0:n :}   KEPT-WANT @ {: kw0:n :}
   KEPT-RUN @ {: kn0:n :}   KEPT-RUN-T @ {: kt0:n :}
   1 UNIFY-GEN +!
   role ROLE-D1 ROLE-D2 or and {: dem:n :}
   dem ROLE-D1 ROLE-D2 or = {: inv:bool :}
   want Q>BLOCK T-RES {: b:n :}
   inv 0=  role ROLE-D2 and 0 <> and IF
      role ROLE-NEG and 0= UNIFY-KIND @ UK-COERCE = and IF NS-KEPT ELSE
         b ISVAR IF b PAY NSCOPE-OF ELSE 0 THEN
      THEN
   ELSE 0 THEN {: keeps:n :}
   keeps 0 <> {: kept:bool :}
   inv kept or 0=  kr0 0 <> and  role kr0 xor ROLE-NEG and 0 <> and {: handed:bool :}
   inv kept or handed or 0=  dem 0= and {: join:bool :}
   inv kept or handed or join or 0= {: runs:bool :}
   kept IF role KEPT-ROLE !  want Q>FACTS KEPT-WANT !  0 KEPT-RUN !  0 KEPT-RUN-T ! THEN
   got want role HOLD-PUSH {: g:n w:n :}
   w Q>DIN g Q>DIN flip PAIR-QUOT
   g Q>DOUT w Q>DOUT role PAIR-QUOT
   w Q>RIN g Q>RIN flip PAIR-QUOT
   g Q>ROUT w Q>ROUT role PAIR-QUOT
   g w BLOCK-PAIR   base U-DRAIN-XT
   kept IF
      KEPT-RUN @ KEPT-RUN-T @
      kr0 KEPT-ROLE !  kw0 KEPT-WANT !  kn0 KEPT-RUN !  kt0 KEPT-RUN-T !
   ELSE 0 0 THEN {: run-t:n :}
   got Q>FACTS or {: has:n :}
   UOK @ IF HOLD-ESCAPE? IF upos CUR-UPOS !  got want U-FAIL  -1 TAIL-HIT ! THEN THEN
   has want Q>FACTS FACTS-LACKED {: lack:n :}
   keeps NS-LEFT =  lack 0 <>  has CTL-OPAQUE and 0 <>  or  and {: left:bool :}
   \ Only the run can tell a fact of a body the check left.
   kept  has want Q>FACTS KEPT-LEFT? and
   inv  has want Q>FACTS FACTS-LEFT? and  or {: opaque:bool :}
   UOK @ IF
      inv IF
         has want Q>FACTS FACTS-LACKED  want Q>FACTS has FACTS-LACKED  or 0 <> IF got want U-FAIL THEN
      THEN
      kept left 0= and  lack 0 <> and IF
         role ROLE-NEG and 0 <> {: input:bool :}
         input IF want ELSE got Q>FACTS lack and 0= IF run-t ELSE 0 THEN THEN FACT-TERM !
         input IF kr0 0 <> IF MD-FACT-INPUT ELSE MD-FACT-PASSED THEN
         ELSE MD-FACT-UNSTATED THEN FACT-KIND !
         has got Q-FACTS!  lack FACT-HIT !  got want U-FAIL
      THEN
   THEN
   \ Facts are not trailed: a rolled-back trial can only add facts.
   TAIL-HIT @ UOK @ 0= or IF mark TRAIL-UNWIND ELSE
      left opaque or IF DW-QUOT LEFT-CALL! ELSE kept IF has got Q-FACTS! THEN THEN
      handed IF
         got Q>FACTS KEPT-RUN @ or KEPT-RUN !
         got Q>FACTS CTL-STATABLE and KEPT-WANT @ invert and 0 <> IF got KEPT-RUN-T ! THEN
      THEN
      join IF g Q>FACTS w Q>FACTS or {: f:n :}  f g Q-FACTS!  f w Q-FACTS! THEN
      runs IF got Q>FACTS w Q>FACTS or w Q-FACTS! THEN
      \ The load rejects a left quotation its callee keeps, so one it accepts is run.
      runs left or  role ROLE-D2 and 0 <> and  INPUT-KIND? and IF got INH-CHARGE THEN
   THEN
   -1 HOLD-N +!
   1 UNIFY-GEN +! ;


: ROLE-ALIAS ( n n -- n n )
   {: a:n b:n :}
   a T-BOUND-VAR? IF a T-RES TAG T-QUOT = a T-PROV? and IF CUR-ROLE @ ROLE-D1 invert and CUR-ROLE ! THEN THEN
   b T-BOUND-VAR? IF b T-RES TAG T-QUOT = b T-PROV? and IF CUR-ROLE @ ROLE-D2 invert and CUR-ROLE ! THEN THEN
   a b ;


\ Both sides are walked, as each walk raises NSCOPE on its variables; QUOT-HIT
\ then answers for the side that failed.
: NO-SCOPE-PAIR? ( n n -- bool ) {: a:n b:n :}
   a NO-SCOPE-PTR? QUOT-HIT @ {: oka:bool qa:n :}
   b NO-SCOPE-PTR? {: okb:bool :}
   okb IF qa QUOT-HIT ! THEN
   oka okb and ;


\ CUR-ROLE takes bits 0-2; the other four are flags.
: U-CTX ( -- n )
   CUR-ROLE @
   CUR-STRICT @ IF 8 or THEN  CUR-QUOT @ IF 16 or THEN
   CUR-CALL @ IF 32 or THEN  CUR-ARG @ IF 64 or THEN ;

\ False stamps a with this pair.
: PARAM-REPEAT? ( n n -- bool ) {: a:n b:n :}
   a PAY {: pid:n :}   U-CTX {: ctx:n :}
   pid cells PARAMUG + @ UNIFY-GEN @ =  pid cells PARAMUB + @ b =  and
   pid cells PARAMUC + @ ctx =  and  pid cells PARAMUL + @ CUR-LIT @ =  and
   IF RES-TRUE EXIT THEN
   UNIFY-GEN @ pid cells PARAMUG + !  b pid cells PARAMUB + !
   ctx pid cells PARAMUC + !  CUR-LIT @ pid cells PARAMUL + ARENA-CELL!
   RES-FALSE ;

\ A wanted side that is a variable whose chain is provided demands nothing of a
\ literal.
: U-TYPE   \ ( t1 t2 -- )
   ROLE-ALIAS  dup T-BOUND-VAR? IF dup T-PROV? IF 0 CUR-LIT ! THEN THEN
   T-RES swap T-RES swap
   2dup NO-SCOPE-PAIR? 0= IF STORE-HIT SCOPE-HIT ! U-FAIL EXIT THEN
   2dup = IF 2drop EXIT THEN
   2dup SCOPE-INTRO-READY? IF SCOPE-INTRO-PAIR-XT EXIT THEN
   2dup FORALL-OPEN-READY? IF FORALL-OPEN-XT EXIT THEN
   over TAG T-STALE =  over TAG T-STALE =  and IF
     over STALE>INNER over STALE>INNER PAIR 2drop ELSE
   over TAG T-FORALL = over TAG T-FORALL = and IF
     2dup FORALL-PAIR 2drop ELSE
   over TAG T-QUOT =  over TAG T-QUOT =  and IF
     QUOT-PAIR ELSE
   \ a pointee is read and written: both sides demanded
   over TAG T-PTR =  over TAG T-PTR =  and IF
     CUR-ARG @ >r 0 CUR-ARG !   CUR-ROLE @ >r  CUR-ROLE @ ROLE-NEG and ROLE-D1 or ROLE-D2 or CUR-ROLE !
     over PTR>INNER T-RES over PTR>INNER T-RES PAIR-STRICT
     r> CUR-ROLE !  r> CUR-ARG ! 2drop ELSE
   over TAG T-ATOM =  over TAG T-ATOM =  and IF
     2dup ATOM-OK? IF 2drop ELSE U-FAIL THEN ELSE
   2dup LOAN-FIELD-PAIR? IF 2drop ELSE
   2dup FIELD-PAIR? IF 2drop ELSE
   2dup FIELD-COERCE? IF 2drop ELSE
   over TAG T-PARAM =  over TAG T-PARAM =  and IF
     2dup PARAM-REPEAT? IF 2drop ELSE
     2dup PARAM-HID-OK? IF 2dup PARAM-PAIR-ARGS 2drop ELSE U-FAIL THEN THEN ELSE
   \ only a whole-bundle transport op may bind a layout cell; a stale layout
   \ cell reaches here: a typed use of the bundle, named E-STALE-READ
   2dup LAYOUT-BLOCK? IF STALE-NOTE U-FAIL ELSE
   over ISVAR IF
     over PAY over TY-OCC? IF U-FAIL ELSE
       over PAY over RAW-BLOCK? IF U-FAIL ELSE swap PAY ROLE-D2 TV-BIND THEN THEN ELSE
   dup ISVAR IF
     dup PAY  rot  tuck TY-OCC? IF U-FAIL ELSE
       over PAY over RAW-BLOCK? IF U-FAIL ELSE swap PAY ROLE-D1 TV-BIND THEN THEN ELSE
   over TAG T-CON =  over TAG T-CON =  and IF
     2dup CON-OK? IF 2drop ELSE U-FAIL THEN
   ELSE STALE-NOTE U-FAIL THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN ;


: LOGHID-FAMILY? ( n n -- bool ) {: th:n tl:n :}
   th HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   tl TAG T-PARAM = 0= IF RES-FALSE EXIT THEN
   tl HIDDEN-PARAM? IF RES-FALSE EXIT THEN
   tl LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
   th CELL>FAM tl PARAM>FAM = ;   \ th may be a stale window cell
: LOGHID-AT? ( n n -- bool ) {: rh:n rl:n :}
   LAYOUT-XPORT @ 0 <> IF RES-FALSE EXIT THEN
   rh P>TYPE T-RES {: th:n :}
   th rl P>TYPE T-RES LOGHID-FAMILY? 0= IF RES-FALSE EXIT THEN
   th HIDDEN-SLOT@ th T-WIDTH 1 - = ;   \ whole group: tag on top
: LOGHID-ROWS ( n n -- n n ) {: rh:n rl:n :}
   rl P>TYPE T-RES {: tl:n :}
   tl rl P>REST LAYOUT-PUSH-FIELDS {: re:n :}
   rh re ;
\ The open var of logical term l at a width slot where hidden term h's
\ argument is wider than the var's one cell: latch both, as ONE-CELL-MET does.
: WIDTH-VAR-MET? ( n n -- bool ) {: l:n h:n :}
   0 BEGIN dup l PARAM>ARGC < WHILE
      l PARAM>FAM over TFAM-WIDTH-SLOT-XT IF
         l over PARAM>ARG T-UNSTALE {: la:n :}
         h over PARAM>ARG T-UNSTALE {: ha:n :}
         la T-WIDTH ha T-WIDTH <> IF
            la ISVAR IF
               MD-ONE-CELL ha la PAY CELL-HIT!  drop RES-TRUE EXIT
            THEN
            la LAYOUT-PARAM?  ha TAG T-PARAM =  and IF
               la ha TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
            THEN
         THEN
      THEN
      1 +
   REPEAT drop RES-FALSE ;
\ A logical term narrower than the hidden group fails the PAIR at its top slot.
: LOGHID-WIDTH ( n n -- n n ) {: rh:n rl:n :}
   rl P>TYPE T-UNSTALE {: tl:n :}
   rh P>TYPE T-UNSTALE {: th:n :}
   tl T-WIDTH th T-WIDTH <> IF tl th WIDTH-VAR-MET? drop THEN
   rh rl ;
: LOGHID-EXPAND ( n n -- ) LOGHID-WIDTH LOGHID-ROWS PAIR ;
: LOGHID-EXPAND-REV ( n n -- ) LOGHID-WIDTH LOGHID-ROWS swap PAIR ;

\ An unbound UNSIZED var atop rv may take whole the wider group whose tag is
\ atop rh; LOGHID-EXPAND then pairs the group's fields.
: UNSIZED-AT? ( n n -- bool ) {: rh:n rv:n :}
   LAYOUT-XPORT @ 0 <> IF RES-FALSE EXIT THEN
   rv P>TYPE T-RES {: v:n :}
   v ISVAR 0= IF RES-FALSE EXIT THEN
   v PAY TVK@ TVK-UNSIZED <> IF RES-FALSE EXIT THEN
   rh P>TYPE T-RES {: th:n :}
   th TAG T-STALE = IF RES-FALSE EXIT THEN
   th HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   th T-WIDTH {: w:n :}
   w 1 > 0= IF RES-FALSE EXIT THEN
   th HIDDEN-SLOT@ w 1 - <> IF RES-FALSE EXIT THEN
   th TYPE-CLOSED? 0= IF RES-FALSE EXIT THEN
   th LAYOUT-MAYBE-LINEAR? 0= ;
: UNSIZED-BIND ( n n n -- ) {: rh:n rv:n mask:n :}
   rh P>TYPE T-RES MK-LOGICAL  rv P>TYPE T-RES PAY  mask TV-BIND ;

\ An UNSIZED var facing a group UNSIZED-AT? accepts takes it, provided (mask 0).
: UNSIZED-MEET ( n n -- )
   R-RES swap R-RES swap
   BEGIN over TAG S-PUSH =  over TAG S-PUSH =  and WHILE
      2dup UNSIZED-AT? IF 2dup 0 UNSIZED-BIND THEN
      2dup swap UNSIZED-AT? IF 2dup swap 0 UNSIZED-BIND THEN
      swap VALUE-REST 0= IF 2drop EXIT THEN R-RES
      swap VALUE-REST 0= IF 2drop EXIT THEN R-RES
   REPEAT 2drop ;

: LOGHID-JOIN? ( n n -- bool )
   {: rh:n rl:n :}
   rh rl LOGHID-AT? 0= IF RES-FALSE EXIT THEN
   rl P>TYPE T-RES T-WIDTH  rh P>TYPE T-RES T-WIDTH = ;


\ Loop edge proof b carries entry proof a on a cell of type t: equal, or none
\ where a is normal and t is not stale, so the edge cell holds t itself.
: CP-CARRIES? ( n n n -- bool ) {: a:n b:n t:n :}
   a b CP-SAME? IF RES-TRUE EXIT THEN
   a 0= b 0= 0= or IF RES-FALSE EXIT THEN
   a CP-KIND CP-NORMAL <> IF RES-FALSE EXIT THEN
   t T-RES TAG T-STALE <> ;


\ The row below the group at grp, true when each field and node's proof pass
\ CP-CARRIES?, the entry side first (node when `entry`).
: GROUP-META= ( n n bool -- n bool )
   {: node:n grp:n entry:bool :}
   grp  grp P>TYPE T-RES T-WIDTH 0 ?do
      R-RES dup TAG S-PUSH <> IF RES-FALSE unloop EXIT THEN
      entry IF node ELSE dup THEN P>TYPE >r
      dup P>TYPE T-UNSTALE node P>PROOF PF-NO-LIT swap FIELD-PROOF
      over P>PROOF PF-NO-LIT  entry 0= IF swap THEN  r> CP-CARRIES?
      0= IF RES-FALSE unloop EXIT THEN
      dup P>LOST node P>LOST <> IF RES-FALSE unloop EXIT THEN
      P>REST
   loop RES-TRUE ;


\ Loop edge b carries entry row a's proofs and lost lineage; a logical cell
\ compares with each field of its group, and a CP-VALUE? fact is none.
: ROW-META= ( n n -- bool )
   {: a:n b:n :}
   a R-RES {: an:n :}  b R-RES {: bn:n :}
   an TAG S-PUSH = {: ap:bool :}  bn TAG S-PUSH = {: bp:bool :}
   ap bp or 0= IF RES-TRUE EXIT THEN
   ap bp and 0= IF RES-FALSE EXIT THEN
   bn an LOGHID-JOIN? IF
      an bn RES-TRUE GROUP-META= IF an P>REST swap RECURSE ELSE drop RES-FALSE THEN EXIT
   THEN
   an bn LOGHID-JOIN? IF
      bn an RES-FALSE GROUP-META= IF bn P>REST RECURSE ELSE drop RES-FALSE THEN EXIT
   THEN
   an P>PROOF PF-NO-LIT bn P>PROOF PF-NO-LIT an P>TYPE CP-CARRIES? 0= IF RES-FALSE EXIT THEN
   an P>LOST bn P>LOST <> IF RES-FALSE EXIT THEN
   an P>REST bn P>REST RECURSE ;


\ A tail one path holds stale and the other as the row it wraps joins stale,
\ unless the joined facts hold its catch's success, as a cell's proof does.
: JOIN-TAIL ( n n -- n n ) {: a:n b:n :}
   a STALE-ROW? IF a STALE>INNER R-RES b = IF a JOIN-FACTS @ ROW-VIEW-AT dup EXIT THEN THEN
   b STALE-ROW? IF b STALE>INNER R-RES a = IF b JOIN-FACTS @ ROW-VIEW-AT dup EXIT THEN THEN
   a b ;

\ A logical cell meeting its group joins as its W fields, each merged with the
\ group's field, so the joined row holds the group.
: ROW-JOIN-PREP ( n n -- n n )
   {: a:n b:n :}
   a R-RES {: an:n :}  b R-RES {: bn:n :}
   an TAG S-PUSH <> bn TAG S-PUSH <> or IF
      an bn JOIN-TAIL swap ROW-NO-PROOF swap ROW-NO-PROOF EXIT
   THEN
   bn an LOGHID-JOIN? IF an an P>REST CELL-FIELDS bn RECURSE EXIT THEN
   an bn LOGHID-JOIN? IF an bn bn P>REST CELL-FIELDS RECURSE EXIT THEN
   an P>REST bn P>REST RECURSE {: ar:n br:n :}
   an P>PROOF bn P>PROOF CP-SAME? IF
      an JOIN-FACTS @ P-VIEW-TYPE ar MK-PUSH {: ao:n :}
      bn JOIN-FACTS @ P-VIEW-TYPE br MK-PUSH {: bo:n :}
      an P>PROOF ao P-PROOF!  bn P>PROOF bo P-PROOF!
      an P>LOST bn P>LOST or dup ao P-LOST! bo P-LOST!
      ao bo EXIT
   THEN
   an P>TYPE ar MK-PUSH {: ao:n :}
   bn P>TYPE br MK-PUSH {: bo:n :}
   an P>LOST bn P>LOST or dup ao P-LOST! bo P-LOST!
   ao bo ;


\ A spine row pair carries encoded cursor -(c+2); its type pair gets slot c,
\ its rest pair cursor c+1. Non-spine row pairs inherit the enclosing slot.
: UPOS-SPINE? ( n -- bool ) -1 < ;
: UPOS-REST ( n -- n ) dup UPOS-SPINE? IF 1 - THEN ;
: UPOS-TYPE ( n -- n ) dup UPOS-SPINE? IF negate 2 - THEN ;

: U-ROW-DESCEND ( n n -- ) {: r1:n r2:n :}
   CUR-UPOS @ {: e:n :}
   0 CUR-LIT !
   e UPOS-REST CUR-UPOS !  r1 P>REST r2 P>REST PAIR
   0 CUR-CALL !
   r1 P>PROOF dup CP-LIT? 0= IF drop 0 THEN CUR-LIT !
   e UPOS-TYPE CUR-UPOS !  r1 P>TYPE r2 P>TYPE PAIR ;

: U-CALL-TAIL ( n n -- ) {: r1:n r2:n :}
   CALL-ARMED @ CUR-CALL @ and 0= IF EXIT THEN
   r1 r2 = r1 ISROW or r2 ISROW or IF
      0 CALL-ARMED !
      CALL-FREEZE-XT
   THEN ;


\ Implicit callback tails describe a fixed window. During quotation comparison
\ they may share another tail, but may not absorb a visible input or output.
: QUOT-ROW-BLOCK? ( n n -- bool )
   {: v:n row:n :}
   CUR-QUOT @ 0= IF RES-FALSE EXIT THEN
   v PAY RVK-QUOT? 0= IF RES-FALSE EXIT THEN
   row ISROW 0= ;


\ Whether row var r sits in a cell of row x while a call's input binds r to x;
\ inside a callable argument's own effect it is that effect's mismatch.
: CALL-CYCLE? ( n n -- bool )
   CELL-OCC?  UNIFY-KIND @ UK-CALL = and  CUR-QUOT @ 0= and ;

\ Whether row var r meets the stale row that wraps r itself: a read of that tail.
: SELF-STALE? ( n n -- bool ) {: r:n x:n :}
   x STALE-ROW? 0= IF RES-FALSE EXIT THEN
   x STALE>INNER R-RES r = ;
: SELF-STALE-NOTE ( n n -- n n ) STALE-NOTE  -1 STALE-SELF ! ;

: U-ROW ( n n -- )
   R-RES swap R-RES swap 2dup U-CALL-TAIL
   2dup = IF 2drop EXIT THEN
   2dup HOLD-SECOND? IF swap THEN
   over ISROW IF
      dup ROW-VALUE? 0= IF U-FAIL EXIT THEN
      2dup QUOT-ROW-BLOCK? IF U-FAIL ELSE
         2dup ROW-OCC? IF
            2dup SELF-STALE? IF SELF-STALE-NOTE THEN  2drop RES-FALSE UOK !
         ELSE swap PAY RV! THEN
      THEN EXIT
   THEN
   dup ISROW IF
      over ROW-VALUE? 0= IF U-FAIL EXIT THEN
      2dup swap QUOT-ROW-BLOCK? IF U-FAIL ELSE
         2dup swap ROW-OCC? IF
            2dup swap SELF-STALE? IF SELF-STALE-NOTE THEN
            2dup swap CALL-CYCLE? IF U-FAIL  -1 CYCLE-HIT ! ELSE 2drop RES-FALSE UOK ! THEN
         ELSE PAY RV! THEN
      THEN EXIT
   THEN
   \ Taking a cell from a stale tail reads it.
   over STALE-ROW? over STALE-ROW? or IF STALE-NOTE U-FAIL EXIT THEN
   \ Zero terminates a closed evaluator row; it has no cell to descend into.
   over TAG S-PUSH <> over TAG S-PUSH <> or IF U-FAIL EXIT THEN
   UNIFY-KIND @ UK-JOIN <> IF
      2dup UNSIZED-AT? IF 2dup ROLE-D1 UNSIZED-BIND THEN
      2dup swap UNSIZED-AT? IF 2dup swap ROLE-D2 UNSIZED-BIND THEN
   THEN
   \ LOGHID expansion re-pairs the whole row with W-1 extra hidden cells. The
   \ spine cursor is not slot-aligned past it: drop to no-position.
   2dup LOGHID-AT? IF -1 CUR-UPOS ! LOGHID-EXPAND EXIT THEN
   2dup swap LOGHID-AT? IF -1 CUR-UPOS ! swap LOGHID-EXPAND-REV EXIT THEN
   U-ROW-DESCEND ;


: U-DRAIN ( n -- )
   {: base:n :}
   BEGIN USP @ base > UOK @ and WHILE
     UNPAIR  over ROW-NODE? over ROW-NODE? or IF U-ROW ELSE U-TYPE THEN
   REPEAT ;


: U-DRAIN-INSTALL ( -- ) [: U-DRAIN ;] is U-DRAIN-XT ;
U-DRAIN-INSTALL


: UNIFY ( n n -- bool )
   over FORALL-INPUT-ROOT !
   1 UNIFY-GEN +!
   0 USP !  RES-TRUE UOK !  0 CUR-STRICT !  0 CUR-QUOT !
   0 FORALL-OPEN-N !
   SCOPE-INTRO-ON @ INPUT-KIND? and CUR-ARG !
   CALL-ARMED @ CUR-CALL !
   0 UF-ACT !  0 UF-EXP !  0 UF-SET !  0 TAIL-HIT !  0 LIT-HIT !  0 CYCLE-HIT !  0 CUR-LIT !
   UNIFY-KIND @ UK-JOIN = IF 0 ELSE ROLE-D2 THEN CUR-ROLE !   0 HOLD-N !   0 HOLD-I-N !
   0 KEPT-ROLE !
   -2 CUR-UPOS !  -1 UF-POSN !   \ root row pair opens the spine at cursor 0
   PAIR  0 U-DRAIN
   UOK @ ;


: UNIFY-EXACT ( n n -- bool )
   UK-EXACT UNIFY-KIND !
   UNIFY ;

: UNIFY-IN ( n n -- bool )
   UK-INPUT UNIFY-KIND !
   UNIFY FORALL-OPEN-CHECK and
   UK-EXACT UNIFY-KIND ! ;

: UNIFY-CALL ( n n -- bool )
   UK-CALL UNIFY-KIND !
   UNIFY FORALL-OPEN-CHECK and
   UK-EXACT UNIFY-KIND ! ;

: UNIFY-COERCE ( n n -- bool )
   UK-COERCE UNIFY-KIND !
   UNIFY
   UK-EXACT UNIFY-KIND ! ;


: UNIFY-JOIN ( n n -- bool )
   UK-JOIN UNIFY-KIND !
   UNIFY
   UK-EXACT UNIFY-KIND ! ;


\ A zero cell is never written, so a page no var reached holds no memory.
: TV-CELL-CLEAR ( ^n -- )
   dup @ 0 <> IF 0 swap ! ELSE drop THEN ;

\ Every var id comes from FRESH, so only cells 0..FV-1 can be bound since
\ the previous reset.
: TV-CLEAR-FROM ( n -- )
   BEGIN dup FV @ < WHILE
     dup cells TVT + TV-CELL-CLEAR
     dup cells RVT + TV-CELL-CLEAR
     dup cells TVK + TV-CELL-CLEAR
     dup cells NSCOPE + TV-CELL-CLEAR
     dup cells NLINEAR + TV-CELL-CLEAR
     dup cells TVP + TV-CELL-CLEAR
     dup cells TVO + TV-CELL-CLEAR
     dup cells TVI + TV-CELL-CLEAR
     dup cells TVS + TV-CELL-CLEAR
     1 +
   REPEAT drop ;


: TV-RESET ( -- ) 0 TV-CLEAR-FROM ;
\ THDMASK/THRMASK: the running AND-fold of the intact masks of every throw edge
\ of the body being checked. THSET says whether any edge was seen.
SCRATCH{
variable THDMASK  variable THRMASK  variable THSET
}SCRATCH
variable XROW  variable XRROW
SCRATCH{
variable XSET  variable PATH
\ the scope of the definition's own locals block, 0 for none
variable DEF-LSC
variable DEADERR
variable OK   variable DCUR   variable UNCK   variable BROW
variable RCUR   variable RBROW
variable XFACT
PTR-VARIABLE DEADTA  variable DEADTU
}SCRATCH
0 constant PATH-LIVE
1 constant PATH-MAY
2 constant PATH-DEAD
: PATH! ( n -- ) PATH ! ;
: PATH-LIVE? ( -- bool ) PATH @ PATH-LIVE = ;
: PATH-MAY? ( -- bool ) PATH @ PATH-MAY = ;
: PATH-DEAD? ( -- bool ) PATH @ PATH-DEAD = ;
\ The state two paths join to: the least of the two in the order above.
: PATH-JOIN ( n n -- n ) min ;

\ A fresh check's walk state over the term pools as they stand.
: NEW-WALK ( -- )
   0 CALL-ARMED !  0 CALL-HIT !
   -1 OK ! 0 UNCK ! 0 CATCH-PF-N ! 0 CATCH-N ! 0 FACTS ! 0 XFACT ! 0 USP !
   0 LAYOUT-XPORT !
   TRAIL-RESET   0 TRIAL-DEPTH !   LIN-TAINT-RESET
   FRESH MK-ROW dup BROW ! DCUR !
   FRESH MK-ROW dup RBROW ! RCUR ! ;

\ NMAP and ROWMAP hold variable ids NEW gives out, so NEW clears them.
SCRATCH{
PTR-VARIABLE NMAP-P   variable NMAP-CAP   \ the slots and their count
}SCRATCH
create ROWMAP 26 cells allot
: NMAP-RESET ( -- )
   NMAP-P @ 0 NMAP-CAP @ ARENA-CELLS-UNBOUND ;
: ROWMAP-RESET 0 BEGIN dup cells ROWMAP + UNBOUND swap ! 1 + dup 25 > UNTIL drop ;

: NEW ( -- )
   TV-RESET 0 FV ! 0 SPN ! 0 QEN ! 0 PTRN !  0 STLN !
   RIGID-RESET
   0 ATOMN ! 0 TERM-NAME-N ! 0 PARAMN ! 0 PARAM-SCR-N ! 0 PARG-N !
   NMAP-RESET ROWMAP-RESET
   NEW-WALK ;
variable VSIG
SCRATCH{
variable DEXP   variable DACT
\ DEND: the captured DEXP DACT pair is the declared outputs and the body's final
\ stack.
variable DEND
variable DF-ACT   variable DF-EXP
\ CVLIVE holds the SUMV id of the variant a `construct family variant` step is
\ applying; UF>DIAG latches it into DVAR. -1 is no variant in scope.
variable DVAR
variable CVLIVE
\ The construct form's token state.
variable CONM      \ 0 off | 1 expecting family token | 2 expecting variant token
variable CONFAM    \ resolved family id while CONM = 2
\ Payload slot of the captured mismatch from the top of the failed expected-row
\ element; -1 is unknown (a row-level or post-LOGHID failure).
variable DPOS
variable SGSEEN   variable SGDECL-BAD   variable SGIN   variable SGOUT
variable SGRIN  variable SGROUT  variable SGDBASE  variable SGRBASE
\ The rows a split-str definition was written with, which its callers see.
variable SGWIN  variable SGWOUT  variable SGWRIN  variable SGWROUT
PTR-VARIABLE SGA  variable SGU
}SCRATCH
$1000 constant TOKBUF-INIT-CAP
$10000 constant TOKBUF-GRAIN
create FAILTK-BOOT TOKBUF-INIT-CAP allot
create TKF-BOOT TOKBUF-INIT-CAP allot
create NMB-BOOT TOKBUF-INIT-CAP allot
\ CHECK-RESET ensures the family for the whole scan text, and a decoded payload
\ is never longer than its raw slice of that text, so it needs no ceiling.
create SDEC-BOOT TOKBUF-INIT-CAP allot
PERSISTED-PTR-VARIABLE FAILTK-P   PERSISTED-PTR-VARIABLE TKF-P   PERSISTED-PTR-VARIABLE NMB-P   PERSISTED-PTR-VARIABLE SDEC-P   variable TOKBUF-CAP-U
variable FAILTU
FAILTK-BOOT FAILTK-P !   TKF-BOOT TKF-P !   NMB-BOOT NMB-P !   SDEC-BOOT SDEC-P !
TOKBUF-INIT-CAP TOKBUF-CAP-U !
: FAILTK-FIELD FAILTK-P 0 ptr-field ;
: TKF-FIELD TKF-P 0 ptr-field ;
: NMB-FIELD NMB-P 0 ptr-field ;
: SDEC-FIELD SDEC-P 0 ptr-field ;
: FAILTK FAILTK-FIELD @ ;
: TKF TKF-FIELD @ ;
: NMB NMB-FIELD @ ;
: SDEC SDEC-FIELD @ ;
: FAILTK! FAILTK-FIELD ! ;
: TKF! TKF-FIELD ! ;
: NMB! NMB-FIELD ! ;
: SDEC! SDEC-FIELD ! ;
: TOKBUF-ROUND-CAP {: need :}
   need 1 - TOKBUF-GRAIN / 1 + TOKBUF-GRAIN * ;
: TOKBUF-ALLOC ( n -- ^u8 ) {: bytes:n :}
   bytes map-anon 0 <> IF drop bytes s" the checker's token buffer" REJECTION:MAP-PASS THEN ;

: CCOPY ( ^u8 ^u8 n -- ) {: a:^ d:^ u:n :}
   0 BEGIN dup u < WHILE
      dup a + c@
      over d + c!
      1 +
   REPEAT drop ;

: TOKBUF-CARRY ( ^u8 n -- ^u8 )
   {: old:^ cap:n :}
   cap TOKBUF-ALLOC {: new:^ :}
   old new TOKBUF-CAP-U @ CCOPY  new ;

\ A grown buffer starts with the old one's bytes, and the old mapping stays:
\ a caller may hold a pointer into it across a TOKBUF-ENSURE. A grow at least
\ doubles the capacity, so the old mappings kept total less than the current one.
: TOKBUF-GROW {: need :}
   need TOKBUF-CAP-U @ 2 * max TOKBUF-ROUND-CAP {: cap :}
   FAILTK cap TOKBUF-CARRY FAILTK!
   TKF cap TOKBUF-CARRY TKF!
   NMB cap TOKBUF-CARRY NMB!
   SDEC cap TOKBUF-CARRY SDEC!
   cap TOKBUF-CAP-U ! ;
: TOKBUF-ENSURE {: need :}
   need TOKBUF-CAP-U @ <= IF exit THEN
   need TOKBUF-GROW ;

variable TOKIX  variable FAILIX
\ The pin is a call in the definition's own body: no tick's operand and in no quotation.
variable PIN-BODY-CALL
SCRATCH{
\ The verdict CHECK-VERDICT gave the diagnostic rendered next; VERDICT-NONE
\ until the verdict.
variable DVERD
PTR-VARIABLE TBASE  variable TBLEN  variable TI  variable TSTART
}SCRATCH

\ TBASE's cell holds the checked source base pointer, so it is declared storage
\ and a plain fetch keeps the ^u8 role.
: TBASE@ ( -- ^u8 )
   TBASE @ ;

: TADDR ( n -- ^u8 )
   TBASE@ swap + ;

: DEAD-OWNER! ( str -- ) {: s:str :}
   s STR:LEN DEADTU !  s STR:DATA DEADTA ! ;

\ The path ends at the token TSTART..TI, which E-DEAD-CODE names.
: TOKEN-DEAD! ( -- )
   TSTART @ TADDR  TI @ TSTART @ - >str  DEAD-OWNER!  PATH-DEAD PATH! ;

: TBYTE@ ( n -- n )
   TADDR c@ ;

: LIN-CON? ( n -- bool )
   T-RES dup TAG T-CON <> IF drop RES-FALSE EXIT THEN
   PAY CT-LINEAR? ;

\ FIELD-INNER requires a RESOLVED param term: `t` here is usually a bound var
\ whose payload is a VAR id, so the inner descent must go through `t T-RES`.
SCRATCH{
variable LTC-P
}SCRATCH
: LIN-TYPE-COUNT* ( n -- n ) {: t:n :}
   t T-RES TAG case
      T-CON of t LIN-CON? IF 1 ELSE 0 THEN endof
      \ A linear cell a throw left stale is still the caller's to account for:
      \ the stale wrapper hides the type, never the ownership.
      T-STALE of t T-RES STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER endof
      T-PTR of 0 endof
      T-QUOT of 0 endof
      T-ATOM of 0 endof
      T-PARAM of
         t FIELD-PARAM? IF t T-RES FIELD-INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER ELSE
            t T-RES LTC-P !
            LTC-P @ HIDDEN-PARAM? IF
               LTC-P @ HIDDEN-SLOT@  LTC-P @ T-WIDTH 1 -  = IF
                  LTC-P @ LAYOUT-LINEAR-COUNT               \ one bundle: count at the tag only
               ELSE 0 THEN
            ELSE LTC-P @ LAYOUT-PARAM? IF
               LTC-P @ LAYOUT-LINEAR-COUNT                  \ one conservative logical cell
            ELSE 0 THEN THEN
         THEN
      endof
      0 swap
   endcase ;
: LIN-TYPE-COUNT ( n -- n ) TWALK-RESET LIN-TYPE-COUNT* ;

: LIN-ROW-COUNT ( n -- n )
   0 swap
   BEGIN dup R-RES TAG S-PUSH = WHILE
      dup R-RES P>TYPE LIN-TYPE-COUNT rot + swap
      R-RES P>REST
   REPEAT drop ;

: LIN-TOTAL ( n n -- n )
   LIN-ROW-COUNT swap LIN-ROW-COUNT + ;

\ A step's data and return rows before it runs, for LIN-DELTA.
: LIN-SNAPSHOT ( -- n n )
   DCUR @ RCUR @ ;

: LIN-EXPLICIT? ( n n -- bool )
   LIN-TOTAL 0 <> ;

global
\ A failure site latches a reason code beside the token pin. The first reason
\ wins, only while the pin is open, so it describes the pinned token.
1 constant MD-FAM-UNKNOWN     \ match family token resolves nothing in signature scope
2 constant MD-FAM-KIND        \ match family is not a sum or enum
private
3 constant MD-SCRUT           \ top of stack is not a sum/enum bundle
4 constant MD-FAM-MISMATCH    \ top bundle belongs to a different family
5 constant MD-VAR-UNKNOWN     \ variant not declared by the matched family
6 constant MD-VAR-DUP         \ duplicate variant branch
7 constant MD-MISSING-OF      \ variant token not followed by OF
8 constant MD-NONEXH          \ ;MATCH with unseen variants
9 constant MD-STRAY           \ stray ;match / closer over a foreign frame
10 constant MD-TRUNC          \ unterminated match form at definition end
12 constant MD-QUOT           \ match inside a quotation: open rows carry no scrutinee
13 constant MD-OPEN-ARGS      \ open-arg parametric scrutinee (one conservative cell)
14 constant MD-JOIN           \ branch outputs do not unify
global
15 constant MD-CON-FAM        \ construct family not declared in the active package
16 constant MD-CON-KIND       \ construct family is not a sum or enum
17 constant MD-CON-VAR        \ construct variant not declared by the family
private
18 constant MD-CON-TRUNC      \ construct missing its family/variant operand
19 constant MD-DIVBAR         \ block collective/barrier reached under divergent control
20 constant MD-EXEC-OPAQUE    \ execute of an opaque xt: fetched from untyped memory (RSEXEC T-VAR) or the `xt` atom
21 constant MD-CATCH-OPAQUE   \ catch of an opaque xt (RSCATCH, as RSEXEC)
22 constant MD-RIGID-REGION   \ two host allocations differ in host region (which allocation)
23 constant MD-RIGID-EXTENT   \ two host allocations differ in extent (bounds)
24 constant MD-RIGID-GEN      \ stale mutation generation: index outlived the container's epoch
25 constant MD-RIGID-XDOM     \ rigid-identity domain confusion: a region/extent/generation used where another is required
26 constant MD-RAW-PTR        \ a pointer met an undeclared raw storage cell (RAW-OK? T-PTR)
27 constant MD-RAW-FIELD      \ ptr-field on an undeclared raw storage base
28 constant MD-UNDERFLOW      \ a step or transport reached under the definition's declared inputs
29 constant MD-NULL-PTR       \ a nominal or a pointer read through NULL-PTR (BASE-BLOCK?)
30 constant MD-DBASE-PTR      \ the same through data-base, at any pointee depth
31 constant MD-RAW-EXEC       \ an execution token met an undeclared cell or a base address (FENCE-EXEC)
107 constant MD-RAW-FAMILY    \ a nominal family value met an undeclared raw storage cell (RAW-OK? FENCE-FAMILY)
32 constant MD-STALE-READ     \ a token read a cell `catch` left stale (U-TYPE met a T-STALE)
34 constant MD-SCOPE-KIND     \ a scope identity was used as a value type
35 constant MD-C2-COPY       \ a C2 exclusive value was copied by a transport
36 constant MD-C2-DROP       \ a C2 exclusive value was discarded by a transport
37 constant MD-C2-ESCAPE     \ a C2 owner or loan survived its scope boundary
38 constant MD-EFFECT-DEPTH  \ an effect deeper than EFFECT-DEPTH-MAX levels (CHECK-DEPTH-FITS)
40 constant MD-TOP-UNKNOWN   \ a top-level token read a cell beneath the cells the interpret row knows (TOP-UNKNOWN)
41 constant MD-TAIL-ESCAPE   \ a declared callable's implicit tail escaped into a row that outlives the comparison (QUOT-PAIR TAIL-HIT)
42 constant MD-LIT-FIT       \ a literal reached a fixed-width type it does not fit (LIT-FITS? LIT-HIT)
43 constant MD-ROW-CYCLE     \ a row would contain itself (U-ROW CELL-OCC? CYCLE-HIT)
45 constant MD-IS-UNKNOWN    \ an `is` target names no word (IS-TOK)
46 constant MD-IS-NOT-DEFER  \ an `is` target names a word that is not deferred (IS-TOK)
47 constant MD-IS-MISSING    \ `is` ends the checked text with no target (IS-TOK)
67 constant MD-TYPE-FORM     \ a body's `[type]` names no type storage holds, for a reason TYPE-LIT-WHY does not name
68 constant MD-STORED-LINEAR \ a type bound to a stored type variable may hold a linear value (TV! STORED-TERM-HIT)
69 constant MD-STORED-CLASS  \ it hands out an atom or a width (TV! STORED-TERM-HIT)
70 constant MD-IS-STORED     \ a callable's stored type variable meets a cell's unrestricted one (QCON-OK?)
71 constant MD-DIV-ZERO      \ a literal 0 at an input the callee always divides by (ZERO-AT?)
72 constant MD-THROW-ZERO    \ a literal 0 at an input the callee always throws (ZERO-AT?)
73 constant MD-FINALLY-CLEANUP \ a cleanup `finally` or a C2 invoke runs is not `[ -- ]` (CLEANUP-QUOT?, C2-FINISH-QUOT?)
74 constant MD-CALLABLE-NARROW \ a callable stored or installed takes fewer types than the cell's or defer's effect (QCON-OK?)
76 constant MD-RECORD-AT-WIDE \ `record-at` met an instantiation wider than its family's declared width (RECORD-AT-STEP)
77 constant MD-CONSTRUCT-WIDE \ a construct's instantiated variant is wider than the declared widest one
78 constant MD-LINEAR-DROP   \ a step left fewer linear values than it found (LIN-REJECT)
79 constant MD-LINEAR-COPY   \ a step left more linear values than it found (LIN-REJECT)
80 constant MD-LINEAR-TAINT  \ a var copied or dropped while open resolved linear (LIN-TAINT-SCAN)
81 constant MD-LINEAR-EFFECT \ an applied effect's var bound linear occurs unequally in and out (LIN-EFF-PASS)
\ A C2 entry's callback binder that does not fit the scope it opens.
85 constant MD-C2-BINDER     \ WITH-INIT's callback is not `forall<i inside [l,T],…>` (SCOPE-INIT-STEP)
86 constant MD-C2-RECORDS-BINDER \ the same for WITH-RECORDS (SCOPE-RECORDS-STEP)
87 constant MD-C2-CHILD-BINDER \ a child loan's callback is not `forall<j inside l,…>` (SCOPE-CHILD-STEP, SCOPE-RECORD-STEP)
88 constant MD-C2-FIELD-BINDER \ WITH-FIELD's callback is not `forall<j inside i,forall-region<c,…>>`
89 constant MD-C2-ROOT-BINDER \ WITH-MUT's callback is not `forall<p,forall-region<a,…>>` (SCOPE-MUT-ROOT-OPEN)
111 constant MD-C2-ROOT-INIT \ WITH-INIT hands a view whose region is not `root<a>` to a callback that takes one
90 constant MD-FIELD-NAME    \ the body ends after `WITH-FIELD` before its field name
91 constant MD-CALLBACK-NOT-GENERIC \ a scope the call opens occurs in its rows or outside it (SCOPE-INTRO-FENCE)
92 constant MD-SCOPED-TICK   \ a body ticks a scoped entry, which only a direct call reaches (TICK-REJECTED?)
93 constant MD-C2-INIT-RECORD \ a C2 entry's record operand is no fixed-cell record it can initialize (INIT-VALUE-OK?, INIT-RECORD?)
94 constant MD-C2-FIELD-UNKNOWN \ WITH-FIELD names no field of the record (SCOPE-FIELD-STEP)
95 constant MD-DOES-UNMADE   \ a head reaches `does>` with no straight-line `create` or definer call (DOES-UNMADE-REJECT)
96 constant MD-LOCAL-ENDED   \ a built definition read a local whose block ended (LOCAL-ENDED)
97 constant MD-LOCAL-STRAY   \ a built definition appended a local outside a `{:` group (LOCAL-STRAY)
98 constant MD-LOCAL-UNBOUND \ a built definition read a local no group bound before it (ITEM-LOCAL-REF)
99 constant MD-LITERAL-RANGE \ a number token does not fit in a cell (LITERAL-TOK?); REJECTION:LITERAL-RANGE writes its record
100 constant MD-FAM-AMBIG    \ match family token is a bare tail two used packages make public
101 constant MD-MEMBER-TOP   \ a generic member's word at top level runs with its declared number, which the receiver's instance moves (TFAM-MEMBER-STEP?)
112 constant MD-CATCH-TOP    \ a top-level `catch` of a body that changes the stack (CATCH-RESHAPE-REJECT)
113 constant MD-CATCH-LINEAR \ a `catch` of a body that changes the stack takes a cell that may be linear (CATCH-RESHAPE-REJECT)
114 constant MD-TYPE-LINEAR  \ a body's `[type]` names a type that may hold a linear value (TYPE-LIT-WHY)
115 constant MD-TYPE-QUOT    \ it spells a quotation, open in its rows
116 constant MD-TYPE-WIDTH   \ its width is open
117 constant MD-TYPE-SCOPE   \ it is open in a scope
118 constant MD-TYPE-MEMBER  \ a member it holds by value names a variable other than its first outside a pointer
48 constant MD-LOOP-DEPTH    \ a loop's back edge or leave holds another data depth than its start (CF-CARRIED=)
49 constant MD-LOOP-RDEPTH   \ a loop's back edge or leave holds another return depth than its start (CF-CARRIED=)
50 constant MD-LOOP-CARRIED  \ a loop's back edge or leave carries a cell whose lineage differs or whose proof does not carry the entry's (CP-CARRIES?), at the same depths (CF-CARRIED=)
108 constant MD-LOOP-NARROWED \ a loop's back edge narrows a quotation the body ran on any stack while the entry rows held it (RUNS-CHECK)
109 constant MD-INPUT-NARROWED \ a literal's or an unsigned definition's body narrows an input quotation it ran on any stack while the entry rows held it (RUNS-CHECK)
51 constant MD-NO-LOOP       \ i, leave, unloop, loop or +loop with no loop open
52 constant MD-NO-OUTER-LOOP \ j with fewer than two loops open
53 constant MD-CLOSES-NOTHING \ a closer over no frame or another kind's (CF-AT?); a loop or +loop only where a DO is open in its body (CF-LOOP-WHY)
54 constant MD-NO-CASE       \ of over no case frame (CF-AT?)
55 constant MD-ELSE-TWICE    \ a second else in one if (CF-ELSE)
56 constant MD-EXIT-LOOP     \ exit while a loop no unloop closed is open (CF-EXIT)
57 constant MD-UNLOOP-JOIN   \ paths meet with different loops unlooped (CF-LOOPS=)
58 constant MD-CF-OPEN       \ a control structure open at the definition's end

\ Uncheckable, not rejected (UNCK-REASON?).
60 constant MD-RECURSE-SIG   \ a RECURSE with no declared effect to instantiate (CF-RECURSE)
61 constant MD-RECURSE-DOES  \ a RECURSE in a does> clause, which calls the defining word (CF-RECURSE)

62 constant MD-IF-DEPTH      \ an if's arm leaves another data depth than the if started with (CF-THEN)
63 constant MD-ARMS-DEPTH    \ an if's two arms leave different data depths (CF-THEN-ELSE-MERGE)
64 constant MD-LOCAL-ESCAPE  \ a quotation that reads a local would outlive it (LSC-CK, STORE-HIT)
65 constant MD-BINDER-PLACE  \ an inferred effect holds a callback binder outside a callback input (CHECK)
66 constant MD-DEPTH-WIDE    \ depth or .s over a row holding a wide value or one of open width (HIDROW-STEP?)

\ The reason a read of the stale term t raises: a cell beneath the interpret row's
\ known cells is unknown, not left stale by a `catch`.
: STALE-WHY ( n -- n )
   T-RES TOP-UNKNOWN @ =  TOP-STEP @ 0 <>  and IF MD-TOP-UNKNOWN EXIT THEN
   MD-STALE-READ ;

SCRATCH{
variable MDIAG        \ latched reason code (0 = none; reset per definition)
variable MDIAG-FAM    \ nonexhaustive: family id for the name walk
variable MDIAG-SEEN   \ nonexhaustive: seen-bitset offset (MSEEN pool, per-check)
variable MDIAG-VCNT   \ nonexhaustive: variant count
variable MDIAG-NEED   \ underflow: cells the rejected step's input row needs
variable MDIAG-HAVE   \ underflow: cells the declared inputs left above the base
variable MDIAG-LITV   \ literal misfit: the literal's value
variable MDIAG-LITT   \ literal misfit: the type code it does not fit
variable MDIAG-LOCAL  \ ended or unbound local: the built local's index
variable MDIAG-ZIN    \ literal 0: the callee's input it reached, its index from the top
variable MDIAG-WIDE   \ wide value: the logical type depth or .s met
variable MDIAG-OPEN   \ wide value: -1 when its width is open where it was met
variable MDIAG-CELL   \ one-cell, step and moved-linear rules: the layout type a variable met; fact rules: FACT-HIT; stale reads: the stale term; `[type]`: the type found
variable MDIAG-CELL-VAR   \ one-cell, step and moved-linear rules: that variable's id; fact rules: FACT-TERM; stale reads: STALE-SELF; `[type]`: TYPE-LIT-MEMBER's answer
variable DEFER-WHY    \ the next deferral warning's cause (a DW- code; 0 = none)
variable DEFER-STOP   \ -1 when the next deferral warning is where the check stops
PTR-VARIABLE DEFER-NAME-A  variable DEFER-NAME-U   \ the call it names, empty for none
}SCRATCH

\ The source pre-pass records a deferral's cause, the call it names and whether
\ the check stops there, before it reports the deferral; the warning reads and
\ clears them.
: CHECKER-DEFER-WHY! ( n str bool -- ) {: why:n ns:str stop:bool :}
   why DEFER-WHY !  ns STR:DATA DEFER-NAME-A !  ns STR:LEN DEFER-NAME-U !
   stop IF -1 ELSE 0 THEN DEFER-STOP ! ;

: MDIAG! ( n -- ) {: code:n :}
   MDIAG @ 0 <> IF EXIT THEN
   FAILSET @ 0 <> IF EXIT THEN
   code MDIAG ! ;

SCRATCH{
variable UNJ-TOK          \ inside an unjudged token: the splice is armed
variable UNSEEN           \ a token that leaves the rest of the body to the run
}SCRATCH

\ No failure is pinned yet; inside an unjudged token, that token has not failed.
: PIN-OPEN? ( -- bool )
   UNJ-TOK @ 0 <> IF OK @ 0 <> ELSE FAILSET @ 0= THEN ;

\ Marks the definition uncheckable only while the pin is open, as MDIAG! latches;
\ an unjudged token's own mark, while it has not failed, arms UNJ-SETTLE (DO-TOK1).
: UNCK-RAISE ( -- )
   PIN-OPEN? IF -1 UNCK ! THEN ;

\ A name a rendering statement may define, or a catch only the run knows to return,
\ leaves the definition to the run only while no failure is pinned: a pinned one decides it.
: UNSEEN-RAISE ( -- )
   PIN-OPEN? IF -1 UNSEEN ! THEN
   UNCK-RAISE ;

: LIN-TAINT-SCAN ( -- )
   LIN-ANY? 0= IF exit THEN
   OK @ 0= IF exit THEN
   0 BEGIN dup LTNT-N @ < WHILE
      dup cells LTNT + @ MK-VAR LIN-CON? IF
         MD-LINEAR-TAINT MDIAG!  0 OK !
      THEN
      1 +
   REPEAT drop ;

\ Linear values a step made (above 0) or lost (below 0) since rows pre and rpre,
\ both counted now: the step's bindings may show linear values pre already held.
: LIN-DELTA ( n n -- n ) {: pre:n rpre:n :}
   DCUR @ RCUR @ LIN-TOTAL  pre rpre LIN-TOTAL - ;

: LIN-REJECT ( n -- ) {: delta:n :}
   delta 0 = IF EXIT THEN
   delta 0 > IF MD-LINEAR-COPY ELSE MD-LINEAR-DROP THEN MDIAG!
   0 OK ! ;

: LIN-CHECK ( n n -- )
   LIN-DELTA LIN-REJECT ;

\ A C2 rejection names one logical value, even when its machine row contains
\ hidden fields. Catch's stale wrapper remains visible around that value.
: C2-LOGICAL ( n -- n )
   T-RES dup TAG T-STALE = IF
      STALE>INNER dup HIDDEN-PARAM? IF MK-LOGICAL THEN MK-STALE EXIT
   THEN
   dup HIDDEN-PARAM? IF MK-LOGICAL THEN ;

: CAPTURE-CLEAR ( -- )
   0 DF-ACT !  0 DF-EXP !  0 DEXP !  0 DACT !  0 DEND !  -1 DVAR !  -1 DPOS !  0 TRAIL-PIN ! ;

: C2-REJECT ( n n -- ) {: actual:n reason:n :}
   MDIAG @ 0 <> FAILSET @ 0 <> or IF 0 OK ! -1 FAILSET ! EXIT THEN
   reason MDIAG !
   CAPTURE-CLEAR  actual C2-LOGICAL DF-ACT !  ROWS-PIN
   0 OK !  -1 FAILSET ! ;

: UF>DIAG ( -- )
   UF-SET @ IF
      UF-ACT @ DF-ACT !  UF-EXP @ DF-EXP !  UF-POSN @ DPOS !
   ELSE
      0 DF-ACT !  0 DF-EXP !  -1 DPOS !
   THEN
   CVLIVE @ DVAR ! ;

\ The escape rejection's rows render the instant it is named: later tokens go on
\ binding the rows it compared.
defer TAIL-CAPTURE-XT ( -- )
: TAIL-CAPTURE-DEFAULT ( -- ) [: ;] is TAIL-CAPTURE-XT ;
TAIL-CAPTURE-DEFAULT


\ The cell disciplines reject INSIDE the unify, so both captures below ask the
\ same question the instant their unify answers false and while the pin is open.
: CELL-DIAG! ( -- )
   SCOPE-HIT @ 1 = IF MD-SCOPE-STORE MDIAG! THEN
   SCOPE-HIT @ 2 = IF MD-SCOPE-KIND MDIAG! THEN
   SCOPE-HIT @ 3 = IF MD-LOCAL-ESCAPE MDIAG! THEN
   SCOPE-HIT @ 4 = IF MD-STORED-LINEAR MDIAG! THEN
   SCOPE-HIT @ 5 = IF MD-STORED-CLASS MDIAG! THEN
   \ a cell with no type left to read answers before any rule about which type
   \ it is
   STALE-HIT @ 0 <> IF
      MDIAG @  STALE-HIT @ STALE-WHY MDIAG!  MDIAG @ <> IF
         STALE-HIT @ MDIAG-CELL !  STALE-SELF @ MDIAG-CELL-VAR !
      THEN
   THEN
   RAW-FENCE @ FENCE-EXEC = IF MD-RAW-EXEC MDIAG! THEN
   RAW-FENCE @ FENCE-PTR = IF MD-RAW-PTR MDIAG! THEN
   RAW-FENCE @ FENCE-FAMILY = IF MD-RAW-FAMILY MDIAG! THEN
   CELL-HIT @ 0 <> IF   \ the type copied only when this rejection latches the reason
      MDIAG @  CELL-HIT @ MDIAG!  MDIAG @ <> IF
         CELL-HIT-TYPE @ MDIAG-CELL !  ONE-CELL-VAR @ MDIAG-CELL-VAR !
      THEN
   THEN
   FACT-HIT @ 0 <> IF   \ the facts copied only when this rejection latches the reason
      MDIAG @  FACT-KIND @ MDIAG!  MDIAG @ <> IF
         FACT-HIT @ MDIAG-CELL !  FACT-TERM @ MDIAG-CELL-VAR !
      THEN
   THEN
   BASE-PTR-HIT @ TVK-NULL  = IF MD-NULL-PTR  MDIAG! THEN
   BASE-PTR-HIT @ TVK-DBASE = IF MD-DBASE-PTR MDIAG! THEN
   TAIL-HIT @ IF   \ captured only when this rejection latches the reason
      MDIAG @  MD-TAIL-ESCAPE MDIAG!  MDIAG @ <> IF TAIL-CAPTURE-XT THEN
   THEN
   LIT-HIT @ IF   \ the value and type copied only when this rejection latches the reason
      MDIAG @  MD-LIT-FIT MDIAG!  MDIAG @ <> IF LIT-V @ MDIAG-LITV !  LIT-T @ MDIAG-LITT ! THEN
   THEN ;


create SG-ROWS 26 cells allot
create SG-ROWS-LET 26 cells allot
variable SG-ROWS-N
variable SG-ROWS-PUBLISH

\ One pairing of COVER-WALK: one value off each side, whatever its width on the
\ other.
: COVER-STEP ( n n -- n n bool )
   {: e:n a:n :}
   e VALUE-REST {: er:n eok:bool :}
   a VALUE-REST {: ar:n aok:bool :}
   er ar  eok aok and ;

\ exp and act paired value by value until either runs out of values: the rest
\ of each below the pairs; false when either's tail cuts a hidden group.
: COVER-WALK ( n n -- n n bool )
   {: exp:n act:n :}
   exp act
   BEGIN  over R-RES TAG S-PUSH =  over R-RES TAG S-PUSH =  and WHILE
      COVER-STEP 0= IF RES-FALSE EXIT THEN
   REPEAT RES-TRUE ;

\ Copies of src's pushes above row stop, in order, over below.
: COVER-COPY ( n n n -- n )
   {: src:n stop:n below:n :}
   stop R-RES {: end:n :}
   src R-RES 0 P-COPY {: head:n :}
   head  src R-RES P>REST
   BEGIN R-RES dup dup TAG S-PUSH =  swap end <>  and WHILE      \ ( last e )
      dup 0 P-COPY  rot  over swap P-REST!  swap P>REST
   REPEAT drop
   below swap P-REST!  head ;

\ The row below act's top values that hold c cells or more, a group whole, one
\ value at least; where act's values end when they hold fewer.
: COVER-STOP ( n n -- n )
   {: act:n c:n :}
   act ROW-CELLS c - {: floor:n :}
   act BEGIN
      dup VALUE-REST 0= IF drop EXIT THEN
      nip dup ROW-CELLS floor > 0=
   UNTIL ;


\ Row s ends in a tail the check could still extend, as a quotation's input or
\ an unsigned definition's.
: TAIL-OPEN? ( n -- bool )
   {: s:n :}
   s ROW-TAIL {: t:n :}
   t ISROW 0= IF RES-FALSE EXIT THEN
   SGDBASE @ IF  t SGDBASE @ ROW-TAIL = IF RES-FALSE EXIT THEN  THEN
   SG-ROWS-N @ 0 ?do
      i cells SG-ROWS + @ ROW-TAIL  t = IF RES-FALSE unloop EXIT THEN
   loop RES-TRUE ;


\ The pair a mismatch shows, binding nothing: exp and act's top values that fill
\ its cells, or an open act's values over exp's rest.
: ROWS-COVER ( n n -- n n )
   {: exp:n act:n :}
   exp ROW-TAIL {: tail:n :}
   tail ISROW 0=  tail act ROW-TAIL =  or IF exp act EXIT THEN
   act ROW-TAIL STALE-ROW? IF exp act EXIT THEN      \ the stale tail is the difference
   exp R-RES TAG S-PUSH <> IF exp act EXIT THEN
   exp act COVER-WALK  swap drop {: er:n ok:bool :}
   ok 0= IF exp act EXIT THEN
   er R-RES TAG S-PUSH <> IF
      exp  act  act exp ROW-CELLS COVER-STOP  tail COVER-COPY  EXIT
   THEN
   act R-RES TAG S-PUSH <>  act TAIL-OPEN? 0=  or IF exp act EXIT THEN
   exp  act act ROW-TAIL er COVER-COPY ;


\ Every site that judges a row pins the expected/actual pair, then the reason,
\ then FAILSET, which freezes the pin. MDIAG! is silent once the pin is closed.
: UF-CAPTURE ( n n -- )
   {: exp:n act:n :}
   exp act ROWS-COVER DACT !  DEXP !  ROWS-PIN
   UF>DIAG
   CELL-DIAG!
   \ a row that would contain itself shows the row variable and the row holding
   \ it, which the whole rows trim away
   CYCLE-HIT @ IF
      MDIAG @  MD-ROW-CYCLE MDIAG!  MDIAG @ <> IF UF-EXP @ DEXP !  UF-ACT @ DACT ! THEN
   THEN
   -1 FAILSET ! ;

\ The return row's twin latches the reason, RSBAD and the rows only: claiming
\ DEXP/DACT too would relabel every return-stack mismatch as a value mismatch.
SCRATCH{
variable RSBAD   \ the first failure is the return row's: 1 a row that does not fit at exit, 2 a frame borrowed below; 3 and 4 the same for a quotation literal's own row; rows that fail to meet: 5 paths that meet, 6 a loop's back edge and entry, 7 a call's or quotation's return rows, 8 the declared return rows at exit
}SCRATCH
\ The quotation literal's own return rows, base and current, latched with RSBAD
\ 3 or 4: CF-SEMIQ restores the definition's before the field is rendered.
variable QRS-EXP   variable QRS-ACT
\ The return rows a rejected read or unify met, expected then found, pinned at
\ the trail height before it: they render as they stood before it bound them.
variable RSR-EXP   variable RSR-ACT
: RS-CAPTURE ( n n n n -- ) {: mark:n exp:n act:n why:n :}
   exp RSR-EXP !  act RSR-ACT !  mark 1 + TRAIL-PIN !
   CELL-DIAG!
   why RSBAD !
   -1 FAILSET ! ;

\ The answer of a unify of RCUR with s begun at trail height mark: a failure
\ latches both rows for the reason why.
: RSUNI-END ( bool n n n -- ) {: mark:n s:n why:n :}
   dup 0=  FAILSET @ 0=  and  OK @ and  IF mark s RCUR @ why RS-CAPTURE THEN
   OK @ and OK ! ;

: RSUNI-JOIN ( n -- ) {: s:n :}
   TRAIL-N @  RCUR @ s UNIFY-JOIN  swap s 5 RSUNI-END ;

\ A loop's back edge into its entry return row s.
: RSUNI-LOOP ( n -- ) {: s:n :}
   TRAIL-N @  RCUR @ s UNIFY-JOIN  swap s 6 RSUNI-END ;

: RSUNI-IN {: s:n :}
   TRAIL-N @  RCUR @ s UNIFY-IN  swap s 7 RSUNI-END ;

: RSUNI-COERCE {: s:n :}
   TRAIL-N @  RCUR @ s UNIFY-COERCE  swap s 8 RSUNI-END ;

SCRATCH{
variable UF-NEED   variable UF-HAVE
}SCRATCH

: STEP-AT-BASE? ( -- bool )
   SGDBASE @ 0= IF RES-FALSE EXIT THEN            \ no declared signature: no sealed base
   \ another base: a quotation body's own or a row the signature names; a locals
   \ bind keeps the declared one
   DCUR @ ROW-TAIL  SGDBASE @ ROW-TAIL  <> IF RES-FALSE EXIT THEN
   DCUR @ ROW-CELLS UF-HAVE !
   RES-TRUE ;

: STEP-BORROWS? ( n -- bool ) {: din:n :}
   STEP-AT-BASE? 0= IF RES-FALSE EXIT THEN
   din ROW-CELLS UF-NEED !
   UF-NEED @ UF-HAVE @ > ;

: STEP-UNDERFLOW! ( -- )
   FAILSET @ 0=  OK @ and IF
      MDIAG @ 0= IF UF-NEED @ MDIAG-NEED !  UF-HAVE @ MDIAG-HAVE ! THEN
      MD-UNDERFLOW MDIAG!
      -1 FAILSET !
   THEN
   0 OK ! ;

\ A call's input unify, rejected at its token when it reaches below the
\ declared inputs by its fixed cells or by binding the sealed base row.
: STEP-CALL ( n -- bool bool ) {: din:n :}   \ fit, rejected for underflow
   DCUR @ {: pre:n :}
   din STEP-BORROWS? {: borrows:bool :}
   STEP-AT-BASE? IF SGDBASE @ R-RES TAG S-ROW = ELSE RES-FALSE THEN {: open:bool :}
   UF-HAVE @ {: have:n :}
   pre din UNIFY-CALL {: fit:bool :}
   fit 0=  FAILSET @ 0=  and  OK @ and  IF din pre UF-CAPTURE THEN
   fit OK @ and OK !
   open  SGDBASE @ R-RES TAG S-ROW <>  and  borrows or  OK @ and {: under:bool :}
   under IF pre ROW-CELLS UF-NEED !  have UF-HAVE !  STEP-UNDERFLOW! THEN
   fit under ;

\ The first resolved hidden-field bundle of FAM in the declared output; an open
\ one (option<a>) is one logical cell and skipped.
: CONSTRUCT-DECL-TERM ( n -- n bool )
   {: fam:n :}
   SGOUT @
   BEGIN dup R-RES TAG S-PUSH = WHILE
      dup R-RES P>TYPE T-RES {: t:n :}
      t HIDDEN-PARAM? IF t PARAM>FAM fam = IF drop t RES-TRUE EXIT THEN THEN
      R-RES P>REST
   REPEAT
   drop 0 RES-FALSE ;

\ Whether a constructor seeded by family term T takes the arg-aware step.
: SEED-TERM? ( n -- bool ) {: t:n :}
   0 BEGIN dup t PARAM>ARGC < WHILE
      t over PARAM>ARG T-WIDTH 1 > IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop
   t TYPE-REP-CLOSED? 0= IF RES-FALSE EXIT THEN
   t LAYOUT-MAYBE-LINEAR? IF RES-FALSE EXIT THEN
   0 BEGIN dup t PARAM>ARGC < WHILE
      t over PARAM>ARG LAYOUT-PARAM? IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

\ The live top of the data row when it is a term of FAM, a hidden cell of its
\ bundle or a logical term.
: UNMAKE-LIVE-TERM ( n -- n bool )
   {: fam:n :}
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 0 RES-FALSE EXIT THEN
   P>TYPE T-RES {: t:n :}
   t TAG T-PARAM <> IF 0 RES-FALSE EXIT THEN
   t PARAM>FAM fam <> IF 0 RES-FALSE EXIT THEN
   t RES-TRUE ;

\ The enclosing definition's declared input is no substitute for a quotation
\ body's missing live input: that value may be consumed before UNMAKE runs.
: UNMAKE-SEED-LAYOUT ( n -- n bool )
   {: fam:n :}
   fam TFAM-ARITY* 0= IF 0 RES-FALSE EXIT THEN
   fam UNMAKE-LIVE-TERM 0= IF drop 0 RES-FALSE EXIT THEN
   {: t:n :}
   t SEED-TERM? IF t RES-TRUE EXIT THEN
   0 RES-FALSE ;

variable QTT

48 constant XMASK-BITS          \ window cells a mask can speak for
$FFFFFFFFFFFF constant XMASK-ALL         \ every window cell intact

\ A mask built by XMASK-OF carries ones above its base row's width, for cells
\ that do not exist; a mask STORED is cut to the width it speaks for.
: XMASK-LOW ( n n -- n ) {: mask:n k:n :}
   k XMASK-BITS >= IF mask EXIT THEN
   mask 1 k lshift 1 - and ;

\ A word with more than 20 declared inputs keeps no evidence for the deeper
\ ones, the conservative answer.
$FFFFF constant XFER-MASK-ALL
20 constant XFER-DMASK-SHIFT
40 constant XFER-RMASK-SHIFT
\ the control flags, the defer bit, CTL-NAMES, CTL-GENERATES, CTL-ROOTS, CTL-OPAQUE and CTL-MAYDEAD
$7FFFF 1 60 lshift or 1 61 lshift or 1 62 lshift or constant XFER-FLAG-MASK

: XFER-PACK ( n n n -- n ) {: flags:n dmask:n rmask:n :}
   flags XFER-FLAG-MASK and
   dmask XFER-MASK-ALL and XFER-DMASK-SHIFT lshift or
   rmask XFER-MASK-ALL and XFER-RMASK-SHIFT lshift or ;

: XFER-FLAGS ( n -- n ) XFER-FLAG-MASK and ;
: XFER-DMASK ( n -- n ) XFER-DMASK-SHIFT rshift XFER-MASK-ALL and ;
: XFER-RMASK ( n -- n ) XFER-RMASK-SHIFT rshift XFER-MASK-ALL and ;

20 constant NONZERO-INPUTS
: NONZERO-PACK ( n n -- n ) {: div:n throw:n :}
   div XFER-MASK-ALL and
   throw XFER-MASK-ALL and NONZERO-INPUTS lshift or ;

: NONZERO-UNPACK ( n -- n n ) {: n:n :}
   n XFER-MASK-ALL and
   n NONZERO-INPUTS rshift XFER-MASK-ALL and ;

: Q>XHAS ( n -- bool ) Q>FACTS CTL-THROW and 0 <> ;
global
\ Positive provenance: this binding's effect was explicitly declared or its
\ check was enforced.
$8 constant EFFECT-EXTERNAL
private
CHECKER-OWNER-ABI:BINDING-CORE-OP constant CTL-CORE-OP
$20 constant CTL-ZERO-TRUE
$40 constant CTL-ZERO-FALSE

\ Control word bits: 0-7 and 13-18 flags with 16 the defer bit, 8-12 the INTRINSIC id, 19 the verifier
\ query's rejected-name mark, 20-39 and 40-59 the intact masks, 60 CTL-ROOTS, 61 CTL-OPAQUE,
\ 62 CTL-MAYDEAD.
CHECKER-OWNER-ABI:BINDING-ID-SHIFT constant CTL-INTRINSIC-SHIFT
CHECKER-OWNER-ABI:BINDING-ID-MASK constant CTL-INTRINSIC-MASK
CTL-CORE-OP CTL-INTRINSIC-MASK or constant CTL-IDENTITY
1 constant INTRINSIC-CELL-FETCH                \ @
2 constant INTRINSIC-CELL-STORE                \ !
4 constant INTRINSIC-HIDE-ROW                  \ depth .s
5 constant INTRINSIC-RAW-FIELD                 \ ptr-field
global
6 constant INTRINSIC-RECORD-AT                 \ record-at
private
8 constant INTRINSIC-CREATE                    \ create
9 constant INTRINSIC-VARIABLE                  \ variable
10 constant INTRINSIC-CONSTANT                 \ constant
CHECKER-OWNER-ABI:BINDING-PARSES-ID constant INTRINSIC-PARSES    \ parses:
CHECKER-OWNER-ABI:BINDING-THROUGH-ID constant INTRINSIC-PARSES-THROUGH \ parses-through:
CHECKER-OWNER-ABI:BINDING-NAMES-ID constant INTRINSIC-NAMES      \ names:
CHECKER-OWNER-ABI:BINDING-DECLARATION-ID constant INTRINSIC-DECLARATION
CHECKER-OWNER-ABI:BINDING-TOP-ONLY-ID constant INTRINSIC-TOP-ONLY
16 constant INTRINSIC-ONE-CELL-STORE           \ atomic! xt! ptr-cell!
18 constant INTRINSIC-ATOMIC-CAS               \ atomic-cas
19 constant INTRINSIC-INCLUDE                  \ include
20 constant INTRINSIC-REQUIRE                  \ require
: INTRINSIC>CTL ( n -- n ) CTL-INTRINSIC-SHIFT lshift ;
: CTL>INTRINSIC ( n -- n ) CTL-INTRINSIC-MASK and CTL-INTRINSIC-SHIFT rshift ;
\ An alias's control word: no operator identity, which matches a spelling,
\ but a top-only mark, which belongs to the word under any name.
: ALIAS-CTL ( n -- n ) {: n:n :}
   n CTL>INTRINSIC INTRINSIC-TOP-ONLY = IF n CTL-CORE-OP invert and EXIT THEN
   n CTL-IDENTITY invert and ;

global
\ CTL-GENERATES means the symbol's created effect is what a `generates:` row
\ states. It describes that cell, not what a call may do.
CHECKER-OWNER-ABI:BINDING-GENERATES constant CTL-GENERATES
private
\ CTL-NAMES means the word looks its top string operand up, so a string literal
\ just before a call of it is a use of the word it names.
CHECKER-OWNER-ABI:BINDING-NAMES constant CTL-NAMES

\ The `intrinsic` tag's operand for intrinsic id n, empty for an id no
\ INTRINSIC-* constant names.
: INTRINSIC-NAME$ ( n -- str )
   {: id:n :}
   id INTRINSIC-CELL-FETCH = IF s" cell-fetch" EXIT THEN
   id INTRINSIC-CELL-STORE = IF s" cell-store" EXIT THEN
   id INTRINSIC-HIDE-ROW = IF s" hide-row" EXIT THEN
   id INTRINSIC-RAW-FIELD = IF s" raw-field" EXIT THEN
   id INTRINSIC-RECORD-AT = IF s" record-at" EXIT THEN
   id INTRINSIC-CREATE = IF s" create" EXIT THEN
   id INTRINSIC-VARIABLE = IF s" variable" EXIT THEN
   id INTRINSIC-CONSTANT = IF s" constant" EXIT THEN
   id INTRINSIC-PARSES = IF s" parses" EXIT THEN
   id INTRINSIC-PARSES-THROUGH = IF s" parses-through" EXIT THEN
   id INTRINSIC-NAMES = IF s" names" EXIT THEN
   id INTRINSIC-DECLARATION = IF s" declaration" EXIT THEN
   id INTRINSIC-TOP-ONLY = IF s" top-only" EXIT THEN
   id INTRINSIC-ONE-CELL-STORE = IF s" one-cell-store" EXIT THEN
   id INTRINSIC-ATOMIC-CAS = IF s" atomic-cas" EXIT THEN
   id INTRINSIC-INCLUDE = IF s" include" EXIT THEN
   id INTRINSIC-REQUIRE = IF s" require" EXIT THEN
   s" " ;


\ The facts tag of control bit n, empty for CTL-THROW's and the intrinsic id's
\ bits, and for CTL-BARRIER and EFFECT-EXTERNAL, which follow from the rows.
: CTL-BIT>TAG$ ( n -- str )
   {: bit:n :}
   1 bit lshift {: f:n :}
   f CTL-DEAD = IF s" noret" EXIT THEN
   f CTL-CORE-OP = IF s" core-op" EXIT THEN
   f CTL-ZERO-TRUE = IF s" zero-true" EXIT THEN
   f CTL-ZERO-FALSE = IF s" zero-false" EXIT THEN
   f CTL-RENDERS = IF s" renders" EXIT THEN
   f CTL-PARSES = IF s" parses" EXIT THEN
   f CTL-CREATES = IF s" creates" EXIT THEN
   f CTL-NOMINAL = IF s" nominal" EXIT THEN
   f CHECKER-OWNER-ABI:BINDING-DEFER = IF s" defer" EXIT THEN
   f CTL-NAMES = IF s" names" EXIT THEN
   f CTL-GENERATES = IF s" generates" EXIT THEN
   f CTL-ROOTS = IF s" roots" EXIT THEN
   f CTL-OPAQUE = IF s" opaque" EXIT THEN
   f CTL-MAYDEAD = IF s" may-noret" EXIT THEN
   s" " ;

: TAG>CTL-FLAG ( str -- n )
   {: s:str :}
   63 0 ?do
      i CTL-BIT>TAG$ s STR:= IF 1 i lshift unloop EXIT THEN
   loop
   0 ;
\ The fact a quotation type's token s states, 0 when it states none.
: STATED-FLAG ( str -- n ) TAG>CTL-FLAG CTL-STATABLE and ;


SCRATCH{
variable XM-I   variable XM-ACC   variable XS-I
variable XE-PD  variable XE-PR       \ the rows a token step started from
variable QDEPTH
}SCRATCH

: ROW-TERMS ( n -- n )          \ fixed entries in a row (terms, not cells)
   0 swap
   BEGIN R-RES dup TAG S-PUSH = WHILE
      P>REST swap 1 + swap
   REPEAT drop ;

: ROW-SKIP ( n n -- n ) {: r:n cnt:n :}
   0 XS-I !  r
   BEGIN XS-I @ cnt < WHILE
      R-RES P>REST  XS-I @ 1 + XS-I !
   REPEAT ;

: XM-CLEAR ( n -- )
   1 swap lshift invert XM-ACC @ and XM-ACC ! ;


\ `x` is the exceptional row and `b` the body's base row. Position j is intact
\ when it is THE SAME TERM: identity, not unification.
: XMASK-OF ( n n -- n ) {: x:n b:n :}
   x ROW-TAIL b ROW-TAIL <> IF 0 EXIT THEN
   b ROW-TERMS {: k:n :}
   k 0= IF XMASK-ALL EXIT THEN
   k XMASK-BITS > IF 0 EXIT THEN
   x ROW-TERMS {: m:n :}
   XMASK-ALL XM-ACC !
   k m - 0 max {: skb:n :}
   b skb ROW-SKIP  x m k - 0 max ROW-SKIP    \ ( bs xs ) aligned on the shared tail
   0 XM-I !
   BEGIN XM-I @ skb < WHILE                  \ consumed below the edge: no cell to keep
      XM-I @ XM-CLEAR  XM-I @ 1 + XM-I !
   REPEAT
   BEGIN XM-I @ k < WHILE
      dup R-RES P>LOST 0 <> IF XM-I @ XM-CLEAR THEN
      over R-RES P>TYPE T-RES  over R-RES P>TYPE T-RES  <> IF XM-I @ XM-CLEAR THEN
      swap R-RES P>REST swap  R-RES P>REST
      XM-I @ 1 + XM-I !
   REPEAT
   2drop XM-ACC @ ;

\ WHICH ROW A MASK'S BITS INDEX. At definition level it is the DECLARED input
\ row: a signature is parsed onto a base of its own.
: XBASE-D ( -- n )
   QDEPTH @ 0=  SGSEEN @ 0 <>  and IF SGIN @ ELSE BROW @ THEN ;

\ A signature with no `| rin -- rout` clause leaves SGRIN 0 and its sealed base
\ row IS RBROW.
: XBASE-R ( -- n )
   QDEPTH @ 0=  SGRIN @ 0 <>  and IF SGRIN @ ELSE RBROW @ THEN ;

\ The row a throwing TOKEN leaves: the pre-op and the post-op row are the same
\ chain below the token's cells, so the deepest node the two share IS that row.
: ROW-COMMON ( n n -- n )
   {: pre:n post:n :}
   pre ROW-TERMS {: p:n :}
   post ROW-TERMS {: q:n :}
   pre p q - 0 max ROW-SKIP
   post q p - 0 max ROW-SKIP
   BEGIN 2dup R-RES swap R-RES <>
         over R-RES TAG S-PUSH = and WHILE
      swap R-RES P>REST swap R-RES P>REST
   REPEAT
   drop ;

\ Explicit effect windows lose positive value identity. Lost lineage flows from
\ every consumed cell to every explicit result, on either stack.
: ROW-WINDOW-LOST ( n n -- n ) {: base:n :}
   BEGIN dup R-RES base R-RES <> WHILE
      R-RES dup TAG S-PUSH <> IF drop 0 EXIT THEN
      dup P>LOST 0 <> IF drop -1 EXIT THEN
      P>REST
   REPEAT drop 0 ;


: ROW-OUTPUT-LOSS ( n n n -- n )
   {: row:n base:n lost:n :}
   row R-RES base R-RES = IF row EXIT THEN
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF node EXIT THEN
   node P>REST base lost RECURSE  node swap lost OUTPUT-COPY ;


: STEP-LINEAGE ( n n -- n ) {: pre:n post:n :}
   pre post ROW-COMMON {: common:n :}
   pre common ROW-WINDOW-LOST {: lost:n :}
   post common lost ROW-OUTPUT-LOSS ;

PTR-VARIABLE TOK-SPELL-A   variable TOK-SPELL-U   \ the token being judged
SCRATCH{
PTR-VARIABLE LOSTS-P   variable LOST-CAP   variable LOST-N   \ the tokens that lost a width fact
variable UNJ-SPLICED       \ a committed step settled this token's rows
variable STEP-R            \ the applying effect has a return-stack part (EFF-APPLY)
variable UNJ-PD   variable UNJ-PR   \ the token's pre-token data and return rows
variable UNJ-WF0                    \ the width-fact count before the token
}SCRATCH

: SPLICE-OPEN? ( n -- bool ) {: t:n :}   \ a cell whose physical width is not known yet
   t T-RES {: r:n :}
   r HIDDEN-PARAM? IF RES-FALSE EXIT THEN
   r LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
   r T-UNSTALE LAYOUT-WIDTH-OPEN? ;
: CELL-WIDE? ( n -- bool ) {: t:n :}
   t T-RES HIDDEN-PARAM? IF RES-TRUE EXIT THEN
   t ROW-TERM-CELLS 1 > IF RES-TRUE EXIT THEN
   t SPLICE-OPEN? ;
: ROW-WIDE-TYPE ( n -- n )   \ the first wide cell's type, -1 for none
   BEGIN R-RES dup TAG S-PUSH = WHILE
      dup P>TYPE CELL-WIDE? IF P>TYPE EXIT THEN
      P>REST
   REPEAT drop -1 ;
: SPLICE-ROW-OPEN? ( n -- bool )
   BEGIN R-RES dup TAG S-PUSH = WHILE
      dup P>TYPE SPLICE-OPEN? IF drop RES-TRUE EXIT THEN
      P>REST
   REPEAT drop RES-FALSE ;

\ --- lost widths -------------
\ One record per token that lost a width fact, in scan order: its tape ordinal
\ and its wide value's family, -1 for none.
$0 constant LOST.ORD-OFF
$8 constant LOST.FAM-OFF
$10 constant LOST-REC
: LOST.ORD ( ^a -- ^a ) LOST.ORD-OFF + ;
: LOST.FAM ( ^a -- ^a ) LOST.FAM-OFF + ;
$10 constant LOST-INIT

: LOSTS ( -- ^n ) LOSTS-P @ ;

: LOST-ENSURE ( n -- ) {: need:n :}
   need LOST-CAP @ <= IF EXIT THEN
   need LOST-CAP @ 2 * max LOST-INIT max {: cap:n :}
   LOSTS-P @ LOST-CAP @ LOST-REC * cap LOST-REC * SR-GROW LOSTS-P !
   cap LOST-CAP ! ;

: LOST-ROW ( n -- ^n ) LOST-REC * LOSTS + ;
: LOST-N@ ( -- n ) LOST-N @ ;
: LOST-ORD@ ( n -- n ) LOST-ROW LOST.ORD @ ;
: LOST-FAM@ ( n -- n ) LOST-ROW LOST.FAM @ ;

: LOST-ADD ( n n -- ) {: ord:n fam:n :}
   LOST-N @ 1 + LOST-ENSURE
   LOST-N @ LOST-ROW {: r:^ :}
   ord r LOST.ORD !  fam r LOST.FAM !
   LOST-N @ 1 + LOST-N ! ;

\ The scan loses a width fact at the current token over a wide cell t; a token
\ that loses several keeps its first family.
: SCAN-LOST ( n -- ) {: t:n :}
   REC-IX @ {: ord:n :}
   LOST-N @ 0 > IF LOST-N @ 1 - LOST-ORD@ ord = IF EXIT THEN THEN
   t CELL>FAM dup 0 < IF drop -1 THEN {: fam:n :}
   ord fam LOST-ADD ;

: UNJ-LOST ( -- )   \ an unspliced failure is incomplete only where a width is at stake
   UNJ-PD @ ROW-WIDE-TYPE dup -1 = IF drop UNJ-PR @ ROW-WIDE-TYPE THEN
   dup -1 = IF drop EXIT THEN
   SCAN-LOST ;

\ Cells to pop and terms to push, read before the unify binds din's tail;
\ -1 cells when the effect cannot be spliced over `pre`.
: SPLICE-SHAPE ( n n n -- n n ) {: din:n dout:n pre:n :}
   STEP-R @ 0 <> IF -1 0 EXIT THEN
   din ROW-TAIL {: tail:n :}
   tail dout ROW-TAIL <> IF -1 0 EXIT THEN
   tail TAG S-ROW <> IF -1 0 EXIT THEN
   tail pre ROW-TAIL = IF -1 0 EXIT THEN        \ din already lies over the live row
   din SPLICE-ROW-OPEN? IF -1 0 EXIT THEN
   dout SPLICE-ROW-OPEN? IF -1 0 EXIT THEN
   din ROW-CELLS dout ROW-TERMS ;

: SPLICE-CUT? ( n -- bool ) {: row:n :}   \ the cut splits no bundle: its top cell is a group top
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF RES-TRUE EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? 0= IF RES-TRUE EXIT THEN
   t HIDDEN-SLOT@  t T-WIDTH 1 -  = ;
: SPLICE-FRAME ( n n -- n bool ) {: node:n need:n :}   \ the rest comes from the caller's frame
   FRESH MK-ROW {: rest:n :}
   rest  need 0 ?do FRESH MK-VAR swap MK-PUSH loop  {: cells:n :}
   node cells UNIFY-EXACT IF rest RES-TRUE ELSE node RES-FALSE THEN ;
: SPLICE-POP ( n n -- n bool ) {: row:n need:n :}   \ row less its top `need` cells
   need 0= IF row  row SPLICE-CUT? EXIT THEN
   row R-RES {: node:n :}
   node TAG S-ROW = IF node need SPLICE-FRAME EXIT THEN
   node TAG S-PUSH <> IF row RES-FALSE EXIT THEN
   node P>TYPE {: t:n :}
   t SPLICE-OPEN? IF row RES-FALSE EXIT THEN
   t ROW-TERM-CELLS {: w:n :}
   w need > IF row RES-FALSE EXIT THEN
   node P>REST need w - RECURSE ;
: SPLICE-PUSH ( n n n -- n ) {: out:n cnt:n base:n :}   \ out's top cnt terms over base
   cnt 0= IF base EXIT THEN
   out R-RES {: node:n :}
   node P>TYPE  node P>REST cnt 1 - base RECURSE  MK-PUSH ;

: UNJ-SPLICE ( n n n n n -- ) {: pre:n rpre:n cells:n dout:n terms:n :}
   -1 UNJ-SPLICED !
   cells 0 < IF UNJ-LOST EXIT THEN
   pre cells SPLICE-POP 0= IF drop UNJ-LOST EXIT THEN
   {: rest:n :}
   dout terms rest SPLICE-PUSH DCUR !
   rpre RCUR !
   CALL-ARMED @ IF 0 CALL-ARMED !  CALL-FREEZE-XT THEN ;

: UNJ-ARMED? ( -- bool )   \ a committed step of an unjudged token: its failure splices
   UNJ-TOK @ 0 <>  TRIAL-DEPTH @ 0=  and ;

\ unj: a failure splices the pre-token rows; a caller that settles its own
\ failure (LOC-BIND) steps unarmed.
: CHECKER-STEP-UNJ
   {: din dout unj:bool :}
   DCUR @ {: pre:n :}  RCUR @ {: rpre:n :}
   unj IF din dout pre SPLICE-SHAPE ELSE -1 0 THEN {: cells:n terms:n :}
   din dout LIN-EXPLICIT? {: exp:bool :}
   din STEP-CALL drop {: fit:bool :}
   pre dout STEP-LINEAGE DCUR !
   OK @ exp 0= and IF pre rpre LIN-CHECK THEN
   unj 0= IF EXIT THEN
   fit 0= IF pre rpre cells dout terms UNJ-SPLICE EXIT THEN
   STEP-R @ 0= IF -1 UNJ-SPLICED ! THEN ;
: CHECKER-STEP {: din dout :}
   din dout UNJ-ARMED? CHECKER-STEP-UNJ ;

: RS-BASE ( -- n )
   QDEPTH @ 0= IF SGRBASE @ ELSE RBROW @ THEN ;

: RS-AT-BASE? ( -- bool )   \ does the return row still end in its base? UF-HAVE = its cells
   RS-BASE {: base:n :}
   base 0= IF RES-FALSE EXIT THEN
   RCUR @ ROW-TAIL  base ROW-TAIL  <> IF RES-FALSE EXIT THEN   \ cells over another tail are not this frame's to count
   RCUR @ ROW-CELLS UF-HAVE !
   RES-TRUE ;

: RS-BORROWS? ( n -- bool ) {: rin:n :}   \ would this read reach below the return cells pushed here?
   RS-AT-BASE? 0= IF RES-FALSE EXIT THEN
   rin ROW-CELLS UF-NEED !
   UF-NEED @ UF-HAVE @ > ;

\ The read fit only by binding the return base: rejected here, so the pin is the
\ read's token (CAP-FAIL).
: RS-UNDERFLOW! ( -- )
   FAILSET @ 0=  OK @ and IF
      QDEPTH @ 0= IF 2 RSBAD ! ELSE
         4 RSBAD !  RBROW @ QRS-EXP !  RCUR @ QRS-ACT !
      THEN
      -1 FAILSET !
   THEN
   0 OK ! ;

: RS-READ-UNDER! ( n n n -- ) {: mark:n rin:n pre:n :}   \ r> r@ 2r> 2r@ : the read's rejection
   FAILSET @ 0= IF  rin RSR-EXP !  pre RSR-ACT !  mark 1 + TRAIL-PIN !  THEN
   RS-UNDERFLOW!
   UNJ-ARMED? IF -1 UNJ-SPLICED ! THEN ;
: RS->R
   LIN-SNAPSHOT {: bef:n rbef:n :}
   FRESH MK-VAR FRESH MK-ROW {: tv rest :}
   tv rest MK-PUSH {: din:n :}
   din STEP-BORROWS? {: borrows:bool :}
   DCUR @ {: pre:n :}
   pre din UNIFY {: fit:bool :}
   \ a cell that does not fit names the mismatch as a data stack word's step does
   fit 0=  FAILSET @ 0=  and  OK @ and  IF din pre UF-CAPTURE THEN
   fit OK @ and OK !
   OK @ borrows and IF
      STEP-UNDERFLOW!
      \ an unjudged scan keeps these rows, one raw cell each as the runtime moves;
      \ left unsettled, UNJ-SETTLE would mark the scan incomplete over a wide return row (UNJ-LOST)
      UNJ-ARMED? IF -1 UNJ-SPLICED ! THEN
   THEN
   rest DCUR !  tv RCUR @ MK-PUSH RCUR !
   OK @ IF bef rbef LIN-CHECK THEN ;

: RSR>
   LIN-SNAPSHOT {: bef:n rbef:n :}
   FRESH MK-VAR FRESH MK-ROW {: tv rest :}
   tv rest MK-PUSH {: rin:n :}
   rin RS-BORROWS? {: borrows:bool :}
   TRAIL-N @  RCUR @ {: mark:n pre:n :}
   pre rin UNIFY OK @ and OK !
   rest RCUR !  tv DCUR @ MK-PUSH DCUR !
   OK @ borrows and IF mark rin pre RS-READ-UNDER! THEN
   OK @ IF bef rbef LIN-CHECK THEN ;

: RSR@
   LIN-SNAPSHOT {: bef:n rbef:n :}
   FRESH MK-VAR FRESH MK-ROW {: tv rest :}
   tv rest MK-PUSH {: rin:n :}
   rin RS-BORROWS? {: borrows:bool :}
   TRAIL-N @  RCUR @ {: mark:n pre:n :}
   pre rin UNIFY OK @ and OK !
   tv DCUR @ MK-PUSH DCUR !
   OK @ borrows and IF mark rin pre RS-READ-UNDER! THEN
   OK @ IF bef rbef LIN-CHECK THEN ;

: RS2->R
   LIN-SNAPSHOT {: bef:n rbef:n :}
   FRESH MK-VAR FRESH MK-VAR FRESH MK-ROW {: t1 t2 rest :}
   t2 t1 rest MK-PUSH MK-PUSH {: din:n :}
   din STEP-BORROWS? {: borrows:bool :}
   DCUR @ {: pre:n :}
   pre din UNIFY {: fit:bool :}
   fit 0=  FAILSET @ 0=  and  OK @ and  IF din pre UF-CAPTURE THEN
   fit OK @ and OK !
   OK @ borrows and IF
      STEP-UNDERFLOW!
      UNJ-ARMED? IF -1 UNJ-SPLICED ! THEN
   THEN
   rest DCUR !
   t1 RCUR @ MK-PUSH  t2 swap MK-PUSH  RCUR !
   OK @ IF bef rbef LIN-CHECK THEN ;

: RS2R>
   LIN-SNAPSHOT {: bef:n rbef:n :}
   FRESH MK-VAR FRESH MK-VAR FRESH MK-ROW {: t1 t2 rest :}
   t2 t1 rest MK-PUSH MK-PUSH {: rin:n :}
   rin RS-BORROWS? {: borrows:bool :}
   TRAIL-N @  RCUR @ {: mark:n pre:n :}
   pre rin UNIFY OK @ and OK !
   rest RCUR !
   t1 DCUR @ MK-PUSH  t2 swap MK-PUSH  DCUR !
   OK @ borrows and IF mark rin pre RS-READ-UNDER! THEN
   OK @ IF bef rbef LIN-CHECK THEN ;

: RS2R@
   LIN-SNAPSHOT {: bef:n rbef:n :}
   FRESH MK-VAR FRESH MK-VAR FRESH MK-ROW {: t1 t2 rest :}
   t2 t1 rest MK-PUSH MK-PUSH {: rin:n :}
   rin RS-BORROWS? {: borrows:bool :}
   TRAIL-N @  RCUR @ {: mark:n pre:n :}
   pre rin UNIFY OK @ and OK !
   t1 DCUR @ MK-PUSH  t2 swap MK-PUSH  DCUR !
   OK @ borrows and IF mark rin pre RS-READ-UNDER! THEN
   OK @ IF bef rbef LIN-CHECK THEN ;

\ One of the two cells of a str value.
: STR-CELL? ( n -- bool ) {: t:n :}
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   t PARAM>FAM STR-FAM = ;
\ A str cell as its field: slot 0, the base, as ^u8; slot 1, the length, as n.
: STR-CELL-SPLIT ( n -- n ) {: t:n :}
   t HIDDEN-SLOT@ 0= IF CC-U8 MK-CON MK-PTR EXIT THEN
   CC-N MK-CON ;

\ A scheme over the split quotation; the scheme itself when it did not change.
: SPLIT-FORALL ( n n n -- n ) {: t0:n f:n body:n :}
   f F>BODY body = IF t0 EXIT THEN
   f F>PARENT f F>SECOND f F>DOMAIN body MK-FORALL-IN ;

EXPORT CHECKER-QUOT-FRESH:ARGS-SAME?
EXPORT CHECKER-QUOT-FRESH:REPUSH
EXPORT CHECKER-QUOT-FRESH:REQUOT

\ A row with each str value as ^u8 under n, through quotation rows, schemes, pointees
\ and family arguments; a str that is itself a pointee or an argument stays whole.
: SPLIT-ROW ( n -- n ) {: x0:n :}
   x0 R-RES {: s:n :}
   s TAG S-PUSH = IF
      \ Parts live in locals and no data-stack cell crosses a RECURSE, so a row as deep
      \ as EFFECT-DEPTH-MAX, or the one its parse cut there, fits.
      s P>TYPE RECURSE {: ty:n :}
      s P>REST RECURSE {: rest:n :}
      x0 s rest ty REPUSH EXIT
   THEN
   x0 T-RES {: t:n :}
   t STR-CELL? IF t STR-CELL-SPLIT EXIT THEN
   t TAG T-QUOT = IF
      t Q>DIN RECURSE {: din:n :}
      t Q>DOUT RECURSE {: dout:n :}
      t Q>RIN RECURSE {: rin:n :}
      t Q>ROUT RECURSE {: rout:n :}
      x0 t din dout rin rout REQUOT EXIT
   THEN
   t TAG T-FORALL = IF t F>BODY RECURSE {: body:n :}  x0 t body SPLIT-FORALL EXIT THEN
   t TAG T-PTR = IF
      t PTR>INNER RECURSE {: in:n :}
      in t PTR>INNER = IF x0 EXIT THEN
      in MK-PTR EXIT
   THEN
   t TAG T-PARAM <> IF x0 EXIT THEN
   \ An argument's index is the count of split arguments above base on PARAM-SCR,
   \ which each RECURSE leaves as it found it.
   PARAM-SCR-N @ {: base:n :}
   BEGIN PARAM-SCR-N @ base - t PARAM>ARGC < WHILE
      t PARAM-SCR-N @ base - PARAM>ARG RECURSE PARAM-SCR+
   REPEAT
   t base ARGS-SAME? IF base PARAM-SCR-N !  x0 EXIT THEN
   base t PARAM>NAME-A t PARAM>NAME-U >str t PARAM>FAM MK-PARAM {: copy:n :}
   t PARAM>HID copy PAY cells PARAMHID + !
   copy ;

\ A row as the file reading it sees it: split under split-str.
: SPLIT-MARKED ( n -- n )
   CHECKER-SPLIT-STR @ 0= IF EXIT THEN
   SPLIT-ROW ;

: RECORDED-STEP ( n n -- ) {: din:n dout:n :}
   0 CALL-HIT !
   din SPLIT-MARKED dout SPLIT-MARKED
   2dup CALL-DOUT ! CALL-DIN !
   REC-ON @ CALL-ARMED !
   CHECKER-STEP
   0 CALL-ARMED ! ;

: SCOPE-RECORDED-STEP ( n n -- )
   -1 FORALL-OPEN-ON !
   -1 SCOPE-INTRO-ON !
   RECORDED-STEP
   0 SCOPE-INTRO-ON !
   0 FORALL-OPEN-ON ! ;

: TWO-ROW-LOSS ( n n n n -- n n ) {: pd:n pr:n od:n orow:n :}
   pd od ROW-COMMON {: cd:n :}
   pr orow ROW-COMMON {: cr:n :}
   pd cd ROW-WINDOW-LOST pr cr ROW-WINDOW-LOST or {: lost:n :}
   od cd lost ROW-OUTPUT-LOSS
   orow cr lost ROW-OUTPUT-LOSS ;

: ROW-TOP-LOST ( n n -- n ) {: cnt:n :}
   0 BEGIN dup cnt < WHILE
      over R-RES TAG S-PUSH <> IF 2drop 0 EXIT THEN
      over R-RES P>LOST 0 <> IF 2drop -1 EXIT THEN
      swap R-RES P>REST swap 1 +
   REPEAT 2drop 0 ;


: ROW-TOP-OUTPUT-LOSS ( n n n -- n )
   {: row:n cnt:n lost:n :}
   cnt 0= IF row EXIT THEN
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF node EXIT THEN
   node P>REST cnt 1 - lost RECURSE  node swap lost OUTPUT-COPY ;


\ A popped caller value pairs with `din` value by value (VALUE-CELLS); it stays
\ intact only if `keep` holds each term of its pair.
SCRATCH{
variable XM-K   variable XM-CT   variable XM-ET   \ callee term; a pair's caller and callee terms
}SCRATCH
: CALL-EDGE-MASK ( n n n n n -- n ) {: pre:n post:n keep:n base:n din:n :}
   pre base XMASK-OF XM-ACC !
   XM-ACC @ 0= IF 0 EXIT THEN                \ not comparable, or nothing intact
   base ROW-TERMS {: k:n :}
   pre ROW-TERMS {: p:n :}
   p  pre post ROW-COMMON ROW-TERMS -  {: popped:n :}
   p k - {: s:n :}
   0 XM-I !  0 XM-K !
   pre din
   BEGIN XM-I @ popped < WHILE               \ ( caller row, callee row or 0 )
      over R-RES VALUE-CELLS XM-CT !
      dup 0= IF 0 ELSE
         dup R-RES dup TAG S-PUSH = IF VALUE-CELLS ELSE drop 0 THEN
      THEN XM-ET !
      XM-ET @ 0 >
      XM-K @ XM-ET @ + XMASK-BITS <= and
      XM-I @ XM-CT @ + popped <= and IF      \ a whole value on both sides
         1 XM-ET @ lshift 1 -  XM-K @ lshift  dup keep and =
      ELSE RES-FALSE THEN
      IF ELSE
         XM-CT @ 0 ?do
            XM-I @ i + s -  dup 0 >=  over k < and  XM-I @ i + popped < and
            IF XM-CLEAR ELSE drop THEN
         loop
      THEN
      swap VALUE-REST drop swap
      XM-ET @ 0 > IF VALUE-REST IF ELSE drop 0 THEN THEN
      XM-I @ XM-CT @ + XM-I !
      XM-K @ XM-ET @ + XM-K !
   REPEAT 2drop
   XM-ACC @ ;

: THROW-EDGE ( n n -- )         \ intact data mask, intact return mask
   {: dm:n rm:n :}
   THSET @ IF
      THDMASK @ dm and THDMASK !  THRMASK @ rm and THRMASK !
   ELSE
      dm THDMASK !  rm THRMASK !
   THEN
   -1 THSET ! ;

\ The edge a token leaves that proves nothing about the cells it popped: the
\ exceptional rows measured against the bases.
: THROW-EDGE-ROWS ( n n -- )    \ exceptional data row, exceptional return row
   {: xd:n xr:n :}
   xd XBASE-D XMASK-OF  xr XBASE-R XMASK-OF  THROW-EDGE ;

\ A quotation whose declared rows name a concrete linear con is an explicit
\ linear consumer/producer: its net count change is intended, so skip
\ conservation.
: RSEXEC-LIN-EXPLICIT? ( n -- bool ) {: q:n :}
   q Q>DIN q Q>DOUT LIN-TOTAL
   q Q>RIN q Q>ROUT LIN-TOTAL + 0 <> ;

variable RSEXEC-EXP    \ quot explicitly names a linear? (captured before unify binds vars)
SCRATCH{
variable EXEC-OPAQUE   \ RSEXEC rejected an execute of an opaque (untyped-memory) xt this token; DO-TOK1 latches the reason
variable CATCH-OPAQUE  \ RSCATCH rejected a catch of an opaque (untyped-memory) xt this token; latched the same way so the prose names 'catch' not 'execute'
}SCRATCH

variable CWIN-DTERMS  variable CWIN-RTERMS   \ the window in row terms (mask positions)
variable CWIN-DOUT-TERMS  variable CWIN-ROUT-TERMS
variable CWIN-DMASK                 \ the callee's intact bits over the live window's cells

: QUOT-WINDOW ( -- )
   \ Counted before UNIFY-CALL: after it the quotation's own tail IS the live row
   \ and its fixed prefix can no longer be told from the caller's stack.
   QTT @ Q>DIN ROW-TERMS CWIN-DTERMS !
   QTT @ Q>RIN ROW-TERMS CWIN-RTERMS !
   QTT @ Q>DOUT ROW-TERMS CWIN-DOUT-TERMS !
   QTT @ Q>ROUT ROW-TERMS CWIN-ROUT-TERMS !
   \ Preserve the executed or caught quotation's argument boundaries before
   \ unification extends the rows. Final metadata resolves their widths.
   REC-ON @ IF
      QTT @ Q>DIN CALL-DIN !  QTT @ Q>DOUT CALL-DOUT !
      CALL-FREEZE-XT
   THEN ;

\ After the unify a logical input term of known width covers its W live cells:
\ CWIN-LIVE expands them and restates the window and its intact mask in cells.

\ ( cells mask ): the cells from term k at cell `at` down cnt terms, and each term's
\ intact bit in mask (Q>XDMASK, from the callee's input top) spread over its cells.
: CWIN-SPREAD ( n n n n n -- n n )
   {: row:n cnt:n mask:n k:n at:n :}
   cnt 0= IF at 0 EXIT THEN
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF at cnt + 0 EXIT THEN
   node P>TYPE CELL-TERMS {: w:n :}
   node P>REST  cnt 1 -  mask  k 1 +  at w +  RECURSE {: cells:n m:n :}
   k XMASK-BITS < IF mask 1 k lshift and 0 <> ELSE RES-FALSE THEN IF
      m  w 0 ?do  at i + XMASK-BITS < IF 1 at i + lshift or THEN  loop
   ELSE m THEN
   cells swap ;


: CWIN-LIVE ( -- )
   QTT @ Q>DIN CWIN-DTERMS @ QTT @ Q>XDMASK 0 0 CWIN-SPREAD CWIN-DMASK ! {: live:n :}
   DCUR @ live ROW-EXPAND-TERMS DCUR !
   live CWIN-DTERMS ! ;


: QUOT-TAIL-HELD? ( n n n -- bool ) {: t:n floor:n mark:n :}
   TRAIL-N @ mark ?do
      i cells TRAIL + @ {: e:n :}
      e 15 and {: tag:n :}   e 4 rshift {: id:n :}
      tag 1 =  tag 13 = or {: row?:bool :}
      row?  tag 0= or  tag 12 = or  id floor < and IF
         row? IF id MK-ROW ELSE id MK-VAR THEN {: x:n :}
         t x row? OCC-WALK IF RES-TRUE unloop EXIT THEN
      THEN
   loop RES-FALSE ;

: QUOT-TAIL-MARK ( n n n -- ) {: row:n floor:n mark:n :}
   row ROW-TAIL {: t:n :}
   t STALE-ROW? IF EXIT THEN
   t PAY floor < IF EXIT THEN
   t floor mark QUOT-TAIL-HELD? IF EXIT THEN
   t PAY RVK-INFERRED! ;

\ Marks implicit q's end tails minted at floor or after that no older var bound
\ since trail height mark holds: an apply must not rename an enclosing body's row.
: QUOT-ROWS-GENERALIZE ( n n n -- ) {: q:n floor:n mark:n :}
   q Q>DIN floor mark QUOT-TAIL-MARK q Q>DOUT floor mark QUOT-TAIL-MARK
   q Q>RIN floor mark QUOT-TAIL-MARK q Q>ROUT floor mark QUOT-TAIL-MARK ;

variable QUOT-LOSS

\ In an unjudged scan a step that fit applied its rows, so the underflow
\ settles the token as a call's does and the scan keeps its rows.
: QUOT-STEP-IN ( n -- ) {: q:n :}
   q Q>DIN STEP-CALL nip IF
      UNJ-ARMED? IF -1 UNJ-SPLICED ! THEN
   THEN
   q Q>RIN RSUNI-IN ;

\ The pop's unify succeeded, so the pair is built here. A cell with no type
\ left to read is latched, so CELL-DIAG! names the stale read first.
: XT-MISMATCH ( n -- ) {: t:n :}
   0 OK !
   FAILSET @ 0= IF
      t TAG T-STALE = IF t STALE-HIT! THEN
      FRESH MK-ROW FRESH MK-ROW FRESH MK-ROW dup MK-QUOT FRESH MK-ROW MK-PUSH
      t FRESH MK-ROW MK-PUSH  UF-CAPTURE
   THEN ;

: RSEXEC
   DCUR @ ROW-NORET? {: noret:bool :}
   FRESH MK-VAR FRESH MK-ROW {: tv rest :}
   tv rest MK-PUSH {: din:n :}
   din STEP-BORROWS? {: borrows:bool :}
   DCUR @ din UNIFY OK @ and OK !
   rest DCUR !
   OK @ borrows and IF STEP-UNDERFLOW! THEN
   LIN-SNAPSHOT {: bef:n rbef:n :}       \ the post-pop rows (pre-apply)
   tv T-RES QTT !
   QTT @ TAG T-QUOT = IF
     QTT @ QUOT-APPLY-INST QTT !
     QTT @ INH-CHARGE
     QUOT-WINDOW
     \ Capture explicitness BEFORE UNIFY-CALL: once the quot's fresh vars unify
     \ with the stack they resolve to linears and would look falsely explicit.
     QTT @ RSEXEC-LIN-EXPLICIT? RSEXEC-EXP !
     QTT @ QUOT-STEP-IN
     CWIN-LIVE
     DCUR @ CWIN-DTERMS @ ROW-TOP-LOST
     RCUR @ CWIN-RTERMS @ ROW-TOP-LOST or QUOT-LOSS !
     QTT @ Q>XHAS IF
        \ A callee may overwrite every cell it was given before it throws and can
        \ reach nothing below them.
        DCUR @ CWIN-DTERMS @ ROW-SKIP  RCUR @ CWIN-RTERMS @ ROW-SKIP  THROW-EDGE-ROWS
     THEN
     noret IF
        TOKEN-DEAD!
     ELSE
        QTT @ Q>DOUT DCUR !  QTT @ Q>ROUT RCUR !
        DCUR @ CWIN-DOUT-TERMS @ QUOT-LOSS @ ROW-TOP-OUTPUT-LOSS DCUR !
        RCUR @ CWIN-ROUT-TERMS @ QUOT-LOSS @ ROW-TOP-OUTPUT-LOSS RCUR !
        OK @  RSEXEC-EXP @ 0=  and IF bef rbef LIN-CHECK THEN
     THEN
   ELSE QTT @ TAG T-VAR =  QTT @ OPAQUE-XT? or IF
     \ Its effect is not statically known, so executing it in checked code
     \ would launder whatever it does past the checker.
     0 OK !  -1 EXEC-OPAQUE !
   ELSE QTT @ XT-MISMATCH THEN THEN ;

: ROW-FIRST-LOST ( n -- n )
   dup 0= IF EXIT THEN
   R-RES dup TAG S-PUSH = IF P>LOST ELSE drop 0 THEN ;

: ROW-NORMAL-PROOF ( n n -- ) {: normal:n copy:n :}
   normal 0= IF EXIT THEN
   normal R-RES dup TAG S-PUSH <> IF drop EXIT THEN
   P>TYPE copy P>TYPE CP-NORMAL CATCH-N @ 2swap CP-NEW copy P-PROOF! ;

\ An `open` window's body can reach the row below its cnt fixed cells: on the
\ exceptional edge each cell there is uncertain and its tail stale.
: ROW-STALE-FROM ( n n n n n bool bool -- n )
   {: row:n normal:n cnt:n d:n mask:n exceptional:bool open:bool :}
   cnt 0=  exceptional open and 0=  and IF row EXIT THEN
   row R-RES {: r:n :}
   r TAG S-PUSH <> IF
      cnt 0=  r ISROW r STALE-ROW? or  and IF r CATCH-N @ MK-STALE-ROW EXIT THEN
      row EXIT
   THEN
   normal 0= IF 0 ELSE
      normal R-RES dup TAG S-PUSH = IF P>REST ELSE drop 0 THEN
   THEN {: next:n :}
   r P>REST next  cnt 0= IF 0 ELSE cnt 1 - THEN  d 1 + mask exceptional open RECURSE {: rest:n :}
   r P>TYPE {: t:n :}
   exceptional IF
      cnt 0=  d XMASK-BITS >= or IF RES-TRUE ELSE mask 1 d lshift and 0= THEN
   ELSE RES-FALSE THEN {: uncertain:bool :}
   uncertain IF t MK-STALE ELSE t THEN
   rest MK-PUSH {: copy:n :}
   r P>LOST normal ROW-FIRST-LOST or copy P-LOST!
   uncertain IF
      -1 copy P-LOST!
      normal copy ROW-NORMAL-PROOF
   THEN
   copy ;

: ROW-STALE-TOP ( n n n n bool bool -- n )
   {: row:n normal:n cnt:n mask:n exceptional:bool open:bool :}
   row normal cnt 0 mask exceptional open ROW-STALE-FROM ;

\ A body reaches its window's open tail unless QUOT-APPLY-INST made that tail
\ for it and, after the unify, no window cell's type names it.
: QUOT-TAIL-OWN? ( n -- bool ) {: row:n :}
   row ROW-TAIL {: t:n :}
   t ISROW 0= IF RES-FALSE EXIT THEN
   t TAIL-COPY? ;

\ Whether row var r occurs within one of row x's first cnt terms.
: TERMS-OCC? ( n n n -- bool ) {: r:n x:n cnt:n :}
   x  cnt 0 ?do
      R-RES dup TAG S-PUSH <> IF drop RES-FALSE unloop EXIT THEN
      r over P>TYPE RES-FALSE OCC-WALK IF drop RES-TRUE unloop EXIT THEN
      P>REST
   loop
   drop RES-FALSE ;

\ Runs before CWIN-LIVE, while CWIN-DTERMS and CWIN-RTERMS count the window's
\ terms: past them the unified rows hold the caller's cells.
: QUOT-TAIL-REACH? ( n n bool -- bool ) {: q:n row:n own:bool :}
   row ROW-TAIL {: t:n :}
   t ISROW t STALE-ROW? or 0= IF RES-FALSE EXIT THEN
   own 0= IF RES-TRUE EXIT THEN
   t q Q>DIN CWIN-DTERMS @ TERMS-OCC?  t q Q>RIN CWIN-RTERMS @ TERMS-OCC?  or ;

\ The cell latches a unify sets; a trial that takes its binds back restores them.
: LATCHES@ ( -- n n n n n n n n n n n )
   STALE-HIT @  STALE-SELF @  SCOPE-HIT @  RAW-FENCE @
   CELL-HIT @  CELL-HIT-TYPE @  ONE-CELL-VAR @
   FACT-HIT @  FACT-TERM @  FACT-KIND @  BASE-PTR-HIT @ ;

: LATCHES! ( n n n n n n n n n n n -- )
   BASE-PTR-HIT !  FACT-KIND !  FACT-TERM !  FACT-HIT !
   ONE-CELL-VAR !  CELL-HIT-TYPE !  CELL-HIT !
   RAW-FENCE !  SCOPE-HIT !  STALE-SELF !  STALE-HIT ! ;

\ The fit as a trial: a unify that fails is taken back with the cell latches it
\ set, so a body that changes the stack is judged on rows the trial left alone.
: CATCH-FITS? ( -- bool )
   TRAIL-N @  LATCHES@
   {: mark:n sh:n ss:n sc:n rf:n ch:n ct:n cv:n fh:n ft:n fk:n bh:n :}
   DCUR @ QTT @ Q>DOUT UNIFY-IN IF RES-TRUE EXIT THEN
   mark TRAIL-UNWIND
   sh ss sc rf ch ct cv fh ft fk bh LATCHES!
   RES-FALSE ;

: CATCH-ONE-TAIL? ( -- bool )
   QTT @ Q>DIN ROW-TAIL  QTT @ Q>DOUT ROW-TAIL = ;

\ The first of row's top cnt terms that may hold a linear value.
: ROW-LINEAR-TERM ( n n -- n bool ) {: row:n cnt:n :}
   row  cnt 0 ?do
      R-RES dup TAG S-PUSH <> IF drop 0 RES-FALSE unloop EXIT THEN
      dup P>TYPE LIN-TYPE-COUNT 0 <> IF P>TYPE RES-TRUE unloop EXIT THEN
      P>REST
   loop drop 0 RES-FALSE ;

\ Pins the live row as expected and the body's output row as found.
: CATCH-SHAPE-REJECT ( n -- ) {: md:n :}
   MDIAG @ 0 <> FAILSET @ 0 <> or IF 0 OK ! -1 FAILSET ! EXIT THEN
   md MDIAG !
   CAPTURE-CLEAR
   DCUR @ QTT @ Q>DOUT ROWS-COVER DACT ! DEXP !  ROWS-PIN
   0 OK !  -1 FAILSET ! ;

: CATCH-RESHAPE-REJECT ( -- )
   TOP-STEP @ 0 <>  QDEPTH @ 0= and IF MD-CATCH-TOP CATCH-SHAPE-REJECT EXIT THEN
   DCUR @ CWIN-DTERMS @ ROW-LINEAR-TERM 0= IF drop EXIT THEN {: t:n :}
   MDIAG @ 0=  FAILSET @ 0= and IF t MDIAG-CELL ! THEN
   MD-CATCH-LINEAR CATCH-SHAPE-REJECT ;

: RSCATCH
   \ Catchable `throw` is not process no-return. `die` remains separate
   \ no-return metadata because it cannot be recovered by a quotation catch.
   DCUR @ ROW-NORET? {: noret:bool :}
   FRESH MK-VAR FRESH MK-ROW {: tv rest :}
   tv rest MK-PUSH {: din:n :}
   din STEP-BORROWS? {: borrows:bool :}
   DCUR @ din UNIFY OK @ and OK !
   rest DCUR !
   OK @ borrows and IF STEP-UNDERFLOW! THEN
   tv T-RES QTT !
   QTT @ TAG T-QUOT = IF
     QTT @ QUOT-APPLY-INST QTT !
     QTT @ Q>DIN QUOT-TAIL-OWN?  QTT @ Q>RIN QUOT-TAIL-OWN?
     noret  QTT @ Q>XHAS 0=  and {: dead:bool :}
     QTT @ Q>FACTS CTL-OPAQUE and 0 <> IF DW-CATCH LEFT-CALL! THEN
     dead 0=
   ELSE RES-FALSE RES-FALSE RES-TRUE THEN {: dmine:bool rmine:bool returns:bool :}
   QTT @ TAG T-QUOT = IF
     QTT @ INH-CHARGE
     QUOT-WINDOW
     CATCH-N @ 1 + CATCH-N !
     QTT @ QUOT-STEP-IN
     QTT @ QTT @ Q>DIN dmine QUOT-TAIL-REACH? {: dopen:bool :}
     QTT @ QTT @ Q>RIN rmine QUOT-TAIL-REACH? {: ropen:bool :}
     \ A body that leaves the stack it found (expected the live row, actual
     \ what the body leaves) keeps each cell its throw paths left alone. One
     \ that changes it over the same tail is applied as `execute` applies it.
     noret 0=  OK @ and IF CATCH-FITS? ELSE RES-FALSE THEN {: fit:bool :}
     noret 0=  OK @ and  fit 0= and IF CATCH-ONE-TAIL? ELSE RES-FALSE THEN {: reshape:bool :}
     \ A catch that does not reshape the stack gives back the depth it found,
     \ a body that never returns included: its call record states equal counts.
     reshape 0=  REC-ON @ and IF CALL-DIN @ CALL-DOUT ! THEN
     \ One that reshapes it counts both rows above their one tail, after the step.
     reshape  REC-ON @ and IF
        QTT @ Q>DIN CALL-DIN !  QTT @ Q>DOUT CALL-DOUT !
        CALL-FREEZE-XT
     THEN
     noret IF
        returns 0= IF TOKEN-DEAD! THEN
     ELSE reshape IF
        CATCH-RESHAPE-REJECT
     ELSE fit 0= IF
        DCUR @ QTT @ Q>DOUT  UNIFY-IN {: fits:bool :}
        fits 0=  FAILSET @ 0=  and  OK @ and  IF DCUR @ QTT @ Q>DOUT UF-CAPTURE THEN
        fits 0= IF 0 UNJ-SPLICED ! THEN   \ the rows did not apply: an unjudged scan splices
        fits OK @ and OK !
     THEN THEN THEN
     noret 0= IF QTT @ Q>ROUT RSUNI-IN THEN
     CWIN-LIVE
     DCUR @ CWIN-DTERMS @ ROW-TOP-LOST
     RCUR @ CWIN-RTERMS @ ROW-TOP-LOST or QUOT-LOSS !
     reshape IF
        QTT @ Q>DOUT DCUR !
        DCUR @ CWIN-DOUT-TERMS @ QUOT-LOSS @ ROW-TOP-OUTPUT-LOSS DCUR !
     ELSE
        DCUR @ CWIN-DTERMS @ QUOT-LOSS @ ROW-TOP-OUTPUT-LOSS DCUR !
     THEN
     RCUR @ CWIN-RTERMS @ QUOT-LOSS @ ROW-TOP-OUTPUT-LOSS RCUR !
     \ Normal output loss is per occurrence, including when this quotation
     \ has no exceptional edge of its own. Only consumed-input loss is shared.
     OK @ 0 <> returns and IF
        noret IF 0 ELSE QTT @ Q>ROUT THEN {: nr:n :}
        reshape IF
           QTT @ Q>DOUT CWIN-DOUT-TERMS @ 0 0 0 CWIN-SPREAD drop {: outs:n :}
           DCUR @ DCUR @ outs 0 QTT @ Q>XHAS dopen ROW-STALE-TOP DCUR !
        ELSE
           \ the normal row walks beside the live one, so it is expanded alike
           noret IF 0 ELSE QTT @ Q>DOUT CWIN-DTERMS @ ROW-EXPAND-TERMS THEN {: nd:n :}
           DCUR @ nd CWIN-DTERMS @ CWIN-DMASK @ QTT @ Q>XHAS dopen ROW-STALE-TOP DCUR !
        THEN
        RCUR @ nr CWIN-RTERMS @ QTT @ Q>XRMASK QTT @ Q>XHAS ropen ROW-STALE-TOP RCUR !
     THEN
     \ Only a throw the walk did not see gets past this catch; the catch's own
     \ failure decides the body first.
     returns 0=  QTT @ Q>FACTS CTL-OPAQUE and 0 <> and  OK @ and IF UNSEEN-RAISE THEN
   ELSE QTT @ TAG T-VAR =  QTT @ OPAQUE-XT? or IF
     \ Opaque xt, as RSEXEC judges it: catching it launders whatever the xt does
     \ past the checker just as executing it would.
     0 OK !  -1 CATCH-OPAQUE !
   ELSE QTT @ XT-MISMATCH THEN THEN
   returns IF
      1 MK-CON DCUR @ MK-PUSH {: status:n :}
      CP-CODE CATCH-N @ REC-IX @ 0 CP-NEW status P-PROOF!
      QUOT-LOSS @ status P-LOST!
      status DCUR !
   THEN ;

\ Cleanup cannot borrow from either the body's input or its result row. Its
\ own data/return windows must be empty and neutral, unless it never returns.
: CLEANUP-QUOT? ( n bool -- bool ) {: q:n noret:bool :}
   q TAG T-QUOT <> IF RES-FALSE EXIT THEN
   q Q>DIN ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   q Q>RIN ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   noret IF RES-TRUE EXIT THEN
   q Q>DOUT ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   q Q>ROUT ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   q Q>DIN R-RES q Q>DOUT R-RES =
   q Q>RIN R-RES q Q>ROUT R-RES = and ;

: RSFINALLY ( -- )
   STEP-AT-BASE? IF 2 UF-NEED !  UF-NEED @ UF-HAVE @ > IF STEP-UNDERFLOW! EXIT THEN THEN   \ the body and the cleanup
   DCUR @ ROW-NORET? {: cdead:bool :}
   FRESH MK-VAR FRESH MK-ROW {: tv rest :}
   FRESH MK-VAR tv rest MK-PUSH MK-PUSH STEP-BORROWS? {: borrows:bool :}
   DCUR @ tv rest MK-PUSH UNIFY OK @ and OK !
   rest DCUR !
   OK @ borrows and IF STEP-UNDERFLOW! THEN
   tv T-RES dup TAG T-QUOT = IF QUOT-APPLY-INST THEN {: cleanup:n :}
   cleanup cdead CLEANUP-QUOT? 0= IF MD-FINALLY-CLEANUP MDIAG! 0 OK ! EXIT THEN
   cleanup INH-CHARGE
   DCUR @ ROW-NORET? {: bdead:bool :}
   RSEXEC
   OK @ 0= IF EXIT THEN
   bdead QTT @ Q>XHAS 0= and IF EXIT THEN
   cleanup Q>XHAS IF DCUR @ RCUR @ THROW-EDGE-ROWS THEN   \ a cleanup borrows nothing: its own entry row
   cdead IF TOKEN-DEAD! THEN ;

: C2-FINISH-QUOT? ( n bool -- bool ) {: q:n noret:bool :}
   q TAG T-QUOT <> IF RES-FALSE EXIT THEN
   q Q>DIN ROW-CELLS 1 <> IF RES-FALSE EXIT THEN
   q Q>DIN R-RES P>TYPE CC-N MK-CON UNIFY-EXACT 0= IF RES-FALSE EXIT THEN
   q Q>RIN ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   noret IF RES-TRUE EXIT THEN
   q Q>DOUT ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   q Q>ROUT ROW-CELLS 0 <> IF RES-FALSE EXIT THEN
   q Q>DIN R-RES P>REST R-RES q Q>DOUT R-RES =
   q Q>RIN R-RES q Q>ROUT R-RES = and ;

: RS-C2-INVOKE ( -- )
   STEP-AT-BASE? IF 3 UF-NEED !  UF-NEED @ UF-HAVE @ > IF STEP-UNDERFLOW! EXIT THEN THEN   \ the body, the cleanup and the finish
   DCUR @ ROW-NORET? {: fdead:bool :}
   FRESH MK-VAR FRESH MK-ROW {: finish-term rest :}
   DCUR @ finish-term rest MK-PUSH UNIFY OK @ and OK !
   rest DCUR !
   finish-term T-RES dup TAG T-QUOT = IF QUOT-APPLY-INST THEN {: finish:n :}
   finish fdead C2-FINISH-QUOT? 0= IF MD-FINALLY-CLEANUP MDIAG! 0 OK ! EXIT THEN
   DCUR @ ROW-NORET? {: cdead:bool :}
   FRESH MK-VAR FRESH MK-ROW {: clean-term body-row :}
   DCUR @ clean-term body-row MK-PUSH UNIFY OK @ and OK !
   body-row DCUR !
   clean-term T-RES dup TAG T-QUOT = IF QUOT-APPLY-INST THEN {: cleanup:n :}
   cleanup cdead CLEANUP-QUOT? 0= IF MD-FINALLY-CLEANUP MDIAG! 0 OK ! EXIT THEN
   finish INH-CHARGE  cleanup INH-CHARGE
   DCUR @ ROW-NORET? {: bdead:bool :}
   RSEXEC
   OK @ 0= IF EXIT THEN
   bdead QTT @ Q>XHAS 0= and IF EXIT THEN
   cleanup Q>XHAS IF DCUR @ RCUR @ THROW-EDGE-ROWS THEN
   cdead IF TOKEN-DEAD! THEN ;

variable RSH

0 constant VR-CON
1 constant VR-VAR
2 constant VR-ROW
3 constant VR-PTR
4 constant VR-PUSH
5 constant VR-QUOT
6 constant VR-ATOM
7 constant VR-PARAM
8 constant VR-FORALL
9 constant VR-BVAR

64 constant VREC-CAP-INIT       \ value-record table records (grows on demand)
512 constant VREC-FIELD-INIT     \ field-node index pool (grows on demand)
\ Ten parallel node arrays (VRN-TAG, VRN-A..VRN-I; VRN-I a quotation's block
\ part), 80 bytes a node.
$200 constant VREC-NODE-INIT    \ instantiation nodes (grows on demand)
$2000 constant VREC-STR-INIT    \ value-record string pool (grows on demand)
variable VREC-CAP-V   VREC-CAP-INIT VREC-CAP-V !
: VREC-CAP ( -- n ) VREC-CAP-V @ ;
variable VREC-FIELD-CAP-V   VREC-FIELD-INIT VREC-FIELD-CAP-V !
: VREC-FIELD-CAP ( -- n ) VREC-FIELD-CAP-V @ ;
variable VREC-NODE-CAP-V   VREC-NODE-INIT VREC-NODE-CAP-V !
: VREC-NODE-CAP ( -- n ) VREC-NODE-CAP-V @ ;
variable VREC-STR-CAP-V   VREC-STR-INIT VREC-STR-CAP-V !
: VREC-STR-CAP ( -- n ) VREC-STR-CAP-V @ ;

\ VREC-NAME-A holds offsets into VREC-STR, as VR-ATOM/VR-PARAM node VN.A cells
\ do, so a pool relocation and a snapshot bake leave stored names alone.
create VREC-NAME-A-BOOT VREC-CAP-INIT cells allot
create VREC-NAME-U-BOOT VREC-CAP-INIT cells allot
create VREC-START-BOOT VREC-CAP-INIT cells allot
create VREC-COUNT-BOOT VREC-CAP-INIT cells allot
create VREC-TVN-BOOT VREC-CAP-INIT cells allot
create VREC-RVN-BOOT VREC-CAP-INIT cells allot
create VREC-FIELDS-BOOT VREC-FIELD-INIT cells allot
create VRN-TAG-BOOT VREC-NODE-INIT cells allot
create VRN-A-BOOT VREC-NODE-INIT cells allot
create VRN-B-BOOT VREC-NODE-INIT cells allot
create VRN-C-BOOT VREC-NODE-INIT cells allot
create VRN-D-BOOT VREC-NODE-INIT cells allot
create VRN-E-BOOT VREC-NODE-INIT cells allot
create VRN-F-BOOT VREC-NODE-INIT cells allot
create VRN-G-BOOT VREC-NODE-INIT cells allot
create VRN-H-BOOT VREC-NODE-INIT cells allot
create VRN-I-BOOT VREC-NODE-INIT cells allot
create VREC-STR-BOOT VREC-STR-INIT allot
PERSISTED-PTR-VARIABLE VREC-NAME-A-P   PERSISTED-PTR-VARIABLE VREC-NAME-U-P   PERSISTED-PTR-VARIABLE VREC-START-P
PERSISTED-PTR-VARIABLE VREC-COUNT-P    PERSISTED-PTR-VARIABLE VREC-TVN-P      PERSISTED-PTR-VARIABLE VREC-RVN-P
PERSISTED-PTR-VARIABLE VREC-FIELDS-P
PERSISTED-PTR-VARIABLE VRN-TAG-P   PERSISTED-PTR-VARIABLE VRN-A-P   PERSISTED-PTR-VARIABLE VRN-B-P   PERSISTED-PTR-VARIABLE VRN-C-P
PERSISTED-PTR-VARIABLE VRN-D-P     PERSISTED-PTR-VARIABLE VRN-E-P   PERSISTED-PTR-VARIABLE VRN-F-P   PERSISTED-PTR-VARIABLE VRN-G-P
PERSISTED-PTR-VARIABLE VRN-H-P     PERSISTED-PTR-VARIABLE VRN-I-P   PERSISTED-PTR-VARIABLE VREC-STR-P

: VREC-ARENA-BOOT ( -- )
   VREC-NAME-A-BOOT VREC-NAME-A-P !   VREC-NAME-U-BOOT VREC-NAME-U-P !
   VREC-START-BOOT VREC-START-P !     VREC-COUNT-BOOT VREC-COUNT-P !
   VREC-TVN-BOOT VREC-TVN-P !         VREC-RVN-BOOT VREC-RVN-P !
   VREC-FIELDS-BOOT VREC-FIELDS-P !
   VRN-TAG-BOOT VRN-TAG-P !   VRN-A-BOOT VRN-A-P !   VRN-B-BOOT VRN-B-P !
   VRN-C-BOOT VRN-C-P !       VRN-D-BOOT VRN-D-P !   VRN-E-BOOT VRN-E-P !
   VRN-F-BOOT VRN-F-P !       VRN-G-BOOT VRN-G-P !   VRN-H-BOOT VRN-H-P !
   VRN-I-BOOT VRN-I-P !
   VREC-STR-BOOT VREC-STR-P ! ;
VREC-ARENA-BOOT
: VREC-NAME-A ( -- ^n ) VREC-NAME-A-P @ ;
: VREC-NAME-U ( -- ^n ) VREC-NAME-U-P @ ;
: VREC-START ( -- ^n ) VREC-START-P @ ;
: VREC-COUNT ( -- ^n ) VREC-COUNT-P @ ;
: VREC-TVN ( -- ^n ) VREC-TVN-P @ ;
: VREC-RVN ( -- ^n ) VREC-RVN-P @ ;
: VREC-FIELDS ( -- ^n ) VREC-FIELDS-P @ ;
: VRN-TAG ( -- ^n ) VRN-TAG-P @ ;
: VRN-A ( -- ^n ) VRN-A-P @ ;   : VRN-B ( -- ^n ) VRN-B-P @ ;
: VRN-C ( -- ^n ) VRN-C-P @ ;   : VRN-D ( -- ^n ) VRN-D-P @ ;
: VRN-E ( -- ^n ) VRN-E-P @ ;   : VRN-F ( -- ^n ) VRN-F-P @ ;
: VRN-G ( -- ^n ) VRN-G-P @ ;   : VRN-H ( -- ^n ) VRN-H-P @ ;
: VRN-I ( -- ^n ) VRN-I-P @ ;
: VREC-STR ( -- ^u8 ) VREC-STR-P @ ;
\ VRC-TV/VRC-RV/VRI-TV/VRI-RV are var-id maps in the growable TV arena (top).
64 constant VRI-AK-INIT
variable VRI-AK-CAP-V   VRI-AK-INIT VRI-AK-CAP-V !
: VRI-AK-CAP ( -- n ) VRI-AK-CAP-V @ ;
create VRI-AK-BOOT VRI-AK-INIT cells allot
PERSISTED-PTR-VARIABLE VRI-AK-P   VRI-AK-BOOT VRI-AK-P !
: VRI-AK ( -- ^n ) VRI-AK-P @ ;

\ VNARG: flat per-node arg pool for persisted VR-PARAM nodes. A VR-PARAM node
\ stores argc in VN.C, the arg-run start in VN.D and the family id in VN.H; the
\ child node ids live at [start,start+argc). VNARG-N rewinds through the
\ rollback frame (RBF.VNARGN) in lockstep with VREC-NODE-N.
$200 constant VNARG-INIT
create VNARG-BOOT VNARG-INIT cells allot
PERSISTED-PTR-VARIABLE VNARG-P   VNARG-BOOT VNARG-P !
variable VNARG-CAP-V   VNARG-INIT VNARG-CAP-V !
variable VNARG-N   0 VNARG-N !
: VNARG ( -- ^n ) VNARG-P @ ;
: VNARG-GROW ( n -- ) {: need:n :}
   need VNARG-CAP-V @ 2 * max {: nc:n :}
   VNARG-P VNARG-CAP-V @ cells nc cells GROW
   nc VNARG-CAP-V ! ;
: VNARG-ENSURE ( n -- ) {: need:n :}
   VNARG-N @ need + VNARG-CAP-V @ <= IF exit THEN
   VNARG-N @ need + VNARG-GROW ;

variable VREC-N
variable VREC-FIELD-N
variable VREC-NODE-N
variable VREC-STR-U
variable VREC-I
variable VREC-J
variable VRC-TVN
variable VRC-RVN

0 VREC-N !
0 VREC-FIELD-N !
1 VREC-NODE-N !
0 VREC-STR-U !

\ Record/field/node arrays hold ids or offsets into VREC-STR, so a plain cell
\ copy suffices; VRI-AK is a sparse UNBOUND-keyed scratch table, so its grown
\ tail is unbound.
: VREC-GROW ( n -- ) {: need:n :}
   need VREC-CAP-V @ 2 * max {: nc:n :}
   VREC-CAP-V @ cells {: ob:n :}   nc cells {: nb:n :}
   VREC-NAME-A-P ob nb GROW   VREC-NAME-U-P ob nb GROW
   VREC-START-P ob nb GROW    VREC-COUNT-P ob nb GROW
   VREC-TVN-P ob nb GROW      VREC-RVN-P ob nb GROW
   nc VREC-CAP-V ! ;
: VREC-ENSURE ( -- )
   VREC-N @ VREC-CAP-V @ < IF exit THEN
   VREC-N @ 1 + VREC-GROW ;
: VREC-FIELD-GROW ( n -- ) {: need:n :}
   need VREC-FIELD-CAP-V @ 2 * max {: nc:n :}
   VREC-FIELDS-P VREC-FIELD-CAP-V @ cells nc cells GROW
   nc VREC-FIELD-CAP-V ! ;
: VREC-FIELD-ENSURE ( -- )
   VREC-FIELD-N @ VREC-FIELD-CAP-V @ < IF exit THEN
   VREC-FIELD-N @ 1 + VREC-FIELD-GROW ;
: VREC-NODE-GROW ( n -- ) {: need:n :}
   need VREC-NODE-CAP-V @ 2 * max {: nc:n :}
   VREC-NODE-CAP-V @ cells {: ob:n :}   nc cells {: nb:n :}
   VRN-TAG-P ob nb GROW
   VRN-A-P ob nb GROW   VRN-B-P ob nb GROW   VRN-C-P ob nb GROW
   VRN-D-P ob nb GROW   VRN-E-P ob nb GROW   VRN-F-P ob nb GROW
   VRN-G-P ob nb GROW   VRN-H-P ob nb GROW   VRN-I-P ob nb GROW
   nc VREC-NODE-CAP-V ! ;
: VREC-NODE-ENSURE ( -- )
   VREC-NODE-N @ VREC-NODE-CAP-V @ < IF exit THEN
   VREC-NODE-N @ 1 + VREC-NODE-GROW ;
: VRI-AK-GROW ( n -- ) {: need:n :}
   need VRI-AK-CAP-V @ 2 * max {: nc:n :}
   VRI-AK-CAP-V @ {: oc:n :}
   VRI-AK-P @ oc cells nc cells ARENA-BYTES-GROW {: nb:^ :}
   nb oc nc ARENA-CELLS-UNBOUND
   nb VRI-AK-P !
   nc VRI-AK-CAP-V ! ;
: VRI-AK-ENSURE ( n -- ) {: need:n :}
   need VRI-AK-CAP-V @ < IF exit THEN
   need 1 + VRI-AK-GROW ;

: VREC-NAME-PTR ( n -- ^u8 )
   cells VREC-NAME-A + @ VREC-STR swap + ;

: VREC-NAME$ ( n -- str ) {: id:n :}
   id VREC-NAME-PTR
   id cells VREC-NAME-U + @ >str ;

: VREC-START@ ( n -- n )
   cells VREC-START + @ ;

: VREC-COUNT@ ( n -- n )
   cells VREC-COUNT + @ ;

: VREC-TVN@ ( n -- n )
   cells VREC-TVN + @ ;

: VREC-RVN@ ( n -- n )
   cells VREC-RVN + @ ;

: VREC-MATCH? ( str n -- bool ) {: s:str id:n :}
   id VREC-NAME$ s STR:= ;

: VREC-FIND ( str -- n bool ) {: s:str :}
   0 VREC-I !
   BEGIN VREC-I @ VREC-N @ < WHILE
      s VREC-I @ VREC-MATCH? IF VREC-I @ RES-TRUE EXIT THEN
      VREC-I @ 1 + VREC-I !
   REPEAT
   0 RES-FALSE ;

: VREC-NODE-SLOT ( n ^a -- ^a ) {: id:n base:^ :}
   base id cells + ;

: VN.TAG@ ( n -- n ) VRN-TAG VREC-NODE-SLOT @ ;
: VN.A@ ( n -- n ) VRN-A VREC-NODE-SLOT @ ;
: VN.B@ ( n -- n ) VRN-B VREC-NODE-SLOT @ ;
: VN.C@ ( n -- n ) VRN-C VREC-NODE-SLOT @ ;
: VN.D@ ( n -- n ) VRN-D VREC-NODE-SLOT @ ;
: VN.E@ ( n -- n ) VRN-E VREC-NODE-SLOT @ ;
: VN.F@ ( n -- n ) VRN-F VREC-NODE-SLOT @ ;
: VN.G@ ( n -- n ) VRN-G VREC-NODE-SLOT @ ;
: VN.H@ ( n -- n ) VRN-H VREC-NODE-SLOT @ ;
: VN.I@ ( n -- n ) VRN-I VREC-NODE-SLOT @ ;
: VN.TAG! ( n n -- ) VRN-TAG VREC-NODE-SLOT ! ;
: VN.A! ( n n -- ) VRN-A VREC-NODE-SLOT ! ;
: VN.B! ( n n -- ) VRN-B VREC-NODE-SLOT ! ;
: VN.C! ( n n -- ) VRN-C VREC-NODE-SLOT ! ;
: VN.D! ( n n -- ) VRN-D VREC-NODE-SLOT ! ;
: VN.E! ( n n -- ) VRN-E VREC-NODE-SLOT ! ;
: VN.F! ( n n -- ) VRN-F VREC-NODE-SLOT ! ;
: VN.G! ( n n -- ) VRN-G VREC-NODE-SLOT ! ;
: VN.H! ( n n -- ) VRN-H VREC-NODE-SLOT ! ;
: VN.I! ( n n -- ) VRN-I VREC-NODE-SLOT ! ;
: VN>ARG ( n n -- n ) {: node:n i:n :}
   node VN.D@ i + cells VNARG + @ ;

: VREC-STR-GROW ( n -- ) {: need:n :}
   need VREC-STR-CAP-V @ 2 * max {: nc:n :}
   VREC-STR-P VREC-STR-CAP-V @ nc GROW
   nc VREC-STR-CAP-V ! ;
: VREC-STR-ENSURE ( n -- ) {: add:n :}
   VREC-STR-U @ add + VREC-STR-CAP-V @ <= IF exit THEN
   VREC-STR-U @ add + VREC-STR-GROW ;
\ The ENSURE may relocate the pool, so the base is read after it; the used mark
\ is the offset either way.
: VREC-STR-COPY ( str -- n n ) {: s:str :}
   s STR:LEN VREC-STR-ENSURE
   VREC-STR-U @ {: off:n :}
   VREC-STR off + {: dst:^ :}
   0 VREC-I !
   BEGIN VREC-I @ s STR:LEN < WHILE
      s STR:DATA VREC-I @ + c@ dst VREC-I @ + c!
      VREC-I @ 1 + VREC-I !
   REPEAT
   VREC-STR-U @ s STR:LEN + VREC-STR-U !
   off s STR:LEN ;

: VREC-NODE-NEW ( n -- n ) {: tag:n :}
   VREC-NODE-ENSURE
   VREC-NODE-N @ {: id:n :}
   id 1 + VREC-NODE-N !
   tag id VN.TAG!
   0 id VN.A! 0 id VN.B! 0 id VN.C! 0 id VN.D!
   0 id VN.E! 0 id VN.F! 0 id VN.G! 0 id VN.H! 0 id VN.I!
   id ;

: VREC-FIELD@ ( n -- n ) {: idx:n :}
   idx cells VREC-FIELDS + @ ;

: VREC-FIELD! ( n -- ) {: node:n :}
   VREC-FIELD-ENSURE
   node VREC-FIELD-N @ cells VREC-FIELDS + !
   VREC-FIELD-N @ 1 + VREC-FIELD-N ! ;

\ The checker frame's restore and CHECKER-TRY-RECORD's rejections lower the five
\ marks only through here. An image carries every store's slack, so the records
\ it retires are zeroed first: a later image then bakes no retired record.
: VREC-REWIND ( n n n n n -- ) {: rn:n fn:n dn:n an:n su:n :}
   VREC-NAME-A rn VREC-N @ ARENA-CELLS-ZERO   VREC-NAME-U rn VREC-N @ ARENA-CELLS-ZERO
   VREC-START rn VREC-N @ ARENA-CELLS-ZERO    VREC-COUNT rn VREC-N @ ARENA-CELLS-ZERO
   VREC-TVN rn VREC-N @ ARENA-CELLS-ZERO      VREC-RVN rn VREC-N @ ARENA-CELLS-ZERO
   VREC-FIELDS fn VREC-FIELD-N @ ARENA-CELLS-ZERO
   VRN-TAG dn VREC-NODE-N @ ARENA-CELLS-ZERO
   VRN-A dn VREC-NODE-N @ ARENA-CELLS-ZERO    VRN-B dn VREC-NODE-N @ ARENA-CELLS-ZERO
   VRN-C dn VREC-NODE-N @ ARENA-CELLS-ZERO    VRN-D dn VREC-NODE-N @ ARENA-CELLS-ZERO
   VRN-E dn VREC-NODE-N @ ARENA-CELLS-ZERO    VRN-F dn VREC-NODE-N @ ARENA-CELLS-ZERO
   VRN-G dn VREC-NODE-N @ ARENA-CELLS-ZERO    VRN-H dn VREC-NODE-N @ ARENA-CELLS-ZERO
   VRN-I dn VREC-NODE-N @ ARENA-CELLS-ZERO
   VNARG an VNARG-N @ ARENA-CELLS-ZERO
   VREC-STR su +  VREC-STR-U @ su - >span ARENA-ZERO
   rn VREC-N !  fn VREC-FIELD-N !  dn VREC-NODE-N !  an VNARG-N !  su VREC-STR-U ! ;

: VREC-MAP-RESET-ONE ( ^n -- ) {: p:^ :}
   0 BEGIN dup MAXTV < WHILE
      UNBOUND over cells p + !
      1 +
   REPEAT drop ;

: VREC-COPY-RESET ( -- )
   VRC-TV VREC-MAP-RESET-ONE
   VRC-RV VREC-MAP-RESET-ONE
   0 VRC-TVN !
   0 VRC-RVN ! ;

: VREC-TV-ID ( n -- n ) {: id:n :}
   id cells VRC-TV + dup @ UNBOUND = IF
      VRC-TVN @ over !
      VRC-TVN @ 1 + VRC-TVN !
   THEN @ ;

: VREC-RV-ID ( n -- n ) {: id:n :}
   id cells VRC-RV + dup @ UNBOUND = IF
      VRC-RVN @ over !
      VRC-RVN @ 1 + VRC-RVN !
   THEN @ ;

: VREC-COPY-STR ( str n -- ) {: s:str node:n :}
   s VREC-STR-COPY {: off:n len:n :}
   off node VN.A!
   len node VN.B! ;

: VREC-RES ( n -- n ) {: x:n :}
   x TAG S-ROW = x TAG S-PUSH = or IF x R-RES ELSE x T-RES THEN ;

: VREC-COPY ( n -- n ) {: x:n :}
   x 0= IF 0 EXIT THEN
   x VREC-RES TAG case
      T-CON of
         VR-CON VREC-NODE-NEW {: node:n :}
         x VREC-RES PAY node VN.A!
         node
      endof
      T-VAR of
         VR-VAR VREC-NODE-NEW {: node:n :}
         x VREC-RES PAY VREC-TV-ID node VN.A!
         x VREC-RES PAY NSCOPE@ Q-FLAG>N node VN.B!
         x VREC-RES PAY NLINEAR@ Q-FLAG>N node VN.C!
         node
      endof
      S-ROW of
         VR-ROW VREC-NODE-NEW {: node:n :}
         x VREC-RES PAY VREC-RV-ID node VN.A!
         x VREC-RES PAY TVK@ node VN.B!
         x VREC-RES PAY NSCOPE@ Q-FLAG>N node VN.C!
         node
      endof
      T-PTR of
         VR-PTR VREC-NODE-NEW {: node:n :}
         x VREC-RES PTR>INNER RECURSE node VN.A!
         node
      endof
      S-PUSH of
         VR-PUSH VREC-NODE-NEW {: node:n :}
         x VREC-RES P>TYPE RECURSE node VN.A!
         x VREC-RES P>REST RECURSE node VN.B!
         node
      endof
      T-QUOT of
         VR-QUOT VREC-NODE-NEW {: node:n :}
         x VREC-RES Q>DIN RECURSE node VN.A!
         x VREC-RES Q>DOUT RECURSE node VN.B!
         x VREC-RES Q>RIN RECURSE node VN.C!
         x VREC-RES Q>ROUT RECURSE node VN.D!
         x VREC-RES Q>FACTS CTL-STATABLE and node VN.E!
         x VREC-RES Q>BLOCK RECURSE node VN.I!
         node
      endof
      T-FORALL of
         VR-FORALL VREC-NODE-NEW {: node:n :}
         x VREC-RES F>BODY RECURSE node VN.A!
         x VREC-RES F>PARENT RECURSE node VN.B!
         x VREC-RES F>SECOND RECURSE node VN.C!
         x VREC-RES F>DOMAIN node VN.D!
         node
      endof
      T-BVAR of
         VR-BVAR VREC-NODE-NEW {: node:n :}
         x VREC-RES PAY node VN.A!
         node
      endof
      T-ATOM of
         VR-ATOM VREC-NODE-NEW {: node:n :}
         x VREC-RES ATOM>A x VREC-RES ATOM>U >str node VREC-COPY-STR
         x VREC-RES ATOM>K node VN.C!
         node
      endof
      T-PARAM of
         VR-PARAM VREC-NODE-NEW {: node:n :}
         x VREC-RES PARAM>NAME-A x VREC-RES PARAM>NAME-U >str node VREC-COPY-STR
         x VREC-RES PARAM>ARGC {: argc:n :}
         argc node VN.C!
         x VREC-RES PARAM>FAM node VN.H!            \ resolved family-id (identity)
         \ Children allocate their own VNARG runs after this one; the start index
         \ survives REG-GROW1 relocation, so re-fetch VNARG per store.
         VNARG-N @ {: start:n :}
         argc VNARG-ENSURE
         start node VN.D!
         argc VNARG-N @ + VNARG-N !
         0 BEGIN dup argc < WHILE            \ data-stack index (RECURSE-safe)
            x VREC-RES over PARAM>ARG RECURSE   \ ( i childid )
            over start + cells VNARG + !        \ ( i )
            1 +
         REPEAT drop
         node
      endof
      0 swap
   endcase ;

: VRI-AK-RESET ( -- )
   0 BEGIN dup VRI-AK-CAP < WHILE
      UNBOUND over cells VRI-AK + !
      1 +
   REPEAT drop ;

: VREC-INST-RESET ( n -- ) {: id:n :}
   VRI-AK-RESET
   id VREC-TVN@ id VREC-RVN@ TV-ENSURE-MAX
   0 BEGIN dup id VREC-TVN@ < WHILE
      UNBOUND over cells VRI-TV + !
      1 +
   REPEAT drop
   0 BEGIN dup id VREC-RVN@ < WHILE
      UNBOUND over cells VRI-RV + !
      1 +
   REPEAT drop ;

\ FRESH may grow (relocate) the VRI arena, so re-fetch the slot address after
\ it: a base cached across FRESH would store into the freed buffer.
: VREC-I-TV ( n -- n ) {: id:n :}
   id cells VRI-TV + @ UNBOUND = IF
      FRESH MK-VAR id cells VRI-TV + !
   THEN id cells VRI-TV + @ ;

: VREC-I-RV ( n -- n ) {: id:n :}
   id cells VRI-RV + @ UNBOUND = IF
      FRESH MK-ROW id cells VRI-RV + !
   THEN id cells VRI-RV + @ ;

: VREC-I-AK-IDX ( n -- n )
   negate 1 - ;

: VREC-I-AK ( str n -- str n ) {: s:str k:n :}
   k 0 >= IF s k EXIT THEN
   k VREC-I-AK-IDX {: idx:n :}
   idx VRI-AK-ENSURE
   idx cells VRI-AK + dup @ UNBOUND = IF s RIGID-AK-MINT over ! THEN @
   {: id:n :}
   s id ;

: VREC-BYTE+ ( ^u8 n -- ^u8 )
   + ;

: VREC-I-STR ( n -- str ) {: node:n :}
   VREC-STR node VN.A@ VREC-BYTE+ node VN.B@ >str ;

: VREC-INST ( n -- n ) {: node:n :}
   node 0= IF 0 EXIT THEN
   node VN.TAG@ case
      VR-CON of node VN.A@ MK-CON endof
      VR-VAR of
         node VN.A@ VREC-I-TV
         node VN.B@ 0 <> IF dup PAY NSCOPE! THEN
         node VN.C@ 0 <> IF dup PAY NLINEAR! THEN
      endof
      VR-ROW of
         node VN.A@ VREC-I-RV
         node VN.B@ RVK-QUOT = IF dup PAY RVK-QUOT! THEN
         node VN.B@ RVK-INFERRED = IF dup PAY RVK-INFERRED! THEN
         node VN.C@ 0 <> IF dup PAY NSCOPE! THEN
      endof
      VR-PTR of node VN.A@ RECURSE MK-PTR endof
      VR-PUSH of node VN.A@ RECURSE node VN.B@ RECURSE MK-PUSH endof
      VR-QUOT of
         node VN.A@ RECURSE
         node VN.B@ RECURSE
         node VN.C@ RECURSE
         node VN.D@ RECURSE
         MK-QUOT
         dup Q>FACTS node VN.E@ or over Q-FACTS!
         node VN.I@ RECURSE over Q-BLOCK!
      endof
      VR-FORALL of
         node VN.B@ RECURSE
         node VN.C@ RECURSE
         node VN.D@ node VN.A@ RECURSE MK-FORALL-IN
      endof
      VR-BVAR of node VN.A@ MK-BVAR endof
      VR-ATOM of node VREC-I-STR node VN.C@ VREC-I-AK MK-ATOM-K endof
      VR-PARAM of
         node VN.C@ {: argc:n :}
         node VN.D@ {: start:n :}
         PARAM-SCR-N @                              \ reentrant scratch mark (base) on the data stack
         0 BEGIN dup argc < WHILE                   \ data-stack index (RECURSE-safe)
            dup start + cells VNARG + @ RECURSE PARAM-SCR+
            1 +
         REPEAT drop
         node VREC-I-STR node VN.H@ MK-PARAM        \ ( base a u fam -- t )
      endof
      0 swap
   endcase ;

: VREC-PUSH-FIELDS ( n n -- n ) {: row:n id:n :}
   id VREC-INST-RESET
   row
   0 VREC-I !
   BEGIN VREC-I @ id VREC-COUNT@ < WHILE
      id VREC-START@ VREC-I @ + VREC-FIELD@ VREC-INST
      swap MK-PUSH
      VREC-I @ 1 + VREC-I !
   REPEAT ;

\ The names one effect text gives its type variables and binders: 23 letters,
\ then the ordinals from 23. A letter's NMAP slot is its code minus 97, an
\ ordinal's the ordinal plus 3; a slot holds its name's variable, else UNBOUND.
23 constant VAR-LETTERS
32 constant BINDER-DEPTH-MAX   \ binders nested in one signature

\ Name index idx's letter: a..z without f, n and r, which the parser reads as types.
: IDX>LETTER ( n -- n )
   97 +  dup 102 >= IF 1+ THEN  dup 110 >= IF 1+ THEN  dup 114 >= IF 1+ THEN ;
: LETTER>IDX ( n -- n )
   dup 114 > IF 1- THEN  dup 110 > IF 1- THEN  dup 102 > IF 1- THEN  97 - ;
SCRATCH{
variable BIND-DEPTH
create BIND-DOMAINS BINDER-DEPTH-MAX cells allot
variable SIG-LEVEL         \ the level TERM-DEPTH gives the type SIG-TYPE reads,
                           \ less the levels its rows' other entries add
}SCRATCH


\ Slot N's cell, the table doubled to hold it when N is past its end.
: NMAP-SLOT ( n -- ^n ) {: n:n :}
   NMAP-CAP @ {: oc:n :}
   n oc >= IF
      NMAP-P NMAP-CAP n 1 + 1 ARENA-ROWS-ENSURE
      NMAP-P @ oc NMAP-CAP @ ARENA-CELLS-UNBOUND
   THEN
   NMAP-P @ n cells + ;


\ A signature's fresh names, by index: each spelling's address and length.
SCRATCH{
PTR-U8-TABLE-VARIABLE FAM-A-P
PTR-VARIABLE FAM-U-P
variable FAM-CAP
variable FAM-N
variable FAM-I
variable FAM-K
}SCRATCH

: FAM-RESET ( -- )
   0 FAM-N ! ;

: FAM-A-FIELD ( n -- ^^u8 )
   FAM-A-P @ swap ptr-field ;

: FAM-U-FIELD ( n -- ^n )
   cells FAM-U-P @ + ;

: FAM-ENSURE ( n -- ) {: need:n :}
   need FAM-CAP @ <= IF EXIT THEN
   need FAM-CAP @ 2 * max 64 max {: nc:n :}
   FAM-A-P FAM-CAP @ cells nc cells REG-GROW1
   FAM-U-P FAM-CAP @ cells nc cells REG-GROW1
   nc FAM-CAP ! ;

: FAM-A@ ( n -- ^u8 )
   FAM-A-FIELD @ ;

: FAM-IDX>KEY ( n -- n )
   1+ negate ;

: FAM-MATCH? ( str n -- bool ) {: s:str idx:n :}
   idx FAM-A@ idx FAM-U-FIELD @ >str s STR:= ;

: FAM-FIND ( str -- n bool ) {: s:str :}
   0 FAM-I !
   BEGIN FAM-I @ FAM-N @ < WHILE
      s FAM-I @ FAM-MATCH? IF FAM-I @ RES-TRUE EXIT THEN
      FAM-I @ 1 + FAM-I !
   REPEAT
   0 RES-FALSE ;

: FAM-ADD ( str -- n ) {: s:str :}
   FAM-N @ 1 + FAM-ENSURE
   s STR:DATA FAM-N @ FAM-A-FIELD !
   s STR:LEN FAM-N @ FAM-U-FIELD !
   FAM-N @ FAM-IDX>KEY
   FAM-N @ 1 + FAM-N ! ;

: FAM-MARK ( str -- n ) {: s:str :}
   s FAM-FIND IF FAM-IDX>KEY EXIT THEN drop
   s FAM-ADD ;

: DIGIT? {: c :} c 47 > c 58 < and ;

: LOWER? {: c :} c 96 > c 123 < and ;
variable NRES  variable NDI  variable NDH
0 constant SGBAD-SYNTAX-KIND
1 constant SGBAD-UNKNOWN-KIND
2 constant SGBAD-BAREPTR-KIND
3 constant SGBAD-ARITY-KIND
4 constant SGBAD-DEPTH-KIND
\ An output scope or region variable no input supplies.
6 constant SGBAD-UNSUPPLIED-KIND
\ A `|` clause that moves the return stack (RCLAUSE-CHECK).
7 constant SGBAD-RETURN-KIND
\ A binder nested inside BINDER-DEPTH-MAX others (SIG-FORALL-DOMAIN).
8 constant SGBAD-BINDERS-KIND
\ A bare family tail more than one used package makes public.
9 constant SGBAD-AMBIG-KIND
\ A type scheme, `forall`, in a local's annotation: a local holds one type.
10 constant SGBAD-SCHEME-KIND
variable SGBAD
PTR-VARIABLE SGBAD-A
variable SGBAD-U
variable SGBAD-KIND
\ Unsupplied kind: set when the type no input supplies is a `root<x>`.
variable SGBAD-ROOT
variable SGBAD-AR-DECL   \ arity kind: the family's declared arity
variable SGBAD-AR-GOT    \ arity kind: the argument count actually written
PTR-VARIABLE SGBAD-EXP-A \ syntax kind: the word the parser expected there, if one
variable SGBAD-EXP-U
variable SGBAD-USED      \ ambiguous kind: bit i set when using slot i offers the family
variable SGBAD-LOCAL     \ a local's annotation gave the verdict: its token's offset from the colon
0 constant LOCALBAD-SCOPE    \ a local inside a quotation or on a dead path
1 constant LOCALBAD-DASH     \ `--` in a locals group
2 constant LOCALBAD-BAR      \ `|` in a locals group
SCRATCH{
variable UNSAFE
variable RETIRED             \ a permanently retired token was named in a checked body
variable LOCALBAD
variable LOCALBAD-KIND       \ the LOCALBAD-* kind of the rejected local
variable LINLOCBAD           \ a linear-counting value was bound into a {: :} local
variable UNDEFERR
variable UNFIT                \ the effect a record would hold is too deep (ROWS-FIT?)
variable QUALBAD
variable CAPREQ              \ checked code calls or ticks a word it lacks the authority for: ffi-call or an ABI-only row (RF-CAP, E-CAP-TRUSTED)
}SCRATCH
0 constant TORDER-CHECKING
1 constant TORDER-GATE
2 constant TORDER-UNKNOWN
3 constant TORDER-PARENT-GATE
4 constant TORDER-PARENT-UNKNOWN
\ The verifier supplies a prospective ordering answer only for its selected
\ body. The scan depth keeps an independent nested CHECK! out of that scope.
PTR-VARIABLE TORDER-A
variable TORDER-U
variable TORDER-KIND             \ checking, trusted gate, unknown or does-parent ordering
variable TORDER-SCOPE
variable TORDER-USED
variable TORDER-ACTIVE
variable TORDER-UNCERTAIN
variable TORDER-SCAN-UNKNOWN
variable TORDER-DEPTH

: TORDER-SCAN! ( str -- )
   {: s:str :}
   TORDER-SCOPE @ 0= TORDER-DEPTH @ 1 <> or TORDER-USED @ 0 <> or IF EXIT THEN
   s STR:DATA TORDER-A @ = s STR:LEN TORDER-U @ = and 0= IF EXIT THEN
   -1 TORDER-USED !
   TORDER-KIND @ TORDER-ACTIVE ! ;

\ The answer belongs to this owner instance and to the first matching scan
\ inside the action. A different owner cannot interpret its symbol identities.
: WITH-TICK-ORDER ( str n ^u8 [ -- ] -- bool )
   {: s:str order:n owner:^ q :}
   TORDER-A @ TORDER-U @ TORDER-KIND @
   TORDER-SCOPE @ TORDER-USED @ TORDER-ACTIVE @ TORDER-UNCERTAIN @ TORDER-SCAN-UNKNOWN @
   {: olda:^ oldu:n oldorder:n
      oldscope:n oldused:n oldactive:n olduncertain:n oldscan:n :}
   s STR:DATA TORDER-A !  s STR:LEN TORDER-U !
   order TORDER-GATE = order TORDER-PARENT-GATE = or
   owner CHECKER-REG:DECLARATIONS <> and IF
      order TORDER-PARENT-GATE = IF TORDER-PARENT-UNKNOWN ELSE TORDER-UNKNOWN THEN
   ELSE order THEN TORDER-KIND !
   -1 TORDER-SCOPE !  0 TORDER-USED !  TORDER-CHECKING TORDER-ACTIVE !
   0 TORDER-UNCERTAIN !  0 TORDER-SCAN-UNKNOWN !
   q catch {: rc:n :}
   TORDER-UNCERTAIN @ 0 <> {: uncertain:bool :}
   olda TORDER-A !  oldu TORDER-U !  oldorder TORDER-KIND !
   oldscope TORDER-SCOPE !  oldused TORDER-USED !
   oldactive TORDER-ACTIVE !  olduncertain TORDER-UNCERTAIN !
   oldscan TORDER-SCAN-UNKNOWN !
   rc 0 <> IF rc throw THEN
   uncertain ;
\ Declared-effect parametricity seal, set by NP-CHECK after the body: the body
\ specialized a declared quantifier to a sealed nominal or layout family, or
\ unified two declared quantifiers.
SCRATCH{
variable NPBAD               \ non-parametric declared effect detected?
variable NPBAD-KIND          \ 0 = concrete specialization; 1 = alias; 2 = phantom mint; 3 = kind refinement;
                             \ 4 = DATA base; 5 = null; 6 = row alias; 7 = row given fixed cells;
                             \ 8 = row alias through the stale tail a catch left
variable NPBAD-Q1            \ offending quantifier's source letter (char code)
variable NPBAD-Q2            \ aliasing partner's letter (char code); 0 when kind 0
variable NPBAD-TERM          \ resolved sealed-family term (kind 0), for family naming
}SCRATCH

1 constant RF-IMM            \ an unmodeled compile-time immediate (IMMERR)
2 constant RF-UNDEF          \ an undefined word or a retired global (UNDEFERR)
3 constant RF-QUAL           \ a malformed qualified name
4 constant RF-LOCAL          \ a local the load cannot bind, or a group token that names no local (LOCALBAD)
5 constant RF-SIG            \ a signature type that does not parse (SGBAD)
6 constant RF-DEAD           \ code after a terminating control word (DEADERR)
7 constant RF-NP             \ a non-parametric declared effect (NPBAD)
8 constant RF-CAP            \ a TRUSTED-only capability primitive (CAPREQ)
9 constant RF-UNSAFE         \ a trust-boundary word (UNSAFE)
10 constant RF-LINLOCAL      \ a linear value bound to a local (LINLOCBAD)
11 constant RF-REASON        \ a latched reason (MDIAG)
12 constant RF-UNCHECKABLE   \ a token of unknown effect (UNCK)
13 constant RF-MISMATCH      \ a stack row that does not fit (DEXP)
14 constant RF-RETURN        \ a return row that does not fit (RSBAD)
15 constant RF-REJECTED      \ a rejection with no finer name
global
16 constant RF-USHADOW       \ a bare name a used public shadows a global for (E-USING-SHADOW-GLOBAL)
17 constant RF-UAMBIG        \ a bare name two used publics export (E-USING-AMBIGUOUS)
private
18 constant RF-KEYWORD       \ a keyword named where a word is needed (a tick's or postpone's operand)
SCRATCH{
variable REJECTION             \ the RF-* kind the diagnostic names; 0 = none chosen yet
variable CREJECT             \ the RF-* kind the load rejects this token for while compiling; 0 = none
variable CRTGT               \ CREJECT rejects the word this token ticks, not the token
variable RCOMPILE            \ a compile-time rejection holds the diagnostic
variable CUSING              \ the using rejection the walk raised at this token; 0 = none
}SCRATCH

: USING-KIND? ( n -- bool )
   {: k:n :}
   k RF-USHADOW =  k RF-UAMBIG =  or ;

\ Asked when the first failing token ends, or at `;` when none failed: each
\ check raises its flag where it fails, so the flags present are that failure's.
: REJECTION-OF ( -- n )
   DEADERR @ IF RF-DEAD EXIT THEN
   SGBAD @ IF RF-SIG EXIT THEN
   NPBAD @ IF RF-NP EXIT THEN
   CAPREQ @ IF RF-CAP EXIT THEN
   UNSAFE @ IF RF-UNSAFE EXIT THEN
   LINLOCBAD @ IF RF-LINLOCAL EXIT THEN
   LOCALBAD @ IF RF-LOCAL EXIT THEN   \ a group token the checker rejects (LOC-GROUP-REJECT)
   MDIAG @ 0 <> IF RF-REASON EXIT THEN
   UNDEFERR @ IF RF-UNDEF EXIT THEN
   UNCK @ IF RF-UNCHECKABLE EXIT THEN
   DEXP @ 0 <> IF RF-MISMATCH EXIT THEN
   RSBAD @ 0 <> IF RF-RETURN EXIT THEN
   RF-REJECTED ;

\ Every diagnostic field names this rejection.
: REJECTION@ ( -- n )
   REJECTION @ 0 <> IF REJECTION @ EXIT THEN
   REJECTION-OF ;

\ The offset of the text at S in the checked text, -1 when it lies outside.
: CHECKED-OFF ( str -- n )
   {: s:str :}
   s STR:DATA TBASE @ - {: off:n :}
   off 0 <  off s STR:LEN + TBLEN @ >  or IF -1 EXIT THEN
   off ;

\ A rejection raised past the walk pins its own token S as kind KIND over the
\ walk's pin: at its offset in the checked text, else at that text's first byte.
: PIN-REJECTED! ( str n -- )
   {: s:str kind:n :}
   s STR:LEN TOKBUF-ENSURE
   s STR:DATA FAILTK s STR:LEN CCOPY  s STR:LEN FAILTU !
   s CHECKED-OFF {: off:n :}
   off 0 < IF 0 FAILB !  0 FAILE ! ELSE off FAILB !  off s STR:LEN + FAILE ! THEN
   0 FAILIX !  kind REJECTION !  -1 FAILSET !
   CRTGT @ 0=  QDEPTH @ 0=  and PIN-BODY-CALL ! ;

\ A token rejected twice keeps the first: preflight rejects an unmodeled
\ immediate before anything resolves it, so one the checker cannot resolve
\ either is rejected as the immediate.
: CREJECT! ( n -- )
   CREJECT @ 0 <> IF drop EXIT THEN
   CREJECT ! ;

\ A compile-time reason (a construct or match family that resolves nothing, a
\ control-flow word the load cannot compile) names the rejection unless an earlier
\ compile-time rejection holds the diagnostic or rejected this token, whatever reason
\ an earlier check latched.
: MDIAG-COMPILE! ( n -- )
   {: code:n :}
   RCOMPILE @  CREJECT @ 0 <>  or IF EXIT THEN
   code MDIAG !  RF-REASON CREJECT ! ;

: HEXD? {: c :} c DIGIT?  c 96 > c 103 < and or  c 64 > c 71 < and or ;

\ int literal: d+ | -d+ | $h+ | -$h+ (the engine's number tokens)
: ALLDIG? {: s:str :}
   s STR:DATA s STR:LEN {: a u :}
   0 NDI !  0 NDH !
   u 0 > IF a c@ 45 = IF 1 NDI ! THEN THEN
   u NDI @ > IF a NDI @ + c@ 36 = IF NDI @ 1 + NDI !  1 NDH ! THEN THEN
   u NDI @ - 0 > 0= IF 0 NRES ! ELSE -1 NRES !
     NDI @ BEGIN dup u < WHILE
       NDH @ IF dup a + c@ HEXD? 0= IF 0 NRES ! THEN
       ELSE dup a + c@ DIGIT? 0= IF 0 NRES ! THEN THEN
       1 + REPEAT drop THEN
   NRES @ ;

\ Float literal shape -?d*.d+, the engine's; num-parse admits, so overflowed
\ decimals stay claimed.
: FLODIG-CHAR ( n bool u8 -- n bool )
   {: dots:n valid:bool c:u8 :}
   c 46 = IF dots 1 + valid dots 0= and EXIT THEN
   dots valid c 47 > c 58 < and and ;

: FLODIG? ( str -- bool )
   {: s:str :}
   s STR:LEN 2 < IF RES-FALSE EXIT THEN
   0 RES-TRUE s STR:DATA c@ 45 = IF 1 ELSE 0 THEN
   BEGIN dup s STR:LEN < WHILE
      dup >r s STR:DATA swap + c@ FLODIG-CHAR r> 1 +
   REPEAT drop
   swap 1 = and
   s STR:DATA s STR:LEN 1 - + c@ 46 = IF drop RES-FALSE THEN ;

1 constant PE-ACTIVE
2 constant PE-TRUSTED-ONLY       \ prim is a trust boundary: rejected from CHECKED code, TRUSTED: only
4 constant PE-FIXED-ABI
32 constant PE-TOP-ONLY           \ prim types a top-level keyword: a body token never takes the row

\ While set, every type var the signature parser mints is TVK-RAW, so raw
\ dictionary storage does not publish an unrestricted polymorphic effect.
variable SIG-RAW-MODE   0 SIG-RAW-MODE !
: SIG-RAW-DEFINER! ( bool -- ) SIG-RAW-MODE ! ;

\ While true, a signature's output sides may end in fact words.
variable SIG-STATES-FACTS   0 SIG-STATES-FACTS !

\ While set, the signature parser reads facts text, `( EFFECT ) TAGS`, never a
\ source signature.
variable SIG-FACTS-MODE   0 SIG-FACTS-MODE !
: SIG-FACTS! ( bool -- ) SIG-FACTS-MODE ! ;

\ While set, the signature parser reads a cast's signature, whose own rule
\ restricts the variables its pointers' records hold.
variable SIG-CAST-MODE   0 SIG-CAST-MODE !
: SIG-CAST! ( bool -- ) SIG-CAST-MODE ! ;

\ While set, a qualified type names the package its qualifier spells, never a
\ part of the open package.
variable SIG-EXACT-MODE   0 SIG-EXACT-MODE !
variable SIG-CTL   \ the control word, XFER-PACK form, the last facts text's tags gave
variable SIG-NONZERO   \ the NORET.NONZERO masks, NONZERO-PACK form, the last facts text's tags gave
variable SIG-PE     \ the PE-TRUSTED-ONLY and PE-TOP-ONLY bits the last facts text's tags gave
variable SIG-PARSES   -1 SIG-PARSES !   \ the parses count the last facts text's tags gave, -1 for none
\ Its terminators inside the last facts text, blank-separated, 0 0 for none.
PTR-VARIABLE SIG-PARSES-A   variable SIG-PARSES-U
variable SIG-TAGS-ONLY   \ whether the last facts text was tags alone, with no effect
\ The created words' facts text inside the last facts text, 0 0 for none. A
\ caller parses that span itself, after building the first text's effect.
PTR-VARIABLE SIG-CREATES-A   variable SIG-CREATES-U
\ A primitive's next row inside the last facts text, after `overload`, 0 0 for
\ none; parsed the same way.
PTR-VARIABLE SIG-OVERLOAD-A   variable SIG-OVERLOAD-U

SCRATCH{
PTR-VARIABLE SB variable SL variable SI PTR-VARIABLE SS
}SCRATCH

\ The NMAP slot a type-variable token names, -1 for none: a lowercase letter
\ other than f, n and r, or, in facts text only, an ordinal from 23. Ordinals
\ run densely from 23, so one at or past the text's length plus 23 names none.
: SIG-VAR-SLOT ( str -- n )
   {: s:str :}
   s STR:LEN 1 = IF
      s STR:DATA c@ dup LOWER? over 102 <> and over 110 <> and over 114 <> and
      IF 97 - ELSE drop -1 THEN EXIT
   THEN
   SIG-FACTS-MODE @ 0= s STR:LEN 0 = or IF -1 EXIT THEN
   s STR:DATA c@ 48 = IF -1 EXIT THEN
   \ The value stops growing at SL plus 23, so no digit run overflows.
   0 0 BEGIN over SL @ 23 + < over s STR:LEN < and WHILE
      s STR:DATA over + c@ dup DIGIT? 0= IF drop 2drop -1 EXIT THEN
      48 - rot 10 * + swap 1 +
   REPEAT drop
   dup 23 < over SL @ 23 + >= or IF drop -1 EXIT THEN
   3 + ;

\ One locals group only: a second `{: i :}` group mis-reads the slot in the
\ standalone, collapsing every var to one.
: SLOT>VAR ( n -- n )
   {: slot:n :}
   slot NMAP-SLOT
   dup @ UNBOUND = IF FRESH  slot 26 < IF slot 97 + over TVS! THEN  over ! THEN
   @ dup UNBOUND < IF
      BIND-DEPTH @ + 1 + dup BIND-DEPTH @ swap - 1- cells BIND-DOMAINS + @
      MK-BVAR-DOMAIN EXIT THEN
   SIG-RAW-MODE @ IF dup TVK-RAW! THEN MK-VAR ;

: VAR-OF ( n -- n ) 97 - SLOT>VAR ;

\ Concrete width types get distinct con codes; n stays the generic int (con 1),
\ which the unifier lets subsume any int-family code. r (3) is float.
: CON-OF ( str -- n ) CT-FIND ;   \ multi-char name -> con code, or 0
: SGBAD-CLEAR ( -- )
   -1 SGBAD-AR-DECL !
   -1 SGBAD-AR-GOT !
   0 SGBAD !
   NULL-PTR SGBAD-A !
   0 SGBAD-U !
   NULL-PTR SGBAD-EXP-A !
   0 SGBAD-EXP-U !
   0 SGBAD-USED !
   0 SGBAD-LOCAL !
   SGBAD-SYNTAX-KIND SGBAD-KIND ! ;

: SGBAD-SET ( str n -- ) {: s:str kind :}
   SGBAD @ IF exit THEN
   -1 SGBAD !
   s STR:DATA SGBAD-A !
   s STR:LEN SGBAD-U !
   kind SGBAD-KIND ! ;

: SGBAD-SYNTAX! ( str -- )
   SGBAD-SYNTAX-KIND SGBAD-SET ;
\ Rejects token S unless it is ES, the word the parser expects there.
: SIG-EXPECTED ( str str -- ) {: s:str es:str :}
   s es STR:= IF EXIT THEN
   SGBAD @ IF EXIT THEN
   es STR:DATA SGBAD-EXP-A !  es STR:LEN SGBAD-EXP-U !
   s SGBAD-SYNTAX! ;
: SGBAD-UNSUPPLIED! ( str -- )
   SGBAD-UNSUPPLIED-KIND SGBAD-SET ;
: SGBAD-UNSUPPLIED? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-UNSUPPLIED-KIND = and ;
: SGBAD-RETURN! ( str -- )
   SGBAD-RETURN-KIND SGBAD-SET ;
: SGBAD-RETURN? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-RETURN-KIND = and ;

: SGBAD-UNKNOWN! ( str -- )
   SGBAD-UNKNOWN-KIND SGBAD-SET ;

: SGBAD-UNKNOWN? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-UNKNOWN-KIND = and ;
: SGBAD-SCHEME! ( str -- )
   SGBAD-SCHEME-KIND SGBAD-SET ;
: SGBAD-SCHEME? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-SCHEME-KIND = and ;
: SGBAD-AMBIG! ( str n -- ) {: s:str used:n :}
   SGBAD @ 0= IF used SGBAD-USED ! THEN
   s SGBAD-AMBIG-KIND SGBAD-SET ;
: SGBAD-AMBIG? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-AMBIG-KIND = and ;
: SGBAD-BAREPTR! ( str -- )
   SGBAD-BAREPTR-KIND SGBAD-SET ;
: SGBAD-BAREPTR? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-BAREPTR-KIND = and ;
: SGBAD-ARITY! ( str n n -- )  \ family applied to the wrong number of args
   {: s:str decl:n got:n :}     \ first-wins: latch the counts with the token
   SGBAD @ 0= IF decl SGBAD-AR-DECL !  got SGBAD-AR-GOT ! THEN
   s SGBAD-ARITY-KIND SGBAD-SET ;
: SGBAD-ARITY? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-ARITY-KIND = and ;
: SGBAD-DEPTH? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-DEPTH-KIND = and ;
: SGBAD-BINDERS? ( -- bool )
   SGBAD @ SGBAD-KIND @ SGBAD-BINDERS-KIND = and ;
: SGBAD-SIZE? ( -- bool )
   SGBAD-DEPTH? SGBAD-BINDERS? or ;

\ A quiet signature can contain a nominal type whose declaration an earlier
\ reached producer may have made. Keep that status apart from SGBAD: the parser
\ still checks the rest of the grammar, and any real syntax error wins.
SCRATCH{
variable SIG-UNRES
PTR-VARIABLE SIG-UNRES-A
variable SIG-UNRES-U
}SCRATCH
global
7203 constant E-CHECKER-RECORD-UNRESOLVED
private
: SIG-UNRES-CLEAR ( -- )
   0 SIG-UNRES !  NULL-PTR SIG-UNRES-A !  0 SIG-UNRES-U ! ;
: SIG-UNRES! ( str -- ) {: s:str :}
   SIG-UNRES @ IF EXIT THEN
   -1 SIG-UNRES !  s STR:DATA SIG-UNRES-A !  s STR:LEN SIG-UNRES-U ! ;

\ The source verifier consumes a quiet unresolved-type outcome through this
\ operation. The latch stays private to the checker, including on a cold boot
\ whose sealed prefix has no external rows for its storage cells.
: CHECKER-SIG-UNRES-TAKE ( -- str bool )
   SIG-UNRES-A @ SIG-UNRES-U @ >str SIG-UNRES @ 0= 0=
   SIG-UNRES-CLEAR ;

\ Installed by the nominal resolver once its package and grammar rules exist.
\ A pre-install parse retains the ordinary unknown-type rejection.
defer TYPE-MAY-ARRIVE-XT ( str -- bool nominal )

: BAD-SIG-TYPE ( str -- n )
   SGBAD-UNKNOWN!
   1 MK-CON ;
: SIG-PREFIX? ( str str -- bool ) {: s:str p:str :}
   s STR:LEN p STR:LEN < IF RES-FALSE EXIT THEN
   s STR:DATA p STR:LEN >str p STR:= ;
: ATOM-TOK? ( str -- bool ) {: s:str :}
   s s" space-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" extent-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" mask-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" block-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" geom-" SIG-PREFIX? IF RES-TRUE EXIT THEN    \ blocked 2-D shared / micro-tile geometry
   s s" parity-" SIG-PREFIX? IF RES-TRUE EXIT THEN   \ pipeline double-buffer parity
   s s" align-" SIG-PREFIX? ;
: FRESH-ATOM-TOK? ( str -- bool ) {: s:str :}
   s s" fresh-region-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" fresh-extent-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" fresh-gen-" SIG-PREFIX? IF RES-TRUE EXIT THEN
   s s" fresh-mask-" SIG-PREFIX? ;
: XT-TOK? ( str -- bool ) s" xt" STR:= ;   \ a ticked engine primitive's token
\ Facts text writes a fresh atom with its ordinal, `fresh-region-b-a`.
: FRESH-ORD? ( str -- bool ) {: s:str :}
   s STR:LEN 9 < IF RES-FALSE EXIT THEN
   s STR:DATA s STR:LEN + 2 - c@ 45 =  s STR:DATA s STR:LEN + 1 - c@ LOWER?  and ;

\ In facts text the whole token keys the atom, so one ordinal read twice is one
\ identity and two ordinals of one name are two.
: FRESH-ATOM>TYPE ( str -- n ) {: s:str :}
   s FAM-MARK FAM-K !
   SIG-FACTS-MODE @ 0= IF s STR:DATA 6 + s STR:LEN 6 - >str FAM-K @ MK-ATOM-K EXIT THEN
   s FRESH-ORD? 0= IF s SGBAD-SYNTAX!  s STR:DATA 6 + s STR:LEN 6 - >str FAM-K @ MK-ATOM-K EXIT THEN
   s STR:DATA 6 + s STR:LEN 8 - >str FAM-K @ MK-ATOM-K ;
\ The package a signature parse resolves bare family tails in: the checked
\ definition's package, or the one SIGSCOPE! names.
variable SIGSCOPE-ON   0 SIGSCOPE-ON !
PTR-VARIABLE SIGSCOPE-P
variable SIGSCOPE-U
: SIGSCOPE! ( str -- ) {: s:str :}
   s STR:DATA SIGSCOPE-P !  s STR:LEN SIGSCOPE-U !  -1 SIGSCOPE-ON ! ;
: SIGSCOPE-OFF ( -- ) 0 SIGSCOPE-ON ! ;
: SIG-SCOPE$ ( -- str )
   SIGSCOPE-ON @ IF SIGSCOPE-P @ SIGSCOPE-U @ >str ELSE CHECKER-AUTH-PACKAGE$ THEN ;

: SIG-FAM? ( str -- n bool ) {: s:str :}
   SIG-SCOPE$ s TFAM-RESOLVE* ;
: TYPE-VAR-TOK? ( str -- bool ) {: s:str :}
   s STR:LEN 1 = IF s STR:DATA c@ LOWER? EXIT THEN
   RES-FALSE ;
: TOK-TYPE ( str -- n )
   {: s:str :}
   s STR:DATA c@ {: c:n :}
   SIG-FACTS-MODE @ 0 <> s STR:LEN 1 > and c 39 = and IF s STR:DATA 1 + s STR:LEN 1 - >str MK-ATOM EXIT THEN   \ facts text's `'NAME` atom
   s STR:LEN 1 = c 110 = and IF 1 MK-CON ELSE          \ 'n' -> generic int (con 1)
   s STR:LEN 1 = c 102 = and IF CC-BOOL MK-CON ELSE     \ 'f' -> bool (a comparison result is a flag, not an int)
   s STR:LEN 1 = c 114 = and IF 3 MK-CON ELSE          \ 'r' -> real/float (con 3)
   s CON-OF dup 0 <> IF MK-CON ELSE drop     \ i64/u8/u32/cell/char/str/addr/bool
   s FRESH-ATOM-TOK? IF s FRESH-ATOM>TYPE ELSE
   s ATOM-TOK? IF s MK-ATOM ELSE
   s XT-TOK? IF OPAQUE-XT ELSE
   s SIG-VAR-SLOT dup 0 >= IF SLOT>VAR ELSE drop
   s BAD-SIG-TYPE THEN THEN THEN THEN THEN THEN THEN THEN ;

\ Typed local annotations (LOCAL-TYPE, below SIG-TYPE) share the signature type
\ grammar.

SCRATCH{
PTR-VARIABLE PKA  variable PKU                        \ one-token push-back
}SCRATCH
variable PKHAVE

: SB@ ( -- ^u8 )
   SB @ ;

: SB! ( ^u8 -- )
   SB ! ;

: SS@ ( -- ^u8 )
   SS @ ;

: SS! ( ^u8 -- )
   SS ! ;

: PKA@ ( -- ^u8 )
   PKA @ ;

: PKA! ( ^u8 -- )
   PKA ! ;

: PK! ( str -- ) {: s:str :}
   s STR:LEN PKU !
   s STR:DATA PKA!
   -1 PKHAVE ! ;

: PKRESET ( -- )
   0 PKHAVE ! ;
\ A blank, a byte at or below 32, ends a signature token;
\ `<` `>` `,` `[` `]` are tokens alone, so `span<a,b>` needs no spaces.
: SIG-DELIM-CHAR? ( n -- bool ) {: c:n :}
   c 60 = IF RES-TRUE EXIT THEN
   c 62 = IF RES-TRUE EXIT THEN
   c 44 = IF RES-TRUE EXIT THEN
   c 91 = IF RES-TRUE EXIT THEN
   c 93 = ;
\ Each reads the byte at SI only when SI is inside SL: `and` evaluates both
\ operands, so a bound test beside the read would read past a signature that
\ ends where its mapping does.
: SIG-SPACE? ( -- bool )
   SI @ SL @ >= IF RES-FALSE EXIT THEN
   SB@ SI @ + c@ 32 <= ;
: SIG-INK? ( -- bool )
   SI @ SL @ >= IF RES-FALSE EXIT THEN
   SB@ SI @ + c@ dup 32 > swap SIG-DELIM-CHAR? 0= and ;
\ Empty at the text's end, its data just past the last byte; a token PK!
\ pushed back comes first.
: NEXT-SIG-TOK ( -- str )
   PKHAVE @ IF 0 PKHAVE ! PKA@ PKU @ >str EXIT THEN
   BEGIN SIG-SPACE? WHILE SI @ 1 + SI ! REPEAT
   SI @ SL @ < 0= IF SB@ SL @ + 0 >str EXIT THEN
   SB@ SI @ + SS!
   SB@ SI @ + c@ SIG-DELIM-CHAR? IF SI @ 1 + SI ! SS@ 1 >str EXIT THEN
   BEGIN SIG-INK? WHILE SI @ 1 + SI ! REPEAT
   SS@ SB@ SI @ + SS@ - >str ;

\ A malformed contract must reject, never parse as some other effect.
: EXPECT-SIG ( str -- ) {: es:str :}
   NEXT-SIG-TOK es SIG-EXPECTED ;

: UPPER? ( n -- bool ) {: c:n :} c 64 > c 91 < and ;
: ROW-LEAD? ( str -- bool ) {: s:str :}
   s STR:LEN 1 <> IF RES-FALSE EXIT THEN
   s STR:DATA c@ UPPER? ;
: DELIM? ( str -- bool )                       \ stack terminator
   {: s:str :}
   s STR:LEN 0 = IF RES-TRUE EXIT THEN
   s s" --" STR:= IF RES-TRUE EXIT THEN
   s s" ]"  STR:= IF RES-TRUE EXIT THEN
   s s" |"  STR:= ;

\ The token `ptr` names no type: a pointer is `^T` (SIG-CARET?) and `ptr<...>` is
\ the family. SIG-TYPE rejects it as an unknown type even where a family of that
\ tail resolves, and FAMILY-RESERVED? keeps it from naming a family.
: SIG-PTR-TOK? ( str -- bool )
   s" ptr" STR:= ;

\ `^T` is a pointer to T, `^` joined to T's first byte. The lexer splits `^` from
\ a `[` after it, so a `^` token alone has a pointee only when the source byte
\ after it is `[`; a blank, another split character or the text's end after it
\ leaves the pointer bare (SIG-CARET-BARE?).
: SIG-CARET? ( str -- bool ) {: s:str :}
   s STR:LEN 1 < IF RES-FALSE EXIT THEN
   s STR:DATA c@ 94 = ;
: SIG-CARET-BARE? ( str -- bool ) {: s:str :}
   s STR:LEN 1 <> IF RES-FALSE EXIT THEN
   s STR:DATA NULL-PTR - SB@ NULL-PTR - - 1 + SL @ < 0= IF RES-TRUE EXIT THEN
   s STR:DATA 1 + c@ 91 <> ;
\ The pointee's first token of a `^` token SIG-CARET-BARE? passes: the rest of
\ the token, else the `[` the lexer split from it.
: SIG-CARET-POINTEE ( str -- str ) {: s:str :}
   s STR:LEN 1 = IF NEXT-SIG-TOK EXIT THEN
   s STR:DATA 1 + s STR:LEN 1 - >str ;

: SIG-NEST ( n n -- n ) {: depth:n c:n :}
   c 60 = c 91 = or IF depth 1 + EXIT THEN
   c 62 = c 93 = or IF depth 1 - EXIT THEN
   depth ;
: CHECKER-TYPE-SPAN-STEP ( n str -- n bool ) {: depth:n s:str :}
   depth s STR:LEN 0 ?do s STR:DATA i + c@ SIG-NEST loop {: after:n :}
   after 0 > IF after RES-FALSE EXIT THEN
   after s s" ^" STR:= 0= ;
\ No type spelling holds `;` or `;]`, so a body's `[type]` span ends before
\ one, never past the end of its definition or quotation.
: TYPE-SPAN-END? ( str -- bool ) {: s:str :}
   s s" ;" STR:=  s s" ;]" STR:=  or ;
: CHECKER-TYPE-SPAN-BREAK? ( str -- bool ) {: s:str :}
   RES-FALSE s STR:LEN 0 ?do s STR:DATA i + c@ 10 = or loop ;

\ An effect spells a type exactly as declared, so `CELL` and `PTR` are types
\ beside `cell`. A name holding `(` (40), `"` (34) or `\` (92) is
\ rejected wherever that byte sits: where source names the type again, check.f's
\ lexer can read such a token as a comment or string opener. A name beginning
\ with `^` (94) is rejected: an effect reads it as a pointer (SIG-CARET?).
: TYPE-BAD-BYTE? ( n -- bool ) {: c:n :}
   c SIG-DELIM-CHAR? IF RES-TRUE EXIT THEN
   c 41 = IF RES-TRUE EXIT THEN
   c 40 = IF RES-TRUE EXIT THEN
   c 34 = IF RES-TRUE EXIT THEN
   c 92 = ;
: TYPE-BAD-CHAR? ( str -- bool ) {: s:str :}
   s STR:LEN 0 > IF s STR:DATA c@ 94 = IF RES-TRUE EXIT THEN THEN
   0 begin dup s STR:LEN < while
      s STR:DATA over + c@ TYPE-BAD-BYTE? IF drop RES-TRUE EXIT THEN
      1+
   repeat drop RES-FALSE ;

: TYPE-RESERVED? ( str -- bool ) {: s:str :}
   s DELIM? IF RES-TRUE EXIT THEN
   s s" [" STR:= IF RES-TRUE EXIT THEN
   s ROW-LEAD? IF RES-TRUE EXIT THEN
   s STATED-FLAG 0 <> IF RES-TRUE EXIT THEN
   s VREC-FIND IF drop RES-TRUE EXIT THEN drop
   s s" field" STR:= IF RES-TRUE EXIT THEN
   s CT-FIND 0 <> IF RES-TRUE EXIT THEN
   s TFAM-CLAIMED?-XT IF RES-TRUE EXIT THEN
   s ATOM-TOK? IF RES-TRUE EXIT THEN
   s XT-TOK? IF RES-TRUE EXIT THEN
   s FRESH-ATOM-TOK? IF RES-TRUE EXIT THEN
   s TYPE-VAR-TOK? IF RES-TRUE EXIT THEN
   s TYPE-BAD-CHAR? ;

\ Writes the record of a DEFLINEAR name a that names a type already or a
\ reserved name, through its help; the caller ends it.
: CHECKER-LINEAR-TAKEN ( str -- ) {: s:str :}
   s" E-BAD-DECLARATION" REJECTION:OPEN
   s" `DEFLINEAR " REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` names a type that already exists or a reserved name" REJECTION:EMIT-STR
   s REJECTION:AT  s" already a type or reserved" REJECTION:EMIT-STR
   s" rule" REJECTION:NOTE
   s" a type's name is no type, type variable, atom or `field`, and holds none of "
   REJECTION:EMIT-STR
   S\" `<`, `>`, `,`, `[`, `]`, `(`, `)`, `\q` or `\\`" REJECTION:EMIT-STR
   REJECTION:HELP  s" give the linear type a name no other type has" REJECTION:EMIT-STR ;

: CT-ADD-LINEAR ( str str -- ) {: s:str ps:str :}
   s TYPE-RESERVED? IF s CHECKER-LINEAR-TAKEN  EXIT-STATUS:REJECTED REJECTION:STOP THEN
   s ps CT-LINEAR-SET ;

\ A linear type's type entry text, the form CHECK:HEAD$ states.
private
PTR-VARIABLE LINEAR-TEXT-P        \ the head and the package, grown on demand
SCRATCH-VARIABLE LINEAR-TEXT-CAP  \ LINEAR-TEXT-P's room, in cells
: LINEAR-TEXT ( -- ^u8 ) LINEAR-TEXT-P @ ;
: TEXT+ ( str n -- ) {: s:str at:n :}
   s STR:LEN 0 ?do s STR:DATA i + c@ LINEAR-TEXT at + i + c! loop ;
: TYPE-END ( -- n ) CTN @ ;
: LINEAR? ( n -- bool ) CT-LINEAR? ;
: TYPE-NAME$ ( n -- str ) CT-NAME$ ;

\ Linear type code's entry text, in a buffer the next call reuses.
: LINEAR-TEXT$ ( n -- str )
   CT-PKG$ {: p:str :}
   p STR:LEN 0= IF s" -" ELSE p THEN {: s:str :}
   HEAD$ {: h:str :}
   h STR:LEN s STR:LEN + {: u:n :}
   LINEAR-TEXT-P LINEAR-TEXT-CAP  u CELL / 1 +  1 ARENA-ROWS-ENSURE
   h 0 TEXT+  s h STR:LEN TEXT+
   LINEAR-TEXT u >str ;

\ SIG-QUOT-XT needs PSTACK, defined below SIG-TYPE, so it is bound just after
\ PSTACK; nothing reaches it before then.
defer SIG-QUOT-XT ( -- n nominal )
defer SIG-BINDER-BODY-XT ( -- n nominal )
defer SIG-TYPE-XT ( str -- n nominal )

: SIG-PARENT-NAME? ( str n -- bool )
   {: s:str bound:n :}
   s SIG-VAR-SLOT {: slot:n :}
   slot 0 >= slot bound <> and ;


: SIG-PARENT-ROOT ( str n -- n )
   {: s:str bound:n :}
   s bound SIG-PARENT-NAME? 0= IF s SGBAD-SYNTAX! 0 EXIT THEN
   s SIG-VAR-SLOT SLOT>VAR {: parent:n :}
   parent TAG T-VAR = IF
      parent PAY TVK@ dup ANY-KIND? swap TVK-SCOPE = or 0= IF s SGBAD-SYNTAX! THEN
      parent PAY TVK-SCOPE!
   ELSE
      parent TAG T-BVAR <> IF s SGBAD-SYNTAX! THEN
      parent B>DOMAIN BIND-SCOPE <> IF s SGBAD-SYNTAX! THEN
   THEN
   parent ;

: SIG-INSIDE-ROOTS ( n -- n n ) {: bound:n :}
   NEXT-SIG-TOK dup s" [" STR:= IF
      drop NEXT-SIG-TOK bound SIG-PARENT-ROOT {: parent:n :}
      s" ," EXPECT-SIG
      NEXT-SIG-TOK SIG-TYPE-XT {: second:n :}
      s" ]" EXPECT-SIG
      parent second EXIT
   THEN
   bound SIG-PARENT-ROOT 0 ;

\ A nesting limit ends the signature text where it is passed: nothing nested
\ deeper is read, built or walked, and no later token latches a rejection.
: SIG-STOP ( -- )
   SL @ SI !  PKRESET ;

\ The binder's name shadows only its NMAP slot. Row names inside the
\ quotation still share their surrounding R/S/U map.
: SIG-FORALL-DOMAIN ( n -- n ) {: domain:n :}
   NEXT-SIG-TOK dup s" <" STR:= 0= IF s" <" SIG-EXPECTED 1 MK-CON EXIT THEN drop
   NEXT-SIG-TOK {: name:str :}
   name SIG-VAR-SLOT {: bound:n :}
   bound 0 < IF name SGBAD-SYNTAX! 1 MK-CON EXIT THEN
   BIND-DEPTH @ BINDER-DEPTH-MAX >= IF
      name SGBAD-BINDERS-KIND SGBAD-SET  SIG-STOP  1 MK-CON EXIT
   THEN
   NEXT-SIG-TOK dup s" inside" STR:= IF
      domain BIND-SCOPE <> IF SGBAD-SYNTAX! 1 MK-CON EXIT THEN
      drop bound SIG-INSIDE-ROOTS
   ELSE PK! 0 0 THEN {: parent:n second:n :}
   bound NMAP-SLOT @ {: saved:n :}
   BIND-DEPTH @ negate 2 - bound NMAP-SLOT !
   domain BIND-DEPTH @ cells BIND-DOMAINS + !
   BIND-DEPTH @ 1 + BIND-DEPTH !
   s" ," EXPECT-SIG
   SIG-BINDER-BODY-XT {: body:n :}
   body TAG T-QUOT <> body TAG T-FORALL <> and IF name SGBAD-SYNTAX! THEN
   s" >" EXPECT-SIG
   BIND-DEPTH @ 1 - BIND-DEPTH !
   \ The body may have grown NMAP, so the slot is looked up again.
   saved bound NMAP-SLOT !
   parent 0= IF 0 0 domain body MK-FORALL-IN ELSE
      parent second BIND-CHILD body MK-FORALL-IN THEN ;
: SIG-FORALL ( -- n ) BIND-SCOPE SIG-FORALL-DOMAIN ;
: SIG-FORALL-REGION ( -- n ) BIND-REGION SIG-FORALL-DOMAIN ;

\ `redx<E>` is ill-formed when E is a whole `extprod<..>`, because summing the
\ free factor of a folded row is the cross-sequence leak.
: EXT-REDX-BAD-ARG? ( n -- bool ) {: t:n :}
   t T-RES {: r:n :}
   r TAG T-PARAM <> IF RES-FALSE EXIT THEN         \ var/con: not a concrete extent
   r PARAM>FAM  EXT-PROD-FAM @ =  EXT-PROD-FAM @ 0 <>  and ;

: SIG-END-PARAM {: base:n s:str fam:n :}
   PARAM-SCR-N @ base - {: got:n :}
   got fam TFAM-ARITY* <> IF s fam TFAM-ARITY* got SGBAD-ARITY! THEN
   got fam TFAM-ARITY* = IF
      got 0 ?do
         fam i TFAM-SCOPE-SLOT-XT IF
            base i + cells PARAM-SCR + @ T-RES {: scope:n :}
            scope ISVAR IF
               scope PAY TVK@ dup ANY-KIND? swap TVK-SCOPE = or IF
                  scope PAY TVK-SCOPE!
               ELSE s SGBAD-SYNTAX! THEN
            ELSE scope TAG T-BVAR <> IF s SGBAD-SYNTAX! ELSE
               scope B>DOMAIN BIND-SCOPE <> IF s SGBAD-SYNTAX! THEN
            THEN THEN
         THEN
         fam i TFAM-REGION-SLOT-XT IF
            base i + cells PARAM-SCR + @ T-RES {: region:n :}
            region ISVAR IF
               region PAY TVK@ dup ANY-KIND? swap TVK-REGION = or IF
                  region PAY TVK-REGION!
               ELSE s SGBAD-SYNTAX! THEN
            ELSE region TAG T-BVAR = IF
               region B>DOMAIN BIND-REGION <> IF s SGBAD-SYNTAX! THEN
            ELSE fam C2-ROOT-FAM @ = IF s SGBAD-SYNTAX!
            ELSE region ROOT-REGION? region FRESH-REGION-TEMPLATE? or 0= IF
               s SGBAD-SYNTAX! THEN
            THEN THEN THEN
         THEN
      loop
   THEN
   fam EXT-REDX-FAM @ =  EXT-REDX-FAM @ 0 <> and  got 1 = and IF
      base cells PARAM-SCR + @ EXT-REDX-BAD-ARG? IF s SGBAD-SYNTAX! THEN
   THEN
   base s fam MK-PARAM ;

\ `base` marks the shared scratch depth on entry, so a nested family's MK-PARAM
\ rewinds to its own base and leaves the parent's pushed args intact. A `ptr`
\ without `<` must always reach the unknown-type rejection below, even when `ptr`
\ is a live family: only `family<...>` takes the family branch.
: SIG-TYPE-ONE ( str -- n ) {: s:str :}
   s STR:LEN 0= IF s SGBAD-SYNTAX! 1 MK-CON EXIT THEN
   s SIG-CARET? IF
      s SIG-CARET-BARE? IF s SGBAD-BAREPTR! 1 MK-CON EXIT THEN
      s SIG-CARET-POINTEE SIG-TYPE-XT MK-PTR EXIT
   THEN
   s s" [" STR:= IF SIG-QUOT-XT EXIT THEN
   s s" forall" STR:= IF SIG-FORALL EXIT THEN
   s s" forall-region" STR:= IF SIG-FORALL-REGION EXIT THEN
   s SIG-FAM? IF {: fam:n :}
      NEXT-SIG-TOK dup s" <" STR:= IF
         drop PARAM-SCR-N @ {: base:n :}
         BEGIN
            NEXT-SIG-TOK dup s" >" STR:= IF drop base s fam SIG-END-PARAM EXIT THEN
            dup DELIM? IF SGBAD-SYNTAX! base s fam MK-PARAM EXIT THEN
            SIG-TYPE-XT
            PARAM-SCR+
            NEXT-SIG-TOK dup s" ," STR:= IF drop ELSE
            dup s" >" STR:= IF drop base s fam SIG-END-PARAM EXIT ELSE
               SGBAD-SYNTAX! base s fam MK-PARAM EXIT
            THEN THEN
         AGAIN
      ELSE
         PK!
         s SIG-PTR-TOK? 0= IF
            PARAM-SCR-N @ s fam SIG-END-PARAM EXIT
         THEN
      THEN
   ELSE drop THEN
   s SIG-PTR-TOK? IF
      s BAD-SIG-TYPE
   ELSE
      s TOK-TYPE {: term:n :}
      SGBAD-UNKNOWN? SGBAD-A @ s STR:DATA = and SGBAD-U @ s STR:LEN = and
      IF s TYPE-MAY-ARRIVE-XT ELSE RES-FALSE THEN
      IF
         SGBAD-CLEAR  s SIG-UNRES!
         NEXT-SIG-TOK dup s" <" STR:= IF
            drop
            BEGIN
               NEXT-SIG-TOK dup s" >" STR:= IF drop term EXIT THEN
               dup STR:LEN 0= IF drop s SGBAD-SYNTAX! term EXIT THEN
               dup DELIM? IF drop s SGBAD-SYNTAX! term EXIT THEN
               dup s" --" STR:= IF drop s SGBAD-SYNTAX! term EXIT THEN
               SIG-TYPE-XT drop
               NEXT-SIG-TOK dup s" >" STR:= IF drop term EXIT THEN
               dup s" ," STR:= IF drop ELSE SGBAD-SYNTAX! term EXIT THEN
            AGAIN
         ELSE PK! THEN
      THEN
      term
   THEN ;

\ A type opened past EFFECT-DEPTH-MAX levels stops the text, so no deeper term
\ reaches the walkers; a row's earlier entries are bounded once the row is
\ built.
: SIG-TYPE ( str -- n ) {: s:str :}
   SIG-LEVEL @ EFFECT-DEPTH-MAX >= IF
      s SGBAD-DEPTH-KIND SGBAD-SET  SIG-STOP  1 MK-CON EXIT
   THEN
   SIG-LEVEL @ 1 + SIG-LEVEL !
   s SIG-TYPE-ONE
   SIG-LEVEL @ 1 - SIG-LEVEL ! ;

: SIG-BINDER-BODY ( -- n ) NEXT-SIG-TOK SIG-TYPE ;
: SIG-BINDER-BODY-INSTALL ( -- )
   [: SIG-BINDER-BODY ;] is SIG-BINDER-BODY-XT
   [: SIG-TYPE ;] is SIG-TYPE-XT ;
SIG-BINDER-BODY-INSTALL

\ ---- typed local annotations -------------------------------------------------
\ An unusable local annotation, its verdict set: fail fast so the pinned token
\ is the annotation itself, not ':}'.
: LOC-ANN-FAILS ( -- n )
   1 MK-CON  0 OK !  -1 FAILSET ! ;
: BAD-LOC-ANN ( str -- n )
   SGBAD-UNKNOWN! LOC-ANN-FAILS ;

\ A text's one type and whether nothing follows it, read against NMAP and the
\ family registry as they stand, so it names the definition's type variables.
: TYPE-SPAN-READ ( str -- n bool ) {: s:str :}
   SB@ SL @ SI @ SS@ PKA@ PKU @ PKHAVE @
   {: sb:^ sl:n si:n ss:^ pka:^ pku:n pkh:n :}
   s STR:DATA SB!  s STR:LEN SL !  0 SI !  PKRESET
   NEXT-SIG-TOK SIG-TYPE
   NEXT-SIG-TOK STR:LEN 0=
   sb SB!  sl SL !  si SI !  ss SS!
   pka PKA!  pku PKU !  pkh PKHAVE ! ;

\ The term the local's row cell will hold: a layout the row EXPANDS is recorded
\ as its TOP hidden term — the tag — so the group bind validates the captured
\ bundle and records its full cell count.
: LOC-ANN-TERM ( n -- n ) {: t:n :}
   t T-RES {: rt:n :}
   rt LAYOUT-PARAM? 0= IF rt EXIT THEN
   rt LAYOUT-WIDTH-OPEN? IF rt EXIT THEN
   rt T-WIDTH {: w:n :}
   rt w 1 - MK-HIDDEN ;

\ A bare `^`, which SIG-TYPE rejects, is read first: its pointee is STORED, and
\ a one-cell use of it (`p @`) makes it one cell.
: LOCAL-TYPE ( str -- n )
   {: s:str :}
   s s" ^" STR:= IF FRESH dup TVK-STORED! MK-VAR MK-PTR EXIT THEN
   s STR:LEN 0= IF s STR:DATA 0 >str SGBAD-SYNTAX! LOC-ANN-FAILS EXIT THEN
   SGBAD @ {: sg0:n :}        \ only a NEW verdict is this annotation's: a signature
                              \ that already failed keeps its own diagnostic
   s TYPE-SPAN-READ
   0= IF drop s BAD-LOC-ANN THEN
   SGBAD @ sg0 0= and IF s BAD-LOC-ANN nip THEN ;

: RVAR-OF {: c :}  c 65 - cells ROWMAP +  dup @ UNBOUND = IF FRESH over ! THEN  @ MK-ROW ;

\ SQUOT holds each quotation a signature text gives, numbered from 1 as its `[`
\ is read, for the facts tags that name it.
SCRATCH{
PTR-VARIABLE SQUOT-P   variable SQUOT-CAP
}SCRATCH
variable SQUOT-N   0 SQUOT-N !
: SQUOT! ( n n -- ) {: t:n q:n :}
   SQUOT-P SQUOT-CAP q 1 ARENA-ROWS-ENSURE
   t q 1 - cells SQUOT-P @ + ! ;
: SQUOT@ ( n -- n ) 1 - cells SQUOT-P @ + @ ;

: SG-ROWS-RESET ( -- )
   SG-ROWS 0 26 ARENA-CELLS-ZERO
   SG-ROWS-LET 0 26 ARENA-CELLS-ZERO
   0 SG-ROWS-N !  0 SG-ROWS-PUBLISH ! ;

: SG-ROWS-COLLECT ( -- )
   SG-ROWS-RESET
   26 0 do
      i cells ROWMAP + @ dup UNBOUND <> IF
         MK-ROW SG-ROWS-N @ cells SG-ROWS + !
         i 65 + SG-ROWS-N @ cells SG-ROWS-LET + !
         1 SG-ROWS-N +!
      ELSE drop THEN
   loop ;

\ NP-ROWS-CHECK rejected a root bound to fixed cells, so each root is an unbound
\ row, which E-ROW-KIND publishes as TVK-ANY.
: SG-ROWS-RESOLVE ( -- )
   SG-ROWS-N @ 0 ?do
      i cells SG-ROWS + @ R-RES-WALK
      i cells SG-ROWS + !
   loop ;

: E-ROW-KIND ( n -- n ) {: id:n :}
   SG-ROWS-PUBLISH @ IF
      SG-ROWS-N @ 0 ?do
         i cells SG-ROWS + @ id MK-ROW = IF TVK-ANY unloop EXIT THEN
      loop
   THEN
   id TVK@ ;

\ Only a layout whose width is not yet known stays one cell; one the width
\ cannot read (a parameter only under a pointer) expands.
: PUSH-TERM ( n n -- n ) {: t:n row:n :}
   t T-RES {: r:n :}
   r LAYOUT-PARAM?  r HIDDEN-PARAM? 0= and IF
      r LAYOUT-WIDTH-OPEN? 0= IF
         r row LAYOUT-PUSH-FIELDS EXIT
      THEN
   THEN
   t row MK-PUSH ;

: PUSH-LOGICAL ( n n -- n ) {: t:n row:n :}
   t T-RES {: r:n :}
   \ In facts text a variable's kind is its tag alone.
   r ISVAR  SIG-FACTS-MODE @ 0=  and IF r PAY TVK-CELL TVK-RAISE-TO THEN
   t row PUSH-TERM ;

\ A cell after `|`, two different rows, or a bar on one side only would let a
\ body read cells its caller parked, which the native compiler cannot reach.
: RCLAUSE-NEUTRAL? ( n n -- bool ) {: rin:n rout:n :}
   rin 0=  rout 0=  or IF RES-FALSE EXIT THEN
   rin R-RES TAG S-PUSH = IF RES-FALSE EXIT THEN
   rin R-RES rout R-RES = ;
: RCLAUSE-CHECK ( n n -- )
   RCLAUSE-NEUTRAL? 0= IF SB@ SL @ >str SGBAD-RETURN! THEN ;

\ One token s of a stack side: a type joins the row, a fact word joins the facts. A fact word
\ where OK says the side may not end in facts does not parse; it is stated once and only fact
\ words follow it.
: PSTACK-TOK ( n n str bool -- n n ) {: row:n facts:n s:str ok:bool :}
   s STATED-FLAG {: flag:n :}
   flag 0 <> IF
      ok 0= IF s SGBAD-SYNTAX! row facts EXIT THEN
      facts flag and 0 <> IF s SGBAD-SYNTAX! THEN
      row facts flag or EXIT
   THEN
   facts 0 <> IF s SGBAD-SYNTAX! THEN
   s s" [" STR:= IF s SIG-TYPE row MK-PUSH facts EXIT THEN
   s VREC-FIND IF row swap VREC-PUSH-FIELDS facts EXIT THEN drop
   s SIG-TYPE row PUSH-LOGICAL facts ;

\ Answers a stack side's row on TAIL and the facts it states, 0 when none.
: PSTACK ( n bool -- n n ) {: tail:n ok:bool :}
   NEXT-SIG-TOK dup ROW-LEAD? IF
      STR:DATA c@ RVAR-OF
   ELSE PK! tail THEN
   0
   BEGIN
     NEXT-SIG-TOK dup DELIM? IF PK! EXIT THEN
     ok PSTACK-TOK
   AGAIN ;

\ The opening '[' is already consumed. Its rows are a level below it and their
\ entries one more, as TERM-DEPTH counts them.
: SIG-PARSE-QUOT ( -- n )
   SQUOT-N @ 1 + dup SQUOT-N ! {: num:n :}
   SIG-LEVEL @ 1 + SIG-LEVEL !
   FRESH MK-QROW {: qdbase:n :}
   FRESH MK-QROW {: qrbase:n :}
   qdbase RES-FALSE PSTACK drop {: qin:n :}
   s" --" EXPECT-SIG
   qdbase RES-TRUE PSTACK {: qout:n dfacts:n :}
   NEXT-SIG-TOK dup s" |" STR:= IF
      \ The facts follow the last outputs.
      dfacts 0 <> IF dup SGBAD-SYNTAX! THEN
      drop
      qrbase RES-FALSE PSTACK drop {: qrin:n :}
      s" --" EXPECT-SIG
      qrbase RES-TRUE PSTACK {: qrout:n rfacts:n :}
      s" ]" EXPECT-SIG
      qrin qrout RCLAUSE-CHECK
      qin qout qrin qrout MK-QUOT  rfacts
   ELSE
      s" ]" SIG-EXPECTED
      qin qout qrbase qrbase MK-QUOT  dfacts
   THEN
   {: q:n facts:n :}
   q Q>FACTS facts or q Q-FACTS!
   q num SQUOT!
   SIG-LEVEL @ 1 - SIG-LEVEL !
   q ;
: SIG-QUOT-INSTALL ( -- ) [: SIG-PARSE-QUOT ;] is SIG-QUOT-XT ;
SIG-QUOT-INSTALL
: TYPE-CERTAIN ( str -- bool ) drop RES-FALSE ;
: TYPE-CERTAIN-INSTALL ( -- ) [: TYPE-CERTAIN ;] is TYPE-MAY-ARRIVE-XT ;
TYPE-CERTAIN-INSTALL

SCRATCH{
variable SGHASR                          \ a return-stack clause ( ... | rin -- rout ) present?
variable RR-SHARED                       \ the shared return row, allocated lazily on '|'
variable PD-IN variable PR-IN variable PD-OUT variable PR-OUT variable PD-BASE
variable PD-FACTS                        \ the facts the last signature stated after its outputs
variable PD-ATOM0                        \ the first atom index this signature parsed
}SCRATCH

\ Checking the complete rows after parsing also catches a variable used as an
\ element/value before a later read-view occurrence assigned its scope kind.
: SCOPE-SORT?* ( n -- bool ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-TRUE EXIT
   THEN drop
   t T-RES {: x:n :}
   x ISVAR IF x PAY TVK@ dup TVK-SCOPE <> swap TVK-REGION <> and EXIT THEN
   x TAG T-BVAR = x TAG T-SCOPE = or IF RES-FALSE EXIT THEN
   x TAG T-FORALL = IF x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER SCOPED-TYPE?* TWALK-SHALLOWER 0= EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x 0 TWALK-PASSED? IF RES-TRUE EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x PARAM>FAM over TFAM-SCOPE-SLOT-XT IF
            x over PARAM>ARG T-RES dup ISVAR IF PAY TVK@ TVK-SCOPE = ELSE
               TAG dup T-BVAR = swap T-SCOPE = or THEN
         ELSE x PARAM>FAM over TFAM-REGION-SLOT-XT IF
            x over PARAM>ARG T-RES dup ISVAR IF PAY TVK@ TVK-REGION = ELSE
               dup TAG T-BVAR = IF B>DOMAIN BIND-REGION = ELSE
               dup ROOT-REGION? IF TWALK-DEEPER RECURSE TWALK-SHALLOWER ELSE
                  dup FRESH-REGION-TEMPLATE? swap LOAN-FIELD? or THEN THEN THEN
         ELSE
            x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         THEN THEN
         0= IF drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
      x 0 TWALK-PASS
   THEN
   RES-TRUE ;
: SCOPE-SORT? ( n -- bool ) TWALK-RESET SCOPE-SORT?* ;

: SCOPE-INPUT? ( n -- bool ) {: id:n :}
   id PD-IN @ RES-FALSE TYPE-VAR?* IF RES-TRUE EXIT THEN
   id PR-IN @ RES-FALSE TYPE-VAR?* ;
\ A slot's variance places its argument at its family's polarity (VAR-KEEP), the
\ other (VAR-FLIP) or both; a polarity set is coded alike, 0 none found yet.
1 constant VAR-KEEP   2 constant VAR-FLIP   3 constant VAR-BOTH
: POL-FLIP ( n -- n ) dup VAR-KEEP and 2 * swap VAR-FLIP and 2 / or ;
\ The polarities an argument at a slot of variance V has in a family at POL.
: POL-THROUGH ( n n -- n ) {: pol:n v:n :}
   v VAR-KEEP and 0 <> IF pol ELSE 0 THEN
   v VAR-FLIP and 0 <> IF pol POL-FLIP or THEN ;
\ Per family: a stamp, current at ROOT-GEN as a rewind reuses family ids, its
\ slots' start in ROOT-VAR-P, and -1 once computed, else its computing level.
SCRATCH{
variable ROOT-GEN   variable ROOT-LEVEL   variable ROOT-LOW
PTR-VARIABLE ROOT-FAM-P   variable ROOT-FAM-CAP
PTR-VARIABLE ROOT-VAR-P   variable ROOT-VAR-CAP   variable ROOT-VAR-N
}SCRATCH
3 constant ROOT-FAM-ROW
: ROOT-FAM-CELL ( n n -- ^n ) swap ROOT-FAM-ROW * + cells ROOT-FAM-P @ + ;
: ROOT-SLOT ( n -- ^n ) cells ROOT-VAR-P @ + ;
\ Slot I's variance in family term X whose slots start at AT, -1 when they
\ are not computed.
: ROOT-SLOT-VAR ( n n n -- n ) {: x:n at:n i:n :}
   at 0 < IF
      x PARAM>FAM i TFAM-REGION-SLOT-XT IF VAR-KEEP ELSE VAR-BOTH THEN EXIT
   THEN
   at i + ROOT-SLOT @ ;
\ Family term X over a fresh variable per slot.
: ROOT-GENERIC ( n -- n ) {: x:n :}
   PARAM-SCR-N @ {: base:n :}
   x PARAM>FAM TFAM-ARITY* 0 ?do FRESH MK-VAR PARAM-SCR+ loop
   base x PARAM>NAME-A x PARAM>NAME-U >str x PARAM>FAM MK-PARAM ;
: ROOT-VAR-MARK ( n n n n -- ) {: at:n g:n pol:n x:n :}
   g PARAM>ARGC 0 ?do
      g i PARAM>ARG T-RES x = IF at i + ROOT-SLOT dup @ pol or swap ! THEN
   loop ;
\ ROOT-VAR-WALK and ROOT-VAR-AT call each other.
defer ROOT-VAR-AT-XT ( n -- n )
\ Ors into the slots at AT the polarities POL gives the variables of G in T.
: ROOT-VAR-WALK ( n n n n -- ) {: t:n at:n g:n pol:n :}
   pol 0= IF EXIT THEN
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE at g pol TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x ISVAR IF at g pol x ROOT-VAR-MARK EXIT THEN
   x TAG T-FORALL = IF x F>BODY at g pol TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF x STALE>INNER at g pol TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER at g pol TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DOUT at g pol TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT at g pol TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DIN at g pol POL-FLIP TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN at g pol POL-FLIP TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM <> IF EXIT THEN
   x PARAM>FAM 0 < IF EXIT THEN
   x ROOT-VAR-AT-XT {: xat:n :}
   0 BEGIN dup x PARAM>ARGC < WHILE
      x over PARAM>ARG  over x xat rot ROOT-SLOT-VAR  pol swap POL-THROUGH
      at g rot TWALK-DEEPER RECURSE TWALK-SHALLOWER
      1 +
   REPEAT drop ;
: ROOT-VAR-SUM ( n n -- n ) {: at:n cnt:n :}
   0 cnt 0 ?do at i + ROOT-SLOT @ + loop ;
\ Walks generic term G's members until its slots at AT stop growing: a family
\ reads its own slots, and those of families computing around it, as found so far.
: ROOT-VAR-SOLVE ( n n -- ) {: at:n g:n :}
   g TFAM-MEMBERS-XT {: row:n :}
   g PARAM>ARGC {: cnt:n :}
   BEGIN
      at cnt ROOT-VAR-SUM
      row at g VAR-KEEP ROOT-VAR-WALK
      at cnt ROOT-VAR-SUM =
   UNTIL ;
\ Zeroed slots for family FAM, which computes one level deeper.
: ROOT-VAR-OPEN ( n -- n ) {: fam:n :}
   ROOT-VAR-N @ {: at:n :}
   at fam TFAM-ARITY* + {: end:n :}
   ROOT-VAR-P ROOT-VAR-CAP end 1 ARENA-ROWS-ENSURE
   ROOT-VAR-P @ at end ARENA-CELLS-ZERO
   end ROOT-VAR-N !
   ROOT-GEN @ fam 0 ROOT-FAM-CELL !  at fam 1 ROOT-FAM-CELL !
   ROOT-LEVEL @ dup fam 2 ROOT-FAM-CELL !  dup ROOT-LOW !  1 + ROOT-LEVEL !
   at ;
\ A family that read one computing around it changes with it, so it is computed
\ again when next read. A slot no field reaches is VAR-BOTH.
: ROOT-VAR-CLOSE ( n n -- ) {: fam:n level:n :}
   level ROOT-LEVEL !
   ROOT-LOW @ level < IF 0 fam 0 ROOT-FAM-CELL ! EXIT THEN
   fam 1 ROOT-FAM-CELL @ {: at:n :}
   fam TFAM-ARITY* 0 ?do
      at i + ROOT-SLOT dup @ 0= IF VAR-BOTH swap ! ELSE drop THEN
   loop
   -1 fam 2 ROOT-FAM-CELL ! ;
\ Where family term X's slot variances start, computed from its fields; -1 for
\ a C2 view, whose fields do not name its region, and a family without fields.
: ROOT-VAR-AT ( n -- n ) {: x:n :}
   x READ-VIEW? x MUT-VIEW? or x RECORDS? or IF -1 EXIT THEN
   x PARAM>FAM {: fam:n :}
   fam TFAM-LAYOUT?* 0= IF -1 EXIT THEN
   ROOT-FAM-P ROOT-FAM-CAP fam 1 + ROOT-FAM-ROW ARENA-ROWS-ENSURE
   fam 0 ROOT-FAM-CELL @ ROOT-GEN @ = IF
      fam 2 ROOT-FAM-CELL @ dup 0 < IF drop ELSE ROOT-LOW @ min ROOT-LOW ! THEN
      fam 1 ROOT-FAM-CELL @ EXIT
   THEN
   ROOT-LOW @ {: low:n :}
   ROOT-LEVEL @ {: level:n :}
   fam ROOT-VAR-OPEN {: at:n :}
   at x ROOT-GENERIC ROOT-VAR-SOLVE
   fam level ROOT-VAR-CLOSE
   ROOT-LOW @ low min ROOT-LOW !
   at ;
: ROOT-VAR-AT-INSTALL ( -- ) [: ROOT-VAR-AT ;] is ROOT-VAR-AT-XT ;
ROOT-VAR-AT-INSTALL
\ A set has ROOT-SET-W cells, a bit per ROOT-RG-P region.
SCRATCH{
PTR-VARIABLE ROOT-RG-P   variable ROOT-RG-CAP   variable ROOT-RG-N
PTR-VARIABLE ROOT-SET-P   variable ROOT-SET-CAP   variable ROOT-SET-N
variable ROOT-SET-W
}SCRATCH
0 constant ROOT-NEED   2 constant ROOT-LONE   4 constant ROOT-HOLD
: ROOT-REC-CELLS ( -- n ) ROOT-SET-W @ 6 * ;
\ Record REC's set of KIND at polarity POL, 0 given and 1 made.
: ROOT-REC ( n n n -- n ) {: rec:n kind:n pol:n :}
   kind pol + ROOT-SET-W @ * rec + ;
\ The Kth set from T.
: ROOT-TMP ( n n -- n ) ROOT-SET-W @ * + ;
\ Record REC's child K, the records after REC.
: ROOT-CHILD ( n n -- n ) 1 + ROOT-REC-CELLS * + ;
: ROOT-SET ( n -- ^n ) cells ROOT-SET-P @ + ;
\ K zeroed sets on top of the set stack; answers the first one's offset.
: ROOT-SETS+ ( n -- n ) {: k:n :}
   ROOT-SET-N @ {: at:n :}
   at k ROOT-SET-W @ * + {: end:n :}
   ROOT-SET-P ROOT-SET-CAP end 1 ARENA-ROWS-ENSURE
   ROOT-SET-P @ at end ARENA-CELLS-ZERO
   end ROOT-SET-N !  at ;
: ROOT-OP ( n n [ n n -- n ] -- ) {: dst:n src:n op :}
   ROOT-SET-W @ 0 ?do
      dst i + ROOT-SET dup @  src i + ROOT-SET @  op execute  swap !
   loop ;
: ROOT-OR ( n n -- ) [: or ;] ROOT-OP ;
: ROOT-AND ( n n -- ) [: and ;] ROOT-OP ;
: ROOT-ANDN ( n n -- ) [: invert and ;] ROOT-OP ;
: ROOT-COPY ( n n -- ) [: nip ;] ROOT-OP ;
: ROOT-SWAP ( n n -- ) {: a:n b:n :}
   ROOT-SET-W @ 0 ?do
      a i + ROOT-SET @  b i + ROOT-SET @  a i + ROOT-SET !  b i + ROOT-SET !
   loop ;
: ROOT-EMPTY? ( n -- bool ) {: s:n :}
   0 ROOT-SET-W @ 0 ?do s i + ROOT-SET @ or loop 0= ;
: ROOT-BITS ( -- n ) 1 cells 8 * ;
: ROOT-BIT ( n n -- ) {: s:n idx:n :}
   idx ROOT-BITS / s + ROOT-SET
   dup @  1 idx ROOT-BITS 1 - and lshift or  swap ! ;
\ DST gets the holds at P of records X and Y.
: ROOT-UNION ( n n n n -- ) {: dst:n x:n y:n p:n :}
   dst x ROOT-HOLD p ROOT-REC ROOT-COPY
   dst y ROOT-HOLD p ROOT-REC ROOT-OR ;

: ROOT-RG ( n -- ^n ) cells ROOT-RG-P @ + ;
\ Region X's index in ROOT-RG-P, -1 when not listed.
: ROOT-RG-IDX ( n -- n ) {: x:n :}
   0 BEGIN dup ROOT-RG-N @ < WHILE
      dup ROOT-RG @ x = IF EXIT THEN
      1 +
   REPEAT drop -1 ;
: ROOT-RG+ ( n -- ) {: x:n :}
   x ROOT-RG-IDX 0 < 0= IF EXIT THEN
   ROOT-RG-N @ {: i:n :}
   ROOT-RG-P ROOT-RG-CAP i 1 + 1 ARENA-ROWS-ENSURE
   x i ROOT-RG !  i 1 + ROOT-RG-N ! ;
\ Lists the region of each `root<x>` in T.
: ROOT-REGIONS* ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-FORALL = IF x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM <> IF EXIT THEN
   x ROOT-REGION? IF x 0 PARAM>ARG T-RES ROOT-RG+ EXIT THEN
   x PARAM>FAM 0 < IF EXIT THEN
   0 BEGIN dup x PARAM>ARGC < WHILE
      x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
      1 +
   REPEAT drop ;
: ROOT-BINDS? ( n n n -- bool ) {: x:n lo:n hi:n :}
   x TAG T-BVAR <> IF RES-FALSE EXIT THEN
   x B>DOMAIN BIND-REGION <> IF RES-FALSE EXIT THEN
   x B>DEPTH lo < 0=  x B>DEPTH hi <  and ;
\ Sets in S the regions a forall chain binding levels LO to DEPTH - 1 binds.
: ROOT-BOUND ( n n n -- ) {: s:n depth:n lo:n :}
   0 BEGIN dup ROOT-RG-N @ < WHILE
      dup ROOT-RG @ lo depth ROOT-BINDS? IF s over ROOT-BIT THEN
      1 +
   REPEAT drop ;

\ Reads record C at the other polarity.
: ROOT-FLIP ( n -- ) {: c:n :}
   c ROOT-NEED 0 ROOT-REC  c ROOT-NEED 1 ROOT-REC  ROOT-SWAP
   c ROOT-LONE 0 ROOT-REC  c ROOT-LONE 1 ROOT-REC  ROOT-SWAP
   c ROOT-HOLD 0 ROOT-REC  c ROOT-HOLD 1 ROOT-REC  ROOT-SWAP ;
\ Reads argument record C at its family's polarity, by its slot's variance V: a
\ `±` argument's needs count at both, no source reaches into it, and it holds none.
: ROOT-VARY ( n n -- ) {: c:n v:n :}
   v VAR-KEEP = IF EXIT THEN
   v VAR-FLIP = IF c ROOT-FLIP EXIT THEN
   c ROOT-LONE 0 ROOT-REC {: l:n :}
   l c ROOT-LONE 1 ROOT-REC ROOT-OR
   c ROOT-LONE 1 ROOT-REC l ROOT-COPY
   c ROOT-NEED 0 ROOT-REC l ROOT-COPY
   c ROOT-NEED 1 ROOT-REC l ROOT-COPY
   c ROOT-HOLD 0 ROOT-REC dup ROOT-ANDN
   c ROOT-HOLD 1 ROOT-REC dup ROOT-ANDN ;
\ REC's lone at P gains LX less AL, its need NX less AL and CO: AL holds what a
\ source meets wherever REC is, CO what only a source above meets.
: ROOT-ADD ( n n n n n n n -- ) {: rec:n p:n lx:n nx:n al:n co:n tmp:n :}
   tmp lx ROOT-COPY  tmp al ROOT-ANDN
   rec ROOT-LONE p ROOT-REC tmp ROOT-OR
   tmp nx ROOT-COPY  tmp al ROOT-ANDN  tmp co ROOT-ANDN
   rec ROOT-NEED p ROOT-REC tmp ROOT-OR ;

\ Sibling temps from T: shared holds, others' holds, empty, scratch.
\ T gains the regions U and child C's hold at P share; U gains that hold.
: ROOT-SIB-HOLD ( n n n n -- ) {: u:n c:n p:n t:n :}
   c ROOT-HOLD p ROOT-REC {: h:n :}
   t 1 ROOT-TMP {: o:n :}
   o u ROOT-COPY  o h ROOT-AND  t o ROOT-OR  u h ROOT-OR ;
\ REC gains child C's needs at P that no other child holds.
: ROOT-SIB-NEED ( n n n n -- ) {: rec:n c:n p:n t:n :}
   t 1 ROOT-TMP {: o:n :}
   o rec ROOT-HOLD p ROOT-REC ROOT-COPY
   o c ROOT-HOLD p ROOT-REC ROOT-ANDN  o t ROOT-OR
   rec p c ROOT-LONE p ROOT-REC c ROOT-NEED p ROOT-REC
   t 2 ROOT-TMP o t 3 ROOT-TMP ROOT-ADD ;
: ROOT-SIBS-POL ( n n n n n -- ) {: rec:n from:n to:n p:n t:n :}
   ROOT-REC-CELLS {: r:n :}
   t dup ROOT-ANDN
   from BEGIN dup to < WHILE
      rec ROOT-HOLD p ROOT-REC over p t ROOT-SIB-HOLD  r +
   REPEAT drop
   from BEGIN dup to < WHILE  rec over p t ROOT-SIB-NEED  r +  REPEAT drop ;
\ Joins the records after REC, one per child of a row, a family or a forall,
\ each read at REC's polarity, and drops them.
: ROOT-SIBS ( n -- ) {: rec:n :}
   rec 0 ROOT-CHILD {: from:n :}
   ROOT-SET-N @ {: to:n :}
   4 ROOT-SETS+ {: t:n :}
   rec from to 0 t ROOT-SIBS-POL  rec from to 1 t ROOT-SIBS-POL
   from ROOT-SET-N ! ;

\ Quotation temps from T: inputs' holds, others' holds, scratch, empty,
\ outputs' holds, bound regions.
\ A made quotation's inputs are a source: they meet its outputs' needs and each
\ other's; its outputs' holds meet its inputs' needs only from a source above.
: ROOT-QUOT-MADE ( n n -- ) {: rec:n t:n :}
   rec 0 ROOT-CHILD {: c0:n :}  rec 1 ROOT-CHILD {: c1:n :}
   rec 2 ROOT-CHILD {: c2:n :}  rec 3 ROOT-CHILD {: c3:n :}
   t 0 ROOT-TMP {: hin:n :}  t 4 ROOT-TMP {: hout:n :}  t 2 ROOT-TMP {: tmp:n :}
   hin c2 c3 1 ROOT-UNION  hout c0 c1 1 ROOT-UNION
   rec 1 c2 ROOT-NEED 1 ROOT-REC dup c3 ROOT-HOLD 1 ROOT-REC hout tmp ROOT-ADD
   rec 1 c3 ROOT-NEED 1 ROOT-REC dup c2 ROOT-HOLD 1 ROOT-REC hout tmp ROOT-ADD
   rec 1 c0 ROOT-LONE 1 ROOT-REC c0 ROOT-NEED 1 ROOT-REC
   hin c1 ROOT-HOLD 1 ROOT-REC tmp ROOT-ADD
   rec 1 c1 ROOT-LONE 1 ROOT-REC c1 ROOT-NEED 1 ROOT-REC
   hin c0 ROOT-HOLD 1 ROOT-REC tmp ROOT-ADD ;
\ Child X of a given quotation REC, Y on its side: a source above meets X's needs
\ from Y and from the other side's holds S.
: ROOT-QUOT-SIDE ( n n n n n -- ) {: rec:n x:n y:n s:n t:n :}
   t 1 ROOT-TMP {: co:n :}
   co y ROOT-HOLD 0 ROOT-REC ROOT-COPY  co s ROOT-OR
   rec 0 x ROOT-LONE 0 ROOT-REC x ROOT-NEED 0 ROOT-REC
   t 3 ROOT-TMP co t 2 ROOT-TMP ROOT-ADD ;
\ A given quotation's outputs meet its inputs' needs only in regions its forall
\ chain, levels LO to DEPTH - 1, binds.
: ROOT-QUOT-GIVEN ( n n n n -- ) {: rec:n t:n depth:n lo:n :}
   rec 0 ROOT-CHILD {: c0:n :}  rec 1 ROOT-CHILD {: c1:n :}
   rec 2 ROOT-CHILD {: c2:n :}  rec 3 ROOT-CHILD {: c3:n :}
   t 0 ROOT-TMP {: hin:n :}  t 4 ROOT-TMP {: hout:n :}  t 5 ROOT-TMP {: bound:n :}
   hin c2 c3 0 ROOT-UNION  hout c0 c1 0 ROOT-UNION
   bound depth lo ROOT-BOUND  hout bound ROOT-AND
   rec c2 c3 hout t ROOT-QUOT-SIDE  rec c3 c2 hout t ROOT-QUOT-SIDE
   rec c0 c1 hin t ROOT-QUOT-SIDE  rec c1 c0 hin t ROOT-QUOT-SIDE ;
\ Joins quotation REC's records DOUT ROUT DIN RIN, after it, and drops them.
: ROOT-QUOT ( n n n -- ) {: rec:n depth:n lo:n :}
   rec 2 ROOT-CHILD ROOT-FLIP  rec 3 ROOT-CHILD ROOT-FLIP
   rec 0 ROOT-CHILD {: from:n :}
   6 ROOT-SETS+ {: t:n :}
   4 0 ?do
      rec ROOT-HOLD 0 ROOT-REC  rec i ROOT-CHILD ROOT-HOLD 0 ROOT-REC  ROOT-OR
      rec ROOT-HOLD 1 ROOT-REC  rec i ROOT-CHILD ROOT-HOLD 1 ROOT-REC  ROOT-OR
   loop
   rec t ROOT-QUOT-MADE  rec t depth lo ROOT-QUOT-GIVEN
   from ROOT-SET-N ! ;
\ A `root<x>` needs `x` made and holds it given.
: ROOT-ROOT ( n n -- ) {: rec:n x:n :}
   x 0 PARAM>ARG T-RES ROOT-RG-IDX {: i:n :}
   rec ROOT-NEED 1 ROOT-REC i ROOT-BIT
   rec ROOT-LONE 1 ROOT-REC i ROOT-BIT
   rec ROOT-HOLD 0 ROOT-REC i ROOT-BIT ;

\ A hidden cell past slot 0, whose argument terms slot 0's cell walks: a
\ signature row holds each layout value's cells together.
: HIDDEN-LATER? ( n -- bool ) {: t:n :}
   t HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   t HIDDEN-SLOT@ 0 <> ;
\ The record of T, whose forall chain binds levels LO to DEPTH - 1.
: ROOT-NEEDS* ( n n n -- n ) {: t:n depth:n lo:n :}
   6 ROOT-SETS+ {: rec:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
         P>REST R-RES
      REPEAT drop
      rec ROOT-SIBS rec EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-FORALL = IF
      x F>BODY depth 1 + lo TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      rec ROOT-SIBS rec EXIT
   THEN
   x TAG T-STALE = IF
      x STALE>INNER depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      rec ROOT-SIBS rec EXIT
   THEN
   x TAG T-PTR = IF
      x PTR>INNER depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      rec ROOT-SIBS rec EXIT
   THEN
   x TAG T-QUOT = IF
      x Q>DOUT depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      x Q>ROUT depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      x Q>DIN depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      x Q>RIN depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER drop
      rec depth lo ROOT-QUOT rec EXIT
   THEN
   x TAG T-PARAM <> IF rec EXIT THEN
   x HIDDEN-LATER? IF rec EXIT THEN
   x ROOT-REGION? IF rec x ROOT-ROOT rec EXIT THEN
   x PARAM>FAM 0 < IF rec EXIT THEN
   x ROOT-VAR-AT {: at:n :}
   0 BEGIN dup x PARAM>ARGC < WHILE
      x over PARAM>ARG depth depth TWALK-DEEPER RECURSE TWALK-SHALLOWER
      over x at rot ROOT-SLOT-VAR ROOT-VARY
      1 +
   REPEAT drop
   rec ROOT-SIBS rec ;
\ Whether every made `root<x>` in a word's rows is supplied: the word joins as a
\ made quotation no source is above.
: ROOT-SUPPLIED? ( n n n n -- bool ) {: din:n dout:n rin:n rout:n :}
   TWALK-RESET  0 ROOT-RG-N !
   din ROOT-REGIONS*  dout ROOT-REGIONS*  rin ROOT-REGIONS*  rout ROOT-REGIONS*
   ROOT-RG-N @ 0= IF RES-TRUE EXIT THEN
   ROOT-RG-N @ ROOT-BITS 1 - + ROOT-BITS / ROOT-SET-W !
   ROOT-GEN @ 1 + ROOT-GEN !  0 ROOT-VAR-N !  0 ROOT-LEVEL !  0 ROOT-SET-N !
   6 ROOT-SETS+ {: rec:n :}
   dout 0 0 ROOT-NEEDS* drop  rout 0 0 ROOT-NEEDS* drop
   din 0 0 ROOT-NEEDS* drop  rin 0 0 ROOT-NEEDS* drop
   rec 0 0 ROOT-QUOT
   rec ROOT-LONE 1 ROOT-REC ROOT-EMPTY? ;
: SCOPE-SUPPLIED?* ( n -- bool ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-TRUE EXIT
   THEN drop
   t T-RES {: x:n :}
   x ISVAR IF
      x PAY TVK@ dup TVK-SCOPE = swap TVK-REGION = or
      IF x PAY SCOPE-INPUT? ELSE RES-TRUE THEN EXIT THEN
   x TAG T-BVAR = x TAG T-SCOPE = or IF RES-TRUE EXIT THEN
   x TAG T-FORALL = IF x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x 0 TWALK-PASSED? IF RES-TRUE EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
      x 0 TWALK-PASS
   THEN
   RES-TRUE ;
: SCOPE-SUPPLIED? ( n -- bool ) TWALK-RESET SCOPE-SUPPLIED?* ;

: BINDER-QUOT? ( n -- bool )
   BEGIN T-RES dup TAG T-FORALL = WHILE F>BODY REPEAT
   TAG T-QUOT = ;

\ A forall is a callback value in an effect's data input. Everything else
\ cannot move a scheme behind storage or onto an output.
: FORALL-PLACE* ( n bool n -- bool ) {: t:n input:bool depth:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE input depth TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-TRUE EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-BVAR = IF x B>DEPTH depth < EXIT THEN
   x TAG T-SCOPE = IF RES-FALSE EXIT THEN
   x TAG T-FORALL = IF
      input 0= IF RES-FALSE EXIT THEN
      x BINDER-QUOT? 0= IF RES-FALSE EXIT THEN
      x F>BODY RES-TRUE depth 1 + TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-STALE = IF x STALE>INNER RES-FALSE 0 TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER RES-FALSE 0 TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN input depth TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>DOUT RES-FALSE depth TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>RIN RES-FALSE depth TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>ROUT RES-FALSE depth TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x depth TWALK-PASSED? IF RES-TRUE EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG RES-FALSE depth
         TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
      x depth TWALK-PASS
   THEN
   RES-TRUE ;
: FORALL-PLACE? ( n bool -- bool ) TWALK-RESET 0 FORALL-PLACE* ;

: RRTAIL ( -- n )
   RR-SHARED @ dup 0= IF drop FRESH MK-ROW dup RR-SHARED ! THEN ;

\ No '|' leaves the shared return row so far (0 when no clause anywhere), which
\ CHECK ignores. OK says the outputs may end in facts, which follow the last
\ outputs; answers both rows and the facts stated.
: PSIDE ( n bool -- n n n ) {: dtail:n ok:bool :}
   dtail ok PSTACK {: drow:n dfacts:n :}
   NEXT-SIG-TOK dup s" |" STR:= IF
      dfacts 0 <> IF dup SGBAD-SYNTAX! THEN
      drop  -1 SGHASR !  RRTAIL ok PSTACK {: rrow:n rfacts:n :}
      drow rrow dfacts rfacts or
   ELSE PK! drow RR-SHARED @ dfacts THEN ;

\ A pointer in an effect reaches a record memory holds, so the record's
\ variables take only what memory holds, as `[type]`'s do.
: PTR-RECORD-RESTRICT* ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN
   ISROW IF EXIT THEN
   t T-RES {: x:n :}
   x TAG T-PTR = IF
      x PTR>INNER dup LAYOUT-PARAM? IF NLINEAR-SPREAD* EXIT THEN
      TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-FORALL = IF x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
   THEN ;
: PTR-RECORD-RESTRICT ( n -- ) TWALK-RESET PTR-RECORD-RESTRICT* ;

\ The rules a signature's rows pass, parsed or built; a rejection sets SGBAD at
\ the token S. HASR says the rows carry a return clause, whose check names
\ the parse's text. SCOPE-SUPPLIED? reads the inputs from PD-IN and PR-IN.
: SIG-ROWS-CHECK ( str n n n n bool bool -- )
   {: s:str din:n dout:n rin:n rout:n hasr:bool ctor:bool :}
   din PD-IN !  rin PR-IN !
   SIG-CAST-MODE @ SIG-FACTS-MODE @ or 0= IF
      din PTR-RECORD-RESTRICT  dout PTR-RECORD-RESTRICT
      rin PTR-RECORD-RESTRICT  rout PTR-RECORD-RESTRICT
   THEN
   SGBAD @ IF EXIT THEN
   \ The supplied check runs last and SGBAD-SET is first-wins, so its own kind
   \ is latched only when the return-clause, sort and forall checks passed.
   hasr IF rin rout RCLAUSE-CHECK THEN
   din SCOPE-SORT? dout SCOPE-SORT? and
   rin SCOPE-SORT? rout SCOPE-SORT? and and 0= IF s SGBAD-SYNTAX! THEN
   din RES-TRUE FORALL-PLACE? dout RES-FALSE FORALL-PLACE? and
   rin RES-FALSE FORALL-PLACE? rout RES-FALSE FORALL-PLACE? and and 0= IF
      s SGBAD-SYNTAX! THEN
   \ Skipped for facts text, whose cast view pack has outputs no input
   \ supplies, and a generated constructor, whose value holds only its payload.
   SIG-FACTS-MODE @ 0= ctor 0= and IF
      0 SGBAD-ROOT !
      dout SCOPE-SUPPLIED? IF rout SCOPE-SUPPLIED? ELSE RES-FALSE THEN
      IF
         din dout rin rout ROOT-SUPPLIED? 0= IF -1 SGBAD-ROOT !  s SGBAD-UNSUPPLIED! THEN
      ELSE s SGBAD-UNSUPPLIED! THEN
   THEN ;

: PSIG ( -- n n n n )
   PKRESET NMAP-RESET ROWMAP-RESET FAM-RESET  0 SQUOT-N !  0 BIND-DEPTH !  0 SIG-LEVEL !  0 SGHASR !  0 RR-SHARED !
   0 PD-FACTS !
   FRESH MK-ROW dup PD-BASE ! {: dr :}
   ATOMN @ PD-ATOM0 !
   dr RES-FALSE PSIDE drop  PR-IN ! PD-IN !
   s" --" EXPECT-SIG
   dr SIG-STATES-FACTS @ PSIDE  PD-FACTS !  PR-OUT ! PD-OUT !
   NEXT-SIG-TOK dup STR:LEN 0 <> IF SGBAD-SYNTAX! ELSE drop THEN
   SB@ SL @ >str PD-IN @ PD-OUT @ PR-IN @ PR-OUT @ SGHASR @ RES-FALSE
   SIG-ROWS-CHECK
   PD-IN @ PD-OUT @ PR-IN @ PR-OUT @ ;

: TAG-VAR ( str bool bool -- n )
   {: s:str vars:bool rows:bool :}
   vars IF
      s SIG-VAR-SLOT dup 0 >= IF NMAP-SLOT @ dup 0 < IF drop -1 THEN EXIT THEN
      drop
   THEN
   s STR:LEN 1 <> IF -1 EXIT THEN
   rows s STR:DATA c@ UPPER? and IF s STR:DATA c@ 65 - cells ROWMAP + @ dup 0 < IF drop -1 THEN EXIT THEN
   -1 ;



: SIG-MASK ( str -- n )
   {: ts:str :}
   NEXT-SIG-TOK {: t:str :}
   t STR:LEN 0 = IF ts SGBAD-SYNTAX! 0 EXIT THEN
   t num-parse {: v:n flt:bool ok:bool :}
   ok  flt 0=  and  v 0 >=  and  v XFER-MASK-ALL <=  and IF v EXIT THEN
   t SGBAD-SYNTAX!  0 ;


: SIG-THROWS ( str -- )
   {: ts:str :}
   SIG-CTL @ CTL-THROW and 0 <> IF ts SGBAD-SYNTAX! THEN
   ts SIG-MASK {: dmask:n :}
   ts SIG-MASK {: rmask:n :}
   SIG-CTL @ CTL-THROW or  dmask rmask XFER-PACK SIG-CTL ! ;


\ The writer leaves out a tag with no input, so `nonzero 0 0` is rejected too.
: SIG-NONZERO-TAG ( str -- )
   {: ts:str :}
   SIG-NONZERO @ 0 <> IF ts SGBAD-SYNTAX! THEN
   ts SIG-MASK {: div:n :}
   ts SIG-MASK {: thr:n :}
   div thr NONZERO-PACK {: nz:n :}
   nz 0 = IF ts SGBAD-SYNTAX! THEN
   nz SIG-NONZERO ! ;


: SIG-INTRINSIC ( str -- )
   {: ts:str :}
   SIG-CTL @ CTL-INTRINSIC-MASK and 0 <> IF ts SGBAD-SYNTAX! THEN
   NEXT-SIG-TOK {: t:str :}
   t STR:LEN 0 = IF ts SGBAD-SYNTAX! EXIT THEN
   32 1 ?do
      i INTRINSIC-NAME$ t STR:= IF
         SIG-CTL @ i INTRINSIC>CTL or SIG-CTL !  unloop EXIT
      THEN
   loop
   t SGBAD-SYNTAX! ;


: SIG-CTL-TAG ( str -- bool )
   {: ts:str :}
   ts TAG>CTL-FLAG {: flag:n :}
   flag 0 <> IF
      SIG-CTL @ flag and 0 <> IF ts SGBAD-SYNTAX! THEN
      SIG-CTL @ flag or SIG-CTL !  RES-TRUE EXIT
   THEN
   ts s" throws" STR:= IF ts SIG-THROWS RES-TRUE EXIT THEN
   ts s" nonzero" STR:= IF ts SIG-NONZERO-TAG RES-TRUE EXIT THEN
   ts s" intrinsic" STR:= IF ts SIG-INTRINSIC RES-TRUE EXIT THEN
   RES-FALSE ;


: TAG>PE ( str -- n )
   {: s:str :}
   s s" primitive" STR:= IF PE-ACTIVE EXIT THEN
   s s" trusted-only" STR:= IF PE-TRUSTED-ONLY EXIT THEN
   s s" top-only" STR:= IF PE-TOP-ONLY EXIT THEN
   0 ;


\ A token ended by blanks alone, as `parse-name` reads one: empty at the end.
: SIG-RAW-TOK ( -- str )
   BEGIN SIG-SPACE? WHILE SI @ 1 + SI ! REPEAT
   SI @ {: from:n :}
   BEGIN SI @ SL @ < IF SB@ SI @ + c@ 32 > ELSE RES-FALSE THEN
   WHILE SI @ 1 + SI ! REPEAT
   SB@ from +  SI @ from - >str ;


\ The end of the last terminator before a standalone `)`, from LAST, the end of
\ the one read; -1 when the text ends first.
: SIG-TERMS-END ( n -- n )
   {: last:n :}
   SIG-RAW-TOK {: t:str :}
   t STR:LEN 0= IF -1 EXIT THEN
   t s" )" STR:= IF last EXIT THEN
   SI @ RECURSE ;


\ `( E1 E2 )`: the terminators, blank-separated; empty for a malformed list.
: SIG-TERMS ( -- str )
   SIG-RAW-TOK s" (" STR:= 0= IF NULL-PTR 0 >str EXIT THEN
   SIG-RAW-TOK {: t:str :}
   t STR:LEN 0=  t s" )" STR:=  or IF NULL-PTR 0 >str EXIT THEN
   SI @ t STR:LEN - {: from:n :}
   SI @ SIG-TERMS-END {: to:n :}
   to 0 < IF NULL-PTR 0 >str EXIT THEN
   SB@ from +  to from - >str ;


\ `parses N`, and `parses-through N ( E1 E2 )` when THROUGH, the count CS
\ read: the word's `parses:` row, which carries CTL-PARSES.
: SIG-PARSES-TAG ( str str bool -- )
   {: ts:str cs:str through:bool :}
   SIG-PARSES @ 0 < 0= IF ts SGBAD-SYNTAX! EXIT THEN
   SIG-CTL @ CTL-PARSES and 0 <> IF ts SGBAD-SYNTAX! EXIT THEN
   SIG-CTL @ CTL-PARSES or SIG-CTL !
   cs STR:LEN 0 = IF ts SGBAD-SYNTAX! EXIT THEN
   cs num-parse {: v:n flt:bool ok:bool :}
   ok 0=  flt or  v 0 <  or IF cs SGBAD-SYNTAX! EXIT THEN
   through IF
      SIG-TERMS {: l:str :}
      l STR:LEN 0= IF ts SGBAD-SYNTAX! EXIT THEN
      l STR:DATA SIG-PARSES-A !  l STR:LEN SIG-PARSES-U !
   THEN
   v SIG-PARSES ! ;


\ `parses` alone is CTL-PARSES's tag; `parses N` is the flag with its row, so
\ a text holding the row never holds the lone flag too.
: SIG-PARSES-ROW? ( str -- bool )
   {: ts:str :}
   NEXT-SIG-TOK {: c:str :}
   c num-parse {: v:n flt:bool ok:bool :}
   ok 0= IF c PK! RES-FALSE EXIT THEN
   ts c RES-FALSE SIG-PARSES-TAG RES-TRUE ;


: SIG-PE-TAG ( str -- bool )
   {: ts:str :}
   ts TAG>PE {: bit:n :}
   bit 0 <> IF
      SIG-PE @ bit and 0 <> IF ts SGBAD-SYNTAX! RES-TRUE EXIT THEN
      SIG-PE @ bit or SIG-PE !  RES-TRUE EXIT THEN
   RES-FALSE ;


: SIG-QUOT-NUM ( str -- n )
   {: ts:str :}
   NEXT-SIG-TOK {: c:str :}
   c STR:LEN 0 = IF ts SGBAD-SYNTAX! 0 EXIT THEN
   c num-parse {: v:n flt:bool ok:bool :}
   ok 0=  flt or  v 1 < or  v SQUOT-N @ > or IF c SGBAD-SYNTAX! 0 EXIT THEN
   v ;


\ `block N M`: quotation M's block part is quotation N's, N before M.
: SIG-BLOCK-TAG ( str -- )
   {: ts:str :}
   ts SIG-QUOT-NUM {: lo:n :}  lo 0 = IF EXIT THEN
   ts SIG-QUOT-NUM {: hi:n :}  hi 0 = IF EXIT THEN
   lo hi < 0= IF ts SGBAD-SYNTAX! EXIT THEN
   lo SQUOT@ hi SQUOT@ BLOCK-PAIR ;


\ `noblock N`: quotation N's block part, a variable, must read no local.
: SIG-NOBLOCK-TAG ( str -- )
   {: ts:str :}
   ts SIG-QUOT-NUM {: q:n :}  q 0 = IF EXIT THEN
   q SQUOT@ Q>BLOCK T-RES {: b:n :}
   b ISVAR 0= IF ts SGBAD-SYNTAX! EXIT THEN
   b PAY NSCOPE! ;


: SIG-TAG ( str -- )
   {: ts:str :}
   ts SIG-PE-TAG IF EXIT THEN
   ts s" parses" STR:= IF ts SIG-PARSES-ROW? IF EXIT THEN THEN
   ts s" parses-through" STR:= IF
      ts NEXT-SIG-TOK RES-TRUE SIG-PARSES-TAG EXIT
   THEN
   ts s" block" STR:= IF ts SIG-BLOCK-TAG EXIT THEN
   ts s" noblock" STR:= IF ts SIG-NOBLOCK-TAG EXIT THEN
   ts TAG>KIND {: kind:n :}
   ts s" noscope" STR:= {: ns:bool :}
   ts s" nolinear" STR:= {: nl:bool :}
   kind RVK-QUOT =  kind RVK-INFERRED =  or {: rk:bool :}
   kind TVK-ANY =  ns 0=  and  nl 0=  and IF
      ts SIG-CTL-TAG 0= IF ts SGBAD-SYNTAX! THEN EXIT
   THEN
   NEXT-SIG-TOK {: l:str :}
   l STR:LEN 0 = IF ts SGBAD-SYNTAX! EXIT THEN
   l rk 0=  ns rk or  TAG-VAR {: id:n :}
   id 0 < IF l SGBAD-SYNTAX! EXIT THEN
   ns IF id NSCOPE! EXIT THEN
   nl IF id NLINEAR! EXIT THEN
   kind id TVK! ;


: SIG-REST ( str -- str bool )
   {: ts:str :}
   SIG-SPACE? 0= IF ts SGBAD-SYNTAX!  NULL-PTR 0 >str RES-FALSE EXIT THEN
   SL @ SI @ - 1 - {: u:n :}
   u 1 < IF ts SGBAD-SYNTAX!  NULL-PTR 0 >str RES-FALSE EXIT THEN
   SB@ SI @ + 1 +  u >str  RES-TRUE ;


\ The tags after a facts text's effect, read while NMAP and ROWMAP still hold
\ PSIG's names.
: SIG-TAGS ( -- )
   BEGIN NEXT-SIG-TOK dup STR:LEN 0 <> WHILE
      dup s" creates-effect" STR:= IF
         SIG-REST IF
            dup STR:LEN SIG-CREATES-U !  STR:DATA SIG-CREATES-A !
         ELSE drop THEN EXIT
      THEN
      dup s" overload" STR:= IF
         SIG-REST IF
            dup STR:LEN SIG-OVERLOAD-U !  STR:DATA SIG-OVERLOAD-A !
         ELSE drop THEN EXIT
      THEN
      SIG-TAG
   REPEAT drop ;


: FACTS-CLOSE ( -- n )
   BEGIN NEXT-SIG-TOK dup STR:LEN 0 <> WHILE
      s" )" STR:= IF SI @ EXIT THEN
   REPEAT drop -1 ;


\ A text of tags alone, a primitive's the checker types by what it does,
\ answers no rows.
: PARSE-TAGS ( -- n n n n )
   RES-TRUE SIG-TAGS-ONLY !
   NMAP-RESET  ROWMAP-RESET  0 SQUOT-N !  0 SGHASR !
   0 SI !  PKRESET
   SIG-TAGS
   0 0 0 0 ;


: PARSE-FACTS ( -- n n n n )
   SL @ {: len:n :}
   0 SIG-CTL !  0 SIG-NONZERO !  0 SIG-PE !
   RES-FALSE SIG-TAGS-ONLY !
   -1 SIG-PARSES !  NULL-PTR SIG-PARSES-A !  0 SIG-PARSES-U !
   NULL-PTR SIG-CREATES-A !  0 SIG-CREATES-U !
   NULL-PTR SIG-OVERLOAD-A !  0 SIG-OVERLOAD-U !
   PKRESET NEXT-SIG-TOK {: t:str :}
   t s" (" STR:= {: open:bool :}
   open 0=  t STR:LEN 0 >  and IF PARSE-TAGS EXIT THEN
   SI @ {: from:n :}
   open IF FACTS-CLOSE ELSE -1 THEN {: close:n :}
   close 0 < IF SB@ len >str SGBAD-SYNTAX!  0 SL !  0 SI !  PSIG EXIT THEN
   close 1 - SL !  from SI !
   PSIG
   len SL !  close SI !  PKRESET
   SIG-TAGS ;


: PARSE-SIG-RAW ( str -- n n n n ) {: s:str :}
   SIG-UNRES-CLEAR
   s STR:DATA SB!
   s STR:LEN SL !
   0 SI !
   SIG-FACTS-MODE @ IF PARSE-FACTS EXIT THEN
   PSIG {: din:n dout:n rin:n rout:n :}
   din KEEP-INNER  dout KEEP-INNER  rin KEEP-INNER  rout KEEP-INNER
   din dout rin rout ;

: ATOM-REKEY ( n n n -- ) {: from:n key:n id:n :}
   ATOMN @ from ?do
      i cells ATOMK + dup @ key = IF id swap ! ELSE drop THEN
   loop ;
variable FB-PASS                     \ 0 mints the caller's names, else makes the body's variables

: FB-SITE ( ^n bool -- ) {: cell:^ caller:bool :}
   cell @ {: t:n :}
   FB-PASS @ 0= IF
      caller IF PD-ATOM0 @  t ATOM>K  t ATOM>A t ATOM>U >str RIGID-AK-MINT  ATOM-REKEY THEN
      EXIT
   THEN
   t ATOM>K negate 1- {: idx:n :}
   FB-P FB-CAP idx 1+ FB-ROW ARENA-ROWS-ENSURE
   idx FB-VAR @ 0= IF
      FRESH {: id:n :}
      t ATOM>A t ATOM>U >str FRESH-REGION-NAME? IF id TVK-REGION! THEN
      id MK-VAR idx FB-VAR !
      t idx FB-NAME !
      idx 1+ FB-N @ max FB-N !
   THEN
   idx FB-VAR @ cell ! ;

\ Visits each fresh-name atom in a signature cell. The caller supplies it on
\ the input side; an input quotation's input flips that.
: FB-WALK ( ^n bool -- ) {: cell:^ caller:bool :}
   cell @ {: t:n :}
   t TAG T-ATOM = IF t ATOM>K 0 < IF cell caller FB-SITE THEN EXIT THEN
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup PAY 4 * cells SPA + caller TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t TAG T-PTR = IF t PAY cells PTRA + caller TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-FORALL = IF t PAY 32 * QEA + caller TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-QUOT = IF
      t PAY 32 * QEA + {: q:^ :}
      q caller 0= TWALK-DEEPER RECURSE TWALK-SHALLOWER
      q 8 + caller TWALK-DEEPER RECURSE TWALK-SHALLOWER
      q 16 + caller 0= TWALK-DEEPER RECURSE TWALK-SHALLOWER
      q 24 + caller TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   t TAG T-PARAM = IF
      caller IF 1 ELSE 0 THEN {: ctx:n :}
      t ctx TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup t PARAM>ARGC < WHILE
         t over PARAM-ARG-IDX caller TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      t ctx TWALK-PASS
   THEN ;

: FB-WALK-SIG ( -- )
   TWALK-RESET
   PD-IN RES-TRUE FB-WALK  PD-OUT RES-FALSE FB-WALK
   SGHASR @ IF PR-IN RES-TRUE FB-WALK  PR-OUT RES-FALSE FB-WALK THEN ;

\ A fresh name the caller supplies is one identity in the whole body. RGN-MARK
\ follows the last input mint: parsing makes no other rigid atom.
: SIG-INPUT-FRESH ( -- )
   0 FB-PASS !  FB-WALK-SIG
   RGN-N @ RGN-MARK ! ;

\ Each body-supplied name becomes one variable for the body to bind. Run after
\ SIG-EFF-CACHE!, so a recursive call still mints the name per call.
: SIG-BODY-FRESH ( -- )
   FB-P @ 0 FB-CAP @ FB-ROW * ARENA-CELLS-ZERO
   -1 FB-PASS !  FB-WALK-SIG ;

SCRATCH{
variable LBI-T
}SCRATCH
variable LBI-BAD
variable LBI-SCHEME   \ the rejected stored type parsed and holds a scheme
variable LBI-XT       \ the rejected stored type parsed and names `xt`
variable LBI-WIDTH    \ the rejected stored type parsed and holds a `width<t>` or `width-in<q,t>`
variable LBI-EFFECT   \ the rejected stored type parsed and holds an EFFECT:type
variable LBI-LINEAR   \ the rejected stored type parsed and may hold a linear value

\ A stored `xt` would be an engine code address, which no image relocation kind
\ follows across a restore. A quotation's rows hold no cell.
: XT-STORED?* ( n -- bool ) {: t:n :}
   t T-RES {: x:n :}
   x OPAQUE-XT? IF RES-TRUE EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;
: XT-STORED? ( n -- bool ) TWALK-RESET XT-STORED?* ;

: FAM-STORED?* ( n n -- bool )
   {: t:n fam:n :}
   t T-RES {: x:n :}
   x TAG T-STALE = IF
      x STALE>INNER fam TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF
      x PTR>INNER fam TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM <> IF RES-FALSE EXIT THEN
   x PARAM>FAM fam = IF RES-TRUE EXIT THEN
   0 BEGIN dup x PARAM>ARGC < WHILE
      x over PARAM>ARG fam TWALK-DEEPER RECURSE TWALK-SHALLOWER
      IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop
   RES-FALSE ;
: WIDTH-STORED? ( n -- bool ) {: t:n :}
   TWALK-RESET t WIDTH-FAM @ FAM-STORED?* IF RES-TRUE EXIT THEN
   TWALK-RESET t WIDTH-IN-FAM @ FAM-STORED?* ;

\ An EFFECT:type's id is reused once the load that built it ends.
: EFFECT-STORED? ( n -- bool ) TWALK-RESET EFFECT-TYPE-FAM @ FAM-STORED?* ;

\ Why no storage, field or payload holds family n's value and the fix; false if
\ it may.
: UNSTORED-REASON ( n -- str str bool ) {: fam:n :}
   fam WIDTH-FAM? IF
      fam WIDTH-FAM @ = IF
         s" a width is not stored: keep its bytes (width>n)"
         s" declare it `n` and store the width's byte count in it with `width>n`"
      ELSE
         s" a width is not stored: keep its bytes (width-in>n)"
         s" declare it `n` and store the width's byte count in it with `width-in>n`"
      THEN RES-TRUE EXIT THEN
   fam EFFECT-TYPE-FAM @ = IF
      s" a definer's type ends with the load that built it: build it where it is used"
      s" build the type where it is used, from its text or EFFECT's words, and pass it on the stack or in a local"
      RES-TRUE EXIT THEN
   s" " s" " RES-FALSE ;

\ The state a stored type's read starts from, whether its text is parsed or
\ its node read.
: STORAGE-RESET ( -- )
   0 LBI-SCHEME !  0 LBI-XT !  0 LBI-WIDTH !  0 LBI-EFFECT !
   0 LBI-LINEAR !
   NEW
   SGBAD-CLEAR SIG-UNRES-CLEAR
   PKRESET FAM-RESET ;

: STORAGE-PARSE? ( str -- bool ) {: s:str :}
   STORAGE-RESET
   s STR:DATA SB!  s STR:LEN SL !  0 SI !
   NEXT-SIG-TOK dup STR:LEN 0= IF drop RES-FALSE EXIT THEN
   SIG-TYPE T-RES LBI-T !
   NEXT-SIG-TOK dup STR:LEN 0 <> LBI-BAD ! drop
   SGBAD @ 0 <> LBI-BAD @ 0 <> or 0= ;

\ A scheme is a callback input only, so no storage holds one at any depth. A
\ cell's type is believed at every read, so none may hold a linear value.
: STORAGE-TERM-OK? ( -- bool )
   LBI-T @ SCHEME-TYPE? IF -1 LBI-SCHEME ! RES-FALSE EXIT THEN
   SIG-UNRES @ IF RES-FALSE EXIT THEN
   LBI-T @ XT-STORED? IF -1 LBI-XT ! RES-FALSE EXIT THEN
   LBI-T @ WIDTH-STORED? IF -1 LBI-WIDTH ! RES-FALSE EXIT THEN
   LBI-T @ EFFECT-STORED? IF -1 LBI-EFFECT ! RES-FALSE EXIT THEN
   LBI-T @ STORED-TERM-HIT 4 = IF -1 LBI-LINEAR ! RES-FALSE EXIT THEN
   LBI-T @ HIDDEN-PARAM? 0= ;

: STORAGE-RESOLVE? ( str -- bool )
   STORAGE-PARSE? 0= IF RES-FALSE EXIT THEN
   STORAGE-TERM-OK? ;

\ The allocation-certificate gate. Ordinary unification never receives this
\ authority.
: CHECKER-LAYOUT-INFO ( str -- n n bool )
   STORAGE-RESOLVE? 0= IF 0 0 RES-FALSE EXIT THEN
   LBI-T @ NOM-SCALAR? IF LBI-T @ PARAM>FAM  LBI-T @ T-WIDTH  RES-TRUE EXIT THEN
   LBI-T @ LAYOUT-PARAM? 0= IF 0 0 RES-FALSE EXIT THEN
   LBI-T @ LAYOUT-MEM-OK? 0= IF 0 0 RES-FALSE EXIT THEN
   LBI-T @ PARAM>FAM  LBI-T @ T-WIDTH  RES-TRUE ;

\ A sub-cell integer con is rejected as the direct stored type: a stored `u8`
\ would mint `( -- ^u8 )`, and cell `@` over `^u8` is rejected.
: STORAGE-SUBCELL-CON? ( n -- bool ) {: c:n :}
   c CC-U8 = c CC-U16 = or c CC-U32 = or c CC-CHAR = or ;
: STORAGE-STRUCT-CON? ( n -- bool ) {: t:n :}
   t TAG T-CON <> IF RES-FALSE EXIT THEN
   t PAY STORAGE-SUBCELL-CON? 0= ;
\ A layout pointee's variable argument passes when NLINEAR restricts it.
: STORAGE-PTR-POINTEE-OK? ( n -- bool ) {: t:n :}
   t NOM-SCALAR? IF RES-TRUE EXIT THEN
   t LAYOUT-PARAM? IF
      0 BEGIN dup t PARAM>ARGC < WHILE
         t over PARAM>ARG T-RES {: a:n :}
         a ISVAR IF a PAY NLINEAR@ 0= IF drop RES-FALSE EXIT THEN THEN
         1 +
      REPEAT drop RES-TRUE EXIT
   THEN
   t TAG T-PTR = IF t PTR>INNER T-RES RECURSE EXIT THEN
   t TAG T-CON = ;
: STORAGE-TYPED-PTR? ( n -- bool ) {: t:n :}
   t TAG T-PTR <> IF RES-FALSE EXIT THEN
   t PTR>INNER T-RES STORAGE-PTR-POINTEE-OK? ;
: STORAGE-CELL-W ( -- n bool )   \ width in CELLS
   LBI-T @ SCOPED-TYPE? IF 0 RES-FALSE EXIT THEN
   LBI-T @ TAG T-QUOT = IF 1 RES-TRUE EXIT THEN
   LBI-T @ STORAGE-STRUCT-CON? IF 1 RES-TRUE EXIT THEN
   LBI-T @ NOM-SCALAR? IF LBI-T @ T-WIDTH RES-TRUE EXIT THEN
   LBI-T @ STORAGE-TYPED-PTR? IF LBI-T @ T-WIDTH RES-TRUE EXIT THEN
   LBI-T @ LAYOUT-PARAM? 0= IF 0 RES-FALSE EXIT THEN
   LBI-T @ LAYOUT-MEM-OK? 0= IF 0 RES-FALSE EXIT THEN
   LBI-T @ T-WIDTH RES-TRUE ;

\ The cells the type read into LBI-T takes, if it may be stored.
: LBI-CELLS ( -- n bool )
   STORAGE-TERM-OK? 0= IF 0 RES-FALSE EXIT THEN
   STORAGE-CELL-W ;

: CHECKER-STORAGE-INFO ( str -- n bool )
   STORAGE-PARSE? 0= IF 0 RES-FALSE EXIT THEN
   LBI-CELLS ;

\ Admissibility for the DYNAMIC definer, in bytes, because its accessor scales
\ the index by the element width: the CHECKER-STORAGE-INFO surface plus `u8`,
\ the one sub-cell con with an accessor pair.
: STORAGE-BYTE-CON? ( n -- bool ) {: t:n :}
   t TAG T-CON <> IF RES-FALSE EXIT THEN
   t PAY CC-U8 = ;

: DYNAMIC-BYTES ( -- n bool )
   LBI-T @ STORAGE-BYTE-CON? IF 1 RES-TRUE EXIT THEN
   STORAGE-CELL-W 0= IF drop 0 RES-FALSE EXIT THEN
   CELL * RES-TRUE ;

: CHECKER-DYNAMIC-INFO ( str -- n bool )
   STORAGE-RESOLVE? 0= IF 0 RES-FALSE EXIT THEN
   DYNAMIC-BYTES ;

\ LBI-T, if the type read into it may be stored as DYNAMIC stores it. The term
\ is live until the next checker parse; its family name alone loses the
\ arguments of an applied product such as entry<n>. A `u8` element has one.
: LBI-TERM ( -- n bool )
   STORAGE-TERM-OK? 0= IF 0 RES-FALSE EXIT THEN
   DYNAMIC-BYTES 0= IF drop 0 RES-FALSE EXIT THEN
   drop LBI-T @ RES-TRUE ;

: CHECKER-STORAGE-TERM ( str -- n bool )
   STORAGE-PARSE? 0= IF 0 RES-FALSE EXIT THEN
   LBI-TERM ;

\ CHECKER-DYNAMIC-INFO's answer, false for an atom or a width the type hands
\ out as a pointee.
: ARENA-TERM-INFO ( -- n bool )
   STORAGE-TERM-OK? 0= IF 0 RES-FALSE EXIT THEN
   DYNAMIC-BYTES 0= IF RES-FALSE EXIT THEN
   LBI-T @ STORED-TERM-HIT 0 <> IF drop 0 RES-FALSE EXIT THEN
   RES-TRUE ;

: CHECKER-ARENA-INFO ( str -- n bool )
   STORAGE-PARSE? 0= IF 0 RES-FALSE EXIT THEN
   ARENA-TERM-INFO ;

: VREC-ROOM ( -- )
   VREC-ENSURE ;

: VREC-BEGIN ( str -- n ) {: s:str :}
   WRITE-WINDOW-CK
   VREC-ROOM
   VREC-N @ {: id:n :}
   s VREC-STR-COPY {: off:n len:n :}
   id 1 + VREC-N !
   off id cells VREC-NAME-A + !
   len id cells VREC-NAME-U + !
   VREC-FIELD-N @ id cells VREC-START + !
   0 id cells VREC-COUNT + !
   0 id cells VREC-TVN + !
   0 id cells VREC-RVN + !
   id ;

: VREC-FINISH ( n -- ) {: id:n :}
   VREC-FIELD-N @ id VREC-START@ - id cells VREC-COUNT + !
   VRC-TVN @ id cells VREC-TVN + !
   VRC-RVN @ id cells VREC-RVN + ! ;

: VREC-FIELD-WRAP ( str str n -- n )
   {: rec:str fld:str typ:n :}
   PARAM-SCR-N @ {: base:n :}
   rec MK-ATOM PARAM-SCR+
   fld MK-ATOM PARAM-SCR+
   typ PARAM-SCR+
   base s" field" FIELD-FAM @ MK-PARAM ;

: VREC-FIELD-STORE ( str str n -- )
   {: rec:str fld:str typ:n :}
   rec fld typ VREC-FIELD-WRAP VREC-COPY VREC-FIELD! ;

: VREC-ATOM-COPY= ( str n -- bool ) {: s:str node:n :}
   node VN.TAG@ VR-ATOM <> IF RES-FALSE EXIT THEN
   node VREC-I-STR s STR:= ;

: VREC-FIELD-NAME= ( str n -- bool ) {: s:str node:n :}
   node VN.TAG@ VR-PARAM <> IF RES-FALSE EXIT THEN
   s node 1 VN>ARG VREC-ATOM-COPY= ;   \ field name is arg[1] of field<rec,name,type>

: VREC-FIELD-DUP? ( str n -- bool ) {: s:str id:n :}
   id VREC-START@ VREC-J !
   BEGIN VREC-J @ VREC-FIELD-N @ < WHILE
      s VREC-J @ VREC-FIELD@ VREC-FIELD-NAME= IF RES-TRUE EXIT THEN
      VREC-J @ 1 + VREC-J !
   REPEAT
   RES-FALSE ;

: VREC-FIELD-BAD? ( str -- bool ) {: s:str :}
   s STR:LEN 0= IF RES-TRUE EXIT THEN
   s s" (" STR:= IF RES-TRUE EXIT THEN
   s s" \" STR:= IF RES-TRUE EXIT THEN
   s DELIM? ;

\ Why a record is rejected, 0 when it is not.
1 constant VREC-WHY-NAME     \ the name is a type already, or reserved
2 constant VREC-WHY-FIELD    \ a field's name is a delimiter, `(` or `\`
3 constant VREC-WHY-DUP      \ a field's name repeats
4 constant VREC-WHY-TYPE     \ a field's type is missing or bad
5 constant VREC-WHY-SCOPED   \ a field's type has a scoped dependency
6 constant VREC-WHY-EMPTY    \ no field

\ A rejected field is answered, not died on. VREC-AT is the byte offset in the
\ field text of the field being parsed; VREC-TYPE-A U is its type's token, empty
\ where no type follows.
variable VREC-AT
PTR-VARIABLE VREC-TYPE-A
variable VREC-TYPE-U

: VREC-REJECT ( n -- n n ) VREC-AT @ swap ;

\ Takes the token the type parser rejected as the field's type when it lies in
\ field text f; else the type's first token stays.
: VREC-BAD-TOKEN ( str -- ) {: f:str :}
   SGBAD @ 0= IF EXIT THEN
   SGBAD-U @ 0= IF EXIT THEN
   SGBAD-A @ f STR:DATA < IF EXIT THEN
   SGBAD-A @ SGBAD-U @ + f STR:DATA f STR:LEN + > IF EXIT THEN
   SGBAD-A @ VREC-TYPE-A !  SGBAD-U @ VREC-TYPE-U ! ;

: VREC-TYPE-REJECT ( str -- n n )
   VREC-BAD-TOKEN  VREC-WHY-TYPE VREC-REJECT ;

: VREC-PARSE-FIELDS ( n str str -- n n )
   {: id:n rec:str fields:str :}
   SIG-UNRES-CLEAR
   fields STR:DATA SB! fields STR:LEN SL ! 0 SI !
   PKRESET NMAP-RESET ROWMAP-RESET FAM-RESET SGBAD-CLEAR
   VREC-COPY-RESET
   fields STR:LEN VREC-AT !
   0 VREC-TYPE-U !
   BEGIN
      NEXT-SIG-TOK dup STR:LEN 0= IF drop fields STR:LEN 0 EXIT THEN
      dup STR:DATA fields STR:DATA - VREC-AT !  0 VREC-TYPE-U !
      dup VREC-FIELD-BAD? IF dup SGBAD-SYNTAX! drop VREC-WHY-FIELD VREC-REJECT EXIT THEN
      dup id VREC-FIELD-DUP? IF drop VREC-WHY-DUP VREC-REJECT EXIT THEN
      NEXT-SIG-TOK dup STR:LEN 0= IF drop drop fields VREC-TYPE-REJECT EXIT THEN
      dup dup STR:LEN VREC-TYPE-U ! STR:DATA VREC-TYPE-A !
      SIG-TYPE
      dup SCOPED-TYPE? IF
         drop drop VREC-WHY-SCOPED VREC-REJECT EXIT
      THEN
      >r rec swap r> VREC-FIELD-STORE
      SGBAD @ IF fields VREC-TYPE-REJECT EXIT THEN
   AGAIN ;

: VREC-DEFINE ( n str str -- n n )
   {: id:n rec:str fields:str :}
   id rec fields VREC-PARSE-FIELDS {: at:n why:n :}
   why 0 <> IF at why EXIT THEN
   VREC-FIELD-N @ id VREC-START@ = IF fields STR:LEN VREC-WHY-EMPTY EXIT THEN
   id VREC-FINISH
   at 0 ;

\ Registers the record, or leaves every record table as it found it and
\ answers the byte offset of the field it rejects and why.
: VREC-TRY ( str str -- n n )
   {: name:str fields:str :}
   name TYPE-RESERVED? IF 0 VREC-WHY-NAME EXIT THEN
   VREC-N @ VREC-FIELD-N @ VREC-NODE-N @ VNARG-N @ VREC-STR-U @
   {: rn:n fn:n dn:n an:n su:n :}
   name VREC-BEGIN {: id:n :}
   id name fields VREC-DEFINE {: at:n why:n :}
   why 0 <> IF rn fn dn an su VREC-REWIND THEN
   SIG-UNRES @ 0 <> why 0= and IF
      rn fn dn an su VREC-REWIND
      E-CHECKER-RECORD-UNRESOLVED throw
   THEN
   at why ;

\ CHECKER-TRY-RECORD answers VREC-TRY's offset and why it rejects the record,
\ 0 when it registered it.
: CHECKER-TRY-RECORD ( str str -- n n )
   VREC-TRY ;

\ The token of field text f that starts at byte at: a delimiter alone, else the
\ bytes up to a blank or a delimiter.
: VREC-TOKEN ( str n -- str ) {: f:str at:n :}
   at BEGIN
      dup f STR:LEN < IF f STR:DATA over + c@ dup 32 > swap SIG-DELIM-CHAR? 0= and ELSE RES-FALSE THEN
   WHILE 1 + REPEAT
   {: e:n :}
   e at = at f STR:LEN < and IF at 1 + ELSE e THEN {: end:n :}
   f STR:DATA at + end at - >str ;

\ The label of the rejected field token t: the checker reads a `(` as a
\ signature and a `\` as a comment wherever either stands.
: VREC-FIELD-LABEL ( str -- str ) {: t:str :}
   t s" (" STR:= IF s" a signature, not a name" EXIT THEN
   t s" \" STR:= IF s" a comment, not a name" EXIT THEN
   s" not a field name" ;

: VREC-OF ( str -- ) {: s:str :}
   s" ` of value record `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   96 REJECTION:EMIT1 ;

\ Writes the record of value record a's rejection why (VREC-TRY), through its
\ help, at field token t: at the name when the name is taken or the record has
\ no field, where t is not read, and at the type VREC-TRY left in VREC-TYPE-A
\ when a field's type is rejected. The caller ends it.
: CHECKER-RECORD-REJECT ( str str n -- )
   {: s:str t:str why:n :}
   s" E-BAD-DECLARATION" REJECTION:OPEN
   why VREC-WHY-NAME = IF
      s" value record `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
      s" ` names a type that already exists or a reserved name" REJECTION:EMIT-STR
      s REJECTION:AT  s" already a type or reserved" REJECTION:EMIT-STR
      REJECTION:HELP  s" give the value record a name no other type has"
      REJECTION:EMIT-STR
   THEN
   why VREC-WHY-EMPTY = IF
      s" value record `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
      s" ` has no fields" REJECTION:EMIT-STR
      s REJECTION:AT  s" no fields" REJECTION:EMIT-STR
      REJECTION:HELP
      s" list each field's name and type before `END-VALUE-RECORD`, as `x n`"
      REJECTION:EMIT-STR
   THEN
   why VREC-WHY-FIELD = IF
      96 REJECTION:EMIT1  t REJECTION:EMIT-STR
      s" ` cannot name a field of value record `" REJECTION:EMIT-STR
      s REJECTION:EMIT-STR  96 REJECTION:EMIT1
      t REJECTION:AT  t VREC-FIELD-LABEL REJECTION:EMIT-STR
      REJECTION:HELP  s" name each field with a word and give its type, as `x n`"
      REJECTION:EMIT-STR
   THEN
   why VREC-WHY-DUP = IF
      s" field `" REJECTION:EMIT-STR  t REJECTION:EMIT-STR  s VREC-OF
      s"  is declared twice" REJECTION:EMIT-STR
      t REJECTION:AT  s" declared again" REJECTION:EMIT-STR
      REJECTION:HELP  s" give each field of `" REJECTION:EMIT-STR
      s REJECTION:EMIT-STR  s" ` a name of its own" REJECTION:EMIT-STR
   THEN
   why VREC-WHY-TYPE = VREC-TYPE-U @ 0= and IF
      s" field `" REJECTION:EMIT-STR  t REJECTION:EMIT-STR  s VREC-OF
      s"  has no type" REJECTION:EMIT-STR
      t REJECTION:AT  s" no type follows" REJECTION:EMIT-STR
      REJECTION:HELP  s" write a declared type after the field's name, as `"
      REJECTION:EMIT-STR  t REJECTION:EMIT-STR  s"  n`" REJECTION:EMIT-STR
   THEN
   why VREC-WHY-TYPE = VREC-TYPE-U @ 0 > and IF
      s" field `" REJECTION:EMIT-STR  t REJECTION:EMIT-STR  s VREC-OF
      s"  has an unknown or malformed type" REJECTION:EMIT-STR
      VREC-TYPE-A @ VREC-TYPE-U @ >str REJECTION:AT  s" not a valid type" REJECTION:EMIT-STR
      REJECTION:HELP  s" write a declared type after the field's name, as `"
      REJECTION:EMIT-STR  t REJECTION:EMIT-STR  s"  n`" REJECTION:EMIT-STR
   THEN
   why VREC-WHY-SCOPED = IF
      s" field `" REJECTION:EMIT-STR  t REJECTION:EMIT-STR  s VREC-OF
      s"  has a type with a scoped dependency" REJECTION:EMIT-STR
      VREC-TYPE-A @ VREC-TYPE-U @ >str REJECTION:AT  s" scoped type" REJECTION:EMIT-STR
      REJECTION:HELP  s" give the field a type that names no callback scope"
      REJECTION:EMIT-STR
   THEN ;

\ VALUE-RECORD's registrar: a bad record is rejected at the field at fault, or
\ at the record's name.
: CHECKER-DEFRECORD ( str str -- )
   {: name:str fields:str :}
   name fields VREC-TRY {: at:n why:n :}
   why 0= IF EXIT THEN
   name  fields at VREC-TOKEN  why CHECKER-RECORD-REJECT
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Structured internal effects. Textual signatures are source-boundary input
\ only; checker-owned token semantics construct rows directly.
: STEP-TYPE-OUT ( n -- ) {: t:n :}
   FRESH MK-ROW {: rest:n :}
   rest
   t rest MK-PUSH
   CHECKER-STEP ;

: STEP-TYPE-IN ( n -- ) {: t:n :}
   FRESH MK-ROW {: rest:n :}
   t rest MK-PUSH
   rest CHECKER-STEP ;

: STEP-TYPE2-IN ( n n -- ) {: a:n b:n :}
   FRESH MK-ROW {: rest:n :}
   a rest MK-PUSH
   b swap MK-PUSH
   rest CHECKER-STEP ;

: STEP-N-IN ( -- )
   CC-N MK-CON STEP-TYPE-IN ;

: STEP-N-OUT ( -- )
   CC-N MK-CON STEP-TYPE-OUT ;

: STEP-R-OUT ( -- )
   CC-R MK-CON STEP-TYPE-OUT ;

: STEP-BOOL-IN ( -- )
   CC-BOOL MK-CON STEP-TYPE-IN ;

: STEP-NN-IN ( -- )
   CC-N MK-CON CC-N MK-CON STEP-TYPE2-IN ;

SCRATCH{
variable QCON-N
variable QCON-RN
}SCRATCH

: QCON-ADD ( n -- ) {: id:n :}
   0 BEGIN dup QCON-N @ < WHILE
      dup cells QCON-IDS + @ id = IF drop EXIT THEN
      1 +
   REPEAT drop
   QCON-N @ 1 + TV-ENSURE
   id QCON-N @ cells QCON-IDS + !
   id TVK@ QCON-N @ cells QCON-KINDS + !
   id NLINEAR@ Q-FLAG>N QCON-N @ cells QCON-NLIN + !
   QCON-N @ 1 + QCON-N ! ;

: QCON-RADD ( n -- ) {: id:n :}
   \ Callback tails are instantiated at use; only declared generic rows belong
   \ to the retained contract.
   id TVK@ TVK-ANY <> IF EXIT THEN
   0 BEGIN dup QCON-RN @ < WHILE
      dup cells QCON-RIDS + @ id = IF drop EXIT THEN
      1 +
   REPEAT drop
   QCON-RN @ 1 + TV-ENSURE
   id QCON-RN @ cells QCON-RIDS + !
   QCON-RN @ 1 + QCON-RN ! ;

: QCON-WALK ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT
   THEN
   dup TAG S-ROW = IF PAY QCON-RADD EXIT THEN drop
   t T-RES {: x:n :}
   x ISVAR IF x PAY QCON-ADD EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-FORALL = IF x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN  TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN  TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
   THEN ;

: QCON-BEGIN ( n -- )
   0 QCON-N !  0 QCON-RN !  TWALK-RESET QCON-WALK ;

: QCON-ROW-OK? ( -- bool )
   0 BEGIN dup QCON-RN @ < WHILE
      dup cells QCON-RIDS + @ MK-ROW R-RES {: root:n :}
      root ISROW 0= IF drop RES-FALSE EXIT THEN
      0 BEGIN 2dup swap < WHILE
         dup cells QCON-RIDS + @ MK-ROW R-RES root = IF 2drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
      1 +
   REPEAT drop RES-TRUE ;

: QCON-OK? ( -- bool )
   0 BEGIN dup QCON-N @ < WHILE
      dup cells QCON-IDS + @ MK-VAR T-RES {: root:n :}
      root ISVAR 0= IF drop RES-FALSE EXIT THEN
      dup cells QCON-KINDS + @ root PAY TVK@ TVK-MEET
      over cells QCON-KINDS + @ <> IF drop RES-FALSE EXIT THEN
      root PAY NLINEAR@  over cells QCON-NLIN + @ 0=  and IF
         drop MD-IS-STORED MDIAG! RES-FALSE EXIT
      THEN
      0 BEGIN 2dup swap < WHILE
         dup cells QCON-IDS + @ MK-VAR T-RES root = IF 2drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
      1 +
   REPEAT drop QCON-ROW-OK? ;

: STEP-FETCH ( -- )
   FRESH MK-VAR FRESH MK-ROW {: t:n rest:n :}
   t PAY TVK-CELL!
   t MK-PTR rest MK-PUSH
   t rest MK-PUSH
   RECORDED-STEP ;

: STEP-STORE ( -- )
   FRESH MK-VAR FRESH MK-ROW {: t:n rest:n :}
   t PAY TVK-CELL!
   t rest MK-PUSH
   t MK-PTR swap MK-PUSH
   rest RECORDED-STEP ;

: STEP-ATOMIC-CAS ( -- )
   FRESH MK-VAR FRESH MK-ROW {: t:n rest:n :}
   t PAY TVK-CELL!
   t rest MK-PUSH
   t swap MK-PUSH
   t MK-PTR swap MK-PUSH
   t rest MK-PUSH RECORDED-STEP ;

\ The boot holds the grammar's effects a product starts with; a load grows the
\ store on demand.
$1000 constant USIGS-INIT-CAP
$10000 constant USIGS-GRAIN
create USIGS-BOOT USIGS-INIT-CAP allot
PERSISTED-PTR-VARIABLE USIGS-P   variable USIGS-CAP-U   variable UEND
USIGS-BOOT USIGS-P !   USIGS-INIT-CAP USIGS-CAP-U !
variable USIGS-USER-OFF
variable CHK-CAND

\ Per-symbol effect-record index state. USX-GEN is the mapping generation it was
\ built at; USX-HI is the UEND it was last exact at; USX-BASE is the store its
\ offsets were read against. An image holds them at 0: generation 0 is never
\ HIDX-GEN's, and a null base is no store's.
SCRATCH{
variable USX-GEN   variable USX-HI
PTR-VARIABLE USX-BASE
\ The same three for the no-return/control-flag store.
variable NRX-GEN   variable NRX-HI
PTR-VARIABLE NRX-BASE
\ The node-intern index's store stamp. Its entries are store offsets, so a
\ verbatim relocation changes only the address. Read through a cell-indexed
\ ptr-field view so the nested pointer role survives the fetch.
PTR-VARIABLE UIX-BASE
PTR-VARIABLE CHX-BASE
\ The effect-cache owner: the store its memo cells were read against.
PTR-VARIABLE HIDX-EFF-BASE
variable CHX-HI
}SCRATCH

: USIGS ( -- ^u8 ) USIGS-P @ ;

: UIX-BASE-FIELD ( -- ^^u8 )
   UIX-BASE 0 ptr-field ;

: UIX-BASE@ ( -- ^u8 )
   UIX-BASE-FIELD @ ;

: UIX-BASE! ( ^u8 -- )
   UIX-BASE-FIELD ! ;

: CHX-BASE@ ( -- ^u8 ) CHX-BASE 0 ptr-field @ ;
: CHX-BASE! ( ^u8 -- ) CHX-BASE 0 ptr-field ! ;

: USX-BASE-FIELD ( -- ^^u8 )
   USX-BASE 0 ptr-field ;

: USX-BASE@ ( -- ^u8 )
   USX-BASE-FIELD @ ;

: USX-BASE! ( ^u8 -- )
   USX-BASE-FIELD ! ;

: HIDX-EFF-BASE-FIELD ( -- ^^u8 )
   HIDX-EFF-BASE 0 ptr-field ;

: HIDX-EFF-BASE@ ( -- ^u8 )
   HIDX-EFF-BASE-FIELD @ ;

: HIDX-EFF-BASE! ( ^u8 -- )
   HIDX-EFF-BASE-FIELD ! ;

\ USIGS is a byte-addressed store (^u8), but its head cell holds a real cell
\ value the checker metadata writes with `!`.
: USIGS-CELL-AT ( n -- ^n )
   USIGS swap + CELL-VIEW ;

: USIGS-HEAD ( -- ^n )
   0 USIGS-CELL-AT ;

0 USIGS-USER-OFF !
0 CHK-CAND !

\ Staged lowering fails closed for a parametric multi-cell construct or
\ constructor: lowering keys pads off the declared family width, which is wrong
\ for a wide instantiation. A CHECK-CANDIDATE probe still certifies the type.
: CONSTRUCT-WIDE-STAGED-REJECT ( -- )
   CHK-CAND @ 0 <> IF EXIT THEN
   MD-CONSTRUCT-WIDE MDIAG!  0 OK !  -1 FAILSET ! ;

: USIGS-ROUND-CAP {: need :}
   need 1 - USIGS-GRAIN / 1 + USIGS-GRAIN * ;

\ ---- navigation: where a named declaration was written ----------------------
variable DL-ON   variable DL-VISIT   variable DL-START   variable DL-END
PTR-VARIABLE DL-NA   variable DL-NU    \ the armed name, until DL-TAKE copies it
variable DL-NEW                        \ offset+1 of the record E-ADD-EFFECT built last
PTR-VARIABLE DL-P   variable DL-CAP   variable DL-N      \ DECL-LOCS, in rows
PTR-VARIABLE DLB-P  variable DLB-CAP  variable DLB-N     \ their names: cells, bytes
PTR-VARIABLE PU-P   variable PU-CAP   variable PU-N      \ pending uses, in rows
6 constant DL-ROW                      \ record offset, visit, start, end, name offset, length
7 constant PU-ROW                      \ use start, end, record offset, symbol, visit, start, end

: NAV-CELL ( ^^n n n -- ^n )
   {: pv:^ i:n row:n :}
   pv @ i row * cells + ;

: NAV-CLEAR ( -- )
   0 DL-N !  0 DLB-N !  0 PU-N !  0 DL-NEW ! ;

: CHECKER-DECL-AT! ( str n n n -- )
   {: name:str visit:n start:n end:n :}
   name STR:DATA DL-NA !  name STR:LEN DL-NU !
   visit DL-VISIT !  start DL-START !  end DL-END !  1 DL-ON ! ;

: CHECKER-DECL-AT-OFF ( -- )
   0 DL-ON !  NULL-PTR DL-NA !  0 DL-NU ! ;

: DL-ROW-OFF ( n -- n )
   {: i:n :}
   DL-P i DL-ROW NAV-CELL @ ;

\ Room for U more name bytes; the names may move.
: DLB-ROOM ( n -- )
   {: u:n :}
   DLB-P DLB-CAP DLB-N @ u + CELL + 1 - CELL / 1 ARENA-ROWS-ENSURE ;

: DLB-ADD ( str -- n )
   {: s:str :}
   s STR:LEN DLB-ROOM
   DLB-N @ {: off:n :}
   s STR:DATA  DLB-P @ off +  s STR:LEN >span ARENA-COPY
   off s STR:LEN + DLB-N !
   off ;

\ Records only append above the rows a rewind kept, so the table stays
\ ascending; a row out of order is a lost truncation.
: DL-ROW+ ( n n n n n n -- )
   {: off:n visit:n start:n end:n noff:n nu:n :}
   DL-N @ 0 > IF
      DL-N @ 1 - DL-ROW-OFF off >= IF
         s" checker: declaration location out of record order" EXIT-STATUS:INTERNAL die
      THEN
   THEN
   DL-P DL-CAP DL-N @ 1 + DL-ROW ARENA-ROWS-ENSURE
   DL-P DL-N @ DL-ROW NAV-CELL {: p:^ :}
   off p !  visit p CELL + !  start p 2 cells + !  end p 3 cells + !
   noff p 4 cells + !  nu p 5 cells + !
   DL-N @ 1 + DL-N ! ;

: DL-ROW-NAMED ( n str n n n -- )
   {: rec1:n s:str visit:n start:n end:n :}
   s DLB-ADD {: noff:n :}
   rec1 1 - visit start end noff s STR:LEN DL-ROW+ ;

\ A generated registration runs between NAV-PAUSE and NAV-RESUME so it does
\ not take the location armed for the statement that generates it.
: NAV-PAUSE ( -- n n )
   DL-ON @  DL-NEW @  0 DL-ON !  0 DL-NEW ! ;

: NAV-RESUME ( n n -- )
   DL-NEW !  DL-ON ! ;

\ Rows for records at or above offset N belong to a rewound store, and so do
\ their names: each row's are the ones appended after the row before's.
: DL-TRUNCATE ( n -- )
   {: n:n :}
   BEGIN DL-N @ 0 > IF DL-N @ 1 - DL-ROW-OFF n >= ELSE RES-FALSE THEN WHILE
      DL-N @ 1 - DL-N !
      DL-P DL-N @ DL-ROW NAV-CELL 4 cells + @ DLB-N !
   REPEAT ;

: PU-MOVE ( n n -- )
   {: from:n to:n :}
   PU-P from PU-ROW NAV-CELL {: src:^ :}
   PU-P to PU-ROW NAV-CELL {: dst:^ :}
   PU-ROW 0 ?do src i cells + @  dst i cells + ! loop ;

\ A primitive has no record; its offset is -1 and survives a store rewind.
: PU-TRUNCATE ( n -- )
   {: n:n :}
   0 PU-N @ 0 ?do                          \ the count kept so far
      PU-P i PU-ROW NAV-CELL 2 cells + @ n < IF  i over PU-MOVE  1 +  THEN
   loop
   PU-N ! ;

\ DL-SEEK halves [lo, hi) to the first row whose offset is not below OFF.
: DL-SEEK ( n -- n )
   {: off:n :}
   0 DL-N @
   BEGIN 2dup < WHILE
      2dup + 2 /  dup DL-ROW-OFF off < IF rot drop 1 + swap ELSE nip THEN
   REPEAT drop ;

: DL-AT ( n -- n n n bool )
   {: i:n :}
   DL-P i DL-ROW NAV-CELL {: p:^ :}
   p CELL + @  p 2 cells + @  p 3 cells + @  RES-TRUE ;

: DL-NAME-AT ( n -- n n )
   {: i:n :}
   DL-P i DL-ROW NAV-CELL {: p:^ :}
   p 4 cells + @  p 5 cells + @ ;

: DL-NAME$ ( n -- str )            \ borrowed until the next row
   DL-NAME-AT {: off:n u:n :}
   DLB-P @ off +  u >str ;

: DL-ROW-OF ( n -- n bool )
   {: rec1:n :}
   rec1 0= IF 0 RES-FALSE EXIT THEN
   rec1 1 - DL-SEEK {: i:n :}
   i DL-N @ >= IF 0 RES-FALSE EXIT THEN
   i  i DL-ROW-OFF rec1 1 - = ;

: CHECKER-REC-DECL-AT ( n -- n n n bool )
   DL-ROW-OF IF DL-AT EXIT THEN
   drop 0 0 0 RES-FALSE ;

EXPORT CHECKER-EFFECT-AUTHORITY:RECOVERY-START

: USIGS-CLEAR ( -- )
   NAV-CLEAR                      \ no location or pending use outlives the store
   0 USX-GEN !                    \ every record the index points at is being dropped
   0 RECOVERY-START
   NULL-PTR CHX-BASE! 0 CHX-HI !
   0 UEND !
   0 USIGS-HEAD ! ;

USIGS-CLEAR

\ No address into the store survives a grow: a record being built is held as its
\ offset and atom and param terms keep their names in TERM-NAMES.
: USIGS-GROW {: need :}
   need USIGS-CAP-U @ 2 * max USIGS-ROUND-CAP {: cap:n :}
   USIGS {: old:^ :}
   USIGS-P USIGS-CAP-U @ cap GROW
   USIGS {: next:^ :}
   \ Carry only a valid stamp: an invalidation must survive a grow. Any other
   \ stamp is dropped: the abandoned address may be mapped again.
   old CHX-BASE@ = IF next ELSE NULL-PTR THEN CHX-BASE!
   old UIX-BASE@ = IF next ELSE NULL-PTR THEN UIX-BASE!
   NULL-PTR USX-BASE!   NULL-PTR HIDX-EFF-BASE!
   cap USIGS-CAP-U ! ;

: USIGS-ENSURE {: need :}
   need USIGS-CAP-U @ <= IF exit THEN
   need USIGS-GROW ;

: UB! {: c :}  c USIGS UEND @ + c!  UEND @ 1 + UEND ! ;

: UBS ( str -- ) {: s:str :}
   0 BEGIN
      dup s STR:LEN <
   WHILE
      dup s STR:DATA + c@ UB!
      1 +
   REPEAT drop ;

: UALIGN 7 + $FFFFFFFFFFFFFFF8 and ;

: U!+ ( n -- ) {: x:n :}
   x UEND @ USIGS-CELL-AT !
   UEND @ CELL + UEND ! ;

: UTERM! 0 UEND @ USIGS-CELL-AT ! ;

: USIGS-USER ( -- ^u8 )
   USIGS USIGS-USER-OFF @ + ;

\ SYM-CAP is a live power-of-2 cap. PKG-A/NAME-A hold offsets into SYM-STR, so
\ moving the pool changes only its base.
$40 constant SYM-CAP-INIT
variable SYM-CAP-V   SYM-CAP-INIT SYM-CAP-V !
: SYM-CAP ( -- n ) SYM-CAP-V @ ;
global
0 constant SYM-GLOBAL
1 constant SYM-PRIVATE
2 constant SYM-PUBLIC
private

$0 constant SYM-PKG-A-OFF
$8 constant SYM-PKG-U-OFF
$10 constant SYM-NAME-A-OFF
$18 constant SYM-NAME-U-OFF
$20 constant SYM-VIS-OFF
$28 constant SYM-REC
: SYM.PKG-A ( ^u8 -- ^n )
   SYM-PKG-A-OFF + CELL-VIEW ;

: SYM.PKG-U ( ^u8 -- ^n )
   SYM-PKG-U-OFF + CELL-VIEW ;

: SYM.NAME-A ( ^u8 -- ^n )
   SYM-NAME-A-OFF + CELL-VIEW ;

: SYM.NAME-U ( ^u8 -- ^n )
   SYM-NAME-U-OFF + CELL-VIEW ;

: SYM.VIS ( ^u8 -- ^n )
   SYM-VIS-OFF + CELL-VIEW ;

create SYMS-BOOT SYM-CAP-INIT SYM-REC * allot
PERSISTED-PTR-VARIABLE SYMS-P     SYMS-BOOT SYMS-P !
variable SYM-N
variable SYM-ID

: SYMS ( -- ^u8 ) SYMS-P @ ;

1 SYM-N !

: SYM-ROW ( n -- ^u8 )
   SYM-REC * SYMS + ;

: SYM-PKG-A-FIELD ( n -- ^n )
   SYM-ROW SYM.PKG-A ;

: SYM-NAME-A-FIELD ( n -- ^n )
   SYM-ROW SYM.NAME-A ;

: SYM-PKG$ ( n -- str )
   dup SYM-PKG-A-FIELD @ SYM-STR swap +
   swap SYM-ROW SYM.PKG-U @ >str ;

: SYM-NAME$ ( n -- str )
   dup SYM-NAME-A-FIELD @ SYM-STR swap +
   swap SYM-ROW SYM.NAME-U @ >str ;

: SYM-STR-GROW ( n -- ) {: need:n :}
   need SYM-STR-CAP-V @ 2 * max {: nc:n :}
   SYM-STR-P SYM-STR-CAP-V @ nc GROW
   nc SYM-STR-CAP-V ! ;

: SYM-STR-ENSURE ( n -- ) {: add:n :}
   add SYM-STR-CAP-V @ SYM-STR-U @ - <= IF exit THEN
   SYM-STR-U @ add + SYM-STR-GROW ;

\ A span inside the store is a stored, folded name: a copy would keep it twice,
\ and a growth during the copy would read the abandoned pool.
: SYM-COPY-FOLD ( str -- n n ) {: s:str :}
   s STR:DATA NULL-PTR - SYM-STR NULL-PTR - - {: at:n :}
   s STR:LEN 0 > at 0 >= and at s STR:LEN + SYM-STR-U @ <= and IF at s STR:LEN EXIT THEN
   s STR:LEN SYM-STR-ENSURE
   SYM-STR-U @ {: off:n :}
   SYM-STR off + {: dst:^ :}
   s STR:LEN 0 ?do s STR:DATA i + c@ STR:ASCII-LOWER dst i + c! loop
   SYM-STR-U @ s STR:LEN + SYM-STR-U !
   off s STR:LEN ;

;package
package CHECKER-REG
\ Cell rows whose pointer cells hold byte addresses.
CAST: REG-PTR-CELLS ( ^u8 -- ^^u8 )
;package
package CHECK

: SYM-MATCH? ( str n str n -- bool )
   {: pkg:str vis:n name:str id:n :}
   id SYM-ROW SYM.VIS @ vis <> IF RES-FALSE EXIT THEN
   id SYM-PKG$ pkg STR:=CI 0= IF RES-FALSE EXIT THEN
   id SYM-NAME$ name STR:=CI ;

\ --- symbol hash index and current-state cache
0 constant HT-BKT
1 constant HT-NEXT
2 constant HT-EFF-V
3 constant HT-EFF-E
4 constant HT-CTL-V
5 constant HT-CTL-E
6 constant HT-DFR-V
7 constant HT-DFR-E
8 constant HT-PRM-V
9 constant HT-PRM-E
\ HT-USX is no epoch-memoized answer: it is the per-symbol head of the USIGS
\ user region (offset+1 of the newest effect record, 0 for none).
10 constant HT-USX
\ HT-NRX is the same kind of head for the no-return/control-flag store: offset+1
\ of the newest NORETS entry for the symbol, 0 when it has none.
11 constant HT-NRX
global
\ HT-SVX belongs to the variant store: the FIRST variant id (+1) whose
\ generated constructor is that symbol.
12 constant HT-SVX
\ HT-MBX belongs to the family and field stores: the generic member whose
\ generated word is that symbol.
13 constant HT-MBX
private
\ The package-only chains share spellings across visibility and name keys.
\ They contain every live symbol, so the same LIFO retirement removes them.
14 constant HT-PKG-BKT
15 constant HT-PKG-NEXT
\ The name-only chains reuse folded name bytes across package and visibility
\ keys. Every row is linked so a scope can retire its rows newest-first.
16 constant HT-NAME-BKT
17 constant HT-NAME-NEXT
18 constant HIDX-TABLES
PTR-VARIABLE HIDX-MEM
\ HIDX-GEN counts the times this mapping was dropped or re-laid-out. Starts at 1
\ so a never-built index recorded as 0 can never look current.
variable HIDX-GEN
\ The index rests invalid in an image. The effect owner rests unbound, so an
\ image bakes no store address through it.
SCRATCH{
variable HIDX-MEM-U    \ the mapping's bytes: SYM-GROW changes SYM-CAP before it drops it
variable HIDX-VALID
variable HIDX-EPOCH
variable HIDX-EFF-HI
variable HIDX-CTL-HI
variable HIDX-DFR-HI    \ max DFER-END a cached defer answer depends on (rollback sync)
variable HIDX-DFR-FULL  \ the epoch whose defer answers cover every row (DFER-FILL)
variable HIDX-H
variable HIDX-I
variable HIDX-CUR
}SCRATCH

\ A plain variable @ yields a bare cell value, so the base is read through a
\ cell-indexed ptr-field view to preserve the nested pointer role.
: HIDX-MEM-FIELD ( -- ^^n )
   HIDX-MEM 0 ptr-field ;

: HIDX-MEM@ ( -- ^n )
   HIDX-MEM-FIELD @ ;

: HIDX-MEM! ( ^n -- )
   HIDX-MEM-FIELD ! ;

1 HIDX-GEN !

: HIDX-GEN+ ( -- )
   HIDX-GEN @ 1 + HIDX-GEN ! ;

\ Unmapping drops the HT-USX, HT-NRX, HT-SVX and HT-MBX indexes that live in
\ it, so this is the one place HIDX-GEN moves.
: HIDX-MEM-CLEAR ( -- )
   HIDX-GEN+
   HIDX-MEM@ HIDX-MEM-U @ ARENA-UNMAP  0 HIDX-MEM-U !
   NULL-PTR HIDX-MEM! ;

HIDX-MEM-CLEAR

: HIDX-CELL ( n n -- ^n ) {: slot:n tbl:n :}
   tbl SYM-CAP * slot + cells HIDX-MEM@ + ;

: HIDX-H+ ( n -- )
   STR:ASCII-LOWER HIDX-H @ FNV:STEP HIDX-H ! ;

: HIDX-H$ ( str -- ) {: s:str :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ HIDX-H+
      1 +
   repeat drop ;

: HIDX-HASH ( str n str -- n ) {: pkg:str vis:n name:str :}
   FNV:BASIS HIDX-H !
   pkg HIDX-H$
   vis HIDX-H+
   name HIDX-H$
   HIDX-H @ SYM-CAP 1 - and ;

: HIDX-BKT ( n -- ^n )
   HT-BKT HIDX-CELL ;

: HIDX-STR-BKT ( str n -- ^n ) {: s:str tbl:n :}
   FNV:BASIS HIDX-H ! s HIDX-H$
   HIDX-H @ SYM-CAP 1 - and tbl HIDX-CELL ;

: HIDX-PKG-BKT ( str -- ^n )
   HT-PKG-BKT HIDX-STR-BKT ;

: HIDX-NAME-BKT ( str -- ^n )
   HT-NAME-BKT HIDX-STR-BKT ;

: HIDX-ROW-HASH ( n -- n ) {: id:n :}
   id SYM-PKG$ id SYM-ROW SYM.VIS @ id SYM-NAME$ HIDX-HASH ;

: HIDX-EP0 ( n -- ) {: id:n :}
   0 id HT-EFF-E HIDX-CELL ARENA-CELL!
   0 id HT-CTL-E HIDX-CELL ARENA-CELL!
   0 id HT-DFR-E HIDX-CELL ARENA-CELL!
   0 id HT-PRM-E HIDX-CELL ARENA-CELL! ;

: HIDX-SYM+ ( n -- ) {: id:n :}
   id HIDX-EP0
   id HIDX-ROW-HASH HIDX-BKT {: b:^ :}
   b @ id HT-NEXT HIDX-CELL !
   id b !
   id SYM-PKG$ HIDX-PKG-BKT {: pb:^ :}
   pb @ id HT-PKG-NEXT HIDX-CELL !
   id pb !
   id SYM-NAME$ HIDX-NAME-BKT {: nb:^ :}
   nb @ id HT-NAME-NEXT HIDX-CELL !
   id nb ! ;

: HIDX-SYM-POP ( n -- ) {: id:n :}
   id HIDX-ROW-HASH HIDX-BKT {: b:^ :}
   b @ id <> IF s" checker: symbol index corrupt" EXIT-STATUS:INTERNAL die THEN
   id HT-NEXT HIDX-CELL @ b !
   id SYM-PKG$ HIDX-PKG-BKT {: pb:^ :}
   pb @ id <> IF s" checker: package index corrupt" EXIT-STATUS:INTERNAL die THEN
   id HT-PKG-NEXT HIDX-CELL @ pb !
   id SYM-NAME$ HIDX-NAME-BKT {: nb:^ :}
   nb @ id <> IF s" checker: name index corrupt" EXIT-STATUS:INTERNAL die THEN
   id HT-NAME-NEXT HIDX-CELL @ nb ! ;

\ Pops rows [n, SYM-N) before a scope restores SYM-N.
: HIDX-SYMS-RETIRE {: keep:n :}
   HIDX-VALID @ 0= IF EXIT THEN
   SYM-N @ 1 -
   begin dup keep >= while
      dup HIDX-SYM-POP
      1 -
   repeat drop ;

: HIDX-EPOCH+ ( -- )
   HIDX-EPOCH @ 1 + HIDX-EPOCH !
   0 HIDX-EFF-HI !
   0 HIDX-CTL-HI !
   0 HIDX-DFR-HI ! ;

: HIDX-EFF-SYNC
   UEND @ HIDX-EFF-HI @ <
   USIGS HIDX-EFF-BASE@ <> or IF
      HIDX-EPOCH+
      USIGS HIDX-EFF-BASE!
   THEN ;

: HIDX-ALLOC ( -- )
   SYM-CAP HIDX-TABLES * cells {: u:n :}
   u map-anon 0 <> IF drop u s" the checker's symbol index" REJECTION:MAP-PASS THEN
   HIDX-MEM!  u HIDX-MEM-U ! ;

\ Every invalidation drops the mapping, so a build maps fresh zeroed rows.
: HIDX-BUILD ( -- )
   HIDX-ALLOC
   1 HIDX-I !
   begin HIDX-I @ SYM-N @ < while
      HIDX-I @ HIDX-SYM+
      HIDX-I @ 1 + HIDX-I !
   repeat
   HIDX-EPOCH+
   -1 HIDX-VALID ! ;

: HIDX-ENSURE ( -- )
   HIDX-VALID @ 0= IF HIDX-BUILD THEN ;

: HIDX@ ( n n n -- n bool ) {: id:n vt:n et:n :}
   id et HIDX-CELL @ HIDX-EPOCH @ = 0= IF 0 RES-FALSE EXIT THEN
   id vt HIDX-CELL @ RES-TRUE ;

: HIDX! ( n n n n -- ) {: v:n id:n vt:n et:n :}
   v id vt HIDX-CELL ARENA-CELL!
   HIDX-EPOCH @ id et HIDX-CELL ! ;

: HIDX-B@ ( n n n -- bool bool ) {: id:n vt:n et:n :}
   id et HIDX-CELL @ HIDX-EPOCH @ = 0= IF RES-FALSE RES-FALSE EXIT THEN
   id vt HIDX-CELL @ 0 <> RES-TRUE ;

: HIDX-B! ( bool n n n -- ) {: v:bool id:n vt:n et:n :}
   v IF -1 ELSE 0 THEN id vt HIDX-CELL !
   HIDX-EPOCH @ id et HIDX-CELL ! ;

: HIDX-EFF@ ( n -- n bool ) HT-EFF-V HT-EFF-E HIDX@ ;
: HIDX-EFF! ( n n -- ) HT-EFF-V HT-EFF-E HIDX! ;
: HIDX-CTL@ ( n -- n bool ) HT-CTL-V HT-CTL-E HIDX@ ;
: HIDX-CTL! ( n n -- ) HT-CTL-V HT-CTL-E HIDX! ;
: HIDX-DFR@ ( n -- bool bool ) HT-DFR-V HT-DFR-E HIDX-B@ ;
: HIDX-DFR! ( bool n -- ) HT-DFR-V HT-DFR-E HIDX-B! ;
: HIDX-PRM@ ( n -- n bool ) HT-PRM-V HT-PRM-E HIDX@ ;
: HIDX-PRM! ( n n -- ) HT-PRM-V HT-PRM-E HIDX! ;

: HIDX-EFF-DEP+ ( n -- )
   HIDX-EFF-HI @ max HIDX-EFF-HI ! ;

: HIDX-CTL-DEP+ ( n -- )
   HIDX-CTL-HI @ max HIDX-CTL-HI ! ;

: HIDX-DFR-DEP+ ( n -- )
   HIDX-DFR-HI @ max HIDX-DFR-HI ! ;

: SYM-FIND ( str n str -- n bool ) {: pkg:str vis:n name:str :}
   HIDX-ENSURE
   pkg vis name HIDX-HASH HIDX-BKT @ HIDX-CUR !
   begin HIDX-CUR @ 0 <> while
      pkg vis name HIDX-CUR @ SYM-MATCH? IF HIDX-CUR @ RES-TRUE EXIT THEN
      HIDX-CUR @ HT-NEXT HIDX-CELL @ HIDX-CUR !
   repeat
   0 RES-FALSE ;

: SYM-PKG-INTERN ( str -- n n ) {: s:str :}
   s STR:LEN 0= IF 0 0 EXIT THEN
   HIDX-ENSURE
   s HIDX-PKG-BKT @
   begin dup 0 <> while
      dup SYM-PKG$ s STR:=CI IF SYM-PKG-A-FIELD @ s STR:LEN EXIT THEN
      HT-PKG-NEXT HIDX-CELL @
   repeat drop
   s SYM-COPY-FOLD ;

: SYM-PKG! ( str n -- ) {: s:str id:n :}
   s SYM-PKG-INTERN {: off:n len:n :}
   off id SYM-PKG-A-FIELD !
   len id SYM-ROW SYM.PKG-U ! ;

: SYM-NAME-INTERN ( str -- n n ) {: s:str :}
   HIDX-ENSURE
   s HIDX-NAME-BKT @
   begin dup 0 <> while
      dup SYM-NAME$ s STR:=CI IF SYM-NAME-A-FIELD @ s STR:LEN EXIT THEN
      HT-NAME-NEXT HIDX-CELL @
   repeat drop
   s SYM-COPY-FOLD ;

: SYM-NAME! ( str n -- ) {: s:str id:n :}
   s SYM-NAME-INTERN {: off:n len:n :}
   off id SYM-NAME-A-FIELD !
   len id SYM-ROW SYM.NAME-U ! ;

: SYM-SET ( str n str n -- ) {: pkg:str vis:n name:str id:n :}
   pkg id SYM-PKG!
   name id SYM-NAME!
   vis id SYM-ROW SYM.VIS ! ;

: SYM-CAP-NEXT ( n -- n ) {: need:n :}
   SYM-CAP-V @ BEGIN dup need < WHILE 2 * REPEAT ;

: SYM-GROW ( n -- ) {: need:n :}
   need SYM-CAP-NEXT {: nc:n :}
   SYMS-P SYM-CAP-V @ SYM-REC * nc SYM-REC * GROW
   nc SYM-CAP-V !
   HIDX-MEM-CLEAR   0 HIDX-VALID !
   HIDX-EPOCH+ ;

EXPORT POINTER-STORAGE:DATA-CELL
: PTR-CELL ( n -- ^^u8 ) ROW.PTR @ DATA-OFF DATA-CELL ;


: ROW-BYTES ( n n -- n )
   {: row:n units:n :}
   units row ROW.BYTES @ * ;


: FRESH-ARENA ( n -- ^u8 )
   {: bytes:n :}
   bytes 0= IF NULL-PTR EXIT THEN
   bytes ARENA-ALLOC ;


: SAVE-ROW ( n -- )
   {: row:n :}
   row PTR-CELL @ row ROW.SAVED-PTR !
   row ROW.CAP @ CELL-VIEW @ row ROW.SAVED-CAP !
   row COUNTED? IF row ROW.COUNT @ CELL-VIEW @ row ROW.SAVED-COUNT ! THEN ;


: FRESH-ROW ( n -- )
   {: row:n :}
   row row ROW.SAVED-CAP @ ROW-BYTES FRESH-ARENA {: dst:^ :}
   row row ROW.PREFIX @ ROW-BYTES CELL + 1- CELL / {: n:n :}
   row ROW.SAVED-PTR @ dst n ARENA-CELLS-COPY
   dst row PTR-CELL !
   row COUNTED? IF row ROW.PREFIX @ row ROW.COUNT @ CELL-VIEW ! THEN ;


\ A store that grew in the build has its own pointer and capacity by now.
: DROP-ROW ( n -- )
   {: row:n :}
   row PTR-CELL @  row row ROW.CAP @ CELL-VIEW @ ROW-BYTES  ARENA-UNMAP ;


: RESTORE-ROW ( n -- )
   {: row:n :}
   row ROW.SAVED-PTR @ row PTR-CELL !
   row ROW.SAVED-CAP @ row ROW.CAP @ CELL-VIEW !
   row COUNTED? IF row ROW.SAVED-COUNT @ row ROW.COUNT @ CELL-VIEW ! THEN
   NULL-PTR row ROW.SAVED-PTR !
   0 row ROW.SAVED-CAP !
   0 row ROW.SAVED-COUNT ! ;


: SAVE-CELL ( n -- )
   {: row:n :}
   row CELL-ROW.CELL @ CELL-VIEW @ row CELL-ROW.SAVED ! ;


: FRESH-CELL ( n -- )
   {: row:n :}
   row CELL-ROW.VALUE @ row CELL-ROW.CELL @ CELL-VIEW ! ;


: RESTORE-CELL ( n -- )
   {: row:n :}
   row CELL-ROW.SAVED @ row CELL-ROW.CELL @ CELL-VIEW !
   0 row CELL-ROW.SAVED ! ;


: DROP-INDEX ( -- )
   HIDX-MEM-CLEAR  0 HIDX-VALID !  HIDX-EPOCH+ ;


\ Two passes, since stores may share cells.
: STORES-OPEN ( n -- )
   HB-CEILING !
   ndict@ BUILD-FIRST !
   ROW-N @ 0 ?do i SAVE-ROW loop
   CELL-ROW-N @ 0 ?do i SAVE-CELL loop
   ROW-N @ 0 ?do i FRESH-ROW loop
   CELL-ROW-N @ 0 ?do i FRESH-CELL loop
   DROP-INDEX ;


: STORES-CLOSE ( -- )
   ROW-N @ 0 ?do i DROP-ROW loop
   ROW-N @ 0 ?do i RESTORE-ROW loop
   CELL-ROW-N @ 0 ?do i RESTORE-CELL loop
   DROP-INDEX ;

: SYM-ENSURE ( -- )
   SYM-N @ SYM-CAP-V @ < IF exit THEN
   SYM-N @ 1 + SYM-GROW ;

: SYM-INTERN ( str n str -- n ) {: pkg:str vis:n name:str :}
   name STR:LEN 0= IF s" checker: empty symbol name" EXIT-STATUS:INTERNAL die THEN
   pkg vis name SYM-FIND IF EXIT THEN drop
   SYM-ENSURE
   SYM-N @ SYM-ID !
   pkg vis name SYM-ID @ SYM-SET
   SYM-ID @ 1 + SYM-N !
   HIDX-VALID @ IF SYM-ID @ HIDX-SYM+ THEN
   SYM-ID @ ;

\ ---- typed checker effect store. Source strings are parsed once at boundary
\ adapters; callers instantiate the stored effect graph.

0 constant EFF-DELETED
1 constant EFF-ACTIVE
2 constant EFF-RECOVERY          \ current-run analysis fact, never a source grant

0 constant EN-CON
1 constant EN-VAR
2 constant EN-ROW
3 constant EN-PTR
4 constant EN-PUSH
5 constant EN-QUOT
6 constant EN-ATOM
7 constant EN-PARAM
8 constant EN-FORALL
9 constant EN-BVAR
10 constant EN-STALE                \ interpret-row buffers only (CHECKER-TOP-SAVE)

\ Bindings retain identity, authority and chronology; immutable contents share.
\ NEXT is a positive record-relative cell span; zero is unfinished/terminator.
$0 constant ER-NEXT-OFF
$8 constant ER-ACTIVE-OFF
$10 constant ER-SYM-OFF
\ Previous binding for this symbol, offset+1; zero ends the history chain.
$18 constant ER-SYMPREV-OFF
$20 constant ER-CONTENT-OFF
$28 constant ER-STORAGE-OFF-OFF
$30 constant ER-STORAGE-N-OFF
$38 constant ER-STORAGE-KIND-OFF
\ The file the record is of, REQUIRES:FILE@: a record with no dictionary slot
\ is judged by it (USE-CHECK).
$40 constant ER-FILE-OFF
$48 constant EFF-REC

0 constant STORAGE-NONE
1 constant STORAGE-ACCESSOR
3 constant STORAGE-DEFER

: ER.NEXT ( ^u8 -- ^n ) ER-NEXT-OFF + CELL-VIEW ;
: ER.ACTIVE ( ^u8 -- ^n ) ER-ACTIVE-OFF + CELL-VIEW ;
: ER.SYM ( ^u8 -- ^n ) ER-SYM-OFF + CELL-VIEW ;
: ER.SYMPREV ( ^u8 -- ^n ) ER-SYMPREV-OFF + CELL-VIEW ;
: ER.CONTENT ( ^u8 -- ^n ) ER-CONTENT-OFF + CELL-VIEW ;
: ER.STORAGE-OFF ( ^u8 -- ^n ) ER-STORAGE-OFF-OFF + CELL-VIEW ;
: ER.STORAGE-N ( ^u8 -- ^n ) ER-STORAGE-N-OFF + CELL-VIEW ;
: ER.STORAGE-KIND ( ^u8 -- ^n ) ER-STORAGE-KIND-OFF + CELL-VIEW ;
: ER.FILE ( ^u8 -- ^n ) ER-FILE-OFF + CELL-VIEW ;

7 constant EFF-CONTENT-CELLS
$38 constant EFF-CONTENT
: EC.DIN ( ^u8 -- ^n ) CELL-VIEW ;
: EC.DOUT ( ^u8 -- ^n ) $8 + CELL-VIEW ;
: EC.RIN ( ^u8 -- ^n ) $10 + CELL-VIEW ;
: EC.ROUT ( ^u8 -- ^n ) $18 + CELL-VIEW ;
: EC.HASR ( ^u8 -- ^n ) $20 + CELL-VIEW ;
: EC.TVN ( ^u8 -- ^n ) $28 + CELL-VIEW ;
: EC.RVN ( ^u8 -- ^n ) $30 + CELL-VIEW ;

: E-CONTENT ( ^u8 -- ^u8 ) ER.CONTENT @ USIGS + ;
: E-DIN@ ( ^u8 -- n ) E-CONTENT EC.DIN @ ;
: E-DOUT@ ( ^u8 -- n ) E-CONTENT EC.DOUT @ ;
: E-RIN@ ( ^u8 -- n ) E-CONTENT EC.RIN @ ;
: E-ROUT@ ( ^u8 -- n ) E-CONTENT EC.ROUT @ ;
: E-HASR@ ( ^u8 -- n ) E-CONTENT EC.HASR @ ;
: E-TVN@ ( ^u8 -- n ) E-CONTENT EC.TVN @ ;
: E-RVN@ ( ^u8 -- n ) E-CONTENT EC.RVN @ ;

$0 constant EN-TAG-OFF
$8 constant EN-A-OFF
$10 constant EN-B-OFF
$18 constant EN-C-OFF
$20 constant EN-D-OFF
$28 constant EN-E-OFF
$30 constant EN-F-OFF
$38 constant EN-G-OFF
$40 constant EN-H-OFF
$48 constant EN-I-OFF
$50 constant EFF-NODE
: EN.TAG ( ^u8 -- ^n ) EN-TAG-OFF + CELL-VIEW ;
: EN.A ( ^u8 -- ^n ) EN-A-OFF + CELL-VIEW ;
: EN.B ( ^u8 -- ^n ) EN-B-OFF + CELL-VIEW ;
: EN.C ( ^u8 -- ^n ) EN-C-OFF + CELL-VIEW ;
: EN.D ( ^u8 -- ^n ) EN-D-OFF + CELL-VIEW ;
: EN.E ( ^u8 -- ^n ) EN-E-OFF + CELL-VIEW ;
: EN.F ( ^u8 -- ^n ) EN-F-OFF + CELL-VIEW ;
: EN.G ( ^u8 -- ^n ) EN-G-OFF + CELL-VIEW ;
: EN.H ( ^u8 -- ^n ) EN-H-OFF + CELL-VIEW ;
\ EN.I: an EN-QUOT node's block part, a plain EN-VAR; 0 in every other node.
: EN.I ( ^u8 -- ^n ) EN-I-OFF + CELL-VIEW ;

\ EC-TV/EC-RV/EI-TV/EI-RV are var-id maps in the growable TV arena (top).
\ One row per record slot: the identity E-I-AK minted, UNBOUND until then;
\ and, for a slot E-AK-BIND bound, the variable that takes the argument's
\ identity and an atom spelling the name, 0 for a slot E-I-AK mints.
SCRATCH{
PTR-VARIABLE EI-AK-P   variable EI-AK-CAP
variable EI-AK-HW              \ E-I-AK-RESET clears only [0, EI-AK-HW), the span E-I-AK and E-AK-BIND wrote
variable EI-REC                \ the record being instantiated: its offset + 1, 0 for the TOP row
}SCRATCH
3 constant EI-AK-ROW
: EI-AK ( n -- ^n ) EI-AK-ROW * cells EI-AK-P @ + ;
: EI-AK-VAR ( n -- ^n ) EI-AK-ROW * 1 + cells EI-AK-P @ + ;
: EI-AK-NAME ( n -- ^n ) EI-AK-ROW * 2 + cells EI-AK-P @ + ;
: EI-AK-ENSURE ( n -- ) {: need:n :}
   EI-AK-CAP @ {: oc:n :}
   EI-AK-P EI-AK-CAP need EI-AK-ROW ARENA-ROWS-ENSURE
   EI-AK-CAP @ oc ?do UNBOUND i EI-AK ! loop ;

\ Per node address, the param term this instantiation built first; a repeat
\ gets its own top term, as XMASK-OF reads a shared one as an unchanged cell.
SCRATCH{
PTR-VARIABLE EI-MEMO-P   variable EI-MEMO-CAP
variable EI-MEMO-N   variable EI-MEMO-GEN
}SCRATCH
3 constant EI-MEMO-ROW
64 constant EI-MEMO-INIT
: EI-MEMO-SLOT ( n -- ^n ) EI-MEMO-ROW * cells EI-MEMO-P @ + ;
: EI-MEMO-LIVE? ( ^n -- bool ) @ EI-MEMO-GEN @ = ;

\ Node addresses are cell-aligned: the low bits carry nothing.
: EI-MEMO-HOME ( n -- n )
   3 rshift FNV:BASIS FNV:STEP  dup 29 rshift xor
   EI-MEMO-CAP @ 1 - and ;

: EI-MEMO-OTHER? ( ^n n -- bool ) {: s:^ key:n :}
   s EI-MEMO-LIVE?  s CELL + @ key <>  and ;

\ The slot holding key, else the empty slot it would take.
: EI-MEMO-FIND ( n -- ^n ) {: key:n :}
   key EI-MEMO-HOME
   BEGIN dup EI-MEMO-SLOT key EI-MEMO-OTHER? WHILE
      1 + EI-MEMO-CAP @ 1 - and
   REPEAT EI-MEMO-SLOT ;

: EI-MEMO-PUT ( n n -- ) {: key:n term:n :}
   key EI-MEMO-FIND {: s:^ :}
   s EI-MEMO-LIVE? 0= IF EI-MEMO-N @ 1 + EI-MEMO-N ! THEN
   EI-MEMO-GEN @ s !  key s CELL + !  term s 2 cells + ! ;

: EI-MEMO-MOVE ( ^n -- ) {: s:^ :}
   s EI-MEMO-LIVE? 0= IF EXIT THEN
   s CELL + @  s 2 cells + @  EI-MEMO-PUT ;

\ A take answers zero bytes: every new slot is empty.
: EI-MEMO-GROW ( -- )
   EI-MEMO-P @ {: old:^ :}
   EI-MEMO-CAP @ {: oc:n :}
   oc 2 * EI-MEMO-INIT max {: nc:n :}
   nc EI-MEMO-ROW * cells SR-TAKE EI-MEMO-P !
   nc EI-MEMO-CAP !  0 EI-MEMO-N !
   0 BEGIN dup oc < WHILE
      dup EI-MEMO-ROW * cells old + EI-MEMO-MOVE
      1 +
   REPEAT drop ;

: EI-MEMO@ ( n -- n ) {: key:n :}
   EI-MEMO-CAP @ 0= IF 0 EXIT THEN
   key EI-MEMO-FIND {: s:^ :}
   s EI-MEMO-LIVE? IF s 2 cells + @ ELSE 0 THEN ;

: EI-MEMO! ( n n -- ) {: key:n term:n :}
   EI-MEMO-N @ 1 + 2 * EI-MEMO-CAP @ > IF EI-MEMO-GROW THEN
   key term EI-MEMO-PUT ;

\ One copy's counters and rigid identities (E-COPY-MAPS-RESET) rest in the span,
\ so neither an image nor a file object carries the last check's atom terms.
SCRATCH{
variable EC-TVN
variable EC-RVN
\ A record's rigid identities in first-seen order. E-COPY* stores each as the
\ slot key -(idx+1), so a record never holds a live counter value.
PTR-VARIABLE EC-AK-P   variable EC-AK-CAP
variable EC-AKN
PTR-VARIABLE FEP
variable FEP-OFF
variable CHECKER-REC-SYM
}SCRATCH
: EC-AK ( n -- ^n ) cells EC-AK-P @ + ;

\ The written span of EC-TV / EC-RV is [LW, HW): a top step mints variable ids
\ from the last definition's FV mark, which can sit far above 0.
variable EC-TV-HW   variable EC-TV-LW
variable EC-RV-HW   variable EC-RV-LW

\ Capacities are in cells. TOP-ROW-CELLS is the saved row's cell count, 0 when
\ TOP-ROW-OFF is. TOP-RROW-OFF is the saved return row; 0 is none.
PTR-VARIABLE TOP-READ-P   variable TOP-READ-CAP
PTR-VARIABLE TOP-WRITE-P  variable TOP-WRITE-CAP
variable TOP-WRITE-END    variable TOP-ROW-OFF
variable TOP-READ-END     variable TOP-ROW-CELLS
variable TOP-RROW-OFF
variable TOP-ROW-TV       variable TOP-ROW-RV
variable TOP-COPYING      variable TOP-SCOPE-SEEN
NULL-PTR TOP-READ-P !  0 TOP-READ-CAP !  NULL-PTR TOP-WRITE-P !  0 TOP-WRITE-CAP !
0 TOP-WRITE-END !  0 TOP-ROW-OFF !  0 TOP-READ-END !  0 TOP-ROW-CELLS !  0 TOP-RROW-OFF !
0 TOP-COPYING !  0 TOP-SCOPE-SEEN !

: E-WBASE ( -- ^u8 )
   TOP-COPYING @ IF TOP-WRITE-P @ BYTE-VIEW ELSE USIGS THEN ;
: E-WEND@ ( -- n ) TOP-COPYING @ IF TOP-WRITE-END @ ELSE UEND @ THEN ;
: E-WEND! ( n -- ) TOP-COPYING @ IF TOP-WRITE-END ! ELSE UEND ! THEN ;
: E-WENSURE ( n -- ) {: need:n :}
   TOP-COPYING @ IF
      TOP-WRITE-P TOP-WRITE-CAP need CELL + 1 - CELL / 1 ARENA-ROWS-ENSURE
   ELSE need USIGS-ENSURE THEN ;
: E-WOFF ( ^u8 -- n ) E-WBASE - ;
: E-WPTR ( n -- ^u8 ) E-WBASE + ;

\ Allocation establishes zero maps.
0 EC-TV-HW !   0 EC-RV-HW !   0 EC-TV-LW !   0 EC-RV-LW !

SCRATCH{
variable ELET-MASK      \ the letters given, bit i for name index i
PTR-VARIABLE ELET-ROW-P   variable ELET-ROW-CAP   variable ELET-ROW-N
\ The vars the walk gave no letter, in first-visit order.
PTR-VARIABLE ELET-WAIT-P   variable ELET-WAIT-CAP   variable ELET-WAIT-N
}SCRATCH

: E-COPY-MAPS-RESET ( -- )
   EC-TV EC-TV-LW @ EC-TV-HW @ ARENA-CELLS-ZERO
   EC-LET EC-TV-LW @ EC-TV-HW @ ARENA-CELLS-ZERO
   EC-RV EC-RV-LW @ EC-RV-HW @ ARENA-CELLS-ZERO
   0 EC-TV-HW !   0 EC-TV-LW !
   0 EC-RV-HW !   0 EC-RV-LW !
   0 EC-TVN !
   0 EC-RVN !
   0 EC-AKN ! ;

: E-I-AK-RESET ( -- )
   EI-AK-HW @ 0 ?do
      UNBOUND i EI-AK !  0 i EI-AK-VAR !  0 i EI-AK-NAME !
   loop
   0 EI-AK-HW ! ;

: EC-TV-SPAN+ ( n -- ) {: id:n :}
   EC-TV-HW @ IF id EC-TV-LW @ min ELSE id THEN EC-TV-LW !
   id 1+ EC-TV-HW @ max EC-TV-HW ! ;

: E-TV-ID ( n -- n ) {: id:n :}
   id cells EC-TV + dup @ 0= if
      EC-TVN @ 1+ over !
      EC-TVN @ 1+ EC-TVN !
      id EC-TV-SPAN+
   then @ 1- ;

: E-RV-ID ( n -- n ) {: id:n :}
   id cells EC-RV + dup @ 0= if
      EC-RVN @ 1+ over !
      EC-RVN @ 1+ EC-RVN !
      EC-RV-HW @ IF id EC-RV-LW @ min ELSE id THEN EC-RV-LW !
      id 1+ EC-RV-HW @ max EC-RV-HW !
   then @ 1- ;

\ The stored key of atom t: 0 for a nominal atom, else its record slot.
: E-AK-SLOT ( n -- n ) {: t:n :}
   t ATOM>K 0= IF 0 EXIT THEN
   0 BEGIN dup EC-AKN @ < WHILE
      dup EC-AK @ t E-AK-SAME? IF 1+ negate EXIT THEN
      1+
   REPEAT drop
   EC-AK-P EC-AK-CAP EC-AKN @ 1+ 1 ARENA-ROWS-ENSURE
   t EC-AKN @ EC-AK !
   EC-AKN @ 1+ dup EC-AKN ! negate ;

: E-OFF ( ^u8 -- n )
   USIGS - ;

: E-PTR ( n -- ^u8 )
   USIGS + ;

: E-NEXT@ ( ^u8 -- n ) {: rec:^ :}
   rec ER.NEXT @ dup 0= if exit then
   cells rec E-OFF + ;

: E-ENSURE-NODE ( -- )
   E-WEND@ EFF-NODE + CELL + E-WENSURE ;

: E-NODE-INIT ( n ^u8 -- ) {: tag:n p :}
   tag p EN.TAG !
   0 p EN.A !  0 p EN.B !  0 p EN.C !  0 p EN.D !
   0 p EN.E !  0 p EN.F !  0 p EN.G !  0 p EN.H !
   0 p EN.I ! ;

: E-NODE-NEW ( n -- ^u8 ) {: tag:n :}
   E-ENSURE-NODE
   E-WBASE E-WEND@ + {: p:^ :}
   tag p E-NODE-INIT
   E-WEND@ EFF-NODE + E-WEND!
   p ;

: E-NODE-OFF ( n -- n )
   E-NODE-NEW E-WOFF ;

\ The run is a byte offset (E-OFF-relative), stable across USIGS relocation.
: E-ARGS-RESERVE ( n -- n ) {: argc:n :}
   E-WEND@ argc cells + CELL + E-WENSURE
   E-WEND@ dup argc cells + E-WEND! ;

: E-COPY-STR ( str ^u8 -- ) {: s:str p:^ :}
   E-WEND@ p EN.A !
   s STR:LEN p EN.B !
   E-WEND@ s STR:LEN + UALIGN CELL + E-WENSURE
   s STR:DATA E-WBASE E-WEND@ + s STR:LEN >span ARENA-COPY
   E-WEND@ s STR:LEN + UALIGN E-WEND! ;

: E-RES ( n -- n ) {: x:n :}
   x TAG S-ROW = x TAG S-PUSH = or if x R-RES else x T-RES then ;

: ELET-FREE ( -- n )
   VAR-LETTERS 0 ?do
      ELET-MASK @ 1 i lshift and 0= IF
         ELET-MASK @ 1 i lshift or ELET-MASK !  i IDX>LETTER unloop EXIT
      THEN
   loop 0 ;

: ELET-WAIT+ ( n -- )
   ELET-WAIT-P ELET-WAIT-CAP ELET-WAIT-N @ 1 + 1 ARENA-ROWS-ENSURE
   ELET-WAIT-N @ cells ELET-WAIT-P @ + !
   ELET-WAIT-N @ 1 + ELET-WAIT-N ! ;

: ELET-VAR ( n n -- ) {: v:n c:n :}
   v EC-TV-SPAN+
   v cells EC-LET + @ 0 <> IF EXIT THEN
   c 0 <> IF ELET-MASK @ 1 c LETTER>IDX lshift and 0= IF
      ELET-MASK @ 1 c LETTER>IDX lshift or ELET-MASK !
      c 1 + v cells EC-LET + ! EXIT
   THEN THEN
   -1 v cells EC-LET + !
   v ELET-WAIT+ ;

: ELET-ROW+ ( n -- )
   ELET-ROW-P ELET-ROW-CAP ELET-ROW-N @ 1 + 1 ARENA-ROWS-ENSURE
   ELET-ROW-N @ cells ELET-ROW-P @ + !
   ELET-ROW-N @ 1 + ELET-ROW-N ! ;

\ A row's entries go through ELET-ROW, so they are walked bottom first, as the
\ text writes them, with no recursion per entry.
: ELET-WALK ( n -- ) {: t:n :}
   t 0= IF EXIT THEN
   t E-RES {: x:n :}
   x ISVAR IF
      \ A signature's own variable keeps its letter though bound; any
      \ other term takes its root's.
      x PAY  t PAY TVO@ 0=  t PAY TVS@ 0 <>  and IF t ELSE x THEN PAY TVS@  ELET-VAR EXIT
   THEN
   x TAG S-PUSH = IF
      ELET-ROW-N @
      x BEGIN dup TAG S-PUSH = WHILE dup P>TYPE ELET-ROW+  P>REST R-RES REPEAT drop
      BEGIN dup ELET-ROW-N @ < WHILE
         ELET-ROW-N @ 1 - dup ELET-ROW-N !  cells ELET-ROW-P @ + @
         TWALK-DEEPER RECURSE TWALK-SHALLOWER
      REPEAT drop EXIT
   THEN
   x TAG case
      T-PTR of x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER endof
      T-STALE of x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER endof
      T-QUOT of
         x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
         x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
         x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
         x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      endof
      T-FORALL of
         x F>PARENT TWALK-DEEPER RECURSE TWALK-SHALLOWER
         x F>SECOND TWALK-DEEPER RECURSE TWALK-SHALLOWER
         x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER
      endof
      T-PARAM of
         x 0 TWALK-PASSED? IF EXIT THEN
         0 BEGIN dup x PARAM>ARGC < WHILE
            x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
            1 +
         REPEAT drop
         x 0 TWALK-PASS
      endof
   endcase ;

: E-LET-PLAN ( n n n n -- ) {: din:n dout:n rin:n rout:n :}
   0 ELET-MASK !  0 ELET-ROW-N !  0 ELET-WAIT-N !
   TWALK-RESET din ELET-WALK  TWALK-RESET rin ELET-WALK
   TWALK-RESET dout ELET-WALK  TWALK-RESET rout ELET-WALK
   ELET-WAIT-N @ 0 ?do
      ELET-FREE 1 +  i cells ELET-WAIT-P @ + @ cells EC-LET + !
   loop ;

\ The letter E-COPY* stores for var v, 0 for none.
: E-VAR-LETTER ( n -- n ) cells EC-LET + @ 1 - 0 max ;

\ --- node interning ------------------------------------------------------------
$1000 constant UIX-BKT-INIT       \ buckets; a power of two
$400 constant UIX-ENT-INIT        \ entries; grows geometrically
3 constant UIX-ENT-CELLS
0 constant UIX-E-OFF              \ the interned node's store offset
1 constant UIX-E-BKT              \ the bucket it is chained in
2 constant UIX-E-NEXT             \ the next entry in that bucket, +1; 0 ends it
\ The mappings keep their largest capacity for the process; an image holds the
\ pointers null, so UIX-EXACT allocates them again.
PTR-VARIABLE UIX-BKT-P   PTR-VARIABLE UIX-ENT-P
variable UIX-BKT-CAP variable UIX-ENT-CAP
\ In an image UIX-N rests 0 and the null base mismatches USIGS, so UIX-EXACT
\ drops the stale buckets before any chain walk.
SCRATCH{
variable UIX-N       variable UIX-HI
variable UIX-I       variable UIX-J   variable UIX-H
variable UIX-BP      \ the rebuild's record cursor
variable UIX-BK
variable UIX-C
variable UIX-SPAN-LO   variable UIX-SPAN-HI   variable UIX-BN
}SCRATCH

: UIX-BKT ( -- ^n ) UIX-BKT-P @ ;
: UIX-ENT ( -- ^n ) UIX-ENT-P @ ;

: UIX-B ( n -- ^n ) cells UIX-BKT + ;

: UIX-E ( n n -- ^n ) {: i:n f:n :}
   i UIX-ENT-CELLS * f + cells UIX-ENT + ;

: UIX-READY? ( -- bool )
   UIX-BKT-P @ 0= 0= ;

\ Every entry sits strictly below the mark, so a later UEND at or above it
\ leaves every entry live and a UEND below it is a rewind this file did not
\ perform.
: UIX-STAMP ( -- )
   UEND @ UIX-HI !
   USIGS UIX-BASE! ;

: UIX-DROP ( -- )
   0 UIX-N !
   UIX-BKT 0 UIX-BKT-CAP @ ARENA-CELLS-ZERO
   UIX-STAMP ;

: UIX-ALLOC ( -- )
   UIX-BKT-INIT cells ARENA-ALLOC UIX-BKT-P !
   UIX-BKT-INIT UIX-BKT-CAP !
   UIX-ENT-INIT UIX-ENT-CELLS * cells ARENA-ALLOC UIX-ENT-P !
   UIX-ENT-INIT UIX-ENT-CAP !
   UIX-DROP ;

\ The index starts with no storage; the next append allocates it.
: UIX-RESET ( -- )
   NULL-PTR UIX-BKT-P !
   NULL-PTR UIX-ENT-P !
   0 UIX-BKT-CAP !  0 UIX-ENT-CAP ! ;

UIX-RESET

\ --- the key of a node: the one description the hash and the compare share -----
: E-NODE-TAG ( n -- n )
   E-PTR EN.TAG @ ;

\ How many cells decide this node's shape. 0 means the tag is not one this file
\ writes, and E-INTERN does not intern such a node.
: E-KEY-N ( n -- n ) {: p:n :}
   p E-NODE-TAG {: tg:n :}
   tg EN-CON = IF 1 EXIT THEN
   tg EN-VAR = IF 5 EXIT THEN
   tg EN-ROW = IF 3 EXIT THEN
   tg EN-PTR = IF 1 EXIT THEN
   tg EN-PUSH = IF 3 EXIT THEN
   tg EN-QUOT = IF 9 EXIT THEN
   tg EN-FORALL = IF 4 EXIT THEN
   tg EN-BVAR = IF 1 EXIT THEN
   tg EN-ATOM = IF 2 EXIT THEN
   tg EN-PARAM = IF p E-PTR EN.C @ 4 + EXIT THEN
   0 ;

\ ATOM skips EN.A, its private copy of the name; PARAM skips EN.A and EN.D, its
\ private arg run, whose CONTENTS are the remaining key cells.
: E-KEY ( n n -- n ) {: p:n i:n :}
   p E-NODE-TAG {: tg:n :}
   tg EN-ATOM = IF p E-PTR i 2 + cells + CELL-VIEW @ EXIT THEN
   tg EN-PARAM = IF
      i 0 = IF p E-PTR EN.B @ EXIT THEN
      i 1 = IF p E-PTR EN.C @ EXIT THEN
      i 2 = IF p E-PTR EN.E @ EXIT THEN
      i 3 = IF p E-PTR EN.H @ EXIT THEN
      p E-PTR EN.D @ i 4 - cells + E-PTR CELL-VIEW @ EXIT
   THEN
   p E-PTR i 1 + cells + CELL-VIEW @ ;

: E-KEY-STR? ( n -- bool ) {: p:n :}
   p E-NODE-TAG {: tg:n :}
   tg EN-ATOM = tg EN-PARAM = or ;

: E-KEY-STR ( n -- str ) {: p:n :}
   USIGS p E-PTR EN.A @ +  p E-PTR EN.B @ >str ;

: EH0 ( -- ) FNV:BASIS UIX-H ! ;
: EH+ ( n -- ) UIX-H @ FNV:STEP UIX-H ! ;

: E-NODE-HASH ( n -- n ) {: p:n :}
   EH0
   p E-NODE-TAG EH+
   p E-KEY-N {: kn:n :}
   kn EH+
   0 BEGIN dup kn < WHILE
      dup p swap E-KEY EH+
      1 +
   REPEAT drop
   p E-KEY-STR? IF
      p E-KEY-STR {: t:str :}
      UIX-H @ t FNV:BYTES UIX-H !
   THEN
   UIX-H @ ;

: E-NODE-KEYS= ( n n -- bool ) {: a:n b:n :}
   a E-KEY-N {: kn:n :}
   kn b E-KEY-N <> IF RES-FALSE EXIT THEN
   0 BEGIN dup kn < WHILE
      dup a swap E-KEY  over b swap E-KEY  <> IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop
   RES-TRUE ;

: E-NODE-SAME? ( n n -- bool ) {: a:n b:n :}
   a E-NODE-TAG b E-NODE-TAG <> IF RES-FALSE EXIT THEN
   a b E-NODE-KEYS= 0= IF RES-FALSE EXIT THEN
   a E-KEY-STR? 0= IF RES-TRUE EXIT THEN
   a E-KEY-STR b E-KEY-STR STR:= ;

: UIX-ENT-GROW ( -- )
   UIX-ENT-CAP @ 2 * {: nc:n :}
   UIX-ENT-P UIX-ENT-CAP @ UIX-ENT-CELLS * cells nc UIX-ENT-CELLS * cells REG-GROW1
   nc UIX-ENT-CAP ! ;

\ Re-chains oldest first, so each bucket keeps its newest entry at the head, the
\ order UIX-POP relies on. The nodes are all below UIX-HI, so re-reading is safe.
: UIX-REHASH ( -- )
   0 UIX-I !
   BEGIN UIX-I @ UIX-N @ < WHILE
      UIX-I @ UIX-E-OFF UIX-E @ E-NODE-HASH UIX-BKT-CAP @ 1 - and UIX-BK !
      UIX-BK @ UIX-I @ UIX-E-BKT UIX-E !
      UIX-BK @ UIX-B @ UIX-I @ UIX-E-NEXT UIX-E !
      UIX-I @ 1 + UIX-BK @ UIX-B !
      UIX-I @ 1 + UIX-I !
   REPEAT ;

: UIX-BKT-GROW ( -- )
   UIX-BKT {: old:^ :}
   UIX-BKT-CAP @ {: oc:n :}
   oc 2 * {: nc:n :}
   nc cells ARENA-ALLOC UIX-BKT-P !
   nc UIX-BKT-CAP !
   old oc cells ARENA-ABANDON
   UIX-REHASH ;

: UIX-ADD ( n n -- ) {: off:n b:n :}
   UIX-N @ UIX-ENT-CAP @ >= IF UIX-ENT-GROW THEN
   off UIX-N @ UIX-E-OFF UIX-E !
   b UIX-N @ UIX-E-BKT UIX-E !
   b UIX-B @ UIX-N @ UIX-E-NEXT UIX-E !
   UIX-N @ 1 + b UIX-B !
   UIX-N @ 1 + UIX-N !
   UIX-STAMP
   UIX-N @ 2 * UIX-BKT-CAP @ > IF UIX-BKT-GROW THEN ;

: UIX-TOP-DEAD? ( n -- bool ) {: newend:n :}
   UIX-N @ 0= IF RES-FALSE EXIT THEN
   UIX-N @ 1 - UIX-E-OFF UIX-E @ newend >= ;

\ Entries are pushed at their bucket's head and popped newest first, so the
\ entry being dropped IS its bucket's head.
: UIX-POP ( -- )
   UIX-N @ 1 - UIX-I !
   UIX-I @ UIX-E-BKT UIX-E @ {: b:n :}
   b UIX-B @ UIX-I @ 1 + <> IF
      s" checker: node intern table corrupt" EXIT-STATUS:INTERNAL die
   THEN
   UIX-I @ UIX-E-NEXT UIX-E @ b UIX-B !
   UIX-I @ UIX-N ! ;

: UIX-TRUNCATE ( n -- ) {: newend:n :}
   UIX-READY? 0= IF EXIT THEN
   BEGIN newend UIX-TOP-DEAD? WHILE UIX-POP REPEAT
   newend UIX-HI @ min UIX-HI ! ;

\ --- finding the twin, and the one table state every caller asks for -----------
: UIX-BUCKET ( n -- n )
   E-NODE-HASH UIX-BKT-CAP @ 1 - and ;

\ The store opens with a record, so no node ever sits at offset 0 and offset+1
\ is a total answer.
: UIX-CHAIN-FIND ( n n -- n ) {: noff:n b:n :}
   b UIX-B @ UIX-J !
   BEGIN UIX-J @ 0 <> WHILE
      UIX-J @ 1 - UIX-E-OFF UIX-E @ UIX-C !
      UIX-C @ noff E-NODE-SAME? IF UIX-C @ 1 + EXIT THEN
      UIX-J @ 1 - UIX-E-NEXT UIX-E @ UIX-J !
   REPEAT
   0 ;

\ --- rebuilding the index from the store it indexes ----------------------------

\ UEND is the store's true top, so a node reaching past it is not in the store
\ this index is being made exact for.
: UIX-OWN? ( n -- bool ) {: off:n :}
   off UIX-SPAN-LO @ >=
   off UIX-SPAN-HI @ < and
   off EFF-NODE + UEND @ <= and ;

: UIX-NODE-ADD ( n -- ) {: off:n :}
   off UIX-OWN? 0= IF EXIT THEN           \ 0, or a node an older record already gave the index
   off E-KEY-N 0= IF EXIT THEN
   off dup UIX-BUCKET UIX-CHAIN-FIND 0 <> IF EXIT THEN   \ named twice inside this record
   off E-NODE-TAG {: tg:n :}
   tg EN-PTR = IF off E-PTR EN.A @ RECURSE THEN
   tg EN-PUSH = IF
      off E-PTR EN.A @ RECURSE
      off E-PTR EN.B @ RECURSE
   THEN
   tg EN-QUOT = IF
      off E-PTR EN.A @ RECURSE
      off E-PTR EN.B @ RECURSE
      off E-PTR EN.C @ RECURSE
      off E-PTR EN.D @ RECURSE
      off E-PTR EN.I @ RECURSE
   THEN
   tg EN-FORALL = IF
      off E-PTR EN.A @ RECURSE
      off E-PTR EN.B @ RECURSE
      off E-PTR EN.C @ RECURSE
   THEN
   tg EN-PARAM = IF
      off E-PTR EN.C @ {: argc:n :}
      0 BEGIN dup argc < WHILE            \ data-stack index (RECURSE-safe)
         off E-PTR EN.D @ over cells + E-PTR CELL-VIEW @ RECURSE
         1 +
      REPEAT drop
   THEN
   off dup UIX-BUCKET UIX-ADD ;           \ the bucket AFTER the children: a child's add
                                          \ may have re-sized the buckets, and an entry
                                          \ chained by a stale mask is invisible for good

\ A content cell of 0 is a record without content. Known gap: a node a kept
\ record shares with a retired one stays in the retired record's span, so after
\ a rebuild the index lacks it and a later definition of its shape interns a
\ twin.
: UIX-REC-ADD ( n n -- ) {: rec:n next:n :}
   rec EFF-REC + {: lo:n :}
   next UEND @ min {: hi:n :}             \ the span is the record's own bytes AND live: a
                                          \ rewind leaves a record above the new end
                                          \ readable, and its nodes are dead
   hi lo <= IF EXIT THEN                  \ the record appended nothing of its own, so it
                                          \ interned nothing: every row it names is older
   rec E-PTR ER.CONTENT @ 0= IF EXIT THEN
   lo UIX-SPAN-LO !
   hi UIX-SPAN-HI !
   rec E-PTR E-DIN@ UIX-NODE-ADD
   rec E-PTR E-DOUT@ UIX-NODE-ADD
   rec E-PTR E-RIN@ UIX-NODE-ADD
   rec E-PTR E-ROUT@ UIX-NODE-ADD ;

\ A record still being built has ER.NEXT 0 until E-REC-FINISH, so the walk ends
\ there and the nodes above belong to E-INTERN.
: UIX-BUILD ( -- )
   0 UIX-BP !
   BEGIN UIX-BP @ EFF-REC + UEND @ <= WHILE
      UIX-BP @ E-PTR E-NEXT@ UIX-BN !
      UIX-BN @ UIX-BP @ <= IF EXIT THEN            \ 0, or a link that does not advance
      UIX-BN @ UEND @ > IF EXIT THEN
      UIX-BP @ UIX-BN @ UIX-REC-ADD
      UIX-BN @ UIX-BP !
   REPEAT ;

: UIX-EXACT ( -- )
   UIX-READY? 0= IF UIX-ALLOC UIX-BUILD EXIT THEN
   UEND @ UIX-HI @ <
   USIGS UIX-BASE@ <> or IF UIX-DROP UIX-BUILD EXIT THEN
   UIX-STAMP ;

\ The hit carries the table's mark down with the store: a bare `noff UEND !`
\ leaves UIX-HI above the end, and the next sync drops the whole table as a
\ foreign rewind. It bypasses USIGS-RESTORE-END: this rewind is mid-record.
: E-INTERN ( n -- n ) {: noff:n :}
   TOP-COPYING @ IF noff EXIT THEN     \ the interpret row is scratch, never interned
   noff 0= IF 0 EXIT THEN
   noff E-KEY-N 0= IF noff EXIT THEN
   UIX-EXACT
   noff UIX-BUCKET {: b:n :}
   noff b UIX-CHAIN-FIND {: hit:n :}
   hit 0 <> IF
      noff UIX-TRUNCATE
      noff UEND !
      hit 1 - EXIT
   THEN
   noff b UIX-ADD
   noff ;

: E-COPY* ( n -- n ) {: x:n :}
   x 0= if 0 exit then
   x E-RES TAG case
      T-CON of
         EN-CON E-NODE-NEW E-WOFF >r
         x E-RES PAY r@ E-WPTR EN.A !
         r>
      endof
      T-VAR of
         EN-VAR E-NODE-NEW E-WOFF >r
         x E-RES PAY E-TV-ID r@ E-WPTR EN.A !
         x E-RES PAY TVK@ PUBLISH-KIND r@ E-WPTR EN.B !   \ persist the var kind for freshening + snapshot
         x E-RES PAY NSCOPE-OF r@ E-WPTR EN.C !
         x E-RES PAY NLINEAR@ Q-FLAG>N r@ E-WPTR EN.D !
         x E-RES PAY E-VAR-LETTER r@ E-WPTR EN.E !
         r>
      endof
      S-ROW of
         EN-ROW E-NODE-NEW E-WOFF >r
         x E-RES PAY E-RV-ID r@ E-WPTR EN.A !
         x E-RES PAY E-ROW-KIND r@ E-WPTR EN.B !
         x E-RES PAY NSCOPE@ Q-FLAG>N r@ E-WPTR EN.C !
         r>
      endof
      T-PTR of
         EN-PTR E-NODE-NEW E-WOFF >r
         x E-RES PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.A !
         r>
      endof
      S-PUSH of
         \ Until the tail is copied, a node's EN.B links back to the node above
         \ it; the walk back interns the nodes deepest first, the order nested
         \ copies would.
         0 x E-RES dup ROW-CELLS ROW-EXPAND-TERMS    \ ( back cur )
         BEGIN
            EN-PUSH E-NODE-NEW E-WOFF >r
            TOP-SCOPE-SEEN @  0 TOP-SCOPE-SEEN !     \ ( back cur outer ) a scope seen in this cell's type
            over P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.A !
            TOP-SCOPE-SEEN @ IF                      \ only while TOP-COPYING: the cell is lost
               EN-STALE E-NODE-OFF r@ E-WPTR EN.A !  -1 r@ E-WPTR EN.D !
            ELSE TOP-COPYING @ IF
               over P>LOST r@ E-WPTR EN.D !
               over P>PROOF dup CP-LIT? IF
                  -1 r@ E-WPTR EN.E !  CP-ID r@ E-WPTR EN.F !
               ELSE drop THEN
            THEN THEN
            TOP-SCOPE-SEEN @ or TOP-SCOPE-SEEN !     \ ( back cur )
            \ The cell's physical width. Held as width+1; readers fail
            \ closed on 0.
            dup P>TYPE ROW-TERM-CELLS 1 + r@ E-WPTR EN.C !
            swap r@ E-WPTR EN.B !                    \ ( cur )
            P>REST R-RES r> swap                     \ ( off rest )
            dup TAG S-PUSH =
         WHILE REPEAT
         TWALK-DEEPER RECURSE TWALK-SHALLOWER swap   \ ( below off )
         BEGIN
            dup E-WPTR EN.B @ rot rot                \ ( back below off )
            tuck E-WPTR EN.B !                       \ ( back off )
            over 0 <>
         WHILE E-INTERN swap REPEAT
         nip                                         \ the arm's own node: E-INTERN below finishes it
      endof
      T-STALE of
         TOP-COPYING @ 0= IF s" checker: stale type in stored effect" EXIT-STATUS:INTERNAL die THEN
         EN-STALE E-NODE-NEW E-WOFF >r
         x E-RES STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.A !
         x E-RES TOP-UNKNOWN @ = IF -1 r@ E-WPTR EN.B ! THEN   \ a cell beneath the known ones
         r>
      endof
      T-QUOT of
         EN-QUOT E-NODE-NEW E-WOFF >r
         x E-RES Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.A !
         x E-RES Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.B !
         x E-RES Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.C !
         x E-RES Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.D !
         x E-RES Q>FACTS CTL-STATABLE CTL-OPAQUE or and r@ E-WPTR EN.E !
         x E-RES Q>BLOCK TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.I !
         r>
      endof
      T-FORALL of
         EN-FORALL E-NODE-NEW E-WOFF >r
         x E-RES F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.A !
         x E-RES F>PARENT TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.B !
         x E-RES F>SECOND TWALK-DEEPER RECURSE TWALK-SHALLOWER r@ E-WPTR EN.C !
         x E-RES F>DOMAIN r@ E-WPTR EN.D !
         r>
      endof
      T-BVAR of
         EN-BVAR E-NODE-NEW E-WOFF >r
         x E-RES PAY r@ E-WPTR EN.A !
         r>
      endof
      T-SCOPE of
         \ A live scope cannot outlive its event: the enclosing interpret-row
         \ cell is saved as a lost stale cell.
         TOP-COPYING @ 0= IF s" checker: live scope in stored effect" EXIT-STATUS:INTERNAL die THEN
         -1 TOP-SCOPE-SEEN !  EN-STALE E-NODE-OFF
      endof
      T-ATOM of
         EN-ATOM E-NODE-NEW E-WOFF >r
         x E-RES ATOM>A x E-RES ATOM>U >str r@ E-WPTR E-COPY-STR
         x E-RES E-AK-SLOT r@ E-WPTR EN.C !
         r>
      endof
      T-PARAM of
         \ A repeat of a param term answers its first copy; a copy that met a live
         \ scope is not kept, since each cell holding it must see the scope.
         x E-RES PAY {: pid:n :}
         pid cells PARAMCPG + @ TWALK-GEN @ = IF pid cells PARAMCPO + @ EXIT THEN
         TOP-SCOPE-SEEN @ {: outer:n :}  0 TOP-SCOPE-SEEN !
         EN-PARAM E-NODE-NEW E-WOFF {: noff:n :}      \ node offset (stable across USIGS grow)
         \ The resolved family owns the stored spelling, not CBIND:binding.
         x E-RES PARAM>FAM REG-EXT-AOT-FAMILY-NAME-XT noff E-WPTR E-COPY-STR
         x E-RES PARAM>ARGC {: argc:n :}
         argc noff E-WPTR EN.C !
         x E-RES PARAM>FAM noff E-WPTR EN.H !         \ resolved family-id (identity)
         x E-RES PARAM>HID noff E-WPTR EN.E !         \ hidden physical-field slot+1 (0 = logical)
         argc 0 > IF
            argc E-ARGS-RESERVE {: run:n :}          \ argc-cell run in USIGS
            run noff E-WPTR EN.D !
            0 BEGIN dup argc < WHILE                 \ data-stack index (RECURSE-safe)
               x E-RES over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER   \ ( i childoff )
               over cells run + E-WPTR CELL-VIEW !                                     \ ( i )
               1 +
            REPEAT drop
         THEN
         noff E-INTERN {: off:n :}
         TOP-SCOPE-SEEN @ 0= IF
            TWALK-GEN @ pid cells PARAMCPG + !  off pid cells PARAMCPO + !
         THEN
         TOP-SCOPE-SEEN @ outer or TOP-SCOPE-SEEN !
         off EXIT
      endof
      0 swap
   endcase
   E-INTERN ;
: E-COPY ( n -- n ) TWALK-RESET E-COPY* ;

\ TERM-DEPTH: the depth EFFECT-DEPTH-MAX bounds for a recursive walk of a
\ recorded term. A row of k plain entries is k deep.
variable TD-MAX                         \ the deepest level TERM-DEPTH* reached

: TERM-DEPTH* ( n n -- )
   {: t:n lvl:n :}
   lvl TD-MAX @ max TD-MAX !
   t 0=  lvl EFFECT-DEPTH-MAX >  or IF EXIT THEN
   t E-RES {: x:n :}
   x TAG S-PUSH = IF
      lvl x                             \ ( level row ): each entry a level below the last
      BEGIN dup TAG S-PUSH = WHILE
         swap 1 + swap
         2dup P>TYPE swap RECURSE
         P>REST R-RES
      REPEAT 2drop EXIT
   THEN
   lvl 1 + {: in:n :}
   x TAG T-QUOT = IF
      x Q>DIN in RECURSE  x Q>DOUT in RECURSE
      x Q>RIN in RECURSE  x Q>ROUT in RECURSE  EXIT
   THEN
   x TAG T-PTR = IF x PTR>INNER in RECURSE EXIT THEN
   x TAG T-FORALL = IF
      x F>BODY in RECURSE  x F>PARENT in RECURSE  x F>SECOND in RECURSE  EXIT
   THEN
   x TAG T-PARAM = IF
      \ A param term's height answers a repeat visit only where the walk is not cut,
      \ so a depth past EFFECT-DEPTH-MAX is counted as a fresh walk counts it.
      x TWALK-CTX {: h:n :}
      h 0 >=  lvl h + EFFECT-DEPTH-MAX <=  and IF
         lvl h + TD-MAX @ max TD-MAX !  EXIT
      THEN
      TD-MAX @ {: outer:n :}  lvl TD-MAX !
      0 BEGIN dup x PARAM>ARGC < WHILE  \ data-stack index (RECURSE-safe)
         x over PARAM>ARG in RECURSE
         1 +
      REPEAT drop
      TD-MAX @ {: deep:n :}
      deep EFFECT-DEPTH-MAX <= IF x deep lvl - TWALK-PASS THEN
      deep outer max TD-MAX !
   THEN ;

: TERM-DEPTH ( n -- n )
   TWALK-RESET  0 TD-MAX !  0 TERM-DEPTH*  TD-MAX @ ;

: ROWS-DEPTH ( n n n n -- n )
   {: in:n out:n rin:n rout:n :}
   in TERM-DEPTH  out TERM-DEPTH max  rin TERM-DEPTH max  rout TERM-DEPTH max ;

\ --- immutable effect content interning ---------------------------------------
\ Entries identify content, never bindings. The index is transient; rebuilding
\ follows every binding, preserving all history roots.
$1000 constant CHX-BKT-INIT       \ buckets; a power of two
$400 constant CHX-ENT-INIT        \ entries; grows geometrically
3 constant CHX-ENT-CELLS
0 constant CHX-E-OFF              \ the interned content's store offset
1 constant CHX-E-BKT              \ the bucket it is chained in
2 constant CHX-E-NEXT             \ the next entry in that bucket, +1; 0 ends it
\ CHX-N rests 0 and the null base mismatches USIGS, so CHX-EXACT drops the
\ stale buckets before any chain walk.
PTR-VARIABLE CHX-BKT-P   PTR-VARIABLE CHX-ENT-P
variable CHX-BKT-CAP variable CHX-ENT-CAP
SCRATCH{
variable CHX-N
variable CHX-I       variable CHX-J
variable CHX-BP      \ the rebuild's record cursor
variable CHX-BK
variable CHX-C
}SCRATCH

: CHX-BKT ( -- ^n ) CHX-BKT-P @ ;
: CHX-ENT ( -- ^n ) CHX-ENT-P @ ;

: CHX-B ( n -- ^n ) cells CHX-BKT + ;

: CHX-E ( n n -- ^n ) {: i:n f:n :}
   i CHX-ENT-CELLS * f + cells CHX-ENT + ;

: CHX-READY? ( -- bool )
   CHX-BKT-P @ 0= 0= ;

: CHX-STAMP ( -- )
   UEND @ CHX-HI !
   USIGS CHX-BASE! ;

: CHX-DROP ( -- )
   0 CHX-N !
   CHX-BKT 0 CHX-BKT-CAP @ ARENA-CELLS-ZERO
   CHX-STAMP ;

: CHX-ALLOC ( -- )
   CHX-BKT-INIT cells ARENA-ALLOC CHX-BKT-P !
   CHX-BKT-INIT CHX-BKT-CAP !
   CHX-ENT-INIT CHX-ENT-CELLS * cells ARENA-ALLOC CHX-ENT-P !
   CHX-ENT-INIT CHX-ENT-CAP !
   0 CHX-N !  CHX-STAMP ;

: CHX-RESET ( -- )
   NULL-PTR CHX-BKT-P !
   NULL-PTR CHX-ENT-P !
   0 CHX-BKT-CAP !  0 CHX-ENT-CAP ! ;

CHX-RESET

: E-CONTENT-HASH ( n -- n ) {: off:n :}
   FNV:BASIS
   EFF-CONTENT-CELLS 0 ?do
      off E-PTR i cells + CELL-VIEW @ FNV:STEP
   loop ;

: E-CONTENT-SAME? ( n n -- bool ) {: a:n b:n :}
   EFF-CONTENT-CELLS 0 ?do
      a E-PTR i cells + CELL-VIEW @ b E-PTR i cells + CELL-VIEW @ <>
      IF RES-FALSE unloop EXIT THEN
   loop RES-TRUE ;

: CHX-ENT-GROW ( -- )
   CHX-ENT-CAP @ 2 * {: nc:n :}
   CHX-ENT-P CHX-ENT-CAP @ CHX-ENT-CELLS * cells nc CHX-ENT-CELLS * cells REG-GROW1
   nc CHX-ENT-CAP ! ;

: CHX-REHASH ( -- )
   0 CHX-I !
   BEGIN CHX-I @ CHX-N @ < WHILE
      CHX-I @ CHX-E-OFF CHX-E @ E-CONTENT-HASH CHX-BKT-CAP @ 1 - and CHX-BK !
      CHX-BK @ CHX-I @ CHX-E-BKT CHX-E !
      CHX-BK @ CHX-B @ CHX-I @ CHX-E-NEXT CHX-E !
      CHX-I @ 1 + CHX-BK @ CHX-B !
      CHX-I @ 1 + CHX-I !
   REPEAT ;

: CHX-BKT-GROW ( -- )
   CHX-BKT {: old:^ :}
   CHX-BKT-CAP @ {: oc:n :}
   oc 2 * {: nc:n :}
   nc cells ARENA-ALLOC CHX-BKT-P !
   nc CHX-BKT-CAP !
   old oc cells ARENA-ABANDON
   CHX-REHASH ;

: CHX-ADD ( n n -- ) {: off:n b:n :}
   CHX-N @ CHX-ENT-CAP @ >= IF CHX-ENT-GROW THEN
   off CHX-N @ CHX-E-OFF CHX-E !
   b CHX-N @ CHX-E-BKT CHX-E !
   b CHX-B @ CHX-N @ CHX-E-NEXT CHX-E !
   CHX-N @ 1 + b CHX-B !
   CHX-N @ 1 + CHX-N !
   CHX-STAMP
   CHX-N @ 2 * CHX-BKT-CAP @ > IF CHX-BKT-GROW THEN ;

: CHX-TOP-DEAD? ( n -- bool ) {: newend:n :}
   CHX-N @ 0= IF RES-FALSE EXIT THEN
   CHX-N @ 1 - CHX-E-OFF CHX-E @ newend >= ;

: CHX-POP ( -- )
   CHX-N @ 1 - CHX-I !
   CHX-I @ CHX-E-BKT CHX-E @ {: b:n :}
   b CHX-B @ CHX-I @ 1 + <> IF
      s" checker: content intern table corrupt" EXIT-STATUS:INTERNAL die
   THEN
   CHX-I @ CHX-E-NEXT CHX-E @ b CHX-B !
   CHX-I @ CHX-N ! ;

: CHX-TRUNCATE ( n -- ) {: newend:n :}
   CHX-READY? 0= IF EXIT THEN
   BEGIN newend CHX-TOP-DEAD? WHILE CHX-POP REPEAT
   newend CHX-HI @ min CHX-HI ! ;

: CHX-BUCKET ( n -- n )
   E-CONTENT-HASH CHX-BKT-CAP @ 1 - and ;

: CHX-CHAIN-FIND ( n n -- n ) {: noff:n b:n :}
   b CHX-B @ CHX-J !
   BEGIN CHX-J @ 0 <> WHILE
      CHX-J @ 1 - CHX-E-OFF CHX-E @ CHX-C !
      CHX-C @ noff E-CONTENT-SAME? IF CHX-C @ 1 + EXIT THEN
      CHX-J @ 1 - CHX-E-NEXT CHX-E @ CHX-J !
   REPEAT
   0 ;

: CHX-BUILD ( -- )
   0 CHX-BP !
   BEGIN CHX-BP @ EFF-REC + UEND @ <= WHILE
      CHX-BP @ E-PTR E-NEXT@ {: next:n :}
      next CHX-BP @ <= next UEND @ > or IF EXIT THEN
      CHX-BP @ E-PTR ER.CONTENT @ {: off:n :}
      off CHX-BP @ EFF-REC + >= off EFF-CONTENT + next <= and IF
         off dup CHX-BUCKET {: b:n :} b CHX-CHAIN-FIND 0= IF off b CHX-ADD THEN
      THEN
      next CHX-BP !
   REPEAT ;

: CHX-EXACT ( -- )
   CHX-READY? 0= IF CHX-ALLOC CHX-BUILD EXIT THEN
   UEND @ CHX-HI @ < USIGS CHX-BASE@ <> or IF CHX-DROP CHX-BUILD EXIT THEN
   CHX-STAMP ;

\ Called only for a candidate at the top of an unfinished binding. A hit
\ discards that candidate alone; every shared node remains below it.
: E-CONTENT-INTERN ( n -- n ) {: off:n :}
   off CHX-BUCKET {: b:n :}
   off b CHX-CHAIN-FIND {: hit:n :}
   hit 0 <> IF
      off UEND ! off UIX-TRUNCATE off CHX-TRUNCATE
      hit 1- EXIT
   THEN
   off b CHX-ADD off ;

: E-CONTENT-NEW ( n n n n n n n -- n )
   {: din:n dout:n rin:n rout:n hasr:n tvn:n rvn:n :}
   UEND @ EFF-CONTENT + CELL + USIGS-ENSURE
   UEND @ {: off:n :}
   din U!+ dout U!+ rin U!+ rout U!+
   hasr U!+ tvn U!+ rvn U!+
   off E-CONTENT-INTERN ;

: USIG-NEXT ( ^u8 -- ^u8 )
   E-NEXT@ E-PTR ;

: USIG-OFF ( ^u8 -- n )
   E-OFF ;

\ FEP-OFF stores its USIGS offset+1 so 0 means "no active record" even when a
\ real record lives at offset 0.
: FEP-CLEAR ( -- )
   0 FEP-OFF ! ;

: FEP-SET ( ^u8 -- )
   dup FEP !
   USIG-OFF 1 + FEP-OFF ! ;

: FEP-OFF@ ( -- n )
   FEP-OFF @ ;

: FEP-HIT? ( -- bool )
   FEP-OFF@ 0 <> ;

: USIG-END? ( ^u8 -- bool )
   ER.NEXT @ 0= ;

\ --- per-symbol effect-record index (USX) --------------------------------------

\ --- the shared cell layer for symbol-keyed store heads.

: IDX-HEAD@ ( n n -- n ) {: sym:n tbl:n :}
   sym tbl HIDX-CELL @ ;

: IDX-HEAD! ( n n n -- ) {: head:n sym:n tbl:n :}
   head sym tbl HIDX-CELL ! ;

: IDX-HEADS-CLEAR ( n -- ) {: tbl:n :}
   0 begin dup SYM-CAP < while
      0 over tbl HIDX-CELL ARENA-CELL!
      1 +
   repeat drop ;

: USX@ ( n -- n )
   HT-USX IDX-HEAD@ ;

: USX! ( n n -- )
   HT-USX IDX-HEAD! ;

: USX-STAMP ( -- )
   UEND @ USX-HI !
   USIGS USX-BASE! ;

: USX-SYNC ( -- )
   UEND @ USX-HI @ <
   USIGS USX-BASE@ <> or IF 0 USX-GEN ! THEN ;

SCRATCH{
PTR-VARIABLE USX-P                          \ index-owned cursor
variable USX-BP   variable USX-BN        \ the rebuild's record cursor and its next link
}SCRATCH

: USX-LINK ( n n -- ) {: off:n sym:n :}
   sym 0= IF EXIT THEN
   sym USX@ off E-PTR ER.SYMPREV !
   off 1 + sym USX! ;

\ UEND bounds the walk: an unbounded one answers from the dead region, a
\ duplicate of the next definition of that name.
: USX-BUILD ( -- )
   HT-USX IDX-HEADS-CLEAR
   USIGS-USER-OFF @ USX-BP !
   begin USX-BP @ EFF-REC + UEND @ <= while
      USX-BP @  USX-BP @ E-PTR ER.SYM @  USX-LINK
      USX-BP @ E-PTR E-NEXT@ USX-BN !
      USX-BN @ USX-BP @ <=  USX-BN @ UEND @ >  or IF
         UEND @ 1 + USX-BP !                 \ 0, a link that does not advance, or one
      ELSE                                   \ that leaves the live store: end the walk
         USX-BN @ USX-BP !
      THEN
   repeat
   USX-STAMP
   HIDX-GEN @ USX-GEN ! ;

: USX-ENSURE ( -- )
   HIDX-ENSURE                          \ may rebuild the mapping, which bumps the generation
   USX-SYNC
   USX-GEN @ HIDX-GEN @ <> IF USX-BUILD THEN ;

\ Walking forward from newend visits discarded records oldest-first, so each
\ symbol's first discarded record back-links to its surviving head.
: USX-TRUNCATE ( n -- ) {: newend:n :}
   USX-GEN @ HIDX-GEN @ <> IF EXIT THEN
   newend E-PTR USX-P !
   begin USX-P @ USIG-END? 0= while
      USX-P @ ER.SYM @ {: sym:n :}
      sym 0 <> IF
         USX-P @ ER.SYMPREV @ {: prev:n :}
         prev newend <= IF prev sym USX! THEN
      THEN
      USX-P @ USIG-NEXT USX-P !
   repeat
   newend USX-HI ! ;

\ A dictionary occurrence may retain an older effect or control row. The
\ association owner below clears links before a store reuses their offsets.
defer RECORD-EFFECT-REWIND-XT ( n -- )
defer RECORD-CONTROL-REWIND-XT ( n -- )
defer RECORD-CREATED-XT ( n n ^n -- )
: RECORD-REWIND-DEFAULT ( n -- ) drop ;
: RECORD-CREATED-DEFAULT ( n n ^n -- ) 2drop drop ;
: RECORD-HOOK-DEFAULTS ( -- )
   [: RECORD-REWIND-DEFAULT ;] is RECORD-EFFECT-REWIND-XT
   [: RECORD-REWIND-DEFAULT ;] is RECORD-CONTROL-REWIND-XT
   [: RECORD-CREATED-DEFAULT ;] is RECORD-CREATED-XT ;
RECORD-HOOK-DEFAULTS

: USIG-NEWEST ( n -- n ) {: sym:n :}
   USX-ENSURE
   sym USX@ ;

\ The verifier learns a generated constructor's declaring token after replay,
\ and places there the row its unarmed registration took.
: CHECKER-CTOR-DECL-AT! ( n n n n -- )
   {: sym:n visit:n start:n end:n :}
   sym USIG-NEWEST DL-ROW-OF {: i:n named:bool :}
   named 0= IF
      s" checker: generated constructor without a declaration row"
      EXIT-STATUS:INTERNAL die
   THEN
   DL-P i DL-ROW NAV-CELL {: p:^ :}
   visit p CELL + !  start p 2 cells + !  end p 3 cells + ! ;

\ ---- source-order visibility under the binding horizon ------------------------
: HORIZON-VISIBLE? ( n -- bool ) {: off1:n :}   \ record offset+1
   BIND-HORIZON @ 0= IF RES-TRUE EXIT THEN
   off1 BIND-HORIZON @ < IF RES-TRUE EXIT THEN
   PASS-FLOOR @ 0 >  off1 PASS-FLOOR @ >=  and ;

: USIG-NEWEST-VISIBLE ( n -- n ) {: sym:n :}   \ newest visible record, offset+1, 0 = none
   sym USIG-NEWEST
   BEGIN dup 0 <> WHILE
      dup HORIZON-VISIBLE? IF EXIT THEN
      1 - E-PTR ER.SYMPREV @
   REPEAT ;

\ ---- navigation: what a use bound ---------------------------------------------
\ A use: its start and end, selected symbol, and its declaration's visit,
\ start and end, 0 0 0 when it has no location.
defer CHECKER-ON-USE ( n n n n n n -- )
: NO-USE ( n n n n n n -- ) 2drop 2drop 2drop ;
variable USES-OPEN                      \ a CHECKER-WITH-USES scope is running
: ON-USE-DEFAULT ( -- )
   ['] NO-USE is CHECKER-ON-USE  0 USES-OPEN ! ;
ON-USE-DEFAULT

\ One uses scope at a time: src/core has no action-of to save a caller's
\ handler, so a nested scope is rejected.
: USES-NESTED ( -- )
   s" E-USES-NESTED" REJECTION:OPEN
   s" `CHECKER-WITH-USES` ran inside a running uses scope" REJECTION:EMIT-STR
   REJECTION:HELP
   s" call `CHECKER-WITH-USES` after the running scope returns, never from its quotations"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;
: USES-INSTALL ( [ n n n n n n -- ] -- )
   USES-OPEN @ 0 <> IF USES-NESTED THEN
   is CHECKER-ON-USE
   1 USES-OPEN ! ;

: NAV-NO-USE ( -- n n n n n n n bool )
   0 0 0 0 0 0 0 RES-FALSE ;

\ The first row with this symbol's package and name; overloads share a symbol.
\ A package's primitive is private: a public symbol has none.
: NAV-PRIM-ROW ( n -- n )
   {: sym:n :}
   sym SYM-ROW SYM.VIS @ {: vis:n :}
   vis SYM-PUBLIC = if -1 exit then
   sym SYM-PKG$ {: pkg:str :}
   sym SYM-NAME$ {: name:str :}
   PRIM-SPEC:COUNT 0 ?do
      i PRIM-SPEC:KIND@ {: kind:n :}
      vis SYM-GLOBAL = if
         kind PRIM-SPEC:K-PRIM = kind PRIM-SPEC:K-ELAB = or
      else
         kind PRIM-SPEC:K-PKG-PRIVATE =
      then if
         i PRIM-SPEC:PKG$ pkg STR:=CI
         i PRIM-SPEC:NAME$ name STR:=CI and if i unloop exit then
      then
   loop
   -1 ;

\ SYM spelled as T: the use's range, the bound record's offset+1 (0 for a
\ primitive), symbol and location (0 0 0 when absent), true; false when there
\ is nothing to report.
: NAV-USE-AT ( n str -- n n n n n n n bool )
   {: sym:n t:str :}
   sym 0= IF NAV-NO-USE EXIT THEN
   sym USIG-NEWEST-VISIBLE {: rec1:n :}
   rec1 0= IF sym USIG-NEWEST 0 <> IF NAV-NO-USE EXIT THEN THEN
   rec1 0 <> IF
      rec1 1 - E-PTR ER.ACTIVE @ EFF-DELETED = IF NAV-NO-USE EXIT THEN
      rec1 CHECKER-REC-DECL-AT drop
   ELSE
      sym NAV-PRIM-ROW dup 0 >= IF -2 swap - 0 0 ELSE drop 0 0 0 THEN
   THEN {: v:n ds:n de:n :}
   t STR:DATA REJECTION:>SOURCE {: s:n mapped:bool :}
   mapped 0= IF NAV-NO-USE EXIT THEN
   s s t STR:LEN + rec1 sym v ds de RES-TRUE ;

\ A body's uses wait in the pending table until the entry that walked it
\ publishes them (NAV-PUBLISH): CHECK! its body's, CHECKER-SOURCE-DOES!
\ a clause's. A row keeps its record's offset so a rewind drops it. Outside a
\ uses scope nothing reads a use, so none is looked up.
: NAV-USE ( n str -- )
   USES-OPEN @ 0= IF drop drop EXIT THEN
   NAV-USE-AT 0= IF 2drop 2drop 2drop drop EXIT THEN
   {: s:n e:n rec1:n sym:n v:n ds:n de:n :}
   PU-P PU-CAP PU-N @ 1 + PU-ROW ARENA-ROWS-ENSURE
   PU-P PU-N @ PU-ROW NAV-CELL {: p:^ :}
   s p !  e p CELL + !  rec1 1 - p 2 cells + !
   sym p 3 cells + !  v p 4 cells + !  ds p 5 cells + !  de p 6 cells + !
   PU-N @ 1 + PU-N ! ;

\ A use outside a body is published at once.
: NAV-USE-NOW ( n str -- )
   USES-OPEN @ 0= IF drop drop EXIT THEN
   NAV-USE-AT 0= IF 2drop 2drop 2drop drop EXIT THEN
   {: s:n e:n rec1:n sym:n v:n ds:n de:n :}
   s e sym v ds de CHECKER-ON-USE ;

: PU-SEND ( n -- )
   {: i:n :}
   PU-P i PU-ROW NAV-CELL {: p:^ :}
   p @  p CELL + @  p 3 cells + @
   p 4 cells + @  p 5 cells + @  p 6 cells + @  CHECKER-ON-USE ;

\ Sends the uses recorded from row from on to the handler. A handler starts no
\ check: its walk would discard the tape events the publishing check still reads.
: NAV-PUBLISH ( n -- )
   {: from:n :}
   PU-N @ from ?do i PU-SEND loop
   from PU-N ! ;

\ The owner slot: run Q with H receiving the uses its checks publish.
: CHECKER-WITH-USES ( [ n n n n n n -- ] [ -- ] -- ) {: h q :}
   PU-N @ {: pu0 :}
   h USES-INSTALL
   q catch {: rc :}
   ON-USE-DEFAULT
   pu0 PU-N !
   rc 0= 0= IF rc throw THEN ;

\ ---- completion: the cursor a body check fires at ------------------------------
\ A candidate: its spelling, then its declaration's visit, start and end.
defer CHECKER-ON-CAND ( str n n n -- )
: NO-CAND ( str n n n -- ) 2drop drop drop ;
variable CUR-AT                         \ the armed offset in the checked text, -1 none
variable CUR-OWNED                      \ a check took the arm and runs
variable CUR-DONE                       \ the check reached the cursor
SCRATCH{
variable CUR-GAP                        \ where the gap before the token now read starts
}SCRATCH
variable VIS-OPEN                       \ an enumeration or a visitor runs
PTR-VARIABLE CUR-RP   variable CUR-RCAP   variable CUR-RN    \ pending candidates, in rows
PTR-VARIABLE CB-P   variable CB-CAP   variable CB-N    \ their spellings: cells, bytes
5 constant CUR-ROW                       \ spelling offset, length, visit, start, end
\ WORD did WHAT while a cursor or an enumeration runs; FIX says what to write.
: CURSOR-NESTED ( str str str -- )
   {: w:str what:str fix:str :}
   s" E-CURSOR-NESTED" REJECTION:OPEN
   96 REJECTION:EMIT1  w REJECTION:EMIT-STR  s" ` " REJECTION:EMIT-STR
   what REJECTION:EMIT-STR
   REJECTION:HELP  fix REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;
: CURSOR-BUSY ( str -- ) {: w:str :}
   w s" ran while a check owns the cursor or a visitor runs"
   s" arm, disarm or enumerate before the check runs or after it returns, never from a visitor"
   CURSOR-NESTED ;

: CUR-DEFAULT ( -- )
   ['] NO-CAND is CHECKER-ON-CAND
   -1 CUR-AT !  0 CUR-OWNED !  0 CUR-DONE ! ;
CUR-DEFAULT

\ The owner slot: arm the next checked text's cursor at N for visitor XT, or
\ disarm with a negative N.
: CHECKER-CURSOR! ( n [ str n n n -- ] -- )
   CUR-OWNED @ 0 <>  VIS-OPEN @ 0 <> or  IF
      s" CHECKER-CURSOR!" CURSOR-BUSY
   THEN
   over 0 < IF 2drop CUR-DEFAULT EXIT THEN
   CUR-AT @ 0 >= IF
      s" CHECKER-CURSOR!" s" armed a cursor while another is armed"
      s" disarm the armed cursor with a negative offset before arming another"
      CURSOR-NESTED
   THEN
   is CHECKER-ON-CAND
   CUR-AT ! ;

\ A check takes a waiting arm no check owns, and answers whether it did, so
\ that its exit releases only what it took.
: CUR-TAKE ( -- bool )
   CUR-AT @ 0 <  CUR-OWNED @ 0 <> or  IF RES-FALSE EXIT THEN
   -1 CUR-OWNED !  0 CUR-DONE !  0 CUR-RN !  0 CB-N !
   RES-TRUE ;

: CB-AT ( n -- ^u8 )
   CB-P @ swap + ;

\ Keep a candidate for the owner's exit, its spelling and location copied: the
\ enumeration lends the spelling for the call only.
: CUR-PEND ( str n n n -- )
   {: t:str v:n s:n e:n :}
   CUR-RP CUR-RCAP CUR-RN @ 1 + CUR-ROW ARENA-ROWS-ENSURE
   CB-P CB-CAP CB-N @ t STR:LEN + CELL + 1 - CELL / 1 ARENA-ROWS-ENSURE
   t STR:DATA  CB-N @ CB-AT  t STR:LEN >span ARENA-COPY
   CUR-RP CUR-RN @ CUR-ROW NAV-CELL {: p:^ :}
   CB-N @ p !  t STR:LEN p CELL + !  v p 2 cells + !  s p 3 cells + !  e p 4 cells + !
   CB-N @ t STR:LEN + CB-N !
   CUR-RN @ 1 + CUR-RN ! ;

: CUR-SEND ( n -- )
   {: i:n :}
   CUR-RP i CUR-ROW NAV-CELL {: p:^ :}
   p @ CB-AT  p CELL + @ >str  p 2 cells + @  p 3 cells + @  p 4 cells + @  CHECKER-ON-CAND ;

: CUR-PUBLISH ( -- )
   -1 VIS-OPEN !
   CUR-RN @ 0 ?do i CUR-SEND loop ;

\ The owner's exit, when it took the arm: publish the check's candidates, then
\ drop the tables and disarm whatever the visitor throws.
: CUR-RELEASE ( bool -- )
   0= IF EXIT THEN
   [: CUR-PUBLISH ;] catch {: rc:n :}
   0 VIS-OPEN !
   CUR-RP CUR-RCAP CUR-ROW ARENA-ROWS-RELEASE  0 CUR-RN !
   CB-P CB-CAP 1 ARENA-ROWS-RELEASE  0 CB-N !
   CUR-DEFAULT
   rc 0 <> IF rc throw THEN ;

\ A check's exit: publish its uses from PU0 and, when it took the arm, its
\ candidates, then disarm, whatever either handler throws.
: PUBLISH-EXIT ( n bool -- )
   {: took:bool :}
   [: NAV-PUBLISH ;] [: took CUR-RELEASE ;] finally ;

: SYM-VISIBLE ( n -- n ) {: sym:n :}   \ the symbol, or 0 when its records all lie beyond the horizon
   sym 0= IF 0 EXIT THEN
   BIND-HORIZON @ 0= IF sym EXIT THEN
   sym USIG-NEWEST 0= IF sym EXIT THEN            \ no record at all: a primitive's, not the store's, to answer
   sym USIG-NEWEST-VISIBLE 0= IF 0 EXIT THEN
   sym ;

\ Whether every record of the symbol lies beyond the horizon: false for no
\ symbol and for one with no record, which a primitive or the engine answers for.
: SYM-BEYOND? ( n -- bool ) {: sym:n :}
   sym 0= IF RES-FALSE EXIT THEN
   sym SYM-VISIBLE 0= ;

\ E-REC-START runs the effect-cache sync first: it is the single choke point
\ for USIGS appends, so a rewind flushes the cache BEFORE new records can reuse
\ the truncated offsets.
: E-REC-INIT ( ^u8 -- ) {: p :}
   0 p ER.NEXT !  0 p ER.ACTIVE !
   0 p ER.CONTENT !
   0 p ER.SYMPREV !
   0 p ER.STORAGE-OFF !  0 p ER.STORAGE-N !
   STORAGE-NONE p ER.STORAGE-KIND !
   REQUIRES:FILE@ p ER.FILE !
   CHECKER-REC-SYM @ p ER.SYM ! ;

: E-REC-START ( -- ^u8 )
   WRITE-WINDOW-CK
   HIDX-EFF-SYNC
   CHX-EXACT
   UIX-EXACT                             \ same discipline: UEND is the store's true top
                                         \ HERE, so an entry at or above it is dead and a
                                         \ regrow cannot mask the rewind that killed it.
   USX-ENSURE                            \ USX-LINK writes into the mapping: it has to
                                         \ exist, and be current, before the append
   UEND @ EFF-REC + CELL + USIGS-ENSURE
   USIGS UEND @ + {: p:^ :}
   PASS-FLOOR @ -1 = IF UEND @ 1 + PASS-FLOOR ! THEN   \ the pass's first record
   p E-REC-INIT
   p USIGS - CHECKER-REC-SYM @ USX-LINK
   p EFF-REC + USIGS - UEND !
   USX-STAMP                             \ USIGS-ENSURE may have moved the store
   p ;

: E-REC-FINISH ( ^u8 -- ) {: rec:^ :}
   UEND @ rec E-OFF - CELL / rec ER.NEXT !
   UTERM! ;

: E-BUILD-EFFECT ( n n n n bool -- n ) {: din:n dout:n rin:n rout:n hasr:bool :}
   E-REC-START E-OFF {: rec:n :}
   E-COPY-MAPS-RESET
   din dout  hasr IF rin rout ELSE 0 0 THEN  E-LET-PLAN
   EFF-ACTIVE rec E-PTR ER.ACTIVE !
   din E-COPY {: di:n :}
   dout E-COPY {: doff:n :}
   hasr IF rin E-COPY rout E-COPY ELSE 0 0 THEN {: ri:n ro:n :}
   di doff ri ro hasr IF -1 ELSE 0 THEN EC-TVN @ EC-RVN @
   E-CONTENT-NEW rec E-PTR ER.CONTENT !
   rec E-PTR E-REC-FINISH
   rec ;

\ Whether a recorded effect mentions a wider-than-cell layout value (DNAME-WIDE).
\ A pointer to a layout is one cell and stays unmarked; pointers are followed
\ only to reach nested quotations.
: ROW-WIDE? ( n -- bool ) {: s:n :}
   s                                     \ ( cur )
   BEGIN R-RES dup TAG S-PUSH = WHILE
     dup P>TYPE T-RES                    \ ( cur t )
     dup T-WIDTH 1 > IF 2drop RES-TRUE EXIT THEN
     BEGIN dup TAG T-PTR = WHILE PTR>INNER T-RES REPEAT
     BEGIN dup TAG T-FORALL = WHILE F>BODY T-RES REPEAT
     dup TAG T-QUOT = IF
       dup Q>DIN RECURSE  over Q>DOUT RECURSE or
       over Q>RIN RECURSE or  over Q>ROUT RECURSE or
       IF 2drop RES-TRUE EXIT THEN
     THEN
     drop P>REST
   REPEAT drop RES-FALSE ;

\ DOESEFF holds the effect a `create … does>` definer gives its created words:
\ the clause signature, certified against the clause body by CHECK-DOES!, as an
\ anonymous effect record's offset+1.
\   0  nothing latched
\   1  a clause certified: the next body check is the definer's own
\   2  that body check is under way; only its record takes it
variable DOESEFF   0 DOESEFF !
variable DOESPEND  0 DOESPEND !
\ 1 from CHECKER-NATIVE-DOES-BEGIN to CHECKER-NATIVE-DOES-FINISH: CHECK-FACTS
\ writes no facts text while a does> head and its clause are checked apart.
variable DOES-SPLIT   0 DOES-SPLIT !

: DOES-EFF-CLEAR ( -- )
   0 DOESEFF !  0 DOESPEND ! ;

: DOES-EFF-ARM ( n -- ) {: off:n :}         \ the created effect's record offset+1
   off DOESEFF !  1 DOESPEND ! ;

: DOES-EFF-STEP ( -- )
   DOESPEND @ 1 = IF 2 DOESPEND ! EXIT THEN
   DOES-EFF-CLEAR ;

: DOES-EFF-TAKE ( -- n )                    \ the created effect of the record being published
   DOESPEND @ 2 = IF DOESEFF @ ELSE 0 THEN
   DOES-EFF-CLEAR ;

SCRATCH{
variable WRAPN     0 WRAPN !
variable WRAPC     0 WRAPC !
variable WRAPBENT  0 WRAPBENT !
variable WRAPMADE  0 WRAPMADE !
}SCRATCH

: WRAP-CLEAR ( -- )
   0 WRAPN !  0 WRAPC !  0 WRAPBENT ! ;

: WRAP-MADE! ( -- )
   WRAPBENT @ 0= IF -1 WRAPMADE ! THEN ;

: WRAP-TAKE ( -- n )                        \ the created effect a straight-line wrapper inherits
   WRAPN @ 1 =  WRAPBENT @ 0=  and  CHK-CAND @ 0=  and IF WRAPC @ ELSE 0 THEN
   WRAP-CLEAR ;

\ RECW: the wide? verdict of the last effect record, stored by value, so a
\ candidate's or rolled-back check's value is overwritten before any publish
\ tail reads it. The publish tails call REC-WIDE-PUBLISH after ndict++, where
\ `wide-mark`'s newest target (ndict-1) is the record just made.
SCRATCH{
variable RECW   0 RECW !
}SCRATCH
: REC-WIDE-PUBLISH ( -- )
   RECW @ 0 <> IF wide-mark THEN
   0 RECW !
   DOES-EFF-CLEAR ;                   \ no definition's clause outlives its own publication

EXPORT CHECKER-EFFECT-AUTHORITY:PUBLISH

: E-ADD-EFFECT ( n n n n bool bool -- )
   {: din:n dout:n rin:n rout:n hasr:bool external:bool :}
   WRITE-WINDOW-CK                       \ before RECW moves
   din ROW-WIDE?  dout ROW-WIDE? or
   hasr IF rin ROW-WIDE? or  rout ROW-WIDE? or THEN
   RECW !
   din dout rin rout hasr E-BUILD-EFFECT {: off:n :}
   off 1 + DL-NEW !                     \ the record a registrar's DL-TAKE locates
   CHECKER-REC-SYM @ 0 <> HIDX-VALID @ and IF
      off 1 + CHECKER-REC-SYM @ HIDX-EFF!
      UEND @ HIDX-EFF-DEP+
   THEN
   CHECKER-REC-SYM @ 0 <>
   din dout PTX-BARRIER-ROWS? and IF
      CHECKER-REC-SYM @ PTX-BARRIER-SET-XT   \ flag the block collective (default no-op before armed)
   THEN
   CHECKER-REC-SYM @ external PUBLISH ;

: E-ADD-DELETED ( -- )
   WRITE-WINDOW-CK
   0 DL-NEW !
   0 RECW !
   E-REC-START E-OFF >r
   EFF-DELETED r@ E-PTR ER.ACTIVE !
   0 0 0 0 0 0 0 E-CONTENT-NEW r@ E-PTR ER.CONTENT !
   r> E-PTR E-REC-FINISH
   CHECKER-REC-SYM @ 0 <> HIDX-VALID @ and IF
      0 CHECKER-REC-SYM @ HIDX-EFF!
      UEND @ HIDX-EFF-DEP+
   THEN ;

\ --- stored-signature intake (USIG-ADD-AS).

\ A MULTI-ERROR load counts each rejected definition and goes on.
variable MULTI-ERR
0 MULTI-ERR !
variable MULTI-ERR-BASE   \ REJECTION:TALLY at MULTI-ERR-BEGIN
0 MULTI-ERR-BASE !
;package
\ A declared row's outcome: stored, left unstored with its type unresolved and
\ no record, or rejected with its record written.
package CHECKER-ROW
public
0 constant KEPT
1 constant QUIET
2 constant REJECTED
;package
package CHECK
global
7156 constant E-BAD-STORED-SIGNATURE
private

: MULTI-ERR? ( -- bool ) MULTI-ERR @ 0 <> ;

public
: MULTI-ERR-BEGIN ( -- )
   UEND @ RECOVERY-START
   -1 MULTI-ERR !  REJECTION:TALLY MULTI-ERR-BASE ! ;

: MULTI-ERR-END ( -- n )
   REJECTION:TALLY MULTI-ERR-BASE @ -  0 MULTI-ERR ! ;
private

EXPORT CHECKER-EFFECT-AUTHORITY:RECOVERY-NEW?

\ A new declaration writes EFF-ACTIVE; the ordinary store/index rollback
\ restores the old record and retires any replaced tag.
: RECOVERY-ROW? ( ^u8 -- bool ) {: row:^ :}
   MULTI-ERR? 0= IF RES-FALSE EXIT THEN
   row ER.ACTIVE @ EFF-RECOVERY =
   row USIG-OFF RECOVERY-NEW? and ;

: RECOVERY-RECORD ( -- )
   EFF-RECOVERY CHECKER-REC-SYM @ USIG-NEWEST 1- E-PTR ER.ACTIVE ! ;

\ A rollback lowers SYM-N and SYM-STR-U only here. The indexes retire while HIDX
\ can read the rows; zeroed rows and bytes leave no retired symbol in an image.
: SYM-REWIND ( n n -- ) {: symn:n symu:n :}
   symn HIDX-SYMS-RETIRE
   SYMS CELL-VIEW  symn SYM-REC CELL / *  SYM-N @ SYM-REC CELL / *  ARENA-CELLS-ZERO
   SYM-STR symu +  SYM-STR-U @ symu - >span ARENA-ZERO
   symn SYM-N !
   symu SYM-STR-U ! ;

\ The token SGBAD names in text SS: where the parse read it, or, when that is
\ a copy the source does not hold, at SGA SGU where the checked text has SS's bytes.
: SGBAD-AT ( str -- ^u8 )
   {: ss:str :}
   SGBAD-A @ REJECTION:>SOURCE nip IF SGBAD-A @ EXIT THEN
   SGBAD-A @ ss STR:DATA - {: off:n :}
   off 0 <  off SGBAD-U @ + ss STR:LEN >  or IF SGBAD-A @ EXIT THEN
   SGA @ SGU @ >str CHECKED-OFF 0 < IF SGBAD-A @ EXIT THEN
   SGA @ SGU @ >str ss STR:= 0= IF SGBAD-A @ EXIT THEN
   SGA @ off + ;

\ The token SGBAD names in rejected text SS, a stored signature or a
\ storage type, or AT when SGBAD names none or the whole text.
: SGBAD-TOKEN ( str str -- str )
   {: ss:str at:str :}
   SGBAD @ 0=  SGBAD-U @ 0=  or  SGBAD-A @ ss STR:DATA =  SGBAD-U @ ss STR:LEN =  and  or
   IF at EXIT THEN
   ss SGBAD-AT SGBAD-U @ >str ;

\ Pins SGBAD-TOKEN; never a token the walk pinned.
: SGBAD-PIN ( str str -- )
   SGBAD-TOKEN RF-SIG PIN-REJECTED! ;

\ A neutral replay starts at zero and may overwrite caller rows, so rollback
\ savepoints preserve the rows alongside the depth.
: CK-USE-DEPTH ( -- n )
   CK-USE-ENGINE-DEPTH ;
: CK-USE-OFF@ ( n -- n )  2 * cells CK-USE-NAMES + @ ;
: CK-USE-LEN@ ( n -- n )  2 * 1 + cells CK-USE-NAMES + @ ;
: CK-USE-SLOT ( n -- ^u8 )  {: ix:n :}  SYM-STR ix CK-USE-OFF@ + ;

\ The scan is capped at USE-MAX so the loop stays inside the mirror whatever
\ the engine's depth cell holds.
: CK-USE-SCAN-N ( -- n )
   CK-USE-DEPTH
   dup 0 < IF drop 0 EXIT THEN
   dup USE-MAX > IF drop USE-MAX THEN ;

: CHECKER-USING-N ( -- n ) CK-USE-SCAN-N ;
: CHECKER-USING$ ( n -- str ) {: ix:n :}
   ix CK-USE-SLOT ix CK-USE-LEN@ >str ;

;package
package CHECKER-RESOLVE
: TOP-NAME$ ( -- str )
   data-base ENCLOSING:REC + @ {: outer:n :}
   outer 0 <> IF outer ELSE data-base PKG-REC-CELL + @ THEN {: top:n :}
   top 0= IF NULL-PTR 0 >str EXIT THEN
   top dbase@ - DREC / REC-AT CK-REC-NAME$ ;

EXPORT CHECKER-REG:SCRATCH{
EXPORT CHECKER-REG:}SCRATCH

\ The key `A:<head>`.
SCRATCH{
PTR-VARIABLE HEAD-KEY-P
SCRATCH-VARIABLE HEAD-KEY-CAP     \ HEAD-KEY-P's room, in cells
}SCRATCH
: HEAD-KEY ( -- ^u8 ) HEAD-KEY-P @ ;

\ The row of the open package's part `TOP:<name>`, NULL-PTR when no package is
\ open or no such part is recorded.
: PART-ROW ( str -- ^n ) {: s:str :}
   TOP-NAME$ {: t:str :}
   t STR:LEN 1 + s STR:LEN + {: ku:n :}
   t STR:LEN 0= IF NULL-PTR EXIT THEN
   HEAD-KEY-P HEAD-KEY-CAP  ku CELL / 1 +  1 ARENA-ROWS-ENSURE
   t STR:DATA HEAD-KEY t STR:LEN >span ARENA-COPY
   $3A HEAD-KEY t STR:LEN + c!
   s STR:DATA HEAD-KEY t STR:LEN 1 + + s STR:LEN >span ARENA-COPY
   HEAD-KEY ku >str BOOT:NAMESPACE-WL WL-PROBE ;
\ The row a qualifier's head names here, NULL-PTR for none: in A or its
\ part `A:<head>` first, then a top-level package.
: HEAD-ROW ( str -- ^n ) {: s:str :}
   s PART-ROW  dup NULL-PTR <> IF EXIT THEN
   drop
   s BOOT:NAMESPACE-WL WL-PROBE ;
;package
package CHECK

EXPORT CHECKER-RESOLVE:HEAD-ROW
EXPORT CHECKER-RESOLVE:PART-ROW

\ How many colons the name holds, and the index of its first, -1 for none.
: CHECKER-COLON-SCAN ( str -- n n )
   {: s:str :}
   0 -1 0 BEGIN dup s STR:LEN < WHILE
      s STR:DATA over + c@ $3A = IF
         >r  dup 0 < IF drop r@ THEN  swap 1 + swap  r>
      THEN
      1 +
   REPEAT drop ;

;package
package CHECKER-RESOLVE
EXPORT CHECK:CHECKER-COLON-SCAN

\ A holder is the namespace a declaration's generated words land in; a public
\ family's is its constructor package (docs/forth.md "Structures And Enums").
\ Uppercase every segment (package and family tail), double a literal '-' inside
\ each, join with single '-'. Escaping the tail too makes the map injective:
\ canonical segments never start or end with '-', so hyphen runs inside escaped
\ segments stay even-length and interior and each single '-' decodes uniquely.
\ Package `a-b` family `c` derives `A--B-C`; `a`+`b-c` derives `A-B--C`;
\ top-level `a-b-c` derives `A--B--C`; top level derives the bare escaped tail
\ (`result` -> `RESULT`).

PTR-VARIABLE HOLDER-P            \ the derived name, grown on demand
SCRATCH-VARIABLE HOLDER-CAP      \ HOLDER-P's room, in cells
variable HOLDER-U                \ derived-name length
: HOLDER-BUF ( -- ^u8 ) HOLDER-P @ ;

: HOLDER-C, ( n -- )
   HOLDER-P HOLDER-CAP  HOLDER-U @ CELL / 1 +  1 ARENA-ROWS-ENSURE
   HOLDER-BUF HOLDER-U @ + c!
   HOLDER-U @ 1 + HOLDER-U ! ;
: HOLDER-ESC ( str -- ) {: s:str :}   \ one uppercased '-'->'--' escaped segment
   0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@ dup 45 = IF
         drop 45 HOLDER-C, 45 HOLDER-C,
      ELSE STR:ASCII-UPPER HOLDER-C, THEN
      i 1 +
   REPEAT drop ;

\ The tail must already be canonical lowercase.
: HOLDER$ ( str str -- str ) {: ps:str ts:str :}   \ (pkg tail)
   0 HOLDER-U !
   ps STR:LEN 0 > IF ps HOLDER-ESC  45 HOLDER-C, THEN
   ts HOLDER-ESC
   HOLDER-BUF HOLDER-U @ >str ;

0 constant HOLDER-FREE
1 constant HOLDER-BY-PART
2 constant HOLDER-BY-FAMILY
3 constant HOLDER-BY-PART-FAMILY
4 constant HOLDER-BY-PACKAGE

\ What takes holder cs, given its CHECKER-COLON-SCAN: a part of the open
\ package, else a part's family or a package (top-level holder). A part's holder
\ that no part takes answers free here even when a family of the enclosing
\ package makes it, which only the family store can tell.
: HOLDER-STATE ( str n n -- n ) {: cs:str cn:n ci:n :}
   cn 0 = IF
      cs PART-ROW {: top:^ :}
      top NULL-PTR = IF
         cs HEAD-ROW NULL-PTR = IF HOLDER-FREE EXIT THEN
         HOLDER-BY-PACKAGE EXIT
      THEN
      top CELL + @ 0 = IF HOLDER-BY-PART-FAMILY EXIT THEN
      HOLDER-BY-PART EXIT
   THEN
   cs STR:DATA ci 1 + +  cs STR:LEN ci 1 + - >str  PART-ROW {: row:^ :}
   row NULL-PTR = IF HOLDER-FREE EXIT THEN
   HOLDER-BY-PART ;

\ The cause and help a rejection writes for holder state n, both empty when
\ the holder is free.
: HOLDER-WHY ( n -- str str ) {: by:n :}
   by HOLDER-BY-PART = IF
      s" a part of this package already bears its constructor package's name"
      s" rename the family or that part" EXIT THEN
   by HOLDER-BY-FAMILY = IF
      s" a family of the enclosing package already makes a constructor package of this name"
      s" rename this family or the part" EXIT THEN
   by HOLDER-BY-PART-FAMILY = IF
      s" a family of a part of this package already makes a constructor package of this name"
      s" rename this family or that part's family" EXIT THEN
   by HOLDER-BY-PACKAGE = IF
      s" a package already bears its constructor package's name"
      s" rename this family or that package" EXIT THEN
   s" " s" " ;

PTR-VARIABLE HOLDER-WORD-P       \ the word's name, grown on demand
SCRATCH-VARIABLE HOLDER-WORD-CAP \ HOLDER-WORD-P's room, in cells
variable HOLDER-WORD-U           \ the name's length

: HOLDER-WORD-C, ( n -- )
   HOLDER-WORD-P HOLDER-WORD-CAP  HOLDER-WORD-U @ CELL / 1 +  1 ARENA-ROWS-ENSURE
   HOLDER-WORD-P @ HOLDER-WORD-U @ + c!
   HOLDER-WORD-U @ 1 + HOLDER-WORD-U ! ;

\ The word tail ts names in holder h, which is spelled past its part's `A:`;
\ its own buffer, so h may be the one HOLDER$ answered.
: HOLDER-WORD$ ( str str -- str ) {: h:str ts:str :}
   0 HOLDER-WORD-U !
   h CHECKER-COLON-SCAN nip 1 + {: skip:n :}
   h STR:LEN skip ?do h STR:DATA i + c@ HOLDER-WORD-C, loop
   58 HOLDER-WORD-C,
   ts STR:LEN 0 ?do ts STR:DATA i + c@ STR:ASCII-UPPER HOLDER-WORD-C, loop
   HOLDER-WORD-P @ HOLDER-WORD-U @ >str ;
;package
package CHECK

\ A name's tail as written: past its one inner colon, if it has one.
: ROW-TAIL$ ( str -- str ) {: s:str :}
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 1 <>  ci 0 =  or  ci s STR:LEN 1 - =  or IF s EXIT THEN
   s STR:DATA ci + 1 +  s STR:LEN ci - 1 - >str ;

\ The using mirror and a sym hold a package's name folded; its row spells it
\ as the program wrote it. A name no row holds is answered as given.
: PACKAGE-NAME$ ( str -- str ) {: s:str :}
   s STR:LEN 0= IF s EXIT THEN
   s BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE {: row:^ :}
   row NULL-PTR = IF s EXIT THEN
   row CK-REC-NAME$ ;

\ A used package's qualifier here, its row's tail, and whether that tail
\ reaches it here rather than a part of the open package of that name.
: USED-QUAL ( str -- str bool ) {: s:str :}
   s BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE {: row:^ :}
   s PACKAGE-NAME$ ROW-TAIL$ {: t:str :}
   t  t HEAD-ROW row = ;

\ S names a package that a part of the open package hides.
: EMIT-HIDER ( str -- ) {: s:str :}
   s" rename the part `" REJECTION:EMIT-STR
   s PART-ROW CK-REC-NAME$ REJECTION:EMIT-STR
   s" `, which hides package `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` here" REJECTION:EMIT-STR ;

: EMIT-QUALIFIED ( str str -- ) {: p:str w:str :}
   p REJECTION:EMIT-STR  58 REJECTION:EMIT1  w REJECTION:EMIT-STR ;

\ Using slot ix is set in mask and no earlier slot set in it names its package.
: UPKG-FIRST? ( n n -- bool ) {: ix:n mask:n :}
   1 ix lshift mask and 0= IF RES-FALSE EXIT THEN
   RES-TRUE  ix 0 ?DO
      1 i lshift mask and 0 <> IF
         i CHECKER-USING$ ix CHECKER-USING$ STR:= IF drop RES-FALSE THEN
      THEN
   LOOP ;
: UPKG-QUAL ( n -- str bool ) CHECKER-USING$ USED-QUAL ;
: UPKG-REACHED? ( n n -- bool ) {: ix:n mask:n :}
   ix mask UPKG-FIRST? 0= IF RES-FALSE EXIT THEN
   ix UPKG-QUAL nip ;
: UPKG-N ( n -- n ) {: mask:n :}
   0  CHECKER-USING-N 0 ?DO i mask UPKG-REACHED? IF 1 + THEN LOOP ;

: UPKG-NOTE ( n -- ) {: mask:n :}
   s" packages" REJECTION:NOTE
   0  CHECKER-USING-N 0 ?DO
      i mask UPKG-FIRST? IF
         dup 0 <> IF s" , " REJECTION:EMIT-STR THEN
         i CHECKER-USING$ PACKAGE-NAME$ REJECTION:EMIT-STR  1 +
      THEN
   LOOP drop ;
\ What precedes the k-th of n spellings: nothing, `, `, or ` or ` the last.
: UPKG-SEP ( n n -- ) {: k:n n:n :}
   k 0= IF EXIT THEN
   k 1 + n = IF s"  or " ELSE s" , " THEN REJECTION:EMIT-STR ;
\ The qualified spelling of s in each package its qualifier reaches here.
: UPKG-SPELLINGS ( str n -- ) {: s:str mask:n :}
   mask UPKG-N {: n:n :}
   0  CHECKER-USING-N 0 ?DO
      i mask UPKG-REACHED? IF
         dup n UPKG-SEP
         96 REJECTION:EMIT1  i UPKG-QUAL drop s EMIT-QUALIFIED
         96 REJECTION:EMIT1  1 +
      THEN
   LOOP drop ;
\ The packages note and the help of s, a `what` public in each package of
\ mask: the spellings that reach one here, then the part hiding each other.
: UPKG-HELP ( str str n -- ) {: ws:str s:str mask:n :}
   mask UPKG-NOTE
   REJECTION:HELP
   mask UPKG-N {: n:n :}
   n 0 <> IF
      s" write the package's name before the " REJECTION:EMIT-STR
      ws REJECTION:EMIT-STR  s" , as " REJECTION:EMIT-STR
      s mask UPKG-SPELLINGS
   THEN
   n  CHECKER-USING-N 0 ?DO
      i mask UPKG-FIRST?  i mask UPKG-REACHED? 0=  and IF
         dup 0 <> IF s" , or " REJECTION:EMIT-STR THEN
         i UPKG-QUAL drop EMIT-HIDER  1 +
      THEN
   LOOP drop ;
\ The packages note and the help of the ambiguous family tail s.
: SGBAD-AMBIG-HELP ( str -- ) {: s:str :}
   s" type family" s SGBAD-USED @ UPKG-HELP ;

\ The label for SGBAD's kind of fault, S for a fault of no other kind. The
\ return and unsupplied kinds name the whole row, so their label sits on the
\ caller's fallback: a signature's declaring name, or the storage type.
: SGBAD-LABEL$ ( str -- str ) {: s:str :}
   SGBAD-RETURN? IF s" its signature moves the return stack" EXIT THEN
   SGBAD-AMBIG? IF s" ambiguous here" EXIT THEN
   SGBAD-UNKNOWN? IF s" no type has this name" EXIT THEN
   SGBAD-BAREPTR? IF s" `^` with no element type" EXIT THEN
   SGBAD-ARITY? IF s" wrong number of type arguments" EXIT THEN
   SGBAD-BINDERS? IF s" too many binders nest here" EXIT THEN
   SGBAD-DEPTH? IF s" nested too deep to record" EXIT THEN
   SGBAD-UNSUPPLIED? SGBAD-ROOT @ and IF s" it gives a `C2-MEM:root<a>` view no input supplies" EXIT THEN
   SGBAD-UNSUPPLIED? IF s" its outputs name a variable no input supplies" EXIT THEN
   s ;

\ A row is deep by its cells or by the types it nests.
: DEPTH-SUGGEST$ ( -- str )
   s" keep bulk values in a buffer instead of on the stack, and name an inner callback's effect in a word of its own" ;

: CODE-SPAN ( str -- ) 96 REJECTION:EMIT1 REJECTION:EMIT-STR 96 REJECTION:EMIT1 ;
: SGBAD-ARITY-FIX ( str -- ) {: t:str :}
   s" give " REJECTION:EMIT-STR  t CODE-SPAN  32 REJECTION:EMIT1
   SGBAD-AR-DECL @ REJECTION:EMIT-U
   SGBAD-AR-DECL @ 1 = IF s"  type argument" ELSE s"  type arguments" THEN
   REJECTION:EMIT-STR ;
\ In a local's annotation l starts the pin FAILTK FAILTU, the local's token
\ `l:type` that holds t, so the example is that token with `^u8` for `ptr`.
: SGBAD-UNKNOWN-FIX ( str str -- ) {: t:str l:str :}
   t s" ptr" STR:= IF
      s" spell a pointer `^T`, `^` joined to the type it points at, as in `" REJECTION:EMIT-STR
      l STR:LEN 0= IF s" ^u8`" REJECTION:EMIT-STR EXIT THEN
      SGBAD-LOCAL @ 1 = IF l REJECTION:EMIT-STR  s" :^u8`" REJECTION:EMIT-STR EXIT THEN
      l STR:DATA  t STR:DATA l STR:DATA -  >str REJECTION:EMIT-STR  s" ^u8" REJECTION:EMIT-STR
      t STR:DATA t STR:LEN +  FAILTK FAILTU @ +  over -  >str REJECTION:EMIT-STR  96 REJECTION:EMIT1 EXIT
   THEN
   s" write a type in scope or a one-letter type variable in place of " REJECTION:EMIT-STR
   t CODE-SPAN ;

\ Whether a type token starts after byte c: a blank, `<`, `,`, `[` or `^`.
: TOKEN-LEAD? ( n -- bool ) {: c:n :}
   c 32 <=  c 60 = or  c 44 = or  c 91 = or  c 94 = or ;
\ The offset of the first `forall<` that starts a token of s, or its length when it
\ holds none; one inside a longer name, as in `forallish<`, is not a binder.
: FORALL-AT ( str -- n ) {: s:str :}
   0 BEGIN dup 7 + s STR:LEN <= WHILE
      s STR:DATA over + 7 >str s" forall<" STR:= IF
         dup 0= IF EXIT THEN
         s STR:DATA over + 1 - c@ TOKEN-LEAD? IF EXIT THEN
      THEN
      1 +
   REPEAT drop s STR:LEN ;

\ The offset of the `>` that closes the first `<` at or past offset i of s,
\ or its length when none does.
: ANGLE-CLOSE ( str n -- n ) {: s:str i:n :}
   0 i BEGIN dup s STR:LEN < WHILE
      s STR:DATA over + c@ 60 = IF swap 1 + swap THEN
      s STR:DATA over + c@ 62 = IF
         swap 1 - swap
         over 0= IF nip EXIT THEN
      THEN
      1 +
   REPEAT nip ;
\ The first binder in s, `forall` through the `>` that closes it; s when it
\ holds none.
: FORALL-SPAN ( str -- str ) {: s:str :}
   s FORALL-AT {: i:n :}
   i s STR:LEN = IF s EXIT THEN
   s STR:DATA i +  s i ANGLE-CLOSE 1 + s STR:LEN min i - >str ;
\ Emits s with each binder's head, as `forall<p,`, and its closing `>` cut,
\ so the binder's body stands in its place.
: EMIT-UNBOUND ( str -- ) {: s:str :}
   s FORALL-AT {: i:n :}
   s STR:DATA i >str REJECTION:EMIT-STR
   i s STR:LEN = IF EXIT THEN
   s i ANGLE-CLOSE {: e:n :}
   i BEGIN dup e < IF s STR:DATA over + c@ 44 <> ELSE RES-FALSE THEN WHILE 1 + REPEAT
   1 + e min {: b:n :}
   s STR:DATA b +  e b -  >str RECURSE
   e s STR:LEN < IF s STR:DATA e + 1 +  s STR:LEN e - 1 - >str  RECURSE THEN ;
\ The help of a verdict other than the ambiguous one: t is the token it
\ rejects, l the local whose annotation that is, empty in a signature.
: SGBAD-FIX ( str str -- ) {: t:str l:str :}
   SGBAD-RETURN? IF
      s" remove the return-stack clause, or write `| U -- U` with one row variable on both sides"
      REJECTION:EMIT-STR EXIT
   THEN
   SGBAD-UNKNOWN? IF t l SGBAD-UNKNOWN-FIX EXIT THEN
   SGBAD-BAREPTR? IF
      s" follow `^` with its element type, as `^u8` or `^a`" REJECTION:EMIT-STR EXIT
   THEN
   SGBAD-ARITY? IF t SGBAD-ARITY-FIX EXIT THEN
   SGBAD-BINDERS? l STR:LEN 0= and IF
      s" name an inner callback's effect in a word of its own, so this signature nests fewer binders"
      REJECTION:EMIT-STR EXIT
   THEN
   SGBAD-DEPTH? IF DEPTH-SUGGEST$ REJECTION:EMIT-STR EXIT THEN
   SGBAD-UNSUPPLIED? SGBAD-ROOT @ and IF
      s" take the `C2-MEM:root<a>` view as an input: only `C2-MEM:WITH-MUT` makes one"
      REJECTION:EMIT-STR EXIT
   THEN
   SGBAD-UNSUPPLIED? IF
      s" name each output scope or region variable in an input too, or drop it from the outputs"
      REJECTION:EMIT-STR EXIT
   THEN
   \ A local's annotation holds no binder: the example is it with each one cut.
   SGBAD-SCHEME? SGBAD-BINDERS? or IF
      s" write the type without `forall`: its type variables are then the definition's, as in `"
      REJECTION:EMIT-STR  l STR:DATA l STR:LEN 1 + >str REJECTION:EMIT-STR
      l STR:DATA l STR:LEN 1 + +  FAILTK FAILTU @ +  over - >str
      EMIT-UNBOUND  96 REJECTION:EMIT1 EXIT
   THEN
   l STR:LEN 0= IF
      s" write the stack effect as `( inputs -- outputs )`, type tokens on each side of one `--`"
      REJECTION:EMIT-STR EXIT
   THEN
   s" write one whole type after `" REJECTION:EMIT-STR  l REJECTION:EMIT-STR
   s" :`, as in `" REJECTION:EMIT-STR  l REJECTION:EMIT-STR  s" :n`" REJECTION:EMIT-STR ;

\ The help of stored signature ss's rejection, declared at AT. A fix
\ names the token SGBAD rejects, even when it is the whole row.
: SGBAD-HELP ( str str -- ) {: ss:str at:str :}
   SGBAD-AMBIG? IF ss at SGBAD-TOKEN SGBAD-AMBIG-HELP EXIT THEN
   REJECTION:HELP  ss SGBAD-AT {: p:^ :}
   p SGBAD-U @ >str  p 0 >str SGBAD-FIX ;

: SIG-WS? {: c :}  c 32 <= ;
: SIG-LTRIM ( str -- str ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ SIG-WS? 0= IF dup s STR:DATA + s STR:LEN rot - >str EXIT THEN
      1 +
   REPEAT drop s STR:DATA 0 >str ;
: SIG-RTRIM ( str -- str ) {: s:str :}
   s STR:LEN BEGIN dup 0 > WHILE
      s STR:DATA over 1 - + c@ SIG-WS? IF 1 - ELSE s STR:DATA swap >str EXIT THEN
   REPEAT drop s STR:DATA 0 >str ;
: SIG-TRIM ( str -- str )  SIG-LTRIM SIG-RTRIM ;
: FIRST-TOKEN ( str -- str ) {: s:str :}
   0 BEGIN
      dup s STR:LEN < IF s STR:DATA over + c@ SIG-WS? 0= ELSE RES-FALSE THEN
   WHILE 1 + REPEAT
   s STR:DATA swap >str ;

: DEPTH-REASON$ ( -- str )
   s" effect too deep to record" ;

: BINDERS-REASON ( -- )
   s" more than " REJECTION:EMIT-STR  BINDER-DEPTH-MAX REJECTION:EMIT-U
      s"  nested binders" REJECTION:EMIT-STR ;

: DEPTH-COUNTS ( -- )
   s"  (more than " REJECTION:EMIT-STR  EFFECT-DEPTH-MAX REJECTION:EMIT-U
   s"  levels)" REJECTION:EMIT-STR ;

\ The reason a signature too large to record names the limit it passed.
: BADSIG-REASON ( -- )
   SGBAD-BINDERS? IF BINDERS-REASON EXIT THEN
   DEPTH-REASON$ REJECTION:EMIT-STR  DEPTH-COUNTS ;

\ Prints the rejection of stored signature SS declared at the name AT as
\ read, placed at SGBAD-TOKEN, up to its help; the caller ends it. A generated
\ word (a STRUCTURE's MAKE) has no signature text, so no note quotes one.
: SGBAD-REJECTION ( str str -- )
   {: ss:str at:str :}
   SGBAD-AMBIG? IF s" E-USING-AMBIGUOUS" ELSE s" E-BAD-STORED-SIGNATURE" THEN
   REJECTION:OPEN
   s" the signature of `" REJECTION:EMIT-STR  at REJECTION:EMIT-STR
   s" ` cannot be recorded" REJECTION:EMIT-STR
   ss at SGBAD-TOKEN REJECTION:AT
   s" the signature does not parse here" SGBAD-LABEL$ REJECTION:EMIT-STR
   ss SIG-TRIM {: t:str :}
   t STR:LEN 0 > IF s" signature" REJECTION:NOTE  t REJECTION:EMIT-CUT THEN
   SGBAD-SIZE? IF s" reason" REJECTION:NOTE  BADSIG-REASON THEN
   ss at SGBAD-HELP ;

\ AT is the declaring name as the caller read it, which the record names and
\ places.
: USIG-ADD-BAD ( str str -- )
   {: ss:str at:str :}
   WRITE-WINDOW-CK                       \ a rejection moves the latches too
   0 RECW !                              \ no record stored: nothing to publish wide
   ss at SGBAD-REJECTION
   MULTI-ERR? IF REJECTION:KEEP EXIT THEN
   ss at SGBAD-PIN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ An effect with these rows deeper than a record holds is a stored signature
\ no record can hold, whatever path records it: rejected as a bad one by the
\ bound it passes. The result is false after that rejection returns, true when
\ the rows fit.
: USIG-DEPTH-FITS? ( str str n n n n -- bool )
   {: ss:str at:str din:n dout:n rin:n rout:n :}
   din dout rin rout ROWS-DEPTH {: depth:n :}
   depth EFFECT-DEPTH-MAX <= if RES-TRUE exit then
   ss SGBAD-DEPTH-KIND SGBAD-SET
   ss at USIG-ADD-BAD RES-FALSE ;

: SGBAD-UNFIT! ( str n n n n -- )
   {: ss:str din:n dout:n rin:n rout:n :}
   din dout rin rout ROWS-DEPTH {: depth:n :}
   depth EFFECT-DEPTH-MAX > IF ss SGBAD-DEPTH-KIND SGBAD-SET THEN ;

\ The binder that opens a scope scheme in signature SS, `forall` through
\ its `<`; the declaring name AT when the text holds none.
: SCHEME-BINDER ( str str -- str )
   {: ss:str at:str :}
   ss FORALL-AT {: start:n :}
   start ss STR:LEN = IF at EXIT THEN
   start BEGIN dup ss STR:LEN < IF ss STR:DATA over + c@ 60 <> ELSE RES-FALSE THEN WHILE 1 + REPEAT
   {: end:n :}
   end ss STR:LEN < IF ss STR:DATA start +  end start - 1 + >str EXIT THEN
   at ;

\ A stored signature SS, declared at the name AT as read, that binds a
\ callback scope.
: USIG-SCHEME-REJECT ( str str -- )
   {: ss:str at:str :}
   s" E-BAD-SIGNATURE" REJECTION:OPEN
   s" the declared signature of `" REJECTION:EMIT-STR  at REJECTION:EMIT-STR
   s" ` binds a callback scope" REJECTION:EMIT-STR
   ss at SCHEME-BINDER REJECTION:AT
   s" binder in a declared signature" REJECTION:EMIT-STR
   s" signature" REJECTION:NOTE  ss SIG-TRIM REJECTION:EMIT-CUT
   REJECTION:HELP
   s" drop the binder from the signature of `" REJECTION:EMIT-STR  at REJECTION:EMIT-STR
   s" `: only a checked `:` definition binds a callback scope" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Records the rows of signature text SA; LEFT, the check left the body they declare
\ to the run. Answers the row's outcome.
: USIG-ADD-ROWS ( str str n n n n bool bool -- n )
   {: ss:str at:str din dout rin rout external:bool left:bool :}
   SGBAD @ if ss at USIG-ADD-BAD CHECKER-ROW:REJECTED exit then
   SIG-UNRES @ IF CHECKER-ROW:QUIET EXIT THEN
   ss din dout rin rout SGBAD-UNFIT!
   SGBAD @ if ss at USIG-ADD-BAD CHECKER-ROW:REJECTED exit then
   left IF din LEAVE-QUOTS  dout LEAVE-QUOTS ELSE din KEEP-QUOTS  dout KEEP-QUOTS THEN
   din dout rin rout SGHASR @ external E-ADD-EFFECT
   CHECKER-ROW:KEPT ;

\ AT is the declaring name as read. Answers the row's outcome,
\ CHECKER-ROW:REJECTED only after a rejection that returns.
: USIG-ADD-AS ( str str bool -- n )
   {: ss:str at:str external:bool :}
   NEW
   SGBAD-CLEAR
   ss PARSE-SIG-RAW {: din:n dout:n rin:n rout:n :}
   \ No check verifies these rows, so none may bring a callback binder; a signature
   \ that did not parse gets USIG-ADD-ROWS's record instead.
   din SCHEME-TYPE? dout SCHEME-TYPE? or
   rin SCHEME-TYPE? or rout SCHEME-TYPE? or  SGBAD @ 0= and IF
      ss at USIG-SCHEME-REJECT
   THEN
   ss at din dout rin rout external RES-FALSE USIG-ADD-ROWS ;

: USIG-SYM@ ( ^u8 -- n )
   ER.SYM @ ;

\ FEP = the NEWEST record for sym when that record is active, cleared when it
\ is deleted or there is none; the returned record end is the cache dependency,
\ since a rewind below it can change the answer.
: SCAN-USIGS-SYM ( n -- n )
   {: sym:n :}
   FEP-CLEAR
   sym USIG-NEWEST-VISIBLE dup 0= if exit then
   1 - E-PTR {: rec:^ :}
   rec E-NEXT@
   rec ER.ACTIVE @ EFF-DELETED <>
   if rec FEP-SET then ;

: E-INST-COUNTS ( n n -- ) {: tvn:n rvn:n :}
   0 EI-REC !
   EI-MEMO-GEN @ 1 + EI-MEMO-GEN !  0 EI-MEMO-N !
   E-I-AK-RESET
   tvn rvn TV-ENSURE-MAX
   0 begin dup tvn < while
      UNBOUND over cells EI-TV + !
      1 +
   repeat drop
   0 begin dup rvn < while
      UNBOUND over cells EI-RV + !
      1 +
   repeat drop ;

: E-INST-RESET ( ^u8 -- ) {: h:^ :}
   h E-TVN@ h E-RVN@ E-INST-COUNTS
   h E-OFF 1+ EI-REC ! ;

\ FRESH may grow (relocate) the EI arena, so re-fetch the slot address after
\ it: a base cached across FRESH would store into the freed buffer.
\ A var it mints takes letter, the one its node stores.
: E-I-TV ( n n -- n ) {: id:n letter:n :}
   id cells EI-TV + @ UNBOUND = if
      FRESH  EI-REC @ over TVO!  id over TVI!  letter over TVS!
      MK-VAR id cells EI-TV + !
   then id cells EI-TV + @ ;

: E-I-RV ( n -- n ) {: id:n :}
   id cells EI-RV + @ UNBOUND = if
      FRESH MK-ROW id cells EI-RV + !
   then id cells EI-RV + @ ;

: E-I-AK-IDX ( n -- n )
   negate 1 - ;

: E-I-AK ( str n -- str n ) {: s:str k:n :}
   k 0 >= if s k exit then
   k E-I-AK-IDX dup 1+ EI-AK-ENSURE
   dup 1+ EI-AK-HW @ max EI-AK-HW !
   EI-AK dup @ UNBOUND = if s RIGID-AK-MINT over ! then @
   {: id:n :}
   s id ;

: E-I-STR ( ^u8 ^u8 -- str ) {: node:^ pool:^ :}
   pool node EN.A @ + node EN.B @ >str ;

\ The variable E-AK-BIND gave the slot of record key k, else 0.
: E-AK-BOUND ( n -- n ) {: k:n :}
   k 0 >= IF 0 EXIT THEN
   k E-I-AK-IDX {: idx:n :}
   idx EI-AK-HW @ >= IF 0 EXIT THEN
   idx EI-AK-VAR @ ;

\ A called word's fresh name on a plain input is a variable at every occurrence,
\ which the input unify binds to the argument's identity; E-I-AK mints the rest.
: E-AK-BIND-SLOT ( ^u8 -- ) {: node:^ :}
   node EN.C @ {: k:n :}
   k 0 >= IF EXIT THEN
   k E-I-AK-IDX {: idx:n :}
   idx 1+ EI-AK-ENSURE
   idx EI-AK-VAR @ 0 <> IF EXIT THEN
   node USIGS E-I-STR {: t:str :}
   FRESH MK-VAR idx EI-AK-VAR !
   t 0 MK-ATOM-K idx EI-AK-NAME !
   idx 1+ EI-AK-HW @ max EI-AK-HW ! ;

: E-AK-BIND ( n -- ) {: off:n :}
   off 0= IF EXIT THEN
   off E-PTR {: node:^ :}
   node EN.TAG @ case
      EN-PUSH of  node EN.A @ RECURSE  node EN.B @ RECURSE  endof
      EN-PTR of  node EN.A @ RECURSE  endof
      EN-PARAM of
         0 BEGIN dup node EN.C @ < WHILE
            dup cells node EN.D @ + E-PTR CELL-VIEW @ RECURSE
            1 +
         REPEAT drop
      endof
      EN-ATOM of  node E-AK-BIND-SLOT  endof
   endcase ;

: E-INST-PUSH? ( n ^u8 -- bool ) {: off:n pool:^ :}
   off 0= IF RES-FALSE EXIT THEN
   pool off + EN.TAG @ EN-PUSH = ;

: TOP-CELL-LOAD ( n ^u8 ^u8 -- n )
   {: cell:n node:^ pool:^ :}
   pool TOP-READ-P @ BYTE-VIEW <> IF cell EXIT THEN
   node EN.D @ cell P-LOST!
   node EN.E @ 0 <> IF
      CP-LIT node EN.F @ 0 0 CP-NEW cell P-PROOF!
   THEN
   cell ;

: E-INST-FROM ( n ^u8 -- n ) {: off:n pool:^ :}
   off 0= if 0 exit then
   pool off + >r
   r@ EN.TAG @ case
      EN-CON of  r@ EN.A @ MK-CON r> drop  endof
      EN-VAR of
         r@ EN.A @ r@ EN.E @ E-I-TV
         r@ EN.B @ TVK-RAW = IF dup PAY TVK-RAW! THEN       \ restore persisted RAW kind on the fresh var
         r@ EN.B @ TVK-NULL  = IF dup PAY TVK-NULL!  THEN   \ and the base-address kinds: `NULL-PTR`
         r@ EN.B @ TVK-DBASE = IF dup PAY TVK-DBASE! THEN   \ and `data-base`
         r@ EN.B @ TVK-OFF   = IF dup PAY TVK-OFF!   THEN   \ and an offset row's pointee provenance
         r@ EN.B @ TVK-SCOPE = IF dup PAY TVK-SCOPE! THEN
         r@ EN.B @ TVK-REGION = IF dup PAY TVK-REGION! THEN
         r@ EN.B @ TVK-CELL = IF dup PAY TVK-CELL! THEN
         r@ EN.B @ TVK-BASE-ONLY = IF dup PAY TVK-BASE-ONLY! THEN
         r@ EN.B @ TVK-STORED = IF dup PAY TVK-STORED! THEN
         r@ EN.B @ TVK-ADDR = IF dup PAY TVK-ADDR! THEN
         r@ EN.B @ TVK-MOVED = IF dup PAY TVK-MOVED! THEN
         r@ EN.C @ 0 <> IF r@ EN.C @ over PAY NSCOPE-SET THEN
         r@ EN.D @ 0 <> IF dup PAY NLINEAR! THEN
         r> drop
      endof
      EN-ROW of
         r@ EN.A @ E-I-RV
         r@ EN.B @ RVK-QUOT = IF dup PAY RVK-QUOT! THEN
         r@ EN.B @ RVK-INFERRED = IF dup PAY RVK-INFERRED! THEN
         r@ EN.C @ 0 <> IF dup PAY NSCOPE! THEN
         r> drop
      endof
      EN-PTR of r@ EN.A @ pool RECURSE MK-PTR r> drop endof
      EN-PUSH of
         \ A row's spine is a loop, so its length costs no depth.
         r@ EN.A @ pool RECURSE 0 MK-PUSH                  \ ( head )
         r@ pool TOP-CELL-LOAD
         dup r> EN.B @                                     \ ( head last next )
         BEGIN dup pool E-INST-PUSH? WHILE
            pool swap + >r
            r@ EN.A @ pool RECURSE 0 MK-PUSH               \ ( head last p )
            r@ pool TOP-CELL-LOAD
            tuck swap P-REST!                              \ ( head p )
            r> EN.B @                                      \ ( head p next )
         REPEAT
         pool RECURSE swap P-REST!                         \ ( head )
      endof
      EN-STALE of                                 \ EN.A 0: a cell lost to a live scope; EN.B: TOP-UNKNOWN
         pool TOP-READ-P @ BYTE-VIEW <> IF
            s" checker: stale type outside interpret row" EXIT-STATUS:INTERNAL die
         THEN
         r@ EN.B @ 0 <> IF TOP-UNKNOWN @ ELSE
            r@ EN.A @ dup 0= IF drop CC-N MK-CON ELSE pool RECURSE THEN MK-STALE
         THEN r> drop
      endof
      EN-QUOT of
         r@ EN.A @ pool RECURSE
         r@ EN.B @ pool RECURSE
         r@ EN.C @ pool RECURSE
         r@ EN.D @ pool RECURSE
         MK-QUOT
         dup Q>FACTS r@ EN.E @ or over Q-FACTS!
         r@ EN.I @ pool RECURSE over Q-BLOCK!
         r> drop
      endof
      EN-FORALL of
         r@ EN.B @ pool RECURSE
         r@ EN.C @ pool RECURSE
         r@ EN.D @ r@ EN.A @ pool RECURSE MK-FORALL-IN r> drop
      endof
      EN-BVAR of r@ EN.A @ MK-BVAR r> drop endof
      EN-ATOM of
         pool USIGS = IF r@ EN.C @ E-AK-BOUND ELSE 0 THEN {: bound:n :}
         bound 0 <> IF bound ELSE
            r@ pool E-I-STR r@ EN.C @
            pool USIGS = pool TOP-READ-P @ BYTE-VIEW = or IF E-I-AK THEN
            MK-ATOM-K
         THEN r> drop endof
      EN-PARAM of
         r@ {: np:^ :}
         np EN.C @ {: argc:n :}
         np EN.D @ {: run:n :}                      \ arg-run offset in USIGS
         np PTR>N {: key:n :}
         key EI-MEMO@ dup 0= IF
            drop
            PARAM-SCR-N @                           \ reentrant scratch mark (base) on the data stack
            0 BEGIN dup argc < WHILE                \ data-stack index (RECURSE-safe)
               dup cells run + pool + CELL-VIEW @ pool RECURSE PARAM-SCR+
               1 +
            REPEAT drop
            np pool E-I-STR np EN.H @ MK-PARAM           \ ( base a u fam -- t )
            dup np EN.E @ swap PAY cells PARAMHID + !
            key over EI-MEMO!
         ELSE
            PARAM-SCR-N @ swap                      \ ( base hit )
            0 BEGIN dup argc < WHILE
               2dup PARAM>ARG PARAM-SCR+
               1 +
            REPEAT 2drop
            np pool E-I-STR np EN.H @ MK-PARAM
            dup np EN.E @ swap PAY cells PARAMHID + !
         THEN
         r> drop
      endof
      r> drop 0 swap
   endcase ;

: E-INST ( n -- n ) USIGS E-INST-FROM ;

-1 constant STORAGE-DEFERRED

\ --- linear kind: polarity-aware multiplicity of an applied effect ------------
\ LVM-IN and LVM-OUT count each var id below the effect's E-TVN@ on their side.
256 constant LVM-INIT
SCRATCH{
PTR-VARIABLE LVM-IN-P   PTR-VARIABLE LVM-OUT-P   variable LVM-CAP
}SCRATCH
: LVM-IN ( -- ^n ) LVM-IN-P @ ;
: LVM-OUT ( -- ^n ) LVM-OUT-P @ ;


: LVM-ENSURE ( n -- )
   {: need:n :}
   need LVM-CAP @ <= IF exit THEN
   need LVM-CAP @ 2 * max LVM-INIT max {: nc:n :}
   LVM-IN-P @ LVM-CAP @ cells nc cells SR-GROW LVM-IN-P !
   LVM-OUT-P @ LVM-CAP @ cells nc cells SR-GROW LVM-OUT-P !
   nc LVM-CAP ! ;


: LVM-CLEAR ( n -- )
   {: tvn:n :}
   tvn LVM-ENSURE
   tvn 0 ?do
      0 LVM-IN i cells + !
      0 LVM-OUT i cells + !
   loop ;


: LVM-BUMP ( n n bool -- )
   {: tvn:n v:n pol:bool :}
   v 0 < v tvn >= or IF exit THEN
   pol IF LVM-OUT ELSE LVM-IN THEN v cells + 1 swap +! ;


\ A quotation's rows flip polarity: the word supplies the quotation's inputs and
\ receives its outputs.
: EN-COUNT ( n n bool -- )
   {: tvn:n off:n pol:bool :}
   off 0= IF exit THEN
   off E-PTR >r
   r@ EN.TAG @ case
      EN-VAR of tvn r@ EN.A @ pol LVM-BUMP r> drop endof
      EN-PUSH of
         tvn r@ EN.A @ pol RECURSE
         tvn r@ EN.B @ pol RECURSE
         r> drop
      endof
      EN-PTR of
         tvn r@ EN.A @ pol RECURSE
         r> drop
      endof
      EN-QUOT of
         tvn r@ EN.A @ pol 0= RECURSE
         tvn r@ EN.B @ pol RECURSE
         tvn r@ EN.C @ pol 0= RECURSE
         tvn r@ EN.D @ pol RECURSE
         r> drop
      endof
      EN-FORALL of tvn r@ EN.A @ pol RECURSE r> drop endof
      EN-PARAM of
         r@ {: np:^ :}
         0 BEGIN dup np EN.C @ < WHILE
            >r tvn r@ cells np EN.D @ + E-PTR CELL-VIEW @ pol RECURSE r>
            1 +
         REPEAT drop
         r> drop
      endof
      r> drop
   endcase ;


: LVM-UNEQUAL? ( n -- bool )
   cells dup LVM-IN + @ swap LVM-OUT + @ <> ;


: LIN-EFF-PASS ( ^u8 -- )
   {: h:^ :}
   LIN-ANY? 0= IF exit THEN
   OK @ 0= IF exit THEN
   h ER.SYM @ CTOR-ROW?-XT IF exit THEN
   h E-TVN@ {: tvn:n :}
   tvn LVM-CLEAR
   tvn h E-DIN@ RES-FALSE EN-COUNT
   tvn h E-DOUT@ RES-TRUE EN-COUNT
   0 BEGIN dup tvn < WHILE
      dup {: k:n :}
      k cells EI-TV + @ {: r:n :}
      r UNBOUND <> IF
         r T-RES {: rr:n :}
         rr LIN-CON? IF
            k LVM-UNEQUAL? IF MD-LINEAR-EFFECT MDIAG!  0 OK ! THEN
         ELSE
            rr TAG T-VAR = IF
               k LVM-UNEQUAL? IF rr PAY LIN-TAINT THEN
            THEN
         THEN
      THEN
      1 +
   REPEAT drop ;

: RIGID-DOMAIN-REASON ( n n -- n )
   {: de:n da:n :}
   de da <> IF MD-RIGID-XDOM EXIT THEN
   de 1 = IF MD-RIGID-REGION EXIT THEN
   de 2 = IF MD-RIGID-EXTENT EXIT THEN
   MD-RIGID-GEN ;

\ A rejected identity is captured as a one-cell mismatch: a new identity of the
\ name's domain against the one held.
: RIGID-HELD-REJECT ( n n -- ) {: held:n want:n :}
   FAILSET @ 0= IF
      0 UF-SET !  -1 CUR-UPOS !
      held want U-FAIL
      want FRESH MK-ROW MK-PUSH  held FRESH MK-ROW MK-PUSH  UF-CAPTURE
   THEN
   0 OK ! ;

32 constant NP-CAP                                   \ >= 26 single-letter quantifiers
create NP-ORIG NP-CAP cells allot   variable NP-ORIG-N   \ distinct declared quantifier ids

: NP-DECLARED? ( n -- bool ) {: r:n :}   \ variable r is a declared quantifier's root
   0 BEGIN dup NP-ORIG-N @ < WHILE
      dup cells NP-ORIG + @ MK-VAR T-RES
      dup ISVAR IF PAY r PAY = IF drop RES-TRUE EXIT THEN ELSE drop THEN
      1 +
   REPEAT drop RES-FALSE ;

\ RECUR-MAP pairs a declared id with the cached effect's number for it. A
\ RECUR-INST row: declared id, instance, RECURSE's TSTART, TOKIX, length.
SCRATCH{
create RECUR-MAP NP-CAP 2 * cells allot   variable RECUR-MAP-N
PTR-VARIABLE RECUR-INST-P   variable RECUR-INST-CAP   variable RECUR-INST-N
create RECUR-MARK NP-CAP cells allot
}SCRATCH

\ The number E-BUILD-EFFECT just gave declared id, -1 for none.
: RECUR-LOCAL ( n -- n )
   MK-VAR T-RES dup ISVAR 0= IF drop -1 EXIT THEN
   PAY {: r:n :}
   r EC-TV-LW @ <  r EC-TV-HW @ >=  or IF -1 EXIT THEN
   r cells EC-TV + @ 1 - ;

: RECUR-MAP+ ( n n -- ) {: id:n loc:n :}
   id RECUR-MAP-N @ 2 * cells RECUR-MAP + !
   loc RECUR-MAP-N @ 2 * 1 + cells RECUR-MAP + !
   RECUR-MAP-N @ 1 + RECUR-MAP-N ! ;

\ The letter slots are the ids NP-ORIG+ admits.
: RECUR-MAP-KEEP ( -- )
   0 RECUR-MAP-N !
   26 0 ?do
      i NMAP-SLOT @ dup 0 >= IF
         dup RECUR-LOCAL dup 0 >= IF RECUR-MAP+ ELSE 2drop THEN
      ELSE drop THEN
   loop ;

: RECUR-MAP-FIND ( n -- n ) {: id:n :}
   RECUR-MAP-N @ 0 ?do
      i 2 * cells RECUR-MAP + @ id = IF
         i 2 * 1 + cells RECUR-MAP + @ unloop EXIT
      THEN
   loop -1 ;

: RECUR-INST+ ( n n n n n -- ) {: id:n v:n s:n ix:n u:n :}
   RECUR-INST-N @ 1 + 5 * RECUR-INST-CAP @ > IF
      RECUR-INST-CAP @ 2 * 16 max {: nc:n :}
      RECUR-INST-P @ RECUR-INST-CAP @ cells nc cells SR-GROW RECUR-INST-P !
      nc RECUR-INST-CAP !
   THEN
   RECUR-INST-N @ 5 * cells RECUR-INST-P @ + {: r:^ :}
   id r !  v r 1 cells + !  s r 2 cells + !
   ix r 3 cells + !  u r 4 cells + !
   RECUR-INST-N @ 1 + RECUR-INST-N ! ;

\ After the E-INST calls of one recursive call.
: RECUR-INST-KEEP ( -- )
   NP-ORIG-N @ 0 ?do
      i cells NP-ORIG + @ dup RECUR-MAP-FIND
      dup 0 < IF 2drop ELSE
         0 E-I-TV  TSTART @  TOKIX @  TI @ TSTART @ -  RECUR-INST+
      THEN
   loop ;

\ A declared quantifier's root kind and restrictions as one number.
: RECUR-MARK@ ( n -- n )
   MK-VAR T-RES dup ISVAR 0= IF drop -1 EXIT THEN
   PAY {: r:n :}
   r TVK@ 4 lshift
   r NSCOPE@ IF 1 or THEN
   r NLINEAR@ IF 2 or THEN ;

: RECUR-MARKS! ( -- )
   NP-ORIG-N @ 0 ?do
      i cells NP-ORIG + @ RECUR-MARK@ i cells RECUR-MARK + !
   loop ;

: RECUR-CHANGED? ( -- bool )
   NP-ORIG-N @ 0 ?do
      i cells NP-ORIG + @ RECUR-MARK@ i cells RECUR-MARK + @ <> IF
         RES-TRUE unloop EXIT
      THEN
   loop RES-FALSE ;

\ A new variable with declared id's final kind and restrictions.
: RECUR-WANT ( n -- n )
   MK-VAR T-RES PAY {: r:n :}
   FRESH {: f:n :}
   r TVK@ f TVK!
   r NSCOPE@ IF f NSCOPE! THEN
   r NLINEAR@ IF f NLINEAR! THEN
   f MK-VAR ;

\ The rows only carry the pair to the diagnostic; their shared tail binds nothing.
: RECUR-MEET ( n -- ) {: k:n :}
   k 5 * cells RECUR-INST-P @ + {: r:^ :}
   FRESH MK-ROW {: tail:n :}
   r @ RECUR-WANT tail MK-PUSH {: exp:n :}
   r 1 cells + @ tail MK-PUSH {: act:n :}
   act exp UNIFY-EXACT
   dup 0=  FAILSET @ 0=  and  OK @ and  IF
      r 2 cells + @ {: s:n :}  r 4 cells + @ {: u:n :}
      u TOKBUF-ENSURE  s TADDR FAILTK u CCOPY  u FAILTU !
      r 3 cells + @ FAILIX !  s FAILB !  s u + FAILE !
      exp act UF-CAPTURE
   THEN
   OK @ and OK ! ;

: RECUR-PASS ( -- )
   RECUR-INST-N @ 0 ?do
      i RECUR-MEET
      OK @ 0= IF unloop EXIT THEN
   loop ;

\ An instance may be another declared quantifier, which a pass restricts: the
\ passes repeat until no root kind or restriction moves.
: RECUR-CHECK ( -- )
   BEGIN
      RECUR-MARKS!  RECUR-PASS
      OK @ 0=  RECUR-CHANGED? 0=  or
   UNTIL ;

\ The domain of the identity a bound name holds, -1 for none. A caller's
\ quantifier proves one only by its kind, which only a region has; any other
\ variable takes the name's domain de unless SCOPE-BLOCK? keeps it from a region.
: E-AK-HELD-DOMAIN ( n n -- n ) {: held:n de:n :}
   held ISVAR IF
      held NP-DECLARED? IF held PAY TVK@ TVK-REGION = IF 1 ELSE -1 THEN EXIT THEN
      de 1 <> IF de EXIT THEN
      held PAY TVK@ dup ANY-KIND? swap TVK-REGION = or IF de ELSE -1 THEN EXIT
   THEN
   held TAG T-ATOM <> IF -1 EXIT THEN
   held ATOM>K 0 <= IF -1 EXIT THEN
   held ATOM>A held ATOM>U >str RIGID-NAME-DOMAIN ;

: E-AK-NAME-DOMAIN ( n -- n )
   EI-AK-NAME @ dup ATOM>A swap ATOM>U >str RIGID-NAME-DOMAIN ;

: E-AK-CLASH? ( n n n -- bool ) {: j:n held:n de:n :}
   j EI-AK-VAR @ {: v:n :}
   v 0= IF RES-FALSE EXIT THEN
   j E-AK-NAME-DOMAIN de <> IF RES-FALSE EXIT THEN
   v T-RES {: other:n :}
   held ISVAR other ISVAR or IF RES-TRUE EXIT THEN
   held other E-AK-SAME? ;

: E-AK-CLASH-BELOW? ( n n n -- bool ) {: idx:n held:n de:n :}
   0 BEGIN dup idx < WHILE
      dup held de E-AK-CLASH? IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

\ The identities E-AK-HOLD-NEW gave this definition's free variables, which
\ INFER-RIGID-TYPE admits on an inferred input.
SCRATCH{
PTR-VARIABLE CALL-MINT-P   variable CALL-MINT-CAP   variable CALL-MINT-N
}SCRATCH
: CALL-MINT+ ( n -- )
   CALL-MINT-N @ 1+ CALL-MINT-CAP @ > IF
      CALL-MINT-CAP @ 2 * 16 max {: nc:n :}
      CALL-MINT-P @ CALL-MINT-CAP @ cells nc cells SR-GROW CALL-MINT-P !
      nc CALL-MINT-CAP !
   THEN
   CALL-MINT-N @ cells CALL-MINT-P @ + !
   CALL-MINT-N @ 1+ CALL-MINT-N ! ;
: CALL-MINT? ( n -- bool ) {: t:n :}
   0 BEGIN dup CALL-MINT-N @ < WHILE
      dup cells CALL-MINT-P @ + @ t E-AK-SAME? IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

\ A variable no declaration quantifies takes a new identity of the name's
\ domain, as an output name's does; a caller's quantifier stays a variable.
: E-AK-HOLD-NEW ( n n -- n ) {: held:n name:n :}
   held ISVAR 0= IF held EXIT THEN
   held NP-DECLARED? IF held EXIT THEN
   name FB-MINT {: id:n :}
   held PAY id RAW-BLOCK? IF held id RIGID-HELD-REJECT held EXIT THEN
   id held PAY TV!
   id CALL-MINT+
   id ;

EXPORT CHECKER-QUOT-FRESH:CALLED

\ Run before the callee's rows meet the caller's stack, so a binding meets a
\ listed identity as at a tick.
: E-AK-LIST ( n n n n n -- ) {: mark:n din:n dout:n rin:n rout:n :}
   EI-AK-HW @ 0= OK @ 0= or IF EXIT THEN
   mark din dout rin rout CALLED ;

\ A bound name holds an identity of its own domain that no other holds; a
\ quantifier outside it is a domain confusion.
: E-AK-CLAIM-SLOT ( n -- ) {: idx:n :}
   idx EI-AK-VAR @ {: v:n :}
   v 0= IF EXIT THEN
   v T-RES {: r:n :}
   idx E-AK-NAME-DOMAIN {: de:n :}
   r de E-AK-HELD-DOMAIN {: da:n :}
   da de = IF r idx EI-AK-NAME @ E-AK-HOLD-NEW ELSE r THEN {: held:n :}
   OK @ 0= IF EXIT THEN
   da de = IF idx held de E-AK-CLASH-BELOW? 0= IF EXIT THEN THEN
   de 0 <> da 0 >= and IF de da RIGID-DOMAIN-REASON MDIAG! THEN
   held ISVAR IF held NP-DECLARED? IF MD-RIGID-XDOM MDIAG! THEN THEN
   held  idx EI-AK-NAME @ FB-MINT  RIGID-HELD-REJECT ;

: E-AK-CLAIM ( -- )
   0 BEGIN dup EI-AK-HW @ <  OK @ 0 <>  and WHILE
      dup E-AK-CLAIM-SLOT
      1 +
   REPEAT drop ;

\ Keeps the installed signature's rows as written, for its publication.
: SG-WRITTEN! ( -- )
   SGIN @ SGWIN !  SGOUT @ SGWOUT !  SGRIN @ SGWRIN !  SGROUT @ SGWROUT ! ;

\ The rows a body walks: under split-str each str reads as ^u8 n.
: SG-SPLIT ( -- )
   CHECKER-SPLIT-STR @ 0= IF EXIT THEN
   SGIN @ SPLIT-ROW SGIN !  SGOUT @ SPLIT-ROW SGOUT !
   SGHASR @ IF SGRIN @ SPLIT-ROW SGRIN !  SGROUT @ SPLIT-ROW SGROUT ! THEN ;

\ -1 when the last EFF-APPLY's call has no normal continuation (DEAD-CALL?).
SCRATCH{
variable CALL-DEAD
}SCRATCH

\ Whether row var s occurs in quotation q only as the base of its output row.
: QUOT-OUT-ONLY? ( n n -- bool ) {: s:n q:n :}
   s q Q>DIN ROW-OCC?  s q Q>RIN ROW-OCC? or  s q Q>ROUT ROW-OCC? or
   s q Q>DOUT CELL-OCC? or
   IF RES-FALSE EXIT THEN
   q Q>DOUT ROW-TAIL s = ;

: NZ-PLAIN? ( n -- bool )
   P>TYPE T-RES {: t:n :}
   t LAYOUT-PARAM? t HIDDEN-PARAM? or 0= ;

\ 0: want does not name s. 1: want is s's quotation and node, paired exactly,
\ never returns. -1: neither.
: DEAD-ARG ( n n n bool -- n ) {: s:n want:n node:n exact:bool :}
   s want RES-FALSE OCC-WALK 0= IF 0 EXIT THEN
   want T-RES {: q:n :}
   q TAG T-QUOT <> IF -1 EXIT THEN
   s q QUOT-OUT-ONLY? 0= IF -1 EXIT THEN
   exact 0= IF -1 EXIT THEN
   node P>PROOF CP-NORET? 0= IF -1 EXIT THEN
   1 ;

\ Whether DEAD-ARGS' walk goes on: din's row d is a cell and no pair has
\ disqualified the call.
: DEAD-MORE? ( n n bool n -- n n bool n bool ) {: d:n p:n exact:bool c:n :}
   d p exact c
   d R-RES TAG S-PUSH =  c 0 < 0= and ;

\ One pair of DEAD-ARGS' walk; the count is -1 once p has no cell or the pair
\ disqualifies. Past a hidden- or layout-parameter cell rows no longer pair.
: DEAD-STEP ( n n bool n n -- n n bool n ) {: d:n p:n exact:bool c:n s:n :}
   p R-RES TAG S-PUSH <> IF d p exact -1 EXIT THEN
   d R-RES {: dn:n :}  p R-RES {: pn:n :}
   s dn P>TYPE pn exact DEAD-ARG {: k:n :}
   dn P>REST  pn P>REST
   exact dn NZ-PLAIN? and  pn NZ-PLAIN? and
   k 0 < IF -1 ELSE c k + THEN ;

\ The count of din's DEAD-ARG quotations against the row pd, -1 when a cell,
\ din's base or a cell pd lacks disqualifies the call.
: DEAD-ARGS ( n n n -- n ) {: s:n din:n pd:n :}
   din pd RES-TRUE 0
   BEGIN DEAD-MORE? WHILE s DEAD-STEP REPEAT
   {: d:n p:n exact:bool c:n :}
   c 0 < IF -1 EXIT THEN
   s d R-RES ROW-OCC? IF -1 EXIT THEN
   c ;

\ Never returns when dout's base S occurs in din only as quotation output bases
\ and each quotation pd gives there never returns: only running one makes S.
: DEAD-CALL? ( ^u8 n n n -- bool ) {: h:^ pd:n din:n dout:n :}
   h E-HASR@ 0 <> IF RES-FALSE EXIT THEN
   dout ROW-TAIL {: s:n :}
   s TAG S-ROW <> IF RES-FALSE EXIT THEN
   s din pd DEAD-ARGS 0 > ;

: EFF-APPLY ( ^u8 -- ) {: h:^ :}
   0 CALL-HIT !
   DCUR @ {: pd:n :}  RCUR @ {: pr:n :}
   SCOPE-N @ {: scope-start:n :}
   h E-INST-RESET
   ATOMN @ {: mark:n :}
   h E-DIN@ E-AK-BIND
   h E-DIN@ E-INST SPLIT-MARKED {: din:n :}
   h E-DOUT@ E-INST SPLIT-MARKED {: dout:n :}
   RGN-N @ {: bind-region:n :}
   h E-RIN@ E-INST SPLIT-MARKED {: rin:n :}
   h E-ROUT@ E-INST SPLIT-MARKED {: rout:n :}
   mark din dout rin rout E-AK-LIST
   h pd din dout DEAD-CALL? {: noret:bool :}
   -1 SCOPE-INTRO-ON !
   STEP-R @ {: outer-r:n :}
   h E-HASR@ STEP-R !
   din dout RECORDED-STEP
   outer-r STEP-R !
   0 SCOPE-INTRO-ON !
   h E-HASR@ 0 <> if
      rin RSUNI-IN
      rout RCUR !
   then
   E-AK-CLAIM
   pd pr DCUR @ RCUR @ TWO-ROW-LOSS {: od:n orow:n :}
   od DCUR !  orow RCUR !
   scope-start bind-region din dout rin rout SCOPE-INTRO-FENCE-XT
   h LIN-EFF-PASS
   noret Q-FLAG>N CALL-DEAD ! ;

: EFF-QUOT ( ^u8 -- n ) {: h:^ :}
   h E-INST-RESET
   h E-HASR@ 0 <> if
      h E-DIN@ E-INST SPLIT-MARKED
      h E-DOUT@ E-INST SPLIT-MARKED
      h E-RIN@ E-INST SPLIT-MARKED
      h E-ROUT@ E-INST SPLIT-MARKED
   else
      h E-DIN@ E-INST SPLIT-MARKED
      h E-DOUT@ E-INST SPLIT-MARKED
      FRESH MK-ROW dup
   then
   MK-QUOT ;

EXPORT CHECKER-QUOT-FRESH:MARK

\ `['] W` types as the literal `[: W ;]`. A defer's declared type (IS-TOK) is a
\ declaration and keeps EFF-QUOT's kinds.
: TICK-QUOT ( ^u8 -- n ) EFF-QUOT dup 0 TRAIL-N @ QUOT-ROWS-GENERALIZE dup MARK ;

$200 constant PE-CAP-INIT

$0 constant PE-SYM-OFF
$8 constant PE-EFF-OFF
$10 constant PE-FLAGS-OFF
$18 constant PE-REC
: PE.SYM ( ^n -- ^n ) PE-SYM-OFF + ;
: PE.EFF ( ^n -- ^n ) PE-EFF-OFF + ;
: PE.FLAGS ( ^n -- ^n ) PE-FLAGS-OFF + ;


\ A fresh source window can declare more rows than the baked engine. Keep row
\ indices stable as the backing grows.
create PES PE-CAP-INIT PE-REC * allot
PERSISTED-PTR-VARIABLE PES-P   PES PES-P !
variable PE-CAP-V   PE-CAP-INIT PE-CAP-V !
variable #PE
variable PE-I

: PE-ROW ( n -- ^n )
   PE-REC * PES-P @ + ;

: PE-SYM@ ( n -- n )
   PE-ROW PE.SYM @ ;

: PE-EFF@ ( n -- n )
   PE-ROW PE.EFF @ ;

: PE-FLAGS@ ( n -- n )
   PE-ROW PE.FLAGS @ ;

: PE-ACTIVE? ( n -- bool )
   PE-FLAGS@ PE-ACTIVE and 0 <> ;

: PE-TRUSTED-ONLY? ( n -- bool )
   PE-FLAGS@ PE-TRUSTED-ONLY and 0 <> ;

: PE-TOP-ONLY? ( n -- bool )
   PE-FLAGS@ PE-TOP-ONLY and 0 <> ;

\ The row the last PRIM-ADD wrote, or -1 when the last row recorded nothing.
variable PE-LAST   -1 PE-LAST !
\ A build's prefix symbols end here: the grammar's end at each
\ CHECK:STORES-OPEN, raised past the kernel rows the build states
\ (CHECK:PRIMS-END); 0 until set below.
variable BUILD-SYM-END   0 BUILD-SYM-END !

: PREFIX-SYM? ( n -- bool ) {: sym:n :}
   data-base BOOT:IMAGE-BASE-CELL + @ 0 <>  sym BUILD-SYM-END @ <  and ;

: PRIM-ENSURE ( -- )
   #PE @ PE-CAP-V @ < IF EXIT THEN
   PE-CAP-V @ 2 * {: next:n :}
   PES-P PE-CAP-V @ PE-REC * next PE-REC * REG-GROW1
   next PE-CAP-V ! ;

: PRIM-ADD ( n n n -- ) {: sym:n eff:n flags:n :}
   PRIM-ENSURE
   sym #PE @ PE-ROW PE.SYM !
   eff #PE @ PE-ROW PE.EFF !
   flags #PE @ PE-ROW PE.FLAGS !
   #PE @ PE-LAST !
   #PE @ 1 + #PE ! ;

: PE-LAST-FLAG! ( n -- ) {: flag:n :}
   PE-LAST @ 0 < IF EXIT THEN
   PE-LAST @ PE-ROW PE.FLAGS dup @ flag or swap ! ;
private

\ Drops the rows whose effect lies at or above newend, the newest rows: rows
\ are appended as their effects are built. A dropped row's slot can be cached
\ as a symbol's first, so the cache goes with it.
: PE-TRUNCATE ( n -- ) {: newend:n :}
   #PE @ {: n0:n :}
   BEGIN #PE @ 0 >  IF #PE @ 1 - PE-EFF@ newend >= ELSE RES-FALSE THEN WHILE
      #PE @ 1 - #PE !
   REPEAT
   #PE @ n0 = IF EXIT THEN
   PE-LAST @ #PE @ >= IF -1 PE-LAST ! THEN
   HIDX-EPOCH+ ;

EXPORT CHECKER-EFFECT-AUTHORITY:RECOVERY-REWIND

: USIGS-RESTORE-END ( n -- )
   dup RECORD-EFFECT-REWIND-XT
   dup CHX-TRUNCATE                      \ content and nodes share the rollback watermark
   dup UIX-TRUNCATE
   dup USX-TRUNCATE
   dup PE-TRUNCATE
   dup RECOVERY-REWIND
   dup DL-TRUNCATE
   dup PU-TRUNCATE
   UEND !
   UTERM! ;

\ Marks the just-registered prim a trust boundary: a checked caller is rejected,
\ a TRUSTED: body (never checked) may use it.
: PRIM-TRUSTED-ONLY! ( -- ) PE-TRUSTED-ONLY PE-LAST-FLAG! ;

: PRIM-TOP-ONLY! ( -- ) PE-TOP-ONLY PE-LAST-FLAG! ;

: PRIM-FIXED-ABI! ( -- ) PE-FIXED-ABI PE-LAST-FLAG! ;
private

variable PRM-FIRST

: PRIM-FIRST-SCAN ( n -- n ) {: sym:n :}
   0 PRM-FIRST !
   0 PE-I !
   begin PE-I @ #PE @ <  PRM-FIRST @ 0 =  and while
      PE-I @ PE-ACTIVE? IF
         PE-I @ PE-SYM@ sym = IF PE-I @ 1 + PRM-FIRST ! THEN
      THEN
      PE-I @ 1 + PE-I !
   repeat
   PRM-FIRST @ ;

\ PRIM-FIRST-IDX ( n -- n ) : first PES slot for sym + 1, 0 = none.
\ Cached until PE-TRUNCATE moves the epoch or PE-CLOSE-SYM adds a row for sym.
: PRIM-FIRST-IDX {: sym:n :}
   sym 0= IF 0 EXIT THEN
   HIDX-ENSURE
   sym HIDX-PRM@ IF EXIT THEN
   drop
   sym PRIM-FIRST-SCAN
   dup sym HIDX-PRM! ;

: PRIM-FIRST-SYM ( n -- n ) {: sym:n :}
   sym PRIM-FIRST-IDX dup 0 = IF EXIT THEN
   1 - PE-EFF@ ;

\ A rejected declaration is available only to the current multi-error run's
\ checker walk. It never becomes an engine binding or an executable source row.
: RECOVERY-LIVE ( n -- n )
   {: sym:n :}
   sym SYM-VISIBLE 0= IF 0 EXIT THEN
   sym USIG-NEWEST-VISIBLE dup 0= IF drop 0 EXIT THEN
   1 - E-PTR RECOVERY-ROW? IF sym ELSE 0 THEN ;

\ A source `undefine` is stronger than a stale engine wordlist entry. The
\ visible newest record decides, so a later declaration makes the name live.
: SYM-DELETED? ( n -- bool )
   USIG-NEWEST-VISIBLE dup 0= IF drop RES-FALSE EXIT THEN
   1 - E-PTR ER.ACTIVE @ EFF-DELETED = ;

\ A user effect may refine a primitive's call shape, but cannot grant its
\ trusted-only capability. Query the resolved symbol, so a package shadow
\ keeps its own policy.
: PRIM-TRUSTED-SYM? ( n -- bool ) {: sym:n :}
   sym PRIM-FIRST-IDX dup 0= IF drop RES-FALSE EXIT THEN
   1 -
   BEGIN dup #PE @ < WHILE
      dup PE-ACTIVE? IF
         dup PE-SYM@ sym = IF
            dup PE-TRUSTED-ONLY? IF drop RES-TRUE EXIT THEN
         THEN
      THEN
      1 +
   REPEAT drop RES-FALSE ;

: PE-TAKES? ( n -- bool ) {: row:n :}
   row PE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   row PE-TOP-ONLY? 0=  TOP-STEP @ 0 <>  or ;

: PRIM-ROWS-SYM? ( n -- bool ) {: sym:n :}
   sym PRIM-FIRST-IDX dup 0= IF drop RES-FALSE EXIT THEN
   1 -
   BEGIN dup #PE @ < WHILE
      dup PE-SYM@ sym =  over PE-TAKES?  and IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

\ A row stated after the table records its effect as a user record of its
\ symbol, but defines no word.
: PE-ROW-EFF? ( n n -- bool ) {: sym:n off:n :}
   0 BEGIN dup #PE @ < WHILE
      dup PE-SYM@ sym =  over PE-EFF@ off =  and IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

: PE-SYM-OF ( str -- n ) {: s:str :}
   s" " SYM-GLOBAL s SYM-INTERN ;

: PE-N ( -- n ) CC-N MK-CON ;
: PE-R ( -- n ) CC-R MK-CON ;
: PE-U8 ( -- n ) CC-U8 MK-CON ;
: PE-STR ( -- n ) PARAM-SCR-N @ s" str" STR-FAM MK-PARAM ;
: PE-PTR ( n -- n ) MK-PTR ;
: PE-PTR-U8 ( -- n ) PE-U8 PE-PTR ;

\ The return effect is neutral, as SIG-PARSE-QUOT builds it, so a prim row and a
\ written signature describe the same term.
variable PE-QDIN
variable PE-QDOUT

: ;PE-Q ( -- n )
   FRESH MK-QROW {: rbase:n :}
   PE-QDIN @ PE-QDOUT @ rbase rbase MK-QUOT ;

\ A quotation of any data effect: its data input and output are two unrelated
\ fresh rows, its return input and output one fresh row.
: FREE-QUOT ( -- n )
   FRESH MK-ROW PE-QDIN !  FRESH MK-ROW PE-QDOUT !  ;PE-Q ;

SCRATCH{
PTR-VARIABLE PE-NA
variable PE-NU
}SCRATCH
variable PE-BASE
variable PE-DIN
variable PE-DOUT
variable PE-RIN
variable PE-ROUT
variable PE-HASR
variable PE-SYM-ID
variable PE-EFF-ID

: PE-NA@ ( -- ^u8 )
   PE-NA @ ;

: PE-NA! ( ^u8 -- )
   PE-NA ! ;

: PE-OPEN ( str -- ) {: s:str :}
   s STR:DATA PE-NA!  s STR:LEN PE-NU !
   NEW
   SGBAD-CLEAR
   FRESH MK-ROW dup PE-BASE ! dup PE-DIN ! PE-DOUT !
   0 PE-RIN !  0 PE-ROUT !  0 PE-HASR ! ;

: PE-CLOSE-SYM ( n -- )
   dup PREFIX-SYM? IF  drop  -1 PE-LAST !  EXIT  THEN
   dup PE-SYM-ID ! CHECKER-REC-SYM !
   PE-DIN @ PE-DOUT @ PE-RIN @ PE-ROUT @ PE-HASR @
   E-BUILD-EFFECT PE-EFF-ID !
   PE-SYM-ID @ PE-EFF-ID @ PE-ACTIVE PRIM-ADD
   \ A post-table row replaces a user declaration too. Forget the symbol's old
   \ effect and first-row answers; a user hit kept would hide initial overloads.
   HIDX-VALID @ IF
      HIDX-EPOCH @ 1- PE-SYM-ID @ HT-EFF-E HIDX-CELL !
      HIDX-EPOCH @ 1- PE-SYM-ID @ HT-PRM-E HIDX-CELL !
   THEN ;

: PE-CLOSE ( -- )
   PE-NA@ PE-NU @ >str PE-SYM-OF PE-CLOSE-SYM ;

: PE-IN ( n -- )
   PE-DIN @ PUSH-TERM PE-DIN ! ;

: PE-OUT ( n -- )
   PE-DOUT @ PUSH-TERM PE-DOUT ! ;

\ `str`'s two cells, slot 0 deepest, as PUSH-TERM lays out a `str` once the
\ registry is in: the keyword rows are stated before it loads.
: PE-STR-OUT ( -- )
   PE-STR 0 HIDDEN-OF PE-OUT  PE-STR 1 HIDDEN-OF PE-OUT ;

: PE-A ( -- n ) $61 VAR-OF ;
: PE-B ( -- n ) $62 VAR-OF ;
: PE-C ( -- n ) $63 VAR-OF ;
: PE-D ( -- n ) $64 VAR-OF ;
: PE-E ( -- n ) $65 VAR-OF ;
: PE-F ( -- n ) CC-BOOL MK-CON ;
\ RAW-kinds a prototype var: the pointee `here` mints, or the cell `constant`
\ takes; RAW-OK? judges every type that meets it.
: PE-RAW! ( n -- n ) dup PAY TVK-RAW! ;

\ Base-kinds a prototype var for the two base-address rows, `NULL-PTR` and
\ `data-base`.
: PE-NULL!  ( n -- n ) dup PAY TVK-NULL! ;
: PE-DBASE! ( n -- n ) dup PAY TVK-DBASE! ;

\ Marks the pointee var of a row that steps a pointer by an INTEGER offset, so a
\ null riding that row comes out TVK-DBASE; the mark is transparent to every
\ other pointee.
: PE-OFF! ( n -- n ) dup PAY TVK-OFF! ;

\ Marks the base operand's pointee of a pointer-distance row (TVK-BASE-ONLY).
: PE-BASE-ONLY! ( n -- n ) dup PAY TVK-BASE-ONLY! ;

: PE-ADDR! ( n -- n ) dup PAY TVK-ADDR! ;
: PE-STORED! ( n -- n ) dup PAY TVK-STORED! ;
: PE-CELL! ( n -- n ) dup PAY TVK-CELL! ;

\ Data in and out share one fresh base row, as SIG-PARSE-QUOT builds them.
: PE-Q ( -- )
   FRESH MK-QROW dup PE-QDIN ! PE-QDOUT ! ;

: PE-QIN ( n -- )
   PE-QDIN @ MK-PUSH PE-QDIN ! ;

: PE-QOUT ( n -- )
   PE-QDOUT @ MK-PUSH PE-QDOUT ! ;

\ finally's body may change the entire data row; cleanup has no fixed window.
: PE-FINALLY ( -- )
   PE-BASE @ PE-QDIN !
   FRESH MK-ROW dup PE-DOUT ! PE-QDOUT !
   ;PE-Q PE-IN
   PE-Q ;PE-Q PE-IN ;

: PE-C2-INVOKE ( -- )
   PE-BASE @ PE-QDIN !
   FRESH MK-ROW dup PE-DOUT ! PE-QDOUT !
   ;PE-Q PE-IN
   PE-Q ;PE-Q PE-IN
   PE-Q PE-N PE-QIN ;PE-Q PE-IN ;

: PE-QANY ( -- )
   FREE-QUOT dup KEEP-QUOTS PE-IN ;

: PE-STOW-LAYOUT ( -- n )
   PARAM-SCR-N @ s" stow-layout" C2-STOW-FAM @ MK-PARAM ;

: PE-SPAN ( n -- n ) {: t:n :}
   PARAM-SCR-N @ {: base:n :}
   t PARAM-SCR+
   base s" span" SPAN-FAM @ MK-PARAM ;

: PTABLE-START ( -- )
   NAV-CLEAR
   0 #PE !
   0 UEND !
   UTERM! ;

\ PTABLE-END moves the boundary the index is defined over: the user region it
\ opens is empty, so every symbol's newest user record is none.
: PTABLE-END ( -- )
   UEND @ USIGS-USER-OFF !
   0 USX-GEN !
   UTERM! ;

\ ---- the engine primitives' rows ---------------------------------------------
\ Every machine-body primitive is specified once, as an atom-code stream; a
\ build that links the kernel object states its rows through PE-SPEC-ATOM.
\ The atoms keep their operands in PE-SPEC-TERMS, not on the data stack: a
\ data-stack dispatcher has a different depth per branch and no inferable
\ effect.
$20 constant PE-SPEC-CAP
create PE-SPEC-TERMS PE-SPEC-CAP cells allot
variable PE-SPEC-TOS

: PE-SPEC-PUSH ( n -- )
   PE-SPEC-TOS @ PE-SPEC-CAP >= IF
      s" checker: primitive-spec operands overflow" EXIT-STATUS:INTERNAL die
   THEN
   PE-SPEC-TERMS PE-SPEC-TOS @ cells + !
   PE-SPEC-TOS @ 1 + PE-SPEC-TOS ! ;

: PE-SPEC-POP ( -- n )
   PE-SPEC-TOS @ 0 <= IF s" checker: primitive-spec operand missing" EXIT-STATUS:INTERNAL die THEN
   PE-SPEC-TOS @ 1 - PE-SPEC-TOS !
   PE-SPEC-TERMS PE-SPEC-TOS @ cells + @ ;

: PE-SPEC-ATOM ( n -- ) {: code:n :}
   code PRIM-SPEC:A-IN       = IF PE-SPEC-POP PE-IN  EXIT THEN
   code PRIM-SPEC:A-OUT      = IF PE-SPEC-POP PE-OUT EXIT THEN
   code PRIM-SPEC:A-VAR-A    = IF PE-A  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-VAR-B    = IF PE-B  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-VAR-C    = IF PE-C  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-VAR-D    = IF PE-D  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-VAR-E    = IF PE-E  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-NUM      = IF PE-N  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-BOOL     = IF PE-F  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-REAL     = IF PE-R  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-U8       = IF PE-U8 PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-STR      = IF PE-STR PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-PTR      = IF PE-SPEC-POP PE-PTR  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-RAW      = IF PE-SPEC-POP PE-RAW! PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-DBASE    = IF PE-SPEC-POP PE-DBASE! PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-NULL     = IF PE-SPEC-POP PE-NULL!  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-OFF      = IF PE-SPEC-POP PE-OFF!   PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-ADDR     = IF PE-SPEC-POP PE-ADDR!  PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-BASE     = IF PE-SPEC-POP PE-BASE-ONLY! PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-STORED   = IF PE-SPEC-POP PE-STORED! PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-CELL     = IF PE-SPEC-POP PE-CELL! PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-SPAN     = IF PE-SPEC-POP PE-SPAN PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-QUOT     = IF PE-Q EXIT THEN
   code PRIM-SPEC:A-QUOT-IN  = IF PE-SPEC-POP PE-QIN EXIT THEN
   code PRIM-SPEC:A-QUOT-OUT = IF PE-SPEC-POP PE-QOUT EXIT THEN
   code PRIM-SPEC:A-QUOT-END = IF ;PE-Q PE-SPEC-PUSH EXIT THEN
   code PRIM-SPEC:A-FINALLY  = IF PE-FINALLY EXIT THEN
   code PRIM-SPEC:A-C2-INVOKE = IF PE-C2-INVOKE EXIT THEN
   code PRIM-SPEC:A-QUOT-ANY = IF PE-QANY EXIT THEN
   code PRIM-SPEC:A-STOW-LAYOUT = IF PE-STOW-LAYOUT PE-SPEC-PUSH EXIT THEN
   s" checker: unknown primitive-spec atom" EXIT-STATUS:INTERNAL die ;

PTABLE-START

\ The prefix of a product's checker stores, baked into its DATA: the keywords'
\ rows, which no engine record holds, and the symbols the axioms mark.
: KEYWORD-ROWS ( -- )
   S\" s\q" PE-OPEN PE-STR-OUT PE-CLOSE
   S\" c\q" PE-OPEN PE-PTR-U8 PE-OUT PE-CLOSE
   S\" .\q" PE-OPEN PE-CLOSE
   S\" s\\\q" PE-OPEN PE-STR-OUT PE-CLOSE
   S\" c\\\q" PE-OPEN PE-PTR-U8 PE-OUT PE-CLOSE
   S\" .\\\q" PE-OPEN PE-CLOSE
   s" [']" PE-OPEN PE-N PE-OUT PE-CLOSE
   \ The row types top-level `char`, as a storage count (`CHAR 0 TYPED-BUFFER`);
   \ a body never reaches it (TRY-PRIMS), so a body `char` is a word or undefined.
   s" char" PE-OPEN PE-N PE-OUT PE-CLOSE PRIM-TOP-ONLY!
   s" [char]" PE-OPEN PE-N PE-OUT PE-CLOSE
   s" [package]" PE-OPEN PE-STR-OUT PE-CLOSE
   s" constant" PE-OPEN PE-A PE-RAW! PE-IN PE-CLOSE
   s" >r" PE-SYM-OF drop
   s" r>" PE-SYM-OF drop
   s" r@" PE-SYM-OF drop
   s" variable" PE-SYM-OF drop
   s" included" PE-SYM-OF drop
   s" required" PE-SYM-OF drop
   s" script-required" PE-SYM-OF drop
   s" HB-TARGET-LINUX?" PE-SYM-OF drop
   s" HB-TARGET-MACOS?" PE-SYM-OF drop
   s" HB-TARGET-LINUX-X86-64?" PE-SYM-OF drop
   s" HB-TARGET-LINUX-ARM64?" PE-SYM-OF drop
   s" HB-TARGET-WASM?" PE-SYM-OF drop
   s" HB-TARGET-X86-64?" PE-SYM-OF drop
   s" HB-TARGET-WINDOWS?" PE-SYM-OF drop
   s" define-word" PE-SYM-OF drop
   s" EFFECT" SYM-PRIVATE s" ITEM" SYM-INTERN drop
   s" EFFECT" SYM-PUBLIC s" VARIABLE-OF" SYM-INTERN drop ;

KEYWORD-ROWS

\ A build's stores start with the rows above (CHECK:STORES-OPEN), and its new
\ symbols take the ids after them.
SYM-N @ BUILD-SYM-END !
SYMS-P SYM-CAP-V SYM-REC SYM-N STORE+
SYM-STR-P SYM-STR-CAP-V 1 SYM-STR-U STORE+
USIGS-P USIGS-CAP-U 1 UEND STORE+
PES-P PE-CAP-V PE-REC #PE STORE+
USIGS-USER-OFF UEND @ CELL-ROW+
BUILD-SYM-END BUILD-SYM-END @ CELL-ROW+

PTABLE-END
private

SCRATCH{
PTR-VARIABLE CHECKER-REC-A
variable CHECKER-REC-U
PTR-VARIABLE CHECKER-QA
variable CHECKER-QU
PTR-VARIABLE CHECKER-TA
variable CHECKER-TU
}SCRATCH

$10000 constant DFER-INIT

$0 constant DFER-SYM-OFF
$8 constant DFER-FLAG-OFF
$10 constant DFER-REC
: DFER.SYM ( ^a -- ^a ) DFER-SYM-OFF + ;
: DFER.FLAG ( ^a -- ^a ) DFER-FLAG-OFF + ;


\ Its rows name symbols by id, and a build numbers its symbols anew, so the
\ table is reached through a pointer a build points at a copy of its own
\ (CHECK:STORES-OPEN); none of hb's rows is a prefix symbol's.
create DFERS-BOOT DFER-INIT allot
PERSISTED-PTR-VARIABLE DFERS-P   variable DFER-CAP-V   variable DFER-END
DFERS-BOOT DFERS-P !   DFER-INIT DFER-CAP-V !
0 DFERS-BOOT !
0 DFER-END !
: DFERS ( -- ^n ) DFERS-P @ ;
DFERS-P DFER-CAP-V 1 DFER-END STORE+

: CHECKER-FOLD-C ( n -- n ) {: c:n :}
   c $41 < IF c EXIT THEN
   c $5A > IF c EXIT THEN
   c $20 or ;

: CHECKER-PACKAGE-COPY ( str -- ) {: s:str :}
   s SYM-PKG-INTERN  CHECKER-PACKAGE-U !  CHECKER-PACKAGE-NAME ! ;

global
\ --- `using`-scope import mirror. The engine owns the live using depth in one
\ DATA cell; this table of folded package names is bounded by that depth, so no
\ checker counter can drift.
7144 constant E-USING-AMBIGUOUS            \ bare tail resolves in more than one used public wordlist
private

;package
package CHECKER-USE
EXPORT CHECK:CK-USE-NAMES
EXPORT CHECK:SYM-PKG-INTERN
\ Slot d names package s, interned folded in SYM-STR.
: NAME! ( str n -- ) {: s:str d:n :}
   s SYM-PKG-INTERN {: off:n len:n :}
   off d 2 * cells CK-USE-NAMES + !
   len d 2 * 1 + cells CK-USE-NAMES + ! ;
;package
package CHECK

\ A held entry's kind, where a record's facts carry the record's index.
-1 constant HELD-LAID
-2 constant HELD-UNDEFINE            \ an `undefine`: the symbol's identity (HOLD-UNDEFINE)
-3 constant HELD-RETIRED             \ a retired record: index, wordlist, record count (HOLD-RETIRED)
-4 constant HELD-AMENDED             \ an amended record: its index and symbol (HOLD-AMENDED)
\ A build's facts writes and retirements, in order: per entry its kind or record
\ index, the text's offset in HELD-TEXT and its length. Only a build appends.
3 cells constant HELD-ROW
PERSISTED-PTR-VARIABLE HELD-P   variable HELD-CAP   variable HELD-N
NULL-PTR HELD-P !   $1000 HELD-CAP !   0 HELD-N !
PERSISTED-PTR-VARIABLE HELD-TEXT-P
variable HELD-TEXT-CAP   variable HELD-TEXT-N
NULL-PTR HELD-TEXT-P !   $10000 HELD-TEXT-CAP !   0 HELD-TEXT-N !
HELD-P HELD-CAP HELD-ROW HELD-N STORE+
HELD-TEXT-P HELD-TEXT-CAP 1 HELD-TEXT-N STORE+

: HELD-ROWS ( -- ^u8 ) HELD-P @ ;
: HELD-TEXT ( -- ^u8 ) HELD-TEXT-P @ ;
: HELD-CELL ( n n -- ^n )
   {: k:n field:n :}
   HELD-ROWS k HELD-ROW * + field cells + CELL-VIEW ;


: HELD-ROOM ( n n -- )
   {: need:n bytes:n :}
   need HELD-CAP @ > IF
      need HELD-CAP @ 2 * max {: cap:n :}
      HELD-ROWS HELD-CAP @ HELD-ROW * cap HELD-ROW * ARENA-BYTES-GROW HELD-P !
      cap HELD-CAP !
   THEN
   bytes HELD-TEXT-CAP @ > IF
      bytes HELD-TEXT-CAP @ 2 * max {: tcap:n :}
      HELD-TEXT HELD-TEXT-CAP @ tcap ARENA-BYTES-GROW HELD-TEXT-P !
      tcap HELD-TEXT-CAP !
   THEN ;


: HOLD ( n n -- ^u8 )
   {: u:n ix:n :}
   HELD-N @ {: k:n :}
   HELD-TEXT-N @ {: off:n :}
   k 1+  off u +  HELD-ROOM
   ix k 0 HELD-CELL !   off k 1 HELD-CELL !   u k 2 HELD-CELL !
   k 1+ HELD-N !   off u + HELD-TEXT-N !
   HELD-TEXT off + ;


\ Copies the text: a caller's buffer is reused before the linker reads it.
: HOLD-FACTS ( str n -- )
   {: s:str ix:n :}
   s STR:DATA  s STR:LEN ix HOLD  s STR:LEN >span ARENA-COPY ;


: HELD-ENTRY ( n -- n str )
   {: k:n :}
   k 0 HELD-CELL @   HELD-TEXT k 1 HELD-CELL @ +   k 2 HELD-CELL @ >str ;


\ Keeps the first N entries; texts lie in entry order, so theirs end with entry N-1's.
: HELD-KEEP ( n -- )
   {: n:n :}
   n 0= IF 0 ELSE n 1- 1 HELD-CELL @  n 1- 2 HELD-CELL @ + THEN HELD-TEXT-N !
   n HELD-N ! ;


\ A laid text is interned only. A retirement places nothing: it applied as it
\ was held. Nor does a trusted symbol: its text is a later write.
: PLACE-FACT ( n -- )
   HELD-ENTRY {: ix:n t:str :}
   ix HELD-LAID = IF t INTERN:TEXT drop EXIT THEN
   ix 0 < IF EXIT THEN
   t STR:LEN 0= IF 0 ix record-facts! EXIT THEN
   t INTERN:TEXT IMAGE-BASE - ix record-facts! ;

\ Stores the interned text's offset in the record's bytes 32-39.
: FACTS! ( str n -- )
   {: s:str ix:n :}
   BUILDING? IF s ix HOLD-FACTS EXIT THEN
   s INTERN:TEXT  data-base NULL-PTR - -  ix record-facts! ;
\ Interns a text no record holds: a definer's created effect its words look up.
: LAY-FACTS ( str -- )
   BUILDING? IF -1 HOLD-FACTS EXIT THEN
   INTERN:TEXT drop ;
\ Stores the text's offset if it is interned, else 0, so no stale one stays; an
\ empty text stores 0. It never lays a text: a created body is open at `here`.
: FIND-FACTS! ( str n -- )
   {: s:str ix:n :}
   BUILDING? IF s ix HOLD-FACTS EXIT THEN
   s STR:LEN 0= IF 0 ix record-facts! EXIT THEN
   s INTERN:FIND {: body:n :}
   body 0= IF 0 ELSE body data-base NULL-PTR - - THEN
   ix record-facts! ;

\ The linker's view of the held writes. HELD-FACT@ answers entry k's kind or
\ index and its text, until a facts write unmaps or overwrites it.
: HELD-FACTS ( -- n ) HELD-N @ ;
: HELD-FACT@ ( n -- n str ) HELD-ENTRY ;
: HOLD-RETIRED ( n n -- )
   {: ix:n wid:n :}
   BUILDING? 0= IF EXIT THEN
   3 cells HELD-RETIRED HOLD {: at:^ :}
   ix at CELL-VIEW !   wid at CELL + CELL-VIEW !   ndict@ at 2 cells + CELL-VIEW ! ;
\ Entry k's retired record, the wordlist cell it had and the record count at the hold.
: HELD-RETIRED@ ( n -- n n n )
   HELD-FACT@ nip STR:DATA {: a:^ :}
   a CELL-VIEW @   a CELL + CELL-VIEW @   a 2 cells + CELL-VIEW @ ;
\ Holds that an amender changed record ix's facts after its
\ text was written, and sym, the symbol they are read from. Neither can write
\ the text then, before the renderer.
: HOLD-AMENDED ( n n -- )
   {: ix:n sym:n :}
   BUILDING? 0=  ix 0 <  or  sym 0=  or IF EXIT THEN
   2 cells HELD-AMENDED HOLD {: at:^ :}
   ix at CELL-VIEW !   sym at CELL + CELL-VIEW ! ;
\ Entry k's amended record and its symbol.
: HELD-AMENDED@ ( n -- n n )
   HELD-FACT@ nip STR:DATA {: a:^ :}
   a CELL-VIEW @   a CELL + CELL-VIEW @ ;
\ Keeps the first n entries.
: DROP-FACTS ( n -- ) HELD-KEEP ;
\ A created word's text is laid too: the linker places where no created body is
\ open.
: PLACE-FACTS ( n -- )
   {: from:n :}
   HELD-N @ from ?do i PLACE-FACT loop
   from HELD-KEEP ;

EXPORT CHECKER-USE:NAME!

: CHECKER-USING ( str -- ) {: s:str :}
   CK-USE-DEPTH {: d:n :}
   d USE-MAX >= IF s" checker: using stack overflow" EXIT-STATUS:INTERNAL die THEN
   s HEAD-ROW {: row:^ :}
   row NULL-PTR = IF s ELSE row CK-REC-NAME$ THEN {: r:str :}
   r d NAME! ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-USING
' CHECKER-USING DECLARATIONS USING-OFF + xt!
;package
package CHECK


global
\ --- global-vs-used-public shadow rejection. Resolution puts the open scope and
\ the global wordlist ahead of the used publics, so a bare tail inside a live
\ `using` scope that resolves to a global while a used package also exports it
\ is ambiguous and fails at the reference.
7141 constant E-USING-SHADOW-GLOBAL
\ A `generates:` row the checker cannot keep.
7153 constant E-GENERATES-ROW
private
variable USING-UNBOUND   \ no global binds the tail the walk rejected: the engine's own lookup rejects it
variable WALK-REC        \ the walk bound the name to the record the engine's own lookup found (LIVE-BIND)
variable WALK-USED       \ the record the walk bound is only a used public's (LIVE-BIND)
SCRATCH{
PTR-VARIABLE USH-TOK-A   variable USH-TOK-U     \ the diagnostic's token as written
variable USH-PKG-A   variable USH-PKG-U     \ the used package's folded name, its SYM-STR offset (renders PKG:WORD)
variable USING-HOLD      \ a body token's walk holds its using rejection for the selector (DO-TOK1)
variable CK-USED-MASK    \ bit i set when used-scan slot i matched, for the using diagnostics
}SCRATCH

\ Keeps the name of the used package at scan slot ix, which the rejection's fix
\ writes as PKG:WORD.
: CK-SHADOW-CAPTURE ( n -- n ) {: ix:n :}
   ix 0 >= IF
      ix CK-USE-OFF@ USH-PKG-A !  ix CK-USE-LEN@ USH-PKG-U !
   ELSE
      0 USH-PKG-A !  0 USH-PKG-U !
   THEN
   E-USING-SHADOW-GLOBAL ;

: CK-WL-CLAIMS? ( str n -- bool ) {: s:str wid:n :}
   s wid search-wl 0 <> ;

global
\ --- generated-constructor protection. CTOR-PROT-DEFAULTS answers no to every
\ check; only a stage builder, with no TFAM registry and no user declarations, keeps it.
7111 constant E-CTOR-PROTECTED
7202 constant E-CHECKER-STORAGE-UNRESOLVED
7205 constant E-CHECKER-IDENTITY-UNRESOLVED
private
defer CTOR-OWNER-XT ( str -- str str bool nominal )   \ the family a ctor package is of
defer CTOR-WORD?-XT ( str -- bool nominal )
defer CTOR-EXTEND?-XT ( str -- bool nominal )    \ new tail in a closed ctor package?
: CTOR-PROT-DEFAULTS ( -- )
   [: STR:DATA dup 0 >str swap 0 >str RES-FALSE ;] is CTOR-OWNER-XT
   [: drop RES-FALSE ;] is CTOR-WORD?-XT
   [: drop RES-FALSE ;] is CTOR-EXTEND?-XT ;
CTOR-PROT-DEFAULTS

: CTOR-WORD-REJECT ( str -- ) {: s:str :}
   s" E-CTOR-PROTECTED" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` is a generated constructor, which `undefine` cannot remove"
   REJECTION:EMIT-STR
   s REJECTION:AT  s" generated constructor" REJECTION:EMIT-STR
   REJECTION:HELP
   s" keep `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` and define your own word under another name" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Package s, written t, bears the name of the constructor package of
\ family ns of package ps, empty for a top-level family.
: CTOR-PKG-REJECT ( str str str str -- )
   {: s:str t:str ps:str ns:str :}
   s" E-CTOR-PROTECTED" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` bears the name of the constructor package of the family `"
   REJECTION:EMIT-STR
   ps STR:LEN 0 <> IF ps REJECTION:EMIT-STR  58 REJECTION:EMIT1 THEN
   ns REJECTION:EMIT-STR
   s" `, so no source may open it" REJECTION:EMIT-STR
   t REJECTION:AT  s" constructor package" REJECTION:EMIT-STR
   REJECTION:HELP
   s" put your words in a package of another name, as `package " REJECTION:EMIT-STR
   t REJECTION:EMIT-STR  s" -WORDS`" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The name with each `:` spelled `-`: a bare name outside the package.
: CTOR-BARE ( str -- ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ dup $3A = IF drop $2D THEN REJECTION:EMIT1
      1 +
   REPEAT drop ;

: CTOR-EXTEND-REJECT ( str -- ) {: s:str :}
   s" E-CTOR-PROTECTED" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` would add a word to a package of generated constructors"
   REJECTION:EMIT-STR
   s REJECTION:AT  s" constructor package" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define it under a name of your own, as `" REJECTION:EMIT-STR
   s CTOR-BARE  96 REJECTION:EMIT1
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: CHECKER-UNDEFINE-GUARD ( str -- ) {: s:str :}
   s CTOR-WORD?-XT IF s CTOR-WORD-REJECT THEN ;

\ The package whose public wordlist the engine keeps in using slot n: its name
\ and whether a live namespace row publishes that wid.
defer USE-SLOT-XT ( n -- str bool )
: USE-SLOT-BOOT ( -- ) [: drop s" " 0 0= 0= ;] is USE-SLOT-XT ;
USE-SLOT-BOOT

\ CHECKER-RESYNC sets the mirror from the engine's scope after a throw's
\ recovery. Its entry, SCOPE, is reached only through the declaration owner.
;package
package CHECKER-RESYNC

EXPORT BOOT:data-base
EXPORT CHECK:CHECKER-PACKAGE-COPY
EXPORT CHECK:CHECKER-PACKAGE-MODE
EXPORT CHECK:CHECKER-PACKAGE-U
EXPORT CHECK:CK-USE-NAMES
EXPORT CHECK:CK-USE-SCAN-N
EXPORT CHECK:USE-SLOT-XT
EXPORT CHECKER-USE:NAME!
\ The engine's wid is each slot's truth, so the slot's name is read back from it.
: SLOT ( n -- ) {: d:n :}
   d USE-SLOT-XT {: t:str ok:bool :}
   ok IF t d NAME! EXIT THEN
   0 d 2 * 1 + cells CK-USE-NAMES + ! ;

: SLOTS ( -- )
   CK-USE-SCAN-N 0 ?DO i SLOT LOOP ;

EXPORT CHECKER-RESOLVE:AUTHORITY

\ After that recovery the mirror is set from the restored scope, else every later replay rejects E-PKG-CONTEXT. A scope
\ AUTHORITY cannot authenticate keeps the notifications' mirror while a package is open, else sets top level.
: MIRROR ( -- )
   SLOTS
   AUTHORITY {: t:str mode:n ok:bool :}
   ok 0=  data-base PKG-PUB-CELL + @ 0 <>  and IF EXIT THEN
   ok 0=  mode CHECKER-PACKAGE-NONE =  or IF
      CHECKER-PACKAGE-NONE CHECKER-PACKAGE-MODE !
      0 CHECKER-PACKAGE-U !
      EXIT
   THEN
   t CHECKER-PACKAGE-COPY
   mode CHECKER-PACKAGE-MODE ! ;
: SCOPE ( -- ) MIRROR ;
' SCOPE CHECKER-REG:DECLARATIONS CHECKER-OWNER-ABI:PKG-RESYNC-OFF + xt!
;package
package CHECK

\ The package name s has a colon it may not have.
: PACKAGE-COLON-REJECT ( str -- ) {: s:str :}
   s" E-PKG-CONTEXT" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` is not a package name or a part's path" REJECTION:EMIT-STR
   s REJECTION:AT  s" not a package name" REJECTION:EMIT-STR
   REJECTION:HELP
   s" name a package without `:`; inside package A, `package B` opens its part `A:B`"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: CHECKER-QA@ ( -- ^u8 )
   CHECKER-QA @ ;

: CHECKER-TA@ ( -- ^u8 )
   CHECKER-TA @ ;

: CHECKER-QA! ( ^u8 -- )
   CHECKER-QA ! ;

: CHECKER-TA! ( ^u8 -- )
   CHECKER-TA ! ;

variable CHECKER-QBAD-TOK

\ A non-edge first colon with a second colon anywhere is a malformed qualified
\ name and must never resolve.
: CHECKER-QUALIFIED? ( str -- bool ) {: s:str :}
   0 CHECKER-QBAD-TOK !
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 0= IF RES-FALSE EXIT THEN
   ci 0= IF RES-FALSE EXIT THEN
   ci s STR:LEN 1 - = IF RES-FALSE EXIT THEN
   cn 1 <> IF -1 CHECKER-QBAD-TOK ! RES-FALSE EXIT THEN
   s STR:DATA ci >str HEAD-ROW {: row:^ :}
   row NULL-PTR = IF s STR:DATA ci >str ELSE row CK-REC-NAME$ THEN
   dup STR:LEN CHECKER-QU ! STR:DATA CHECKER-QA!
   s STR:DATA ci + 1 + CHECKER-TA!
   s STR:LEN ci - 1 - CHECKER-TU !
   RES-TRUE ;

: CHECKER-QPKG$ ( -- str )
   CHECKER-QA@ CHECKER-QU @ >str ;

: CHECKER-QTAIL$ ( -- str )
   CHECKER-TA@ CHECKER-TU @ >str ;

;package
package CHECKER-RESOLVE
EXPORT CHECK:CHECKER-QUALIFIED?
EXPORT CHECK:CHECKER-QTAIL$
EXPORT CHECK:ARENA-BYTES-ENSURE
EXPORT CHECK:ALLDIG?
EXPORT CHECK:FLODIG?

\ The packages the verified source sealed: the verifier does not run
\ seal-package, so their rows carry no DNAME-SEALED flag.
PTR-VARIABLE SEALS-P              \ the names, end to end
SCRATCH-VARIABLE SEALS-CAP        \ SEALS-P's room, in bytes
variable SEALS-U                  \ the bytes the names take
PTR-VARIABLE SEAL-ROWS-P          \ per seal: its name's offset, length
SCRATCH-VARIABLE SEAL-ROWS-CAP    \ SEAL-ROWS-P's room, in rows
variable SEALS-N

: SEALS ( -- ^u8 ) SEALS-P @ ;

: SEAL-AT ( n -- ^n ) {: i:n :}
   SEAL-ROWS-P @ i 2 * cells + ;

: SEAL-NAME$ ( n -- str ) {: i:n :}
   SEALS i SEAL-AT @ +  i SEAL-AT CELL + @ >str ;

: SOURCE-SEALED? ( str -- bool ) {: s:str :}
   SEALS-N @ 0 ?do
      i SEAL-NAME$ s STR:=CI IF RES-TRUE unloop EXIT THEN
   loop
   RES-FALSE ;

: SOURCE-SEAL ( str -- ) {: s:str :}
   SEALS-U @ {: off:n :}  SEALS-N @ {: at:n :}
   SEALS-P SEALS-CAP off s STR:LEN + ARENA-BYTES-ENSURE
   SEAL-ROWS-P SEAL-ROWS-CAP at 1 + 2 ARENA-ROWS-ENSURE
   s STR:DATA SEALS off + s STR:LEN >span ARENA-COPY
   off at SEAL-AT !  s STR:LEN at SEAL-AT CELL + !
   off s STR:LEN + SEALS-U !  at 1 + SEALS-N ! ;

: SOURCE-SEALS-CLEAR ( -- ) 0 SEALS-N !  0 SEALS-U ! ;

\ Sealed by its seal-package or by the source the verifier reads.
: PACKAGE-SEALED? ( ^n -- bool ) {: row:^ :}
   row CK-REC-FLAGS-SLOT DICT-CELL@ DNAME-SEALED and
   0 <> IF RES-TRUE EXIT THEN
   row CK-REC-NAME$ SOURCE-SEALED? ;

\ The package row a qualified EXPORT operand names, NULL-PTR for none.
: EXPORT-OWNER ( str -- ^n ) {: s:str :}
   s CHECKER-QUALIFIED? 0= IF NULL-PTR EXIT THEN
   s STR:DATA  s CHECKER-COLON-SCAN nip >str HEAD-ROW ;

\ Row ROW's private word that the tail of EXPORT-OWNER's last operand names,
\ NULL-PTR for none: nothing may split another name between the two.
: OWNER-PRIVATE ( ^n -- ^n ) {: row:^ :}
   row CK-REC-PRIVATE-SLOT DICT-CELL@ {: wid:n :}
   wid 0= IF NULL-PTR EXIT THEN
   CHECKER-QTAIL$ wid WL-PROBE ;

\ The interpreter runs these top-level keywords before it looks the token up,
\ so at top level none is a word. An id is its spelling's place in the list.
: TOP-KEYWORDS ( -- str )
   s" package public private global ;package host target seal-package using ;using export split-str : kernel: trusted: create variable constant defer cast: linear: immediate" ;

\ The end of the spelling that starts at s in list k.
: KEYWORD-END ( str n -- n ) {: k:str s:n :}
   s BEGIN dup k STR:LEN < WHILE  k STR:DATA over + c@ 32 = IF EXIT THEN  1 + REPEAT ;
\ The id of top-level keyword t, folding case, or -1.
: TOP-KEYWORD-ID ( str -- n ) {: t:str :}
   TOP-KEYWORDS {: k:str :}
   0 0 BEGIN over k STR:LEN < WHILE
      {: s:n id:n :}
      k s KEYWORD-END {: e:n :}
      t  k STR:DATA s +  e s -  >str STR:=CI IF id EXIT THEN
      e 1 +  id 1 +
   REPEAT
   2drop -1 ;
: TOP-KEYWORD? ( str -- bool ) TOP-KEYWORD-ID 0 >= ;
\ The top-level parsers, whose body forms are `[char]` and `[']`.
: TOP-PARSER? ( str -- bool ) {: s:str :}
   s s" char" STR:=CI IF RES-TRUE EXIT THEN
   s s" '" STR:=CI IF RES-TRUE EXIT THEN
   RES-FALSE ;

\ The keywords a body's compiler reads before it looks a word up: a word named
\ by one could never be called from a body.
: BODY-KEYWORD? ( str -- bool )
   {: w:str :}
   S\" if then else begin until again while repeat case of endof endcase construct match ;match s\q c\q .\q s\\\q c\\\q .\\\q ['] [char] [package] [type] does> [: is ;] do loop i >r r> r@ exit recurse ?do +loop j leave unloop {: postpone"
   {: t:str :}
   0 BEGIN dup t STR:LEN < WHILE
      {: s:n :}
      t s KEYWORD-END {: e:n :}
      w  t STR:DATA s +  e s - >str  STR:=CI IF RES-TRUE EXIT THEN
      e 1 +
   REPEAT
   drop RES-FALSE ;

\ A spelling no definition may take. `host` and `target` may name a word,
\ which their top-level use then rejects (E-SECTION-WORD).
: NAME-KEYWORD? ( str -- bool ) {: s:str :}
   s BODY-KEYWORD? IF RES-TRUE EXIT THEN
   s s" host" STR:=CI IF RES-FALSE EXIT THEN
   s s" target" STR:=CI IF RES-FALSE EXIT THEN
   s TOP-KEYWORD? IF RES-TRUE EXIT THEN
   s s" ;" STR:=CI IF RES-TRUE EXIT THEN
   s s" :}" STR:=CI IF RES-TRUE EXIT THEN
   s TOP-PARSER? ;

: DEF-KEYWORD-REJECT ( str str -- ) {: s:str t:str :}
   s" E-RESERVED-DEFINITION" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is a keyword and cannot name a definition" REJECTION:EMIT-STR
   t REJECTION:AT  s" reserved keyword" REJECTION:EMIT-STR
   REJECTION:HELP
   s" give the definition a name that is not a keyword" REJECTION:EMIT-STR ;

: DEF-NUMBER-REJECT ( str str -- ) {: s:str t:str :}
   s" E-NUMERIC-DEFINITION" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` reads as a number and cannot name a definition" REJECTION:EMIT-STR
   t REJECTION:AT  s" reads as a number" REJECTION:EMIT-STR
   REJECTION:HELP
   s" give the definition a name that does not read as a number" REJECTION:EMIT-STR ;

: NAME-NUMERIC? ( str -- bool ) {: s:str :}
   s ALLDIG? 0 <>  s FLODIG? or ;

\ A name's tail past its one inner colon; a name with none, an edge one or
\ more than one stays whole, so `:}` and `foo:` are judged as written.
: NAME-TAIL$ ( str -- str ) {: s:str :}
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 1 <>  ci 0 =  or  ci s STR:LEN 1 - =  or IF s EXIT THEN
   s STR:DATA ci + 1 +  s STR:LEN ci - 1 - >str ;

public
\ Writes the record of a keyword or number name s (a qualified one's tail),
\ placed at t, and answers whether it did; the caller ends it.
: DEF-NAME-REJECT? ( str str -- bool ) {: s:str t:str :}
   s NAME-TAIL$ {: tail:str :}
   tail NAME-KEYWORD? if tail t DEF-KEYWORD-REJECT RES-TRUE exit then
   tail NAME-NUMERIC? if tail t DEF-NUMBER-REJECT RES-TRUE exit then
   RES-FALSE ;
\ Whether DEF-NAME-REJECT? would reject s, for a gate that writes no record.
: DEF-NAME-BAD? ( str -- bool ) {: s:str :}
   s NAME-TAIL$ {: tail:str :}
   tail NAME-KEYWORD?  tail NAME-NUMERIC?  or ;
private

\ The private word a qualified EXPORT operand names, NULL-PTR for none. Until
\ its package is sealed, EXPORT takes a private word, as a reopening could.
: EXPORT-PRIVATE ( str -- ^n )
   EXPORT-OWNER {: row:^ :}
   row NULL-PTR = IF NULL-PTR EXIT THEN
   row PACKAGE-SEALED? IF NULL-PTR EXIT THEN
   row OWNER-PRIVATE ;

\ Whether the operand names a private word of a sealed package, for which
\ EXPORT-PRIVATE answers NULL-PTR as for a word that does not exist.
: EXPORT-SEALED? ( str -- bool )
   EXPORT-OWNER {: row:^ :}
   row NULL-PTR = IF RES-FALSE EXIT THEN
   row PACKAGE-SEALED? 0= IF RES-FALSE EXIT THEN
   row OWNER-PRIVATE NULL-PTR <> ;

\ Rejects the operand s, which EXPORT-SEALED? holds for, naming the package
\ as the operand writes it.
: EXPORT-SEALED ( str -- ) {: s:str :}
   s STR:DATA  s CHECKER-COLON-SCAN nip >str {: p:str :}
   s" E-SEALED-PACKAGE" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is private to `" REJECTION:EMIT-STR  p REJECTION:EMIT-STR
   s" `, which is sealed" REJECTION:EMIT-STR
   s REJECTION:AT  s" private to a sealed package" REJECTION:EMIT-STR
   REJECTION:HELP  s" call or export a public word of `" REJECTION:EMIT-STR
   p REJECTION:EMIT-STR
   s" ` instead: no other package may export a sealed package's private word"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A keyword that names no word is read before any lookup, so no export can
\ name it.
: EXPORT-KEYWORD ( str -- ) {: s:str :}
   s TOP-KEYWORD? IF  s" a top-level keyword"  s" at top level"
   ELSE  s BODY-KEYWORD? 0= IF EXIT THEN
      s" a keyword of a definition's body"  s" inside a definition"
   THEN {: k:str w:str :}
   s" E-EXPORT-UNDEFINED" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is " REJECTION:EMIT-STR  k REJECTION:EMIT-STR
   s" , not a word, so no package can export it" REJECTION:EMIT-STR
   s REJECTION:AT  s" keyword, not a word" REJECTION:EMIT-STR
   REJECTION:HELP  s" write `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` " REJECTION:EMIT-STR  w REJECTION:EMIT-STR
   s" : a keyword needs no export" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Writes the record of a `;package`, the token t, that closes package s,
\ which its file or string did not open, through its help; the caller ends it.
: PKG-OUTSIDE-REJECT ( str str -- ) {: s:str t:str :}
   s" E-PKG-CONTEXT" REJECTION:OPEN
   s" `;package` closes `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" `, which this file or string did not open" REJECTION:EMIT-STR
   t REJECTION:AT  s" opened outside this file or string" REJECTION:EMIT-STR
   REJECTION:HELP  s" close a package in the file or string that opens it"
   REJECTION:EMIT-STR ;
;package
package CHECK
EXPORT CHECKER-RESOLVE:DEF-NAME-REJECT?
EXPORT CHECKER-RESOLVE:DEF-NAME-BAD?

\ Whether record N+1 is record N's does> clause: the engine's own test.
defer DOES-COMPANION?-XT ( n -- bool )

\ The source prefix's first dictionary record, asked when it runs. The engine's
\ builder made every record below it: a primitive or a helper, never a Habu
\ source definition.
defer FIRST-RECORD-XT ( -- n )

;package
package SRCLOC
EXPORT BOOT:data-base
EXPORT CHECK:DICT-CELL@
private
TKA-CELL RESERVED-PTR-U8-CELL LAST-TOKEN
\ The last string literal copied out of its source: the copy, and the literal's
\ bytes between its quotes as written. Only the main thread reads source.
PTR-VARIABLE COPY-A   variable COPY-U
PTR-VARIABLE TEXT-A   variable TEXT-U
\ The engine's buffer and its count of tokens read as the literal was recorded.
variable REC-INB   variable REC-TOKENS
public

\ The token the engine read last.
: TOKEN$ ( -- ^u8 n ) LAST-TOKEN @ data-base TKL-CELL + @ ;

\ Restates the token read last, so a record placed at it names another token.
: TOKEN! ( ^u8 n -- ) data-base TKL-CELL + ! LAST-TOKEN ! ;

\ Records the copy c of a string literal whose text in the source is t; an
\ empty str at NULL-PTR for both drops the record.
: LITERAL! ( str str -- ) {: c:str t:str :}
   c STR:DATA COPY-A !  c STR:LEN COPY-U !  t STR:DATA TEXT-A !  t STR:LEN TEXT-U !
   data-base INB-CELL + @ REC-INB !  data-base TOKENS-CELL + @ REC-TOKENS ! ;

private
\ A literal's record holds while the engine reads the text it was recorded in
\ and has read at most one token since, the loader it is passed to.
: HELD? ( -- bool )
   data-base INB-CELL + @ REC-INB @ <> IF 0 0= 0= EXIT THEN
   data-base TOKENS-CELL + @ REC-TOKENS @ - {: k:n :}
   k 0 =  k 1 =  or ;

\ The source text of the last string literal when s is exactly its copy and
\ its record holds, else empty at NULL-PTR.
: LITERAL$ ( str -- str ) {: s:str :}
   s STR:DATA COPY-A @ =  s STR:LEN COPY-U @ =  and IF
      HELD? IF TEXT-A @ TEXT-U @ >str EXIT THEN
   THEN
   NULL-PTR 0 >str ;
public

\ The source bytes a nonempty s stands for: itself where a source holds it,
\ else the literal it copies where a source holds that; else empty at NULL-PTR.
: ORIGIN$ ( str -- str ) {: s:str :}
   s STR:LEN 0 <= IF NULL-PTR 0 >str EXIT THEN
   s STR:DATA REJECTION:PLACES-IN? IF s EXIT THEN
   s LITERAL$ {: t:str :}
   t STR:DATA NULL-PTR = IF NULL-PTR 0 >str EXIT THEN
   t STR:DATA REJECTION:PLACES-IN? IF t EXIT THEN
   NULL-PTR 0 >str ;

\ The token read last and true when it finds the same word as w; else w and false.
\ A w of length 0 is spelled by no token.
: SPELLED ( ^u8 n -- ^u8 n bool ) {: w:^ wu:n :}
   wu 0= IF w wu 0 0= 0= EXIT THEN
   TOKEN$ {: t:^ tu:n :}
   tu 0= IF w wu 0 0= 0= EXIT THEN
   w wu >str scope-find drop drop drop {: wrec:^ :}
   t tu >str scope-find drop drop drop {: trec:^ :}
   wrec NULL-PTR = trec NULL-PTR = or IF w wu 0 0= 0= EXIT THEN
   trec 0 DICT-CELL@ wrec 0 DICT-CELL@ = IF t tu 0 0= EXIT THEN
   w wu 0 0= 0= ;
;package

\ ---- the code ceiling ----------------------------------------------------------
package CODE-SPACE

\ The code ceiling's distance below the end of the region.
$4000 constant RESERVE

\ A long name copied to CP takes one whole target code slot.
: SLOT ( -- n )
   HB-TARGET-X86-64? IF 16 ELSE 4 THEN ;

public

: CEILING ( -- n ) dbase@ REGION + RESERVE - ;

\ The bytes n bytes written at CP take: whole target code slots.
: SLOTS ( n -- n )
   SLOT {: slot:n :}
   slot 1 - + slot negate and ;

: SPAN ( n -- n )
   dup DNAME-INL <= IF drop 0 EXIT THEN
   SLOTS ;

private

\ A name of u bytes copied at `at` and used bytes after it fit when they end at
\ or below the ceiling and a long name's copy ends below it, as def-open's name
\ test demands. Signed comparisons, as the engine's head makes them: `U>` loads
\ after this file.
: FITS-AFTER? ( n n n -- bool ) {: u:n used:n at:n :}
   u SPAN {: span:n :}
   CEILING at - {: room:n :}
   span 0 > IF room span > 0= IF RES-FALSE EXIT THEN THEN
   span used + room > 0= ;

public

\ Whether the name, empty when its copy is placed, and used bytes of code after
\ it at at fit below the ceiling.
: FITS? ( str n n -- bool ) {: name:str used:n at:n :}
   name STR:LEN used at FITS-AFTER? ;

\ Rejects the name and used bytes after it at at, placed at t, unless they
\ fit. A definition places at least one byte.
: ROOM ( str str n n -- ) {: name:str t:str used:n at:n :}
   name used at FITS? IF EXIT THEN
   s" E-CODE-SPACE-FULL" REJECTION:OPEN
   s" the code space is full at `" REJECTION:EMIT-STR
   t REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   t REJECTION:AT  s" no code space left" REJECTION:EMIT-STR
   REJECTION:HELP
   s" load fewer or smaller definitions into this image" REJECTION:EMIT-STR
   EXIT-STATUS:FULL REJECTION:STOP ;
;package

\ ---- retiring records ----------------------------------------------------------
package XREF
public
\ Every marker is negative. RETIRED marks a retired word, whose row keeps code;
\ RETIRED-NAMESPACE a retired package row; any other negative value is a live
\ package row's marker.
\ Whether a wordlist cell marks a package row, live or retired: its start and
\ length cells hold wids, which no code span reader may take for a span.
: PACKAGE-WL? ( n -- bool ) {: wid:n :}
   wid 0 <  wid WL:RETIRED <>  and ;

\ Whether a wordlist cell marks a retired row, a word's or a package's.
: RETIRED-WL? ( n -- bool ) {: wid:n :}
   wid WL:RETIRED =  wid WL:RETIRED-NAMESPACE =  or ;

private
EXPORT BOOT:data-base
EXPORT CHECK:CK-REC-WID
EXPORT CHECKER-RESOLVE:REC-AT

\ The record's wordlist cell is write-protected: one aligned store through the
\ region's write alias, so a task reads the old cell or the new one.
: WL-STAMP ( n ^n -- ) {: wid:n rec:^ :}
   data-base REGION-ALIAS:DELTA-CELL + @ {: delta:n :}
   wid  rec DICT-WORDLIST-SLOT cells + delta +  ! ;

: RETIRE-RAW ( ^n -- ) WL:RETIRED swap WL-STAMP ;

: RETIRE-REC ( ^n -- ) {: rec:^ :}
   rec CK-REC-WID {: wid:n :}
   wid 0 >= if rec RETIRE-RAW exit then
   wid RETIRED-WL? if exit then
   WL:RETIRED-NAMESPACE rec WL-STAMP ;

\ LASTC-CELL names the record a does> patches; one the cut retires is cleared.
: LASTC-CUT ( n -- )
   REC-AT NULL-PTR - {: cut:n :}
   data-base LASTC-CELL + @ cut < if exit then
   0 data-base LASTC-CELL + ! ;

\ Retires every record from index n up, keeping the count, code and data (a word
\ loses its name, a live package row its package); no build holds these.
: RETIRE-ABOVE ( n -- ) {: first:n :}
   ndict@ first ?do  i REC-AT RETIRE-REC  loop
   first LASTC-CUT ;

\ With no task live it answers false and changes nothing (none can start under
\ main); else it retires the records from n up and the caller keeps CP, NDICT and DP.
: RETIRE-IF-TASKS ( n -- bool ) {: first:n :}
   data-base TASKS-LIVE-CELL + @ 0= if RES-FALSE exit then
   first RETIRE-ABOVE  RES-TRUE ;
;package

\ ---- the checker overlay ------------------------------------------------------
package CHECKER-OVERLAY
EXPORT BOOT:data-base
EXPORT XREF:RETIRE-IF-TASKS

variable ON
variable MARK                              \ NDICT when it opened: later records are the replay's
variable PREFIX                            \ FIRST-RECORD-XT: earlier records the builder made
variable OPENER                            \ the tag of the scope that opened it
variable FLOOR0                            \ CHECKER-USE:SOURCE-FLOOR when it opened
\ The engine's PKG-OUTSIDE-CELL when it opened: the replay's scopes move that
\ cell as the engine's buffers do, and CLOSE puts it back.
variable OUTSIDE0

\ The undo log, at most one pair per record: a replayed `undefine`'s index and
\ wid, or a GRANT row's with BOOT:NAMESPACE-WL, a wid record-wid! rejects.
PTR-VARIABLE LOG-P
variable LOG-CAP
variable LOG-N
: LOG ( -- ^u8 ) LOG-P @ BYTE-VIEW ;

\ The does> clauses the replay published (CLAUSE): definer or export index, then
\ clause index. The engine pairs a live definer with its clause by code
\ containment (DOES-COMPANION?-XT), which a codeless replay record cannot meet,
\ so the pair is kept here. Only the dictionary bounds it; given back by CLOSE.
PTR-VARIABLE PAIRS-P
variable PAIRS-CAP
variable PAIRS-N
: PAIRS ( -- ^u8 ) PAIRS-P @ BYTE-VIEW ;

\ The values the source states for the replay's `constant` records, which have
\ no code to run (VALUE!): record index, then value. Cut back with PAIRS.
PTR-VARIABLE VALUES-P
variable VALUES-CAP
variable VALUES-N
: VALUES ( -- ^u8 ) VALUES-P @ BYTE-VIEW ;

\ The replay's `constant` records whose source states no value (UNSTATED!):
\ record index. Cut back with PAIRS.
PTR-VARIABLE UNSTATED-P
variable UNSTATED-CAP
variable UNSTATED-N
: UNSTATED ( -- ^u8 ) UNSTATED-P @ BYTE-VIEW ;

\ The hidden records: the index and wid of each record a lookup under the
\ binding horizon retired for its own time (HIDE, HORIZON-FIND). They are kept
\ apart from the undo log, so putting them back can never revive a record a
\ replayed `undefine` retired. A lookup hides at most one record of its name in
\ each wordlist it searches: the open package's two, the enclosing package's
\ two, the used publics and the global one.
USE-MAX 5 + constant HIDE-MAX
create HIDDEN HIDE-MAX 2 * cells allot
variable HIDDEN-N

\ A snapshot row: the engine scope a nested scope or a composed file puts back.
\ The open package is its row's index, -1 for none, never its address.
0 constant S-REC
1 constant S-PARENT
2 constant S-CURRENT
3 constant S-DEPTH                         \ the using depth
4 constant S-FLOOR                         \ the open package's using floor
5 constant S-SOURCE                        \ CHECKER-USE:SOURCE-FLOOR
6 constant S-TAG                           \ the scope that pushed the row
7 constant S-ENCLOSING                     \ the enclosing package's row index, -1 for none
8 constant S-ENCLOSING-PARENT
9 constant S-OUTSIDE
\ A neutral scope starts at depth 0, so its replay writes slots below the
\ depth this row puts back.
10 constant S-WIDS                         \ the used publics, USE-MAX cells
S-WIDS USE-MAX + constant ROW-CELLS
\ The snapshot rows, newest last (SNAP-PUSH). Scopes nest as deep as memory
\ holds (RBF-GROW), so the rows are a growing mapping, given back by CLOSE.
PTR-VARIABLE SNAPS-P
variable SNAPS-CAP
variable SNAP-N

: DATA@ ( n -- n ) {: off:n :} data-base off + @ ;
: DATA! ( n n -- ) {: v:n off:n :} v data-base off + ! ;
: ROW@ ( ^u8 n -- n ) {: p:^ k:n :} p k cells + cell-view @ ;
: ROW! ( n ^u8 n -- ) {: v:n p:^ k:n :} v p k cells + cell-view ! ;
: SNAP ( n -- ^u8 ) ROW-CELLS * cells SNAPS-P @ BYTE-VIEW + ;
\ Entry K of a pair table (LOG, HIDDEN): a record's index, then its wid.
: IX@ ( ^u8 n -- n ) 2 * ROW@ ;
: WID@ ( ^u8 n -- n ) 2 * 1 + ROW@ ;
: PAIR! ( n n ^u8 n -- ) {: ix:n wid:n t:^ k:n :}
   ix t k 2 * ROW!
   wid t k 2 * 1 + ROW! ;

EXPORT CHECK:ARENA-ROWS-ENSURE
EXPORT CHECK:ARENA-ROWS-RELEASE
EXPORT CHECK:CHECKER-COLON-SCAN
EXPORT CHECK:CHECKER-QBAD-TOK
EXPORT CHECK:CHECKER-QPKG$
EXPORT CHECK:CHECKER-QTAIL$
EXPORT CHECK:CHECKER-QUALIFIED?
EXPORT CHECK:CHECKER-USING
EXPORT CHECK:CK-REC-WID
EXPORT CHECK:DOES-COMPANION?-XT
EXPORT CHECK:FIRST-RECORD-XT
EXPORT CHECK:PACKAGE-COLON-REJECT
EXPORT CHECK:SYM-NAME$
EXPORT CHECK:SYM-PKG$
EXPORT CHECK:SYM-ROW
EXPORT CHECK:SYM.VIS
: PAIR+ ( n n ^^n ^n ^n -- )
   {: x:n y:n pv:^ capv:^ nv:^ :}
   pv capv nv @ 1 + 2 ARENA-ROWS-ENSURE
   x y pv @ BYTE-VIEW nv @ PAIR!
   nv @ 1 + nv ! ;

: REC>IX ( ^n -- n ) {: rec:^ :} rec NULL-PTR - dbase@ - DREC / ;
: SCOPE-IX ( n -- n )
   DATA@ {: r:n :}
   r 0= IF -1 EXIT THEN
   r dbase@ - DREC / ;
: NS-ROW ( str -- ^n ) BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE ;
: ROOM ( str -- ) {: s:str :}
   ndict@ DICT-CAP < IF EXIT THEN
   s s REJECTION:DICTIONARY-FULL ;

public
\ A colon at an edge or a second colon is rejected, as namespace-record
\ rejects them; a new row takes a private wid as well when OWN is true.
: NS-ENSURE ( str bool -- ^n ) {: s:str own:bool :}
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 1 >  cn 1 =  ci 0 =  ci s STR:LEN 1 - = or  and  or IF s PACKAGE-COLON-REJECT THEN
   s NS-ROW {: rec:^ :}
   rec NULL-PTR <> IF rec EXIT THEN
   s ROOM
   s s 0 cp@ CODE-SPACE:ROOM
   s own namespace-record drop
   s NS-ROW ;
private

EXPORT CHECKER-USE:SOURCE-FLOOR

: SNAP-SAVE ( ^u8 -- ) {: p:^ :}
   PKG-REC-CELL SCOPE-IX p S-REC ROW!
   PKG-PARENT-CELL DATA@ p S-PARENT ROW!
   ENCLOSING:REC SCOPE-IX p S-ENCLOSING ROW!
   ENCLOSING:PARENT DATA@ p S-ENCLOSING-PARENT ROW!
   get-current p S-CURRENT ROW!
   USE-DEPTH-CELL DATA@ p S-DEPTH ROW!
   USE-PKG-SAVE-CELL DATA@ p S-FLOOR ROW!
   SOURCE-FLOOR @ p S-SOURCE ROW!
   PKG-OUTSIDE-CELL DATA@ p S-OUTSIDE ROW!
   USE-MAX 0 ?DO i cells USE-WIDS-OFF + DATA@ p S-WIDS i + ROW! LOOP ;

\ A part opens only inside its enclosing package, so that package opens first.
: SNAP-RESTORE ( ^u8 -- ) {: p:^ :}
   p S-ENCLOSING ROW@ {: outer:n :}
   outer 0 >= IF outer p S-ENCLOSING-PARENT ROW@ package-scope! THEN
   p S-REC ROW@ {: ix:n :}
   ix 0 < IF -1 0 ELSE ix p S-PARENT ROW@ THEN package-scope!
   p S-CURRENT ROW@ CUR-CELL DATA!
   p S-DEPTH ROW@ USE-DEPTH-CELL DATA!
   p S-FLOOR ROW@ USE-PKG-SAVE-CELL DATA!
   p S-SOURCE ROW@ SOURCE-FLOOR !
   p S-OUTSIDE ROW@ PKG-OUTSIDE-CELL DATA!
   USE-MAX 0 ?DO p S-WIDS i + ROW@ i cells USE-WIDS-OFF + DATA! LOOP ;

: SNAP-PUSH ( n -- ) {: tag:n :}
   SNAPS-P SNAPS-CAP SNAP-N @ 1 + ROW-CELLS ARENA-ROWS-ENSURE
   SNAP-N @ SNAP SNAP-SAVE
   tag SNAP-N @ SNAP S-TAG ROW!
   SNAP-N @ 1 + SNAP-N ! ;

: SNAP-POP ( -- )
   SNAP-N @ 1 - {: k:n :}
   k SNAP SNAP-RESTORE
   k SNAP-N ! ;

\ The scope a package-neutral replay starts in: top level, no imports.
: CLEAR ( -- )
   -1 0 package-scope!
   BOOT:GLOBAL-WL CUR-CELL DATA!
   0 USE-DEPTH-CELL DATA!
   0 USE-PKG-SAVE-CELL DATA! ;

: LOG! ( n n -- ) LOG-P LOG-CAP LOG-N PAIR+ ;

: UNDO1 ( n n -- ) {: ix:n wid:n :}
   wid BOOT:NAMESPACE-WL = IF ix RES-FALSE replay-private EXIT THEN
   wid ix record-wid! ;

: UNDO ( n -- ) {: low:n :}
   BEGIN LOG-N @ low > WHILE
      LOG-N @ 1 - LOG-N !
      LOG LOG-N @ IX@  LOG LOG-N @ WID@  UNDO1
   REPEAT ;

\ replay-open exits on a pending definition while a task is live: reject it
\ here first.
: PENDING-REJECT ( -- )
   s" E-VERIFY-WINDOW" REJECTION:OPEN
   s" the checker's replay ran inside a definition while a task is live" REJECTION:EMIT-STR
   SRCLOC:TOKEN$ >str REJECTION:AT  s" replays inside a definition" REJECTION:EMIT-STR
   REJECTION:HELP
   s" verify source after `;` ends the definition, or while no task is live" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: OPEN ( n -- ) {: tag:n :}
   PEND-CELL DATA@ 0 <>  TASKS-LIVE-CELL DATA@ 0 <>  and IF PENDING-REJECT THEN
   replay-open
   ndict@ MARK !
   FIRST-RECORD-XT PREFIX !
   tag OPENER !
   0 LOG-N !
   SOURCE-FLOOR @ FLOOR0 !
   PKG-OUTSIDE-CELL DATA@ OUTSIDE0 !
   -1 ON ! ;

\ Definers and constants are made in index order, so a table's entries for
\ records at ND or above are its newest. A row is W cells, its index first.
: CUT ( n ^^n ^n n -- ) {: nd:n pv:^ nv:^ w:n :}
   BEGIN nv @ 0 >  IF pv @ BYTE-VIEW nv @ 1 - w * ROW@ nd >=
   ELSE RES-FALSE THEN WHILE
      nv @ 1 - nv !
   REPEAT ;
: UNPAIR ( n -- ) {: nd:n :}
   nd PAIRS-P PAIRS-N 2 CUT
   nd VALUES-P VALUES-N 2 CUT
   nd UNSTATED-P UNSTATED-N 1 CUT ;

\ The mappings are given back, so an image captured afterwards holds the bytes
\ one no replay ran in does, except that with a task live at the close it also
\ holds the overlay's records, retired, and their code.
: CLOSE ( -- )
   0 UNDO
   MARK @ RETIRE-IF-TASKS 0= IF
      MARK @ ndict!  REPLAY-SCOPE:CP DATA@ cp!
   THEN
   replay-close
   0 UNPAIR
   LOG-P LOG-CAP 2 ARENA-ROWS-RELEASE
   PAIRS-P PAIRS-CAP 2 ARENA-ROWS-RELEASE
   VALUES-P VALUES-CAP 2 ARENA-ROWS-RELEASE
   UNSTATED-P UNSTATED-CAP 1 ARENA-ROWS-RELEASE
   SNAPS-P SNAPS-CAP ROW-CELLS ARENA-ROWS-RELEASE
   FLOOR0 @ SOURCE-FLOOR !
   OUTSIDE0 @ PKG-OUTSIDE-CELL DATA!
   0 FLOOR0 !  0 OPENER !  0 MARK !  0 PREFIX !  0 ON !  0 SNAP-N !  0 OUTSIDE0 ! ;

: SYM-WID ( n -- n ) {: sym:n :}
   sym SYM-ROW SYM.VIS @ SYM-GLOBAL = IF BOOT:GLOBAL-WL EXIT THEN
   sym SYM-PKG$ {: p:str :}
   p STR:LEN 0= IF BOOT:GLOBAL-WL EXIT THEN
   p RES-TRUE NS-ENSURE {: rec:^ :}
   sym SYM-ROW SYM.VIS @ SYM-PUBLIC = IF rec @ EXIT THEN
   rec CELL + @ ;

\ The name `undefine` or a definition acts on and its wordlist: a qualified
\ name's tail in its package's public wordlist, else the name in the current
\ one.
: QTARGET ( -- str n bool )
   CHECKER-QPKG$ NS-ROW {: rec:^ :}
   CHECKER-QTAIL$
   rec NULL-PTR = IF 0 RES-FALSE EXIT THEN
   rec @ RES-TRUE ;

: TARGET ( str -- str n bool ) {: s:str :}
   s CHECKER-QUALIFIED? IF QTARGET EXIT THEN
   CHECKER-QBAD-TOK @ 0 <> IF s 0 RES-FALSE EXIT THEN
   s get-current RES-TRUE ;

: LANDS-REC ( str -- ^n )
   {: s:str :}
   ON @ 0= IF NULL-PTR EXIT THEN
   s TARGET 0= IF drop drop NULL-PTR EXIT THEN
   CHECKER-RESOLVE:WL-PROBE ;

: LANDS ( str -- n )
   LANDS-REC {: rec:^ :}
   rec NULL-PTR = IF -1 EXIT THEN
   rec REC>IX ;

: LOG-RETIRE ( n n -- ) {: ix:n wid:n :}
   ix wid LOG!
   WL:RETIRED ix record-wid! ;

\ Give namespace row REC, which has no private wordlist, one until the log is
\ undone, as `package` gives one to a row a qualified definition made.
: GRANT ( ^n -- ) {: rec:^ :}
   rec REC>IX {: ix:n :}
   ix BOOT:NAMESPACE-WL LOG!
   ix RES-TRUE replay-private ;

\ A replay record leaves its wordlist only through the log, so for one of the
\ replay's records this is whether it is retired.
: LOGGED? ( n -- bool ) {: ix:n :}
   LOG-N @ 0 ?DO
      LOG i IX@ ix = IF RES-TRUE UNLOOP EXIT THEN
   LOOP
   RES-FALSE ;

: PAIRED ( n -- n ) {: ix:n :}
   PAIRS-N @ 0 ?DO
      PAIRS i IX@ ix = IF PAIRS i 2 * 1 + ROW@ UNLOOP EXIT THEN
   LOOP
   -1 ;

\ Keeps V as the value the source states for REC, a record the replay made.
: VALUE! ( ^n n -- ) {: rec:^ v:n :}
   ON @ 0= IF EXIT THEN
   rec REC>IX {: ix:n :}
   ix MARK @ < IF EXIT THEN
   ix v VALUES-P VALUES-CAP VALUES-N PAIR+ ;

EXPORT CHECKER-RESOLVE:CK-REC-VALUE

\ A constant's value and true: what its code pushes or, for the replay's
\ codeless record, what VALUE! kept; 0 and false for any other record.
: VALUE ( ^n -- n bool ) {: rec:^ :}
   rec CK-REC-VALUE {: c:n known:bool :}
   known IF c known EXIT THEN
   rec NULL-PTR = IF 0 RES-FALSE EXIT THEN
   rec REC>IX {: ix:n :}
   VALUES-N @ 0 ?DO
      VALUES i IX@ ix = IF VALUES i 2 * 1 + ROW@ RES-TRUE UNLOOP EXIT THEN
   LOOP
   0 RES-FALSE ;

\ Keep REC, a `constant` record the replay made, as one whose source states
\ no value.
: UNSTATED! ( ^n -- ) {: rec:^ :}
   ON @ 0= IF EXIT THEN
   rec REC>IX {: ix:n :}
   ix MARK @ < IF EXIT THEN
   UNSTATED-P UNSTATED-CAP UNSTATED-N @ 1 + 1 ARENA-ROWS-ENSURE
   ix UNSTATED UNSTATED-N @ ROW!
   UNSTATED-N @ 1 + UNSTATED-N ! ;

\ Whether UNSTATED! kept REC.
: UNSTATED? ( ^n -- bool ) {: rec:^ :}
   rec NULL-PTR = IF RES-FALSE EXIT THEN
   rec REC>IX {: ix:n :}
   UNSTATED-N @ 0 ?DO
      UNSTATED i ROW@ ix = IF RES-TRUE UNLOOP EXIT THEN
   LOOP
   RES-FALSE ;

\ The does> clause of the definer or export at IX that is still in its
\ wordlist: a replayed one's from PAIRS unless it is retired, as the engine's
\ test then finds no clause either.
: CLAUSE-OF ( n -- n ) {: ix:n :}
   ix DOES-COMPANION?-XT IF ix 1 + EXIT THEN
   ix PAIRED {: cl:n :}
   cl 0 <  IF -1 EXIT THEN
   cl LOGGED? IF -1 EXIT THEN
   cl ;

\ Retire one live record of the name in WID and log the wid it holds, which a
\ global probe's built-in does not share. A does> definer's clause goes with
\ it: left live, the clause would still answer to its own name, `R;does`, after
\ `undefine R`. The test reads the parent's wid, so it runs before the parent
\ is retired.
: RETIRE1 ( str n -- bool ) {: s:str wid:n :}
   s wid CHECKER-RESOLVE:WL-PROBE {: rec:^ :}
   rec NULL-PTR = IF RES-FALSE EXIT THEN
   rec REC>IX {: ix:n :}
   rec CK-REC-WID {: own:n :}
   ix CLAUSE-OF {: cl:n :}
   cl 0 >= IF cl own LOG-RETIRE THEN
   ix own LOG-RETIRE
   RES-TRUE ;

: OPEN? ( -- bool ) ON @ 0 <> ;

EXPORT CHECKER-RESYNC:MIRROR

\ A scope reads a buffer of its own, so a package open as it starts was opened
\ outside it (PKG-OUTSIDE-CELL).
: OPEN-SCOPE ( bool n -- ) {: neutral:bool tag:n :}
   ON @ 0= IF tag OPEN ELSE tag SNAP-PUSH THEN
   1 PKG-OUTSIDE-CELL DATA!
   neutral IF CLEAR MIRROR THEN ;

: CLOSE-SCOPE ( n -- ) {: tag:n :}
   ON @ 0= IF EXIT THEN
   OPENER @ tag = IF CLOSE MIRROR EXIT THEN
   SNAP-N @ 0= IF EXIT THEN
   SNAP-N @ 1 - SNAP S-TAG ROW@ tag <> IF EXIT THEN
   SNAP-POP MIRROR ;

\ The overlay's NDICT, log count, CP and WIDN: what a rollback frame keeps and
\ ROLLBACK goes back to. A frame from before the overlay opened rolls none of it
\ back; the overlay's own close does.
: MARKS ( -- n n n n )
   ON @ 0= IF 0 0 0 0 EXIT THEN
   ndict@ LOG-N @ cp@ WIDN-CELL DATA@ ;

\ A scope opened inside the overlay closes here, not through CLOSE, so ROLLBACK
\ restores NDICT, CP and WIDN as CLOSE and replay-close do. WIDN goes back
\ last, after UNDO took back the private wids granted since the mark and ndict!
\ dropped every record holding a wid at or above it, or RETIRE-IF-TASKS retired
\ them.
: ROLLBACK ( n n n n -- )
   {: nd:n logn:n cp:n widn:n :}
   ON @ 0=  nd MARK @ <  or IF EXIT THEN
   logn UNDO
   ndict@ nd > IF nd RETIRE-IF-TASKS ELSE 0 0= 0= THEN {: kept:bool :}
   kept 0= ndict@ nd > and IF nd ndict! THEN
   nd UNPAIR
   kept 0= cp@ cp > and IF cp cp! THEN
   widn replay-widn! ;

\ Retire REC for the time of one lookup under the binding horizon; UNHIDE gives
\ every hidden record its wid back, newest first. HORIZON-FIND pairs them on
\ every exit, so nothing stays hidden past the lookup that hid it.
: HIDE ( ^n -- ) {: rec:^ :}
   rec REC>IX {: ix:n :}
   ix rec CK-REC-WID HIDDEN HIDDEN-N @ PAIR!
   HIDDEN-N @ 1 + HIDDEN-N !
   WL:RETIRED ix record-wid! ;

: UNHIDE ( -- )
   BEGIN HIDDEN-N @ 0 > WHILE
      HIDDEN-N @ 1 - HIDDEN-N !
      HIDDEN HIDDEN-N @ WID@  HIDDEN HIDDEN-N @ IX@  record-wid!
      0 0 HIDDEN HIDDEN-N @ PAIR!
   REPEAT ;

\ A composed file's scope (CHECKER-VERIFY-FILE) starts as an engine buffer does,
\ and FILE-DONE ends a clean return as the engine ends one.
ROW-CELLS cells constant SCOPE-BYTES
: SAVE-SCOPE ( ^u8 -- ) SNAP-SAVE  1 PKG-OUTSIDE-CELL DATA! ;
: RESTORE-SCOPE ( ^u8 -- ) SNAP-RESTORE MIRROR ;
: FILE-DONE ( ^u8 -- ) {: p:^ :}
   SOURCE-FLOOR @ {: d:n :}
   d USE-DEPTH-CELL DATA!
   USE-PKG-SAVE-CELL DATA@ d min USE-PKG-SAVE-CELL DATA!
   p S-SOURCE ROW@ SOURCE-FLOOR !
   PKG-OUTSIDE-CELL DATA@ 0 <> IF p S-OUTSIDE ROW@ PKG-OUTSIDE-CELL DATA! THEN ;

\ A name its wordlist already holds live keeps that record: in a warm engine it
\ is the loaded twin of the definition.
: PUBLISH-SYM ( n -- ) {: sym:n :}
   sym 0=  ON @ 0=  or  PEND-CELL DATA@ 0 <>  or IF EXIT THEN
   sym SYM-WID {: wid:n :}
   sym SYM-NAME$ wid CHECKER-RESOLVE:WL-PROBE NULL-PTR <> IF EXIT THEN
   sym SYM-NAME$ ROOM
   sym SYM-NAME$ wid replay-record ;

\ Duplicates: a record the replay made; one the builder made before any source
\ loaded; a does> clause from before the overlay.
: DUPLICATE? ( str -- bool )
   LANDS {: ix:n :}
   ix 0 < IF RES-FALSE EXIT THEN
   ix MARK @ >= IF RES-TRUE EXIT THEN
   ix PREFIX @ < IF RES-TRUE EXIT THEN
   ix 0 > IF ix 1 - DOES-COMPANION?-XT EXIT THEN
   RES-FALSE ;

\ Whether NAME lands on a record from before the overlay whose does> shape is
\ not that of the replayed definition, which makes a clause when CLAUSE is true.
: OTHER-SHAPE? ( str bool -- bool )
   {: s:str clause:bool :}
   s LANDS {: ix:n :}
   ix 0 <  ix MARK @ >=  or IF RES-FALSE EXIT THEN
   ix CLAUSE-OF 0 >=  clause xor ;

\ The clause of the replayed `create ... does>` definer NAME: a record in NAME's
\ wordlist named NAME's tail plus the companion suffix. A clause name already
\ taken is rejected at NAME, the definer's name as written.
: CLAUSE ( str str -- ) {: s:str c:str :}
   ON @ 0=  PEND-CELL DATA@ 0 <>  or IF EXIT THEN
   s TARGET 0= IF drop drop EXIT THEN
   {: t:str wid:n :}
   t wid CHECKER-RESOLVE:WL-PROBE {: rec:^ :}
   rec NULL-PTR = IF EXIT THEN
   rec REC>IX {: ix:n :}
   ix MARK @ < IF EXIT THEN
   s STR:LEN t STR:LEN - {: q:n :}
   c STR:DATA q +  c STR:LEN q - >str {: ct:str :}
   ct ROOM
   ct wid CHECKER-RESOLVE:WL-PROBE NULL-PTR <> IF
      t DOES-CLAUSE:SUFFIX$ s REJECTION:CLAUSE-TAKEN
      EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   ct wid replay-record
   ix ndict@ 1 - PAIRS-P PAIRS-CAP PAIRS-N PAIR+ ;

\ Whether REC, the record a lookup bound, has its does> clause still in its
\ wordlist: an export of it publishes that clause beside its own record.
: CARRIES? ( ^n -- bool ) {: rec:^ :}
   rec NULL-PTR = IF RES-FALSE EXIT THEN
   rec REC>IX CLAUSE-OF 0 >= ;

\ The room an export NAME of a does> definer needs for its clause CNAME in the
\ current wordlist, rejected at NAME. A wordlist already holding NAME holds the
\ export's twin.
: EXPORT-ROOM ( str str -- ) {: s:str cs:str :}
   s get-current CHECKER-RESOLVE:WL-PROBE NULL-PTR <> IF EXIT THEN
   cs get-current CHECKER-RESOLVE:WL-PROBE NULL-PTR = IF EXIT THEN
   s DOES-CLAUSE:SUFFIX$ s REJECTION:CLAUSE-TAKEN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Opens the package at path s in its private section; one a qualified
\ definition made, with a public wordlist only, gets its private one here.
: OPEN-PACKAGE ( str -- ) {: s:str :}
   s RES-TRUE NS-ENSURE {: rec:^ :}
   rec CELL + @ 0= IF rec GRANT THEN
   USE-DEPTH-CELL DATA@ USE-PKG-SAVE-CELL DATA!
   rec REC>IX get-current package-scope!
   rec CELL + @ CUR-CELL DATA!
   0 PKG-OUTSIDE-CELL DATA! ;

\ `public` or `private`: OFF is the open package's cell for that wordlist.
: SECTION ( n -- ) {: off:n :}
   PKG-PUB-CELL DATA@ 0= IF EXIT THEN
   off DATA@ CUR-CELL DATA! ;

\ `global`: the global wordlist while a package is open.
: GLOBAL-SECTION ( -- )
   PKG-PUB-CELL DATA@ 0= IF EXIT THEN
   BOOT:GLOBAL-WL CUR-CELL DATA! ;

EXPORT CHECKER-RESOLVE:PKG-OUTSIDE-REJECT
EXPORT CHECKER-RESOLVE:REC-AT
EXPORT CHECKER-RESOLVE:CK-REC-NAME$

\ `;package`: the enclosing package open again after a part and none after any
\ other; a package open before the replayed file or string began is rejected.
: CLOSE-PACKAGE ( -- )
   PKG-PUB-CELL DATA@ 0= IF EXIT THEN
   PKG-OUTSIDE-CELL DATA@ 0 <> IF
      PKG-REC-CELL SCOPE-IX REC-AT CK-REC-NAME$  NULL-PTR 0 >str PKG-OUTSIDE-REJECT
      EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   PKG-PARENT-CELL DATA@ CUR-CELL DATA!
   ENCLOSING:REC SCOPE-IX {: outer:n :}
   outer 0 < IF -1 0 ELSE outer ENCLOSING:PARENT DATA@ THEN package-scope!
   USE-PKG-SAVE-CELL DATA@ USE-DEPTH-CELL DATA! ;

EXPORT CHECKER-RESOLVE:HEAD-ROW

\ A name with no row gets NS-ENSURE's placeholder; the run rejects USING-UNKNOWN.
\ NAME, not the slot CHECKER-USE:NAME! folds to lower case, spells a new row.
: OPEN-USING ( str -- ) {: s:str :}
   s CHECKER-USING
   s CHECKER-COLON-SCAN drop 0 <> IF
      s REJECTION:USING-BAD-NAME  EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   s HEAD-ROW {: row:^ :}
   row NULL-PTR = IF s RES-TRUE NS-ENSURE ELSE row THEN {: rec:^ :}
   USE-DEPTH-CELL DATA@ {: d:n :}
   rec @ d cells USE-WIDS-OFF + DATA!
   d 1 + USE-DEPTH-CELL DATA! ;

\ `;using`, the token t, closes only an import the open package or the
\ replayed source opened: one opened before `package` is at or below the depth
\ `;package` restores, so closing it would come undone there, and the engine
\ rejects closing one the source inherited, at or below
\ CHECKER-USE:SOURCE-FLOOR, in an evaluated buffer.
: CLOSE-USING ( str -- ) {: t:str :}
   USE-DEPTH-CELL DATA@ {: d:n :}
   d 0 <= IF
      t REJECTION:USING-UNBALANCED  EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   PKG-PUB-CELL DATA@ 0 <>  d USE-PKG-SAVE-CELL DATA@ <=  and IF
      t s" package" REJECTION:USING-OUTER  EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   d SOURCE-FLOOR @ <= IF
      t s" file" REJECTION:USING-OUTER  EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   d 1 - USE-DEPTH-CELL DATA! ;

\ `undefine NAME`: every live record of the name in the wordlist it acts in is
\ retired and logged, a seeded primitive's as well.
: RETIRE ( str -- ) {: s:str :}
   s TARGET 0= IF drop drop EXIT THEN
   {: t:str wid:n :}
   BEGIN t wid RETIRE1 0= UNTIL ;
;package

\ What `package` opens: PART-GUARD at `package`, PART-PATH at the name; what
\ `public`, `private` and `global` switch to, for the keywords and generated words.
package CHECKER-RESOLVE
EXPORT CHECK:PACKAGE-COLON-REJECT
SCRATCH{
PTR-VARIABLE PATH-KEY-P
SCRATCH-VARIABLE PATH-KEY-CAP     \ PATH-KEY-P's room, in cells
}SCRATCH
: PATH-KEY ( -- ^u8 ) PATH-KEY-P @ ;

\ The owner record stores raw execution tokens.
CAST: AS-ACTION ( n -- [ -- ] )

EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
NCOMP-DISPATCH:TARGET-DECL-CELL RESERVED-PTR-U8-CELL TARGET-OWNER-A

\ The target owner's operation at off, skipped when there is no record or the
\ field is empty: a loading checker, or in a build the image's.
: OWNER-RUN ( n -- ) {: off:n :}
   TARGET-OWNER-A @ {: rec:^ :}
   rec NULL-PTR = IF EXIT THEN
   rec off + CELL-VIEW @ {: xt:n :}
   xt 0 <> IF xt AS-ACTION execute THEN ;

: ENTER-SECTION ( n n -- ) {: cell:n off:n :}
   off OWNER-RUN  data-base cell + @ data-base CUR-CELL + ! ;
\ `package`, the token being read, opens a part where w says; the help
\ h says what to do instead.
: PART-REJECT ( str str -- ) {: w:str h:str :}
   s" E-PKG-CONTEXT" REJECTION:OPEN
   s" `package` opens a part of `" REJECTION:EMIT-STR  TOP-NAME$ REJECTION:EMIT-STR
   s" ` " REJECTION:EMIT-STR  w REJECTION:EMIT-STR
   NULL-PTR 0 >str REJECTION:AT  s" a part opens here" REJECTION:EMIT-STR
   REJECTION:HELP  h REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A part opens in its package's private section, in its buffer, under no using
\ it opened, inside no part.
: PART-GUARD ( -- )
   data-base PKG-PUB-CELL + @ 0= IF EXIT THEN
   data-base ENCLOSING:PUB + @ 0 <> IF
      s" inside one of its parts"
      s" close the part with `;package` first: a part opens only in its package"
      PART-REJECT
   THEN
   data-base PKG-OUTSIDE-CELL + @ 0 <> IF
      s" in a file or string that began inside the package"
      s" open the part in the file or string that opens its package"
      PART-REJECT
   THEN
   get-current data-base PKG-PRI-CELL + @ <> IF
      s" outside its private section"
      s" write `private` before `package`" PART-REJECT
   THEN
   CK-USE-ENGINE-DEPTH data-base USE-PKG-SAVE-CELL + @ <> IF
      s" under a using the package opened"
      s" close that using with `;using` before `package`" PART-REJECT
   THEN ;

\ NAME, or `A:NAME` in package A.
: PART-PATH ( str -- str ) {: s:str :}
   TOP-NAME$ {: p:str :}
   s CHECKER-COLON-SCAN drop 0 <> IF s PACKAGE-COLON-REJECT THEN
   p STR:LEN 0= IF s EXIT THEN
   p STR:LEN 1 + s STR:LEN + {: ku:n :}
   PATH-KEY-P PATH-KEY-CAP  ku CELL / 1 +  1 ARENA-ROWS-ENSURE
   p STR:DATA PATH-KEY p STR:LEN >span ARENA-COPY
   $3A PATH-KEY p STR:LEN + c!
   s STR:DATA PATH-KEY p STR:LEN 1 + + s STR:LEN >span ARENA-COPY
   PATH-KEY ku >str ;

: PUBLIC-SECTION ( -- )
   PKG-PUB-CELL NCOMP-DISPATCH:DECL-PUBLIC-OFF ENTER-SECTION ;

: PRIVATE-SECTION ( -- )
   PKG-PRI-CELL NCOMP-DISPATCH:DECL-PRIVATE-OFF ENTER-SECTION ;

\ The owner reads the section back from the current wordlist (AUTHORITY).
: GLOBAL-SECTION ( -- )
   BOOT:GLOBAL-WL data-base CUR-CELL + !  NCOMP-DISPATCH:DECL-PKG-RESYNC-OFF OWNER-RUN ;
;package
package CHECK

EXPORT CHECKER-OVERLAY:OPEN-USING

\ --- the package and using words ---------------------------------------------
EXPORT CHECKER-OVERLAY:CLOSE-USING

EXPORT CHECKER-OVERLAY:OPEN-PACKAGE

\ The path s, then the name as written t.
: CHECKER-PACKAGE ( str str -- ) {: s:str t:str :}
   s CTOR-OWNER-XT {: p:str ns:str owned:bool :}
   owned IF s t p ns CTOR-PKG-REJECT THEN
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF s OPEN-PACKAGE THEN
   s CHECKER-PACKAGE-COPY
   CHECKER-PACKAGE-PRIVATE CHECKER-PACKAGE-MODE ! ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-PACKAGE
' CHECKER-PACKAGE DECLARATIONS PACKAGE-OFF + xt!
;package
package CHECK

EXPORT CHECKER-OVERLAY:SECTION

: CHECKER-PUBLIC ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF PKG-PUB-CELL SECTION THEN
   CHECKER-PACKAGE-ACTIVE? IF CHECKER-PACKAGE-PUBLIC CHECKER-PACKAGE-MODE ! THEN ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-PUBLIC
' CHECKER-PUBLIC DECLARATIONS PUBLIC-OFF + xt!
;package
package CHECK

: CHECKER-PRIVATE ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF PKG-PRI-CELL SECTION THEN
   CHECKER-PACKAGE-ACTIVE? IF CHECKER-PACKAGE-PRIVATE CHECKER-PACKAGE-MODE ! THEN ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-PRIVATE
' CHECKER-PRIVATE DECLARATIONS PRIVATE-OFF + xt!
;package
package CHECK

EXPORT CHECKER-OVERLAY:GLOBAL-SECTION

: CHECKER-GLOBAL ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF GLOBAL-SECTION THEN
   CHECKER-PACKAGE-ACTIVE? IF CHECKER-PACKAGE-GLOBAL CHECKER-PACKAGE-MODE ! THEN ;

EXPORT CHECKER-OVERLAY:CLOSE-PACKAGE

: CHECKER-END-PACKAGE ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF CLOSE-PACKAGE THEN
   SYM-STR CHECKER-PACKAGE-NAME @ + CHECKER-PACKAGE-U @ >str CHECKER-COLON-SCAN {: ci:n :} drop
   ci 0 >= IF
      CHECKER-PACKAGE-PRIVATE CHECKER-PACKAGE-MODE !  ci CHECKER-PACKAGE-U ! EXIT
   THEN
   CHECKER-PACKAGE-NONE CHECKER-PACKAGE-MODE !
   0 CHECKER-PACKAGE-U ! ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-END-PACKAGE
' CHECKER-END-PACKAGE DECLARATIONS END-PACKAGE-OFF + xt!
;package
package CHECK

EXPORT CHECKER-OVERLAY:SCOPE-BYTES
EXPORT CHECKER-OVERLAY:SAVE-SCOPE
EXPORT CHECKER-USE:SOURCE-FLOOR
EXPORT CHECKER-OVERLAY:FILE-DONE
EXPORT CHECKER-OVERLAY:RESTORE-SCOPE

\ --- the verifier window --------------------------------------------------
\ A verification that starts inside another's window.
: NESTED-REJECT ( -- )
   s" E-VERIFY-WINDOW" REJECTION:OPEN
   s" a source verification started inside another one's window" REJECTION:EMIT-STR
   NULL-PTR 0 >str REJECTION:AT  s" started here" REJECTION:EMIT-STR
   REJECTION:HELP
   s" verify one source at a time: start the next after this one returns"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A source loaded inside an active verifier window inherits its caller's
\ package and imports. On a clean return it keeps no import it opened.
: CHECKER-VERIFY-FILE ( [ -- ] -- ) {: q :}
   SCOPE-BYTES map-anon 0= 0= IF drop SCOPE-BYTES s" a file scope" REJECTION:MAP-PASS THEN
   {: frame:^ :}
   frame SAVE-SCOPE
   CK-USE-ENGINE-DEPTH SOURCE-FLOOR !
   q catch {: rc:n :}
   rc 0= IF frame FILE-DONE ELSE frame RESTORE-SCOPE THEN
   frame SCOPE-BYTES munmap {: release:n :}
   rc 0= 0= IF rc throw THEN
   release 0= 0= IF s" checker: file scope release failed" EXIT-STATUS:SYSTEM die THEN ;

;package
package CHECKER-REG
EXPORT CHECK:CHECKER-VERIFY-FILE
' CHECKER-VERIFY-FILE DECLARATIONS CHECKER-OWNER-ABI:VERIFY-FILE-OFF + xt!
;package
package CHECK

\ --- storage declaration rejections ---------------------------------------------
1 constant STG-UNKNOWN-TYPE     \ the type names nothing the checker knows
2 constant STG-MALFORMED-TYPE   \ the type does not parse
global
3 constant STG-UNSTORABLE-TYPE  \ the type parses, and this definer cannot store it
private
4 constant STG-MALFORMED-NAME   \ the name has more than one inner ':'
19 constant STG-COLON-END       \ the name ends in ':'
global
6 constant STG-BAD-COUNT        \ the literal count is outside the definer's extent
7 constant STG-NO-COUNT         \ no token precedes the definer to be its count
private
8 constant STG-SCHEME-TYPE      \ the type parses and holds a scheme, which no storage holds
global
9 constant STG-COUNT-WORD       \ the count token names no word that leaves the count
private
10 constant STG-NO-TYPE         \ no token follows the name on its line to be its type
11 constant STG-NO-NAME         \ no token follows the definer on its line to be its name
12 constant STG-XT-TYPE         \ the type parses and names `xt`, which no storage holds
15 constant STG-WIDTH-TYPE      \ the type parses and holds a `width<t>` or `width-in<q,t>`, which no storage holds
16 constant STG-LINEAR-TYPE     \ the type parses and may hold a linear value, which no storage holds
17 constant STG-EFFECT-TYPE     \ the type parses and holds a definer's type, which no storage holds
18 constant STG-LAYOUT-TYPE     \ the type parses but a layout buffer cannot hold it: no nominal scalar, and no layout family whose members it lays out

\ The message names the declared word: the definer for STG-NO-NAME, the name
\ itself for STG-MALFORMED-NAME and STG-COLON-END.
: STGR-MESSAGE ( str n -- ) {: ns:str why:n :}
   why STG-NO-NAME = IF
      ns CODE-SPAN  s"  has no name on its line" REJECTION:EMIT-STR EXIT
   THEN
   why STG-NO-TYPE = IF
      ns CODE-SPAN  s"  has no type on its line" REJECTION:EMIT-STR EXIT
   THEN
   why STG-NO-COUNT = IF
      ns CODE-SPAN  s"  has no count before its definer" REJECTION:EMIT-STR EXIT
   THEN
   why STG-MALFORMED-NAME = IF
      s" the name " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  has more than one inner `:`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-COLON-END = IF
      s" the name " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  ends in `:`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-BAD-COUNT = IF
      s" the count of " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  is outside the buffer's extent" REJECTION:EMIT-STR EXIT
   THEN
   why STG-COUNT-WORD = IF
      s" the count of " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  names no `( -- n )` word" REJECTION:EMIT-STR EXIT
   THEN
   s" the type of " REJECTION:EMIT-STR  ns CODE-SPAN
   why STG-UNKNOWN-TYPE = IF s"  names no known type" REJECTION:EMIT-STR EXIT THEN
   why STG-MALFORMED-TYPE = IF s"  does not parse" REJECTION:EMIT-STR EXIT THEN
   why STG-SCHEME-TYPE = IF
      s"  holds a scheme, which no storage holds" REJECTION:EMIT-STR EXIT
   THEN
   why STG-XT-TYPE = IF
      s"  holds an `xt`, which no storage holds" REJECTION:EMIT-STR EXIT
   THEN
   why STG-WIDTH-TYPE = IF
      s"  holds a `width<t>` or `width-in<q,t>`, which no storage holds" REJECTION:EMIT-STR EXIT
   THEN
   why STG-LINEAR-TYPE = IF
      s"  may hold a linear value, which no storage holds" REJECTION:EMIT-STR EXIT
   THEN
   why STG-EFFECT-TYPE = IF
      s"  holds a definer's type, which no storage holds" REJECTION:EMIT-STR EXIT
   THEN
   why STG-LAYOUT-TYPE = IF
      s"  is no type a layout buffer can lay out" REJECTION:EMIT-STR EXIT
   THEN
   s"  is one its definer cannot store" REJECTION:EMIT-STR ;

: STGR-REASON$ ( n -- str ) {: why:n :}
   why STG-UNKNOWN-TYPE = IF s" unknown type" EXIT THEN
   why STG-UNSTORABLE-TYPE = IF s" type this definer cannot store" EXIT THEN
   why STG-SCHEME-TYPE = IF s" scheme in a stored type" EXIT THEN
   why STG-XT-TYPE = IF s" xt in a stored type" EXIT THEN
   why STG-WIDTH-TYPE = IF s" width in a stored type" EXIT THEN
   why STG-LINEAR-TYPE = IF s" stored type may hold a linear value" EXIT THEN
   why STG-LAYOUT-TYPE = IF s" type a layout buffer cannot lay out" EXIT THEN
   why STG-EFFECT-TYPE = IF EFFECT-TYPE-FAM @ UNSTORED-REASON drop drop EXIT THEN
   why STG-MALFORMED-NAME = IF s" more than one ':' in name" EXIT THEN
   why STG-COLON-END = IF s" name ends in ':'" EXIT THEN
   why STG-BAD-COUNT = IF s" count outside the buffer's extent" EXIT THEN
   why STG-COUNT-WORD = IF s" count resolves to no ( -- n ) word" EXIT THEN
   why STG-NO-TYPE = IF s" no type follows this name on its line" EXIT THEN
   why STG-NO-NAME = IF s" no name follows this definer on its line" EXIT THEN
   s" no count precedes this declaration" ;

\ Whether s, a name less its final `:`, is nonempty and has the colons
\ CHECKER-LBUF-NAME-OK? takes; its other rules still judge the name.
: STG-DROPPED-OK? ( str -- bool ) {: s:str :}
   s STR:LEN 0= IF RES-FALSE EXIT THEN
   s STR:DATA s STR:LEN + 1 - c@ 58 = IF RES-FALSE EXIT THEN
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   ci 0=  cn 2 <  or ;

: STGR-HELP ( str str n -- ) {: ns:str ts:str why:n :}
   why STG-NO-NAME = IF
      s" write the storage's name after " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  on the same line" REJECTION:EMIT-STR EXIT
   THEN
   why STG-NO-TYPE = IF
      s" write the type of " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  after it on the same line" REJECTION:EMIT-STR EXIT
   THEN
   why STG-NO-COUNT = IF
      s" put a positive count before the definer of " REJECTION:EMIT-STR
      ns CODE-SPAN
      s" : a literal, a constant or an expression" REJECTION:EMIT-STR EXIT
   THEN
   why STG-MALFORMED-NAME = IF
      s" rename " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  with at most one inner `:`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-COLON-END = IF
      ns STR:LEN 1 = IF s" write a name in place of `:`" REJECTION:EMIT-STR EXIT THEN
      ns CHECKER-COLON-SCAN drop 1 > IF
         ns STR:DATA ns STR:LEN 1 - >str STG-DROPPED-OK? IF
            s" drop the final `:`" REJECTION:EMIT-STR EXIT
         THEN
         s" rename " REJECTION:EMIT-STR  ns CODE-SPAN
         s"  with at most one inner `:` and none at its end"
         REJECTION:EMIT-STR EXIT
      THEN
      s" write the word after " REJECTION:EMIT-STR  ns CODE-SPAN
      s" , as in `pkg:name`, or drop the `:`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-BAD-COUNT = IF
      s" replace " REJECTION:EMIT-STR  ts CODE-SPAN
      s"  with a positive count whose elements fit in memory" REJECTION:EMIT-STR EXIT
   THEN
   why STG-COUNT-WORD = IF
      s" replace " REJECTION:EMIT-STR  ts CODE-SPAN
      s"  with a literal, a constant or a `( -- n )` word" REJECTION:EMIT-STR EXIT
   THEN
   why STG-UNKNOWN-TYPE = IF
      s" declare the type " REJECTION:EMIT-STR  ts CODE-SPAN
      s"  before " REJECTION:EMIT-STR  ns CODE-SPAN
      s" , or correct its name" REJECTION:EMIT-STR EXIT
   THEN
   why STG-MALFORMED-TYPE = IF
      s" write one whole type after " REJECTION:EMIT-STR  ns CODE-SPAN
      s" , such as `n`, `^t` or `[ n -- n ]`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-SCHEME-TYPE = IF
      s" declare " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  with a closed type; a scheme is only a callback's input" REJECTION:EMIT-STR EXIT
   THEN
   why STG-XT-TYPE = IF
      s" declare " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  with a quotation type such as `[ n -- n ]` in place of `xt`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-WIDTH-TYPE = IF
      s" declare " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  as `n` and store the width's bytes, read with `width>n` or `width-in>n`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-LINEAR-TYPE = IF
      s" keep a linear value on the stack, not in " REJECTION:EMIT-STR  ns CODE-SPAN
      s" ; name a callable over one with `defer`" REJECTION:EMIT-STR EXIT
   THEN
   why STG-EFFECT-TYPE = IF
      EFFECT-TYPE-FAM @ UNSTORED-REASON drop nip REJECTION:EMIT-STR EXIT
   THEN
   why STG-LAYOUT-TYPE = IF
      s" give " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  a declared family: a NEWTYPE or DEFTYPE with no arguments, or a non-empty"
      REJECTION:EMIT-STR
      s"  ENUM, SUMTYPE or STRUCTURE holding no view, region or linear value"
      REJECTION:EMIT-STR EXIT
   THEN
   s" declare " REJECTION:EMIT-STR  ns CODE-SPAN
   s"  with a closed, copyable type its definer stores, such as `n`" REJECTION:EMIT-STR ;

: STGR-END ( -- )
   MULTI-ERR? IF REJECTION:KEEP EXIT THEN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The declared name, the rejected token and the STG- reason.
: CHECKER-STORAGE-REJECT ( str str n -- )
   {: ns:str ts:str why:n :}
   s" E-BAD-STORAGE" REJECTION:OPEN  ns why STGR-MESSAGE
   ts REJECTION:AT  why STGR-REASON$ REJECTION:EMIT-STR
   REJECTION:HELP  ns ts why STGR-HELP
   STGR-END ;

\ Family tail ts in the type of ns is public in more than one used
\ package.
: STGR-AMBIG ( str str -- ) {: ns:str ts:str :}
   s" E-USING-AMBIGUOUS" REJECTION:OPEN
   s" the type of " REJECTION:EMIT-STR  ns CODE-SPAN
   s"  names type family " REJECTION:EMIT-STR  ts CODE-SPAN
   s" , which is public in more than one used package" REJECTION:EMIT-STR
   ts REJECTION:AT  s" ambiguous here" REJECTION:EMIT-STR
   ts SGBAD-AMBIG-HELP
   STGR-END ;

\ Type ts of ns does not parse: SGBAD holds the fault's kind and the
\ token the parse stopped on, none where the type ended early.
: STGR-MALFORMED ( str str -- ) {: ns:str ts:str :}
   s" E-BAD-STORAGE" REJECTION:OPEN  ns STG-MALFORMED-TYPE STGR-MESSAGE
   ts ts SGBAD-TOKEN REJECTION:AT
   s" the type does not parse here" SGBAD-LABEL$ REJECTION:EMIT-STR
   REJECTION:HELP  ns ts STG-MALFORMED-TYPE STGR-HELP
   STGR-END ;

\ A count the definer took at run time has no token of its own: the record
\ states its value v and stands at the name, which the definer read.
: CHECKER-STORAGE-COUNT-REJECT ( str n -- ) {: ns:str v:n :}
   s" E-BAD-STORAGE" REJECTION:OPEN
   s" the count of " REJECTION:EMIT-STR  ns CODE-SPAN
   s"  is " REJECTION:EMIT-STR  v REJECTION:EMIT-N
   s" , outside the buffer's extent" REJECTION:EMIT-STR
   ns REJECTION:AT  STG-BAD-COUNT STGR-REASON$ REJECTION:EMIT-STR
   REJECTION:HELP  s" give " REJECTION:EMIT-STR  ns CODE-SPAN
   s"  a positive count whose elements fit in memory" REJECTION:EMIT-STR
   STGR-END ;

\ A definer with no name on its line declares no word, so it is rejected at its
\ own token, which stands in for the word.
: CHECKER-STORAGE-NAME-REJECT ( str -- ) {: ds:str :}
   ds ds STG-NO-NAME CHECKER-STORAGE-REJECT ;

\ A published storage name has at most one inner ':' and does not end in one.
: CHECKER-LBUF-NAME-OK? ( str -- bool ) {: s:str :}
   s s DEF-NAME-REJECT? IF STGR-END RES-FALSE EXIT THEN
   s STR:LEN 0 > IF s STR:DATA s STR:LEN + 1 - c@ 58 = IF
      s s STG-COLON-END CHECKER-STORAGE-REJECT RES-FALSE EXIT
   THEN THEN
   s CHECKER-QUALIFIED? drop
   CHECKER-QBAD-TOK @ 0 <> IF
      s s STG-MALFORMED-NAME CHECKER-STORAGE-REJECT RES-FALSE EXIT
   THEN
   s CTOR-EXTEND?-XT IF s CTOR-EXTEND-REJECT THEN
   RES-TRUE ;

\ The storage registrars below record a definer's accessor for the source
\ pre-pass, their one caller, which runs them inside its window.

: CHECKER-GLOBAL-SYM ( str -- n ) {: s:str :}
   s" " SYM-GLOBAL s SYM-INTERN ;

: CHECKER-GLOBAL-SYM? ( str -- n ) {: s:str :}
   s" " SYM-GLOBAL s SYM-FIND IF EXIT THEN drop 0 ;

: CHECKER-PUBLIC-SYM ( str str -- n ) {: pkg:str s:str :}
   pkg SYM-PUBLIC s SYM-INTERN ;

: CHECKER-PUBLIC-SYM? ( str str -- n ) {: pkg:str s:str :}
   pkg SYM-PUBLIC s SYM-FIND IF EXIT THEN drop 0 ;

: CHECKER-PKG-SYM ( str n str -- n ) {: pkg:str vis:n s:str :}
   pkg vis s SYM-INTERN ;

: CHECKER-PKG-SYM? ( str n str -- n ) {: pkg:str vis:n s:str :}
   pkg vis s SYM-FIND IF EXIT THEN drop 0 ;

: CHECKER-RECORD-SYM ( str -- n ) {: s:str :}
   s CHECKER-QUALIFIED? IF CHECKER-QPKG$ CHECKER-QTAIL$ CHECKER-PUBLIC-SYM EXIT THEN
   CHECKER-QBAD-TOK @ IF 0 EXIT THEN
   CHECKER-PKG-CONTEXT {: pkg:str vis:n :}
   vis CHECKER-PACKAGE-NONE <>  vis CHECKER-PACKAGE-GLOBAL <>  and IF
      pkg vis s CHECKER-PKG-SYM EXIT
   THEN
   s CHECKER-GLOBAL-SYM ;

: CHECKER-RECORD-SYM? ( str -- n ) {: s:str :}
   s CHECKER-QUALIFIED? IF CHECKER-QPKG$ CHECKER-QTAIL$ CHECKER-PUBLIC-SYM? EXIT THEN
   CHECKER-QBAD-TOK @ IF 0 EXIT THEN
   CHECKER-PKG-CONTEXT {: pkg:str vis:n :}
   vis CHECKER-PACKAGE-NONE <>  vis CHECKER-PACKAGE-GLOBAL <>  and IF
      pkg vis s CHECKER-PKG-SYM? EXIT
   THEN
   s CHECKER-GLOBAL-SYM? ;

\ The spans are the symbol pool's, borrowed until the next intern can grow it.
: CHECKER-SYM-IDENTITY ( n -- str str n )
   {: sym:n :}
   sym SYM-PKG$ sym SYM-NAME$ sym SYM-ROW SYM.VIS @ ;

\ A tombstone means the name is being defined afresh.
: OWN-RECORD ( str -- n ) {: s:str :}
   s CHECKER-RECORD-SYM? dup 0= IF EXIT THEN
   USIG-NEWEST dup 0= IF EXIT THEN
   dup 1 - E-PTR ER.ACTIVE @ {: off1:n state:n :}
   state EFF-DELETED = IF 0 EXIT THEN
   off1 ;

SCRATCH{
variable CK-CLOSED-SYM     \ the symbol of the definition recorded last
variable CK-CLOSED-IX      \ `ndict@` when it was recorded
variable CK-CLOSED-OFF     \ its record, offset+1 (USIG-NEWEST)
variable CK-CLOSED-OPEN    \ its record is unpublished: RECORD-PUBLISHED-LOCAL links it once
}SCRATCH
: CK-CLOSED-OFF@ ( -- n ) CK-CLOSED-OFF @ ;
\ A build's checker starts with no definition recorded.
CK-CLOSED-SYM 0 CELL-ROW+
CK-CLOSED-IX 0 CELL-ROW+
CK-CLOSED-OFF 0 CELL-ROW+
CK-CLOSED-OPEN 0 CELL-ROW+
private

\ The outermost open candidate scope's floor, set when CHK-CAND turns on and
\ read only while it is on: the record end and `ndict@` when the scope opened.
SCRATCH{
variable CK-PEND-FLOOR
variable CK-PEND-IX
}SCRATCH

: CK-LIVE-PEND? ( -- bool )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE =
   CHK-CAND @ 0 = and
   data-base PEND-CELL + @ 0 <> and ;

\ Only the compile hook's check and TRUST-DECL's run while a definition is
\ pending. A check run by hand or a replay publishes nothing.
: CK-CLOSE! ( n -- ) {: sym:n :}
   CK-LIVE-PEND? 0= IF EXIT THEN
   sym USIG-NEWEST {: off:n :}
   off 1 - E-PTR ER.ACTIVE @ EFF-RECOVERY = IF
      0 CK-CLOSED-SYM ! EXIT
   THEN
   sym CK-CLOSED-SYM !  ndict@ CK-CLOSED-IX !  off CK-CLOSED-OFF !  -1 CK-CLOSED-OPEN ! ;

\ A live check that certifies nothing ends the window: the definition recorded
\ last is no longer the one being compiled.
: CK-CLOSE-CLEAR ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF EXIT THEN
   CHK-CAND @ 0 <> IF EXIT THEN
   0 CK-CLOSED-SYM !  0 CK-CLOSED-OPEN ! ;

: CK-PEND-SYM ( n n n -- n ) {: sym:n ix:n off:n :}
   sym 0= IF 0 EXIT THEN
   ndict@ ix <> IF 0 EXIT THEN
   sym USIG-NEWEST off <> IF 0 EXIT THEN
   sym ;

\ The deletion `undefine` records is no row: the name then binds what the
\ engine's lookup finds, as a compile after the undefine would.
: CK-SCOPE-PENDING? ( n -- bool ) {: sym:n :}
   CHK-CAND @ 0= IF RES-FALSE EXIT THEN
   sym USIG-NEWEST {: off1:n :}
   off1 CK-PEND-FLOOR @ >  ndict@ CK-PEND-IX @ =  and 0= IF RES-FALSE EXIT THEN
   off1 1 - E-PTR ER.ACTIVE @ EFF-DELETED <> ;

: CK-PENDING-SYM ( str -- n ) {: s:str :}
   CK-CLOSED-SYM @ CK-CLOSED-IX @ CK-CLOSED-OFF @ CK-PEND-SYM {: last:n :}
   last 0=  CHK-CAND @ 0=  and IF 0 EXIT THEN
   s CHECKER-RECORD-SYM? {: sym:n :}
   sym 0= IF 0 EXIT THEN
   sym last = IF sym EXIT THEN
   sym CK-SCOPE-PENDING? IF sym EXIT THEN
   0 ;

\ The engine's USE-WIDS and this checker's name mirror share one index.
: CK-USED-INDEX ( n -- n ) {: wid:n :}
   CK-USE-SCAN-N 0 ?DO
      data-base USE-WIDS-OFF + i cells + @ wid = IF i UNLOOP EXIT THEN
   LOOP
   -1 ;

: CK-USED-SYM@ ( str n -- n ) {: s:str ix:n :}
   ix 0 < IF 0 EXIT THEN
   ix CK-USE-SLOT ix CK-USE-LEN@ >str SYM-PUBLIC s SYM-FIND IF EXIT THEN drop 0 ;

\ The packages a using rejection names: every package the lookup met, not only the
\ two scope-find reports.
: CK-USED-MARK ( str -- ) {: s:str :}
   0 CK-USED-MASK !
   CK-USE-SCAN-N 0 ?DO
      s data-base USE-WIDS-OFF + i cells + @ CHECKER-RESOLVE:WL-PROBE NULL-PTR <>
      s i CK-USED-SYM@ SYM-BEYOND? 0=  and IF
         1 i lshift CK-USED-MASK @ or CK-USED-MASK !
      THEN
   LOOP ;

;package
package CHECKER-RESOLVE
\ The package a part's path `A:B` names first: A, whose words a part binds
\ bare where the engine finds them in the enclosing package's wordlists.
: TOP$ ( str -- str ) {: s:str :}
   s STR:DATA  s CHECKER-COLON-SCAN nip >str ;
;package
package CHECK

EXPORT CHECKER-RESOLVE:TOP$

: CK-REC-BIND ( str ^n -- n ) {: s:str rec:^ :}
   rec CK-REC-WID {: wid:n :}
   s CHECKER-QUALIFIED? IF
      \ NAME:tail with NAME open reaches the global tail
      wid WL:GLOBAL? IF CHECKER-QTAIL$ CHECKER-GLOBAL-SYM? EXIT THEN
      CHECKER-QPKG$ CHECKER-QTAIL$ CHECKER-PUBLIC-SYM? EXIT
   THEN
   PKG-LIVE-XT drop {: pkg:str :}
   wid WL:GLOBAL? IF s CHECKER-GLOBAL-SYM? EXIT THEN
   wid data-base PKG-PRI-CELL + @ = IF pkg SYM-PRIVATE s CHECKER-PKG-SYM? EXIT THEN
   wid data-base PKG-PUB-CELL + @ = IF pkg SYM-PUBLIC s CHECKER-PKG-SYM? EXIT THEN
   wid data-base ENCLOSING:PRI + @ = IF pkg TOP$ SYM-PRIVATE s CHECKER-PKG-SYM? EXIT THEN
   wid data-base ENCLOSING:PUB + @ = IF pkg TOP$ SYM-PUBLIC s CHECKER-PKG-SYM? EXIT THEN
   s wid CK-USED-INDEX CK-USED-SYM@ ;

\ A keyword's axiom: the global symbol of a bare name the engine holds no record
\ for. Those live below the user region USIG-NEWEST indexes.
: CK-AXIOM-SYM ( str -- n ) {: s:str :}
   s CHECKER-GLOBAL-SYM? {: sym:n :}
   sym 0= IF 0 EXIT THEN
   sym USIG-NEWEST 0 <> IF 0 EXIT THEN
   sym ;

: USED-BEYOND? ( str ^n -- bool ) {: s:str rec:^ :}
   s rec CK-REC-WID CK-USED-INDEX CK-USED-SYM@ SYM-BEYOND? ;

EXPORT CHECKER-OVERLAY:HIDE
EXPORT CHECKER-RESOLVE:bare-scope-find

: HIDE-BEYOND? ( ^n ^n ^n str -- bool )
   {: rec:^ used:^ used2:^ s:str :}
   rec 0= 0= IF
      s rec CK-REC-BIND SYM-BEYOND? IF rec HIDE RES-TRUE EXIT THEN
   THEN
   used 0= 0= IF
      s used USED-BEYOND? IF used HIDE RES-TRUE EXIT THEN
   THEN
   used2 0= 0= IF
      s used2 USED-BEYOND? IF used2 HIDE RES-TRUE EXIT THEN
   THEN
   RES-FALSE ;

: HIDE-FIND ( str -- ^n ^n ^n n ) {: s:str :}
   s bare-scope-find
   BEGIN 2over 2over drop s HIDE-BEYOND? WHILE
      2drop 2drop  s bare-scope-find
   REPEAT ;

EXPORT CHECKER-OVERLAY:UNHIDE

: HORIZON-FIND ( str -- ^n ^n ^n n )
   BIND-HORIZON @ 0= IF bare-scope-find EXIT THEN
   [: HIDE-FIND ;] [: UNHIDE ;] finally ;

SCRATCH{
PTR-VARIABLE BIND-REC
}SCRATCH
variable BIND-PEND-IX
variable BIND-PEND-OFF
variable BIND-SEEDED
1 constant BIND-SCOPE-SEEDED

variable BODY-WALK      \ a definition body's walk runs (CHECK-SCAN)

: RECOVERY-USED-BIND ( str -- n ) {: s:str :}
   CK-USE-SCAN-N 0 ?DO
      s i CK-USED-SYM@ RECOVERY-LIVE {: sym:n :}
      sym 0 <> IF sym UNLOOP EXIT THEN
   LOOP 0 ;

0 constant RB-PRIVATE         1 constant RB-PUBLIC
2 constant RB-ENCLOSING-PRIVATE   3 constant RB-ENCLOSING-PUBLIC
4 constant RB-GLOBAL          5 constant RB-USED            6 constant RB-NONE

: RECOVERY-RANK ( ^n -- n ) {: rec:^ :}
   rec 0= IF RB-NONE EXIT THEN
   rec CK-REC-WID {: wid:n :}
   wid WL:GLOBAL? IF RB-GLOBAL EXIT THEN
   wid data-base PKG-PRI-CELL + @ = IF RB-PRIVATE EXIT THEN
   wid data-base PKG-PUB-CELL + @ = IF RB-PUBLIC EXIT THEN
   wid data-base ENCLOSING:PRI + @ = IF RB-ENCLOSING-PRIVATE EXIT THEN
   wid data-base ENCLOSING:PUB + @ = IF RB-ENCLOSING-PUBLIC EXIT THEN
   RB-USED ;

: RECOVERY-QUALIFIED ( ^n -- n ) {: rec:^ :}
   CHECKER-QPKG$ CHECKER-QTAIL$ CHECKER-PUBLIC-SYM? RECOVERY-LIVE
   dup 0 <> IF EXIT THEN drop
   rec 0= 0= IF 0 EXIT THEN
   CHECKER-PKG-CONTEXT {: pkg:str mode:n :}
   mode CHECKER-PACKAGE-NONE = IF 0 EXIT THEN
   CHECKER-QPKG$ pkg STR:=CI 0= IF 0 EXIT THEN
   CHECKER-QTAIL$ CHECKER-GLOBAL-SYM? RECOVERY-LIVE ;

: RECOVERY-BIND ( str ^n -- n ) {: s:str rec:^ :}
   s CHECKER-QUALIFIED? IF rec RECOVERY-QUALIFIED EXIT THEN
   rec RECOVERY-RANK {: rank:n :}
   CHECKER-PKG-CONTEXT {: pkg:str mode:n :}
   mode CHECKER-PACKAGE-NONE <> IF
      rank RB-PRIVATE > IF
         pkg SYM-PRIVATE s CHECKER-PKG-SYM? RECOVERY-LIVE
         dup 0 <> IF EXIT THEN drop
      THEN
      rank RB-PUBLIC > IF
         pkg SYM-PUBLIC s CHECKER-PKG-SYM? RECOVERY-LIVE
         dup 0 <> IF EXIT THEN drop
      THEN
      data-base ENCLOSING:PUB + @ 0 <> IF
         rank RB-ENCLOSING-PRIVATE > IF
            pkg TOP$ SYM-PRIVATE s CHECKER-PKG-SYM? RECOVERY-LIVE
            dup 0 <> IF EXIT THEN drop
         THEN
         rank RB-ENCLOSING-PUBLIC > IF
            pkg TOP$ SYM-PUBLIC s CHECKER-PKG-SYM? RECOVERY-LIVE
            dup 0 <> IF EXIT THEN drop
         THEN
      THEN
   THEN
   rank RB-GLOBAL > IF
      s CHECKER-GLOBAL-SYM? RECOVERY-LIVE dup 0 <> IF EXIT THEN drop
   THEN
   rank RB-NONE = IF s RECOVERY-USED-BIND EXIT THEN
   0 ;

\ Reads a bound record's facts text into the stores the first time a lookup binds
\ it (CHECK:READ-BOUND, which needs words defined below).
defer FACTS-READ-XT ( ^n -- nominal )
: FACTS-READ-DEFAULT ( -- ) [: drop ;] is FACTS-READ-XT ;
FACTS-READ-DEFAULT

;package
package CHECKER-RESOLVE
EXPORT CHECK:CK-REC-WID
\ Whether scope-find's record REC is only the used publics' record USED: the
\ open and the enclosing package's public wordlists, searched first, do not
\ hold it.
: USED-ONLY? ( ^n ^n -- bool ) {: rec:^ used:^ :}
   rec used <> IF RES-FALSE EXIT THEN
   rec NULL-PTR = IF RES-FALSE EXIT THEN
   rec CK-REC-WID {: wl:n :}
   wl data-base PKG-PUB-CELL + @ = IF RES-FALSE EXIT THEN
   wl data-base ENCLOSING:PUB + @ = IF RES-FALSE EXIT THEN
   RES-TRUE ;
;package
package CHECK

EXPORT CHECKER-RESOLVE:USED-ONLY?

: LIVE-BIND ( str -- n n ) {: w:str :}
   NULL-PTR BIND-REC !  0 BIND-PEND-IX !  0 BIND-PEND-OFF !
   0 BIND-SEEDED !
   w CHECKER-QUALIFIED? 0= IF
      CHECKER-QBAD-TOK @ IF 0 0 EXIT THEN
      AUTHORITY 0= TOP-STEP @ 0= and IF drop drop 0 EXIT-STATUS:REJECTED EXIT THEN
      drop drop
   THEN
   w CK-PENDING-SYM {: pending:n :}
   pending 0 <> IF
      ndict@ BIND-PEND-IX !  pending USIG-NEWEST BIND-PEND-OFF !
      \ The checker may still call this declaration pending after the engine
      \ has published its record. A later name query could bind another.
      w HORIZON-FIND {: held:^ used:^ used2:^ flags:n :}
      held 0= 0= flags SCOPE-FIND-AMBIGUOUS and 0= and IF
         held CK-REC-WID WL:GLOBAL? 0= used 0= or IF held BIND-REC ! THEN
      THEN
      pending 0 EXIT
   THEN
   w HORIZON-FIND {: rec:^ used:^ used2:^ flags:n :}
   flags BIND-SCOPE-SEEDED and BIND-SEEDED !
   MULTI-ERR? BODY-WALK @ WRITE-WINDOW @ or 0 <> and IF
      w rec RECOVERY-BIND {: rsym:n :}
      rsym 0 <> IF rsym 0 EXIT THEN
   THEN
   rec used USED-ONLY? IF -1 WALK-USED ! THEN
   flags SCOPE-FIND-AMBIGUOUS and 0 <> {: two:bool :}
   rec 0= IF
      two IF -1 USING-UNBOUND !  w CK-USED-MARK  0 E-USING-AMBIGUOUS EXIT THEN
      w CHECKER-QUALIFIED? IF 0 0 EXIT THEN
      w CK-AXIOM-SYM 0 EXIT
   THEN
   rec FACTS-READ-XT
   w rec CK-REC-BIND {: sym:n :}
   rec BIND-REC !
   rec CK-REC-WID WL:GLOBAL? IF                       \ a used public exporting the bound global's tail
      two IF w CK-USED-MARK  0 E-USING-AMBIGUOUS EXIT THEN
      used 0= 0= IF
         w CK-USED-MARK
         used CK-REC-WID CK-USED-INDEX {: ix:n :}
         0  ix CK-SHADOW-CAPTURE  EXIT
      THEN
   THEN
   -1 WALK-REC !
   sym 0 ;

\ s is both a global word and a public of used package p. Writes the
\ record through its help and leaves it open: the caller ends it.
: USING-SHADOW-REJECT ( str str -- )
   {: s:str p:str :}
   p PACKAGE-NAME$ {: ps:str :}
   p USED-QUAL {: q:str reach:bool :}
   s" E-USING-SHADOW-GLOBAL" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` is both a global word and a public of used package `"
   REJECTION:EMIT-STR
   ps REJECTION:EMIT-STR  96 REJECTION:EMIT1
   s REJECTION:AT  s" ambiguous here" REJECTION:EMIT-STR
   s" global" REJECTION:NOTE  s REJECTION:EMIT-STR
   s" package" REJECTION:NOTE  ps s EMIT-QUALIFIED
   REJECTION:HELP
   reach 0= IF
      s" rename one of the two: the global word has no qualified form, "
      REJECTION:EMIT-STR
      s" and the part `" REJECTION:EMIT-STR  q PART-ROW CK-REC-NAME$ REJECTION:EMIT-STR
      s" ` hides package `" REJECTION:EMIT-STR  q REJECTION:EMIT-STR
      s" ` here" REJECTION:EMIT-STR  EXIT
   THEN
   s" write `" REJECTION:EMIT-STR  q s EMIT-QUALIFIED
   s" ` to call the package's word, or rename one of the two: "
   REJECTION:EMIT-STR
   s" the global word has no qualified form" REJECTION:EMIT-STR ;

\ The bare token s is public in each package whose using slot is set in
\ mask. Writes the record through its help and leaves it open: the caller ends
\ it.
: USING-AMBIGUOUS-REJECT ( str n -- ) {: s:str mask:n :}
   s" E-USING-AMBIGUOUS" REJECTION:OPEN
   96 REJECTION:EMIT1  s REJECTION:EMIT-STR
   s" ` is public in more than one used package" REJECTION:EMIT-STR
   s REJECTION:AT  s" ambiguous here" REJECTION:EMIT-STR
   s" word" s mask UPKG-HELP ;

;package
package CHECKER-RESOLVE
EXPORT CHECK:USING-UNBOUND
EXPORT CHECK:WALK-REC
EXPORT CHECK:WALK-USED
EXPORT CHECK:LIVE-BIND
: WALK ( str -- n n )
   0 USING-UNBOUND !  0 WALK-REC !  0 WALK-USED !
   LIVE-BIND ;

EXPORT CHECK:USING-HOLD
EXPORT CHECK:CUSING
EXPORT CHECK:USH-TOK-A
EXPORT CHECK:USH-TOK-U
EXPORT CHECK:CREJECT!
EXPORT CHECK:CRTGT
EXPORT CHECK:FAILSET
EXPORT CHECK:CK-USED-MASK
EXPORT CHECK:SYM-STR
EXPORT CHECK:USH-PKG-A
EXPORT CHECK:USH-PKG-U
EXPORT CHECK:USING-SHADOW-REJECT
EXPORT CHECK:USING-AMBIGUOUS-REJECT
EXPORT CHECK:OK
\ Inside a body token's walk (USING-HOLD) a using rejection renders nothing and
\ throws nothing: the scan's end raises it if the definition is rejected for it.
: RAISE ( str n -- )
   {: s:str why:n :}
   why EXIT-STATUS:REJECTED = IF CHECKER-PKG-CONTEXT-REJECT THEN
   USING-HOLD @ IF
      CUSING @ 0 <> IF EXIT THEN
      s STR:DATA USH-TOK-A !  s STR:LEN USH-TOK-U !
      why E-USING-SHADOW-GLOBAL = IF RF-USHADOW ELSE RF-UAMBIG THEN CUSING !
      CRTGT @ 0 <>  USING-UNBOUND @ 0 <>  or IF CUSING @ CREJECT! THEN
      0 OK !  -1 FAILSET !
      EXIT
   THEN
   why E-USING-SHADOW-GLOBAL = IF
      s SYM-STR USH-PKG-A @ + USH-PKG-U @ >str USING-SHADOW-REJECT
      EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   why E-USING-AMBIGUOUS = IF
      s CK-USED-MASK @ USING-AMBIGUOUS-REJECT
      EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   s" checker: CHECKER-RESOLVE:RAISE got a code LIVE-BIND never answers" EXIT-STATUS:INTERNAL die ;

\ The scope question for a caller that defines nothing: would resolving NAME be
\ rejected? It raises and renders nothing.
: REJECTS? ( str -- bool )
   WALK nip 0 <> ;
;package
package CHECK

\ The using rejection the selector took: its token and what the walk captured for
\ it, kept from the later lookups and rejections that move them.
SCRATCH{
PTR-VARIABLE UHELD-TOK-A   variable UHELD-TOK-U
variable UHELD-PKG-A   variable UHELD-PKG-U
variable UHELD-MASK
}SCRATCH

: USING-SAVE ( -- )
   USH-TOK-A @ UHELD-TOK-A !  USH-TOK-U @ UHELD-TOK-U !
   USH-PKG-A @ UHELD-PKG-A !  USH-PKG-U @ UHELD-PKG-U !
   CK-USED-MASK @ UHELD-MASK ! ;

EXPORT CHECKER-RESOLVE:RAISE

: USING-RAISE ( -- )
   REJECTION @ USING-KIND? 0= IF EXIT THEN
   UHELD-PKG-A @ USH-PKG-A !  UHELD-PKG-U @ USH-PKG-U !
   UHELD-MASK @ CK-USED-MASK !
   UHELD-TOK-A @ UHELD-TOK-U @ >str
   REJECTION @ RF-USHADOW = IF E-USING-SHADOW-GLOBAL ELSE E-USING-AMBIGUOUS THEN
   RAISE ;

EXPORT CHECKER-RESOLVE:WALK

\ `t` is the token to resolve, `s` its spelling for a rejection to name.
: CHECKER-BIND-WHY ( str str -- n n )
   {: t:str s:str :}
   t WALK {: sym:n why:n :}
   why 0 <> IF s why RAISE THEN
   sym why ;

: CHECKER-BIND ( str str -- n )
   CHECKER-BIND-WHY drop ;

: CHECKER-FIND-ACTIVE-SYM ( str -- n )
   {: s:str :}
   s s CHECKER-BIND ;

: CHECKER-TRUSTED-TICK? ( str -- bool )
   CHECKER-FIND-ACTIVE-SYM PRIM-TRUSTED-SYM? ;

;package
package CHECKER-REG
EXPORT CHECK:CHECKER-TRUSTED-TICK?
' CHECKER-TRUSTED-TICK? DECLARATIONS CHECKER-OWNER-ABI:TRUSTED-TICK-OFF + xt!
;package
package CHECK

\ The two used-scope rejections belong to the definition being checked. Anything
\ else the walk throws propagates, so the pre-pass reports it.
: FQSYM-DEFERRED? ( n -- bool ) {: code:n :}
   code E-USING-SHADOW-GLOBAL =  code E-USING-AMBIGUOUS =  or ;

\ The symbol the walk binds, 0 when it binds nothing, and true when it deferred
\ one of those two rejections: a name the load rejects, not one it lacks.
: CHECKER-QUIET-WALK ( str -- n bool )
   {: s:str :}
   s WALK {: sym:n why:n :}
   why 0= IF sym RES-FALSE EXIT THEN
   why FQSYM-DEFERRED? 0= IF s why RAISE THEN
   0 RES-TRUE ;

: CHECKER-FIND-QUIET-SYM ( str -- n )
   CHECKER-QUIET-WALK drop ;

\ ---- words a rendering statement may have defined ----------------------------
: UNSEEN-MARK$ ( -- str ) s" unseen products" ;
: TYPE-MARK$ ( -- str ) s" unresolved nominal types" ;
: RENDER-TYPE-MARK$ ( -- str ) s" rendered nominal types" ;

: CHECKER-UNSEEN-MARK ( -- ) UNSEEN-MARK$ CHECKER-RECORD-SYM drop ;

: CHECKER-UNSEEN-MARK-IN ( str n -- ) {: pkg:str vis:n :}
   pkg vis UNSEEN-MARK$ CHECKER-PKG-SYM drop ;

\ `unseen NAME` marks the one word NAME the run may define, and `unresolved
\ nominal type NAME` the one type.
PTR-VARIABLE MARK-NAME-P        \ the mark, grown on demand
SCRATCH-VARIABLE MARK-NAME-CAP  \ MARK-NAME-P's room, in bytes

\ PREFIX then NAME, valid until the next call.
: MARK-NAME$ ( str str -- str ) {: ps:str s:str :}
   MARK-NAME-P MARK-NAME-CAP ps STR:LEN s STR:LEN + ARENA-BYTES-ENSURE
   MARK-NAME-P @ {: buf:^ :}
   ps STR:DATA buf ps STR:LEN >span ARENA-COPY
   s STR:DATA buf ps STR:LEN + s STR:LEN >span ARENA-COPY
   buf ps STR:LEN s STR:LEN + >str ;

: UNSEEN-NAME$ ( str -- str ) s" unseen " swap MARK-NAME$ ;
: TYPE-MARK-NAME$ ( str -- str ) s" unresolved nominal type " swap MARK-NAME$ ;

\ Marks NAME in the wordlist a definition of it would land in.
: CHECKER-UNSEEN-NAME ( str -- ) {: s:str :}
   s CHECKER-QUALIFIED? IF
      CHECKER-QPKG$ CHECKER-QTAIL$ UNSEEN-NAME$
      CHECKER-PUBLIC-SYM drop EXIT
   THEN
   s UNSEEN-NAME$ CHECKER-RECORD-SYM drop ;

\ Whether the type just read fails only on a name the run may still define.
: STORAGE-UNRESOLVED? ( -- bool )
   SIG-UNRES @ 0 <> SGBAD @ 0= and LBI-BAD @ 0= and LBI-SCHEME @ 0= and ;

\ A missing nominal leaves no allocation or row; for a layout buffer (lay), a
\ bare or pointed-to xt or another unstorable type is STG-LAYOUT-TYPE.
: STORAGE-TYPE-REJECT ( str str bool -- )
   {: ns:str ts:str lay:bool :}
   ts STR:LEN 0= IF ns ns STG-NO-TYPE CHECKER-STORAGE-REJECT EXIT THEN
   STORAGE-UNRESOLVED? IF E-CHECKER-STORAGE-UNRESOLVED throw THEN
   SGBAD-AMBIG? IF ns SGBAD-A @ SGBAD-U @ >str STGR-AMBIG EXIT THEN
   SGBAD-UNKNOWN? IF
      ns SGBAD-A @ SGBAD-U @ >str STG-UNKNOWN-TYPE CHECKER-STORAGE-REJECT EXIT
   THEN
   SGBAD @ IF ns ts STGR-MALFORMED EXIT THEN
   LBI-SCHEME @ IF STG-SCHEME-TYPE ELSE
   LBI-XT @ IF STG-XT-TYPE ELSE
   LBI-WIDTH @ IF STG-WIDTH-TYPE ELSE
   LBI-EFFECT @ IF STG-EFFECT-TYPE ELSE
   LBI-LINEAR @ IF STG-LINEAR-TYPE ELSE STG-UNSTORABLE-TYPE
   THEN THEN THEN THEN THEN {: why:n :}
   ns ts
   why STG-XT-TYPE =  LBI-T @ LAYOUT-PARAM? 0= and
   why STG-UNSTORABLE-TYPE = or  lay and
   IF STG-LAYOUT-TYPE ELSE why THEN
   CHECKER-STORAGE-REJECT ;

: CHECKER-STORAGE-TYPE-REJECT ( str str -- ) {: ns:str ts:str :}
   STORAGE-UNRESOLVED? IF ns CHECKER-UNSEEN-NAME THEN
   ns ts RES-FALSE STORAGE-TYPE-REJECT ;

: CHECKER-LAYOUT-TYPE-REJECT ( str str -- ) {: ns:str ts:str :}
   STORAGE-UNRESOLVED? IF ns CHECKER-UNSEEN-NAME THEN
   ns ts RES-TRUE STORAGE-TYPE-REJECT ;

\ Marks the nominal type NAME, which the run may register, where its
\ declaration lands.
: CHECKER-TYPE-MARK ( str -- ) TYPE-MARK-NAME$ CHECKER-RECORD-SYM drop ;

\ Whether the wordlist holds the nominal-types mark or NAME's own.
: TYPE-MARK-IN? ( str n str -- bool ) {: pkg:str vis:n s:str :}
   pkg vis TYPE-MARK$ CHECKER-PKG-SYM? 0 <> IF RES-TRUE EXIT THEN
   pkg vis s TYPE-MARK-NAME$ CHECKER-PKG-SYM? 0 <> ;

\ Asked only after the nominal resolver found no family.
: CHECKER-TYPE-MARK-COVERS? ( str -- bool ) {: s:str :}
   RENDER-TYPE-MARK$ CHECKER-GLOBAL-SYM? 0 <> IF RES-TRUE EXIT THEN
   s CHECKER-QUALIFIED? IF
      CHECKER-QPKG$ SYM-PUBLIC CHECKER-QTAIL$ TYPE-MARK-IN? IF RES-TRUE EXIT THEN
      CHECKER-QPKG$ SIG-SCOPE$ STR:=CI IF
         CHECKER-QPKG$ SYM-PRIVATE CHECKER-QTAIL$ TYPE-MARK-IN? EXIT
      THEN RES-FALSE EXIT
   THEN
   CHECKER-QBAD-TOK @ IF RES-FALSE EXIT THEN
   SIG-SCOPE$ {: pkg:str :}
   pkg STR:LEN 0 <> IF
      pkg SYM-PRIVATE s TYPE-MARK-IN? IF RES-TRUE EXIT THEN
      pkg SYM-PUBLIC s TYPE-MARK-IN? IF RES-TRUE EXIT THEN
      pkg CHECKER-COLON-SCAN drop 0 <> IF
         pkg TOP$ SYM-PRIVATE s TYPE-MARK-IN? IF RES-TRUE EXIT THEN
      THEN
   THEN
   s" " SYM-GLOBAL s TYPE-MARK-IN? IF RES-TRUE EXIT THEN
   CHECKER-USING-N 0 ?DO
      i CHECKER-USING$ SYM-PUBLIC s TYPE-MARK-IN? IF
         RES-TRUE unloop EXIT
      THEN
   LOOP
   RES-FALSE ;

\ Whether the wordlist holds the unseen-products mark or NAME's own.
: UNSEEN-IN? ( str n str -- bool ) {: pkg:str vis:n s:str :}
   pkg vis UNSEEN-MARK$ CHECKER-PKG-SYM? 0 <> IF RES-TRUE EXIT THEN
   pkg vis s UNSEEN-NAME$ CHECKER-PKG-SYM? 0 <> ;

\ Every wordlist CHECKER-FIND-ACTIVE-SYM walks for a token: a qualified name's
\ package's public one alone, once the check knows the package; one it does not
\ know may be the run's, so the name walks as a bare one does.
: UNSEEN-COVERS? ( str -- bool ) {: s:str :}
   s CHECKER-QUALIFIED? IF
      CHECKER-QPKG$ SYM-PUBLIC CHECKER-QTAIL$ UNSEEN-IN? IF RES-TRUE EXIT THEN
      CHECKER-QPKG$ BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE NULL-PTR = 0= IF
         RES-FALSE EXIT
      THEN
   THEN
   CHECKER-QBAD-TOK @ IF RES-FALSE EXIT THEN
   CHECKER-PKG-CONTEXT {: pkg:str mode:n :}
   mode CHECKER-PACKAGE-NONE <> IF
      pkg SYM-PRIVATE s UNSEEN-IN? IF RES-TRUE EXIT THEN
      pkg SYM-PUBLIC s UNSEEN-IN? IF RES-TRUE EXIT THEN
      data-base ENCLOSING:PUB + @ 0 <> IF
         pkg TOP$ SYM-PRIVATE s UNSEEN-IN? IF RES-TRUE EXIT THEN
         pkg TOP$ SYM-PUBLIC s UNSEEN-IN? IF RES-TRUE EXIT THEN
      THEN
   THEN
   s" " SYM-GLOBAL s UNSEEN-IN? IF RES-TRUE EXIT THEN
   CK-USE-SCAN-N 0 ?DO
      i CK-USE-SLOT i CK-USE-LEN@ >str SYM-PUBLIC s UNSEEN-IN? IF unloop RES-TRUE EXIT THEN
   LOOP
   RES-FALSE ;

\ Cache value: record offset+1, 0 for none or deleted.
: CHECKER-FIND-USIG-SYM ( n -- bool ) {: sym:n :}
   sym 0= IF RES-FALSE EXIT THEN
   BIND-HORIZON @ 0 <> IF
      sym SCAN-USIGS-SYM drop FEP-HIT? EXIT
   THEN
   HIDX-ENSURE
   HIDX-EFF-SYNC
   sym HIDX-EFF@ {: cached:n hit:bool :}
   hit IF
      cached 0 <> IF cached 1 - E-PTR FEP-SET ELSE FEP-CLEAR THEN
   ELSE
      sym SCAN-USIGS-SYM
      FEP-OFF@ sym HIDX-EFF!
      HIDX-EFF-DEP+
   THEN
   FEP-HIT? ;

: CHECKER-FIND-USIG ( str -- bool ) {: s:str :}
   s CHECKER-RECORD-SYM CHECKER-FIND-USIG-SYM ;

: CHECKER-ROWS-END ( -- n ) UEND @ ;

\ Cuts the store back to MARK. A cut that takes the record the live window names
\ (CK-CLOSED-OFF, offset+1) ends it; a CHECK! at that offset would reopen it.
: CHECKER-RETRACT-ROWS ( n -- )
   {: mark:n :}
   mark UEND @ < IF
      CK-CLOSED-OFF @ mark > IF 0 CK-CLOSED-SYM ! THEN
      mark USIGS-RESTORE-END
   THEN ;

: CHECKER-FIND-ACTIVE-SIG ( str -- ) {: s:str :}
   FEP-CLEAR
   s CHECKER-FIND-ACTIVE-SYM CHECKER-FIND-USIG-SYM drop ;

: FIND-SIG-SYM ( n -- bool ) {: sym:n :}
   FEP-CLEAR
   sym CHECKER-FIND-USIG-SYM drop
   FEP-HIT? IF RES-TRUE EXIT THEN
   sym PRIM-FIRST-SYM
   dup 0 <> IF E-PTR FEP-SET RES-TRUE ELSE drop RES-FALSE THEN ;

: FIND-SIG ( str -- bool )
   CHECKER-FIND-ACTIVE-SYM FIND-SIG-SYM ;

\ ---- effect-read export API -------------------------------------------------
\ FIND-SIG, E-DIN@/E-DOUT@, E-PTR and the EN-* accessors are sig-less, so the
\ sealed checker rejects them.

variable EFFQ-OK            \ bool: last EFFECT-QUERY resolved an active effect
variable EFFQ-DIN           \ din row offset (E-OFF) of the queried effect, 0 = none
variable EFFQ-DOUT          \ dout row offset

\ EN nodes live in the byte-addressed USIGS arena; E-PTR addresses one node.
: EFF-TAG@ ( n -- n )   E-PTR EN.TAG @ ;
: EFF-A@   ( n -- n )   E-PTR EN.A @ ;      \ EN.A field (head term offset)
: EFF-B@   ( n -- n )   E-PTR EN.B @ ;      \ EN.B field (rest-of-row offset)
: EFF-C@   ( n -- n )   E-PTR EN.C @ ;      \ EN.C field (on a row cell: width+1; on a quot: rin)
: EFF-E@   ( n -- n )   E-PTR EN.E @ ;      \ EN.E field (on a param term: hidden slot+1; on a quot: its stated facts and CTL-OPAQUE)

\ Without it `( option<n> n -- )` and `( a b n -- )` agree on term count, cell
\ count and every family.
: EFF-TERM-SLOT ( n -- n )      \ n = term-node offset (E-OFF)
   dup 0= if drop 0 exit then
   dup EFF-TAG@ EN-PARAM = 0= if drop 0 exit then
   EFF-E@ ;

: EFF-IS-PUSH? ( n -- bool )    \ n = row-node offset
   dup 0= if drop 0 0= 0= exit then
   EFF-TAG@ EN-PUSH = ;

: EFF-ROW-N ( n -- n )          \ head = top
   0 swap
   begin dup EFF-IS-PUSH? while
      EFF-B@ swap 1 + swap
   repeat drop ;

: EFF-ROW-TERM ( n n -- n ) {: i:n off:n :}   \ the i-th term from the top (0-based), 0 = none
   off i
   begin dup 0 > while                        \ ( cur i )
      over EFF-IS-PUSH? 0= if 2drop 0 exit then
      swap EFF-B@ swap 1 -
   repeat drop                                \ ( cur )
   dup EFF-IS-PUSH? if EFF-A@ else drop 0 then ;

\ Two rows with the same fixed terms describe different stacks when their tail
\ row variables differ.
: EFF-ROW-TAIL ( n -- n )
   begin dup EFF-IS-PUSH? while EFF-B@ repeat ;

: EFF-ROW-SLOT ( n n -- n )                   \ bundle slot+1 of the i-th term from the top (0-based)
   EFF-ROW-TERM EFF-TERM-SLOT ;

: EFFECT-QUERY ( str -- bool )
   FIND-SIG dup EFFQ-OK !
   if FEP @ E-DIN@ EFFQ-DIN !  FEP @ E-DOUT@ EFFQ-DOUT !
   else 0 EFFQ-DIN !  0 EFFQ-DOUT ! then
   EFFQ-OK @ ;

\ A row's width in stack cells: a three-cell term counts three here and one
\ term above.
: EFF-ROW-CELLS ( n -- n ) {: off:n :}
   0 off                                     \ ( acc cur )
   begin dup EFF-IS-PUSH? while
      dup EFF-C@ dup 0= if 2drop drop CELLS-NONE exit then
      1 - rot + swap                         \ ( acc' cur )
      EFF-B@
   repeat drop ;

: EFFECT-DIN-N ( -- n )        EFFQ-DIN @ EFF-ROW-N ;
: EFFECT-DOUT-N ( -- n )       EFFQ-DOUT @ EFF-ROW-N ;
: EFFECT-DIN-CELLS ( -- n )    EFFQ-DIN @ EFF-ROW-CELLS ;  \ fixed din width in cells, or CELLS-NONE
: EFFECT-DOUT-CELLS ( -- n )   EFFQ-DOUT @ EFF-ROW-CELLS ; \ fixed dout width in cells, or CELLS-NONE

: EFF-ROW-CON ( n n -- n )
   EFF-ROW-TERM dup 0= if exit then
   dup EFF-TAG@ EN-CON = if EFF-A@ else drop 0 then ;

\ Quotation call metadata is recorded at the token the checker consumed.
\ Its input width is measured before unification binds the quotation's open
\ row to the caller's stack.
variable FIELD-LOAN-ORD
variable FIELD-LOAN-OFF
SCRATCH{
variable FIELD-LOAN-PENDING
}SCRATCH
variable TOK-SYM   variable TOK-CTL   variable TOK-DONE
variable TOK-LIVE-REC
variable TOK-DEAD
variable TOK-PEND-IX   variable TOK-PEND-OFF
variable TOK-SEEDED
variable BWIN-HIT
SCRATCH{
PTR-VARIABLE TOK-REC
PTR-VARIABLE TOK-ABI-EFF
variable TOK-ABI-DONE
}SCRATCH
variable BWIN-UNJUDGED
variable PARSE-COMPLETE

16 constant BWIN-INIT
$7FFFFFFFFFFFFFFF CHECKER-OWNER-ABI:BOUND-CELLS cells / constant BWIN-MAX
PTR-VARIABLE BWIN-P
variable BWIN-N   variable BWIN-CAP   variable UWIN-VALID

: BIND-ROW-GLUE ( n -- n )
   {: row:n :}
   row EFF-ROW-N {: terms:n :}
   row EFF-ROW-CELLS {: width:n :}
   width 0 < width 64 > or IF -1 EXIT THEN
   width 0= IF 0 EXIT THEN
   terms width <> IF
      terms 1 <> IF -1 EXIT THEN
      width 64 = IF -2 ELSE 1 width lshift 1 - 1 invert and THEN EXIT
   THEN
   0 0
   BEGIN dup terms < WHILE
      {: pos:n :}
      pos row EFF-ROW-SLOT {: slot:n :}
      slot 2 < IF pos 1+ ELSE
         pos slot + width > IF drop -1 EXIT THEN
         slot 1 - 0 ?DO
            1 width 1 - pos - i - lshift or
         LOOP
         pos slot +
      THEN
   REPEAT
   drop ;

: BIND-EFF-GLUE ( ^u8 -- n ) E-DOUT@ BIND-ROW-GLUE ;

: BWIN-AT ( n n -- ^n )
   {: i:n f:n :}
   BWIN-P @ BYTE-VIEW i CHECKER-OWNER-ABI:BOUND-CELLS * f + cells + CELL-VIEW ;

: BWIN-RESET ( -- )
   0 BWIN-N !  0 UWIN-VALID !  0 BWIN-HIT ! ;

: BWIN-ENSURE ( -- )
   BWIN-N @ BWIN-CAP @ < IF EXIT THEN
   BWIN-N @ 1+ BWIN-INIT max
   BWIN-CAP @ BWIN-MAX 2 / <= IF BWIN-CAP @ 2 * max THEN
   {: cap:n :}
   BWIN-P BWIN-CAP @ CHECKER-OWNER-ABI:BOUND-CELLS * cells
   cap CHECKER-OWNER-ABI:BOUND-CELLS * cells REG-GROW1
   cap BWIN-CAP ! ;

\ Only an unjudged scan's rows are ever read, so a judged scan records none.
: BWIN-COMMIT ( -- )
   REC-ON @ 0= BWIN-HIT @ 0= or IF EXIT THEN
   0 BWIN-HIT !
   BWIN-UNJUDGED @ 0= IF EXIT THEN
   TOK-ABI-EFF @ {: eff:^ :}
   BWIN-ENSURE
   BWIN-N @ {: i:n :}
   REC-IX @ i CHECKER-OWNER-ABI:BOUND-ORD BWIN-AT !
   TOK-SYM @ 0= IF
      CHECKER-OWNER-ABI:BOUND-UNRESOLVED i CHECKER-OWNER-ABI:BOUND-KIND BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-SYM BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-EFFECT BWIN-AT !
      -1 i CHECKER-OWNER-ABI:BOUND-RECORD BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-WID BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-ENTRY BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-FLAGS BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-PEND-IX BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-PEND-OFF BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-CTL BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-DEAD BWIN-AT !
      -1 i CHECKER-OWNER-ABI:BOUND-IN BWIN-AT !
      -1 i CHECKER-OWNER-ABI:BOUND-OUT BWIN-AT !
      -1 i CHECKER-OWNER-ABI:BOUND-GLUE BWIN-AT !
      i 1+ BWIN-N ! EXIT
   THEN
   TOK-REC @ NULL-PTR <> IF
      CHECKER-OWNER-ABI:BOUND-DICT i CHECKER-OWNER-ABI:BOUND-KIND BWIN-AT !
   ELSE TOK-PEND-OFF @ 0= 0= IF
      CHECKER-OWNER-ABI:BOUND-PENDING i CHECKER-OWNER-ABI:BOUND-KIND BWIN-AT !
   ELSE
      CHECKER-OWNER-ABI:BOUND-INTRINSIC i CHECKER-OWNER-ABI:BOUND-KIND BWIN-AT !
   THEN THEN
   TOK-SYM @ i CHECKER-OWNER-ABI:BOUND-SYM BWIN-AT !
   eff NULL-PTR = IF 0 ELSE eff E-OFF 1+ THEN
      i CHECKER-OWNER-ABI:BOUND-EFFECT BWIN-AT !
   TOK-REC @ NULL-PTR = IF
      -1 i CHECKER-OWNER-ABI:BOUND-RECORD BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-WID BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-ENTRY BWIN-AT !
      0 i CHECKER-OWNER-ABI:BOUND-FLAGS BWIN-AT !
   ELSE
      TOK-REC @ REC>INDEX i CHECKER-OWNER-ABI:BOUND-RECORD BWIN-AT !
      TOK-REC @ CK-REC-WID i CHECKER-OWNER-ABI:BOUND-WID BWIN-AT !
      TOK-REC @ @ i CHECKER-OWNER-ABI:BOUND-ENTRY BWIN-AT !
      TOK-REC @ 2 cells + @ i CHECKER-OWNER-ABI:BOUND-FLAGS BWIN-AT !
   THEN
   TOK-PEND-IX @ i CHECKER-OWNER-ABI:BOUND-PEND-IX BWIN-AT !
   TOK-PEND-OFF @ i CHECKER-OWNER-ABI:BOUND-PEND-OFF BWIN-AT !
   TOK-CTL @ TOK-SEEDED @ IF CHECKER-OWNER-ABI:BOUND-SEEDED or THEN
      i CHECKER-OWNER-ABI:BOUND-CTL BWIN-AT !
   TOK-DEAD @ i CHECKER-OWNER-ABI:BOUND-DEAD BWIN-AT !
   eff NULL-PTR = IF
      -1 i CHECKER-OWNER-ABI:BOUND-IN BWIN-AT !
      -1 i CHECKER-OWNER-ABI:BOUND-OUT BWIN-AT !
      -1 i CHECKER-OWNER-ABI:BOUND-GLUE BWIN-AT !
   ELSE
      eff E-DIN@ EFF-ROW-CELLS i CHECKER-OWNER-ABI:BOUND-IN BWIN-AT !
      eff E-DOUT@ EFF-ROW-CELLS i CHECKER-OWNER-ABI:BOUND-OUT BWIN-AT !
      eff BIND-EFF-GLUE i CHECKER-OWNER-ABI:BOUND-GLUE BWIN-AT !
   THEN
   i 1+ BWIN-N ! ;

: REC-BINDING-ROW ( n -- ^u8 n ) {: ord:n :}
   ord 0< ord REC-IX @ >= or IF
      CHECKER-OWNER-ABI:E-COMP-BINDING throw THEN
   0 BWIN-N @
   [: CHECKER-OWNER-ABI:BOUND-ORD BWIN-AT @ ord < ;]
   KERNEL-SEARCH:PARTITION-POINT {: i:n :}
   i BWIN-N @ < IF
      i CHECKER-OWNER-ABI:BOUND-ORD BWIN-AT @ ord = IF
         i 0 BWIN-AT BYTE-VIEW CHECKER-OWNER-ABI:BOUND-CELLS cells EXIT
      THEN
   THEN
   NULL-PTR 0 ;

: REC-UNJUDGED-BINDING ( n -- ^u8 n )
   UWIN-VALID @ 0= IF CHECKER-OWNER-ABI:E-COMP-BINDING throw THEN
   REC-BINDING-ROW ;

: REC-STEP ( -- )
   REC-ON @ 0= IF EXIT THEN
   REC-IX @ 1 + REC-IX ! ;

16 constant CWIN-INIT
$7FFFFFFFFFFFFFFF 4 cells / constant CWIN-ROW-MAX
0 constant CW-ORD                    \ the token ordinal the site stands on
1 constant CW-IN                     \ the kind's first answer
2 constant CW-OUT                    \ and its second
3 constant CW-KIND
4 constant CW-ROW                    \ cells one recorded site occupies
-4 constant CW-MATCH-CELLS           \ instantiated bundle width, pads, or construction growth
-3 constant CW-MATCH-PAYLOAD         \ instantiated payload cells and value boundaries
-5 constant CW-INIT-WIDTH            \ initialized record width and byte extent
-6 constant CW-INIT-ALIGN            \ initialized alignment
-7 constant CW-FIELD-SPAN            \ authenticated field offset and extent
-8 constant CW-MEMBER-OFFSET         \ a generic field accessor's offset in the receiver's instance
-9 constant CW-MEMBER-SPAN           \ a BUFFER field's offset there and its byte extent
-10 constant CW-MEMBER-STRIDE        \ a generic AT's stride in the receiver's instance
2 constant CW-CALL-RAW               \ frozen row spines with live type terms
3 constant CW-CALL

: CWIN-P ( -- ^^n ) CWIN-STATE drop drop ;
: CWIN-N ( -- ^n ) CWIN-STATE drop nip ;
: CWIN-CAP ( -- ^n ) CWIN-STATE nip nip ;

: CWIN-AT ( n n -- ^n )
   {: i:n f:n :}
   CWIN-P @ i CW-ROW * f + cells + ;

: CWIN-RESET ( -- )
   0 CWIN-N !
   0 CALL-HIT !  0 CALL-ARMED !
   0 CALL-DIN !  0 CALL-DOUT !  0 QTT !
   0 TAILS-N !
   0 CWIN-DTERMS !  0 CWIN-RTERMS !
   0 CWIN-DOUT-TERMS !  0 CWIN-ROUT-TERMS ! ;

: CWIN-ENSURE ( -- )
   CWIN-N @ CWIN-CAP @ < IF EXIT THEN
   CWIN-N @ 1 + CWIN-INIT max
   CWIN-CAP @ CWIN-ROW-MAX 2 / <= IF CWIN-CAP @ 2 * max THEN
   {: cap:n :}
   CWIN-P CWIN-CAP @ CW-ROW * cells cap CW-ROW * cells REG-GROW1
   cap CWIN-CAP ! ;

: CWIN-ADD ( n n n n -- ) {: ord:n in:n out:n kind:n :}
   CWIN-ENSURE
   CWIN-N @ {: i:n :}
   ord  i CW-ORD CWIN-AT !
   in   i CW-IN CWIN-AT !
   out  i CW-OUT CWIN-AT !
   kind i CW-KIND CWIN-AT !
   i 1 + CWIN-N ! ;

\ ---- the finalized call facts, read back by name-independent dispatch --------
\ These read the rows through the same CWIN-STATE the writer used: a second
\ checker may own the source while the compiler reads the first one's rows.

\ The first row at or past ordinal ord. Rows ascend by ordinal: a field
\ loan's go under its WITH-FIELD token's, before any of its selector's.
: CWIN-FIRST ( n -- n ) {: ord:n :}
   0 CWIN-N @ [: CW-ORD CWIN-AT @ ord < ;]
   KERNEL-SEARCH:PARTITION-POINT ;

: CWIN-FIND? ( n n -- n n bool ) {: ord:n kind:n :}
   CWIN-N @ ord CWIN-FIRST ?do
      i CW-ORD CWIN-AT @ ord <> if unloop -1 -1 RES-FALSE exit then
      i CW-KIND CWIN-AT @ kind = if
         i CW-IN CWIN-AT @  i CW-OUT CWIN-AT @  RES-TRUE unloop exit
      then
   loop
   -1 -1 RES-FALSE ;

: CWIN-FIND ( n n -- n n ) CWIN-FIND? drop ;

: EFF-FIXED-CELL? ( n -- bool )
   {: off:n :}
   off 0= IF RES-FALSE EXIT THEN
   off EFF-TAG@ {: tag:n :}
   tag EN-CON = tag EN-PTR = or tag EN-QUOT = or
   tag EN-ATOM = or tag EN-FORALL = or IF RES-TRUE EXIT THEN
   tag EN-PARAM <> IF RES-FALSE EXIT THEN
   off EFF-E@ 0 > IF RES-TRUE EXIT THEN
   off E-PTR EN.H @ dup 0 < IF drop RES-FALSE EXIT THEN
   TFAM-CELL?* ;

: EFF-FIXED-ROW? ( n -- bool )
   BEGIN dup EFF-IS-PUSH? WHILE
      dup EFF-C@ 2 <> IF drop RES-FALSE EXIT THEN
      dup EFF-A@ EFF-FIXED-CELL? 0= IF drop RES-FALSE EXIT THEN
      EFF-B@
   REPEAT drop RES-TRUE ;

\ Match its selected effect as well as the seeded record so a user refinement
\ cannot inherit that machine fact.
: SELECTED-PRIM-ABI? ( ^u8 n -- bool )
   {: row:^ eff:n :}
   row CHECKER-OWNER-ABI:BOUND-CTL cells + CELL-VIEW @
      CHECKER-OWNER-ABI:BOUND-SEEDED and 0= IF RES-FALSE EXIT THEN
   row CHECKER-OWNER-ABI:BOUND-SYM cells + CELL-VIEW @ PRIM-FIRST-IDX
   dup 0= IF drop RES-FALSE EXIT THEN
   1 - dup PE-FLAGS@ PE-FIXED-ABI and 0= IF drop RES-FALSE EXIT THEN
   PE-EFF@ eff 1 - = ;

\ Generic pointees and quotation effects do not change a cell's representation;
\ naked variables and unexpanded layouts still need a judged call's width facts.
: SELECTED-CALL-ABI ( n -- n n n n )
   {: ord:n :}
   ord REC-UNJUDGED-BINDING {: row:^ size:n :}
   size 0= if -1 -1 -1 -1 exit then
   size CHECKER-OWNER-ABI:BOUND-CELLS cells <> if CHECKER-OWNER-ABI:E-COMP-BINDING throw then
   row CHECKER-OWNER-ABI:BOUND-KIND cells + CELL-VIEW @
      CHECKER-OWNER-ABI:BOUND-DICT <> if -1 -1 -1 -1 exit then
   row CHECKER-OWNER-ABI:BOUND-ENTRY cells + CELL-VIEW @ 0= if -1 -1 -1 -1 exit then
   row CHECKER-OWNER-ABI:BOUND-EFFECT cells + CELL-VIEW @ {: eff:n :}
   eff 0= if -1 -1 -1 -1 exit then
   eff 1- E-PTR E-TVN@ 0= 0= if
      eff 1- E-PTR E-DIN@ EFF-FIXED-ROW?
      eff 1- E-PTR E-DOUT@ EFF-FIXED-ROW? and 0= if
         row eff SELECTED-PRIM-ABI? 0= if -1 -1 -1 -1 exit then
      then
   then
   eff 1- E-PTR E-DIN@ EFF-ROW-TAIL
   eff 1- E-PTR E-DOUT@ EFF-ROW-TAIL <> if -1 -1 -1 -1 exit then
   row CHECKER-OWNER-ABI:BOUND-IN cells + CELL-VIEW @ {: in:n :}
   row CHECKER-OWNER-ABI:BOUND-OUT cells + CELL-VIEW @ {: out:n :}
   row CHECKER-OWNER-ABI:BOUND-GLUE cells + CELL-VIEW @ {: gout:n :}
   in 0< out 0< or gout -1 = or if -1 -1 -1 -1 exit then
   in out  eff 1- E-PTR E-DIN@ BIND-ROW-GLUE  gout ;

: CWIN-CELLS ( n -- n n )
   {: ord:n :}
   ord CW-CALL CWIN-FIND? if exit then
   2drop
   UWIN-VALID @ 0= if -1 -1 exit then
   ord SELECTED-CALL-ABI 2drop ;

: CWIN-MATCH-PAYLOAD ( n -- n n ) CW-MATCH-PAYLOAD CWIN-FIND ;
: EFFECT-INIT-LAYOUT ( n -- n n n ) {: ord:n :}
   ord CW-INIT-WIDTH CWIN-FIND {: width:n bytes:n :}
   width 0 < IF -1 -1 -1 EXIT THEN
   ord CW-INIT-ALIGN CWIN-FIND drop {: align:n :}
   width bytes align ;
: EFFECT-FIELD-SPAN ( n -- n n ) CW-FIELD-SPAN CWIN-FIND ;
\ A token's generic member number for its receiver's instance, -1 for none.
: EFFECT-MEMBER-OFFSET ( n -- n ) CW-MEMBER-OFFSET CWIN-FIND drop ;
: EFFECT-MEMBER-SPAN ( n -- n n ) CW-MEMBER-SPAN CWIN-FIND ;
: EFFECT-MEMBER-STRIDE ( n -- n ) CW-MEMBER-STRIDE CWIN-FIND drop ;

\ Copy only the fixed row spine. Its fresh tail never participates in
\ unification; the shared type terms can still acquire their final widths.
: CALL-SPINE-COPY ( n -- n )
   FRESH MK-ROW swap
   BEGIN R-RES dup TAG S-PUSH = WHILE
      dup P>TYPE rot MK-PUSH swap P>REST
   REPEAT drop
   FRESH MK-ROW swap
   BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE rot MK-PUSH swap P>REST
   REPEAT drop ;

: CALL-QUOT-COPY ( n -- n ) {: t:n :}
   t T-RES dup TAG T-QUOT <> IF drop t EXIT THEN {: q:n :}
   q Q>DIN CALL-SPINE-COPY q Q>DOUT CALL-SPINE-COPY
   q Q>RIN q Q>ROUT MK-QUOT {: copy:n :}
   q Q>BLOCK copy Q-BLOCK!
   copy q Q>XDFIELD q Q>XRFIELD QX!
   q Q>FACTS copy Q-FACTS!
   copy ;

: CALL-ROW-COPY ( n -- n )
   CALL-SPINE-COPY dup
   BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE CALL-QUOT-COPY over PAY 4 * cells SPA + !
      P>REST
   REPEAT drop ;

: CALL-FREEZE ( -- )
   CALL-DIN @ CALL-ROW-COPY CALL-DIN !
   CALL-DOUT @ CALL-ROW-COPY CALL-DOUT !
   -1 CALL-HIT ! ;
: CALL-FREEZE-INSTALL ( -- ) [: CALL-FREEZE ;] is CALL-FREEZE-XT ;
CALL-FREEZE-INSTALL

: CWIN-COMMIT ( -- )
   CALL-HIT @ IF
      0 CALL-HIT !
      REC-IX @ CALL-DIN @ CALL-DOUT @ CW-CALL-RAW CWIN-ADD
   THEN ;

: CALL-ROW-GLUE ( n -- n ) {: row:n :}
   row ROW-CELLS {: width:n :}
   width 0 < width CELL 8 * > or IF -1 EXIT THEN
   0 0 row
   BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE {: t:n :}
      t ROW-TERM-CELLS {: w:n :}
      rot rot {: mask:n top:n :}
      t HIDDEN-PARAM? IF
         t HIDDEN-SLOT@ 0 > IF mask 1 width 1 - top - lshift or ELSE mask THEN
      ELSE
         mask w 1 - 0 ?do 1 width 1 - top i + - lshift or loop
      THEN
      top w + rot P>REST
   REPEAT drop drop ;

\ The payload occupies the top of the arm's row; its prefix belongs to the
\ enclosing control frame.
: MATCH-PAYLOAD-RECORD ( n n -- ) {: row:n base:n :}
   REC-ON @ 0= IF EXIT THEN
   base ROW-CELLS {: prefix:n :}
   row ROW-CELLS prefix - {: width:n :}
   width 0= IF 0 ELSE
      row CALL-ROW-GLUE dup -1 <> IF prefix rshift THEN
   THEN {: glue:n :}
   REC-IX @ width glue CW-MATCH-PAYLOAD CWIN-ADD ;

: CALL-FINALIZE ( -- )
   REC-ON @ 0= IF EXIT THEN
   CWIN-N @ 0 ?do
      i CW-KIND CWIN-AT @ CW-CALL-RAW = IF
         i CW-IN CWIN-AT @ {: din:n :}
         i CW-OUT CWIN-AT @ {: dout:n :}
         din ROW-CELLS i CW-IN CWIN-AT !
         dout ROW-CELLS i CW-OUT CWIN-AT !
         CW-CALL i CW-KIND CWIN-AT !
      THEN
   loop ;

\ ---- the cells a recorded definition's layout forms really occupy -------------
variable MWIN-HIT                    \ the token now being reported published a number
variable MWIN-VAL                    \ and this is it

: MWIN-RESET ( -- )
   0 MWIN-HIT !  0 MWIN-VAL ! ;

: MWIN-COMMIT ( -- )
   MWIN-HIT @ 0= IF EXIT THEN
   0 MWIN-HIT !
   REC-IX @ MWIN-VAL @ CELLS-NONE CW-MATCH-CELLS CWIN-ADD ;

\ The report that follows files the row under the token's ordinal.
: MWIN-CELLS! ( n -- ) {: w:n :}
   REC-ON @ 0= IF EXIT THEN
   w MWIN-VAL !  -1 MWIN-HIT ! ;

\ ---- what the source tape says each token was ---------------------------------
\ The checker records each fact where it judges the token, and no codegen
\ reads a checker internal.
;package
package CHECKER-TAPE

\ String classes report the literal's body, not its opener. An event is a
\ kind and two arguments, a0 and a1, zero where none is named. On a K-NAME or
\ K-CALL row, a1 is the ordinal of the catch whose code this `throw` throws,
\ else 0: row 0 is the definition's name.
0 constant K-NAME               \ a0: a call's record index from 0, -1 for none
1 constant K-INT                \ a0: the value
2 constant K-REAL               \ a0: the value's bits
3 constant K-STRING
4 constant K-CHAR               \ a0: the payload's first byte
5 constant K-COUNTED-STRING
6 constant K-PRINTED-STRING
255 constant COUNTED-MAX        \ the bytes a counted string's count byte holds
\ The kinds below are what the checker judged a token to be, which its
\ spelling does not say: a local named 1 is a K-LOCAL-REF of class K-INT.
7 constant K-CONTROL            \ a0: the marker's place in CF-CODE's list, or RS-KEYWORD's
8 constant K-LOCAL-DECL         \ a0: the local's bind sequence
9 constant K-LOCAL-REF          \ a0: the bind sequence it reads
10 constant K-LOCAL-CLOSE       \ the `:}` that binds the group
11 constant K-CONSTRUCT         \ a0: variant tag, -1 for none; a1: pads its family declares for it
12 constant K-MATCH             \ a0: family id, -1 for none
13 constant K-MATCH-ARM         \ a0: variant tag, -1 for none; a1: pads its family declares for it
14 constant K-MATCH-OF
15 constant K-MATCH-END         \ a0: family id
16 constant K-TICK              \ a0: the target's record index from 0, -1 for none
17 constant K-IS                \ a0: the target's record index from 0, -1 for none
18 constant K-OPERAND           \ a keyword's operand, compiling nothing itself
19 constant K-UNREACHED         \ a token no path reaches
20 constant K-CALL              \ a0: a call's record index; compiled as a call whatever its flags

;package
package CHECK

\ The event the token now being judged publishes, latched by the step that
\ judged it and filed by the report that follows.
SCRATCH{
variable EV-HIT   variable EV-KIND   variable EV-A0   variable EV-A1
}SCRATCH

: EVENT! ( n n n -- )
   {: kind:n a0:n a1:n :}
   REC-ON @ 0= IF EXIT THEN
   kind EV-KIND !  a0 EV-A0 !  a1 EV-A1 !  -1 EV-HIT ! ;

EXPORT CHECKER-TAPE:K-OPERAND

: EV-OPERAND ( -- )
   K-OPERAND 0 0 EVENT! ;

\ One row (kind, a0, a1) per reported token; row i is the token at ordinal
\ EV-LO + i.
PTR-VARIABLE EV-P   variable EV-CAP
variable EV-LO   variable EV-N
global
3 constant EV-ROW
private

: EV-START ( -- )
   REC-IX @ EV-LO !  0 EV-N ! ;

\ Every report files one row as it takes its ordinal, so ORD is always the next
\ row.
: EV-FILE ( n n n n -- )
   {: kind:n a0:n a1:n ord:n :}
   ord EV-LO @ EV-N @ + <> IF
      s" checker: a source-tape event filed out of its token's order" EXIT-STATUS:INTERNAL die
   THEN
   EV-P EV-CAP EV-N @ 1 + EV-ROW ARENA-ROWS-ENSURE
   EV-P EV-N @ EV-ROW NAV-CELL {: p:^ :}
   kind p !  a0 p CELL + !  a1 p 2 cells + !
   EV-N @ 1 + EV-N ! ;

\ ---- the recording unit's lifecycle ------------------------------------------
\ The rows outlive the unit: the consumer reads them after it closes.
: REC-RESET ( -- )
   0 REC-IX !  -1 REC-ON !
   CWIN-RESET  MWIN-RESET  BWIN-RESET ;

: REC-OFF ( -- )
   0 REC-ON ! ;

: REC-COMMIT ( -- )
   REC-ON @ 0= IF EXIT THEN
   CWIN-COMMIT  MWIN-COMMIT  BWIN-COMMIT ;

\ CELLS-NONE for a token that published no number, or a definition nobody
\ recorded.
: EFFECT-MATCH-CELLS ( n -- n )
   CW-MATCH-CELLS CWIN-FIND drop ;

\ Rollback frames restore DFER-END: a cached defer answer whose scan reached a
\ retired tail is dropped before it masks the rewind.
: HIDX-DFR-SYNC
   DFER-END @ HIDX-DFR-HI @ < IF HIDX-EPOCH+ THEN ;

: DFER-ENSURE ( n -- ) {: need:n :}
   need DFER-CAP-V @ <= IF EXIT THEN
   need DFER-CAP-V @ 2 * max {: nc:n :}
   DFERS-P DFER-CAP-V @ nc GROW
   nc DFER-CAP-V ! ;

: DFER-CUR ( -- ^n )
   DFERS DFER-END @ + ;

: DFER-NEED ( -- n )
   DFER-END @ DFER-REC + CELL + ;

: DFER-TERM ( -- )
   0 DFERS DFER-END @ + ! ;

\ The only way DFER-END is lowered. The table is baked, so the retired rows
\ [n, DFER-END) are zeroed before the terminator is written.
: DFER-REWIND ( n -- ) {: n:n :}
   DFERS  n CELL /  DFER-END @ CELL /  ARENA-CELLS-ZERO
   n DFER-END !
   DFER-TERM ;

: DFER-FLAG@ ( ^n -- bool )
   DFER.FLAG @ 0 <> ;

: DFER-SYM@ ( ^n -- n )
   DFER.SYM @ ;

\ Answers every symbol the table holds for this epoch in one pass, newest row
\ last, so a lookup that then finds no answer has no row.
: DFER-FILL ( -- )
   DFER-END @ DFER-REC / 0 ?do
      DFERS i DFER-REC * + {: rec:^ :}
      rec DFER-FLAG@ rec DFER-SYM@ HIDX-DFR!
   loop
   DFER-END @ HIDX-DFR-DEP+
   HIDX-EPOCH @ HIDX-DFR-FULL ! ;

: DFER-FIND-SYM ( n -- bool ) {: sym:n :}
   sym 0= IF RES-FALSE EXIT THEN
   HIDX-ENSURE
   HIDX-DFR-SYNC
   sym HIDX-DFR@ {: cached:bool hit:bool :}
   hit IF cached EXIT THEN
   HIDX-DFR-FULL @ HIDX-EPOCH @ = IF RES-FALSE EXIT THEN
   DFER-FILL
   sym HIDX-DFR@ drop ;

\ Only a change of defer state needs rollback history. Ordinary undefine and
\ owner transfer also publish false for symbols that have never been deferred.
: DFER-ADD-SYM ( n bool -- ) {: sym:n flag:bool :}
   WRITE-WINDOW-CK
   sym DFER-FIND-SYM flag xor 0= IF EXIT THEN
   DFER-NEED DFER-ENSURE
   sym DFER-CUR DFER.SYM !
   flag IF -1 ELSE 0 THEN DFER-CUR DFER.FLAG !
   DFER-END @ DFER-REC + DFER-END !
   DFER-TERM
   sym 0 <> HIDX-VALID @ and IF
      flag sym HIDX-DFR!
      DFER-END @ HIDX-DFR-DEP+
   THEN ;

: DFER-ADD ( str -- )
   CHECKER-RECORD-SYM RES-TRUE DFER-ADD-SYM ;

;package
\ Rejects the record name s, placed at token AT: a name given as a
\ string, as `define-word`'s, is not the token the load stands on.
package CHECKER-RESOLVE
private
: REJECT-QUALIFIED ( str str -- ) {: s:str at:str :}
   s" E-BAD-QUALIFIED-RECORD" REJECTION:OPEN
   s" the record name `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` has more than one `:`" REJECTION:EMIT-STR
   at REJECTION:AT  s" malformed qualified name" REJECTION:EMIT-STR
   s" rule" REJECTION:NOTE
   s" one `:` not at an edge selects a package, and a second `:` names no word"
   REJECTION:EMIT-STR
   REJECTION:HELP
   s" write `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` with one `:` between the package and the word, as `PKG:WORD`"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;
;package
package CHECK
EXPORT CHECKER-RESOLVE:REJECT-QUALIFIED

\ No row may carry 0: a defer row keyed 0 is DFERS' terminator and hides every
\ later row, and an effect row keyed 0 is anonymous.
: CHECKER-RECORD-NAME-AT ( str str -- str )
   {: s:str at:str :}
   s CHECKER-RECORD-SYM {: sym:n :}
   sym 0= IF s at REJECT-QUALIFIED THEN
   sym CHECKER-REC-SYM !
   s ;

: CHECKER-RECORD-NAME ( str -- str )
   dup CHECKER-RECORD-NAME-AT ;


: CHECKER-REC-NAME-AT! ( str str -- )
   CHECKER-RECORD-NAME-AT dup STR:LEN CHECKER-REC-U ! STR:DATA CHECKER-REC-A ! ;

: CHECKER-REC-NAME! ( str -- )
   dup CHECKER-REC-NAME-AT! ;

: CHECKER-REC-A@ ( -- ^u8 )
   CHECKER-REC-A @ ;

: CHECKER-REC-U@ ( -- n )
   CHECKER-REC-U @ ;

\ S: the armed name, or the part of it the record is kept under.
: DL-TAKE-AS ( str -- )
   {: s:str :}
   DL-NEW @ {: rec1:n :}
   0 DL-NEW !
   rec1 0= IF EXIT THEN
   DL-ON @ IF
      rec1 s DL-VISIT @ DL-START @ DL-END @ DL-ROW-NAMED EXIT
   THEN
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF
      rec1 CHECKER-REC-A@ CHECKER-REC-U@ >str ROW-TAIL$ 0 0 0 DL-ROW-NAMED
   THEN ;

: DL-TAKE ( -- )
   DL-NA @ DL-NU @ >str DL-TAKE-AS ;

EXPORT CHECKER-OVERLAY:DUPLICATE?
EXPORT CHECKER-OVERLAY:LANDS-REC

\ The duplicate guard of a certifying record. It interns nothing, and
\ reads the facts NAME lands on first, so an unused engine word is found.
: CHECKER-CERT-DUP? ( str -- bool )
   {: s:str :}
   CHK-CAND @ 0 <>  CHK-PROBE @ 0 <>  and IF RES-FALSE EXIT THEN
   s DUPLICATE? IF RES-TRUE EXIT THEN
   CHK-CAND @ 0 <> IF
      PASS-FLOOR @ 0 <= IF RES-FALSE EXIT THEN
      s OWN-RECORD PASS-FLOOR @ >= EXIT
   THEN
   s LANDS-REC {: rec:^ :}
   rec NULL-PTR <> IF rec FACTS-READ-XT THEN
   s CHECKER-RECORD-SYM? {: sym:n :}
   sym CHECKER-FIND-USIG-SYM 0= IF RES-FALSE EXIT THEN
   sym FEP-OFF@ 1 - PE-ROW-EFF? 0= ;

EXPORT CHECKER-OVERLAY:OTHER-SHAPE?

\ The guard's shape question, for a replayed definition that makes a does>
\ clause when CLAUSE is true (a definer, or an export of one).
: CHECKER-CERT-SHAPE-DUP? ( str bool -- bool )
   OTHER-SHAPE? ;

\ The defining-scope question: a package-local tail may shadow an unrelated
\ global.
: CHECKER-DEFINED-HERE? ( str -- bool )
   CHECKER-FIND-USIG ;

\ The name, the token that defines it again, is rejected.
: CHECKER-DUP-DEFINITION ( str -- )
   dup REJECTION:DUPLICATE EXIT-STATUS:REJECTED REJECTION:STOP ;

global
\ --- a package public whose own bare tail a private word of the package claims --
7145 constant E-SHADOWED-ARITY
private

\ A sym's active declared width in cells.
: SBA-CELLS ( n -- n n ) {: sym:n :}
   sym USIG-NEWEST-VISIBLE dup 0= IF drop CELLS-NONE CELLS-NONE EXIT THEN
   1 - {: off:n :}
   off E-PTR ER.ACTIVE @ EFF-DELETED =
   IF CELLS-NONE CELLS-NONE EXIT THEN
   off E-PTR E-DIN@ EFF-ROW-CELLS  off E-PTR E-DOUT@ EFF-ROW-CELLS ;

\ Asked in the record's scope: the bare-name resolver answers about the token's
\ scope. Nothing is interned: nothing is written yet. Answers the twin and the
\ section the word is defined in; a qualified name is defined public.
: SBA-PRIVATE-TWIN ( str -- n n )
   {: s:str :}
   s CHECKER-QUALIFIED? IF
      CHECKER-QPKG$ SYM-PRIVATE CHECKER-QTAIL$ CHECKER-PKG-SYM? SYM-VISIBLE
      CHECKER-PACKAGE-PUBLIC EXIT
   THEN
   CHECKER-QBAD-TOK @ IF 0 CHECKER-PACKAGE-NONE EXIT THEN
   CHECKER-PKG-CONTEXT {: pkg:str vis:n :}
   vis CHECKER-PACKAGE-PUBLIC <>  vis CHECKER-PACKAGE-GLOBAL <>  and IF 0 vis EXIT THEN
   pkg SYM-PRIVATE s CHECKER-PKG-SYM? SYM-VISIBLE  vis ;

\ The widths come from the check, not the store: the rule runs before the
\ append, so the word has no row to read. Both sides are in cells, what the
\ compiler reads a contract in.
: SBA-CELLS-TXT ( n n -- )                \ append "(in -- out)"
   {: in:n out:n :}
   40 REJECTION:EMIT1  in REJECTION:EMIT-U  s"  -- " REJECTION:EMIT-STR
   out REJECTION:EMIT-U  41 REJECTION:EMIT1 ;

\ The public: the private twin's package, spelled by its row, and the
\ definition's name as written, p. The twin's sym holds both folded.
: SBA-PUBLIC ( n str -- ) {: sym:n p:str :}
   sym SYM-PKG$ PACKAGE-NAME$
   p ROW-TAIL$ EMIT-QUALIFIED ;

\ The word as its section names it: a global word bare, a public one qualified.
: SBA-WORD ( n n str -- ) {: sym:n vis:n p:str :}
   vis CHECKER-PACKAGE-GLOBAL = IF p REJECTION:EMIT-STR EXIT THEN
   sym p SBA-PUBLIC ;

: SBA-SECTION$ ( n -- str ) {: vis:n :}
   vis CHECKER-PACKAGE-GLOBAL = IF s" global" EXIT THEN  s" public" ;

: SCOPE-SYM-WID ( n -- n ) {: sym:n :}
   sym SYM-PKG$ {: pkg:str :}
   pkg STR:LEN 0= IF BOOT:GLOBAL-WL EXIT THEN
   pkg BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE {: rec:^ :}
   rec NULL-PTR = IF -1 EXIT THEN
   sym SYM-ROW SYM.VIS @ SYM-PUBLIC = IF rec @ EXIT THEN
   sym SYM-ROW SYM.VIS @ SYM-PRIVATE <> IF -1 EXIT THEN
   rec CELL + @ {: wid:n :}
   wid 0= IF -1 EXIT THEN
   wid ;

\ The dictionary record a symbol names in its own wordlist; NULL-PTR for a word
\ only the checker knows.
: VIS-SYM-REC ( n -- ^n )
   {: sym:n :}
   sym SCOPE-SYM-WID {: wid:n :}
   wid 0 < IF NULL-PTR EXIT THEN
   sym SYM-NAME$ wid CHECKER-RESOLVE:WL-PROBE ;

\ Row name RS's last bytes, when they spell name NS and are the whole row name
\ or follow a qualifier's `:`.
: DECL-TAIL ( str str -- str bool ) {: rs:str ns:str :}
   ns STR:LEN rs STR:LEN > IF ns RES-FALSE EXIT THEN
   rs STR:DATA rs STR:LEN ns STR:LEN - +  ns STR:LEN >str {: t:str :}
   t ns STR:=CI 0= IF ns RES-FALSE EXIT THEN
   t  rs STR:LEN ns STR:LEN = IF RES-TRUE EXIT THEN
   t STR:DATA 1 - c@ 58 = ;

\ The verifier compiles nothing, so only a declaration keeps the source's case;
\ it may write a qualifier first.
: SYM-SPELLING$ ( n -- str ) {: sym:n :}
   sym USIG-NEWEST-VISIBLE DL-ROW-OF {: i:n named:bool :}
   named IF
      i DL-NAME$ sym SYM-NAME$ DECL-TAIL IF EXIT THEN drop
   THEN
   sym VIS-SYM-REC {: rec:^ :}
   rec NULL-PTR <> IF rec CK-REC-NAME$ EXIT THEN
   sym SYM-NAME$ ;

\ The DECLARED rows and the name of the colon definition about to be published,
\ then that name as written, p, where the record is placed.
: SHADOW-ARITY-CK ( n n str str -- )
   {: din:n dout:n s:str p:str :}
   s SBA-PRIVATE-TWIN {: priv:n vis:n :}
   priv 0= IF EXIT THEN
   priv SBA-CELLS {: pin:n pout:n :}
   pin CELLS-NONE = pout CELLS-NONE = or IF EXIT THEN
   din ROW-CELLS dout ROW-CELLS {: nin:n nout:n :}
   nin pin =  nout pout =  and IF EXIT THEN
   p RF-REJECTED PIN-REJECTED!   \ the definition's name, not the walk's token
   s" E-SHADOWED-ARITY" REJECTION:OPEN
   vis SBA-SECTION$ REJECTION:EMIT-STR  s"  `" REJECTION:EMIT-STR  priv vis p SBA-WORD
   s" ` has a different stack effect from its package's private `" REJECTION:EMIT-STR
   priv SYM-SPELLING$ REJECTION:EMIT-STR  96 REJECTION:EMIT1
   p REJECTION:AT
   s" its name binds the private word" REJECTION:EMIT-STR
   vis SBA-SECTION$ REJECTION:NOTE  priv vis p SBA-WORD  32 REJECTION:EMIT1  nin nout SBA-CELLS-TXT
   s" private" REJECTION:NOTE  priv SYM-SPELLING$ REJECTION:EMIT-STR  32 REJECTION:EMIT1  pin pout SBA-CELLS-TXT
   REJECTION:HELP
   s" declare the same stack effect on both, as the private word's `" REJECTION:EMIT-STR
   pin pout SBA-CELLS-TXT
   s" `, or rename one of the two" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: USIG-CERT-ADMIT ( str str -- )
   {: ns:str at:str :}
   ns CTOR-EXTEND?-XT IF at CTOR-EXTEND-REJECT THEN
   ns CHECKER-CERT-DUP? IF at CHECKER-DUP-DEFINITION THEN
   ns at CHECKER-REC-NAME-AT!
   0 DL-NEW ! ;

: CHECKER-USIG-CERT-ADD ( str str -- )
   {: ss:str ns:str :}
   ns ns USIG-CERT-ADMIT
   ss ns RES-TRUE USIG-ADD-AS drop
   DL-TAKE ;

EXPORT CHECKER-EFFECT-AUTHORITY:CERTIFIED?
EXPORT CHECKER-EFFECT-AUTHORITY:RECOVERY-USED?

SCRATCH{
\ (term, facts) of each declared quotation; a body's join widens a term in
\ place, and the word is saved with the facts its signature states.
PTR-VARIABLE OWNQ-P   variable OWNQ-CAP   variable OWNQ-N
}SCRATCH

: OWNQ+ ( n -- ) {: q:n :}
   OWNQ-N @ 1+ OWNQ-CAP @ > IF
      OWNQ-CAP @ 2 * 8 max {: nc:n :}
      OWNQ-P @ OWNQ-CAP @ 2 * cells nc 2 * cells SR-GROW OWNQ-P !
      nc OWNQ-CAP !
   THEN
   OWNQ-N @ 2 * cells OWNQ-P @ + {: rec:^ :}
   q rec !  q Q>FACTS rec CELL + !
   OWNQ-N @ 1+ OWNQ-N ! ;

\ Runs after the boundary checks: they read the terms as the body widened them.
: OWNQ-RESTORE ( -- )
   0 BEGIN dup OWNQ-N @ < WHILE
      dup 2 * cells OWNQ-P @ + dup CELL + @ swap @ Q-FACTS!
      1 +
   REPEAT drop ;

\ The successful CHECK still owns width facts referring to its type terms.
\ Publish its verified rows without resetting and reparsing that live arena.
: CHECKER-PUBLISH-PARSED ( -- )
   OWNQ-RESTORE
   SGWIN @ SGWOUT @ SGWRIN @ SGWROUT @ SGHASR @
   CERTIFIED? E-ADD-EFFECT DL-TAKE
   RECOVERY-USED? IF RECOVERY-RECORD THEN ;

\ CHECK's publication of a declared signature. Its rejections were asked by
\ PUBLISH-REJECTIONS before the definition's first write.
: CHECKER-USIG-CERT-PARSED ( str -- )
   {: ns:str :}
   NMOFF @ TADDR ns STR:LEN >str dup CHECKER-REC-NAME-AT!
   SG-ROWS-N @ 0 <> IF
      SG-ROWS-RESOLVE
      -1 SG-ROWS-PUBLISH !
      [: CHECKER-PUBLISH-PARSED ;] catch
      SG-ROWS-RESET
       dup 0 <> IF throw THEN drop
   ELSE CHECKER-PUBLISH-PARSED THEN ;

\ Publishes certified rows as built, under the signature text SS, which only
\ a rejection names. Only USIG-ADD-AS's depth bound can trip.
: CHECKER-ROWS-PUBLISH ( str str n n n n bool -- )
   {: ss:str ns:str din:n dout:n rin:n rout:n hasr:bool :}
   ns ns USIG-CERT-ADMIT
   ss ns  din dout rin rout  USIG-DEPTH-FITS? 0= IF DL-TAKE EXIT THEN
   din KEEP-QUOTS  dout KEEP-QUOTS
   din dout rin rout hasr RES-TRUE E-ADD-EFFECT DL-TAKE ;

\ Publishes a cast's certified rows as parsed: a reparse rejects a view pack
\ and drops the marks a gate raised.
: CHECKER-USIG-CERT-ROWS ( str str -- )
   {: ss:str ns:str :}
   ss ns  SGWIN @ SGWOUT @ SGWRIN @ SGWROUT @ SGHASR @  CHECKER-ROWS-PUBLISH ;

$7FFFFFFFFFFFFFFF constant LBUF-COUNT-MAX
\ The scratch every stored type is spelled into in the checker's registration.
PTR-VARIABLE LBUF-SIG-P
SCRATCH-VARIABLE LBUF-SIG-CAP
variable LBUF-SIG-U
variable LBUF-SIG-I
variable LBUF-INFO-W

: LBUF-SIG-BUF ( -- ^u8 ) LBUF-SIG-P @ ;

: LBUF-SIG-C, ( n -- ) {: c:n :}
   LBUF-SIG-P LBUF-SIG-CAP LBUF-SIG-U @ 1 + ARENA-BYTES-ENSURE
   c LBUF-SIG-BUF LBUF-SIG-U @ + c!
   LBUF-SIG-U @ 1 + LBUF-SIG-U ! ;

: LBUF-SIG-APP ( str -- ) {: s:str :}
   0 LBUF-SIG-I !
   BEGIN LBUF-SIG-I @ s STR:LEN < WHILE
      s STR:DATA LBUF-SIG-I @ + c@ LBUF-SIG-C,
      LBUF-SIG-I @ 1 + LBUF-SIG-I !
   REPEAT ;

: CHECKER-LBUF-EXTENT? ( n n -- bool ) {: count:n width:n :}
   count 0 <= width 0 <= or IF RES-FALSE EXIT THEN
   count LBUF-COUNT-MAX width / > IF RES-FALSE EXIT THEN
   count width * LBUF-COUNT-MAX CELL / <= ;

;package
package CHECKER-LBUF
EXPORT CHECK:CHECKER-LBUF-EXTENT?
EXPORT CHECK:CHECKER-STORAGE-REJECT
EXPORT CHECK:E-INST
EXPORT CHECK:E-INST-RESET
EXPORT CHECK:EFFECT-DIN-N
EXPORT CHECK:EFFECT-QUERY
EXPORT CHECK:EFFQ-DIN
EXPORT CHECK:EFFQ-DOUT
EXPORT CHECK:FEP
EXPORT CHECK:MK-CON
EXPORT CHECK:MK-PUSH
EXPORT CHECK:UNIFY-IN
EXPORT CHECKER-RESOLVE:REJECTS?
: BY-EFFECT? ( str -- bool ) {: s:str :}
   s REJECTS? IF RES-FALSE EXIT THEN
   s EFFECT-QUERY 0= IF RES-FALSE EXIT THEN
   EFFECT-DIN-N 0 <> IF RES-TRUE EXIT THEN
   FEP @ E-INST-RESET
   EFFQ-DIN @ E-INST {: din:n :}
   EFFQ-DOUT @ E-INST  CC-N MK-CON din MK-PUSH  UNIFY-IN ;

: COUNT-OK? ( str str n -- bool )
   {: ns:str s:str width:n :}
   s STR:LEN 0= IF ns ns STG-NO-COUNT CHECKER-STORAGE-REJECT RES-FALSE EXIT THEN
   s num-parse {: v:n flt:bool ok:bool :}
   flt 0= ok and IF
      v width CHECKER-LBUF-EXTENT? IF RES-TRUE EXIT THEN
      ns s STG-BAD-COUNT CHECKER-STORAGE-REJECT RES-FALSE EXIT
   THEN
   s BY-EFFECT? IF RES-TRUE EXIT THEN
   ns s STG-COUNT-WORD CHECKER-STORAGE-REJECT RES-FALSE ;
;package
package CHECK

: CHECKER-LBUF-SIG$ ( str -- str ) {: type:str :}
   0 LBUF-SIG-U !
   s" n -- ^" LBUF-SIG-APP
   type LBUF-SIG-APP
   LBUF-SIG-BUF LBUF-SIG-U @ >str ;

EXPORT CHECKER-LBUF:COUNT-OK?

: CHECKER-DEFLAYOUT-BUFFER
   ( str str str -- )
   {: type:str count:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-LAYOUT-INFO 0= IF
      2drop
      STORAGE-UNRESOLVED? IF
         name count 1 COUNT-OK? 0= IF EXIT THEN
      THEN
      name type CHECKER-LAYOUT-TYPE-REJECT EXIT
   THEN
   nip LBUF-INFO-W !
   name count LBUF-INFO-W @ COUNT-OK? 0= IF EXIT THEN
   type CHECKER-LBUF-SIG$ name CHECKER-USIG-CERT-ADD ;

: CHECKER-STORAGE-VAR-SIG$ ( str -- str ) {: type:str :}
   0 LBUF-SIG-U !
   s" -- ^" LBUF-SIG-APP
   type LBUF-SIG-APP
   LBUF-SIG-BUF LBUF-SIG-U @ >str ;

: CHECKER-DEFTYPED-BUFFER
   ( str str str -- )
   {: type:str count:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-STORAGE-INFO 0= IF
      drop
      STORAGE-UNRESOLVED? IF
         name count 1 COUNT-OK? 0= IF EXIT THEN
      THEN
      name type CHECKER-STORAGE-TYPE-REJECT EXIT
   THEN
   LBUF-INFO-W !
   name count LBUF-INFO-W @ COUNT-OK? 0= IF EXIT THEN
   type CHECKER-LBUF-SIG$ name CHECKER-USIG-CERT-ADD ;

: CHECKER-DEFTYPED-VARIABLE
   ( str str -- )
   {: type:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-STORAGE-INFO 0= IF
      drop name type CHECKER-STORAGE-TYPE-REJECT EXIT
   THEN
   drop                                    \ single cell: extent is one slot, width unused here
   type CHECKER-STORAGE-VAR-SIG$ name CHECKER-USIG-CERT-ADD ;

\ Byte-strided arrays (compiler workspace arrays, a task's slot rows) admit u8
\ as well as stored cell types; their accessor keeps the ordinary typed signature.
: CHECKER-DEFBYTE-BUFFER
   ( str str str -- )
   {: type:str count:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-DYNAMIC-INFO 0= IF
      drop name type CHECKER-STORAGE-TYPE-REJECT EXIT
   THEN
   LBUF-INFO-W !
   name count LBUF-INFO-W @ COUNT-OK? 0= IF EXIT THEN
   type CHECKER-LBUF-SIG$ name CHECKER-USIG-CERT-ADD ;


: CHECKER-DEFCWORK-SPAN
   ( str str str -- )
   {: type:str count:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-DYNAMIC-INFO 0= IF
      drop name type CHECKER-STORAGE-TYPE-REJECT EXIT
   THEN
   LBUF-INFO-W !
   name count LBUF-INFO-W @ COUNT-OK? 0= IF EXIT THEN
   type CHECKER-STORAGE-VAR-SIG$ name CHECKER-USIG-CERT-ADD ;

\ A workspace variable lives in the same moving mapping as the arrays, so its
\ element must pass CHECKER-DYNAMIC-INFO before the typed-variable rules.
: CHECKER-DEFCWORK-VARIABLE ( str str -- )
   {: type:str name:str :}
   type CHECKER-DYNAMIC-INFO nip IF
      type name CHECKER-DEFTYPED-VARIABLE EXIT
   THEN
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   name type CHECKER-STORAGE-TYPE-REJECT ;

\ A task's single slot admits what a storage definer's declaration line admits.
: CHECKER-DEFSLOT ( str str -- )
   {: type:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-DYNAMIC-INFO nip 0= IF
      name type CHECKER-STORAGE-TYPE-REJECT EXIT
   THEN
   type CHECKER-STORAGE-VAR-SIG$ name CHECKER-USIG-CERT-ADD ;

\ The allocator binds the actual generated accessor only after its DATA cells
\ exist. A verifier's projected signature, an alias, or an imported effect has
\ no allocation to own and keeps the zero count E-REC-INIT gave it. The
\ definer hands a block at `here` and a count it took as positive.
: CHECKER-STORAGE-BIND ( n ^a n -- )
   {: handle:n base:^ count:n :}
   handle 0= count 0= or IF EXIT THEN
   handle 1- E-PTR {: rec:^ :}
   base DATA-OFF {: off:n :}
   off rec ER.STORAGE-OFF !
   count rec ER.STORAGE-N !
   STORAGE-ACCESSOR rec ER.STORAGE-KIND ! ;

\ A deferred accessor owns a persistent four-cell header, not an allocation at
\ declaration. Resolve its current region through that header at capture. The
\ definer lays the header at `here`.
: CHECKER-STORAGE-DEFER ( n ^n -- )
   {: handle:n cb:^ :}
   handle 0= IF EXIT THEN
   cb DATA-OFF {: off:n :}
   handle 1- E-PTR {: rec:^ :}
   off rec ER.STORAGE-OFF !
   STORAGE-DEFERRED rec ER.STORAGE-N !
   STORAGE-DEFER rec ER.STORAGE-KIND ! ;

\ The definer publishes three checked words from one line. Certification never
\ runs the definer, so all three are registered here, or a later call in the
\ same source is E-UNDEFINED. Publishing a generated word holds its name and
\ its signature at once, so the name has its own scratch beside LBUF-SIG-BUF.
PTR-VARIABLE LBUF-NM-P
SCRATCH-VARIABLE LBUF-NM-CAP
variable LBUF-NM-U
variable LBUF-NM-I

: LBUF-NM-BUF ( -- ^u8 ) LBUF-NM-P @ ;

: LBUF-NM-APP ( str -- ) {: s:str :}
   LBUF-NM-P LBUF-NM-CAP LBUF-NM-U @ s STR:LEN + ARENA-BYTES-ENSURE
   0 LBUF-NM-I !
   BEGIN LBUF-NM-I @ s STR:LEN < WHILE
      s STR:DATA LBUF-NM-I @ + c@  LBUF-NM-BUF LBUF-NM-U @ + c!
      LBUF-NM-U @ 1 + LBUF-NM-U !
      LBUF-NM-I @ 1 + LBUF-NM-I !
   REPEAT ;

: CHECKER-LBUF-SUFFIXED$ ( str str -- str )
   {: name:str sfx:str :}
   0 LBUF-NM-U !
   name LBUF-NM-APP
   sfx LBUF-NM-APP
   LBUF-NM-BUF LBUF-NM-U @ >str ;

\ When the type just read is unresolved, marks NAME+S1 and NAME+S2, the words a
\ storage definer derives from NAME.
: CHECKER-UNSEEN-PAIR ( str str str -- )
   {: name:str s1:str s2:str :}
   STORAGE-UNRESOLVED? 0= IF EXIT THEN
   name s1 CHECKER-LBUF-SUFFIXED$ CHECKER-UNSEEN-NAME
   name s2 CHECKER-LBUF-SUFFIXED$ CHECKER-UNSEEN-NAME ;

\ A storage definer that makes only NAME+S1 and NAME+S2 rejects an unstorable
\ TYPE, marking those two when it is unresolved.
: CHECKER-DERIVED-TYPE-REJECT ( str str str str -- )
   {: name:str s1:str s2:str type:str :}
   name s1 s2 CHECKER-UNSEEN-PAIR
   name type RES-FALSE STORAGE-TYPE-REJECT ;

\ A suffix row is generated: its registration runs paused, its signature and
\ name passed through cells to the quotation.
PTR-VARIABLE SFX-SIG-A   variable SFX-SIG-U
PTR-VARIABLE SFX-GEN-A   variable SFX-GEN-U
: CHECKER-DEFSUFFIX-NAME ( str str str -- )
   {: name:str sfx:str sig:str :}
   name sfx CHECKER-LBUF-SUFFIXED$ {: gen:str :}
   gen CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   sig STR:DATA SFX-SIG-A !  sig STR:LEN SFX-SIG-U !  gen STR:DATA SFX-GEN-A !  gen STR:LEN SFX-GEN-U !
   NAV-PAUSE {: on:n new:n :}
   [: SFX-SIG-A @ SFX-SIG-U @ >str SFX-GEN-A @ SFX-GEN-U @ >str CHECKER-USIG-CERT-ADD ;]
      catch {: rc:n :}
   on new NAV-RESUME
   rc 0 <> IF rc throw THEN ;

: CHECKER-DEFDYNAMIC-BUFFER
   ( str str -- )
   {: type:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-DYNAMIC-INFO 0= IF
      drop
      name s" -RESERVE" s" -RELEASE" CHECKER-UNSEEN-PAIR
      name type CHECKER-STORAGE-TYPE-REJECT EXIT
   THEN
   drop                                    \ two control cells: the extent is dynamic
   type CHECKER-LBUF-SIG$ name CHECKER-USIG-CERT-ADD
   name s" -RESERVE" s" n --" CHECKER-DEFSUFFIX-NAME
   name s" -RELEASE" s" --" CHECKER-DEFSUFFIX-NAME ;

: CHECKER-DEFARENA ( str str -- )
   {: type:str name:str :}
   0 LBUF-SIG-U !
   s" ^ARENA:arena -- ^" LBUF-SIG-APP  type LBUF-SIG-APP
   name s" -NEW" LBUF-SIG-BUF LBUF-SIG-U @ >str CHECKER-DEFSUFFIX-NAME
   0 LBUF-SIG-U !
   s" ^ARENA:arena [ ^" LBUF-SIG-APP  type LBUF-SIG-APP
   s"  -- ] -- ^" LBUF-SIG-APP  type LBUF-SIG-APP
   name s" -NEW-DISPOSE" LBUF-SIG-BUF LBUF-SIG-U @ >str CHECKER-DEFSUFFIX-NAME ;

: CHECKER-DEFHEAP ( str str -- )
   {: type:str name:str :}
   0 LBUF-SIG-U !
   s" -- ^" LBUF-SIG-APP  type LBUF-SIG-APP
   name s" -NEW" LBUF-SIG-BUF LBUF-SIG-U @ >str CHECKER-DEFSUFFIX-NAME
   0 LBUF-SIG-U !
   s" ^" LBUF-SIG-APP  type LBUF-SIG-APP  s"  --" LBUF-SIG-APP
   name s" -RELEASE" LBUF-SIG-BUF LBUF-SIG-U @ >str CHECKER-DEFSUFFIX-NAME ;

\ Its count arrives at the bind, so the line carries none.
: CHECKER-DEFDEFER-LAYOUT-BUFFER
   ( str str -- )
   {: type:str name:str :}
   name CHECKER-LBUF-NAME-OK? 0= IF EXIT THEN
   type CHECKER-LAYOUT-INFO 0= IF
      2drop
      name s" -BIND" s" -GROW" CHECKER-UNSEEN-PAIR
      name type CHECKER-LAYOUT-TYPE-REJECT EXIT
   THEN
   2drop
   type CHECKER-LBUF-SIG$ name CHECKER-USIG-CERT-ADD
   name s" -BIND" s" n --" CHECKER-DEFSUFFIX-NAME
   name s" -GROW" s" n --" CHECKER-DEFSUFFIX-NAME ;

\ CHECK's publication of an inferred effect. Its duplicate question was asked
\ by PUBLISH-REJECTIONS before the first write.
: CHECKER-USIG-CERT-CURRENT ( str -- )
   {: ns:str :}
   ns  NMOFF @ TADDR ns STR:LEN  >str CHECKER-REC-NAME-AT!
   BROW @ DCUR @ 0 0 RES-FALSE
   CERTIFIED? E-ADD-EFFECT DL-TAKE
   RECOVERY-USED? IF RECOVERY-RECORD THEN ;

\ 64 six-cell entries. The boot holds the grammar a product starts with
\ (KEYWORD-AXIOMS); a load grows it on demand.
$C00 constant NORET-INIT-CAP

\   SYM      the symbol the facts are about; 0 terminates the store.
\   FLAG     the symbol's whole CONTROL WORD in the XFER-PACK format: the flags
\            below and, above them, which of the word's DECLARED inputs every
\            throw path of its body left where they were — bit j counted from
\            the TOP of the declared input row, the same order XMASK-OF builds.
\            The masks mean something only when the flags carry CTL-THROW; a
\            word with no throw edge records 0 0, which is what a caller's edge
\            already assumes.
\   SYMPREV  the per-symbol back-link that makes NORET-SCAN-SYM sublinear.
\   CREATES  the effect a `create … does>` definer gives every word it creates,
\            as an effect-record offset+1, 0 when the symbol is not a definer.
\   SOURCE   for an export, the symbol of the word it is, through any
\            re-exports (EXPORT-META-COPY); 0 when the symbol is its own word.
\   NONZERO  the declared inputs every returning call divides by, bits 0-19,
\            and throws, bits 20-39, bit j counted from the top as FLAG's
\            masks are (NONZERO-PACK); an input past the 20th claims nothing.
$0 constant NORET-SYM-OFF
$8 constant NORET-FLAG-OFF
$10 constant NORET-SYMPREV-OFF
$18 constant NORET-CREATES-OFF
$20 constant NORET-SOURCE-OFF
$28 constant NORET-NONZERO-OFF
$30 constant NORET-ENTRY
: NORET.SYM ( ^a -- ^a ) NORET-SYM-OFF + ;
: NORET.FLAG ( ^a -- ^a ) NORET-FLAG-OFF + ;
: NORET.SYMPREV ( ^a -- ^a ) NORET-SYMPREV-OFF + ;
: NORET.CREATES ( ^a -- ^a ) NORET-CREATES-OFF + ;
: NORET.SOURCE ( ^a -- ^a ) NORET-SOURCE-OFF + ;
: NORET.NONZERO ( ^a -- ^a ) NORET-NONZERO-OFF + ;


create NORETS-BOOT NORET-INIT-CAP allot
PERSISTED-PTR-VARIABLE NORET-P   variable NORET-CAP-U   variable NORET-END
NORETS-BOOT NORET-P !   NORET-INIT-CAP NORET-CAP-U !   0 NORET-END !
SCRATCH{
variable NORET-CTL      \ the packed control word NORET-SCAN-SYM last read
}SCRATCH

\ Even an empty store has a readable zero-symbol terminator: the boot's zeroed
\ first cell.
: NORETS ( -- ^u8 ) NORET-P @ ;

: NORET-CELL ( n -- ^n ) {: off:n :}
   NORETS off + CELL-VIEW ;

: NORET-TERM ( -- )
   0 NORET-END @ NORET-CELL ! ;

\ --- per-symbol control-flag index (NRX) ---------------------------------------
\ NORET entries are append-only and later-wins: a symbol's flags are its newest
\ entry's, kept exact by the effect store's three seams (append, truncation,
\ rebuild); a truncation walks NORET.SYMPREV instead of the whole store.

: NRX-BASE-FIELD ( -- ^^u8 )
   NRX-BASE 0 ptr-field ;

: NRX-BASE@ ( -- ^u8 )
   NRX-BASE-FIELD @ ;

: NRX-BASE! ( ^u8 -- )
   NRX-BASE-FIELD ! ;

: NRX@ ( n -- n )
   HT-NRX IDX-HEAD@ ;

: NRX! ( n n -- )
   HT-NRX IDX-HEAD! ;

: NRX-STAMP ( -- )
   NORET-END @ NRX-HI !
   NORETS NRX-BASE! ;

: NRX-SYNC ( -- )
   NORET-END @ NRX-HI @ <
   NORETS NRX-BASE@ <> or IF 0 NRX-GEN ! THEN ;

SCRATCH{
variable NRX-POS                        \ byte offset cursor over the entry array
}SCRATCH

: NRX-ENTRY-END? ( -- bool )
   NRX-POS @ NORET-CELL NORET.SYM @ 0= ;

: NRX-LINK ( n n -- ) {: off:n sym:n :}
   sym NRX@ off NORET-CELL NORET.SYMPREV !
   off 1 + sym NRX! ;

: NRX-BUILD ( -- )
   HT-NRX IDX-HEADS-CLEAR
   0 NRX-POS !
   begin NRX-ENTRY-END? 0= while
      NRX-POS @ dup NORET-CELL NORET.SYM @ NRX-LINK
      NRX-POS @ NORET-ENTRY + NRX-POS !
   repeat
   NRX-STAMP
   HIDX-GEN @ NRX-GEN ! ;

: NRX-ENSURE ( -- )
   HIDX-ENSURE
   NRX-SYNC
   NRX-GEN @ HIDX-GEN @ <> IF NRX-BUILD THEN ;

\ Walking the discarded entries oldest-first, each symbol's first discarded
\ entry back-links to a survivor, so each symbol is written once.
: NRX-TRUNCATE ( n -- ) {: newend:n :}
   NRX-GEN @ HIDX-GEN @ <> IF EXIT THEN
   newend NRX-POS !
   begin NRX-ENTRY-END? 0= while
      NRX-POS @ NORET-CELL {: e:^ :}
      e NORET.SYMPREV @ newend <= IF
         e NORET.SYMPREV @ e NORET.SYM @ NRX!
      THEN
      NRX-POS @ NORET-ENTRY + NRX-POS !
   repeat
   newend NRX-HI ! ;

\ The control-flag store's only rewind. The store is baked, so the entries
\ NRX-TRUNCATE walked are zeroed after it: a later image carries none.
: NORET-RESTORE-END ( n -- ) {: newend:n :}
   newend RECORD-CONTROL-REWIND-XT
   newend NRX-TRUNCATE
   NORETS newend +  NORET-END @ newend - >span ARENA-ZERO
   newend NORET-END !
   NORET-TERM ;

: NORET-NEWEST ( n -- n ) {: sym:n :}
   NRX-ENSURE
   sym NRX@ ;

: NORET-GROW {: need :}
   need NORET-CAP-U @ 2 * max USIGS-ROUND-CAP {: cap:n :}
   NORET-P NORET-CAP-U @ cap GROW
   NULL-PTR NRX-BASE!   \ the abandoned address may be mapped again
   cap NORET-CAP-U ! ;

: NORET-ENSURE {: need :}
   need NORET-CAP-U @ <= IF exit THEN
   need NORET-GROW ;

: NORET-REC ( -- ^n )
   NORET-END @ NORET-CELL ;

: NORET-CTL@ ( ^n -- n )
   NORET.FLAG @ ;

\ The cell at byte offset OFF of sym's newest entry; 0 when sym has none.
: NORET-NEWEST@ ( n n -- n )
   {: sym:n off:n :}
   sym 0= IF 0 EXIT THEN
   sym NORET-NEWEST dup 0= IF drop 0 EXIT THEN
   1 - off + NORET-CELL @ ;

\ Read from the newest entry, so a redefinition publishing no created effect
\ retires the old one. Not cached in HIDX (the packed control word): the
\ per-symbol head answers in one load.
: NORET-CREATES@ ( n -- n ) NORET-CREATES-OFF NORET-NEWEST@ ;

\ Read from the newest entry, so the entry an `undefine` appends retires it.
: NORET-SOURCE@ ( n -- n ) NORET-SOURCE-OFF NORET-NEWEST@ ;

: NORET-NONZERO@ ( n -- n ) NORET-NONZERO-OFF NORET-NEWEST@ ;

\ A source the capture swept (a private word of a sealed package) keeps its id
\ and answers no identity.
: CHECKER-SYM-SOURCE ( n -- n ) {: sym:n :}
   sym NORET-SOURCE@ dup 0= IF drop sym THEN ;

\ The store swap paths (persist/reset) keep values or rewind END.
: HIDX-CTL-SYNC
   NORET-END @ HIDX-CTL-HI @ < IF HIDX-EPOCH+ THEN ;

\ The only NORETS appender; it syncs first, as E-REC-START does, so stale flags
\ are flushed before a new entry over a rewound tail masks the rewind.
\ A 0 symbol records nothing: CTL-FLAGS-SYM answers 0 for it without reading the
\ store, and its SYM cell would terminate the store.
\ Every appender carries forward the facts it has nothing to say about: the
\ newest entry wins, so an appender writing only its own part would retire the
\ rest.
: NORET-APPEND {: sym:n flag:n dmask:n rmask:n creates:n source:n nonzero:n :}
   WRITE-WINDOW-CK
   sym 0= IF EXIT THEN
   flag dmask rmask XFER-PACK {: ctl:n :}
   HIDX-CTL-SYNC
   NRX-ENSURE                    \ NRX-LINK writes into the mapping: same precondition
   NORET-END @ NORET-ENTRY + CELL + NORET-ENSURE
   sym NORET-REC NORET.SYM !
   ctl NORET-REC NORET.FLAG !
   0 NORET-REC NORET.SYMPREV !
   creates NORET-REC NORET.CREATES !
   source NORET-REC NORET.SOURCE !
   nonzero NORET-REC NORET.NONZERO !
   NORET-END @ sym NRX-LINK
   NORET-END @ NORET-ENTRY + NORET-END !
   NORET-TERM
   NRX-STAMP                     \ NORET-ENSURE may have moved the store
   HIDX-VALID @ IF
      ctl sym HIDX-CTL!
      NORET-END @ HIDX-CTL-DEP+
   THEN ;

: NORET-ADD-CREATES ( n n n n n n -- )
   {: sym:n flag:n dmask:n rmask:n creates:n nonzero:n :}
   sym flag dmask rmask creates sym NORET-SOURCE@ nonzero NORET-APPEND ;

: NORET-ADD-SYM {: sym:n flag:n dmask:n rmask:n :}
   sym flag dmask rmask sym NORET-CREATES@ sym NORET-NONZERO@
   NORET-ADD-CREATES ;

\ One row per actual dictionary occurrence. Effect and control are existing
\ store offsets plus one.
\ The occurrence cell makes a reused dictionary ordinal a different word.
\ A facts read that links no effect (CHECK READ-LINK) keeps where its rows
\ start, plus one, in READ: a rewind below it takes the read's rows, so it
\ clears the row and the next bind reads the text again.
4 constant RLINK-CELLS
RLINK-CELLS cells constant RECORD-LINK-ROW
0 constant RLINK.OCC
1 constant RLINK.EFFECT
2 constant RLINK.CONTROL
3 constant RLINK.READ
PERSISTED-PTR-VARIABLE RECORD-LINK-P
NULL-PTR RECORD-LINK-P !
variable RECORD-LINK-CAP   0 RECORD-LINK-CAP !
\ Upper bounds on handles held by links, in each store's own offset units.
\ Clears outside a rewind may leave them high; a cut below one rebuilds it.
variable RECORD-LINK-EFFECT-HI   0 RECORD-LINK-EFFECT-HI !
variable RECORD-LINK-CONTROL-HI  0 RECORD-LINK-CONTROL-HI !
variable RECORD-PEND-IX    -1 RECORD-PEND-IX !
variable RECORD-PEND-SYM   0 RECORD-PEND-SYM !
variable RECORD-PEND-EFF   0 RECORD-PEND-EFF !
: RECORD-PEND-EFF@ ( -- n ) RECORD-PEND-EFF @ ;
\ Rows are keyed by dictionary ordinal but point into the build's effect and
\ control stores.
RECORD-LINK-P RECORD-LINK-CAP RECORD-LINK-ROW TABLE+
RECORD-LINK-EFFECT-HI 0 CELL-ROW+
RECORD-LINK-CONTROL-HI 0 CELL-ROW+
RECORD-PEND-IX -1 CELL-ROW+
RECORD-PEND-SYM 0 CELL-ROW+
RECORD-PEND-EFF 0 CELL-ROW+
private

: RECORD-LINK-CELL ( n -- ^n )
   RECORD-LINK-ROW * RECORD-LINK-P @ + CELL-VIEW ;

: RECORD-LINK-ROOM ( n -- ) {: ord:n :}
   ord RECORD-LINK-CAP @ < IF EXIT THEN
   RECORD-LINK-CAP @ 0= IF 64 ELSE RECORD-LINK-CAP @ THEN
   BEGIN dup ord <= WHILE 2 * REPEAT
   DICT-CAP min {: cap:n :}
   RECORD-LINK-P RECORD-LINK-CAP @ RECORD-LINK-ROW * cap RECORD-LINK-ROW * GROW
   cap RECORD-LINK-CAP ! ;

: RECORD-LINK-CLEAR ( n -- ) {: ord:n :}
   ord RECORD-LINK-CAP @ >= IF EXIT THEN
   ord RECORD-LINK-CELL 0 RLINK-CELLS ARENA-CELLS-ZERO ;

: RECORD-LINK-BOUND-ROW ( ^n -- ) {: row:^ :}
   row RLINK.EFFECT cells + @ row RLINK.READ cells + @ max
      RECORD-LINK-EFFECT-HI @ max RECORD-LINK-EFFECT-HI !
   row RLINK.CONTROL cells + @
      RECORD-LINK-CONTROL-HI @ max RECORD-LINK-CONTROL-HI ! ;

\ The engine primitive selects the live occurrence, so a saved link compares
\ the identity it selected.
: RECORD-LINK-OCC ( n -- n n ) {: ord:n :}
   ord REC-AT def-occ-select ;

: RECORD-LINK-SELECT ( n -- n n )
   RECORD-LINK-OCC ;

\ Reclaiming code can retire an occurrence while its ordinal remains in NDICT.
\ Only that expected selection rejection means the saved link is stale.
: RECORD-LINK-MATCH? ( n n -- bool )
   {: ord:n saved:n :}
   [: ord RECORD-LINK-SELECT ;] catch
   dup 0= IF
      drop {: slot:n current:n :}
      slot ord = current saved = and EXIT
   THEN
   dup DEF-OCC:E-SELECT = IF drop 2drop RES-FALSE EXIT THEN
   {: code:n :} 2drop code throw ;

: RECORD-LINK-CURRENT? ( n -- bool ) {: ord:n :}
   ord 0 < ord ndict@ >= or IF RES-FALSE EXIT THEN
   ord RECORD-LINK-CAP @ >= IF RES-FALSE EXIT THEN
   ord RECORD-LINK-CELL {: row:^ :}
   row RLINK.OCC cells + @ 0= IF
      RES-FALSE EXIT THEN
   row RLINK.EFFECT cells + @ 0= IF
      RES-FALSE EXIT THEN
   ord row RLINK.OCC cells + @ RECORD-LINK-MATCH? ;

: RECORD-LINK-VALID? ( n n n -- bool )
   {: ord:n effect:n control:n :}
   ord 0 < ord ndict@ >= or IF RES-FALSE EXIT THEN
   effect 0 <= effect UEND @ > or IF RES-FALSE EXIT THEN
   effect 1- E-PTR ER.ACTIVE @ EFF-ACTIVE <> IF RES-FALSE EXIT THEN
   control 0 <> IF
      control 0 < control NORET-END @ > or IF RES-FALSE EXIT THEN
   THEN
   RES-TRUE ;

: RECORD-LINK-WRITE ( n n n n -- )
   {: ord:n effect:n control:n occurrence:n :}
   ord RECORD-LINK-ROOM
   ord RECORD-LINK-CELL {: row:^ :}
   occurrence row RLINK.OCC cells + !
   effect row RLINK.EFFECT cells + !
   control row RLINK.CONTROL cells + !
   0 row RLINK.READ cells + !
   row RECORD-LINK-BOUND-ROW ;

: RECORD-LINK-READ! ( n n -- ) {: ord:n read:n :}
   ord RECORD-LINK-CELL {: row:^ :}
   read row RLINK.READ cells + !
   row RECORD-LINK-BOUND-ROW ;

: RECORD-LINK-SET ( n n n -- )
   {: ord:n effect:n control:n :}
   ord effect control RECORD-LINK-VALID? 0= IF EXIT THEN
   ord RECORD-LINK-OCC {: slot:n occurrence:n :}
   slot ord <> IF EXIT THEN
   ord effect control occurrence RECORD-LINK-WRITE ;

: RECORD-LINK-REWIND-EFFECT ( n -- ) {: end:n :}
   RECORD-PEND-EFF @ end > IF
      -1 RECORD-PEND-IX ! 0 RECORD-PEND-SYM ! 0 RECORD-PEND-EFF !
   THEN
   end RECORD-LINK-EFFECT-HI @ >= IF EXIT THEN
   0 RECORD-LINK-EFFECT-HI ! 0 RECORD-LINK-CONTROL-HI !
   RECORD-LINK-CAP @ 0 ?do
      i RECORD-LINK-CELL {: row:^ :}
      row RLINK.READ cells + @ end > IF i RECORD-LINK-CLEAR THEN
      row RLINK.EFFECT cells + @ end > IF
         0 row RLINK.EFFECT cells + !
         0 row RLINK.CONTROL cells + !
      THEN
      row RLINK.EFFECT cells + @ 0=
      row RLINK.READ cells + @ 0= and IF
         row RLINK.OCC cells + @ 0 <> IF i RECORD-LINK-CLEAR THEN
      ELSE row RECORD-LINK-BOUND-ROW THEN
   loop ;

: RECORD-LINK-REWIND-CONTROL ( n -- ) {: end:n :}
   end RECORD-LINK-CONTROL-HI @ >= IF EXIT THEN
   0 RECORD-LINK-CONTROL-HI !
   RECORD-LINK-CAP @ 0 ?do
      i RECORD-LINK-CELL {: row:^ :}
      row RLINK.CONTROL cells + @ end > IF
         0 row RLINK.CONTROL cells + !
      THEN
      row RLINK.CONTROL cells + @
         RECORD-LINK-CONTROL-HI @ max RECORD-LINK-CONTROL-HI !
   loop ;

\ The record a created word carries, built from the effect its definer states.
\ 0 when the effect does not parse or no record can hold it, with SGBAD saying
\ why.
\ It parses the signature itself: after a clause check SGIN/SGOUT have been
\ unified with the body, so a declared variable would be latched at what the
\ body produced; and this parse runs under the raw-definer seal `trust-raw`
\ puts on every created word at run time, so the record holds the same TVK-RAW
\ variables the engine's own registration would.
\ The record is anonymous: it is not the definer's effect, and sym 0 keeps it
\ out of every per-symbol lookup.
: CREATED-RECORD-BUILD ( str -- n )
   {: ss:str :}
   WRITE-WINDOW-CK                       \ before the record symbol and parser move
   CHECKER-REC-SYM @
   {: was:n :}
   0 CHECKER-REC-SYM !
   NEW
   SGBAD-CLEAR
   RES-TRUE SIG-RAW-DEFINER!
   ss PARSE-SIG-RAW
   RES-FALSE SIG-RAW-DEFINER!
   SGBAD @ 0 <> SIG-UNRES @ 0 <> or IF
      2drop 2drop  was CHECKER-REC-SYM !  0 EXIT
   THEN
   {: din:n dout:n rin:n rout:n :}
   ss din dout rin rout SGBAD-UNFIT!
   SGBAD @ IF was CHECKER-REC-SYM !  0 EXIT THEN
   \ This parse holds nothing a clause's check learned of a quotation input.
   din KEEP-QUOTS  dout KEEP-QUOTS
   din dout rin rout SGHASR @ E-BUILD-EFFECT
   {: off:n :}
   was CHECKER-REC-SYM !
   off 1 + ;

: RECORD-LINK-CREATED ( n n ^n -- )
   {: effect:n control:n rec:^ :}
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> CHK-CAND @ 0 <> or IF EXIT THEN
   rec NULL-PTR = IF EXIT THEN
   rec REC>INDEX {: ord:n :}
   ord 0 < ord ndict@ >= or IF EXIT THEN
   ord RECORD-LINK-OCC {: slot:n occurrence:n :}
   slot ord <> occurrence 0= or IF EXIT THEN
   ord effect control RECORD-LINK-VALID? 0= IF EXIT THEN
   ord effect control occurrence RECORD-LINK-WRITE ;

: RECORD-LINK-HOOKS ( -- )
   [: RECORD-LINK-REWIND-EFFECT ;] is RECORD-EFFECT-REWIND-XT
   [: RECORD-LINK-REWIND-CONTROL ;] is RECORD-CONTROL-REWIND-XT
   [: RECORD-LINK-CREATED ;] is RECORD-CREATED-XT ;
RECORD-LINK-HOOKS

\ A data-base offset; texts above it go.
: DP-CUT ( n -- )
   {: cut:n :}
   cut data-base NULL-PTR - + INTERN:KEEP-BELOW ;

\ The registrar records the next ordinal while the engine still holds its
\ dictionary word unpublished. Publication joins that ordinal with the exact
\ row the registrar just accepted; another spelling cannot substitute a row.
: RECORD-PEND! ( n n -- ) {: sym:n effect:n :}
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> CHK-CAND @ 0 <> or IF EXIT THEN
   ndict@ RECORD-PEND-IX !
   sym RECORD-PEND-SYM ! effect RECORD-PEND-EFF ! ;

: RECORD-PUBLISHED-LOCAL ( n -- ) {: ord:n :}
   ord 0 < ord ndict@ >= or IF EXIT THEN
   \ A newly published row retires any prior fact for this reused ordinal.
   ord RECORD-LINK-CLEAR
   ord RECORD-PEND-IX @ = IF
      ord RECORD-PEND-EFF@ RECORD-PEND-SYM @ NORET-NEWEST RECORD-LINK-SET
      -1 RECORD-PEND-IX ! 0 RECORD-PEND-SYM ! 0 RECORD-PEND-EFF !
      EXIT
   THEN
   ord CK-CLOSED-IX @ = CK-CLOSED-SYM @ 0 <> and CK-CLOSED-OPEN @ 0 <> and IF  0 CK-CLOSED-OPEN !
      CK-CLOSED-SYM @ USIG-NEWEST CK-CLOSED-OFF@ = IF
         ord CK-CLOSED-OFF@ CK-CLOSED-SYM @ NORET-NEWEST RECORD-LINK-SET
      THEN
   THEN ;

;package
package CHECKER-REG
CAST: AS-RECORD-PUBLISHED ( n -- [ n -- ] )
EXPORT CHECK:RECORD-PUBLISHED-LOCAL
: RECORD-PUBLISHED ( n -- ) {: ord:n :}
   ord RECORD-PUBLISHED-LOCAL
   \ The source owner receives the engine event. A forwarded target call
   \ records its own facts but must not run the source observer a second time.
   SOURCE-OWNER-A @ DECLARATIONS = IF
      DECLARATIONS CHECKER-OWNER-EXT:PUBLICATION-USE-OFF + CELL-VIEW @
         dup 0 <> IF AS-RECORD-PUBLISHED ord swap execute
         ELSE drop THEN
   THEN
   TARGET-OWNER-A @ {: target:^ :}
   target NULL-PTR = target DECLARATIONS = or IF EXIT THEN
   target CHECKER-OWNER-ABI:HEADER-BYTES - CELL-VIEW @
      CHECKER-OWNER-ABI:MAGIC <> IF EXIT THEN
   target CELL - CELL-VIEW @
      CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF CELL + < IF EXIT THEN
   target CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF + CELL-VIEW @
      dup 0= IF drop EXIT THEN
   AS-RECORD-PUBLISHED ord swap execute ;
' RECORD-PUBLISHED DECLARATIONS CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF + xt!
;package
package CHECK

\ A later annotation updates the record the registrar actually selected.
\ Its symbol chooses the new control row only at this acceptance boundary;
\ a link never follows a name to a newer row. Its facts text, written
\ before, lacks the new tag: a build holds the amendment for its file's end.
: RECORD-CONTROL-AT! ( ^n n -- ) {: rec:^ sym:n :}
   rec NULL-PTR = IF EXIT THEN
   rec REC>INDEX {: ord:n :}
   ord RECORD-LINK-CURRENT? 0= IF EXIT THEN
   ord RECORD-LINK-CELL {: row:^ :}
   sym NORET-NEWEST {: control:n :}
   control row RLINK.CONTROL cells + !
   control RECORD-LINK-CONTROL-HI @ max RECORD-LINK-CONTROL-HI !
   ord sym HOLD-AMENDED ;

\ The name-keyed appender records NO intact evidence: every caller of it has
\ none to give.
: NORET-ADD {: s:str flag:n :}
   s CHECKER-RECORD-SYM flag 0 0 NORET-ADD-SYM ;

: NORET-SYM-AXIOM {: sym:n s:str flag:n nonzero:n :}
   sym BUILD-SYM-END @ < 0= IF
      s" checker: the kernel object has no row for " ERROR-TEXT:TYPE
      s ERROR-TEXT:TYPE
      S\" , which a no-return axiom names\n" ERROR-TEXT:TYPE
      s" " EXIT-STATUS:INTERNAL die
   THEN
   sym flag 0 0 sym NORET-CREATES@ sym NORET-SOURCE@ nonzero NORET-APPEND ;

: NORET-AXIOM {: s:str flag:n :}
   s PE-SYM-OF s flag 0 NORET-SYM-AXIOM ;

\ The axiom of a word that divides by the inputs DIV and throws the inputs
\ THROW, as a body's NORET.NONZERO masks.
: NORET-NONZERO-AXIOM {: s:str flag:n div:n throw:n :}
   s PE-SYM-OF s flag div throw NONZERO-PACK NORET-SYM-AXIOM ;

\ The axiom of a primitive whose one row is private to package PKG.
: NORET-PRIVATE-AXIOM {: pkg:str s:str flag:n :}
   pkg SYM-PRIVATE s SYM-INTERN  s flag 0 NORET-SYM-AXIOM ;

\ The axioms of the symbols KEYWORD-ROWS interns, a product's whole prefix.
: KEYWORD-AXIOMS ( -- )
   s" >r" CTL-CORE-OP NORET-AXIOM
   s" r>" CTL-CORE-OP NORET-AXIOM
   s" r@" CTL-CORE-OP NORET-AXIOM
   s" variable" INTRINSIC-VARIABLE INTRINSIC>CTL NORET-AXIOM
   s" constant" INTRINSIC-CONSTANT INTRINSIC>CTL NORET-AXIOM
   s" included" CTL-RENDERS NORET-AXIOM
   s" required" CTL-RENDERS NORET-AXIOM
   s" script-required" CTL-RENDERS NORET-AXIOM
   s" define-word" CTL-RENDERS NORET-AXIOM
   s" HB-TARGET-LINUX?" CTL-CORE-OP NORET-AXIOM
   s" HB-TARGET-MACOS?" CTL-CORE-OP NORET-AXIOM
   s" HB-TARGET-LINUX-X86-64?" CTL-CORE-OP NORET-AXIOM
   s" HB-TARGET-LINUX-ARM64?" CTL-CORE-OP NORET-AXIOM
   s" HB-TARGET-WASM?" CTL-CORE-OP NORET-AXIOM
   s" HB-TARGET-X86-64?" CTL-CORE-OP NORET-AXIOM
   s" HB-TARGET-WINDOWS?" CTL-CORE-OP NORET-AXIOM ;

\ A symbol's newest row wins, so create's one row carries all its facts.
: NORET-AXIOMS ( -- )
   s" throw" CTL-DEAD CTL-THROW or CTL-CORE-OP or 0 1 NORET-NONZERO-AXIOM
   s" die" CTL-DEAD NORET-AXIOM
   s" TASK" s" halt-throw" CTL-DEAD CTL-THROW or NORET-PRIVATE-AXIOM
   s" INTERPRETER" s" die-closed" CTL-DEAD NORET-PRIVATE-AXIOM
   s" PROFILER" s" die-closed" CTL-DEAD NORET-PRIVATE-AXIOM
   s" evaluate" CTL-RENDERS CTL-CORE-OP or INTRINSIC-TOP-ONLY INTRINSIC>CTL or NORET-AXIOM
   s" evaluate-closed" CTL-RENDERS NORET-AXIOM
   s" parse-name" CTL-PARSES NORET-AXIOM
   s" literal" CTL-RENDERS NORET-AXIOM
   s" compile," CTL-RENDERS NORET-AXIOM
   s" ;" CTL-RENDERS NORET-AXIOM
   s" EFFECT" s" ITEM" CTL-RENDERS NORET-PRIVATE-AXIOM
   s" EFFECT" SYM-PUBLIC s" VARIABLE-OF" SYM-INTERN  s" EFFECT:VARIABLE-OF" CTL-RENDERS 0 NORET-SYM-AXIOM
   s" create" CTL-PARSES CTL-CREATES or INTRINSIC-CREATE INTRINSIC>CTL or NORET-AXIOM
   s" 0=" CTL-CORE-OP CTL-ZERO-TRUE or NORET-AXIOM
   s" <>" CTL-CORE-OP NORET-AXIOM
   s" or" CTL-CORE-OP NORET-AXIOM
   s" and" CTL-CORE-OP NORET-AXIOM
   s" /" CTL-CORE-OP 1 0 NORET-NONZERO-AXIOM
   s" mod" CTL-CORE-OP 1 0 NORET-NONZERO-AXIOM
   s" /mod" CTL-CORE-OP 1 0 NORET-NONZERO-AXIOM
   s" dup" CTL-CORE-OP NORET-AXIOM
   s" drop" CTL-CORE-OP NORET-AXIOM
   s" swap" CTL-CORE-OP NORET-AXIOM
   s" over" CTL-CORE-OP NORET-AXIOM
   s" nip" CTL-CORE-OP NORET-AXIOM
   s" tuck" CTL-CORE-OP NORET-AXIOM
   s" rot" CTL-CORE-OP NORET-AXIOM
   s" -rot" CTL-CORE-OP NORET-AXIOM
   s" 2dup" CTL-CORE-OP NORET-AXIOM
   s" 2drop" CTL-CORE-OP NORET-AXIOM
   s" 2swap" CTL-CORE-OP NORET-AXIOM
   s" 2over" CTL-CORE-OP NORET-AXIOM
   s" 2>r" CTL-CORE-OP NORET-AXIOM
   s" 2r>" CTL-CORE-OP NORET-AXIOM
   s" 2r@" CTL-CORE-OP NORET-AXIOM
   s" >str" CTL-CORE-OP NORET-AXIOM
   s" execute" CTL-CORE-OP NORET-AXIOM
   s" catch" CTL-CORE-OP NORET-AXIOM
   s" finally" CTL-CORE-OP NORET-AXIOM
   s" C2-MEM" s" c2-invoke" CTL-CORE-OP NORET-PRIVATE-AXIOM
   s" @" INTRINSIC-CELL-FETCH INTRINSIC>CTL NORET-AXIOM
   s" !" INTRINSIC-CELL-STORE INTRINSIC>CTL NORET-AXIOM
   s" atomic!" INTRINSIC-ONE-CELL-STORE INTRINSIC>CTL NORET-AXIOM
   s" atomic-cas" INTRINSIC-ATOMIC-CAS INTRINSIC>CTL NORET-AXIOM
   s" xt!" INTRINSIC-ONE-CELL-STORE INTRINSIC>CTL NORET-AXIOM
   s" ptr-cell!" INTRINSIC-ONE-CELL-STORE INTRINSIC>CTL NORET-AXIOM
   s" depth" INTRINSIC-HIDE-ROW INTRINSIC>CTL NORET-AXIOM
   s" .s" INTRINSIC-HIDE-ROW INTRINSIC>CTL NORET-AXIOM
   s" ptr-field" INTRINSIC-RAW-FIELD INTRINSIC>CTL NORET-AXIOM ;

KEYWORD-AXIOMS
\ Every entry so far names a prefix symbol (NORET-AXIOM), so a
\ build's copy of the prefix holds no fact about an hb word.
NORET-P NORET-CAP-U 1 NORET-END STORE+
private

: NORET-SOURCE-RETIRE ( n n -- )
   {: off:n src:n :}
   off NORET-CELL NORET.SOURCE @ src <> IF EXIT THEN
   off NORET-CELL NORET.SYM @ {: sym:n :}
   sym NORET-NEWEST off 1 + <> IF EXIT THEN
   off NORET-CELL NORET-CTL@ {: ctl:n :}
   sym ctl XFER-FLAGS ctl XFER-DMASK ctl XFER-RMASK
   off NORET-CELL NORET.CREATES @ 0 off NORET-CELL NORET.NONZERO @ NORET-APPEND ;

\ --- kept `parses:` rows.
\ The `parses:` and `parses-through:` rows the load and the source pre-verifier
\ accept, by the symbol of the word each names; the newest row for a symbol
\ wins. The word's facts text says its row (render.f REND-PARSES) and a read of
\ the text keeps it again, so a check that never reads the file stating a row
\ still finds it. A row is three cells, the symbol, the count and the
\ terminators' byte count, then those bytes, each terminator followed by a
\ blank, padded to a cell. A frame rewinds the end.
$100 constant PROW-INIT
$0 constant PROW.SYM
$8 constant PROW.COUNT
$10 constant PROW.LEN
$18 constant PROW-HEAD
create PROW-BOOT PROW-INIT allot
PERSISTED-PTR-VARIABLE PROW-P   variable PROW-CAP-V   variable PROW-END
PROW-BOOT PROW-P !   PROW-INIT PROW-CAP-V !   0 PROW-END !
: PROW ( -- ^u8 ) PROW-P @ ;
PROW-P PROW-CAP-V 1 PROW-END STORE+

: PROW@ ( n n -- n ) {: at:n off:n :} PROW at + off + CELL-VIEW @ ;
: PROW! ( n n n -- ) {: v:n at:n off:n :} v PROW at + off + CELL-VIEW ! ;

\ The table is baked, so the retired rows' bytes are zeroed.
: PROW-REWIND ( n -- ) {: n:n :}
   n PROW-END @ < IF PROW n +  PROW-END @ n - >span ARENA-ZERO THEN
   n PROW-END ! ;

: PROW-ENSURE ( n -- ) {: need:n :}
   need PROW-CAP-V @ <= IF EXIT THEN
   need PROW-CAP-V @ 2 * max {: nc:n :}
   PROW-P PROW-CAP-V @ nc GROW
   nc PROW-CAP-V ! ;

\ Copies terminator S and a blank to byte LEN of the terminators of the row
\ the table's end would hold; the bytes copied so far.
: PROW-TERM+ ( str n -- n )
   {: s:str len:n :}
   WRITE-WINDOW-CK
   PROW-END @ PROW-HEAD + len + {: at:n :}
   at s STR:LEN + 1 + PROW-ENSURE
   s STR:DATA  PROW at +  s STR:LEN >span ARENA-COPY
   32  PROW at + s STR:LEN +  c!
   len s STR:LEN + 1 + ;

\ Keeps sym's row: count CNT and the LEN bytes PROW-TERM+ copied.
: PROW-ADD ( n n n -- )
   {: sym:n cnt:n len:n :}
   WRITE-WINDOW-CK
   PROW-END @ {: at:n :}
   at PROW-HEAD +  len CELL + 1 - CELL / cells + {: end:n :}
   end PROW-ENSURE
   sym at PROW.SYM PROW!
   cnt at PROW.COUNT PROW!
   len at PROW.LEN PROW!
   end PROW-END ! ;

: PROW-BLANKS ( str n -- n )
   {: s:str i:n :}
   i BEGIN dup s STR:LEN < IF dup s STR:DATA + c@ 32 <= ELSE RES-FALSE THEN WHILE 1 + REPEAT ;

: PROW-INK ( str n -- n )
   {: s:str i:n :}
   i BEGIN dup s STR:LEN < IF dup s STR:DATA + c@ 32 > ELSE RES-FALSE THEN WHILE 1 + REPEAT ;

\ Copies each blank-separated terminator of S from index I on, after the
\ LEN bytes copied before; the bytes copied.
: PROW-TERMS+ ( str n n -- n )
   {: s:str i:n len:n :}
   s i PROW-BLANKS {: from:n :}
   from s STR:LEN < 0= IF len EXIT THEN
   s from PROW-INK {: to:n :}
   s STR:DATA from +  to from -  >str len PROW-TERM+ {: next:n :}
   s to next RECURSE ;

\ Keeps sym's row: count CNT and terminators S, blank-separated.
: PROW-ADD-TEXT ( n n str -- )
   {: sym:n cnt:n s:str :}
   s 0 0 PROW-TERMS+ {: len:n :}
   sym cnt len PROW-ADD ;

: PROW-NEXT ( n -- n )
   dup PROW.LEN PROW@  CELL + 1 - CELL / cells +  PROW-HEAD + ;

\ Sym's newest row: its count and terminators, borrowed until the next row or
\ rewind, and true; false when none names it or its count is -1, the row
\ undefining the word appends.
: PROW-FIND ( n -- n str bool )
   {: sym:n :}
   0 0 BEGIN dup PROW-END @ < WHILE
      dup PROW.SYM PROW@ sym = IF nip dup 1 + swap THEN
      PROW-NEXT
   REPEAT drop {: row:n :}
   sym 0=  row 0=  or IF 0 PROW 0 >str RES-FALSE EXIT THEN
   row 1 - {: at:n :}
   at PROW.COUNT PROW@ 0 < IF 0 PROW 0 >str RES-FALSE EXIT THEN
   at PROW.COUNT PROW@  PROW at + PROW-HEAD +  at PROW.LEN PROW@ >str
   RES-TRUE ;

\ Undefining retires every fact the name carried, through NORET-APPEND: the
\ carry-forward of NORET-ADD-SYM would keep a definer's created effect or an
\ export's link alive under a retired name. It also retires every link naming
\ the word: the name defined afresh takes the symbol, while an export of the
\ old word still runs that word. The walk reads the entries present before it
\ and appends past them; a rollback rewinds them. A row of count -1 retires
\ the word's `parses:` row.
: UNDEFINE-SYM ( n -- )
   {: sym:n :}
   sym CHECKER-REC-SYM !
   E-ADD-DELETED
   sym RES-FALSE DFER-ADD-SYM
   sym -1 0 PROW-ADD
   sym 0 0 0 0 0 0 NORET-APPEND
   NORET-END @ NORET-ENTRY / 0 ?do i NORET-ENTRY * sym NORET-SOURCE-RETIRE loop ;


\ HELD-UNDEFINE's text: the package's length, a cell, the visibility, a byte,
\ then the package and the tail (CHECKER-SYM-IDENTITY).
: HOLD-UNDEFINE ( n -- )
   CHECKER-SYM-IDENTITY {: pkg:str name:str vis:n :}
   CELL 1 + pkg STR:LEN + name STR:LEN +  HELD-UNDEFINE HOLD {: at:^ :}
   pkg STR:LEN at CELL-VIEW !   vis at CELL + c!
   pkg STR:DATA  at CELL 1 + +  pkg STR:LEN >span ARENA-COPY
   name STR:DATA  at CELL 1 + + pkg STR:LEN +  name STR:LEN >span ARENA-COPY ;
\ `undefine` of the name the checker resolved to sym, held while a build's
\ space is open, so a link of the file's object replays it (READ-UNDEFINE).
: UNDEFINE ( n -- )
   {: sym:n :}
   BUILDING? IF sym HOLD-UNDEFINE THEN
   sym UNDEFINE-SYM ;
\ Replays the undefine HOLD-UNDEFINE held.
: READ-UNDEFINE ( str -- )
   {: s:str :}
   s STR:DATA CELL-VIEW @ {: pkgu:n :}
   s STR:DATA CELL + c@ {: vis:n :}
   s STR:DATA CELL 1 + + {: pkg:^ :}
   pkg pkgu >str vis  pkg pkgu +  s STR:LEN CELL 1 + - pkgu - >str  SYM-INTERN {: sym:n :}
   CHECKER-REC-SYM @ {: was:n :}
   sym UNDEFINE-SYM
   was CHECKER-REC-SYM ! ;
private

: CHECKER-DEFLINEAR ( str -- )
   CHECKER-AUTH-PACKAGE$ CT-ADD-LINEAR ;

SCRATCH{
variable NORET-FMEND
}SCRATCH

\ NORET-CTL = sym's newest packed control word (0 with no entry); NORET-FMEND =
\ that entry's end offset (the cache dependency). The per-symbol head answers
\ both in one load.
: NORET-SCAN-SYM {: sym:n :}
   0 NORET-CTL !
   0 NORET-FMEND !
   sym NORET-NEWEST dup 0= IF drop EXIT THEN
   1 - {: off:n :}
   off NORET-CELL NORET-CTL@ NORET-CTL !
   off NORET-ENTRY + NORET-FMEND ! ;

: CTL-WORD-SYM {: sym:n :}
   sym 0= IF 0 EXIT THEN
   HIDX-ENSURE
   HIDX-CTL-SYNC
   sym HIDX-CTL@ IF EXIT THEN
   drop
   sym NORET-SCAN-SYM
   NORET-CTL @ sym HIDX-CTL!
   NORET-FMEND @ HIDX-CTL-DEP+
   NORET-CTL @ ;

: CTL-FLAGS-SYM ( n -- n ) CTL-WORD-SYM XFER-FLAGS ;

\ A plain scalar is a type no body the load accepts rejects: what a body does with
\ a type variable rejects only a layout, pointer, callable, atom or linear value.
: LEFT-TAKES? ( n -- bool )
   T-RES dup TAG T-CON = swap LIN-CON? 0= and ;

\ Runs while EI-TV holds h's instance. A block part is no counted variable:
\ LEFT-BIND judges it.
: LEFT-TYPES ( n ^u8 -- ) {: sym:n h:^ :}
   OK @ 0=  sym CTL-FLAGS-SYM CTL-OPAQUE and 0=  or IF EXIT THEN
   h E-TVN@ {: tvn:n :}
   tvn LVM-CLEAR
   tvn h E-DIN@ RES-FALSE EN-COUNT  tvn h E-DOUT@ RES-TRUE EN-COUNT
   tvn h E-RIN@ RES-FALSE EN-COUNT  tvn h E-ROUT@ RES-TRUE EN-COUNT
   tvn 0 ?do
      i cells LVM-IN + @  i cells LVM-OUT + @  or 0 <> IF
         i cells EI-TV + @ LEFT-TAKES? 0= IF -1 TAKES-LEFT !  DW-TAKES LEFT-CALL! THEN
      THEN
   loop ;

EXPORT CHECKER-EFFECT-AUTHORITY:ENFORCED?

\ `>r` `r>` `r@` are compile keywords the engine matches before any lookup, so
\ their spelling is the word. Every other row is an engine word a package or a
\ redefinition can shadow, asked only when `core` says the token binds the
\ engine's own word (CTL-CORE-OP, TOK-CORE-OP?).
: RS-TOK? {: s:str core :}
   -1 RSH !
   s s" >r" STR:= IF RS->R ELSE
   s s" r>" STR:= IF RSR> ELSE
   s s" r@" STR:= IF RSR@ ELSE
   core IF
      s s" 2>r" STR:= IF RS2->R ELSE
      s s" 2r>" STR:= IF RS2R> ELSE
      s s" 2r@" STR:= IF RS2R@ ELSE
      s s" execute" STR:= IF RSEXEC ELSE
      s s" catch" STR:= IF RSCATCH ELSE
      s s" finally" STR:= IF RSFINALLY ELSE
      s s" c2-invoke" STR:= IF RS-C2-INVOKE ELSE
      0 RSH ! THEN THEN THEN THEN THEN THEN THEN
   ELSE 0 RSH ! THEN
   THEN THEN THEN
   RSH @ ;

: CTL-MASKS-SYM ( n -- n n ) CTL-WORD-SYM dup XFER-DMASK swap XFER-RMASK ;

: CTL-MASKS ( str -- n n ) {: s:str :}
   s CHECKER-FIND-ACTIVE-SYM CTL-MASKS-SYM ;

\ `id INTRINSIC`, at top level right after the source definition of an engine
\ word, tags it as that engine word, as `immediate` marks the latest word. A
\ replay never runs this line; the definition's end keeps the identity its
\ symbol carries.
\ The row declarers' ids also publish CTL-PARSES: each reads its row, but its
\ trusted body calls the registrar the scan rejects, so no checked body records
\ the flag its parse-name calls give.
: INTRINSIC-CTL ( n -- n ) {: id:n :}
   id INTRINSIC>CTL
   id INTRINSIC-PARSES =  id INTRINSIC-PARSES-THROUGH =  or  id INTRINSIC-NAMES =  or IF
      CTL-PARSES or
   THEN ;

: INTRINSIC ( n -- ) {: id:n :}
   CK-CLOSED-SYM @ {: sym:n :}
   sym CTL-FLAGS-SYM CTL-INTRINSIC-MASK invert and  id INTRINSIC-CTL or {: flags:n :}
   sym flags sym CTL-MASKS-SYM NORET-ADD-SYM
   CK-CLOSED-IX @ ndict@ < IF
      CK-CLOSED-IX @ REC-AT sym RECORD-CONTROL-AT!
   THEN ;

: EFFECT-EXTERNAL-SYM? ( n -- bool )
   CTL-FLAGS-SYM EFFECT-EXTERNAL and 0 <> ;

\ When the engine's global wordlist claims the token: the global symbol the
\ store keeps that engine word's facts under (0 when it holds none).
: ENGINE-WORD-SYM ( str -- n bool )
   {: s:str :}
   s CHECKER-GLOBAL-SYM? SYM-DELETED? IF 0 RES-FALSE EXIT THEN
   s BOOT:GLOBAL-WL CK-WL-CLAIMS? 0= IF 0 RES-FALSE EXIT THEN
   s CHECKER-GLOBAL-SYM? RES-TRUE ;

\ The engine compiles a TRUSTED: body's call to a global a used public shadows
\ as a call to the global, so the shadow the quiet walk defers falls back here.
: CHECKER-RUN-SYM ( str -- n bool )
   {: s:str :}
   s CHECKER-FIND-QUIET-SYM dup 0 <> IF RES-TRUE EXIT THEN drop
   s ENGINE-WORD-SYM ;

\ The engine's top-level find looks for the tail of PKG:TAIL in the global
\ wordlist when PKG is the open package and its public wordlist lacks the tail.
: OPEN-TAIL-GLOBAL? ( str -- n bool )
   {: s:str :}
   s CHECKER-QUALIFIED? 0= IF 0 RES-FALSE EXIT THEN
   CHECKER-PKG-CONTEXT {: pkg:str mode:n :}
   mode CHECKER-PACKAGE-NONE =  CHECKER-QPKG$ pkg STR:=CI 0=  or IF
      0 RES-FALSE EXIT
   THEN
   CHECKER-QTAIL$ ENGINE-WORD-SYM ;

: TOP-PUBLIC-REC ( -- ^n )
   CHECKER-QPKG$ CHECKER-QTAIL$ CHECKER-PUBLIC-SYM? {: pub:n :}
   pub 0 <> IF
      pub SYM-VISIBLE 0= IF NULL-PTR EXIT THEN
      pub SYM-DELETED? IF NULL-PTR EXIT THEN
   THEN
   CHECKER-QPKG$ BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE {: rec:^ :}
   rec NULL-PTR = IF NULL-PTR EXIT THEN
   rec @ {: wid:n :}
   wid 0= IF NULL-PTR EXIT THEN
   CHECKER-QTAIL$ wid CHECKER-RESOLVE:WL-PROBE ;

\ ENGINE-WORD-SYM's answer with the global wordlist's record of s, or of its
\ tail: CK-WL-CLAIMS? made that name the part's dependency.
: ENGINE-WORD-REC ( n bool str -- n ^n bool )
   {: sym:n ok:bool s:str :}
   ok 0= IF sym NULL-PTR RES-FALSE EXIT THEN
   s CHECKER-QUALIFIED? IF CHECKER-QTAIL$ ELSE s THEN
   BOOT:GLOBAL-WL xref-search-wl {: rec:^ :}
   sym rec RES-TRUE ;

\ A cold published package primitive may have no user record. A successful walk
\ can also select a dictionary record before the lazy checker symbol exists.
: TOP-BOUND-SYM ( str n -- n ^n bool )
   {: s:str sym:n :}
   BIND-REC @ {: rec:^ :}
   sym 0 <> IF
      sym USIG-NEWEST-VISIBLE 0 <> IF sym rec RES-TRUE EXIT THEN
      s CHECKER-QUALIFIED? 0= IF
         s BOOT:GLOBAL-WL CK-WL-CLAIMS? IF sym rec RES-TRUE EXIT THEN
      THEN
   THEN
   WALK-REC @ IF sym rec RES-TRUE EXIT THEN
   s CHECKER-QUALIFIED? IF
      TOP-PUBLIC-REC {: pub:^ :}
      pub NULL-PTR <> IF sym pub RES-TRUE EXIT THEN
      s OPEN-TAIL-GLOBAL? s ENGINE-WORD-REC EXIT
   THEN
   s ENGINE-WORD-SYM s ENGINE-WORD-REC ;

\ 0 and false when `using` rejects it: the load runs no word for a shadowed or
\ ambiguous name, so no engine word of that name stands in.
: CHECKER-TOP-SYM ( str -- n bool )
   {: s:str :}
   s WALK {: sym:n why:n :}
   why 0 <> IF
      why FQSYM-DEFERRED? 0= IF s why RAISE THEN
      0 RES-FALSE EXIT
   THEN
   s sym TOP-BOUND-SYM nip ;

: TOP-CONTROL ( n -- n bool ) {: sym:n :}
   sym 0 <> IF sym CTL-FLAGS-SYM sym DFER-FIND-SYM EXIT THEN
   0 RES-FALSE ;

: TYPES-MARK ( n bool -- ) {: flags:n deferred:bool :}
   flags CTL-RENDERS and 0 <> deferred or IF
      RENDER-TYPE-MARK$ CHECKER-GLOBAL-SYM drop EXIT
   THEN
   flags CTL-NOMINAL and 0 <> IF TYPE-MARK$ CHECKER-RECORD-SYM drop THEN ;

\ May the word define words no source text spells? A deferred word may: it runs
\ whatever word was set, a renderer or a definer among them.
: CHECKER-VERIFY-RENDERS ( str n -- bool )
   {: s:str mask:n :}
   s CHECKER-TOP-SYM IF
      TOP-CONTROL {: flags:n deferred:bool :}
      mask CTL-NOMINAL and 0 <> IF flags deferred TYPES-MARK THEN
      flags mask and 0 <> deferred or
   ELSE drop RES-FALSE THEN
   dup IF CHECKER-UNSEEN-MARK THEN ;

\ A word that renders source reads none of the tokens after it: the text it
\ hands the loader is the only source its parsing words see.
: TOP-RUNS ( n bool bool -- n )
   {: flags:n deferred:bool runs:bool :}
   runs 0= IF -1 EXIT THEN
   flags CTL-PARSES and 0 <> deferred or IF 2 EXIT THEN
   -1 ;

\ A deferral's token in backticks.
: DW-CODE ( str -- ) {: t:str :}
   96 REJECTION:EMIT1  t REJECTION:EMIT-STR  96 REJECTION:EMIT1 ;
\ What the check left to the run at the token t, and why; NS is the call
\ a DW-MAYJOIN names.
: DW-MESSAGE ( str n str -- ) {: t:str why:n ns:str :}
   why DW-PARSER = IF
      s" the check leaves the source after " REJECTION:EMIT-STR  t DW-CODE
      s"  to the run because no `parses:` row says what it reads" REJECTION:EMIT-STR EXIT
   THEN
   why DW-DEFER = IF
      s" the check leaves the source after " REJECTION:EMIT-STR  t DW-CODE
      s"  to the run because a deferred word may read any of it" REJECTION:EMIT-STR EXIT
   THEN
   why DW-PARSES = IF
      s" the check leaves to the run what " REJECTION:EMIT-STR  t DW-CODE
      s"  reads, and goes on after the operands its `parses:` row states" REJECTION:EMIT-STR EXIT
   THEN
   why DW-RENDERER = IF
      s" the check leaves the source " REJECTION:EMIT-STR  t DW-CODE
      s"  renders to the run because no `generates:` row or group declares it" REJECTION:EMIT-STR EXIT
   THEN
   why DW-TYPE = IF
      s" the check leaves type " REJECTION:EMIT-STR  t DW-CODE
      s"  to the run because no declaration the check completed declares it" REJECTION:EMIT-STR EXIT
   THEN
   why DW-RENDERED = IF
      s" the check leaves " REJECTION:EMIT-STR  t DW-CODE
      s"  to the run because rendered source may change what it does" REJECTION:EMIT-STR EXIT
   THEN
   why DW-ROOTS = IF
      s" the check leaves the source after " REJECTION:EMIT-STR  t DW-CODE
      s"  to the run because " REJECTION:EMIT-STR  t DW-CODE
      s"  may move the source root" REJECTION:EMIT-STR EXIT
   THEN
   why DW-COUNT = IF
      s" the check leaves buffer byte count " REJECTION:EMIT-STR  t DW-CODE
      s"  to the run because only the run defines its value" REJECTION:EMIT-STR EXIT
   THEN
   why DW-CATCH = IF
      s" the check leaves this definition from " REJECTION:EMIT-STR  t DW-CODE
      s"  on to the run because only the run can tell whether what " REJECTION:EMIT-STR
      t DW-CODE  s"  runs throws" REJECTION:EMIT-STR EXIT
   THEN
   why DW-QUOT = IF
      s" the check leaves this definition from " REJECTION:EMIT-STR  t DW-CODE
      s"  on to the run because only the run can tell whether a quotation is kept or what it does"
      REJECTION:EMIT-STR EXIT
   THEN
   why DW-TAKES = IF
      s" the check leaves this definition from " REJECTION:EMIT-STR  t DW-CODE
      s"  on to the run because only the run can tell which types " REJECTION:EMIT-STR
      t DW-CODE  s"  takes" REJECTION:EMIT-STR EXIT
   THEN
   why DW-ZERO = IF
      s" the check leaves this definition from " REJECTION:EMIT-STR  t DW-CODE
      s"  on to the run because only the run can tell whether " REJECTION:EMIT-STR
      t DW-CODE  s"  divides by or throws its 0" REJECTION:EMIT-STR EXIT
   THEN
   why DW-MAYDIE = IF
      s" the check leaves this definition from " REJECTION:EMIT-STR  t DW-CODE
      s"  on to the run because only the run can tell whether the call before it returns"
      REJECTION:EMIT-STR EXIT
   THEN
   why DW-MAYJOIN = IF
      s" the check leaves this definition from " REJECTION:EMIT-STR  t DW-CODE
      s"  on to the run because only the run can tell whether " REJECTION:EMIT-STR
      ns DW-CODE  s"  returns" REJECTION:EMIT-STR EXIT
   THEN
   s" the check cannot follow the source from " REJECTION:EMIT-STR  t DW-CODE
   s"  on and leaves it to the run" REJECTION:EMIT-STR ;
: DW-LABEL ( n -- ) {: why:n :}
   why DW-PARSER = IF s" parses with no `parses:` row" REJECTION:EMIT-STR EXIT THEN
   why DW-DEFER = IF s" deferred word at top level" REJECTION:EMIT-STR EXIT THEN
   why DW-PARSES = IF s" reads its operands at run time" REJECTION:EMIT-STR EXIT THEN
   why DW-RENDERER = IF s" renders undeclared source" REJECTION:EMIT-STR EXIT THEN
   why DW-TYPE = IF s" type known only to the run" REJECTION:EMIT-STR EXIT THEN
   why DW-RENDERED = IF s" may depend on rendered source" REJECTION:EMIT-STR EXIT THEN
   why DW-ROOTS = IF s" may move the source root" REJECTION:EMIT-STR EXIT THEN
   why DW-COUNT = IF s" value known only to the run" REJECTION:EMIT-STR EXIT THEN
   why DW-QUOT = IF s" a quotation only the run can judge" REJECTION:EMIT-STR EXIT THEN
   why DW-TAKES = IF s" a type only the run can judge" REJECTION:EMIT-STR EXIT THEN
   why DW-CATCH = IF s" what it runs may throw" REJECTION:EMIT-STR EXIT THEN
   why DW-ZERO = IF s" a zero only the run can judge" REJECTION:EMIT-STR EXIT THEN
   why DW-MAYDIE = IF s" follows a call that may never return" REJECTION:EMIT-STR EXIT THEN
   why DW-MAYJOIN = IF s" a path here may never return" REJECTION:EMIT-STR EXIT THEN
   s" not checked from here" REJECTION:EMIT-STR ;
\ What lifts the deferral, or what the run does where nothing can; a `parses:`
\ row's or rendered source's has nothing to write, so no help.
: DW-HELP ( str n str -- ) {: t:str why:n ns:str :}
   why DW-PARSES =  why DW-RENDERED =  or IF EXIT THEN
   REJECTION:HELP
   why DW-PARSER = IF
      s" write `parses: " REJECTION:EMIT-STR  t REJECTION:EMIT-STR
      s"  n` or `parses-through: " REJECTION:EMIT-STR  t REJECTION:EMIT-STR
      s"  n ( END )` after the definition of " REJECTION:EMIT-STR  t DW-CODE
      s" , or call it through a word that has such a row" REJECTION:EMIT-STR EXIT
   THEN
   why DW-DEFER = IF
      s" call " REJECTION:EMIT-STR  t DW-CODE  s"  from a definition" REJECTION:EMIT-STR EXIT
   THEN
   why DW-RENDERER = IF
      s" if " REJECTION:EMIT-STR  t DW-CODE
      s"  makes a word from the name after it, write `generates: " REJECTION:EMIT-STR
      t REJECTION:EMIT-STR
      s"  ( effect )` after its definition, or declare a foreign function with a `FUNCTION:` group"
      REJECTION:EMIT-STR EXIT
   THEN
   why DW-TYPE = IF
      s" declare " REJECTION:EMIT-STR  t DW-CODE
      s"  before its use; a declaration left to the run is reported at its own warning" REJECTION:EMIT-STR EXIT
   THEN
   why DW-ROOTS = IF
      s" the run loads the files later requires name from the root it sets" REJECTION:EMIT-STR EXIT
   THEN
   why DW-COUNT = IF
      s" write the value as a number or a constant's name directly before `constant`, and the check reads it"
      REJECTION:EMIT-STR EXIT
   THEN
   why DW-QUOT = IF
      s" use a quotation that reads no local, calls only words the check judges and does only "
      REJECTION:EMIT-STR  s" what the type that takes it states, " REJECTION:EMIT-STR
      s" or state the rest in that type, and the check judges " REJECTION:EMIT-STR  t DW-CODE EXIT
   THEN
   why DW-TAKES = IF
      s" write the types " REJECTION:EMIT-STR  t DW-CODE
      s"  takes in its signature in place of its type variables, and the check judges the types of each use"
      REJECTION:EMIT-STR EXIT
   THEN
   why DW-CATCH = IF
      s" keep the words the check leaves to the run out of all that the caught quotation calls"
      REJECTION:EMIT-STR EXIT
   THEN
   why DW-ZERO = IF
      s" keep the words the check leaves to the run out of all that " REJECTION:EMIT-STR
      t DW-CODE  s"  calls, and the check judges the 0" REJECTION:EMIT-STR EXIT
   THEN
   why DW-MAYDIE = IF
      s" keep the words the check leaves to the run out of all that the call before "
      REJECTION:EMIT-STR  t DW-CODE
      s"  calls, and the check judges whether it returns" REJECTION:EMIT-STR EXIT
   THEN
   why DW-MAYJOIN = IF
      s" keep the words the check leaves to the run out of all that " REJECTION:EMIT-STR
      ns DW-CODE  s"  calls, and the check judges whether it returns" REJECTION:EMIT-STR EXIT
   THEN
   s" rewrite the code from " REJECTION:EMIT-STR  t DW-CODE
   s"  on with words whose effects the check knows" REJECTION:EMIT-STR ;

\ A deferral warns at its token s. Its cause and stop clear once written, so
\ one whose site records no cause says only that the check could not follow it.
: CHECKER-VERIFY-DEFERRED ( str -- )
   {: s:str :}
   DEFER-WHY @ {: why:n :}
   DEFER-NAME-A @ DEFER-NAME-U @ {: na:^ nu:n :}
   DEFER-STOP @ 0 <> {: stop:bool :}
   stop IF s" W-CHECK-STOPPED" ELSE s" W-CHECK-DEFERRED" THEN REJECTION:WARN
   s why na nu >str DW-MESSAGE
   stop IF
      s" ; the check stops at " REJECTION:EMIT-STR  s DW-CODE
      s"  and checks nothing after it in this file or any file that loads it"
      REJECTION:EMIT-STR
   THEN
   s REJECTION:AT  why DW-LABEL
   s why na nu >str DW-HELP
   REJECTION:KEEP
   0 DEFER-WHY !  0 DEFER-STOP !  NULL-PTR DEFER-NAME-A !  0 DEFER-NAME-U ! ;

\ The body is asserted, never judged, but what running it may do is what its
\ calls may do, and one bound nowhere may name any word, so it brings them all.
: CHECKER-VERIFY-REACH ( str str -- )
   {: s:str ns:str :}
   s CHECKER-RUN-SYM IF CTL-FLAGS-SYM CTL-INHERITED and
   ELSE drop CTL-INHERITED THEN {: reach:n :}
   ns CHECKER-RECORD-SYM {: rec:n :}
   rec CTL-WORD-SYM {: ctl:n :}
   ctl XFER-FLAGS {: old:n :}
   old reach or old = IF EXIT THEN
   rec old reach or ctl XFER-DMASK ctl XFER-RMASK NORET-ADD-SYM ;

\ A private or ABI-only row is not a callable source effect. Primitive-only rows
\ are excluded.
: CHECKER-RESOLVES? ( str -- bool ) {: s:str :}
   s CHECKER-FIND-ACTIVE-SYM {: sym:n :}
   sym CHECKER-FIND-USIG-SYM 0= IF RES-FALSE EXIT THEN
   sym EFFECT-EXTERNAL-SYM? ;

;package
package CHECKER-EFFECT-AUTHORITY
private
EXPORT CHECK:CTL-FLAGS-SYM
EXPORT CHECK:CTL-MASKS-SYM
EXPORT CHECK:DOES-EFF-TAKE
EXPORT CHECK:NORET-ADD-CREATES
EXPORT CHECK:NORET-CREATES@
EXPORT CHECK:NORET-NONZERO@
EXPORT CHECK:WRAP-TAKE
\ Both takes are unconditional, so a latch never outlives one record. An entry
\ appended for the authority bit alone carries the symbol's masks forward.
: STORE ( n bool -- ) {: sym:n external:bool :}
   DOES-EFF-TAKE WRAP-TAKE {: latched:n wrapped:n :}
   external IF latched 0 <> IF latched ELSE wrapped THEN ELSE 0 THEN {: creates:n :}
   sym CTL-FLAGS-SYM {: old:n :}
   old EFFECT-EXTERNAL CTL-GENERATES or invert and
   external IF EFFECT-EXTERNAL or THEN {: flags:n :}
   old flags <>  creates sym NORET-CREATES@ <>  or IF
      sym flags sym CTL-MASKS-SYM creates sym NORET-NONZERO@
      NORET-ADD-CREATES
   THEN ;

EXPORT CHECKER-OVERLAY:PUBLISH-SYM

\ Each record is then published to the checker overlay, so a replay's later
\ bodies bind its name through the engine.
: INSTALL ( -- ) [: over >r STORE r> PUBLISH-SYM ;] is PUBLISH-XT ;
INSTALL
;package
package CHECK

\ ---- what a definer creates, asked about a resident definer -------------------
\ The created word is registered from the rows the clause certified, not
\ re-parsed text: instantiating them keeps each type variable's kind.
: CHECKER-CREATES-SYM? ( n -- n )           \ sym's created effect, offset+1, 0 = not a definer
   NORET-CREATES@ ;

: CHECKER-RECORD-CREATED ( str n -- bool ) {: ns:str dsym:n :}
   dsym CHECKER-CREATES-SYM? dup 0= IF drop RES-FALSE EXIT THEN
   1 - E-PTR {: rec:^ :}
   NEW
   rec E-INST-RESET
   rec E-DIN@ E-INST  rec E-DOUT@ E-INST
   rec E-RIN@ E-INST  rec E-ROUT@ E-INST
   ns CHECKER-REC-NAME!
   rec E-HASR@ 0 <> RES-TRUE E-ADD-EFFECT DL-TAKE
   RES-TRUE ;

: PTX-BARRIER-SET ( n -- ) {: sym:n :}
   sym CTL-FLAGS-SYM CTL-BARRIER or {: flags:n :}
   sym flags sym CTL-MASKS-SYM NORET-ADD-SYM ;
: PTX-BARRIER-SET-INSTALL ( -- ) [: PTX-BARRIER-SET ;] is PTX-BARRIER-SET-XT ;
PTX-BARRIER-SET-INSTALL

\ The resolved symbol of the current body token (0 for literals, definers and
\ memory tokens).
variable CURSYM
0 CURSYM !

: CTL-FLAGS-CUR ( -- n )
   CURSYM @ CTL-FLAGS-SYM ;

: DEAD-CUR? ( -- bool )
   CTL-FLAGS-CUR CTL-DEAD and 0 <> ;

: MAYDEAD-CUR? ( -- bool )
   CTL-FLAGS-CUR CTL-MAYDEAD and 0 <> ;

: THROW-CUR? ( -- bool )
   CTL-FLAGS-CUR CTL-THROW and 0 <> ;

\ A symbol with no entry answers 0 0: every input overwritten. The return row
\ pairs nothing: a signature declares no return input (`| U -- U` only).
: CALL-THROW-EDGE ( -- )
   CURSYM @ CTL-MASKS-SYM {: dk:n rk:n :}
   XE-PD @ DCUR @ dk XBASE-D CALL-DIN @ CALL-EDGE-MASK
   XE-PR @ RCUR @ rk XBASE-R 0 CALL-EDGE-MASK
   THROW-EDGE ;

\ ---- the inputs a body always divides by or throws ------------------------
0 constant NZ-OTHER
1 constant NZ-MOVE
SCRATCH{
variable NZ-IN   variable NZ-TAKEN   variable NZ-DIV   variable NZ-THROW
}SCRATCH

: NZ-RESET ( -- )
   NZ-OTHER NZ-IN !  XFER-MASK-ALL NZ-TAKEN !  0 NZ-DIV !  0 NZ-THROW ! ;

: NZ-MOVED ( -- ) NZ-MOVE NZ-IN ! ;

: NZ-SEED? ( n -- bool )
   P>TYPE T-RES {: t:n :}
   t TAG T-CON <> IF RES-FALSE EXIT THEN
   t PAY INT-FAM? ;

\ Row ROW with CP-ARG on each seeded input, its top at index I; the nodes are
\ copies, so the declared row keeps no fact.
: NZ-SEED-ROW ( n n -- n ) {: row:n i:n :}
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF node EXIT THEN
   i NONZERO-INPUTS >= IF node EXIT THEN
   node P>REST i 1 + RECURSE {: rest:n :}
   node NZ-SEED? {: seed:bool :}
   seed 0=  rest node P>REST R-RES =  and IF node EXIT THEN
   node rest P-COPY {: copy:n :}
   seed IF CP-ARG i 0 0 CP-NEW copy P-PROOF! THEN
   copy ;

: NZ-SEED ( -- )
   DCUR @ 0 NZ-SEED-ROW DCUR !
   0 NZ-TAKEN ! ;

\ Whether MARKS has input I always divided by, and always thrown.
: NZ-MARKS ( n n -- bool bool ) {: i:n marks:n :}
   marks i rshift 1 and 0 <>
   marks NONZERO-INPUTS i + rshift 1 and 0 <> ;

\ Sets bit BIT of NZ-DIV and NZ-THROW where MARKS marks input I; true when
\ either is set.
: NZ-MARK ( n n n -- bool ) {: bit:n i:n marks:n :}
   i marks NZ-MARKS {: div:bool thr:bool :}
   div IF NZ-DIV @ bit or NZ-DIV ! THEN
   thr IF NZ-THROW @ bit or NZ-THROW ! THEN
   div thr or ;

\ Input j, popped as the callee's input i, exactly paired or not.
: NZ-ARG ( n n bool n -- ) {: j:n i:n exact:bool marks:n :}
   1 j lshift {: bit:n :}
   exact  i NONZERO-INPUTS < and  NZ-TAKEN @ bit and 0= and IF
      bit i marks NZ-MARK IF EXIT THEN
   THEN
   NZ-TAKEN @ bit or NZ-TAKEN ! ;

\ The cells a call popped from row PRE to leave row POST.
: NZ-POPPED ( n n -- n ) {: pre:n post:n :}
   pre ROW-TERMS  pre post ROW-COMMON ROW-TERMS - ;

\ The popped cell on top of ROW, and whether its pairing with the callee's
\ input is still exact.
: NZ-CELL ( n bool -- n bool ) {: row:n exact:bool :}
   row R-RES {: node:n :}
   node  exact node NZ-PLAIN? and ;

\ The transition of the token just walked.
: NZ-STEP ( -- )
   NZ-IN @ NZ-OTHER = IF XFER-MASK-ALL NZ-TAKEN ! THEN ;

\ The masks NORET.NONZERO records for the body just walked.
: NZ-FACT ( -- n ) NZ-DIV @ NZ-THROW @ NONZERO-PACK ;

\ ---- a literal 0 at an input the callee always divides by or throws --------
\ A zero divisor has no quotient, and 0 means no error, so `0 throw` always
\ throws E-THROW-ZERO; a redefinition of an engine spelling is marked by its
\ own body.

\ True when input I, from the top, of the encoded row at OFF is declared an
\ integer: only such an input is seeded (NZ-SEED?), so only it can be marked.
: EN-INT-AT? ( n n -- bool ) {: off:n i:n :}
   off 0= IF RES-FALSE EXIT THEN
   off E-PTR {: e:^ :}
   e EN.TAG @ EN-PUSH <> IF RES-FALSE EXIT THEN
   i 0 > IF e EN.B @ i 1 - RECURSE EXIT THEN
   e EN.A @ dup 0= IF drop RES-FALSE EXIT THEN
   E-PTR {: c:^ :}
   c EN.TAG @ EN-CON <> IF RES-FALSE EXIT THEN
   c EN.A @ INT-FAM? ;

\ True when NODE, the callee's input I under MARKS, holds a literal 0 at a marked
\ input; then the call is rejected. An opaque callee may lack a mark the load sets.
: ZERO-AT? ( n n n -- bool ) {: node:n i:n marks:n :}
   node P>PROOF {: pf:n :}
   pf CP-LIT? 0= IF RES-FALSE EXIT THEN
   pf CP-ID 0 <> IF RES-FALSE EXIT THEN
   i marks NZ-MARKS {: div:bool thr:bool :}
   div thr or 0= IF
      CTL-FLAGS-CUR CTL-OPAQUE and 0 <> IF
         CURSYM @ CHECKER-FIND-USIG-SYM IF
            FEP @ E-DIN@ i EN-INT-AT? IF DW-ZERO LEFT-CALL! THEN
         THEN
      THEN
      RES-FALSE EXIT
   THEN
   div IF MD-DIV-ZERO ELSE MD-THROW-ZERO THEN MDIAG!
   i MDIAG-ZIN !
   0 OK !
   RES-TRUE ;

\ The call of CURSYM just stepped from row PRE: each cell it popped, the
\ callee's input i, is checked for a literal 0 and steps the NZ machine.
: NZ-CALL-CELLS ( n -- ) {: pre:n :}
   CURSYM @ NORET-NONZERO@ {: marks:n :}
   pre DCUR @ NZ-POPPED {: popped:n :}
   pre RES-TRUE
   popped 0 ?do   \ ( row exact )
      over R-RES TAG S-PUSH <> IF leave THEN
      NZ-CELL
      dup  OK @ 0 <> and  i NONZERO-INPUTS < and IF
         over i marks ZERO-AT? drop
      THEN
      over P>PROOF dup CP-ARG? IF
         CP-ID over i swap marks NZ-ARG
      ELSE drop THEN
      swap P>REST swap
   loop 2drop
   NZ-MOVED ;

\ The current token is a block collective.
: BARRIER-CUR? ( -- bool )
   CTL-FLAGS-CUR CTL-BARRIER and 0 <> ;

\ --- retired-token set --------------------------------------------------------
\ An undefined token only makes CHECK return 1, and later source could define a
\ global of the same spelling, so a bare global use rejects with verdict 0.
: RETIRED-TOK? ( str -- bool ) {: s:str :}
   s s" pf-begin" STR:=CI IF RES-TRUE EXIT THEN
   s s" pf-add" STR:=CI IF RES-TRUE EXIT THEN
   s s" pf-publish" STR:=CI IF RES-TRUE EXIT THEN
   s s" pf-release" STR:=CI IF RES-TRUE EXIT THEN
   s s" pf-finalize" STR:=CI IF RES-TRUE EXIT THEN
   s s" pf-commit" STR:=CI IF RES-TRUE EXIT THEN
   s s" pf-rollback" STR:=CI ;

\ --- unsafe definers ----------------------------------------------------------
\ Unsafety is a property of the word, not its spelling.
\ Ids 11..15 mark a declaration: a word that runs only at top level.
: DECLARATION-SYM? ( n -- bool ) {: sym:n :}
   sym 0= IF RES-FALSE EXIT THEN
   sym CTL-FLAGS-SYM CTL>INTRINSIC {: id:n :}
   id INTRINSIC-PARSES >= id INTRINSIC-TOP-ONLY <= and ;

\ Ids 11..14: a declaration a build runs as hb's own word, found by name, so
\ no second name reaches it. A top-only word (id 15) runs as the program's.
: HOST-DECLARATION-SYM? ( n -- bool ) {: sym:n :}
   sym 0= IF RES-FALSE EXIT THEN
   sym CTL-FLAGS-SYM CTL>INTRINSIC {: id:n :}
   id INTRINSIC-PARSES >= id INTRINSIC-DECLARATION <= and ;

: CLAUSE-NAME ( str -- str ) {: ns:str :}
   DOES-CLAUSE:SUFFIX$ {: ss:str :}
   ns STR:LEN ss STR:LEN + TOKBUF-ENSURE
   ns STR:DATA NMB ns STR:LEN CCOPY
   ss STR:DATA NMB ns STR:LEN + ss STR:LEN CCOPY
   NMB ns STR:LEN ss STR:LEN + >str ;

EXPORT CHECKER-OVERLAY:CLAUSE

\ The clause record of the does> definer or export NS in a replay, under the
\ name as written, which CLAUSE reads before anything writes NMB again.
: CHECKER-SOURCE-CLAUSE ( str -- ) {: ns:str :}
   ns  ns CLAUSE-NAME  CLAUSE ;

\ --- EXPORT: alias an existing word's checked effect under its own tail -----
\ `EXPORT NAME` in an open package section publishes NAME's effect under NAME's
\ tail in the current package scope: one word, two names.
global

\ CAST: legality rejects. A cast retypes between two single-cell machine types;
\ the gate rejects anything wider.
7129 constant E-CAST-ARITY    \ identity sig is not one term per side over the same row
7130 constant E-CAST-CLASS    \ in/out is not one machine cell a cast may retype
7131 constant E-CAST-FAM      \ in/out names an undeclared family/type
7137 constant E-CAST-LINEAR   \ a linear type or type variable in in/out
7147 constant E-CAST-MINT     \ a pointer or quotation output outside private
\ E-CAST-SCOPE: a cast would erase or introduce a scope dependency.
7151 constant E-CAST-SCOPE
\ `linear:` rejects: the arity and unknown-type shapes are the cast block's own
\ E-CAST-ARITY and E-CAST-FAM.
7195 constant E-LINEAR-PAYLOAD \ not one token and a payload it may carry
7196 constant E-LINEAR-OWNER  \ the linear type was not declared by this package
7197 constant E-LINEAR-SCOPE  \ the row is outside its owner's private section
private

: EXPORT-TAIL$ ( str -- str ) {: s:str :}
   s CHECKER-QUALIFIED? IF CHECKER-QTAIL$ EXIT THEN
   s ;

\ Each names the operand s as the program wrote it.
: EXPORT-UNSAFE ( str -- ) {: s:str :}
   s" E-EXPORT-UNSAFE" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is an internal engine word, which no package may export" REJECTION:EMIT-STR
   s REJECTION:AT  s" internal to the engine" REJECTION:EMIT-STR
   REJECTION:HELP  s" export a public word instead" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: EXPORT-DECLARATION ( str -- ) {: s:str :}
   s" E-EXPORT-UNSAFE" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is a declaration hb runs under its own name, so no package may export it"
   REJECTION:EMIT-STR
   s REJECTION:AT  s" declaration" REJECTION:EMIT-STR
   REJECTION:HELP  s" call `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` at top level instead of exporting it" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: EXPORT-PRIM ( str -- ) {: s:str :}
   s" E-EXPORT-PRIM" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is a primitive, which a package cannot export" REJECTION:EMIT-STR
   s REJECTION:AT  s" primitive" REJECTION:EMIT-STR
   REJECTION:HELP  s" call `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` directly: a primitive is visible in every package" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: EXPORT-JUDGED ( str -- ) {: s:str :}
   s" E-EXPORT-PRIM" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is built into the checker, which judges each use by what it does,"
   REJECTION:EMIT-STR  s"  so it has no effect to export" REJECTION:EMIT-STR
   s REJECTION:AT  s" built in" REJECTION:EMIT-STR
   REJECTION:HELP  s" drop the export: `" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" ` is visible in every package" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: EXPORT-UNDEFINED ( str -- ) {: s:str :}
   s" E-EXPORT-UNDEFINED" REJECTION:OPEN
   s" cannot find word `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` to export" REJECTION:EMIT-STR
   s REJECTION:AT  s" not found" REJECTION:EMIT-STR
   REJECTION:HELP  s" define `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` before exporting it, or check its spelling" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The source's own definition was rejected, so its row holds no checked effect.
: EXPORT-REJECTED ( str -- ) {: s:str :}
   s" E-EXPORT-UNDEFINED" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` was rejected where it is defined, so it has no checked effect to export"
   REJECTION:EMIT-STR
   s REJECTION:AT  s" rejected definition" REJECTION:EMIT-STR
   REJECTION:HELP  s" fix the definition of `" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" ` before exporting it" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

EXPORT CHECKER-RESOLVE:EXPORT-PRIVATE
EXPORT CHECKER-RESOLVE:EXPORT-SEALED?
EXPORT CHECKER-RESOLVE:EXPORT-SEALED
EXPORT CHECKER-RESOLVE:EXPORT-KEYWORD

\ The operand s binds the public SYM of a package it uses.
: EXPORT-USED ( str n -- ) {: s:str sym:n :}
   sym SYM-PKG$ PACKAGE-NAME$ {: p:str :}
   sym SYM-PKG$ USED-QUAL {: q:str reach:bool :}
   s" E-EXPORT-UNDEFINED" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` is a public of used package `" REJECTION:EMIT-STR  p REJECTION:EMIT-STR
   s" `, and EXPORT does not search used packages" REJECTION:EMIT-STR
   s REJECTION:AT  s" used, not in this package's scope" REJECTION:EMIT-STR
   REJECTION:HELP
   reach IF
      s" write `EXPORT " REJECTION:EMIT-STR  q s EMIT-QUALIFIED
      s" `" REJECTION:EMIT-STR
   ELSE q EMIT-HIDER THEN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Rejects the operand s, which names no word EXPORT may take. SYM is
\ EXPORT-SYM's symbol; WALK-USED still describes the walk that bound it.
\ PRIM-FIRST-IDX, not PRIM-FIRST-SYM: the latter returns an effect OFFSET,
\ and the first PES row lives at offset 0.
: EXPORT-MISS ( str n -- ) {: s:str sym:n :}
   sym PRIM-FIRST-IDX 0 <> IF s EXPORT-PRIM THEN
   sym CTL-FLAGS-SYM CTL-IDENTITY and 0 <> IF s EXPORT-JUDGED THEN
   sym 0= IF s EXPORT-KEYWORD THEN
   WALK-USED @ 0 <>  sym 0 <>  and IF s sym EXPORT-USED THEN
   s EXPORT-SEALED? IF s EXPORT-SEALED THEN
   s EXPORT-UNDEFINED ;

\ A prefix probe observes only misses in the token it just captured; earlier
\ body text is the caller's and may still await its own `;`.
variable CHECKER-PREFIX-ACTIVE

\ The require check of a call outside a prefix probe that the source read spells,
\ by REC's slot; with no record, by the file of SYM's effect record.
: USE-CHECK ( n str ^n -- ) {: sym:n s:str rec:^ :}
   CHECKER-PREFIX-ACTIVE @ 0 <> IF EXIT THEN
   s STR:DATA REJECTION:RENDERED? IF EXIT THEN
   rec NULL-PTR <> IF s rec REC>INDEX REQUIRES:CHECK EXIT THEN
   sym 0= IF EXIT THEN
   sym USIG-NEWEST-VISIBLE {: rec1:n :}
   rec1 0= IF EXIT THEN                    \ a kernel primitive
   s rec1 1 - E-PTR ER.FILE @ REQUIRES:CHECK-FILE ;

\ The operand s names SYM, whose record is PRIV, EXPORT-SYM's, else the one
\ its scope finds.
: EXPORT-RESOLVE ( str n ^n -- ) {: s:str sym:n priv:^ :}
   sym HOST-DECLARATION-SYM? IF s EXPORT-DECLARATION THEN
   sym PRIM-TRUSTED-SYM? IF s EXPORT-UNSAFE THEN
   FEP-CLEAR  sym CHECKER-FIND-USIG-SYM drop
   FEP-HIT? WALK-USED @ 0= and
   \ A primitive a package owns is one of its private words; a global one is not.
   sym PRIM-FIRST-IDX 0 <>  sym SYM-PKG$ STR:LEN 0 <>  and  or
   0= IF s sym EXPORT-MISS THEN
   priv NULL-PTR = IF s HORIZON-FIND 2drop drop ELSE priv THEN {: rec:^ :}
   sym s NAV-USE-NOW  sym s rec USE-CHECK ;

\ The symbol an EXPORT operand names and, when its scope finds no word, the
\ private record CHECKER-RESOLVE:EXPORT-PRIVATE finds instead, else NULL-PTR.
: EXPORT-SYM ( str -- n ^n ) {: s:str :}
   s CHECKER-FIND-ACTIVE-SYM {: sym:n :}
   sym 0 <> IF sym NULL-PTR EXIT THEN
   s EXPORT-PRIVATE {: rec:^ :}
   rec NULL-PTR = IF 0 rec EXIT THEN
   \ A record linked from its object has no symbol until its facts are read;
   \ the read scans names of its own, so this one is scanned again.
   rec FACTS-READ-XT
   s CHECKER-QUALIFIED? drop
   CHECKER-QPKG$ SYM-PRIVATE CHECKER-QTAIL$ CHECKER-PKG-SYM? rec ;

: EXPORT-EFF-INST ( ^u8 -- n n n n bool ) {: h:^ :}
   h E-INST-RESET
   h E-DIN@ E-INST
   h E-DOUT@ E-INST
   h E-HASR@ 0 <> IF
      h E-RIN@ E-INST
      h E-ROUT@ E-INST
      RES-TRUE EXIT
   THEN
   0 0 RES-FALSE ;

: EXPORT-RECORD ( str bool -- )
   {: ts:str carries:bool :}
   ts CHECKER-CERT-DUP? IF ts CHECKER-DUP-DEFINITION THEN
   ts carries CHECKER-CERT-SHAPE-DUP? IF ts CHECKER-DUP-DEFINITION THEN
   ts CHECKER-REC-NAME! ;

\ Its entry names the word it is, the source's own word when the source is an
\ export too, so one hop from any export reaches the word.
: EXPORT-META-COPY ( str n -- ) {: s:str src:n :}
   src DFER-FIND-SYM IF s EXPORT-TAIL$ DFER-ADD THEN
   src CTL-FLAGS-SYM ALIAS-CTL {: ctl:n :}
   src CTL-MASKS-SYM {: dm:n rm:n :}
   src NORET-CREATES@ {: creates:n :}
   s EXPORT-TAIL$ CHECKER-RECORD-SYM ctl dm rm creates
   src CHECKER-SYM-SOURCE src NORET-NONZERO@ NORET-APPEND ;

EXPORT CHECKER-OVERLAY:CARRIES?

\ An export of a does> definer publishes the definer's clause too, under the
\ clause's name in the export's wordlist. PRIV is EXPORT-SYM's record.
: EXPORT-CARRIES? ( str ^n -- bool ) {: s:str priv:^ :}
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE = IF RES-FALSE EXIT THEN
   priv NULL-PTR <> IF priv CARRIES? EXIT THEN
   s HORIZON-FIND 2drop drop CARRIES? ;

\ Only an armed name is scanned: the qualified-name scan leaves its state for
\ the checker's next read.
: DL-TAKE-TAIL ( -- )
   DL-ON @ 0= IF DL-TAKE EXIT THEN
   DL-NA @ DL-NU @ >str EXPORT-TAIL$ DL-TAKE-AS ;

EXPORT CHECKER-OVERLAY:EXPORT-ROOM

\ The source symbol is read once, before the export's record is published:
\ inside a replay the operand's spelling can bind the published tail after.
: CHECKER-EXPORT-SOURCE ( str -- n ^n ) {: s:str :}
   s EXPORT-SYM {: src:n priv:^ :}
   s src priv EXPORT-RESOLVE
   src priv ;

: CHECKER-EXPORT-ROW ( str n ^n bool -- )
   {: s:str src:n priv:^ publish:bool :}
   s priv EXPORT-CARRIES? {: carries:bool :}
   FEP @ RECOVERY-ROW? {: recovery:bool :}
   \ A failed declaration's row is uncertified outside its own run, and no copy
   \ can carry that.
   FEP @ ER.ACTIVE @ EFF-RECOVERY = recovery 0= and IF s EXPORT-REJECTED THEN
   NEW
   FEP-OFF@ 1 - E-PTR EXPORT-EFF-INST
   s EXPORT-TAIL$ carries EXPORT-RECORD
   carries IF
      s EXPORT-TAIL$ {: x:str :}
      x x CLAUSE-NAME EXPORT-ROOM
   THEN
   src EFFECT-EXTERNAL-SYM? E-ADD-EFFECT
   DL-NEW @ {: effect:n :}
   DL-TAKE-TAIL
   recovery IF RECOVERY-RECORD THEN
   s src EXPORT-META-COPY
   carries IF s EXPORT-TAIL$ CHECKER-SOURCE-CLAUSE THEN
   \ Only the declaration callback has an engine alias to link to this row.
   publish IF
      CHECKER-REC-SYM @ effect RECORD-PEND!
   THEN ;

: CHECKER-EXPORT-DECL ( str -- ) {: s:str :}
   s  s CHECKER-EXPORT-SOURCE  RES-TRUE CHECKER-EXPORT-ROW ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-EXPORT-DECL
' CHECKER-EXPORT-DECL DECLARATIONS EXPORT-OFF + xt!
;package
package CHECK

\ Trial save/restore: a prim-overload trial saves the scalar cursors below and
\ the trail height (SV-TRAIL); var bindings are undone via the unification
\ trail.
SCRATCH{
variable SV-FV    variable SV-SPN   variable SV-PFN   variable SV-FACTS
variable SV-QEN   variable SV-PTRN  variable SV-STLN
variable SV-OK    variable SV-DCUR  variable SV-RCUR  variable SV-UNCK
variable SV-FSET  variable SV-DEXP  variable SV-DEND  variable SV-DACT  variable SV-RSBAD  variable SV-RSR-EXP  variable SV-RSR-ACT  variable SV-DF-ACT  variable SV-DF-EXP
variable SV-DVAR  variable SV-DPOS  variable SV-MDIAG  variable SV-MCELL  variable SV-MCELL-VAR
variable SV-SGBAD
PTR-VARIABLE SV-SGBAD-A  variable SV-SGBAD-U  variable SV-SGBAD-KIND
variable SV-SGBAD-AR-DECL  variable SV-SGBAD-AR-GOT
PTR-VARIABLE SV-SGBAD-EXP-A  variable SV-SGBAD-EXP-U  variable SV-SGBAD-USED
variable SV-SGBAD-LOCAL
variable SV-SGSEEN  variable SV-SGHASR  variable SV-SGIN  variable SV-SGOUT
variable SV-SGRIN   variable SV-SGROUT
variable SV-SGWIN  variable SV-SGWOUT  variable SV-SGWRIN  variable SV-SGWROUT
variable SV-THDMASK  variable SV-THRMASK  variable SV-THSET
variable SV-TRAIL   variable SV-PIN
variable SV-RAWFENCE  variable SV-CELLHIT  variable SV-CELLTYPE  variable SV-CELLVAR
variable SV-FACT  variable SV-FTERM  variable SV-FKIND
variable SV-BASEPTR  variable SV-STALE  variable SV-STALE-SELF  variable SV-SCOPE
variable TSEEN  variable TSOK
\ The closest failed row's effect, how far it got, and the last trial's reach.
variable TCLOSE  variable TBEST  variable TREACH
}SCRATCH

: TRIAL-SAVE
   FV @ SV-FV !  TRAIL-N @ SV-TRAIL !  TRAIL-PIN @ SV-PIN !
   SPN @ SV-SPN !  CATCH-PF-N @ SV-PFN !  FACTS @ SV-FACTS !
   QEN @ SV-QEN !  PTRN @ SV-PTRN !  STLN @ SV-STLN !
   OK @ SV-OK !  DCUR @ SV-DCUR !  RCUR @ SV-RCUR !  UNCK @ SV-UNCK !
   FAILSET @ SV-FSET !  DEXP @ SV-DEXP !  DEND @ SV-DEND !  DACT @ SV-DACT !  RSBAD @ SV-RSBAD !
   RSR-EXP @ SV-RSR-EXP !  RSR-ACT @ SV-RSR-ACT !
   DF-ACT @ SV-DF-ACT !  DF-EXP @ SV-DF-EXP !  DVAR @ SV-DVAR !  DPOS @ SV-DPOS !
   \ the reason and its cells are part of the cursor a trial may abandon
   MDIAG @ SV-MDIAG !  MDIAG-CELL @ SV-MCELL !  MDIAG-CELL-VAR @ SV-MCELL-VAR !
   SGBAD @ SV-SGBAD !  SGBAD-A @ SV-SGBAD-A !
   SGBAD-U @ SV-SGBAD-U !  SGBAD-KIND @ SV-SGBAD-KIND !
   SGBAD-AR-DECL @ SV-SGBAD-AR-DECL !  SGBAD-AR-GOT @ SV-SGBAD-AR-GOT !
   SGBAD-EXP-A @ SV-SGBAD-EXP-A !  SGBAD-EXP-U @ SV-SGBAD-EXP-U !
   SGBAD-USED @ SV-SGBAD-USED !  SGBAD-LOCAL @ SV-SGBAD-LOCAL !
   SGSEEN @ SV-SGSEEN !  SGHASR @ SV-SGHASR !
   SGIN @ SV-SGIN !  SGOUT @ SV-SGOUT !  SGRIN @ SV-SGRIN !  SGROUT @ SV-SGROUT !
   SGWIN @ SV-SGWIN !  SGWOUT @ SV-SGWOUT !  SGWRIN @ SV-SGWRIN !  SGWROUT @ SV-SGWROUT !
   THDMASK @ SV-THDMASK !  THRMASK @ SV-THRMASK !  THSET @ SV-THSET !
   LATCHES@  SV-BASEPTR !  SV-FKIND !  SV-FTERM !  SV-FACT !
   SV-CELLVAR !  SV-CELLTYPE !  SV-CELLHIT !
   SV-RAWFENCE !  SV-SCOPE !  SV-STALE-SELF !  SV-STALE ! ;

: TRIAL-REST-SG
   SV-SGBAD @ SGBAD !  SV-SGBAD-A @ SGBAD-A !
   SV-SGBAD-U @ SGBAD-U !  SV-SGBAD-KIND @ SGBAD-KIND !
   SV-SGBAD-AR-DECL @ SGBAD-AR-DECL !  SV-SGBAD-AR-GOT @ SGBAD-AR-GOT !
   SV-SGBAD-EXP-A @ SGBAD-EXP-A !  SV-SGBAD-EXP-U @ SGBAD-EXP-U !
   SV-SGBAD-USED @ SGBAD-USED !  SV-SGBAD-LOCAL @ SGBAD-LOCAL !
   SV-SGSEEN @ SGSEEN !  SV-SGHASR @ SGHASR !
   SV-SGIN @ SGIN !  SV-SGOUT @ SGOUT !  SV-SGRIN @ SGRIN !  SV-SGROUT @ SGROUT !
   SV-SGWIN @ SGWIN !  SV-SGWOUT @ SGWOUT !  SV-SGWRIN @ SGWRIN !  SV-SGWROUT @ SGWROUT ! ;

: TRIAL-REST
   SV-TRAIL @ TRAIL-UNWIND       \ undo speculative binds in both pools
   SV-PIN @ TRAIL-PIN !          \ a pin the trial made goes with its rows
   SV-FV @ TV-CLEAR-FROM         \ new-var backstop (cells never bound via TV!/RV!)
   SV-FV @ FV !
   SV-SPN @ SPN !  SV-PFN @ CATCH-PF-N !  SV-FACTS @ FACTS !
   SV-QEN @ QEN !  SV-PTRN @ PTRN !  SV-STLN @ STLN !
   SV-OK @ OK !  SV-DCUR @ DCUR !  SV-RCUR @ RCUR !  SV-UNCK @ UNCK !
   SV-FSET @ FAILSET !  SV-DEXP @ DEXP !  SV-DEND @ DEND !  SV-DACT @ DACT !  SV-RSBAD @ RSBAD !
   SV-RSR-EXP @ RSR-EXP !  SV-RSR-ACT @ RSR-ACT !
   SV-DF-ACT @ DF-ACT !  SV-DF-EXP @ DF-EXP !  SV-DVAR @ DVAR !  SV-DPOS @ DPOS !
   SV-MDIAG @ MDIAG !  SV-MCELL @ MDIAG-CELL !  SV-MCELL-VAR @ MDIAG-CELL-VAR !
   SV-THDMASK @ THDMASK !  SV-THRMASK @ THRMASK !  SV-THSET @ THSET !
   SV-STALE @  SV-STALE-SELF @  SV-SCOPE @  SV-RAWFENCE @
   SV-CELLHIT @  SV-CELLTYPE @  SV-CELLVAR @
   SV-FACT @  SV-FTERM @  SV-FKIND @  SV-BASEPTR @  LATCHES!
   TRIAL-REST-SG ;

\ Is a var still an open distance-row base operand? Its pointee never met a
\ base address's, so the row did not match a distance against one.
: BASE-ONLY-OPEN? ( n -- bool ) {: fv0:n :}
   FV @ fv0 ?do
      i TV@ UNBOUND =  i TVK@ TVK-BASE-ONLY =  and IF RES-TRUE unloop EXIT THEN
   loop RES-FALSE ;

\ A failed trial's rank: twice the input values it matched before the mismatch
\ it latched, else the most, plus one when it latched a reason after a match.
: TRIAL-REACH ( -- n )
   SV-FSET @ 0=  FAILSET @ 0 <> and  DEXP @ 0 <> and  DEXP @ SV-DEXP @ <> and
   IF DPOS @ 0 max ELSE -1 2 rshift THEN {: got:n :}
   MDIAG @ SV-MDIAG @ <>  got 0 >  and IF 1 ELSE 0 THEN  got 2 * + ;

\ Runs BODY, which answers whether it fit, as a trial taken back; a fit one
\ keeps its state when KEEP asks.
: TRIAL? ( [ -- bool ] bool -- bool ) {: body keep:bool :}
   TRIAL-DEPTH @ 1 + TRIAL-DEPTH !
   TRIAL-SAVE
   body execute {: fit:bool :}
   fit keep and IF TRIAL-REST-SG ELSE TRIAL-REST THEN
   TRIAL-DEPTH @ 1 - TRIAL-DEPTH !
   fit ;

: TRY-EFF ( ^u8 -- bool ) {: h:^ :}
   [: h EFF-APPLY
      OK @ 0 <>  SGBAD @ 0= and  SV-FV @ BASE-ONLY-OPEN? 0= and
      dup 0= IF TRIAL-REACH TREACH ! THEN ;] RES-TRUE TRIAL? ;

: TRY-PRIMS ( n -- bool ) {: sym:n :}
   0 TSEEN !  0 TSOK !  0 TCLOSE !  -1 TBEST !
   sym PRIM-FIRST-IDX dup 0 = IF drop RES-FALSE EXIT THEN
   1 - PE-I !
   begin PE-I @ #PE @ <  TSOK @ 0=  and while
      PE-I @ PE-TAKES? IF
         PE-I @ PE-SYM@ sym = IF
            PE-I @ PE-TRUSTED-ONLY? IF   \ checked code, a body or a top-level step -> reject fail-closed
               -1 CAPREQ !  0 OK !  -1 FAILSET !  RES-TRUE EXIT THEN
            -1 TSEEN !
            PE-I @ PE-EFF@ E-PTR TRY-EFF IF -1 TSOK ! ELSE
               TREACH @ TBEST @ > IF  TREACH @ TBEST !  PE-I @ PE-EFF@ TCLOSE !  THEN
            THEN
         THEN
      THEN
      PE-I @ 1 + PE-I !
   repeat
   TSOK @ 0 <> ;
\ A literal's value as the engine parses it (a real's bits).
: FLOAT-LITERAL-ADMITTED? ( str -- n bool )
   {: s:str :}
   s num-parse {: v:n flt:bool ok:bool :}
   v  flt ok and ;

: INTEGER-LITERAL-ADMITTED? ( str -- n bool )
   {: s:str :}
   s num-parse {: v:n flt:bool ok:bool :}
   v  flt 0= ok and ;

\ Whether the walk reads the engine's body text, whole or a prefix of it.
: BODY-TEXT? ( -- bool )
   TBASE@ NULL-PTR -  data-base BODY-TEXT:BASE-CELL + @ = ;

\ Whether the walk is a definer's phrase, `NAME constant` or `NAME create`: the
\ engine's body text once its record closed. A `:` body walks while pending.
: DEF-PHRASE? ( -- bool )
   data-base PEND-CELL + @ 0 <> IF RES-FALSE EXIT THEN
   BODY-TEXT? ;

\ `variable` and `constant` are top-level keywords, undefined in any walk but a
\ definer's phrase or a top-level step, where `constant` takes its row.
: DEFINER-TOK ( n -- bool ) {: id:n :}
   DEF-PHRASE? 0=  TOP-STEP @ 0=  and IF
      id INTRINSIC-VARIABLE =  id INTRINSIC-CONSTANT = or IF
         -1 UNDEFERR !  0 OK !  -1 FAILSET !  RES-TRUE EXIT
      THEN
   THEN
   id INTRINSIC-CREATE <> IF RES-FALSE EXIT THEN
   WRAP-MADE!
   SGSEEN @ 0= IF RES-FALSE EXIT THEN
   \ The intrinsic parses its created name without moving either stack. Native
   \ elaboration calls that exact binding, so its judged site needs call facts.
   REC-ON @ IF
      REC-IX @ 0 0 CW-CALL CWIN-ADD
   THEN
   RES-TRUE ;

: LIT-FACT! ( n -- ) {: v:n :}
   OK @ 0= IF EXIT THEN
   DCUR @ R-RES {: top:n :}
   top TAG S-PUSH <> IF EXIT THEN
   top top P>REST P-COPY {: copy:n :}
   CP-LIT v 0 0 CP-NEW copy P-PROOF!
   copy DCUR ! ;

EXPORT CHECKER-TAPE:K-INT

: INT-STEP ( n -- )
   dup K-INT swap 0 EVENT!  STEP-N-OUT  LIT-FACT!  NZ-MOVED ;

EXPORT CHECKER-TAPE:K-REAL

\ A token with a number's shape whose value does not fit in a cell, which the
\ load cannot compile either.
: LITERAL-RANGE? ( str -- bool )
   {: s:str :}
   s ALLDIG?  s FLODIG?  or 0= IF RES-FALSE EXIT THEN
   s num-parse nip nip 0= ;

: LITERAL-TOK? ( str -- bool )
   {: s:str :}
   s LITERAL-RANGE? IF
      MD-LITERAL-RANGE MDIAG-COMPILE!  0 OK !  -1 FAILSET !  RES-TRUE EXIT
   THEN
   s ALLDIG? IF
      s INTEGER-LITERAL-ADMITTED? drop INT-STEP  RES-TRUE EXIT
   THEN
   s FLODIG? IF
      s FLOAT-LITERAL-ADMITTED? drop
      K-REAL swap 0 EVENT!  STEP-R-OUT  RES-TRUE EXIT
   THEN
   RES-FALSE ;

: BYTE-CON? ( n -- bool )
   T-RES dup TAG T-CON = IF PAY CC-U8 = EXIT THEN drop RES-FALSE ;

: BYTE-PTR? ( n -- bool )
   T-RES dup TAG T-PTR = IF PTR>INNER BYTE-CON? EXIT THEN drop RES-FALSE ;

: ROW-TOP-BYTE-PTR? ( n -- bool )
   R-RES dup TAG S-PUSH = IF P>TYPE BYTE-PTR? EXIT THEN drop RES-FALSE ;

\ --- width facts -------------
$0 constant WF.OFF-OFF
$8 constant WF.POS-OFF
$10 constant WF.FAM-OFF
$18 constant WF.W-OFF
$20 constant WF.TERM-OFF
$28 constant WF-REC
: WF.OFF ( ^a -- ^a ) WF.OFF-OFF + ;
: WF.POS ( ^a -- ^a ) WF.POS-OFF + ;
: WF.FAM ( ^a -- ^a ) WF.FAM-OFF + ;
: WF.W ( ^a -- ^a ) WF.W-OFF + ;
: WF.TERM ( ^a -- ^a ) WF.TERM-OFF + ;


$80 constant WF-INIT
SCRATCH{
PTR-VARIABLE WFS-P   variable WF-CAP   variable WF-N
variable WF-CURROW   variable WF-POS-I
PTR-VARIABLE WFNS-P   variable WFN-CAP   variable WFN-N   \ the noted tokens
\ The current token's transport read: its offset, row and operand count, 0 for
\ no read.
variable WFN-OFF   variable WFN-ROW   variable WFN-K
}SCRATCH

: WFS ( -- ^n ) WFS-P @ ;

: WF-GROW-CAP ( n -- n ) {: need:n :}
   $7FFFFFFFFFFFFFFF WF-REC / {: lim:n :}
   WF-CAP @ lim 2 / <= if WF-CAP @ 2 * need max WF-INIT max exit then
   need ;

: WF-ENSURE ( n -- ) {: need:n :}
   need WF-CAP @ <= if exit then
   need WF-GROW-CAP {: cap:n :}
   WFS-P @ WF-CAP @ WF-REC * cap WF-REC * SR-GROW WFS-P !
   cap WF-CAP ! ;

: WF-ROW ( n -- ^n ) WF-REC * WFS + ;
: WF-ROW@ ( n -- ^n ) WF-ROW ;
: WF-N@ ( -- n ) WF-N @ ;
: WF-OFF@ ( n -- n ) WF-ROW@ WF.OFF @ ;
: WF-POS@ ( n -- n ) WF-ROW@ WF.POS @ ;
: WF-FAM@ ( n -- n ) WF-ROW@ WF.FAM @ ;
: WF-WIDTH@ ( n -- n ) WF-ROW@ WF.W @ ;
: WF-TERM@ ( n -- n ) WF-ROW@ WF.TERM @ ;
: WF-FACT@ ( n -- n n n ) {: i:n :} i WF-OFF@  i WF-POS@  i WF-WIDTH@ ;

: WF-ROW-COPY ( n n -- ) {: src:n dst:n :}
   src WF-ROW BYTE-VIEW dst WF-ROW BYTE-VIEW WF-REC >span ARENA-COPY ;

: WF-KEY< ( n n n -- bool ) {: off:n pos:n row:n :}
   off row WF-OFF@ < if RES-TRUE exit then
   off row WF-OFF@ = pos row WF-POS@ < and ;

: WF-KEY= ( n n n -- bool ) {: off:n pos:n row:n :}
   off row WF-OFF@ = pos row WF-POS@ = and ;

: WF-SAME? ( n n n n -- bool ) {: fam:n term:n w:n row:n :}
   fam row WF-FAM@ =
   term row WF-TERM@ = and
   w row WF-WIDTH@ = and ;

: WF-SEEK ( n n -- n )
   {: off:n pos:n :}
   0 begin dup WF-N @ < while
      dup off pos rot WF-KEY< if exit then
      dup off pos rot WF-KEY= if exit then
      1 +
   repeat ;

: WF-ADD-FULL ( n n n n n -- )
   {: off:n pos:n fam:n term:n w:n :}
   off pos WF-SEEK {: idx:n :}
   idx WF-N @ < if
      off pos idx WF-KEY= if
         fam term w idx WF-SAME? 0= if
            s" checker: conflicting width fact" EXIT-STATUS:INTERNAL die
         then
         exit
      then
   then
   WF-N @ 1 + WF-ENSURE
   WF-N @ begin dup idx > while
      dup 1 - over WF-ROW-COPY
      1 -
   repeat drop
   idx WF-ROW {: r:^ :}
   off r WF.OFF !  pos r WF.POS !  fam r WF.FAM !  w r WF.W !
   term r WF.TERM !
   WF-N @ 1 + WF-N ! ;

: WF-ADD ( n n n n -- ) {: off:n pos:n fam:n w:n :}
   off pos fam 0 w WF-ADD-FULL ;

: WF-MEM-RECORD ( n -- ) {: t:n :}
   TSTART @ 0 t PARAM>FAM t t T-WIDTH WF-ADD-FULL ;

: LAYOUT-MEM-INNER ( -- n bool )
   DCUR @ R-RES {: node:n :}
   node TAG S-PUSH <> IF 0 RES-FALSE EXIT THEN
   node P>TYPE T-RES {: pt:n :}
   pt TAG T-PTR <> IF 0 RES-FALSE EXIT THEN
   pt PTR>INNER T-RES {: t:n :}
   t HIDDEN-PARAM? IF 0 RES-FALSE EXIT THEN
   t LAYOUT-PARAM? t NOM-SCALAR? or 0= IF 0 RES-FALSE EXIT THEN
   t RES-TRUE ;


\ T is a type typed memory rejects.
: LAYOUT-MEM-REJECT ( n -- )
   LAYOUT-MEM-WHY MDIAG!  0 OK !  -1 FAILSET ! ;

: LAYOUT-FETCH-STEP ( n -- )   \ ( ^fam -- fam ) from the pointee term
   {: t:n :}
   t LAYOUT-MEM-OK? 0= IF t LAYOUT-MEM-REJECT EXIT THEN
   t LAYOUT-PARAM? IF t WF-MEM-RECORD THEN
   FRESH MK-ROW {: rest:n :}
   t MK-PTR rest MK-PUSH
   t rest PUSH-LOGICAL
   RECORDED-STEP ;

: LAYOUT-STORE-STEP ( n -- )   \ ( fam ^fam -- ) from the pointee term
   {: t:n :}
   t LAYOUT-MEM-OK? 0= IF t LAYOUT-MEM-REJECT EXIT THEN
   t LAYOUT-PARAM? IF t WF-MEM-RECORD THEN
   FRESH MK-ROW {: rest:n :}
   t rest PUSH-LOGICAL
   t MK-PTR swap MK-PUSH
   rest RECORDED-STEP ;

\ STEP-STORE/STEP-FETCH unify a fresh-var pointee, so a byte pointer clears
\ their unify and only the width rule rejects, with no captured pair.
: MEM-BYTE-PTR-REJECT ( -- )
   0 OK !
   FAILSET @ 0= IF
      PE-U8 MK-PTR FRESH MK-ROW MK-PUSH DACT !
      FRESH MK-VAR MK-PTR FRESH MK-ROW MK-PUSH DEXP !
      ROWS-PIN  UF>DIAG  -1 FAILSET !
   THEN ;

: CELL-FETCH-TOK ( -- )
   LAYOUT-MEM-INNER IF LAYOUT-FETCH-STEP EXIT THEN drop
   DCUR @ ROW-TOP-BYTE-PTR? {: bad :}
   STEP-FETCH
   bad IF MEM-BYTE-PTR-REJECT THEN ;

: STORE-QUOT-CONTRACT ( -- n bool )
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 0 RES-FALSE EXIT THEN
   P>TYPE T-RES dup TAG T-PTR <> IF drop 0 RES-FALSE EXIT THEN
   PTR>INNER T-RES dup TAG T-QUOT = IF RES-TRUE ELSE drop 0 RES-FALSE THEN ;

: STORE-STALE-TYPE ( n n -- n ) {: row:n count:n :}
   count 0= IF 0 EXIT THEN
   row R-RES dup TAG S-PUSH <> IF drop 0 EXIT THEN
   P>REST R-RES {: val:n :}
   val TAG S-PUSH <> IF 0 EXIT THEN
   val P>TYPE T-RES TAG T-STALE = IF val P>TYPE EXIT THEN
   val count 1 - RECURSE ;

: STORE-STALE-REJECT? ( n -- bool )
   DCUR @ swap STORE-STALE-TYPE dup 0= IF drop RES-FALSE EXIT THEN
   dup STALE-WHY C2-REJECT RES-TRUE ;

: CELL-STORE-TOK ( bool -- ) {: layout:bool :}
   1 STORE-STALE-REJECT? IF EXIT THEN
   layout IF LAYOUT-MEM-INNER IF LAYOUT-STORE-STEP EXIT THEN drop THEN
   DCUR @ ROW-TOP-BYTE-PTR? {: bad :}
   STORE-QUOT-CONTRACT {: contract:n retained:bool :}
   retained IF contract QCON-BEGIN THEN
   STEP-STORE
   retained OK @ and IF QCON-OK? 0= IF
      MD-CALLABLE-NARROW MDIAG!  0 OK !  -1 FAILSET !
   THEN THEN
   bad IF MEM-BYTE-PTR-REJECT THEN ;

: ATOMIC-CAS-TOK ( -- )
   2 STORE-STALE-REJECT? IF EXIT THEN
   DCUR @ ROW-TOP-BYTE-PTR? {: bad :}
   STORE-QUOT-CONTRACT {: contract:n retained:bool :}
   retained IF contract QCON-BEGIN THEN
   STEP-ATOMIC-CAS
   retained OK @ and IF QCON-OK? 0= IF
      MD-CALLABLE-NARROW MDIAG!  0 OK !  -1 FAILSET !
   THEN THEN
   bad IF MEM-BYTE-PTR-REJECT THEN ;

\ `ptr-field` is one prim row for every base, so the base is checked here
\ before the row applies: a base whose pointee is still a RAW var is rejected.
: RAW-FIELD-BASE? ( n -- bool )
   R-RES dup TAG S-PUSH <> IF drop RES-FALSE EXIT THEN        \ the field index
   P>REST R-RES dup TAG S-PUSH <> IF drop RES-FALSE EXIT THEN \ the base
   P>TYPE T-RES dup TAG T-PTR <> IF drop RES-FALSE EXIT THEN
   PTR>INNER T-RES dup ISVAR 0= IF drop RES-FALSE EXIT THEN
   PAY TVK-RAW? ;

\ This one rejects the token outright rather than failing a unify, so it names
\ itself here: the pin is this token and FAILSET is still clear.
: RAW-FIELD-TOK? ( -- bool )
   DCUR @ RAW-FIELD-BASE? 0= IF RES-FALSE EXIT THEN
   MD-RAW-FIELD MDIAG!
   0 OK !
   RES-TRUE ;

\ A build's own C2-MEM entries, kind k's at cell k, k from 2 to 8, 0 for none:
\ they are new code, which the running engine's scope-kind? does not know. A
\ process runs one build, so nothing clears them.
SCRATCH{
create BUILD-SCOPES 9 cells allot
}SCRATCH

public
\ C2-MEM's word whose entry scope-kind? answers kind k for, k from 2 to 8.
: SCOPE-WORD$ ( n -- str )
   {: k:n :}
   k 2 = IF s" WITH-READ" EXIT THEN
   k 3 = IF s" WITH-MUT" EXIT THEN
   k 4 = IF s" WITH-MUT-LOAN" EXIT THEN
   k 5 = IF s" WITH-INIT" EXIT THEN
   k 6 = IF s" WITH-RECORDS" EXIT THEN
   k 7 = IF s" WITH-RECORD" EXIT THEN
   s" WITH-FIELD" ;

\ Records the entries of the C2-MEM scope words the build holds, which a build
\ does once it has sealed C2-MEM.
: SCOPE-ENTRIES! ( -- )
   s" C2-MEM" BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE {: pkg:^ :}
   pkg NULL-PTR = IF EXIT THEN
   pkg @ {: wid:n :}
   9 2 ?do
      i SCOPE-WORD$ wid CHECKER-RESOLVE:WL-PROBE {: rec:^ :}
      rec NULL-PTR = IF 0 ELSE rec @ THEN  BUILD-SCOPES i cells + !
   loop ;

\ The code entry, not the name or a persisted control flag, is the authority
\ for the public C2 scope operations: an entry's kind is scope-kind?'s, else
\ the kind whose recorded entry it is.
: SCOPE-CODE-KIND ( n -- n )
   {: e:n :}
   e scope-kind? {: k:n :}
   k 0 <>  e 0 =  or IF k EXIT THEN
   0  9 2 ?do  BUILD-SCOPES i cells + @ e = IF drop i THEN  loop ;
private

: SCOPE-KIND-SYM ( n -- n ) {: sym:n :}
   sym 0= IF 0 EXIT THEN
   sym SCOPE-SYM-WID {: wid:n :}
   wid 0 < IF 0 EXIT THEN
   sym SYM-NAME$ wid CHECKER-RESOLVE:WL-PROBE {: rec:^ :}
   rec NULL-PTR = IF 0 EXIT THEN
   rec @ SCOPE-CODE-KIND ;
: SCOPE-AUTH-SYM? ( n -- bool ) SCOPE-KIND-SYM 2 >= ;

\ Eliminate one lexical binder. A bound reference at this binder's depth
\ becomes the fresh scope; references to outer binders shift down one level.
: SCOPE-INST* ( n n n -- n ) {: t:n depth:n scope:n :}
   t R-RES dup TAG S-PUSH = IF
      dup P>TYPE depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      swap P>REST depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      MK-PUSH EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-BVAR = IF
      x B>DEPTH depth = IF scope EXIT THEN
      x B>DEPTH depth > IF x B>DEPTH 1- x B>DOMAIN MK-BVAR-DOMAIN EXIT THEN
      x EXIT
   THEN
   x TAG T-FORALL = IF
      x F>PARENT depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x F>SECOND depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x F>DOMAIN
      x F>BODY depth 1+ scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      MK-FORALL-IN EXIT
   THEN
   x TAG T-PTR = IF
      x PTR>INNER depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER MK-PTR EXIT
   THEN
   x TAG T-STALE = IF
      x STALE>INNER depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER MK-STALE EXIT
   THEN
   x TAG T-QUOT = IF
      x Q>DIN depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER
      MK-QUOT {: copy:n :}
      x Q>BLOCK copy Q-BLOCK!
      copy x Q>XDFIELD x Q>XRFIELD QX!
      x Q>FACTS copy Q-FACTS!
      copy EXIT
   THEN
   x TAG T-PARAM = IF
      PARAM-SCR-N @ {: base:n :}
      x PARAM>ARGC 0 ?do
         x i PARAM>ARG depth scope TWALK-DEEPER RECURSE TWALK-SHALLOWER PARAM-SCR+
      loop
      base x PARAM>NAME-A x PARAM>NAME-U >str x PARAM>FAM MK-PARAM {: copy:n :}
      x PARAM>HID copy PAY cells PARAMHID + !
      copy EXIT
   THEN
   x ;

: SCOPE-INST ( n n -- n ) {: body:n scope:n :}
   TWALK-RESET body 0 scope SCOPE-INST* ;

\ Open only the excess supplied binders; preserve the suffix and its rows.
: FORALL-OPEN-ONE ( n -- n ) {: scheme:n :}
   FRESH dup scheme F>DOMAIN BIND-REGION = IF TVK-REGION! ELSE TVK-SCOPE! THEN
   MK-VAR {: var:n :}
   var scheme F>PARENT scheme F>SECOND scheme F>DOMAIN FORALL-OPEN-ADD
   scheme F>BODY var SCOPE-INST ;
: FORALL-OPEN-QUOT ( n -- n )
   T-RES BEGIN dup TAG T-FORALL = WHILE F>BODY T-RES REPEAT ;
: FORALL-OPEN-INPUT? ( n n -- bool ) {: first:n body:n :}
   body FORALL-OPEN-QUOT {: quot:n :}
   quot TAG T-QUOT <> IF RES-FALSE EXIT THEN
   FORALL-OPEN-N @ first ?do
      i FORALL-OPEN-REC @ PAY {: var:n :}
      var quot Q>DIN TY-OCC? var quot Q>RIN TY-OCC? or 0= IF
         RES-FALSE unloop EXIT
      THEN
   loop
   RES-TRUE ;
: FORALL-OPEN-PAIR ( n n -- ) {: actual:n required:n :}
   FORALL-OPEN-N @ {: first:n :}
   actual FORALL-PREFIX-LEN required FORALL-PREFIX-LEN -
   actual swap 0 ?do T-RES FORALL-OPEN-ONE loop {: opened:n :}
   first opened FORALL-OPEN-INPUT? 0= IF actual required U-FAIL EXIT THEN
   opened required PAIR-STRICT ;
: FORALL-OPEN-INSTALL ( -- ) [: FORALL-OPEN-PAIR ;] is FORALL-OPEN-XT ;
FORALL-OPEN-INSTALL

\ Only a called word's data-input argument may introduce a scheme from an
\ inferred quotation.
: REGION-BINDER-FRESH ( -- n )
   s" region-binder" RGN-FRESH MK-ATOM-K ;

: BINDER-FRESH ( n -- n ) {: scheme:n :}
   scheme F>DOMAIN BIND-REGION = IF REGION-BINDER-FRESH EXIT THEN
   scheme F>PARENT dup 0= IF drop SCOPE-FRESH EXIT THEN
   scheme F>SECOND dup 0= IF drop SCOPE-CHILD-FRESH EXIT THEN
   SCOPE-DOUBLE-FRESH ;

: BINDER-OPEN ( n -- n )
   BEGIN T-RES dup TAG T-FORALL = WHILE
      dup BINDER-FRESH >r F>BODY r> SCOPE-INST
   REPEAT ;

: SCOPE-INTRO-PAIR ( n n -- ) {: actual:n required:n :}
   actual required BINDER-OPEN PAIR-STRICT ;
: SCOPE-INTRO-PAIR-INSTALL ( -- )
   [: SCOPE-INTRO-PAIR ;] is SCOPE-INTRO-PAIR-XT ;
SCOPE-INTRO-PAIR-INSTALL

\ Search only roots that may survive this call. A consumed callback's private
\ rows are deliberately absent.
: SCOPE-OCC?* ( n n -- bool ) {: scope:n t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE scope swap TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-FALSE EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-SCOPE = IF
      x scope = IF RES-TRUE EXIT THEN
      scope x SCOPE-PARENT@ TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x SCOPE-SECOND@ TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-ATOM = IF
      scope TAG T-ATOM = IF x scope ATOM-OK? ELSE RES-FALSE THEN EXIT THEN
   x TAG T-STALE = IF scope x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF scope x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-FORALL = IF
      scope x F>PARENT TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x F>SECOND TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      scope x Q>BLOCK TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE EXIT THEN
      scope x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   scope LOAN-FIELD? x LOAN-FIELD? and IF
      scope x FORALL-BOUND-OK? IF RES-TRUE EXIT THEN THEN
   x TAG T-PARAM = IF
      x PARAM>ARGC 0 ?do
         scope x i PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER IF RES-TRUE unloop EXIT THEN
      loop
   THEN
   RES-FALSE ;

variable SCOPE-WITNESS

: SCOPE-OCC? ( n n -- bool ) {: scope:n root:n :}
   TWALK-RESET
   root R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE {: carrier:n :}
         scope carrier SCOPE-OCC?* IF
            SCOPE-WITNESS @ 0= IF carrier C2-LOGICAL SCOPE-WITNESS ! THEN
            drop RES-TRUE EXIT
         THEN
         P>REST R-RES
      REPEAT drop RES-FALSE EXIT
   THEN drop
   scope root SCOPE-OCC?* dup IF
      SCOPE-WITNESS @ 0= IF root C2-LOGICAL SCOPE-WITNESS ! THEN
   THEN ;

defer SCOPE-EXTERIOR-XT ( n -- bool )

: SCOPE-CHILD-VIEW ( n n -- n ) {: parent:n scope:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 0 PARAM>ARG PARAM-SCR+
   scope PARAM-SCR+
   parent MUT-VIEW? IF parent 3 PARAM>ARG ELSE parent 2 PARAM>ARG THEN PARAM-SCR+
   base s" read-view" C2-READ-FAM @ MK-PARAM ;

: SCOPE-CHILD-MUT-VIEW ( n n -- n ) {: parent:n scope:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 0 PARAM>ARG PARAM-SCR+
   scope PARAM-SCR+
   parent 2 PARAM>ARG PARAM-SCR+
   parent 3 PARAM>ARG PARAM-SCR+
   base s" mut-view" C2-MUT-FAM @ MK-PARAM ;

: SCOPE-ALLOC-LEN ( -- n )
   s" NUM:alloc-byte-len" SIG-FAM? drop
   >r PARAM-SCR-N @ s" NUM:alloc-byte-len" r> MK-PARAM ;

: SCOPE-MUT-ROOT-SHAPE? ( n -- bool ) {: scheme:n :}
   scheme F>DOMAIN BIND-SCOPE =
   scheme F>PARENT 0= and scheme F>SECOND 0= and ;
: SCOPE-MUT-REGION-SHAPE? ( n -- bool ) {: scheme:n :}
   scheme TAG T-FORALL <> IF RES-FALSE EXIT THEN
   scheme F>DOMAIN BIND-REGION =
   scheme F>PARENT 0= and scheme F>SECOND 0= and ;
: SCOPE-MUT-ROOT-OPEN ( n n n -- n ) {: supplied:n scope:n region:n :}
   supplied TAG T-FORALL <> IF supplied EXIT THEN
   supplied SCOPE-MUT-ROOT-SHAPE? 0= IF
      supplied MD-C2-ROOT-BINDER C2-REJECT supplied EXIT THEN
   supplied F>BODY scope SCOPE-INST T-RES {: inner:n :}
   inner SCOPE-MUT-REGION-SHAPE? 0= IF
      supplied MD-C2-ROOT-BINDER C2-REJECT supplied EXIT THEN
   inner F>BODY region SCOPE-INST ;

: SCOPE-ROOT-REGION ( n -- n ) {: region:n :}
   PARAM-SCR-N @ {: base:n :}
   region PARAM-SCR+
   base s" root" C2-ROOT-FAM @ MK-PARAM ;

\ The fixed mutable root consumes a nominal allocation length and a callback.
\ Neither the scope nor its allocation region may survive outside the call.
: SCOPE-MUT-ROOT-STEP ( -- )
   SCOPE-FRESH {: scope:n :}
   REGION-BINDER-FRESH {: region:n :}
   DCUR @ R-RES dup TAG S-PUSH = IF
      dup P>TYPE T-RES scope region SCOPE-MUT-ROOT-OPEN {: supplied:n :}
      OK @ 0= IF drop EXIT THEN
      supplied swap P>REST MK-PUSH DCUR !
   ELSE drop THEN
   FRESH MK-ROW {: r:n :}
   FRESH MK-ROW {: s:n :}
   FRESH MK-ROW {: u:n :}
   region SCOPE-ROOT-REGION {: rooted:n :}
   PARAM-SCR-N @ {: base:n :}
   scope PARAM-SCR+ scope PARAM-SCR+ rooted PARAM-SCR+ PE-U8 PARAM-SCR+
   base s" mut-view" C2-MUT-FAM @ MK-PARAM {: view:n :}
   view r PUSH-LOGICAL view s PUSH-LOGICAL u u MK-QUOT {: callback:n :}
   SCOPE-ALLOC-LEN r MK-PUSH callback swap MK-PUSH
   s SCOPE-RECORDED-STEP
   OK @ IF
      scope SCOPE-EXTERIOR-XT IF
         SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT EXIT THEN
      region SCOPE-EXTERIOR-XT IF
         SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT THEN
   THEN ;

\ A C2 entry short of an operand. `need` counts its operands' cells, a record
\ operand not yet read as one cell.
: C2-UNDERFLOW ( n -- ) {: need:n :}
   MDIAG @ 0=  FAILSET @ 0=  and IF
      need MDIAG-NEED !  DCUR @ ROW-CELLS MDIAG-HAVE !
   THEN
   MD-UNDERFLOW MDIAG!  0 OK !  -1 FAILSET ! ;

: FRESH-ARGS ( n -- ) 0 ?do FRESH MK-VAR PARAM-SCR+ loop ;

\ The parent a C2 entry lends from, a fresh variable in each slot it leaves
\ open.
: C2-WANT-READ ( -- n )
   PARAM-SCR-N @ {: base:n :}
   3 FRESH-ARGS  base s" read-view" C2-READ-FAM @ MK-PARAM ;
: C2-WANT-MUT ( n -- n ) {: elem:n :}
   PARAM-SCR-N @ {: base:n :}
   3 FRESH-ARGS  elem PARAM-SCR+
   base s" mut-view" C2-MUT-FAM @ MK-PARAM ;
: C2-WANT-RECORDS ( -- n )
   PARAM-SCR-N @ {: base:n :}
   4 FRESH-ARGS  base s" records" C2-RECORDS-FAM @ MK-PARAM ;

\ A parent that is not the view a C2 entry lends from: the pair names the
\ view the entry takes and the value the stack holds there.
: C2-PARENT-MISMATCH ( n n -- ) {: want:n found:n :}
   MDIAG @ 0=  FAILSET @ 0=  and IF
      CAPTURE-CLEAR
      want FRESH MK-ROW MK-PUSH DEXP !
      found C2-LOGICAL FRESH MK-ROW MK-PUSH DACT !
      ROWS-PIN
   THEN
   0 OK !  -1 FAILSET ! ;

\ The authenticated child entry consumes a parent view and its callback,
\ executes on a new child scope, then restores the same parent view.
: SCOPE-CHILD-STEP ( n -- ) {: kind:n :}
   DCUR @ XE-PD !  RCUR @ XE-PR !
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 3 C2-UNDERFLOW EXIT THEN
   dup P>TYPE T-RES {: supplied:n :}
   \ A direct quotation has its measured edge; a quantified callback parameter
   \ has no body that could prove it cannot throw.
   supplied TAG T-QUOT = IF supplied Q>XHAS ELSE RES-TRUE THEN
   {: callback-throws:bool :}
   supplied TAG T-QUOT = IF supplied INH-CHARGE THEN
   P>REST R-RES dup TAG S-PUSH <> IF drop 3 C2-UNDERFLOW EXIT THEN
   dup P>TYPE T-RES {: parent-cell:n :}
   P>REST {: rest:n :}
   parent-cell HIDDEN-PARAM? IF parent-cell MK-LOGICAL
   ELSE parent-cell THEN {: parent:n :}
   kind 4 = IF parent MUT-VIEW? 0= IF
         FRESH MK-VAR C2-WANT-MUT parent C2-PARENT-MISMATCH EXIT THEN
   ELSE parent READ-VIEW? parent MUT-VIEW? or 0= IF
         C2-WANT-READ parent C2-PARENT-MISMATCH EXIT THEN
   THEN
   parent 1 PARAM>ARG T-RES {: ceiling:n :}
   supplied TAG T-FORALL = IF
      supplied F>DOMAIN BIND-CHILD <>
      supplied F>PARENT 0= or IF
         supplied MD-C2-CHILD-BINDER C2-REJECT EXIT THEN
      supplied F>PARENT ceiling UNIFY-EXACT 0= IF
         supplied MD-C2-CHILD-BINDER C2-REJECT EXIT THEN
   THEN
   ceiling SCOPE-CHILD-FRESH {: scope:n :}
   supplied TAG T-FORALL = IF
      supplied F>BODY scope SCOPE-INST
      parent-cell rest MK-PUSH MK-PUSH DCUR !
   THEN
   FRESH MK-ROW {: r:n :}
   FRESH MK-ROW {: s:n :}
   FRESH MK-ROW {: u:n :}
   kind 4 = IF parent scope SCOPE-CHILD-MUT-VIEW
   ELSE parent scope SCOPE-CHILD-VIEW THEN {: view:n :}
   view r PUSH-LOGICAL view s PUSH-LOGICAL u u MK-QUOT {: callback:n :}
   callback parent r PUSH-LOGICAL MK-PUSH
   parent s PUSH-LOGICAL {: output:n :}
   output SCOPE-RECORDED-STEP
   OK @ 0= IF EXIT THEN
   scope SCOPE-EXTERIOR-XT IF
      SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT EXIT THEN
   \ The native entry's own control flags cannot see a caller's callback body.
   THROW-CUR? callback-throws or IF CALL-THROW-EDGE THEN ;

\ A record crossing the initialization boundary must have all concrete type
\ and row arguments settled, including arguments under view phantoms.
: INIT-VALUE-SAFE?* ( n -- bool ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF drop RES-FALSE EXIT THEN
         P>REST R-RES
      REPEAT
      dup ISROW IF drop RES-FALSE ELSE drop RES-TRUE THEN EXIT
   THEN
   dup ISROW IF drop RES-FALSE EXIT THEN drop
   t T-RES {: x:n :}
   x TAG T-VAR = IF
      x PAY TVK@ dup TVK-SCOPE = swap TVK-REGION = or EXIT THEN
   x TAG T-STALE = IF RES-FALSE EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-SCOPE = IF
      x SCOPE-PARENT@ TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x SCOPE-SECOND@ TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-FORALL = IF
      x F>PARENT TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x F>SECOND TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      x PARAM>ARGC 0 ?do
         x i PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE unloop EXIT THEN
      loop
   THEN
   RES-TRUE ;

: INIT-VALUE-SAFE? ( n -- bool ) TWALK-RESET INIT-VALUE-SAFE?* ;

: INIT-VALUE-OK? ( n -- bool ) {: t:n :}
   t INIT-VALUE-SAFE? 0= IF RES-FALSE EXIT THEN
   t LAYOUT-MAYBE-LINEAR? IF RES-FALSE EXIT THEN
   RES-TRUE ;

: SCOPE-INIT-ELEM ( n n -- n ) {: scope:n value:n :}
   PARAM-SCR-N @ {: base:n :}
   scope PARAM-SCR+ value PARAM-SCR+
   base s" init" C2-INIT-FAM @ MK-PARAM ;

: SCOPE-INIT-VIEW ( n n n -- n ) {: parent:n scope:n value:n :}
   scope value SCOPE-INIT-ELEM {: elem:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 0 PARAM>ARG PARAM-SCR+
   scope PARAM-SCR+
   parent 2 PARAM>ARG PARAM-SCR+
   elem PARAM-SCR+
   base s" mut-view" C2-MUT-FAM @ MK-PARAM ;

: SCOPE-INIT-DROP ( n n -- n ) {: row:n width:n :}
   row
   width 0 ?do
      R-RES dup TAG S-PUSH <> IF
         s" checker: init bundle underruns row" EXIT-STATUS:INTERNAL die
      THEN
      P>REST
   loop ;

: SCOPE-RECORDS-TYPE ( n n n -- n ) {: parent:n scope:n value:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 0 PARAM>ARG PARAM-SCR+
   scope PARAM-SCR+
   parent 2 PARAM>ARG PARAM-SCR+
   value PARAM-SCR+
   base s" records" C2-RECORDS-FAM @ MK-PARAM ;

: SCOPE-RECORD-VIEW ( n n -- n ) {: parent:n scope:n :}
   parent 1 PARAM>ARG parent 3 PARAM>ARG SCOPE-INIT-ELEM {: elem:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 0 PARAM>ARG PARAM-SCR+
   scope PARAM-SCR+
   parent 2 PARAM>ARG PARAM-SCR+
   elem PARAM-SCR+
   base s" mut-view" C2-MUT-FAM @ MK-PARAM ;

: SCOPE-FIELD-REGION ( n n -- n ) {: parent:n descriptor:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 2 PARAM>ARG PARAM-SCR+
   descriptor PARAM-SCR+
   base s" loan-field" LOAN-FIELD-FAM @ MK-PARAM ;

: SCOPE-FIELD-VIEW ( n n n n n -- n )
   {: parent:n child:n projected:n init-scope:n field:n :}
   init-scope field SCOPE-INIT-ELEM {: elem:n :}
   PARAM-SCR-N @ {: base:n :}
   parent 0 PARAM>ARG PARAM-SCR+
   child PARAM-SCR+
   projected PARAM-SCR+
   elem PARAM-SCR+
   base s" mut-view" C2-MUT-FAM @ MK-PARAM ;

: SCOPE-FIELD-REJECT ( -- ) 0 OK ! -1 FAILSET ! ;

: SCOPE-FIELD-BINDER? ( n -- bool ) {: scheme:n :}
   scheme F>DOMAIN BIND-REGION =
   scheme F>PARENT 0= and
   scheme F>SECOND 0= and ;

: SCOPE-FIELD-REGION-OPEN ( n n -- n ) {: term:n projected:n :}
   term T-RES dup TAG T-FORALL = IF
      dup SCOPE-FIELD-BINDER? 0= IF
         dup MD-C2-FIELD-BINDER C2-REJECT EXIT THEN
      F>BODY projected SCOPE-INST
   THEN ;

: SCOPE-FIELD-OPEN ( n n n n -- )
   {: supplied:n ceiling:n child:n projected:n :}
   supplied TAG T-FORALL = IF
      supplied F>BODY child SCOPE-INST
      projected SCOPE-FIELD-REGION-OPEN
      DCUR @ P>REST MK-PUSH DCUR !
   THEN ;

: SCOPE-FIELD-CALLBACK ( n n n n n -- )
   {: parent:n child:n projected:n init-scope:n field:n :}
   FRESH MK-ROW {: r:n :}
   FRESH MK-ROW {: s:n :}
   FRESH MK-ROW {: u:n :}
   parent child projected init-scope field SCOPE-FIELD-VIEW {: view:n :}
   view r PUSH-LOGICAL view s PUSH-LOGICAL u u MK-QUOT {: callback:n :}
   callback parent r PUSH-LOGICAL MK-PUSH
   parent s PUSH-LOGICAL SCOPE-RECORDED-STEP ;

: SCOPE-FIELD-FACTS ( n n -- ) {: off:n bytes:n :}
   REC-ON @ IF
      REC-IX @ {: selector-ord:n :}
      FIELD-LOAN-ORD @ REC-IX !
      CWIN-COMMIT
      FIELD-LOAN-ORD @ off bytes CW-FIELD-SPAN CWIN-ADD
      selector-ord REC-IX !
   THEN
   FIELD-LOAN-OFF @ 1 0 0 off 1+ WF-ADD-FULL
   FIELD-LOAN-OFF @ 2 0 0 bytes WF-ADD-FULL ;

: SCOPE-FIELD-SCHEME? ( n n -- bool ) {: supplied:n ceiling:n :}
   supplied TAG T-FORALL <> IF RES-TRUE EXIT THEN
   supplied F>DOMAIN BIND-CHILD =
   supplied F>PARENT ceiling UNIFY-EXACT and
   supplied F>SECOND 0= and ;

: SCOPE-FIELD-MAY-THROW? ( n -- bool )
   dup TAG T-QUOT = IF Q>XHAS ELSE drop RES-TRUE THEN ;

\ A bound call of a word a `names:` row marks (CTL-NAMES) publishes the string
\ literal just before it as a use of the word it names.
defer NAMED-OPERAND-XT ( -- )


\ A qualified token keeps its symbol but no identity: both compilers match an
\ operator row on the bare spelling alone.
: TOK-IDENTITY ( n str -- n )
   {: sym:n s:str :}
   s CHECKER-QUALIFIED? IF 0 EXIT THEN
   sym CTL-FLAGS-SYM CTL-IDENTITY and ;


\ ---- the items of a built definition -----------------------------------------
\ The items a definition define-word opened records as it is built.
;package
package CHECKER-ITEMS
EXPORT BOOT:data-base
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
BODY-ITEMS:BASE-CELL RESERVED-PTR-U8-CELL ITEM-BLOCK
: ITEM-CELL@ ( n n -- n ) {: i:n f:n :}
   ITEM-BLOCK @  i BODY-ITEMS:ROW * f + cells +  cell-view @ ;

: ITEM-COUNT ( -- n ) data-base BODY-ITEMS:COUNT-CELL + @ ;

\ The first item at or past body offset off. Items ascend by offset: each is
\ appended at the body's end, and a rollback drops those at or past its cut.
: ITEM-FIRST ( n -- n ) {: off:n :}
   0 ITEM-COUNT [: BODY-ITEMS:OFF ITEM-CELL@ off < ;]
   KERNEL-SEARCH:PARTITION-POINT ;
EXPORT CHECK:BODY-TEXT?
EXPORT CHECKER-RESOLVE:REC-AT

\ The record of the CALL item spanning the u-byte token at offset off,
\ NULL-PTR for none: items apply only to a walk of the pending definition's
\ body text.
: POSTPONED-REC ( n n -- ^n ) {: off:n u:n :}
   ITEM-COUNT 0= IF NULL-PTR EXIT THEN
   BODY-TEXT? 0= IF NULL-PTR EXIT THEN
   ITEM-COUNT off ITEM-FIRST ?DO
      i BODY-ITEMS:OFF ITEM-CELL@ off <> IF NULL-PTR UNLOOP EXIT THEN
      i BODY-ITEMS:KIND ITEM-CELL@ BODY-ITEM-KIND:CALL =
      i BODY-ITEMS:LEN ITEM-CELL@ u =  and IF
         i BODY-ITEMS:A ITEM-CELL@ REC-AT UNLOOP EXIT
      THEN
   LOOP
   NULL-PTR ;
;package
package CHECK

\ Per wordlist id, one plus the index of the newest namespace record whose public
\ or private wordlist it is, 0 for none, over the records below NS-SEEN. A lookup
\ first indexes the records made since. When the count went down it drops the rows
\ naming a record at or above it, which can empty a row an older record holds; it
\ indexes from 0 again when the answer is missing or no longer holds, as after a
\ package gains its private wordlist. The cells rest in a scratch span.
SCRATCH{
PTR-VARIABLE NS-ROWS-P   variable NS-CAP   variable NS-SEEN
}SCRATCH

: NS-ENSURE ( n -- ) {: need:n :}
   need NS-CAP @ <= IF EXIT THEN
   need NS-CAP @ 2 * max 64 max {: nc:n :}
   NS-ROWS-P @ NS-CAP @ cells nc cells SR-GROW NS-ROWS-P !
   nc NS-CAP ! ;

: NS-PUT ( n n -- ) {: wid:n i:n :}
   wid 0 <= IF EXIT THEN
   wid 1 + NS-ENSURE
   i 1 +  NS-ROWS-P @ wid cells + ! ;

: NS-NOTE ( n -- ) {: i:n :}
   i REC-AT {: ns:^ :}
   ns CK-REC-WID BOOT:NAMESPACE-WL <> IF EXIT THEN
   ns @ i NS-PUT  ns CELL + @ i NS-PUT ;

: NS-CLEAR ( -- ) NS-ROWS-P @ 0 NS-CAP @ ARENA-CELLS-ZERO  0 NS-SEEN ! ;

: NS-UNNAME ( ^n n -- )
   {: row:^ top:n :}
   row @ top > IF 0 row ! THEN ;

: NS-DROP ( n -- )
   {: top:n :}
   NS-CAP @ 0 ?DO NS-ROWS-P @ i cells + top NS-UNNAME LOOP
   top NS-SEEN ! ;

: NS-INDEX ( -- )
   ndict@ NS-SEEN @ < IF ndict@ NS-DROP THEN
   ndict@ NS-SEEN @ ?DO i NS-NOTE LOOP
   ndict@ NS-SEEN ! ;

: NS-ROW@ ( n -- n ) {: wid:n :}
   wid 0 >  wid NS-CAP @ <  and IF NS-ROWS-P @ wid cells + @ ELSE 0 THEN ;

: NS-HOLDS? ( n n -- bool ) {: wid:n row:n :}
   row 0= IF RES-FALSE EXIT THEN
   row 1 - REC-AT {: ns:^ :}
   ns CK-REC-WID BOOT:NAMESPACE-WL =  wid ns @ =  wid ns CELL + @ =  or  and ;

\ The global wordlists and any wid at or below 0 are no package's: a miss on
\ them would index every record again. The namespace marker is negative, and so
\ is the WL:RETIRED of a retired record the linker's NAME-PKG asks about.
: NS-FIND ( n -- n ) {: wid:n :}
   wid 0 <=  wid WL:GLOBAL?  or IF 0 EXIT THEN
   NS-INDEX
   wid  wid NS-ROW@  NS-HOLDS? 0= IF NS-CLEAR NS-INDEX THEN
   wid NS-ROW@ {: row:n :}
   wid row NS-HOLDS? IF row ELSE 0 THEN ;

\ The package path and section of the wordlist record rec is in, found by the
\ newest namespace record that names it; false for a wordlist no package owns.
: REC-HOME ( ^n -- str n bool ) {: rec:^ :}
   rec CK-REC-WID {: wid:n :}
   wid WL:GLOBAL? IF s" " SYM-GLOBAL RES-TRUE EXIT THEN
   wid NS-FIND {: row:n :}
   row 0= IF s" " SYM-GLOBAL RES-FALSE EXIT THEN
   row 1 - REC-AT {: ns:^ :}
   ns CK-REC-NAME$
   wid ns @ = IF SYM-PUBLIC ELSE SYM-PRIVATE THEN
   RES-TRUE ;

: REC-HOME-SYM ( ^n -- n ) {: rec:^ :}
   rec REC-HOME drop {: p:str vis:n :}
   rec CK-REC-NAME$ {: t:str :}
   vis SYM-GLOBAL = IF t CHECKER-GLOBAL-SYM? EXIT THEN
   p vis t CHECKER-PKG-SYM? ;

\ The token is bound to nothing, as a number is.
: BIND-CLEAR ( -- )
   -1 TOK-DONE !
   0 TOK-SYM !  0 TOK-CTL !  0 TOK-DEAD !
   NULL-PTR TOK-REC !  0 TOK-PEND-IX !  0 TOK-PEND-OFF !  0 TOK-SEEDED !
   0 TOK-LIVE-REC ! ;

: BIND-START ( -- )
   NULL-PTR BIND-REC !  0 BIND-PEND-IX !  0 BIND-PEND-OFF !  0 BIND-SEEDED ! ;

\ The binding a record found where the definer was compiled makes, and its
\ symbol.
: BIND-PREC ( ^n -- n ) {: prec:^ :}
   prec FACTS-READ-XT  prec BIND-REC !
   prec CK-REC-WID WL:PRIMITIVES = IF BIND-SCOPE-SEEDED BIND-SEEDED ! THEN
   -1 WALK-REC !
   prec REC-HOME-SYM ;

: BIND-FILL ( n n str -- ) {: sym:n why:n s:str :}
   sym TOK-SYM !
   BIND-REC @ TOK-REC !
   BIND-PEND-IX @ TOK-PEND-IX !
   BIND-PEND-OFF @ TOK-PEND-OFF !
   BIND-SEEDED @ TOK-SEEDED !
   TOK-SYM @ CTL-FLAGS-SYM CTL-DEAD and 0= IF 0 ELSE 1 THEN TOK-DEAD !
   WALK-REC @ TOK-LIVE-REC !
   why 0= IF
      TOK-SYM @ TOK-SPELL-A @ TOK-SPELL-U @ >str NAV-USE
      TOK-SYM @ TOK-SPELL-A @ TOK-SPELL-U @ >str TOK-REC @ USE-CHECK
      TOK-SYM @ CTL-FLAGS-SYM CTL-NAMES and 0 <> IF NAMED-OPERAND-XT THEN
   THEN
   TOK-SYM @ s TOK-IDENTITY TOK-CTL ! ;

EXPORT CHECKER-ITEMS:POSTPONED-REC

\ Made on the first ask for the token DO-TOK1 is reading, and read by every
\ later reader of that token. A rejection the lookup raises names the token as
\ DO-TOK1 read it; `s` may be the fold the body walk keeps in scratch.
: BIND-TOK ( str -- )
   {: s:str :}
   TOK-DONE @ IF EXIT THEN
   BIND-CLEAR
   s ALLDIG?  s FLODIG?  or IF EXIT THEN
   BIND-START
   TSTART @ s STR:LEN POSTPONED-REC {: prec:^ :}
   prec NULL-PTR <> IF prec BIND-PREC 0
   ELSE s TOK-SPELL-A @ TOK-SPELL-U @ >str CHECKER-BIND-WHY THEN
   s BIND-FILL ;

\ A CALL item's token, spelled s, binds the record rec.
: BIND-RECORD ( ^n str -- ) {: rec:^ s:str :}
   BIND-CLEAR  BIND-START
   rec BIND-PREC 0 s BIND-FILL ;


EXPORT CHECKER-TAPE:K-CONTROL

\ The engine's `>r` `r>` `r@` are compile keywords with no record: a call bound
\ to one is filed as a control event, 25 through 27 after CF-CODE's list, so a
\ codegen tells them from an unbound name.
: RS-KEYWORD ( -- )
   TOK-SYM @ {: sym:n :}
   sym 0= IF EXIT THEN
   sym s" >r" CK-AXIOM-SYM = IF K-CONTROL 25 0 EVENT! EXIT THEN
   sym s" r>" CK-AXIOM-SYM = IF K-CONTROL 26 0 EVENT! EXIT THEN
   sym s" r@" CK-AXIOM-SYM = IF K-CONTROL 27 0 EVENT! THEN ;

EXPORT CHECKER-TAPE:K-NAME

\ Once a token's role is a source call, keep its original resolution even when
\ a later type step rejects. The declared ABI is selected by that symbol,
\ before judgment or publication can change the active name.
: BIND-SOURCE-CALL ( str -- ) {: s:str :}
   s BIND-TOK
   s ALLDIG? s FLODIG? or IF EXIT THEN
   TOK-REC @ REC>INDEX {: ix:n :}
   K-NAME ix 0 EVENT!
   ix 0< IF RS-KEYWORD THEN
   -1 BWIN-HIT !
   TOK-SYM @ 0= IF EXIT THEN
   BWIN-UNJUDGED @ 0= TOK-ABI-DONE @ 0= 0= or IF EXIT THEN
   -1 TOK-ABI-DONE !
   TOK-SYM @ FIND-SIG-SYM IF FEP @ TOK-ABI-EFF ! THEN ;

: TOK-INTRINSIC ( str -- n )
   BIND-TOK  TOK-CTL @ CTL>INTRINSIC ;

: TOK-CORE-OP? ( str -- bool )
   BIND-TOK  TOK-CTL @ CTL-CORE-OP and 0 <> ;

\ This run's recovery fact applies and is a recovery use under any authority, an
\ unjudged scan's too: the native compiler withholds the definition that used
\ it.
0 constant CALL-REJECTED
1 constant CALL-APPLIES
2 constant CALL-RECOVERS
3 constant CALL-PRIMS

: CALL-AUTHORITY ( n -- n ) {: sym:n :}
   sym PRIM-TRUSTED-SYM? IF CALL-REJECTED EXIT THEN
   FEP @ RECOVERY-ROW? IF CALL-RECOVERS EXIT THEN
   ENFORCED? 0= IF CALL-APPLIES EXIT THEN
   sym EFFECT-EXTERNAL-SYM? IF CALL-APPLIES EXIT THEN
   sym PRIM-ROWS-SYM? IF CALL-PRIMS EXIT THEN
   FEP @ ER.ACTIVE @ EFF-RECOVERY = IF CALL-REJECTED EXIT THEN
   CALL-APPLIES ;

variable CHECKER-PREFIX-CUT
variable CHECKER-PREFIX-MISS
variable CHECKER-PREFIX-ROLLBACK

: PREFIX-MISS-AT ( n n -- ) {: off:n rollback:n :}
   CHECKER-PREFIX-ACTIVE @ 0= IF exit THEN
   off CHECKER-PREFIX-CUT @ >= IF
      -1 CHECKER-PREFIX-MISS !
      rollback CHECKER-PREFIX-ROLLBACK !
   THEN ;

\ A name no row answers is E-UNDEFINED (E-BAD-QUALIFIED when malformed); true
\ when the run may define it.
: CALL-UNDEFINED ( str -- bool )
   {: s:str :}
   TSTART @ dup PREFIX-MISS-AT
   -1 UNDEFERR !
   s UNSEEN-COVERS?
   {: unseen:bool :}
   CHECKER-QBAD-TOK @ 0 <> IF -1 QUALBAD ! THEN
   unseen IF UNSEEN-RAISE ELSE UNCK-RAISE THEN
   unseen ;

EXPORT CHECKER-RESOLVE:BODY-KEYWORD?

\ A name the walk rejected for a `using` is not undefined. No definition, now or
\ later, makes a keyword a word.
: REJECT-UNDEFINED ( str -- )
   CUSING @ 0 <> IF drop EXIT THEN
   dup BODY-KEYWORD? IF
      drop RF-KEYWORD CREJECT!  0 OK !  -1 FAILSET !  EXIT
   THEN
   CALL-UNDEFINED IF EXIT THEN
   CHECKER-QBAD-TOK @ 0 <> IF RF-QUAL ELSE RF-UNDEF THEN CREJECT! ;

: ZERO-USE-TEST ( n n -- ) {: pre:n prer:n :}
   OK @ 0= IF EXIT THEN
   CURSYM @ CTL-FLAGS-SYM {: flags:n :}
   flags CTL-ZERO-TRUE CTL-ZERO-FALSE or and 0= IF EXIT THEN
   pre R-RES dup TAG S-PUSH <> IF drop EXIT THEN {: input:n :}
   input P>PROOF dup 0= IF drop EXIT THEN
   dup CP-KIND CP-CODE <> IF drop EXIT THEN
   CP-ID {: id:n :}
   prer R-RES RCUR @ R-RES <> IF EXIT THEN
   pre DCUR @ ROW-COMMON {: base:n :}
   pre ROW-TERMS base ROW-TERMS - 1 <> IF EXIT THEN
   DCUR @ ROW-TERMS base ROW-TERMS - 1 <> IF EXIT THEN
   DCUR @ R-RES {: output:n :}
   output TAG S-PUSH <> IF EXIT THEN
   output P>TYPE T-RES CC-BOOL MK-CON <> IF EXIT THEN
   flags CTL-ZERO-TRUE and 0 <> IF 1 ELSE 0 THEN {: polarity:n :}
   CP-TEST id polarity 0 CP-NEW {: proof:n :}
   output output P>REST P-COPY {: copy:n :}
   proof copy P-PROOF!
   copy DCUR ! ;

: ROW-DROP-1 ( n -- n )
   R-RES dup TAG S-PUSH <> IF s" checker: hidden group underruns row" EXIT-STATUS:INTERNAL die THEN
   P>REST ;
: ROW-DROP-N ( n n -- n ) {: w:n :}
   0 BEGIN dup w < WHILE
      swap ROW-DROP-1 swap
      1 +
   REPEAT drop ;

\ An expanded hidden group's cell count is its registry width.
: WF-POS-RECORD ( n n -- n ) {: node:n off:n :}
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? IF
      t CELL>FAM {: fam:n :}                    \ a stale window cell is still this family's
      t T-WIDTH {: w:n :}
      off  WF-POS-I @  fam  w  WF-ADD
      node  w  ROW-DROP-N EXIT
   THEN
   t LAYOUT-PARAM? IF off  WF-POS-I @  t CELL>FAM  t T-WIDTH  WF-ADD THEN
   node P>REST ;

\ The facts of row's top k operands at the token at source offset off.
: WF-ROW-SCAN ( n n n -- ) {: row:n k:n off:n :}
   row WF-CURROW !  0 WF-POS-I !
   BEGIN WF-POS-I @ k <  WF-CURROW @ R-RES TAG S-PUSH =  and WHILE
      WF-CURROW @ R-RES off WF-POS-RECORD WF-CURROW !
      WF-POS-I @ 1 + WF-POS-I !
   REPEAT ;

: WF-XPORT-K ( str -- n ) {: s:str :}
   s s" rot"   STR:= IF 3 EXIT THEN
   s s" -rot"  STR:= IF 3 EXIT THEN
   s s" 2swap" STR:= IF 4 EXIT THEN
   s s" 2over" STR:= IF 4 EXIT THEN
   s s" swap"  STR:= IF 2 EXIT THEN
   s s" over"  STR:= IF 2 EXIT THEN
   s s" nip"   STR:= IF 2 EXIT THEN
   s s" tuck"  STR:= IF 2 EXIT THEN
   s s" 2dup"  STR:= IF 2 EXIT THEN
   s s" 2drop" STR:= IF 2 EXIT THEN
   s s" 2>r"   STR:= IF 2 EXIT THEN
   s s" 2r>"   STR:= IF 2 EXIT THEN
   s s" 2r@"   STR:= IF 2 EXIT THEN
   1 ;
: WF-XPORT-RROW? ( str -- bool ) {: s:str :}
   s s" r>"  STR:= IF RES-TRUE EXIT THEN
   s s" r@"  STR:= IF RES-TRUE EXIT THEN
   s s" 2r>" STR:= IF RES-TRUE EXIT THEN
   s s" 2r@" STR:= IF RES-TRUE EXIT THEN
   RES-FALSE ;
: WF-XPORT-RECORD ( str -- ) {: s:str :}
   s WF-XPORT-RROW? IF RCUR ELSE DCUR THEN @ {: row:n :}
   s WF-XPORT-K {: k:n :}
   row k TSTART @ WF-ROW-SCAN
   TSTART @ WFN-OFF !  row WFN-ROW !  k WFN-K ! ;

\ --- width facts read at the end -------------
$0 constant WFN.OFF-OFF
$8 constant WFN.ROW-OFF
$10 constant WFN.K-OFF
$18 constant WFN-REC
$10 constant WFN-INIT

: WFNS ( -- ^n ) WFNS-P @ ;

: WFN-ENSURE ( n -- ) {: need:n :}
   need WFN-CAP @ <= IF EXIT THEN
   need WFN-CAP @ 2 * max WFN-INIT max {: cap:n :}
   WFNS-P @ WFN-CAP @ WFN-REC * cap WFN-REC * SR-GROW WFNS-P !
   cap WFN-CAP ! ;

: WFN-ROW@ ( n -- ^n ) WFN-REC * WFNS + ;

: WFN-ADD ( n n n -- ) {: off:n row:n k:n :}
   WFN-N @ 1 + WFN-ENSURE
   WFN-N @ WFN-ROW@ {: r:^ :}
   off r WFN.OFF-OFF + !  row r WFN.ROW-OFF + !  k r WFN.K-OFF + !
   WFN-N @ 1 + WFN-N ! ;

: UNSIZED-VAR? ( n -- bool )
   T-RES dup ISVAR IF PAY TVK@ TVK-UNSIZED = ELSE drop RES-FALSE THEN ;

\ Row's top k operands to the first UNSIZED var, true when it met one; with
\ fix each such var becomes MOVED and the walk goes on.
: UNSIZED-WALK ( n n bool -- bool ) {: row:n k:n fix:bool :}
   row 0 BEGIN dup k < WHILE
      over R-RES dup TAG S-PUSH <> IF drop 2drop RES-FALSE EXIT THEN
      dup P>TYPE UNSIZED-VAR? IF
         fix 0= IF drop 2drop RES-TRUE EXIT THEN
         dup P>TYPE T-RES PAY TVK-MOVED TVK-LOWER-TO
      THEN
      VALUE-REST 0= IF drop 2drop RES-FALSE EXIT THEN
      rot drop swap  1 +
   REPEAT 2drop RES-FALSE ;

: UNSIZED-IN-K? ( n n -- bool ) RES-FALSE UNSIZED-WALK ;

\ A locals group fixes its slots' widths: each UNSIZED var among row's top k
\ operands becomes MOVED.
: UNSIZED-FIX ( n n -- ) RES-TRUE UNSIZED-WALK drop ;

\ After the token's step: note the row WF-XPORT-RECORD read if it still holds
\ an UNSIZED var.
: WF-NOTE-STEP ( -- )
   WFN-K @ {: k:n :}  0 WFN-K !
   k 0=  OK @ 0=  or IF EXIT THEN
   WFN-ROW @ k UNSIZED-IN-K? 0= IF EXIT THEN
   WFN-OFF @ WFN-ROW @ k WFN-ADD ;

: WF-NOTE-SCAN ( -- )
   WFN-N @ 0 ?do
      i WFN-ROW@ {: r:^ :}
      r WFN.ROW-OFF + @  r WFN.K-OFF + @  r WFN.OFF-OFF + @  WF-ROW-SCAN
   loop ;


\ One row per cell across one op's groups, its term and its occurrence;
\ XG-START and XG-LEN hold one cell per logical group.
64 constant XG-INIT
SCRATCH{
PTR-VARIABLE XG-P   variable XG-CAP
PTR-VARIABLE XG-START-P   PTR-VARIABLE XG-LEN-P   variable XG-GROUP-CAP
}SCRATCH
2 constant XG-ROW-CELLS
: XG-TERM ( n -- ^n ) XG-ROW-CELLS * cells XG-P @ + ;
: XG-NODE ( n -- ^n ) XG-ROW-CELLS * 1 + cells XG-P @ + ;
: XG-START ( -- ^n ) XG-START-P @ ;
: XG-LEN ( -- ^n ) XG-LEN-P @ ;
variable XG-N   variable XG-TN   variable XG-ROW

: XG-GROUPS-ENSURE ( n -- ) {: need:n :}
   need XG-GROUP-CAP @ <= IF EXIT THEN
   need XG-GROUP-CAP @ 2 * max XG-INIT max {: nc:n :}
   XG-START-P @ XG-GROUP-CAP @ cells nc cells SR-GROW XG-START-P !
   XG-LEN-P @ XG-GROUP-CAP @ cells nc cells SR-GROW XG-LEN-P !
   nc XG-GROUP-CAP ! ;

: XG-T+ ( n n -- ) {: term:n node:n :}   \ term and occurrence travel together
   XG-P XG-CAP XG-TN @ 1 + XG-ROW-CELLS ARENA-ROWS-ENSURE
   term XG-TN @ XG-TERM !
   node XG-TN @ XG-NODE !
   XG-TN @ 1 + XG-TN ! ;

: XG-TERM0@ ( n -- n ) {: gi:n :}
   XG-START gi cells + @ XG-TERM @ ;

: XG-CELL-HID@ ( n n -- ) {: fam:n slot:n :}
   XG-ROW @ R-RES {: node:n :}
   node TAG S-PUSH <> IF s" checker: hidden group underruns row" EXIT-STATUS:INTERNAL die THEN
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? 0= IF s" checker: hidden group cell not hidden" EXIT-STATUS:INTERNAL die THEN
   t CELL>FAM fam <> IF s" checker: hidden group family mismatch" EXIT-STATUS:INTERNAL die THEN
   t HIDDEN-SLOT@ slot <> IF s" checker: hidden group slot mismatch" EXIT-STATUS:INTERNAL die THEN
   t node XG-T+               \ the stale wrapper and metadata travel with this cell
   node P>REST XG-ROW ! ;

: XG-READ-HID ( n -- ) {: t:n :}
   t CELL>FAM {: fam:n :}
   t T-WIDTH {: w:n :}
   t HIDDEN-SLOT@ w 1 - <> IF s" checker: hidden tag not on group top" EXIT-STATUS:INTERNAL die THEN
   w 1 - BEGIN dup 0 >= WHILE
      fam over XG-CELL-HID@
      1 -
   REPEAT drop ;

: XG-READ-VAR ( -- bool )
   FRESH MK-VAR {: tv:n :}
   FRESH MK-ROW {: rest:n :}
   XG-ROW @  tv rest MK-PUSH  UNIFY 0= IF 0 OK ! RES-FALSE EXIT THEN
   tv XG-ROW @ R-RES XG-T+
   rest XG-ROW !
   RES-TRUE ;

: XG-READ-GROUP ( -- bool )
   XG-ROW @ R-RES {: node:n :}
   node TAG S-ROW = IF XG-READ-VAR EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? IF
      t XG-READ-HID RES-TRUE EXIT THEN
   node P>TYPE node XG-T+
   node P>REST XG-ROW !
   RES-TRUE ;

: XG-GROUP-DONE ( -- )
   XG-TN @  XG-START XG-N @ cells + @  -  XG-LEN XG-N @ cells + !
   XG-N @ 1 + XG-N ! ;

: XG-READ ( n n -- bool ) {: row:n k:n :}   \ k logical groups off row; XG-ROW = rest
   k XG-GROUPS-ENSURE
   row XG-ROW !  0 XG-N !  0 XG-TN !
   0 BEGIN dup k < WHILE
      XG-TN @ XG-START XG-N @ cells + !
      XG-READ-GROUP 0= IF drop RES-FALSE EXIT THEN
      XG-GROUP-DONE
      1 +
   REPEAT drop RES-TRUE ;

: XG-PUSH-GROUP ( n n -- n ) {: gi:n :}   \ ( row -- row ) push group gi, deepest cell first
   XG-START gi cells + @ {: st:n :}
   XG-LEN gi cells + @ {: len:n :}
   st len + 1 - BEGIN dup st >= WHILE
      dup XG-NODE @
      rot P-COPY swap
      1 -
   REPEAT drop ;

: XG-REPLAY ( n str -- n ) {: t:str :}   \ ( row -- row ) push groups per index digit
   0 BEGIN dup t STR:LEN < WHILE
      dup t STR:DATA + c@ 48 -
      rot swap XG-PUSH-GROUP swap
      1 +
   REPEAT drop ;

: XG-GROUP-VAR? ( n -- bool ) {: gi:n :}
   XG-LEN gi cells + @ 1 <> IF RES-FALSE EXIT THEN
   gi XG-TERM0@ T-RES ISVAR ;

: XG-SEQ-COUNT ( n str -- n ) {: gi:n s:str :}
   0
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ 48 - gi = IF swap 1 + swap THEN
      1 +
   REPEAT drop ;

: XG-TAINT-SEQ ( str -- ) {: s:str :}
   LIN-ANY? 0= IF EXIT THEN
   0 BEGIN dup XG-N @ < WHILE
      dup XG-GROUP-VAR? IF
         dup s XG-SEQ-COUNT 1 <> IF
            dup XG-TERM0@ T-RES PAY LIN-TAINT
         THEN
      THEN
      1 +
   REPEAT drop ;

\ output permutation of each data transport as group-index digits, bottom->top
\ (group 0 = pre-op top-of-stack operand).
: XP-DATA-SEQ$ ( str -- str ) {: s:str :}
   s s" dup"   STR:= IF s" 00" EXIT THEN
   s s" drop"  STR:= IF s" " EXIT THEN
   s s" swap"  STR:= IF s" 01" EXIT THEN
   s s" over"  STR:= IF s" 101" EXIT THEN
   s s" nip"   STR:= IF s" 0" EXIT THEN
   s s" tuck"  STR:= IF s" 010" EXIT THEN
   s s" rot"   STR:= IF s" 102" EXIT THEN
   s s" -rot"  STR:= IF s" 021" EXIT THEN
   s s" 2dup"  STR:= IF s" 1010" EXIT THEN
   s s" 2drop" STR:= IF s" " EXIT THEN
   s s" 2swap" STR:= IF s" 1032" EXIT THEN
   s s" 2over" STR:= IF s" 321032" EXIT THEN
   s" checker: transport seq for non-transport" EXIT-STATUS:INTERNAL die ;

: XP-RS? ( str -- bool ) {: s:str :}
   s WF-XPORT-RROW? IF RES-TRUE EXIT THEN
   s s" >r" STR:= IF RES-TRUE EXIT THEN
   s s" 2>r" STR:= ;

: XP-RS-KEEP? ( str -- bool ) {: s:str :}
   s s" r@" STR:= IF RES-TRUE EXIT THEN
   s s" 2r@" STR:= ;

: XP-RS-SEQ$ ( str -- str )   \ rs transfer order (bottom->top; RS2->R parity)
   WF-XPORT-K 1 = IF s" 0" ELSE s" 10" THEN ;

: XPORT-RS-APPLY ( str -- ) {: s:str :}
   s WF-XPORT-RROW? IF
      s XP-RS-KEEP? IF
         XG-ROW @ s XP-RS-SEQ$ XG-REPLAY RCUR !
      ELSE
         XG-ROW @ RCUR !
      THEN
      DCUR @ s XP-RS-SEQ$ XG-REPLAY DCUR !
   ELSE
      XG-ROW @ DCUR !
      RCUR @ s XP-RS-SEQ$ XG-REPLAY RCUR !
   THEN ;

\ The transport already chose its operand groups and replay sequence. Name the
\ first exclusive C2 group whose multiplicity changed the linear count.
: C2-XPORT-TERM? ( n -- bool )
   dup SCOPED-TYPE? swap LIN-TYPE-COUNT 0 > and ;

: C2-XPORT-REJECT ( str -- ) {: s:str :}
   s XP-RS? IF
      s XP-RS-KEEP? 0= IF EXIT THEN
      0 BEGIN dup XG-N @ < WHILE
         dup XG-TERM0@ {: term:n :}
         term C2-XPORT-TERM? IF
            term MD-C2-COPY C2-REJECT drop EXIT THEN
         1 +
      REPEAT drop EXIT
   THEN
   s XP-DATA-SEQ$ {: seq:str :}
   0 BEGIN dup XG-N @ < WHILE
      dup XG-TERM0@ {: term:n :}
      term C2-XPORT-TERM? IF
         dup seq XG-SEQ-COUNT
         dup 1 > IF drop term MD-C2-COPY C2-REJECT drop EXIT THEN
         0= IF term MD-C2-DROP C2-REJECT drop EXIT THEN
      THEN
      1 +
   REPEAT drop ;

\ Every group read, back in the order it was read off: ( row -- row ).
: XG-PUSH-ALL ( n -- n )
   XG-N @ 1 - BEGIN dup 0 >= WHILE
      swap over XG-PUSH-GROUP swap
      1 -
   REPEAT drop ;

\ The return row is no call row's to describe: r> and its kin take nothing from
\ the data row, and >r leaves nothing on it.
: XPORT-CALL ( str -- )
   {: s:str :}
   FRESH MK-ROW {: base:n :}
   s WF-XPORT-RROW? IF
      base  base XG-PUSH-ALL
   ELSE s XP-RS? IF
      base XG-PUSH-ALL  base
   ELSE
      base XG-PUSH-ALL  base s XP-DATA-SEQ$ XG-REPLAY
   THEN THEN
   CALL-DOUT !  CALL-DIN !
   CALL-FREEZE ;

: XPORT-APPLY ( str -- )
   {: s:str :}
   LIN-SNAPSHOT {: bef:n rbef:n :}
   s WF-XPORT-RROW? IF RS-AT-BASE? ELSE STEP-AT-BASE? THEN {: based:bool :}   \ the row read, measured before XG-READ binds its tail
   s WF-XPORT-RROW? IF RCUR ELSE DCUR THEN @
   0  s WF-XPORT-K 0 ?do   \ ( row cells ): each operand's logical cell of known width expanded
      2dup ROW-DROP-N R-RES  dup TAG S-PUSH <> IF drop leave THEN
      P>TYPE CELL-TERMS  over +  rot swap ROW-EXPAND-TERMS swap
      2dup ROW-DROP-N R-RES P>TYPE T-RES  dup HIDDEN-PARAM? IF T-WIDTH ELSE drop 1 THEN  +
   loop drop
   s WF-XPORT-K  XG-READ 0= IF EXIT THEN
   based IF XG-TN @ UF-NEED ! THEN
   based  UF-NEED @ UF-HAVE @ >  and {: under:bool :}   \ the read spent the caller's frame
   OK @ under and  s WF-XPORT-RROW? 0= and IF STEP-UNDERFLOW! THEN
   REC-ON @ IF s XPORT-CALL THEN
   s XP-RS? IF
      s XPORT-RS-APPLY
      OK @ under and  s WF-XPORT-RROW? and IF RS-UNDERFLOW! THEN   \ r> and its kin: below the return cells pushed here
   ELSE
      XG-ROW @ s XP-DATA-SEQ$ XG-REPLAY DCUR !
      s XP-DATA-SEQ$ XG-TAINT-SEQ
   THEN
   OK @ IF
      bef rbef LIN-DELTA
      dup 0 <> IF 0 OK !  s C2-XPORT-REJECT THEN
      LIN-REJECT
   THEN ;

\ any hidden cell within the top-k CELLS implies a hidden-group operand within
\ the top-k logical operands (a group's cells start at or above its position).
: XP-BUNDLE-IN-K? ( n n -- bool ) {: row0:n k:n :}
   row0
   0 BEGIN dup k < WHILE
      over R-RES TAG S-PUSH <> IF 2drop RES-FALSE EXIT THEN
      over R-RES P>TYPE T-RES HIDDEN-PARAM? IF 2drop RES-TRUE EXIT THEN
      swap R-RES P>REST swap
      1 +
   REPEAT 2drop RES-FALSE ;

: XP-META-IN-K? ( n n -- bool ) {: row0:n k:n :}
   row0
   0 BEGIN dup k < WHILE
      over R-RES TAG S-PUSH <> IF 2drop RES-FALSE EXIT THEN
      over R-RES dup P>PROOF swap P>LOST or 0 <> IF 2drop RES-TRUE EXIT THEN
      swap R-RES P>REST swap
      1 +
   REPEAT 2drop RES-FALSE ;

: XP-OPEN-GROUP ( n n -- n ) {: row0:n k:n :}
   row0
   0 BEGIN dup k < WHILE
      over R-RES TAG S-PUSH <> IF 2drop -1 EXIT THEN
      over R-RES P>TYPE T-RES
      dup HIDDEN-PARAM? IF
         T-WIDTH rot swap ROW-DROP-N swap
      ELSE
         dup LAYOUT-PARAM? swap LOGICAL-KNOWN? 0= and IF nip EXIT THEN
         swap R-RES P>REST swap
      THEN
      1 +
   REPEAT 2drop -1 ;

: XP-OPEN-IN-K? ( n n -- bool ) XP-OPEN-GROUP 0 >= ;

: XPORT-STEP? ( str -- bool ) {: s:str :}
   LAYOUT-XPORT @ 0= IF RES-FALSE EXIT THEN
   s WF-XPORT-RROW? IF RCUR ELSE DCUR THEN @
   dup s WF-XPORT-K XP-OPEN-IN-K? IF drop RES-FALSE EXIT THEN
   dup s WF-XPORT-K XP-BUNDLE-IN-K?
   swap s WF-XPORT-K XP-META-IN-K? or 0= IF RES-FALSE EXIT THEN
   s XPORT-APPLY
   s XP-RS? 0= IF NZ-MOVED THEN
   RES-TRUE ;

\ The type of the topmost cell above the row's tail var holding a layout value
\ wider than one cell or of open width, and whether there is one.
: ROW-UNCOUNTABLE ( n -- n bool )
   BEGIN R-RES dup TAG S-PUSH = WHILE
      dup P>TYPE T-RES
      dup LAYOUT-PARAM? IF
         dup HIDDEN-PARAM? 0= IF
            dup T-UNSTALE LAYOUT-WIDTH-OPEN? IF nip RES-TRUE EXIT THEN
         THEN
         dup T-WIDTH 1 > IF nip RES-TRUE EXIT THEN
      THEN
      drop P>REST
   REPEAT RES-FALSE ;

\ depth/.s count raw cells, so over a wide value or one of open width they fail
\ closed; the type and pin are taken only when this rejection names the reason.
: HIDROW-STEP? ( -- bool )
   DCUR @ ROW-UNCOUNTABLE 0= IF drop RES-FALSE EXIT THEN
   {: wide:n :}
   MDIAG @  MD-DEPTH-WIDE MDIAG!  MDIAG @ <> IF
      wide HIDDEN-PARAM? IF
         wide MK-LOGICAL MDIAG-WIDE !  0 MDIAG-OPEN !
      ELSE
         wide MDIAG-WIDE !
         wide T-UNSTALE LAYOUT-WIDTH-OPEN? IF -1 ELSE 0 THEN MDIAG-OPEN !
      THEN
      ROWS-PIN
   THEN
   0 OK !  -1 FAILSET !
   RES-TRUE ;

\ The per-local tables grow together to LOC-CAP locals. LOCNB holds the
\ names end to end; LOCEND holds where each ends.
64 constant LOC-INIT
SCRATCH{
PTR-VARIABLE LOCNB-P   variable LOCNB-CAP   PTR-VARIABLE LOCEND-P
PTR-VARIABLE LOCTV-P   PTR-VARIABLE LOCSHOW-P
PTR-VARIABLE LOCW-P   PTR-VARIABLE LOCVAL-P   PTR-VARIABLE LOCSEQIX-P
variable LOC-CAP
}SCRATCH
: LOCNB ( -- ^u8 ) LOCNB-P @ ;
: LOCEND ( -- ^n ) LOCEND-P @ ;
: LOCTV ( -- ^n ) LOCTV-P @ ;
: LOCSHOW ( -- ^n ) LOCSHOW-P @ ;
\ LOCW: logical width of each local's binding. 1 = one cell: LOCTV holds a
\ scalar's type var or a one-cell bundle's tag term (an enum). >1 = a whole
\ hidden-field bundle: LOCTV holds the group's TAG term.
: LOCW ( -- ^n ) LOCW-P @ ;
: LOCVAL ( -- ^n ) LOCVAL-P @ ;  \ per-local chain of captured physical cells
variable LOC-CAP-HEAD
variable #LOC  variable LMODE  variable LGRP  variable LI  variable LRF
\ LOCW is live-indexed and branch-scoped locals are popped at their join with
\ their slots rebound by sibling arms, so the compiler must not read
\ LOCW by live index after the verdict. LOCW-HW records every bind
\ occurrence's FINAL width keyed by a monotone bind sequence that is never
\ popped.
256 constant LOC-HW-INIT
$0FFFFFFFFFFFFFFF constant LOC-HW-MAX-CELLS
SCRATCH{
PTR-VARIABLE LOC-HW-P   variable LOC-HW-CAP   variable LOCSEQ
}SCRATCH
: LOCSEQIX ( -- ^n ) LOCSEQIX-P @ ;
: LOC-ENSURE ( n -- ) {: need:n :}
   need LOC-CAP @ <= IF EXIT THEN
   need LOC-CAP @ 2 * max LOC-INIT max {: nc:n :}
   LOCEND-P @ LOC-CAP @ cells nc cells SR-GROW LOCEND-P !
   LOCTV-P @ LOC-CAP @ cells nc cells SR-GROW LOCTV-P !
   LOCSHOW-P @ LOC-CAP @ cells nc cells SR-GROW LOCSHOW-P !
   LOCW-P @ LOC-CAP @ cells nc cells SR-GROW LOCW-P !
   LOCVAL-P @ LOC-CAP @ cells nc cells SR-GROW LOCVAL-P !
   LOCSEQIX-P @ LOC-CAP @ cells nc cells SR-GROW LOCSEQIX-P !
   nc LOC-CAP ! ;
: LOCNB-ENSURE ( n -- ) {: need:n :}
   need LOCNB-CAP @ <= IF EXIT THEN
   need LOCNB-CAP @ 2 * max LOC-INIT 16 * max {: nc:n :}
   LOCNB-P @ LOCNB-CAP @ nc SR-GROW LOCNB-P !
   nc LOCNB-CAP ! ;
: LOC-START ( n -- n ) {: idx:n :}
   idx 0= IF 0 EXIT THEN
   idx 1 - cells LOCEND + @ ;
: LOC-NAME$ ( n -- str ) {: idx:n :}
   idx LOC-START {: start:n :}
   LOCNB start +  idx cells LOCEND + @ start - >str ;
: LOC-HW ( -- ^n ) LOC-HW-P @ ;
: LOC-HW-GROW-CAP ( n -- n ) {: need:n :}
   LOC-HW-CAP @ LOC-HW-MAX-CELLS 2 / <= IF LOC-HW-CAP @ 2 * need max LOC-HW-INIT max EXIT THEN
   need ;
: LOC-HW-ENSURE ( n -- ) {: need:n :}
   need LOC-HW-CAP @ <= IF EXIT THEN
   need LOC-HW-GROW-CAP {: cap:n :}
   LOC-HW-P @ LOC-HW-CAP @ cells cap cells SR-GROW LOC-HW-P !
   cap LOC-HW-CAP ! ;
: LOCW-HW@ ( n -- n ) cells LOC-HW + @ ;
: LOCW-HW-N@ ( -- n ) LOCSEQ @ ;
\ The no-op default keeps the call effect-known and drops the name span,
\ length and type.
defer LOCSHOWXT ( str n -- )
: LOCSHOW-DEFAULT ( -- ) [: drop drop ;] is LOCSHOWXT ;
LOCSHOW-DEFAULT
variable #CFC

: LCOLON ( str -- n ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ 58 = IF EXIT THEN
      1 +
   REPEAT ;

\ The type is read from the declaration's raw bytes: CT-FIND matches a
\ DEFLINEAR name by its declared spelling, so the folded `pkg:own` names
\ nothing where `PKG:own` names the linear type.
: LOC-SHOW-SUFFIX? ( str -- bool ) {: s:str :}
   s STR:LEN 1 = if s STR:DATA c@ 63 = exit then
   RES-FALSE ;

: LOC-SUFFIX$ ( str n -- str ) {: s:str col:n :}
   s STR:DATA col + 1 +  s STR:LEN col - 1 - >str ;

: LOC-SHOW-OFF! ( n -- ) {: idx:n :}
   0 idx cells LOCSHOW + ! ;

: LOC-SHOW-ON! ( n -- ) {: idx:n :}
   -1 idx cells LOCSHOW + ! ;

\ A layout type is stored as the asserted term: a layout binds no variable
\ outside a transport, and the capture in LOC-BIND checks it.
: LOC-TYPE-SET ( n n -- ) {: t:n idx:n :}
   t T-RES LAYOUT-PARAM? IF  t idx cells LOCTV + !  EXIT THEN
   t idx cells LOCTV + @ UNIFY OK @ and OK ! ;

: LOC-DECL-TERM ( n -- n ) {: t:n :}
   t HIDDEN-PARAM? IF t MK-LOGICAL ELSE t THEN ;

\ A local bound over a hidden group holds its tag term.
: LOC-SHOW-ONE ( n -- ) {: idx:n :}
   idx cells LOCSHOW + @ 0= if exit then
   idx cells LOCTV + @ {: t:n :}
   idx LOC-NAME$
   t LOC-DECL-TERM
   LOCSHOWXT ;

: LOC-SHOW-GROUP ( -- )
   OK @ 0= if exit then
   LGRP @ begin dup #LOC @ < while
      dup LOC-SHOW-ONE
      1 +
   repeat drop ;

\ A local bound inside a quotation or on a dead path, which the load rejects
\ while compiling the body, or read inside an unjudged body's quotation: the
\ fault rejects the definition at its token unless an earlier compile-time
\ rejection holds the diagnostic.
: LOC-REJECT ( -- )
   RCOMPILE @ 0= IF
      LOCALBAD-SCOPE LOCALBAD-KIND !  RF-LOCAL CREJECT!
   THEN
   -1 LOCALBAD !  0 OK !  -1 FAILSET ! ;

\ A locals group names only locals: `--` declares no outputs, the signature
\ does, and `|` opens no uninitialised locals. The load binds either token as a
\ local, so this is a check failure, not a compile-time rejection.
: LOC-GROUP-REJECT ( n -- ) {: kind:n :}
   FAILSET @ 0=  RCOMPILE @ 0=  and IF kind LOCALBAD-KIND ! THEN
   -1 LOCALBAD !  0 OK !  -1 FAILSET ! ;

EXPORT CHECKER-TAPE:K-LOCAL-DECL

\ Makes the slot at #LOC for the name's raw spelling, which a reference must
\ match; the name's bytes follow the previous local's.
: LOC-OPEN ( str -- ) {: s:str :}
   #LOC @ {: ix:n :}
   ix 1 + LOC-ENSURE
   ix LOC-START {: off:n :}
   off s STR:LEN + LOCNB-ENSURE
   LOCSEQ @ 1 + LOC-HW-ENSURE
   ix LOC-SHOW-OFF!
   s STR:DATA  LOCNB off +  s STR:LEN CCOPY
   off s STR:LEN + ix cells LOCEND + !
   FRESH MK-VAR ix cells LOCTV + !
   0 ix cells LOCVAL + !
   1 ix cells LOCW + !
   LOCSEQ @ ix cells LOCSEQIX + !
   1 LOCSEQ @ cells LOC-HW + !
   K-LOCAL-DECL LOCSEQ @ 0 EVENT!
   LOCSEQ @ 1 + LOCSEQ ! ;

\ Types the slot LOC-OPEN made with term T; a type scheme is rejected at the
\ first binder in the type's spelling S.
: LOC-TYPED ( str n -- ) {: s:str t:n :}
   t SCHEME-TYPE? IF s FORALL-SPAN SGBAD-SCHEME! LOC-ANN-FAILS ELSE t LOC-ANN-TERM THEN
   #LOC @ LOC-TYPE-SET ;

\ The annotation S after a local's colon. A verdict it gives names a token of
\ S and records that token's offset from the colon; one a failed signature
\ gave keeps its own.
: LOC-ANN ( str -- ) {: s:str :}
   s LOC-SHOW-SUFFIX? IF #LOC @ LOC-SHOW-ON! EXIT THEN
   SGBAD @ {: sg0:n :}
   s  s LOCAL-TYPE  LOC-TYPED
   SGBAD @ sg0 0= and IF SGBAD-A @ s STR:DATA - 1 + SGBAD-LOCAL ! THEN ;

: LOC-ADD ( ^u8 str -- )   \ raw declaration, folded declaration, their shared length
   {: ra:^ t:str :}
   t LCOLON {: col:n :}
   ra col >str LOC-OPEN
   col t STR:LEN < IF ra t STR:LEN >str col LOC-SUFFIX$ LOC-ANN THEN
   #LOC @ 1 + #LOC ! ;

\ Linear values may not launder through locals: a local reference re-pushes its
\ binding outside LIN-SNAPSHOT/LIN-CHECK, so two references would duplicate and
\ an unreferenced local would leak.
: LIN-LOCAL-REJECT ( -- )  0 OK !  -1 FAILSET !  -1 LINLOCBAD ! ;

: LIN-LOCAL-BIND-CHECK ( -- )
   LIN-ANY? 0= IF exit THEN
   LGRP @ BEGIN dup #LOC @ < WHILE
     dup cells LOCTV + @ LIN-CON? IF LIN-LOCAL-REJECT THEN
     1 + REPEAT drop ;

\ A local bound to a still-polymorphic var that only LATER resolves to a linear
\ con escapes the bind-time check. Taint each such reference's var like a stack
\ copy; LIN-TAINT-SCAN then rejects it once the var binds linear.
: LIN-LOCAL-REF-TAINT ( n -- )
   LIN-ANY? 0= IF drop exit THEN
   T-RES dup TAG T-VAR = IF PAY LIN-TAINT ELSE drop THEN ;

\ A scalar group unifies with its local's type var exactly as the step would -
\ under the same LAYOUT-XPORT transport the step runs in. Group i (0 = stack
\ top) binds local #LOC-1-i.
: LOC-ANN-BIND-CHECK ( n n -- ) {: gi:n idx:n :}
   gi XG-TERM0@  idx cells LOCTV + @  UNIFY
   dup 0=  FAILSET @ 0=  and  OK @ and  IF
      idx cells LOCTV + @ FRESH MK-ROW MK-PUSH
      gi XG-TERM0@ FRESH MK-ROW MK-PUSH
      UF-CAPTURE
   THEN
   OK @ and OK ! ;
: LOC-WIDTH! ( n n -- ) {: w:n idx:n :}
   w idx cells LOCW + !
   w  idx cells LOCSEQIX + @ cells LOC-HW + ! ;
: LOC-BUNDLE-BIND ( n n -- ) {: gi:n idx:n :}
   idx cells LOCTV + @ T-RES ISVAR 0= IF
      gi idx LOC-ANN-BIND-CHECK    \ annotated local: the annotation term must accept
      OK @ 0= IF EXIT THEN         \ this bundle's tag term (scalar annotations reject)
   THEN
   gi XG-TERM0@ T-RES idx cells LOCTV + !
   XG-LEN gi cells + @ idx LOC-WIDTH! ;

\ A local's cell as a quotation reads it: the success type where the bind's facts
\ held its normal proof, since a quotation body starts with none; else the cell.
: LOC-CAP-CELL ( n -- n ) {: node:n :}
   node P>PROOF {: proof:n :}
   proof 0= IF node EXIT THEN
   proof CP-KIND CP-NORMAL <> IF node EXIT THEN
   FACTS @ proof CP-ID FACT-HAS 0= IF node EXIT THEN
   proof CP-TYPE node P>REST MK-PUSH {: copy:n :}
   node P>LOST copy P-LOST!
   copy ;

: LOC-CAPTURE-GROUP ( n n -- ) {: gi:n idx:n :}
   0 LOC-CAP-HEAD !
   XG-START gi cells + @ {: start:n :}
   start XG-LEN gi cells + @ + 1 -
   BEGIN dup start >= WHILE
      dup XG-NODE @ {: node:n :}
      CP-LOCAL node LOC-CAP-CELL node LOC-CAP-HEAD @ CP-NEW LOC-CAP-HEAD !
      1 -
   REPEAT drop
   LOC-CAP-HEAD @ idx cells LOCVAL + ! ;


: LOC-SCALAR-BIND ( n n -- )
   {: gi:n idx:n :}
   1 LAYOUT-XPORT !
   gi XG-TERM0@  idx cells LOCTV + @  UNIFY
   0 LAYOUT-XPORT !
   dup 0=  FAILSET @ 0=  and  OK @ and  IF
      idx cells LOCTV + @ FRESH MK-ROW MK-PUSH
      gi XG-TERM0@ FRESH MK-ROW MK-PUSH
      UF-CAPTURE
   THEN
   OK @ and OK ! ;


: LOC-GROUP-BIND ( n -- ) {: gi:n :}
   #LOC @ 1 - gi - {: idx:n :}
   gi XG-TERM0@ T-RES HIDDEN-PARAM? IF
      gi idx LOC-BUNDLE-BIND
   ELSE
      gi idx LOC-SCALAR-BIND
   THEN
   OK @ IF gi idx LOC-CAPTURE-GROUP THEN ;

: LOC-BIND-GROUPS ( -- )
   LIN-SNAPSHOT {: bef:n rbef:n :}
   STEP-AT-BASE? {: based:bool :}  UF-HAVE @ {: have:n :}
   DCUR @  #LOC @ LGRP @ -  XG-READ 0= IF EXIT THEN
   XG-TN @ {: need:n :}
   0 BEGIN dup #LOC @ LGRP @ - < WHILE
      dup LOC-GROUP-BIND
      1 +
   REPEAT drop
   XG-ROW @ DCUR !
   based  need have >  and  OK @ and IF
      need UF-NEED !  have UF-HAVE !  STEP-UNDERFLOW!
   THEN
   OK @ IF bef rbef LIN-CHECK THEN ;

\ `at` is the pre row below the locals above, 0 once that is unknown.
: PRE-SKIP ( n n -- n ) {: at:n w:n :}
   at 0= IF 0 EXIT THEN
   w 0= IF at EXIT THEN
   at R-RES {: node:n :}
   node TAG S-PUSH <> IF 0 EXIT THEN
   node P>TYPE {: t:n :}
   t SPLICE-OPEN? IF 0 EXIT THEN
   t ROW-TERM-CELLS {: tw:n :}
   tw w > IF 0 EXIT THEN
   node P>REST  w tw -  RECURSE ;
: PRE-HID-RUN? ( n n n -- bool ) {: at:n fam:n slot:n :}
   slot 0 < IF RES-TRUE EXIT THEN
   at R-RES {: node:n :}
   node TAG S-PUSH <> IF RES-FALSE EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   t CELL>FAM fam <> IF RES-FALSE EXIT THEN
   t HIDDEN-SLOT@ slot <> IF RES-FALSE EXIT THEN
   node P>REST fam  slot 1 -  RECURSE ;
: PRE-GROUP ( n -- n ) {: at:n :}   \ cells of the whole group on top of `at`; 0 unknown
   at 0= IF 0 EXIT THEN
   at R-RES {: node:n :}
   node TAG S-PUSH <> IF 0 EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? 0= IF t LAYOUT-PARAM? IF 0 ELSE 1 THEN EXIT THEN
   t T-WIDTH {: w:n :}
   at  t CELL>FAM  w 1 -  PRE-HID-RUN? IF w ELSE 0 THEN ;
: PRE-PUSH ( n n n -- n ) {: row:n at:n w:n :}   \ the top w cells of `at` onto row, deepest first
   w 0= IF row EXIT THEN
   at R-RES {: node:n :}
   node  row node P>REST  w 1 -  RECURSE  P-COPY ;
: LOC-DECL-CELLS ( n n -- n ) {: at:n t:n :}   \ cells local type t binds over `at`; 0 unknown
   t ISVAR IF at PRE-GROUP EXIT THEN
   t SPLICE-OPEN? IF 0 EXIT THEN
   t T-WIDTH ;
: LOC-DECL-FROM ( n n -- n ) {: at:n idx:n :}   \ the row locals LGRP..idx bind, idx over `at`
   idx LGRP @ < IF FRESH MK-ROW EXIT THEN
   idx cells LOCTV + @ T-RES {: t:n :}
   at t LOC-DECL-CELLS {: w:n :}
   w 0= IF 0 EXIT THEN
   at w PRE-SKIP  idx 1 -  RECURSE
   dup 0= IF EXIT THEN
   t ISVAR IF at w PRE-PUSH ELSE t LOC-DECL-TERM swap PUSH-LOGICAL THEN ;
: LOC-DECL-ROW ( n -- n )   \ the pre-token row -> the row the locals bind
   #LOC @ 1 - LOC-DECL-FROM ;

: WF-TOKEN-CUT ( n -- ) {: wf0:n :}   \ drop this token's facts, the table's last rows
   WF-N @ wf0 ?do
      i WF-OFF@ TSTART @ <> IF
         s" checker: width fact past the current token" EXIT-STATUS:INTERNAL die
      THEN
   loop
   wf0 WF-N ! ;
: LOC-DECL-GROUP ( n -- ) {: gi:n :}
   #LOC @ 1 - gi - {: idx:n :}
   gi idx LOC-CAPTURE-GROUP
   XG-LEN gi cells + @ idx LOC-WIDTH! ;
: LOC-DECL-GROUPS ( n n -- ) {: decl:n wf0:n :}
   wf0 WF-TOKEN-CUT
   decl  #LOC @ LGRP @ -  TSTART @ WF-ROW-SCAN
   decl  #LOC @ LGRP @ -  XG-READ 0= IF
      s" checker: declared local row unreadable" EXIT-STATUS:INTERNAL die
   THEN
   0 BEGIN dup #LOC @ LGRP @ - < WHILE
      dup LOC-DECL-GROUP
      1 +
   REPEAT drop ;
: LOC-WIDE-TYPE ( n -- n ) {: idx:n :}   \ the type of the last local LGRP..idx declared wide, -1 for none
   idx LGRP @ < IF -1 EXIT THEN
   idx cells LOCTV + @ {: t:n :}
   t CELL-WIDE? IF t EXIT THEN
   idx 1 - RECURSE ;
: LOC-UNJ-BIND ( n n n n -- ) {: decl:n pre:n rpre:n wf0:n :}
   decl 0= IF
      #LOC @ 1 - LOC-WIDE-TYPE dup -1 = IF drop ELSE SCAN-LOST THEN
      pre rpre -1 0 0 UNJ-SPLICE EXIT
   THEN
   decl wf0 LOC-DECL-GROUPS
   pre rpre  decl ROW-CELLS  0 0 UNJ-SPLICE ;

\ The step bound CAP, the row it read, to the declared cells: each local
\ captures its group of CAP, and DCUR stays the step's output row.
: LOC-CAPTURE-BOUND ( n -- ) {: cap:n :}
   DCUR @ {: out:n :}
   cap DCUR !  LOC-BIND-GROUPS  out DCUR ! ;

\ A layout whose width read an open argument is one logical cell; a transport
\ bind cannot meet the annotation's tag with it, so it binds whole here.
: LOC-AS-BUNDLE? ( n n -- bool ) {: t:n idx:n :}
   idx cells LOCTV + @ T-RES {: ann:n :}
   t T-RES {: tl:n :}
   ann tl LOGHID-FAMILY? 0= IF RES-FALSE EXIT THEN
   TRAIL-N @ {: mark:n :}
   tl ann MK-LOGICAL UNIFY   \ binds open arguments first, so the width is the annotation's
   dup 0= IF mark TRAIL-UNWIND THEN ;
: LOC-BUNDLE-ROW ( n n -- n ) {: row:n gi:n :}   \ groups gi.. of row, such cells expanded
   gi #LOC @ LGRP @ - >= IF row EXIT THEN
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF row EXIT THEN
   node P>TYPE {: t:n :}
   t LOGICAL-KNOWN? IF row t CELL-TERMS ROW-EXPAND-TERMS gi RECURSE EXIT THEN
   t T-RES HIDDEN-PARAM? IF row PRE-GROUP ELSE 1 THEN {: w:n :}
   w 0= IF row EXIT THEN
   row w ROW-DROP-N {: below:n :}
   t #LOC @ 1 - gi - LOC-AS-BUNDLE? {: whole:bool :}   \ before the walk below: it can fix a sibling's width
   below gi 1 + RECURSE {: rest:n :}
   whole IF t rest LAYOUT-PUSH-FIELDS  node over rest FIELDS-LINEAGE! EXIT THEN
   t LOGICAL-KNOWN? IF node rest CELL-FIELDS EXIT THEN   \ a deeper local's annotation fixed its width
   rest below = IF row EXIT THEN
   rest row w PRE-PUSH ;

\ The `:}` mismatch of the local over group gi of cap, its declared type
\ against the cell there.
: LOC-OPEN-FAIL ( n n -- ) {: cap:n gi:n :}
   FAILSET @ 0=  OK @ and  cap gi XG-READ and IF   \ XG-ROW starts at the group's cell
      #LOC @ 1 - gi - cells LOCTV + @ {: ann:n :}
      XG-ROW @ R-RES P>TYPE {: cell:n :}
      0 UF-SET !  -1 CUR-UPOS !  cell T-RES ann T-RES STALE-NOTE U-FAIL
      ann FRESH MK-ROW MK-PUSH  cell FRESH MK-ROW MK-PUSH  UF-CAPTURE
   THEN
   0 OK ! ;

: LOC-OPEN-DECL ( -- n )   \ the group of a local declared open-width, -1 for none
   #LOC @ LGRP @ - 0 ?do
      #LOC @ 1 - i - cells LOCTV + @ SPLICE-OPEN? IF i unloop EXIT THEN
   loop -1 ;

: LOC-BIND
   \ A prior rejection may leave a partially bound row; the names are already parsed.
   OK @ 0= IF FRESH MK-ROW DCUR ! EXIT THEN
   FRESH {: tail:n :}
   tail MK-ROW LGRP @ BEGIN dup #LOC @ < WHILE
     dup cells LOCTV + @ T-RES LOC-DECL-TERM rot PUSH-TERM swap 1+
   REPEAT drop
   UNJ-ARMED? {: unj:bool :}
   DCUR @ {: pre:n :}  RCUR @ {: rpre:n :}  WF-N @ {: wf0:n :}
   unj IF pre LOC-DECL-ROW ELSE 0 THEN {: decl:n :}
   pre 0 LOC-BUNDLE-ROW {: cap:n :}  cap DCUR !
   cap  #LOC @ LGRP @ -  UNSIZED-FIX
   cap  #LOC @ LGRP @ -  TSTART @ WF-ROW-SCAN
   \ A captured cell LOC-BUNDLE-ROW leaves open-width binds as one cell of a
   \ wider value: the bind rejects it, typed or not.
   cap  #LOC @ LGRP @ -  XP-OPEN-GROUP {: open:n :}
   open 0 >= IF
      drop
      cap open LOC-OPEN-FAIL
   ELSE cap  #LOC @ LGRP @ -  XP-BUNDLE-IN-K? IF
      drop
      LOC-BIND-GROUPS
   ELSE
      1 LAYOUT-XPORT !                 \ capturing a local moves the value as one bundle
      tail MK-ROW RES-FALSE CHECKER-STEP-UNJ   \ a failure settles below, by declared widths
      0 LAYOUT-XPORT !
      OK @ IF cap LOC-CAPTURE-BOUND THEN
   THEN THEN
   \ An unsigned definition's own inputs show no open cell; the declared
   \ type still has to be of known width.
   OK @ IF LOC-OPEN-DECL dup 0 >= IF cap swap LOC-OPEN-FAIL ELSE drop THEN THEN
   unj IF   \ a bind that held leaves whole rows: a later rejection of this token splices nothing
      OK @ IF -1 UNJ-SPLICED ! ELSE decl pre rpre wf0 LOC-UNJ-BIND THEN
   THEN
   LOC-SHOW-GROUP
   LIN-LOCAL-BIND-CHECK ;

EXPORT CHECKER-TAPE:K-LOCAL-CLOSE

: LOC-CLOSE ( -- )
   K-LOCAL-CLOSE 0 0 EVENT!  0 LMODE !  LOC-BIND ;

\ `--` and `|` bind as in the load, so a body reference finds them and they
\ take a local's slot. In a checked body the token has failed, so LOC-BIND
\ exits on OK 0 and binds no cell to them; an unjudged scan sets OK afresh for
\ each token, so its LOC-BIND binds them as the runtime does.
: LOC-TOK
   {: ra t:str :}
   NZ-MOVED
   t s" :}" STR:= IF LOC-CLOSE ELSE
   ra t LOC-ADD
   t s" --" STR:= IF LOCALBAD-DASH LOC-GROUP-REJECT THEN
   t s" |" STR:= IF LOCALBAD-BAR LOC-GROUP-REJECT THEN THEN ;

: LOC-BEGIN ( -- )
   NZ-MOVED
   EV-OPERAND
   QDEPTH @ 0 >  PATH-DEAD? or IF LOC-REJECT ELSE
   1 LMODE !  #LOC @ LGRP ! THEN ;

: LOC-REF-ROW ( n n -- n ) {: head:n rest:n :}
   head 0= IF rest EXIT THEN
   head CP-OTHER rest RECURSE {: tail:n :}
   QDEPTH @ 0 > IF head CP-ID ELSE head CP-TYPE THEN {: node:n :}
   node FACTS @ P-VIEW-TYPE tail MK-PUSH {: copy:n :}
   node P>PROOF copy P-PROOF!
   node P>LOST copy P-LOST!
   copy ;

: LOC-PUSH-REF ( n -- ) {: idx:n :}
   idx cells LOCTV + @ LIN-LOCAL-REF-TAINT
   idx cells LOCVAL + @ DCUR @ LOC-REF-ROW DCUR ! ;

\ --- control flow: branch states saved on a CF stack and unified at joins.
\ Both rows are snapshot: A/B = data, RA/RB = return (net growth on
\ either row at a back edge is a row-occurs failure).
\ kinds: 1 if  2 if+else  3 begin  4 begin+while  5 do  6 quotation
\        7 case  8 case-of  9 match  10 match-branch (MF side arena)
\ exit-accumulator save fields: a [: ;] quotation is a nested scope, so its
\ early returns must NOT leak into the enclosing word's accumulator.
$0 constant CF.KND-OFF
$8 constant CF.SA-OFF
$10 constant CF.SB-OFF
$18 constant CF.RA-OFF
$20 constant CF.RB-OFF
$28 constant CF.DED-OFF
$30 constant CF.LN-OFF
$38 constant CF.XRO-OFF
$40 constant CF.XRR-OFF
$48 constant CF.XST-OFF
$50 constant CF.XDP-OFF
$58 constant CF.TXD-OFF
$60 constant CF.TXR-OFF
$68 constant CF.TXS-OFF
$70 constant CF.UNI-OFF
$78 constant CF.LA-OFF
$80 constant CF.LB-OFF
$88 constant CF.FA-OFF
$90 constant CF.FB-OFF
$98 constant CF.FT-OFF
$A0 constant CF.XFA-OFF
$A8 constant CF.LSC-OFF
$B0 constant CF.QRD-OFF
$B8 constant CF.TXI-OFF
$C0 constant CF.TM-OFF
$C8 constant CFS-REC
: CF.KND ( ^a -- ^a ) CF.KND-OFF + ;
: CF.SA ( ^a -- ^a ) CF.SA-OFF + ;
: CF.SB ( ^a -- ^a ) CF.SB-OFF + ;
: CF.RA ( ^a -- ^a ) CF.RA-OFF + ;
: CF.RB ( ^a -- ^a ) CF.RB-OFF + ;
: CF.DED ( ^a -- ^a ) CF.DED-OFF + ;
: CF.LN ( ^a -- ^a ) CF.LN-OFF + ;
: CF.XRO ( ^a -- ^a ) CF.XRO-OFF + ;
: CF.XRR ( ^a -- ^a ) CF.XRR-OFF + ;
: CF.XST ( ^a -- ^a ) CF.XST-OFF + ;
: CF.XDP ( ^a -- ^a ) CF.XDP-OFF + ;
: CF.TXD ( ^a -- ^a ) CF.TXD-OFF + ;
: CF.TXR ( ^a -- ^a ) CF.TXR-OFF + ;
: CF.TXS ( ^a -- ^a ) CF.TXS-OFF + ;
: CF.TXI ( ^a -- ^a ) CF.TXI-OFF + ;
\ CF.TM: the trail height at the frame's start; the run records above it are
\ the region's (RUNS-CHECK).
: CF.TM ( ^a -- ^a ) CF.TM-OFF + ;
\ CF.UNI: nonzero when the frame is a branch whose condition is provably
\ block-uniform (a uniform<bool> predicate). A block collective or barrier is
\ sound only when every open frame is uniform (ALL-CF-UNIFORM?).
: CF.UNI ( ^a -- ^a ) CF.UNI-OFF + ;
: CF.LA ( ^a -- ^a ) CF.LA-OFF + ;
: CF.LB ( ^a -- ^a ) CF.LB-OFF + ;
: CF.FA ( ^a -- ^a ) CF.FA-OFF + ;
: CF.FB ( ^a -- ^a ) CF.FB-OFF + ;
: CF.FT ( ^a -- ^a ) CF.FT-OFF + ;
: CF.XFA ( ^a -- ^a ) CF.XFA-OFF + ;
\ CF.LSC: the scope of the locals block the frame opens, 0 for none (LSC-CK).
: CF.LSC ( ^a -- ^a ) CF.LSC-OFF + ;
\ CF.QRD: on a quotation frame, 0 until it reads a local, else 2 + the deepest owner (LOC-OWNER) of one.
: CF.QRD ( ^a -- ^a ) CF.QRD-OFF + ;


SCRATCH{
PTR-VARIABLE CFS-P   variable CFS-CAP
\ The live loops: 0 for none, else 1 + the innermost live DO frame's slot,
\ whose CF.LA holds the loops live outside it. A quotation starts at none.
variable CF-LOOPS
}SCRATCH
\ XROW accumulates the data row at each exit (all returns, incl. the
\ fall-through at ';', must unify). CF.LA/LB save the live loop obligations
\ beside the corresponding data and return rows.
\
\ The path machine. PATH is PATH-DEAD where no normal continuation reaches
\ the current token, PATH-MAY where the last call may have none, which only
\ the load can tell, else PATH-LIVE; a join takes no rows from a dead input,
\ and a PATH-MAY input gives its rows as a live one does while the inputs'
\ rows fit. Where they do not, in a trial taken back, the join takes each
\ PATH-MAY input as PATH-DEAD and is left to the run at its token, naming the
\ call that entered PATH-MAY (DW-MAYJOIN, MAY-JOIN, MAY-CALL!): at most one
\ input with rows is left, which always fits; with none
\ left, the rest of the body is left to the run (UNSEEN). Every join of two
\ paths takes it: then, endof, endcase, a match branch's end, the back edge at
\ again, repeat, loop and +loop, and the exits' fold at ;, ;] and does>.
\   a call or token that never returns, exit, leave, again   -> PATH-DEAD
\   a call of a CTL-MAYDEAD word                             -> PATH-MAY
\   the start of a body, a quotation, an else arm, the arm
\   after endof, a match branch                              -> PATH-LIVE
\   on PATH-MAY, a token DEAD-CLOSE? does not admit   -> PATH-LIVE, left to the
\                                                        run (DW-MAYDIE)
\   ; on PATH-MAY  -> PATH-LIVE if the rows fit, else PATH-DEAD, left to the run
\                     (DW-MAYJOIN)
\   ;]                         -> the enclosing body's PATH, saved in CF.XDP
\   begin, while, until        -> unchanged
\ CF.DED holds the state a frame's end has so far: the if arm's at else; a
\ do's is PATH-LIVE once ?do or leave reaches its exit row; a case's is the
\ join of the arms that reach endcase. A join is PATH-LIVE when any input is,
\ else PATH-MAY when any input is, else PATH-DEAD (PATH-JOIN):
\   then         the two arms; without an else, the false arm makes it live
\   loop, +loop  the body's end and CF.DED
\   endcase      CF.DED, which the default arm joins
\   repeat       the while's exit: always live
\   match ;      the branches that reach it (MF.HAS)

: CF-ROW ( n -- ^n )
   CFS-REC * CFS-P @ + ;

: SCOPE-LOC-TYPE ( n -- n )
   cells LOCVAL + @ dup 0 <> IF CP-TYPE THEN ;
: SCOPE-CF-ROWS ( n -- n n n n ) {: idx:n :}
   idx CF-ROW {: rec:^ :}
   rec CF.SA @ rec CF.SB @ rec CF.RA @ rec CF.RB @ ;

: SCOPE-EXTERIOR? ( n -- bool ) {: scope:n :}
   0 SCOPE-WITNESS !
   scope DCUR @ SCOPE-OCC? IF RES-TRUE EXIT THEN
   scope RCUR @ SCOPE-OCC? IF RES-TRUE EXIT THEN
   scope BROW @ SCOPE-OCC? IF RES-TRUE EXIT THEN
   scope RBROW @ SCOPE-OCC? IF RES-TRUE EXIT THEN
   SGSEEN @ IF
      scope SGIN @ SCOPE-OCC? IF RES-TRUE EXIT THEN
      scope SGOUT @ SCOPE-OCC? IF RES-TRUE EXIT THEN
      SGHASR @ IF
         scope SGRIN @ SCOPE-OCC? IF RES-TRUE EXIT THEN
         scope SGROUT @ SCOPE-OCC? IF RES-TRUE EXIT THEN
      THEN
   THEN
   XSET @ IF
      scope XROW @ SCOPE-OCC? IF RES-TRUE EXIT THEN
      scope XRROW @ SCOPE-OCC? IF RES-TRUE EXIT THEN
   THEN
   #LOC @ 0 ?do
      scope i cells LOCTV + @ SCOPE-OCC? IF RES-TRUE unloop EXIT THEN
      scope i SCOPE-LOC-TYPE SCOPE-OCC? IF RES-TRUE unloop EXIT THEN
   loop
   #CFC @ 0 ?do
      i SCOPE-CF-ROWS {: da:n db:n ra:n rb:n :}
      scope da SCOPE-OCC? IF RES-TRUE unloop EXIT THEN
      scope db SCOPE-OCC? IF RES-TRUE unloop EXIT THEN
      scope ra SCOPE-OCC? IF RES-TRUE unloop EXIT THEN
      scope rb SCOPE-OCC? IF RES-TRUE unloop EXIT THEN
   loop
   RES-FALSE ;

: SCOPE-EXTERIOR-INSTALL ( -- ) [: SCOPE-EXTERIOR? ;] is SCOPE-EXTERIOR-XT ;
SCOPE-EXTERIOR-INSTALL

: SCOPE-INTRO-FENCE ( n n n n n n -- )
   {: start:n region-start:n din:n dout:n rin:n rout:n :}
   start BEGIN dup SCOPE-N @ < WHILE
      dup MK-SCOPE {: scope:n :}
      OK @ IF
         scope SCOPE-EXTERIOR-XT
         scope din SCOPE-OCC? or scope dout SCOPE-OCC? or
         scope rin SCOPE-OCC? or scope rout SCOPE-OCC? or IF
            MD-CALLBACK-NOT-GENERIC MDIAG!  0 OK ! -1 FAILSET ! THEN
      THEN
      1 +
   REPEAT drop
   region-start BEGIN dup RGN-N @ < WHILE
      dup s" region-binder" rot MK-ATOM-K {: region:n :}
      OK @ IF
         region SCOPE-EXTERIOR-XT
         region din SCOPE-OCC? or region dout SCOPE-OCC? or
         region rin SCOPE-OCC? or region rout SCOPE-OCC? or IF
            MD-CALLBACK-NOT-GENERIC MDIAG!  0 OK ! -1 FAILSET ! THEN
      THEN
      1 +
   REPEAT drop ;
: SCOPE-INTRO-FENCE-INSTALL ( -- )
   [: SCOPE-INTRO-FENCE ;] is SCOPE-INTRO-FENCE-XT ;
SCOPE-INTRO-FENCE-INSTALL

: CF-TOP ( -- ^n )
   #CFC @ 1 - CF-ROW ;

\ The deepest open frame owning local LI, -1 for the definition's own block: a
\ frame pushed after LI starts with more locals than its index. No quotation
\ owns one.
: LOC-OWNER ( n -- n ) {: li:n :}
   #CFC @ 1 - BEGIN dup 0 >= WHILE
      dup CF-ROW CF.LN @ li <= IF EXIT THEN
      1 -
   REPEAT ;

: QRD-RAISE ( n n -- ) {: dep:n idx:n :}
   idx CF-ROW {: rec:^ :}
   rec CF.KND @ 6 <> IF EXIT THEN
   rec CF.QRD @ dep max rec CF.QRD ! ;

\ Every quotation open above OWNER reads OWNER's local.
: QRD-MARK ( n -- ) {: owner:n :}
   #CFC @ owner 1 + ?do owner 2 + i QRD-RAISE loop ;

EXPORT CHECKER-TAPE:K-LOCAL-REF

\ A read of the local in slot LI.
: LOC-REF-AT ( n -- ) {: li:n :}
   QDEPTH @ 0 >  BWIN-UNJUDGED @ 0 <>  and IF LOC-REJECT EXIT THEN
   QDEPTH @ 0 > IF li LOC-OWNER QRD-MARK THEN
   K-LOCAL-REF  li cells LOCSEQIX + @  0 EVENT!
   li LOC-PUSH-REF  NZ-MOVED ;

: LOC-REF?
   {: t:str :}
   0 LRF !  #LOC @ LI !
   BEGIN LI @ 0 >  LRF @ 0=  and WHILE
     LI @ 1 - LI !
     t  LI @ LOC-NAME$  STR:= IF
       LI @ LOC-REF-AT  -1 LRF !
     THEN
   REPEAT  LRF @ ;

: CF@DED ( -- n )
   CF-TOP CF.DED @ ;

: CF@DED? ( -- bool )
   CF@DED PATH-DEAD = ;

: CF-CASE-IDX ( -- n )
   #CFC @ 2 - ;

: CF-CASE-HAS? ( n -- bool ) {: idx:n :}
   idx CF-ROW CF.DED @ PATH-DEAD <> ;

: CF-CASE-HAS! ( n -- ) {: idx:n :}
   idx CF-ROW CF.DED @ PATH @ PATH-JOIN idx CF-ROW CF.DED ! ;

: CF-CASE-DATA@ ( n -- n ) {: idx:n :}
   idx CF-ROW CF.SB @ ;

: CF-CASE-RET@ ( n -- n ) {: idx:n :}
   idx CF-ROW CF.RB @ ;

: CF-CASE-DATA! ( n n -- ) {: row:n idx:n :}
   row idx CF-ROW CF.SB ! ;

: CF-CASE-RET! ( n n -- ) {: row:n idx:n :}
   row idx CF-ROW CF.RB ! ;

\ Every frame kind bends the line, quotations included: the
\ straight-line-wrapper rule above takes nothing from a body that pushed one.
: CF-PUSH {: k s0 s1 r0 r1 :}
   -1 WRAPBENT !
   CFS-P CFS-CAP #CFC @ 1 + CFS-REC CELL / ARENA-ROWS-ENSURE
   #CFC @ CF-ROW {: rec:^ :}
   k rec CF.KND !  s0 rec CF.SA !  s1 rec CF.SB !
   r0 rec CF.RA !  r1 rec CF.RB !
   #LOC @ rec CF.LN !  0 rec CF.LSC !  0 rec CF.QRD !
   CF-LOOPS @ rec CF.LA !  0 rec CF.LB !
   FACTS @ rec CF.FA !  0 rec CF.FB !  0 rec CF.FT !
   0 rec CF.UNI !                        \ default non-uniform; CF-IF marks a uniform<bool> branch
   TRAIL-N @ rec CF.TM !
   #CFC @ 1 + #CFC ! ;

: CF@K CF-TOP CF.KND @ ;

: CF@A CF-TOP CF.SA @ ;

: CF@B CF-TOP CF.SB @ ;

: CF@RA CF-TOP CF.RA @ ;

: CF@RB CF-TOP CF.RB @ ;

: CF@LN CF-TOP CF.LN @ ;

: CF@LA ( -- n ) CF-TOP CF.LA @ ;
: CF@LB ( -- n ) CF-TOP CF.LB @ ;

: CF-DROP #CFC @ 1 - #CFC ! ;

: CF-MT? #CFC @ 0 > 0= ;

\ A block collective is block-uniform-reachable only when no enclosing frame can
\ diverge lanes: a lane-varying if, or any begin/do/case/quotation/match frame
\ (which never sets CF.UNI), makes the reach unsound.
: ALL-CF-UNIFORM? ( -- bool )
   0 BEGIN dup #CFC @ < WHILE
      dup CF-ROW CF.UNI @ 0= IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop RES-TRUE ;

: CF-FAIL ( n -- )
   MDIAG!
   0 OK !
   -1 FAILSET ! ;

\ A locals block's scope still reachable when the block ends belongs to a
\ quotation that reads its locals and outlives them; 0 is a block with none.
: LSC-CK ( n -- ) {: scope:n :}
   scope 0= IF EXIT THEN
   scope SCOPE-EXTERIOR? IF MD-LOCAL-ESCAPE CF-FAIL THEN ;

\ The frame's locals end here; an if-frame's else arm starts with no block scope.
: CF-LOC-REST ( -- )
   CF@LN #LOC !
   CF-TOP CF.LSC @ LSC-CK
   0 CF-TOP CF.LSC ! ;

\ The definition's own locals are not outside their block, so the test reads
\ none of them.
: DEF-LSC-CK ( -- )
   #LOC @ {: live:n :}
   0 #LOC !  DEF-LSC @ LSC-CK  live #LOC ! ;

\ The frames are the compiler's only while every token was walked: a word after
\ a terminating word is skipped (DEADERR), and an opener skipped so leaves its
\ closer no frame here though the compiler has one.
: CF-REJECT ( n -- )
   DEADERR @ 0= IF MDIAG-COMPILE! ELSE drop THEN ;

\ A control-flow word over no frame or another kind's is one the compiler
\ rejects, for the reason why.
: CF-AT? ( n n n -- bool )
   {: k1:n k2:n why:n :}
   CF-MT? 0= IF
      CF@K k1 =  CF@K k2 =  or IF RES-TRUE EXIT THEN
   THEN
   why CF-REJECT  why CF-FAIL  RES-FALSE ;

: CF-LOOPS= ( n -- )
   CF-LOOPS @ <> IF MD-UNLOOP-JOIN CF-FAIL THEN ;


\ The slot of the (n+1)th live loop, innermost first, or -1.
: CF-LOOP-FIND ( n -- n )
   CF-LOOPS @ swap
   BEGIN dup 0 > WHILE
      over 0= IF drop 1 - EXIT THEN
      swap 1 - CF-ROW CF.LA @ swap 1 -
   REPEAT drop 1 - ;


: SUNI-JOIN ( n -- )
   {: s:n :}
   DCUR @ s UNIFY-JOIN
   dup 0=  FAILSET @ 0=  and  OK @ and  IF s DCUR @ UF-CAPTURE THEN
   OK @ and OK ! ;


: SUNI-END ( bool n -- ) {: s:n :}
   dup 0=  FAILSET @ 0=  and  OK @ and  IF s DCUR @ UF-CAPTURE THEN
   OK @ and OK ! ;

: SUNI-IN {: s:n :} DCUR @ s UNIFY-IN  s SUNI-END ;

: SUNI-COERCE {: s:n :}
   DCUR @ s UNIFY-COERCE
   dup 0=  FAILSET @ 0=  and  OK @ and  IF -1 DEND !  s DCUR @ UF-CAPTURE THEN
   OK @ and OK ! ;

: ROW-OPEN? ( n -- bool )
   R-RES TAG S-ROW = ;

\ The body bound the open tail below this declared frame: it read the caller's
\ cells.
: ROW-BORROWED? ( n -- bool )
   dup 0= IF drop RES-FALSE EXIT THEN
   ROW-OPEN? 0= ;

\ A read below the return base is rejected at its own token; this catches a
\ return base bound with no read.
: CHECK-NO-BORROW ( -- )
   SGDBASE @ ROW-BORROWED? IF 0 OK ! THEN
   SGRBASE @ ROW-BORROWED? IF
      FAILSET @ 0=  OK @ and IF 2 RSBAD !  -1 FAILSET ! THEN
      0 OK !
   THEN ;

: CHECK-RETURNS? ( -- bool )
   PATH-DEAD? 0=  XSET @ 0 <> or ;

\ A quotation literal declares no return clause, so `;]` seals its return row:
\ it leaves the row as it found it. Unsealed, `[: >r ;] execute r>` and
\ `>r [: r> ;] execute` would certify and fail in the native compiler. Asked
\ with the literal's own rows, before CF-SEMIQ restores the outer ones.
: QUOT-RSEAL ( -- )
   RBROW @ ROW-BORROWED? IF 4 ELSE
      CHECK-RETURNS? 0= IF EXIT THEN
      RCUR @ R-RES  RBROW @ R-RES  = IF EXIT THEN
      3
   THEN {: why:n :}
   FAILSET @ 0=  OK @ and IF
      why RSBAD !  RBROW @ QRS-EXP !  RCUR @ QRS-ACT !  -1 FAILSET !
   THEN
   0 OK ! ;

variable RECEFF   variable RECEFF-ON
SCRATCH{
variable RECEFF-UEND   variable RECEFF-SYM
variable CLAUSE-WALK   \ -1 while CHECK-DOES-RUN walks a does> clause; CHECK-CLEAR zeroes it
PTR-VARIABLE OWNB-P   variable OWNB-CAP   variable OWNB-N   \ (id, term) pairs, OWN-BLOCKS
}SCRATCH

: RECEFF-ON? ( -- bool )
   RECEFF-ON @ 0 <> ;

: VSIG-ON? ( -- bool )
   VSIG @ 0 <> ;

: SGSEEN? ( -- bool )
   SGSEEN @ 0 <> ;

: RECURSE-CACHE? ( -- bool )
   VSIG-ON? 0= IF RES-FALSE EXIT THEN
   SGSEEN? 0= IF RES-FALSE EXIT THEN
   RECEFF-ON? ;

: ROWS-FIT? ( n n n n -- bool )
   {: in:n out:n rin:n rout:n :}
   in out rin rout ROWS-DEPTH {: d:n :}
   d EFFECT-DEPTH-MAX > IF -1 UNFIT !  RES-FALSE EXIT THEN
   RES-TRUE ;

\ Whether a reason leaves its definition uncheckable, where every other reason
\ rejects one.
: UNCK-REASON? ( n -- bool )
   {: why:n :}
   why MD-EFFECT-DEPTH =
   why MD-RECURSE-SIG =  or  why MD-RECURSE-DOES =  or ;

: REJECTION-UNCHECKABLE? ( -- bool )
   REJECTION@ {: k:n :}
   k RF-UNCHECKABLE =  k RF-REASON = MDIAG @ UNCK-REASON? and  or ;

\ Records term, a signature block variable, under the id its cached effect gives
\ it.
: OWNB+ ( n n -- ) {: id:n term:n :}
   OWNB-N @ 1+ OWNB-CAP @ > IF
      OWNB-CAP @ 2 * 8 max {: nc:n :}
      OWNB-P @ OWNB-CAP @ 2 * cells nc 2 * cells SR-GROW OWNB-P !
      nc OWNB-CAP !
   THEN
   OWNB-N @ 2 * cells OWNB-P @ + {: rec:^ :}
   id rec !  term rec CELL + !
   OWNB-N @ 1+ OWNB-N ! ;

\ Records the block part of every quotation in type or row t, at any depth.
\ Run while E-BUILD-EFFECT's variable map holds.
: OWN-BLOCKS* ( n -- ) {: t:n :}
   t 0= IF EXIT THEN
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x OWNQ+
      x Q>BLOCK E-RES dup ISVAR IF dup PAY E-TV-ID swap OWNB+ ELSE drop THEN
      x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x 2 TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      x 2 TWALK-PASS
   THEN ;

\ The block variables of the declared rows' quotations, which the body's walk
\ constrains and a RECURSE instance shares.
: OWN-BLOCKS ( -- )
   TWALK-RESET SGIN @ OWN-BLOCKS*  SGOUT @ OWN-BLOCKS*
   SGHASR @ IF SGRIN @ OWN-BLOCKS*  SGROUT @ OWN-BLOCKS* THEN ;

\ The instance E-INST-RESET opened takes the signature's own block variables in
\ place of fresh ones.
: OWNB-SHARE ( -- )
   0 BEGIN dup OWNB-N @ < WHILE
      dup 2 * cells OWNB-P @ + dup CELL + @ swap @ cells EI-TV + !
      1 +
   REPEAT drop ;

\ Whether a signature block variable is bound to a local's block, by this call's
\ argument or by the body before it.
: OWNB-LOCAL? ( -- bool )
   0 BEGIN dup OWNB-N @ < WHILE
      dup 2 * 1+ cells OWNB-P @ + @ T-RES TAG T-SCOPE = IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

\ The record carries sym 0 so signature lookup never sees it. The declared rows
\ are measured here, before the body binds their tails.
: SIG-EFF-CACHE!
   0 OWNB-N !  0 OWNQ-N !
   SGBAD @ IF EXIT THEN
   SGIN @ SGOUT @ SGRIN @ SGROUT @ ROWS-FIT? 0= IF EXIT THEN
   UEND @ RECEFF-UEND !
   CHECKER-REC-SYM @ RECEFF-SYM !
   0 CHECKER-REC-SYM !
   SGIN @ SGOUT @ SGRIN @ SGROUT @ SGHASR @ E-BUILD-EFFECT RECEFF !
   RECUR-MAP-KEEP
   OWN-BLOCKS
   RECEFF-SYM @ CHECKER-REC-SYM !
   -1 RECEFF-ON ! ;

\ Back to the cache's start, or to the end of the last facts read since.
: SIG-EFF-DROP
   RECEFF-ON? 0= IF EXIT THEN
   RECEFF-UEND @ USIGS-RESTORE-END
   0 RECEFF-ON ! ;

: CF-RECURSE-EFF ( ^u8 -- )
   {: h:^ :}
   DCUR @ {: pd:n :}  RCUR @ {: pr:n :}
   h E-INST-RESET  OWNB-SHARE
   ATOMN @ {: mark:n :}
   h E-HASR@ {: hasr:n :}
   h E-DIN@ E-AK-BIND
   h E-DIN@ E-INST SPLIT-MARKED {: din:n :}
   h E-DOUT@ E-INST SPLIT-MARKED {: dout:n :}
   hasr 0 <> IF h E-RIN@ E-INST SPLIT-MARKED h E-ROUT@ E-INST SPLIT-MARKED ELSE 0 0 THEN
   {: rin:n rout:n :}
   RECUR-INST-KEEP
   mark din dout rin rout E-AK-LIST
   din STEP-CALL 2drop
   OK @ IF OWNB-LOCAL? IF MD-LOCAL-ESCAPE CF-FAIL THEN THEN
   dout DCUR !
   hasr 0 <> IF rin RSUNI-IN  rout RCUR ! THEN
   E-AK-CLAIM
   pd pr DCUR @ RCUR @ TWO-ROW-LOSS {: od:n orow:n :}
   od DCUR !  orow RCUR !
   h LIN-EFF-PASS ;

: CF-RECURSE
   -1 WRAPBENT !
   RECURSE-CACHE? IF RECEFF @ E-PTR CF-RECURSE-EFF EXIT THEN
   UNFIT @ IF MD-EFFECT-DEPTH ELSE
      CLAUSE-WALK @ 0 <> IF MD-RECURSE-DOES ELSE MD-RECURSE-SIG THEN
   THEN MDIAG!
   UNCK-RAISE ;

\ A GPU predicate provably identical across every lane of the block is the
\ distinct family `uniform<bool>`.
: COND-UNIFORM? ( -- bool )
   PTX-UNIFORM-FAM @ 0= IF RES-FALSE EXIT THEN
   DCUR @ R-RES dup TAG S-PUSH <> IF drop RES-FALSE EXIT THEN
   P>TYPE T-RES dup TAG T-PARAM <> IF drop RES-FALSE EXIT THEN
   dup PARAM>FAM PTX-UNIFORM-FAM @ <> IF drop RES-FALSE EXIT THEN
   dup PARAM>ARGC 1 <> IF drop RES-FALSE EXIT THEN
   0 PARAM>ARG T-RES dup TAG T-CON <> IF drop RES-FALSE EXIT THEN
   PAY CC-BOOL = ;

: STEP-UNIFORM-BOOL-IN ( -- )
   PARAM-SCR-N @ {: base:n :}
   CC-BOOL MK-CON PARAM-SCR+
   base s" uniform" PTX-UNIFORM-FAM @ MK-PARAM
   STEP-TYPE-IN ;

: CF-TEST-ID ( -- n )   \ signed catch id: positive on a true arm
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 0 EXIT THEN
   P>PROOF dup 0= IF EXIT THEN
   dup CP-KIND CP-TEST <> IF drop 0 EXIT THEN
   dup CP-ID swap CP-TYPE 0= IF negate THEN ;

: CF-ARM-FACT ( n bool -- ) {: test:n truth:bool :}
   test 0= IF EXIT THEN
   test 0 > IF
      truth 0= IF EXIT THEN
   ELSE
      truth IF EXIT THEN
   THEN
   FACTS @ test abs FACT-ADD FACTS !
   DCUR @ ROW-VIEW DCUR !  RCUR @ ROW-VIEW RCUR ! ;


: CF-JOIN-D ( n n -- n )
   {: a:n b:n :}
   a b ROW-JOIN-PREP {: ca:n cb:n :}
   ca DCUR !  cb SUNI-JOIN
   DCUR @ ;


: CF-JOIN-R ( n n -- n )
   {: a:n b:n :}
   a b ROW-JOIN-PREP {: ca:n cb:n :}
   ca RCUR !  cb RSUNI-JOIN
   RCUR @ ;


0 constant CFM-ARMS
1 constant CFM-EXIT
2 constant CFM-LOOP

: CFM-JOIN? ( n n -- bool ) ROW-JOIN-PREP UNIFY-JOIN ;

\ Whether a site of kind passes its own depth checks and joins.
: CFM-PASS? ( n n n n n -- bool )
   {: a:n b:n ra:n rb:n kind:n :}
   kind CFM-LOOP = IF
      a b ROW-META=  ra rb ROW-META= and 0= IF RES-FALSE EXIT THEN
      b a UNIFY-JOIN  rb ra UNIFY-JOIN and EXIT
   THEN
   kind CFM-ARMS = IF
      a ROW-CELLS b ROW-CELLS <> IF RES-FALSE EXIT THEN
   THEN
   a b CFM-JOIN?  ra rb CFM-JOIN? and ;

\ Keeps the UNSIZED binds that let a site's own depth checks and joins pass,
\ and none if they would not.
: CF-MEET ( n n n n n -- )
   {: a:n b:n ra:n rb:n kind:n :}
   TRAIL-N @  LATCHES@
   {: mark:n sh:n ss:n sc:n rf:n ch:n ct:n cv:n fh:n ft:n fk:n bh:n :}
   a b UNSIZED-MEET  ra rb UNSIZED-MEET
   TRAIL-N @ {: bound:n :}
   bound mark <> IF
      a b ra rb kind CFM-PASS? IF bound ELSE mark THEN TRAIL-UNWIND
   THEN
   sh ss sc rf ch ct cv fh ft fk bh LATCHES! ;

\ CF-MEET under the facts the join will use, which its prep reads.
: CF-MEET-FACTS ( n n n n n n n -- )
   {: a:n b:n ra:n rb:n fa:n fb:n kind:n :}
   fa fb FACT-MEET JOIN-FACTS !
   a b ra rb kind CF-MEET ;

: CF-JOIN-LIVE ( n n n n n n -- )
   {: da:n db:n ra:n rb:n fa:n fb:n :}
   fa fb FACT-MEET JOIN-FACTS !
   da db CF-JOIN-D DCUR !
   ra rb CF-JOIN-R RCUR !
   JOIN-FACTS @ FACTS ! ;

: CF-ENTRY-FACTS ( -- )
   CF-TOP CF.FA @ FACTS !
   DCUR @ ROW-VIEW DCUR !  RCUR @ ROW-VIEW RCUR ! ;

\ Paths or passes that leave unlike rows: the rejection names both rows while
\ the pin is open.
: CF-ROWS-FAIL ( n n n -- )
   {: exp:n act:n why:n :}
   MDIAG @ 0=  FAILSET @ 0=  and IF
      CAPTURE-CLEAR  exp DEXP !  act DACT !  ROWS-PIN
   THEN
   why CF-FAIL ;

: RAN? ( n -- bool )
   cells TRAIL + @ 15 and {: tag:n :}
   tag 4 =  tag 5 = or ;
: RAN-FIRST? ( n -- bool ) cells TRAIL + @ 15 and 5 = ;
: RAN-ID ( n -- n ) cells TRAIL + @ 4 rshift ;
: RAN-Q ( n -- n ) cells TRAIL-OLD + @ ;

\ An earlier tail of record i's run resolves to r. Runs never nest, so only path
\ compression's entries sit between a run's first record and its later ones.
: RAN-TIED? ( n n -- bool )
   {: i:n r:n :}
   i RAN-FIRST? IF RES-FALSE EXIT THEN
   i BEGIN
      1 -
      dup RAN? IF
         dup RAN-ID MK-ROW R-RES r = IF drop RES-TRUE EXIT THEN
      THEN
   dup RAN-FIRST? UNTIL drop RES-FALSE ;

\ Run record i's tail is still free: an unbound open row, not the region's
\ entry tail in data or ret, nor tied to another tail of its run.
: RAN-KEPT? ( n n n -- bool )
   {: i:n data:n ret:n :}
   i RAN-ID MK-ROW R-RES {: r:n :}
   r ISROW 0= IF RES-FALSE EXIT THEN
   r TAIL-OPEN? 0= IF RES-FALSE EXIT THEN
   r data ROW-TAIL =  r ret ROW-TAIL = or IF RES-FALSE EXIT THEN
   i r RAN-TIED? 0= ;

\ The quotation as run record i ran it, when the entry rows held its tail
\ then, else 0: a view of the bindings just after the record.
: RAN-HELD ( n n n -- n )
   {: i:n data:n ret:n :}
   i 1 + AT-MARK
   i RAN-ID MK-ROW {: t:n :}
   t data ROW-OCC?  t ret ROW-OCC? or
   IF i RAN-Q QUOT-APPLY-INST ELSE 0 THEN
   i 1 + ;AT-MARK ;

\ Rejects run record i's narrowing when the entry rows held its quotation at
\ the run: expected is the quotation as run, found it now.
: RAN-NARROWED? ( n n n n -- bool )
   {: i:n data:n ret:n why:n :}
   i data ret RAN-KEPT? IF RES-FALSE EXIT THEN
   i data ret RAN-HELD {: exp:n :}
   exp 0= IF RES-FALSE EXIT THEN
   exp FRESH MK-ROW MK-PUSH  i RAN-Q FRESH MK-ROW MK-PUSH
   why CF-ROWS-FAIL  RES-TRUE ;

\ A region may not narrow a quotation it ran on any stack after the run: the
\ next pass, or a caller, would run the narrower one.
: RUNS-CHECK ( n n n n -- )
   {: data:n ret:n mark:n why:n :}
   TRAIL-N @ mark ?do
      i RAN? IF
         i data ret why RAN-NARROWED? IF unloop EXIT THEN
      THEN
   loop ;

\ A kept tail the entry rows still reach becomes a callback tail: the inferred
\ effect demands a quotation that runs on any stack, as the body used it.
: RUNS-PROMOTE ( n n n -- )
   {: data:n ret:n mark:n :}
   TRAIL-N @ mark ?do
      i RAN? IF
         i data ret RAN-KEPT? IF
            i RAN-ID MK-ROW R-RES
            dup data ROW-OCC?  over ret ROW-OCC? or IF
               PAY RVK-QUOT TVK-LOWER-TO
            ELSE drop THEN
         THEN
      THEN
   loop ;

\ da is the if arm's row, db the other path's and the expected one. Asked before
\ the join: ROW-CELLS follows the tail the join binds.
: CF-ARMS-DEPTH ( n n n -- )
   {: da:n db:n why:n :}
   da ROW-CELLS db ROW-CELLS <> IF db da why CF-ROWS-FAIL THEN ;

: CF-CARRIED= ( n n n n -- ) {: da:n db:n ra:n rb:n :}
   da db ROW-META=  ra rb ROW-META= and IF EXIT THEN
   da ROW-CELLS db ROW-CELLS <> IF da db MD-LOOP-DEPTH CF-ROWS-FAIL EXIT THEN
   ra ROW-CELLS rb ROW-CELLS <> IF MD-LOOP-RDEPTH CF-FAIL EXIT THEN
   MD-LOOP-CARRIED CF-FAIL ;

: CF-LOOP-FACTS ( -- )
   CF-TOP CF.FA @ FACTS !
   DCUR @ ROW-VIEW DCUR !  RCUR @ ROW-VIEW RCUR ! ;

\ Whether the join of PATH with another input in state OTHER, whose rows ROWS
\ joins as two live ones, is left to the run: an input is PATH-MAY, and in a
\ trial taken back the rows do not fit.
: MAY-LEFT? ( [ -- ] n -- bool ) {: rows other:n :}
   PATH-DEAD?  other PATH-DEAD = or IF RES-FALSE EXIT THEN
   PATH-MAY?  other PATH-MAY = or 0= IF RES-FALSE EXIT THEN
   OK @ 0= IF RES-FALSE EXIT THEN
   [: rows execute  OK @ 0 <> ;] RES-FALSE TRIAL? 0= ;

\ That join: answers OTHER as it takes it and sets PATH so.
: MAY-JOIN ( [ -- ] n -- n ) {: rows other:n :}
   rows other MAY-LEFT? 0= IF other EXIT THEN
   MAY-CALL$ DW-MAYJOIN LEFT-NAMED!
   PATH-MAY?  other PATH-MAY =  and IF TOKEN-DEAD!  UNSEEN-RAISE  PATH-DEAD EXIT THEN
   PATH-MAY? IF MAY-CALL$ DEAD-OWNER!  PATH-DEAD PATH! THEN
   other PATH-MAY = IF PATH-DEAD ELSE other THEN ;

\ The exits' rows join the body's end.
: EXITS-JOIN ( -- )
   XROW @ DCUR @ XRROW @ RCUR @
   XFACT @ FACTS @ CFM-EXIT CF-MEET-FACTS
   XROW @ DCUR @ XRROW @ RCUR @ XFACT @ FACTS @ CF-JOIN-LIVE ;

\ The exits' fold once their join set PATH: a dead end takes the exits' rows.
: EXITS-TAKE ( -- )
   PATH-DEAD? IF XROW @ DCUR !  XRROW @ RCUR !  XFACT @ FACTS ! ELSE EXITS-JOIN THEN ;

\ The join of the exits, a live input, with the end at the current token.
: FOLD-EXITS ( -- )
   XSET @ 0= IF EXIT THEN
   [: EXITS-JOIN ;] PATH-LIVE MAY-JOIN drop
   EXITS-TAKE ;

: CF-IF
   CF-TEST-ID {: test:n :}
   COND-UNIFORM? {: uni:bool :}
   uni IF STEP-UNIFORM-BOOL-IN ELSE STEP-BOOL-IN THEN
   #CFC @ {: n0:n :}
   1 DCUR @ 0 RCUR @ 0 CF-PUSH
   test CF-TOP CF.FT !
   test RES-TRUE CF-ARM-FACT
   uni  #CFC @ n0 >  and IF -1 CF-TOP CF.UNI ! THEN ;

: CF-CASE ( -- )
   7 DCUR @ 0 RCUR @ 0 CF-PUSH
   PATH-DEAD CF-TOP CF.DED ! ;

: CF-CASE-JOIN ( n -- ) {: idx:n :}
   idx CF-CASE-DATA@ DCUR @ idx CF-CASE-RET@ RCUR @
   idx CF-ROW CF.FB @ FACTS @ CFM-EXIT CF-MEET-FACTS
   idx CF-CASE-DATA@ DCUR @ idx CF-CASE-RET@ RCUR @
   idx CF-ROW CF.FB @ FACTS @ CF-JOIN-LIVE
   idx CF-ROW CF.LB @ CF-LOOPS= ;

: CF-CASE-ACCUM ( n -- ) {: idx:n :}
   [: idx CF-CASE-JOIN ;] idx CF-ROW CF.DED @ MAY-JOIN idx CF-ROW CF.DED !
   PATH-DEAD? IF EXIT THEN
   idx CF-CASE-HAS? IF
      idx CF-CASE-JOIN
      DCUR @ idx CF-CASE-DATA!
      RCUR @ idx CF-CASE-RET!
      FACTS @ idx CF-ROW CF.FB !
   ELSE
      DCUR @ idx CF-CASE-DATA!
      RCUR @ idx CF-CASE-RET!
      FACTS @ idx CF-ROW CF.FB !
      CF-LOOPS @ idx CF-ROW CF.LB !
   THEN
   idx CF-CASE-HAS! ;


: CF-OF ( -- )
   7 7 MD-NO-CASE CF-AT? IF
      STEP-N-IN
      CF@A SUNI-JOIN
      CF@RA RSUNI-JOIN
      DCUR @ RCUR @ {: data:n ret:n :}
      STEP-N-IN
      8 data 0 ret 0 CF-PUSH
   THEN ;


: CF-ENDOF ( -- )                    \ an OF frame sits on its CASE
   8 8 MD-CLOSES-NOTHING CF-AT? IF
      CF-CASE-IDX CF-CASE-ACCUM
      CF@A CF@RA {: data:n ret:n :}
      CF@LA CF-LOOPS !
      CF-LOC-REST
      PATH-LIVE PATH!
      CF-DROP
      data DCUR !  ret RCUR !
      CF-ENTRY-FACTS
   THEN ;

: CF-ENDCASE ( -- )
   7 7 MD-CLOSES-NOTHING CF-AT? IF
      PATH-DEAD? 0= IF STEP-N-IN THEN
      #CFC @ 1 - CF-CASE-ACCUM
      CF@DED? 0= IF
         CF@B DCUR !  CF@RB RCUR !  CF@DED PATH!
         CF-TOP CF.FB @ FACTS !
         CF@LB CF-LOOPS !
      ELSE
         PATH-DEAD PATH!
      THEN
      CF-LOC-REST
      CF-DROP
   THEN ;

\ An if's frame and an else's are both the compiler's IF frame, which its else
\ takes and leaves: a second else compiles, and the
\ check, which models one, fails there.
: CF-ELSE
   1 2 MD-CLOSES-NOTHING CF-AT? IF CF@K 1 <> IF MD-ELSE-TWICE CF-FAIL ELSE
     PATH @ CF-TOP CF.DED !  PATH-LIVE PATH!
     DCUR @ RCUR @ {: data:n ret:n :}
     CF@A DCUR !  CF@RA RCUR !
     CF-LOOPS @ CF-TOP CF.LB !  CF@LA CF-LOOPS !
     2 CF-TOP CF.KND !
     data CF-TOP CF.SB !
     ret CF-TOP CF.RB !
     FACTS @ CF-TOP CF.FB !
     CF-ENTRY-FACTS
     CF-TOP CF.FT @ RES-FALSE CF-ARM-FACT
     CF-LOC-REST
   THEN THEN ;

: CF-ARMS-JOIN ( -- )
   CF@B DCUR @ CF@RB RCUR @
   CF-TOP CF.FB @ FACTS @ CFM-ARMS CF-MEET-FACTS
   CF@B DCUR @ MD-ARMS-DEPTH CF-ARMS-DEPTH
   CF@B DCUR @ CF@RB RCUR @ CF-TOP CF.FB @ FACTS @ CF-JOIN-LIVE
   CF@LB CF-LOOPS= ;

: CF-THEN-ELSE-MERGE ( -- )
   [: CF-ARMS-JOIN ;] CF@DED MAY-JOIN CF-TOP CF.DED !
   PATH-DEAD? {: else-dead:bool :}
   CF@DED? {: if-dead:bool :}
   else-dead IF
      if-dead 0= IF
         CF@B DCUR !  CF@RB RCUR !  CF-TOP CF.FB @ FACTS !  CF@DED PATH!
         CF@LB CF-LOOPS !
      THEN
   ELSE
      if-dead 0= IF
         CF-ARMS-JOIN
         CF@DED PATH @ PATH-JOIN PATH!
      THEN
   THEN ;

\ The if arm that reaches then joins the false arm, which starts at the if.
: CF-FALSE-JOIN ( -- )
   DCUR @ {: true-d:n :}  RCUR @ {: true-r:n :}
   FACTS @ {: true-f:n :}
   CF@A {: entry-d:n :}  CF@RA {: entry-r:n :}
   CF-TOP CF.FA @ FACTS !
   entry-d DCUR !  entry-r RCUR !
   CF-TOP CF.FT @ RES-FALSE CF-ARM-FACT
   DCUR @ true-d RCUR @ true-r
   FACTS @ true-f CFM-ARMS CF-MEET-FACTS
   true-d DCUR @ MD-IF-DEPTH CF-ARMS-DEPTH
   DCUR @ true-d RCUR @ true-r FACTS @ true-f CF-JOIN-LIVE
   CF@LA CF-LOOPS= ;

: CF-THEN
   1 2 MD-CLOSES-NOTHING CF-AT? IF
     CF@K 1 = IF                                          \ IF ... THEN (no else)
        [: CF-FALSE-JOIN ;] PATH-LIVE MAY-JOIN drop
        PATH-DEAD? IF
           CF@A DCUR !  CF@RA RCUR !  CF-ENTRY-FACTS
           CF-TOP CF.FT @ RES-FALSE CF-ARM-FACT
           CF@LA CF-LOOPS !  PATH-LIVE PATH!
        ELSE
           CF-FALSE-JOIN  PATH-LIVE PATH!
        THEN
        CF-LOC-REST  CF-DROP
     ELSE                                                 \ IF ... ELSE ... THEN
        CF-THEN-ELSE-MERGE
        CF-LOC-REST  CF-DROP
     THEN
   THEN ;

: CF-EXIT ( -- )
   -1 WRAPBENT !
   CF-LOOPS @ 0 <> IF MD-EXIT-LOOP CF-FAIL EXIT THEN
   XSET @ IF
      XROW @ DCUR @ XRROW @ RCUR @
      XFACT @ FACTS @ CFM-EXIT CF-MEET-FACTS
      XROW @ DCUR @ XRROW @ RCUR @ XFACT @ FACTS @ CF-JOIN-LIVE
      DCUR @ XROW !  RCUR @ XRROW !  FACTS @ XFACT !
   ELSE
      DCUR @ XROW !  RCUR @ XRROW !  FACTS @ XFACT !  -1 XSET !
   THEN
   PATH-DEAD PATH! ;

: CF-UNLOOP ( -- )
   0 CF-LOOP-FIND
   dup 0 < IF drop MD-NO-LOOP CF-FAIL EXIT THEN
   CF-ROW CF.LA @ CF-LOOPS ! ;

\ A loop entry drops every CP-VALUE? fact: on the second pass a carried cell
\ need not hold the literal, input or quotation it held on the first.
: CF-LOOP-ENTRY ( -- )
   DCUR @ ROW-NO-LIT DCUR !  RCUR @ ROW-NO-LIT RCUR ! ;

: CF-BEGIN ( -- )
   CF-LOOP-ENTRY
   3 DCUR @ 0 RCUR @ 0 CF-PUSH ;


: CF-UNTIL
   STEP-BOOL-IN
   3 3 MD-CLOSES-NOTHING CF-AT? IF
     PATH-LIVE? IF
        CF@A DCUR @ CF@RA RCUR @ CFM-LOOP CF-MEET
        CF@A DCUR @ CF@RA RCUR @ CF-CARRIED=
        CF@A SUNI-JOIN  CF@RA RSUNI-LOOP
        OK @ IF CF@A CF@RA CF-TOP CF.TM @ MD-LOOP-NARROWED RUNS-CHECK THEN
     THEN
     CF@A DCUR !  CF@RA RCUR !  CF-LOOP-FACTS
     CF@LA CF-LOOPS=
     CF-LOC-REST  CF-DROP THEN ;


\ The body's end joins the loop's entry row, with LOOPS the live loops there.
: CF-BACK-JOIN ( n -- ) {: loops:n :}
   CF@A DCUR @ CF@RA RCUR @ CFM-LOOP CF-MEET
   CF@A DCUR @ CF@RA RCUR @ CF-CARRIED=
   CF@A SUNI-JOIN  CF@RA RSUNI-LOOP
   OK @ IF CF@A CF@RA CF-TOP CF.TM @ MD-LOOP-NARROWED RUNS-CHECK THEN
   loops CF-LOOPS= ;

: CF-AGAIN ( -- )
   3 3 MD-CLOSES-NOTHING CF-AT? IF
     [: CF@LA CF-BACK-JOIN ;] PATH-LIVE MAY-JOIN drop
     PATH-DEAD? 0= IF CF@LA CF-BACK-JOIN THEN
     CF@A DCUR !  CF@RA RCUR !  CF-LOOP-FACTS
     CF-LOC-REST  CF-DROP  PATH-DEAD PATH! THEN ;


: CF-WHILE
   STEP-BOOL-IN
   3 3 MD-CLOSES-NOTHING CF-AT? IF
     4 CF-TOP CF.KND !
     DCUR @ CF-TOP CF.SB !
     RCUR @ CF-TOP CF.RB !
     CF-LOOPS @ CF-TOP CF.LB !
   THEN ;


: CF-REPEAT
   4 4 MD-CLOSES-NOTHING CF-AT? IF
     [: CF@LA CF-BACK-JOIN ;] PATH-LIVE MAY-JOIN drop
     PATH-DEAD? 0= IF CF@LA CF-BACK-JOIN THEN
     CF@B DCUR !  CF@RB RCUR !  CF-LOOP-FACTS
     CF@LB CF-LOOPS !  PATH-LIVE PATH!
     CF-LOC-REST  CF-DROP THEN ;


: CF-DO ( -- )
   STEP-NN-IN
   CF-LOOP-ENTRY
   5 DCUR @ 0 RCUR @ 0 CF-PUSH
   PATH-DEAD CF-TOP CF.DED !
   #CFC @ CF-LOOPS ! ;

: CF-?DO ( -- )
   CF-DO
   PATH-LIVE CF-TOP CF.DED ! ;


\ Stops at the first DO (kind 5) or quotation boundary (kind 6): a `leave`
\ inside [: ;] does not escape to an outer loop.
: CF-FINDDO ( -- n )
   #CFC @ 1 -
   BEGIN dup 0 >= WHILE
      dup CF-ROW CF.KND @
      dup 5 = IF drop EXIT THEN
      6 = IF drop -1 EXIT THEN
      1 -
   REPEAT ;

: CF-LOOP-WHY ( -- n )
   CF-FINDDO 0< IF MD-NO-LOOP ELSE MD-CLOSES-NOTHING THEN ;

\ A live latch, a zero-trip ?do or LEAVE reaches the DO-point exit row.
\ A DO whose whole body returns or throws has no normal continuation.
: CF-LOOP
   5 5 CF-LOOP-WHY CF-AT? IF
     [: #CFC @ CF-BACK-JOIN ;] PATH-LIVE MAY-JOIN drop
     PATH-DEAD? IF CF@DED PATH!
     ELSE
        #CFC @ CF-BACK-JOIN
        CF@DED PATH @ PATH-JOIN PATH!
     THEN
     CF@LA CF-LOOPS !
     CF@A DCUR !  CF@RA RCUR !  CF-LOOP-FACTS
     CF-LOC-REST  CF-DROP THEN ;


: CF-+LOOP
   PATH-DEAD? 0= IF STEP-N-IN THEN
   CF-LOOP ;

: CF-I ( -- )
   0 CF-LOOP-FIND 0 < IF MD-NO-LOOP CF-FAIL ELSE STEP-N-OUT THEN ;

: CF-J ( -- )
   1 CF-LOOP-FIND 0 < IF MD-NO-OUTER-LOOP CF-FAIL ELSE STEP-N-OUT THEN ;

\ Whether a DO is open anywhere in the definition. The load's compiler rejects
\ a `leave` while compiling it only when none is:
\ one a quotation keeps from its DO compiles, and its check rejects it.
: CF-ANY-DO? ( -- bool )
   0 BEGIN dup #CFC @ < WHILE
      dup CF-ROW CF.KND @ 5 = IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;


\ The stack at `leave` must match the loop-exit row (the DO-point row CF.SA,
\ since the body is stack-neutral), as must the return row.
: CF-LEAVE
   -1 WRAPBENT !
   CF-FINDDO {: doidx:n :}
   doidx 0< IF
      CF-ANY-DO? 0= IF MD-NO-LOOP CF-REJECT THEN
      MD-NO-LOOP CF-FAIL
   ELSE
     doidx 1 + CF-LOOPS=
     doidx CF-ROW CF.SA @ DCUR @
     doidx CF-ROW CF.RA @ RCUR @ CFM-LOOP CF-MEET
     doidx CF-ROW CF.SA @ DCUR @
     doidx CF-ROW CF.RA @ RCUR @ CF-CARRIED=
     doidx CF-ROW CF.SA @ SUNI-JOIN
     doidx CF-ROW CF.RA @ RSUNI-JOIN
     PATH-LIVE doidx CF-ROW CF.DED !
     PATH-DEAD PATH! THEN ;


: CF-QUOT
   6  DCUR @  BROW @  RCUR @  RBROW @  CF-PUSH
   0 CF-LOOPS !
   XROW @ CF-TOP CF.XRO !  XRROW @ CF-TOP CF.XRR !
   XFACT @ CF-TOP CF.XFA !
   XSET @ CF-TOP CF.XST !  PATH @ CF-TOP CF.XDP !
   THDMASK @ CF-TOP CF.TXD !  THRMASK @ CF-TOP CF.TXR !
   THSET @ CF-TOP CF.TXS !  INHSET @ CF-TOP CF.TXI !
   0 XSET !  0 XFACT !  PATH-LIVE PATH!  0 THSET !  0 INHSET !  0 FACTS !
   QDEPTH @ 1 + QDEPTH !
   FRESH MK-ROW dup BROW ! DCUR !
   FRESH MK-ROW dup RBROW ! RCUR ! ;

SCRATCH{
variable QTMP
}SCRATCH

: QUOT-OUTER ( -- n )
   #CFC @ 2 - BEGIN dup 0 >= WHILE
      dup CF-ROW CF.KND @ 6 = IF 2 + EXIT THEN
      1 -
   REPEAT drop 0 ;

\ The scope of the block CF.QRD's encoding DEP names, minted on first use.
: DEP-SCOPE ( n -- n ) {: dep:n :}
   dep 1 = IF
      DEF-LSC @ 0= IF SCOPE-FRESH DEF-LSC ! THEN
      DEF-LSC @ EXIT
   THEN
   dep 2 - CF-ROW {: rec:^ :}
   rec CF.LSC @ 0= IF SCOPE-FRESH rec CF.LSC ! THEN
   rec CF.LSC @ ;

\ A reading quotation is bound to the deeper of its locals' innermost block and the body it is
\ written in, whose frame holds its record: an enclosing quotation's body bounds it too.
: QUOT-BLOCK-BIND ( -- )
   CF-TOP CF.QRD @ {: qrd:n :}
   qrd 0= IF EXIT THEN
   qrd QUOT-OUTER max DEP-SCOPE  QTMP @ Q>BLOCK T-RES PAY  TV! ;

: CF-SEMIQ
   6 6 MD-CLOSES-NOTHING CF-AT? IF
     FOLD-EXITS
     QUOT-RSEAL
     DCUR @ ROW-NO-PROOF DCUR !  RCUR @ ROW-NO-PROOF RCUR !
     BROW @  DCUR @  RBROW @  RCUR @  MK-QUOT QTMP !
     QUOT-BLOCK-BIND
     \ The fixed window is inferred before the tails generalize. BROW, minted
     \ first at CF-QUOT, is the floor of the vars the literal owns.
     QTMP @ BROW @ PAY CF-TOP CF.TM @ QUOT-ROWS-GENERALIZE
     QTMP @ MARK
     BROW @ RBROW @ CF-TOP CF.TM @ MD-INPUT-NARROWED RUNS-CHECK
     BROW @ RBROW @ CF-TOP CF.TM @ RUNS-PROMOTE
     PATH-DEAD? XSET @ 0= and {: noret:bool :}
     QTMP @ THDMASK @ XMASK THRMASK @ XMASK QX!
     INHSET @ CTL-INHERITED and  THSET @ IF CTL-THROW or THEN  QTMP @ Q-FACTS!
     CF-TOP CF.XRO @ XROW !  CF-TOP CF.XRR @ XRROW !
     CF-TOP CF.XFA @ XFACT !
     CF-TOP CF.XST @ XSET !  CF-TOP CF.XDP @ PATH!
     CF-TOP CF.TXD @ THDMASK !  CF-TOP CF.TXR @ THRMASK !
     CF-TOP CF.TXS @ THSET !  CF-TOP CF.TXI @ INHSET !
     CF@LA CF-LOOPS !
     QDEPTH @ 1 - QDEPTH !
     CF@B BROW !  CF@RB RBROW !
     CF@RA RCUR !
     CF-TOP CF.FA @ FACTS !
     QTMP @  CF@A  MK-PUSH {: lit:n :}
     noret IF CP-NORET 0 QTMP @ 0 CP-NEW lit P-PROOF! THEN
     lit DCUR !
     CF-LOC-REST
     CF-DROP THEN ;

$0 constant MF.FAM-OFF
$8 constant MF.TERM-OFF
$10 constant MF.BASE-OFF
$18 constant MF.RBASE-OFF
$20 constant MF.OUT-OFF
$28 constant MF.ROUT-OFF
\ MF.HAS: the join of the path states of the branches that reached their end so far.
$30 constant MF.HAS-OFF
$38 constant MF.SEEN-OFF
$40 constant MF.VCNT-OFF
$48 constant MF.TIX-OFF
$50 constant MF-REC
: MF.FAM ( ^a -- ^a ) MF.FAM-OFF + ;
: MF.TERM ( ^a -- ^a ) MF.TERM-OFF + ;
: MF.BASE ( ^a -- ^a ) MF.BASE-OFF + ;
: MF.RBASE ( ^a -- ^a ) MF.RBASE-OFF + ;
: MF.OUT ( ^a -- ^a ) MF.OUT-OFF + ;
: MF.ROUT ( ^a -- ^a ) MF.ROUT-OFF + ;
: MF.HAS ( ^a -- ^a ) MF.HAS-OFF + ;
: MF.SEEN ( ^a -- ^a ) MF.SEEN-OFF + ;
: MF.VCNT ( ^a -- ^a ) MF.VCNT-OFF + ;
: MF.TIX ( ^a -- ^a ) MF.TIX-OFF + ;


8 constant MF-CAP-INIT
variable MF-CAP-V   MF-CAP-INIT MF-CAP-V !
create MF-A-BOOT   MF-CAP-INIT MF-REC * allot
PERSISTED-PTR-VARIABLE MF-A-P    MF-A-BOOT MF-A-P !
: MF-ARENA ( -- ^n ) MF-A-P @ ;
variable MF-DEPTH   0 MF-DEPTH !

: MF-GROW ( -- )
   MF-CAP-V @ 2 * {: nc:n :}
   MF-A-P  MF-CAP-V @ MF-REC *  nc MF-REC *  REG-GROW1
   nc MF-CAP-V ! ;

: MF-ENSURE ( -- )
   MF-DEPTH @ MF-CAP-V @ < IF exit THEN
   MF-GROW ;

: MF-CUR ( -- ^n )
   MF-DEPTH @ 1 - MF-REC * MF-ARENA + ;

8 constant MSEEN-CAP-INIT
variable MSEEN-CAP-V   MSEEN-CAP-INIT MSEEN-CAP-V !
create MSEEN-BOOT   MSEEN-CAP-INIT cells allot
PERSISTED-PTR-VARIABLE MSEEN-P   MSEEN-BOOT MSEEN-P !
: MSEEN-POOL ( -- ^n ) MSEEN-P @ ;
variable MSEEN-N   0 MSEEN-N !

: MSEEN-GROW ( n -- ) {: need:n :}
   need MSEEN-CAP-V @ 2 * max {: nc:n :}
   MSEEN-P  MSEEN-CAP-V @ cells  nc cells  REG-GROW1
   nc MSEEN-CAP-V ! ;

: MSEEN-ENSURE ( n -- ) {: add:n :}
   MSEEN-N @ add + MSEEN-CAP-V @ <= IF exit THEN
   MSEEN-N @ add + MSEEN-GROW ;

: MSEEN-ALLOC ( n -- n )
   {: count:n :}
   count 63 + 64 / {: k:n :}
   k MSEEN-ENSURE
   MSEEN-N @ {: off:n :}
   MSEEN-POOL off cells + {: base:^ :}
   0 BEGIN dup k < WHILE
      dup 0 base rot cells + !
      1 +
   REPEAT drop
   MSEEN-N @ k + MSEEN-N !
   off ;

: MSEEN-CELL ( n n -- ^n ) {: off:n tag:n :}
   MSEEN-POOL  off tag 64 / + cells  + ;

: MSEEN-BIT ( n -- n )
   63 and 1 swap lshift ;

: MSEEN-GET ( n n -- bool ) {: off:n tag:n :}
   off tag MSEEN-CELL @  tag MSEEN-BIT  and 0 <> ;

: MSEEN-SET ( n n -- ) {: off:n tag:n :}
   off tag MSEEN-CELL dup @  tag MSEEN-BIT or  swap ! ;

: MSEEN-FULL? ( n n -- bool )
   {: off:n count:n :}
   0 BEGIN dup count < WHILE
      off over MSEEN-GET 0= IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop RES-TRUE ;

SCRATCH{
variable CHECKER-MATCH-MODE      \ 0 off | 1 expecting family | 2 expecting variant or ;match | 3 expecting of | 4 rejected, read unmodeled
variable MPEND   \ pending variant SUMV id between the variant token and its OF (-1 poisoned)
variable MREJ    \ match structural-reject latch: forces verdict 0, never uncheckable
variable MSKIP   \ matches open in a rejected match the walk reads unmodeled (CHECKER-MATCH-MODE 4)
}SCRATCH

: RIGID-ATOM-DOMAIN ( n -- n )   \ 0 none / 1 region / 2 extent / 3 gen
   T-RES dup TAG T-ATOM <> IF drop 0 EXIT THEN
   dup ATOM>K 0 <= IF drop 0 EXIT THEN            \ only an instantiated fresh id carries a domain
   dup ATOM>A swap ATOM>U >str RIGID-NAME-DOMAIN ;
: RIGID-DIAG-CLASSIFY ( -- )
   REJECTION@ RF-MISMATCH <> IF EXIT THEN
   DF-EXP @ 0= IF EXIT THEN
   DF-ACT @ 0= IF EXIT THEN
   DF-EXP @ RIGID-ATOM-DOMAIN {: de:n :}
   DF-ACT @ RIGID-ATOM-DOMAIN {: da:n :}
   de 0= IF EXIT THEN
   da 0= IF EXIT THEN
   de da RIGID-DOMAIN-REASON MDIAG !
   RF-REASON REJECTION ! ;

: MATCH-REJECT ( -- )
   0 OK !  -1 FAILSET !  -1 MREJ !  0 CHECKER-MATCH-MODE ! ;

\ A match whose family resolves nothing leaves the walk without the roles of
\ its tokens. The walk reads them unmodeled through the match's own `;MATCH`.
: MATCH-ABANDON ( -- )
   MATCH-REJECT  1 MSKIP !  4 CHECKER-MATCH-MODE ! ;

: MATCH-SKIP-TOK ( str -- )
   {: s:str :}
   EV-OPERAND                                \ an abandoned match compiles nothing
   s s" match" STR:= IF 1 MSKIP +! EXIT THEN
   s s" ;match" STR:= 0= IF EXIT THEN
   -1 MSKIP +!
   MSKIP @ 0= IF 0 CHECKER-MATCH-MODE ! THEN ;

: MATCH-BEGIN ( -- )
   EV-OPERAND
   1 CHECKER-MATCH-MODE ! ;

variable MTCH-ROW   variable MTCH-I   variable MTCH-TAGT
variable MTCH-W                      \ the bundle width the walk below really consumed

: MATCH-SCRUT-CELL? ( n n n -- bool ) {: fam:n w:n j:n :}   \ one bundle level, top-down
   MTCH-ROW @ R-RES TAG S-PUSH <> IF RES-FALSE EXIT THEN
   MTCH-ROW @ R-RES P>TYPE T-RES {: t:n :}
   t TAG T-STALE = IF RES-FALSE EXIT THEN   \ a match READS the bundle: no stale cell in it
   t HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   t CELL>FAM fam <> IF RES-FALSE EXIT THEN
   t HIDDEN-SLOT@  w 1 - j -  <> IF RES-FALSE EXIT THEN
   j 0 = IF t MTCH-TAGT ! THEN
   MTCH-ROW @ R-RES P>REST MTCH-ROW !
   RES-TRUE ;

: MATCH-SCRUT? ( n -- bool ) {: fam:n :}
   DCUR @ R-RES {: node:n :}
   node TAG S-PUSH <> IF RES-FALSE EXIT THEN
   node P>TYPE T-WIDTH {: w:n :}
   DCUR @ MTCH-ROW !  0 MTCH-I !  0 MTCH-TAGT !  w MTCH-W !
   BEGIN MTCH-I @ w < WHILE
      fam w MTCH-I @ MATCH-SCRUT-CELL? 0= IF RES-FALSE EXIT THEN
      MTCH-I @ 1 + MTCH-I !
   REPEAT RES-TRUE ;

: MATCH-SCRUT-DIAG ( n -- ) {: fam:n :}
   QDEPTH @ 0 > IF MD-QUOT MDIAG! EXIT THEN
   DCUR @ R-RES TAG S-PUSH <> IF MD-SCRUT MDIAG! EXIT THEN
   DCUR @ R-RES P>TYPE T-RES {: t:n :}
   t TAG T-STALE = IF t STALE-WHY MDIAG! EXIT THEN
   t LAYOUT-PARAM? 0= IF MD-SCRUT MDIAG! EXIT THEN
   t CELL>FAM fam <> IF MD-FAM-MISMATCH MDIAG! EXIT THEN
   t HIDDEN-PARAM? 0= IF MD-OPEN-ARGS MDIAG! EXIT THEN
   MD-SCRUT MDIAG! ;


: MATCH-JOIN ( -- )
   MF-CUR MF.OUT @ DCUR @ MF-CUR MF.ROUT @ RCUR @
   #CFC @ 2 - CF-ROW CF.FB @ FACTS @ CFM-EXIT CF-MEET-FACTS
   MF-CUR MF.OUT @ DCUR @ MF-CUR MF.ROUT @ RCUR @
   #CFC @ 2 - CF-ROW CF.FB @ FACTS @ CF-JOIN-LIVE
   #CFC @ 2 - CF-ROW CF.LB @ CF-LOOPS= ;

: MATCH-ACCUM ( -- )
   [: MATCH-JOIN ;] MF-CUR MF.HAS @ MAY-JOIN MF-CUR MF.HAS !
   PATH-DEAD? IF EXIT THEN
   MF-CUR MF.HAS @ PATH-DEAD <> IF
      FAILSET @ {: fs0:n :}                   \ SUNI-JOIN pins the token itself
      MATCH-JOIN
      DCUR @ MF-CUR MF.OUT !
      RCUR @ MF-CUR MF.ROUT !
      FACTS @ #CFC @ 2 - CF-ROW CF.FB !
      OK @ 0=  fs0 0=  and  MDIAG @ 0=  and IF MD-JOIN MDIAG ! THEN
   ELSE
      DCUR @ MF-CUR MF.OUT !
      RCUR @ MF-CUR MF.ROUT !
      FACTS @ #CFC @ 2 - CF-ROW CF.FB !
      CF-LOOPS @ #CFC @ 2 - CF-ROW CF.LB !
   THEN
   MF-CUR MF.HAS @ PATH @ PATH-JOIN MF-CUR MF.HAS ! ;


: MATCH-ENDOF ( -- )   \ dispatcher-guarded: top CFS frame is the kind-10 branch
   MATCH-ACCUM
   CF-LOC-REST
   CF-DROP
   CF@LA CF-LOOPS !
   PATH-LIVE PATH!
   MF-CUR MF.BASE @ DCUR !
   MF-CUR MF.RBASE @ RCUR !
   CF-ENTRY-FACTS
   2 CHECKER-MATCH-MODE ! ;

: MATCH-SEMI ( -- )
   CF-MT? IF MD-STRAY MDIAG! MATCH-REJECT EXIT THEN
   CF@K 9 <> IF MD-STRAY MDIAG! MATCH-REJECT EXIT THEN
   MF-CUR MF.SEEN @ MF-CUR MF.VCNT @ MSEEN-FULL? 0= IF
      MDIAG @ 0=  FAILSET @ 0=  and IF
         MD-NONEXH MDIAG !
         MF-CUR MF.FAM @ MDIAG-FAM !
         MF-CUR MF.SEEN @ MDIAG-SEEN !
         MF-CUR MF.VCNT @ MDIAG-VCNT !
      THEN
      0 OK !  -1 MREJ !
   THEN
   MF-CUR MF.HAS @ PATH-DEAD <> IF
      MF-CUR MF.OUT @ DCUR !
      MF-CUR MF.ROUT @ RCUR !
      CF-TOP CF.FB @ FACTS !
      CF@LB CF-LOOPS !
      MF-CUR MF.HAS @ PATH!
   ELSE
      MF-CUR MF.BASE @ DCUR !
      MF-CUR MF.RBASE @ RCUR !
      CF-TOP CF.FA @ FACTS !
      PATH-DEAD PATH!                             \ every branch exited: no normal continuation
   THEN
   CF-LOC-REST
   CF-DROP
   MF-DEPTH @ 1 - MF-DEPTH !
   0 CHECKER-MATCH-MODE ! ;

: CF-ENDOF-DISPATCH ( -- )
   CF-MT? IF CF-ENDOF EXIT THEN
   CF@K 10 = IF MATCH-ENDOF EXIT THEN
   CF-ENDOF ;

\ A control keyword's code is its place in this list, the K-CONTROL event's
\ a0; -1 for any other spelling.
: CF-CODE ( str -- n )
   {: s:str :}
   s s" [:" STR:= IF 0 EXIT THEN
   s s" ;]" STR:= IF 1 EXIT THEN
   s s" if" STR:= IF 2 EXIT THEN
   s s" else" STR:= IF 3 EXIT THEN
   s s" then" STR:= IF 4 EXIT THEN
   s s" case" STR:= IF 5 EXIT THEN
   s s" of" STR:= IF 6 EXIT THEN
   s s" endof" STR:= IF 7 EXIT THEN
   s s" endcase" STR:= IF 8 EXIT THEN
   s s" ;match" STR:= IF 9 EXIT THEN
   s s" begin" STR:= IF 10 EXIT THEN
   s s" until" STR:= IF 11 EXIT THEN
   s s" again" STR:= IF 12 EXIT THEN
   s s" while" STR:= IF 13 EXIT THEN
   s s" repeat" STR:= IF 14 EXIT THEN
   s s" do" STR:= IF 15 EXIT THEN
   s s" ?do" STR:= IF 16 EXIT THEN
   s s" loop" STR:= IF 17 EXIT THEN
   s s" +loop" STR:= IF 18 EXIT THEN
   s s" i" STR:= IF 19 EXIT THEN
   s s" j" STR:= IF 20 EXIT THEN
   s s" exit" STR:= IF 21 EXIT THEN
   s s" leave" STR:= IF 22 EXIT THEN
   s s" unloop" STR:= IF 23 EXIT THEN
   s s" recurse" STR:= IF 24 EXIT THEN
   -1 ;

EXPORT CHECKER-RESOLVE:NAME-KEYWORD?

: CF-STEP ( n -- ) {: code:n :}
   K-CONTROL code 0 EVENT!
   code case
      0 of CF-QUOT endof
      1 of CF-SEMIQ endof
      2 of CF-IF endof
      3 of CF-ELSE endof
      4 of CF-THEN endof
      5 of CF-CASE endof
      6 of CF-OF endof
      7 of CF-ENDOF-DISPATCH endof
      8 of CF-ENDCASE endof
      9 of MD-STRAY MDIAG-COMPILE! MD-STRAY CF-FAIL endof
      10 of CF-BEGIN endof
      11 of CF-UNTIL endof
      12 of CF-AGAIN endof
      13 of CF-WHILE endof
      14 of CF-REPEAT endof
      15 of CF-DO endof
      16 of CF-?DO endof
      17 of CF-LOOP endof
      18 of CF-+LOOP endof
      19 of CF-I endof
      20 of CF-J endof
      21 of CF-EXIT endof
      22 of CF-LEAVE endof
      23 of CF-UNLOOP endof
      24 of CF-RECURSE endof
   endcase ;
\ The first token of the checked text is the word's name (skipped, kept for the
\ recorder).
SCRATCH{
variable TOK0
}SCRATCH
variable CTLNEW
variable CTLDNEW   variable CTLRNEW   \ the intact masks recorded beside them
variable CTLZNEW   \ the NORET.NONZERO masks
\ the engine folds A-Z in keyword and dict matching — fold every token the same
\ way (into a scratch copy: the source text may live in the read-only image).
variable TKFU
SCRATCH{
variable SKI  variable SKF
}SCRATCH

: CHECKER-BYTE@ ( ^u8 n -- n )
   + c@ ;

: CHECKER-SC-LEAD? ( n -- bool )
   CHECKER-FOLD-C dup $73 = swap $63 = or ;

: CHECKER-STRING-LEAD? ( n -- bool )
   dup CHECKER-SC-LEAD? swap $2E = or ;

: NORMAL-STRING-OPENER? ( str -- bool ) {: s:str :}
   s STR:LEN 2 <> IF RES-FALSE EXIT THEN
   s STR:DATA 1 CHECKER-BYTE@ $22 <> IF RES-FALSE EXIT THEN
   s STR:DATA 0 CHECKER-BYTE@ CHECKER-STRING-LEAD? ;

: ESCAPED-STRING-OPENER? ( str -- bool ) {: s:str :}
   s STR:LEN 3 <> IF RES-FALSE EXIT THEN
   s STR:DATA 1 CHECKER-BYTE@ $5C <> IF RES-FALSE EXIT THEN
   s STR:DATA 2 CHECKER-BYTE@ $22 <> IF RES-FALSE EXIT THEN
   s STR:DATA 0 CHECKER-BYTE@ CHECKER-STRING-LEAD? ;

: STRING-OPENER? ( str -- bool )
   dup NORMAL-STRING-OPENER? IF drop RES-TRUE EXIT THEN
   ESCAPED-STRING-OPENER? ;

: PARSE-LIT? ( str -- bool ) s" [char]" STR:= ;

: PKG-LIT? ( str -- bool ) s" [package]" STR:= ;

\ A `[package]` literal's body: the open package's record name, folded.
SCRATCH{
PTR-VARIABLE PKG-LIT-P
SCRATCH-VARIABLE PKG-LIT-CAP      \ PKG-LIT-P's room, in cells
variable PKG-LIT-U
}SCRATCH
: PKG-LIT-NAME ( -- ^u8 ) PKG-LIT-P @ ;
variable PPAY-ON      \ did the token just judged compile PKG-LIT-NAME?

\ A `[type]` row's spelling: its width in decimal.
SCRATCH{
create TYPE-LIT-DIGITS 20 allot
variable TYPE-LIT-U
}SCRATCH
variable TPAY-ON      \ did the token just judged compile TYPE-LIT-DIGITS?

: SKIP-STRING-PAYLOAD
   TI @ SKI !  0 SKF !
   BEGIN SKI @ TBLEN @ <  SKF @ 0=  and WHILE
      SKI @ TBYTE@ 34 = IF -1 SKF ! ELSE SKI @ 1 + SKI ! THEN
   REPEAT
   SKF @ IF SKI @ 1 + TI ! ELSE TBLEN @ TI ! 0 OK ! 0 PARSE-COMPLETE ! THEN ;

: SKIP-ESCAPED-STRING-PAYLOAD ( -- )
   TI @ SKI !  0 SKF !
   BEGIN SKI @ TBLEN @ <  SKF @ 0=  and WHILE
      SKI @ TBYTE@ 92 = IF SKI @ 2 + SKI ! ELSE
         SKI @ TBYTE@ 34 = IF -1 SKF ! ELSE SKI @ 1 + SKI ! THEN
      THEN
   REPEAT
   SKF @ IF SKI @ 1 + TI ! ELSE TBLEN @ TI ! 0 OK ! 0 PARSE-COMPLETE ! THEN ;

variable SPAY-ON      \ did the token just judged spend a payload?
variable SPAY-ESC     \ was it the escaped spelling?
SCRATCH{
variable SPAY-B       \ raw payload start, as a byte offset into the scan text
variable SPAY-U       \ raw payload length
}SCRATCH
variable SPAY-S       \ was the token just judged an `s"` literal, plain or escaped?
variable SPAY-ARMED   \ was the token before this one?

\ TI stood on the single delimiter after the opener when the skip started and
\ stands one past the closing quote now, so the payload is what lies strictly
\ between the two. The opener is the folded token in TKF.
: SPAY-RECORD ( n n -- ) {: before:n esc:n :}
   before 1 + SPAY-B !
   TI @ before - 2 - SPAY-U !
   esc SPAY-ESC !
   TKF 0 CHECKER-BYTE@ $73 = SPAY-S !
   -1 SPAY-ON ! ;

\ The decode judges an escaped payload's escapes, and a bad one rejects the
\ definition: the skip that found the closing quote steps over the byte after
\ each backslash unjudged.
: SPAY-BYTES ( -- str )
   SPAY-ESC @ 0= IF SPAY-B @ TADDR  SPAY-U @ >str EXIT THEN
   SPAY-B @ TADDR  SPAY-U @ >str  SDEC  ESCAPE:DECODE 0= IF 0 OK ! THEN
   SDEC swap >str ;

: STRING-PAYLOAD-STEP ( -- )
   TI @ {: before:n :}
   TKF TKFU @ >str ESCAPED-STRING-OPENER? IF
      SKIP-ESCAPED-STRING-PAYLOAD
      \ Decoding here places a bad escape's rejection at the opener.
      SKF @ IF before -1 SPAY-RECORD  SPAY-BYTES drop THEN
      EXIT
   THEN
   TKF TKFU @ >str NORMAL-STRING-OPENER? 0= IF EXIT THEN
   SKIP-STRING-PAYLOAD
   SKF @ IF before 0 SPAY-RECORD THEN ;

variable CPAY-B
variable CPAY-U
variable CPAY-ON

: SKIP-PARSE-LIT-PAYLOAD ( -- )
   BEGIN TI @ TBLEN @ < IF TI @ TBYTE@ 32 <= ELSE 0 0= 0= THEN WHILE
      TI @ 1 + TI !
   REPEAT
   TI @ CPAY-B !  0 CPAY-U !
   TI @ TBLEN @ >= IF 0 OK ! 0 PARSE-COMPLETE ! exit THEN
   BEGIN TI @ TBLEN @ < IF TI @ TBYTE@ 32 > ELSE 0 0= 0= THEN WHILE
      TI @ 1 + TI !
   REPEAT
   TI @ CPAY-B @ - CPAY-U ! ;

: LITERAL-PAYLOAD-STEP ( -- )
   STRING-PAYLOAD-STEP
   TKF TKFU @ >str PARSE-LIT? IF
      SKIP-PARSE-LIT-PAYLOAD
      CPAY-U @ 0 > CPAY-ON !
   THEN ;

: DEAD-CLOSE? {: t:str :}
   t s" else"   STR:= IF RES-TRUE EXIT THEN
   t s" then"   STR:= IF RES-TRUE EXIT THEN
   t s" loop"   STR:= IF RES-TRUE EXIT THEN
   t s" +loop"  STR:= IF RES-TRUE EXIT THEN
   t s" endof"  STR:= IF RES-TRUE EXIT THEN
   t s" endcase" STR:= IF RES-TRUE EXIT THEN
   t s" repeat" STR:= IF RES-TRUE EXIT THEN
   t s" again"  STR:= IF RES-TRUE EXIT THEN
   t s" ;]"     STR:= IF RES-TRUE EXIT THEN
   RES-FALSE ;

: LIVE-TOKEN? {: t:str :}
   PATH-LIVE? IF RES-TRUE EXIT THEN
   t DEAD-CLOSE? ;

EXPORT CHECKER-TAPE:K-UNREACHED

\ A token no path reaches is bound as a call and files K-UNREACHED, which T0
\ rejects.
: DEAD-TOK ( str -- ) {: s:str :}
   s BIND-SOURCE-CALL
   K-UNREACHED 0 0 EVENT! ;

: TOKFOLD ( str -- bool ) {: s:str :}
   s STR:LEN TOKBUF-ENSURE
   0 BEGIN dup s STR:LEN < WHILE
     dup s STR:DATA + c@  dup 64 >  over 91 <  and IF 32 or THEN
     over TKF + c!  1 +
   REPEAT drop
   s STR:LEN TKFU !  RES-TRUE ;
: FAIL-SPAN! ( -- )
   TSTART @ FAILB !
   FAILB @ FAILTU @ + FAILE ! ;
: FAIL-PIN! ( str -- )
   {: s:str :}
   s STR:LEN TOKBUF-ENSURE
   s STR:DATA FAILTK s STR:LEN CCOPY
   s STR:LEN FAILTU !
   TOKIX @ FAILIX !
   CRTGT @ 0=  QDEPTH @ 0=  and PIN-BODY-CALL !
   FAIL-SPAN! ;

: CAP-FAIL ( str -- )
   FAILSET @ 0= IF FAIL-PIN! ELSE drop THEN ;
private

\ Whether the signature token SGBAD names lies in the text at S; an empty one
\ at the text's end, where a signature ended early, does.
: SGBAD-IN? ( str -- bool ) {: s:str :}
   SGBAD-A @ s STR:DATA < IF RES-FALSE EXIT THEN
   SGBAD-A @ SGBAD-U @ + s STR:DATA s STR:LEN + > IF RES-FALSE EXIT THEN
   RES-TRUE ;

\ Whether that token lies in the checked text or in a signature text SGA SGU the source
\ map places; not an interned copy.
: SGBAD-IN-SOURCE? ( -- bool )
   TBASE @ TBLEN @ >str SGBAD-IN? IF RES-TRUE EXIT THEN
   SGA @ SGU @ >str SGBAD-IN? 0= IF RES-FALSE EXIT THEN
   SGBAD-A @ REJECTION:>SOURCE nip 0= IF RES-FALSE EXIT THEN
   SGBAD-A @ SGBAD-U @ + REJECTION:>SOURCE nip ;

: SGBAD-COPY-TOKEN ( -- )
   SGBAD-U @ TOKBUF-ENSURE
   SGBAD-A @ FAILTK SGBAD-U @ CCOPY
   SGBAD-U @ FAILTU ! ;

\ The token's span from TBASE; one no source places is an empty span at the
\ checked text's first byte, since TSTART TI hold none before a clause's walk.
: SGBAD-SPAN! ( -- )
   SGBAD-IN-SOURCE? IF
      SGBAD-A @ TBASE @ - FAILB !
      FAILB @ SGBAD-U @ + FAILE !
   ELSE
      0 FAILB !  0 FAILE !
   THEN ;

\ A definition's signature nested past EFFECT-DEPTH-MAX makes it uncheckable
\ for the reason a parsed effect that deep has.
: SGBAD-FAIL! ( -- )
   SGBAD @ 0= IF exit THEN
   FAILSET @ IF exit THEN
   SGBAD-COPY-TOKEN
   SGBAD-SPAN!
   0 FAILIX !
   SGBAD-DEPTH? IF
      MD-EFFECT-DEPTH MDIAG!  UNCK-RAISE  RF-REASON REJECTION !
   ELSE RF-SIG REJECTION ! THEN
   -1 FAILSET ! ;

\ The registration TRUST-DECL and TRUST-RAW share; it answers the row's outcome.
: TRUST-USIG-SYM! ( str str n -- n )
   {: ns:str ss:str sym:n :}
   ns STR:DATA CHECKER-REC-A !  ns STR:LEN CHECKER-REC-U !
   \ A nonzero SYM keys the row and the name is only rejected when malformed:
   \ a does> after a rejected definition passes it empty; interning that dies 89.
   sym 0= IF ns ns CHECKER-RECORD-NAME-AT drop ELSE
      ns CHECKER-QUALIFIED? drop
      CHECKER-QBAD-TOK @ IF ns ns CHECKER-RECORD-NAME-AT drop THEN
      sym CHECKER-REC-SYM !
   THEN
   ss  ns RES-TRUE USIG-ADD-AS ;

: TRUST-USIG! ( str str -- n )
   0 TRUST-USIG-SYM! ;

\ Record the effect a DEFINER declared for the word it is publishing, and
\ answer the row's outcome.
\ The engine's publish tail runs before the record is findable (absent from
\ `search-wl` at its own tail, present one statement later), so a definer-facing
\ registration must never consult the dictionary.
\ A trusted definer's clause is taken here by stepping the latch the clause
\ armed: `TRUSTED: D ( … ) create … does> ( … ) ;` runs CHECK-DOES! at its `;`,
\ but a trusted definition has no body check to step the latch past state 1.
\ The step is unconditional: a latch in any other state dies here.
\ Source cannot call it: a row registered here asks nothing, so it would record
\ any effect for a name in the open section's wordlist.
: TRUST-DECL-ROW ( str str -- n )
   {: ns:str ss:str :}
   WRITE-WINDOW-CK                       \ before the does> latch steps
   DOES-EFF-STEP
   0 DL-NEW !
   ns ss TRUST-USIG!
   {: row:n :}
   DL-TAKE
   \ A quiet row comes only from the verifier's pre-pass, whose quiet types
   \ QUIET-TYPE-REPORT reports; the run declares the row again.
   row CHECKER-ROW:QUIET = IF row EXIT THEN
   \ A kept row's stated facts join its control word.
   PD-FACTS @
   \ The parser filled both input rows. An unchecked body may throw after
   \ replacing a scoped input on either stack; its scan does not prove intact
   \ cells for a later catch.
   PD-IN @ SCOPED-TYPE? PR-IN @ SCOPED-TYPE? or IF CTL-THROW or THEN {: extra:n :}
   extra 0 <>  row CHECKER-ROW:KEPT =  and IF
      ns CHECKER-RECORD-SYM? {: sym:n :}
      sym sym CTL-FLAGS-SYM extra or 0 0 NORET-ADD-SYM
   THEN
   CHECKER-REC-SYM @ CK-CLOSE!                  \ published after this, as a checked one is
   row ;

: TRUST-DECL-REJECTED? ( str str -- bool )
   TRUST-DECL-ROW CHECKER-ROW:REJECTED = ;

\ EFFECT-OFF's registrar, which only a defer's declaration reaches, so its
\ outputs may end in fact words.
: TRUST-DECL ( str str -- )
   RES-TRUE SIG-STATES-FACTS !
   [: TRUST-DECL-ROW ;] [: RES-FALSE SIG-STATES-FACTS ! ;] finally drop ;
' TRUST-DECL CHECKER-REG:DECLARATIONS CHECKER-OWNER-ABI:EFFECT-OFF + xt!
' TRUST-DECL-REJECTED? CHECKER-REG:DECLARATIONS CHECKER-OWNER-ABI:DECL-ROW-OFF + xt!

: CHECKER-DEFER ( str -- ) {: s:str :}
   s CTOR-EXTEND?-XT IF s CTOR-EXTEND-REJECT THEN
   s CHECKER-RECORD-NAME DFER-ADD
   \ Any word may be installed, so a call may throw and keeps no input intact.
   CHECKER-REC-SYM @ {: sym:n :}
   sym sym CTL-FLAGS-SYM CTL-THROW or 0 0 NORET-ADD-SYM ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-DEFER
' CHECKER-DEFER DECLARATIONS DEFER-OFF + xt!
;package
package CHECK
private

\ The symbol of the effect the last created record links, 0 when it links none.
\ A created record starts unlinked.
: LASTC-LINK-SYM ( -- n )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> CHK-CAND @ 0 <> or IF 0 EXIT THEN
   data-base LASTC-CELL + 0 ptr-field @ {: rec:^ :}
   rec NULL-PTR = IF 0 EXIT THEN
   rec REC>INDEX {: ord:n :}
   ord 0 < ord RECORD-LINK-CAP @ >= or IF 0 EXIT THEN
   ord RECORD-LINK-CELL RLINK.EFFECT cells + @ {: effect:n :}
   effect 0= IF 0 EXIT THEN
   effect 1- E-PTR ER.SYM @ ;

\ A created word's row, registered in raw-definer mode, the only path that
\ publishes a created word: every type variable is TVK-RAW, so the cell read
\ back cannot bind a nominal family.
: TRUST-RAW {: ns:str ss:str :}
   \ A does> patch publishes under the symbol LASTC's record links, if any.
   LASTC-LINK-SYM {: linked:n :}
   RES-TRUE SIG-RAW-DEFINER!
   0 DL-NEW !
   \ Off on every exit, not restored: raw registration never nests, and a
   \ latched mode would seal later ordinary signatures.
   ns ss linked [: TRUST-USIG-SYM! drop ;] [: RES-FALSE SIG-RAW-DEFINER! ;] finally
   DL-NEW @ {: effect:n :}
   DL-TAKE
   linked 0= IF ns CHECKER-RECORD-SYM? ELSE linked THEN {: sym:n :}
   \ A created word takes no CTL-INHERITED fact: those come from the hook's walk
   \ of an interpret-mode `create`, read as a call to it.
   sym CTL-FLAGS-SYM {: flags:n :}
   flags CTL-INHERITED and 0 <> IF
      sym flags CTL-INHERITED invert and sym CTL-MASKS-SYM NORET-ADD-SYM
   THEN
   effect sym NORET-NEWEST data-base LASTC-CELL +
      0 ptr-field @ RECORD-CREATED-XT ;
' TRUST-RAW CHECKER-REG:DECLARATIONS CHECKER-OWNER-ABI:RAW-OFF + xt!


\ Pre-trust defer drain: `trust-decl` and `checker-defer` are both defined here,
\ the earliest point, so the pending table is replayed through `trust-decl`, a
\ definer's registration. DRAIN-PRETRUST is a baked engine
\ primitive. It is called by bare token, not looked up: this prefix declares
\ pre-trust defers of its own, so an engine without it cannot load either way
\ (E-UNDEFINED, exit 70), and a lookup would cost a trusted execute-of-plain-n
\ boundary.
DRAIN-PRETRUST

: REJECT-UNSAFE ( -- )
   FAILSET @ 0= IF -1 UNSAFE ! THEN
   0 OK !  -1 FAILSET ! ;

\ Whether the raw token is a live local's declared spelling; a differently-cased
\ spelling is not this local.
variable RTL-I                        \ retired-token local scan index
: LOC-NAME? ( str -- bool ) {: s:str :}
   0 RTL-I !
   BEGIN RTL-I @ #LOC @ < WHILE
      s  RTL-I @ LOC-NAME$  STR:=
         IF RES-TRUE EXIT THEN
      RTL-I @ 1 + RTL-I !
   REPEAT RES-FALSE ;

\ Locals shadow retirement as they shadow every other resolution: the
\ checker resolves a local before any dictionary lookup.
: RETIRED-GLOBAL? ( str -- bool ) {: s:str :}
   s RETIRED-TOK? 0= IF RES-FALSE EXIT THEN
   s LOC-NAME? IF RES-FALSE EXIT THEN
   s BIND-TOK
   TOK-SYM @ dup 0= IF drop RES-TRUE EXIT THEN
   s CHECKER-GLOBAL-SYM? = ;

\ A retired token is E-UNDEFINED, as the interpreter names it, not E-UNSAFE: its
\ caller moves to the owning package's API.
: REJECT-RETIRED ( -- )
   -1 RETIRED !  -1 UNDEFERR !  RF-UNDEF CREJECT!  0 OK !  -1 FAILSET ! ;

\ CAP-FAIL pinned this token if it is the first failure; MDIAG! must precede
\ FAILSET (it latches only while the pin is open).
: REJECT-DIVBAR ( -- )
   MD-DIVBAR MDIAG!
   0 OK !  -1 FAILSET ! ;

\ An IMMEDIATE word executes at compile time, so a checked body that names one
\ contributes an empty runtime step while the checker would apply its declared
\ effect: a wrong certificate. A signature-carrying live-dictionary immediate in
\ a checked body is therefore rejected.

SCRATCH{
variable IMMERR
}SCRATCH

\ --- source words made immediate.
\ The verifier runs no definition, so `immediate` after one appends its symbol
\ here and `undefine` an end; a symbol's newest entry decides; frames rewind it.
16 constant SIMM-CAP-INIT
create SIMM-SYMS-BOOT SIMM-CAP-INIT cells allot
create SIMM-ONS-BOOT SIMM-CAP-INIT cells allot
PERSISTED-PTR-VARIABLE SIMM-SYMS-P   PERSISTED-PTR-VARIABLE SIMM-ONS-P
variable SIMM-CAP-V   variable SIMM-N
SIMM-SYMS-BOOT SIMM-SYMS-P !   SIMM-ONS-BOOT SIMM-ONS-P !   SIMM-CAP-INIT SIMM-CAP-V !
0 SIMM-N !
: SIMM-SYMS ( -- ^n ) SIMM-SYMS-P @ ;
: SIMM-ONS ( -- ^n ) SIMM-ONS-P @ ;

: SIMM-GROW ( n -- ) {: need:n :}
   need SIMM-CAP-V @ 2 * max {: nc:n :}
   SIMM-CAP-V @ cells {: ob:n :}   nc cells {: nb:n :}
   SIMM-SYMS-P ob nb GROW   SIMM-ONS-P ob nb GROW
   nc SIMM-CAP-V ! ;

: SIMM-ENSURE ( n -- ) {: need:n :}
   need SIMM-CAP-V @ < IF exit THEN
   need 1 + SIMM-GROW ;
SIMM-SYMS-P SIMM-CAP-V CELL SIMM-N STORE+
SIMM-ONS-P SIMM-CAP-V CELL TABLE+

: SIMM-REWIND ( n -- )
   {: n:n :}
   SIMM-SYMS n SIMM-N @ ARENA-CELLS-ZERO
   SIMM-ONS n SIMM-N @ ARENA-CELLS-ZERO
   n SIMM-N ! ;

: SOURCE-IMM? ( n -- bool ) {: sym:n :}
   sym 0= IF RES-FALSE EXIT THEN
   SIMM-N @ BEGIN dup 0 > WHILE
      1 -
      dup cells SIMM-SYMS + @ sym = IF
         cells SIMM-ONS + @ 0 <> IF RES-TRUE ELSE RES-FALSE THEN EXIT
      THEN
   REPEAT drop RES-FALSE ;

: SIMM-APPEND ( n n -- ) {: sym:n on:n :}
   SIMM-N @ SIMM-ENSURE
   sym SIMM-N @ cells SIMM-SYMS + !
   on SIMM-N @ cells SIMM-ONS + !
   SIMM-N @ 1 + SIMM-N ! ;

\ The verifier's `immediate`, after the definition of SYM, 0 for none.
: CHECKER-IMMEDIATE ( n -- ) {: sym:n :}
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE = IF EXIT THEN
   sym SOURCE-IMM? sym 0= or IF EXIT THEN
   sym -1 SIMM-APPEND ;

EXPORT CHECKER-OVERLAY:RETIRE

: CHECKER-UNDEFINE ( str -- ) {: s:str :}
   s CHECKER-UNDEFINE-GUARD
   s CHECKER-RECORD-NAME drop
   CHECKER-REC-SYM @ {: sym:n :}
   sym UNDEFINE
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE = IF EXIT THEN
   s RETIRE
   sym SOURCE-IMM? IF sym 0 SIMM-APPEND THEN ;

\ S spells the word SYM names.
: TOK-SYM-IMM? ( str n -- bool ) {: s:str sym:n :}
   s tok-imm? 0 <> IF RES-TRUE EXIT THEN
   sym SOURCE-IMM? ;

public
-1 constant IMM-NONE
-2 constant IMM-EFFECT
-3 constant IMM-WRITES
-4 constant IMM-UNREAD
-6 constant IMM-ROOTS
private

\ The tokens immediate S (SYM) reads: its kept `parses:` count, else 0 when the walk saw no fact
\ but CTL-OPAQUE; else why a body rejects it, a negative IMM- answer.
: IMM-READS ( str n -- n ) {: s:str sym:n :}
   s sym TOK-SYM-IMM? 0= IF IMM-NONE EXIT THEN
   s EFFECT-QUERY 0= IF IMM-EFFECT EXIT THEN
   EFFECT-DIN-N 0 <>  EFFECT-DOUT-N 0 <>  or IF IMM-EFFECT EXIT THEN
   sym CTL-FLAGS-SYM CTL-INHERITED and {: facts:n :}
   facts CTL-PARSES CTL-OPAQUE or CTL-ROOTS or invert and 0 <> IF IMM-WRITES EXIT THEN
   facts CTL-ROOTS and 0 <> IF IMM-ROOTS EXIT THEN
   facts 0= IF 0 EXIT THEN
   sym PROW-FIND {: cnt:n t:str kept:bool :}
   kept  t STR:LEN 0=  and IF cnt EXIT THEN
   facts CTL-PARSES and 0 <> IF IMM-UNREAD EXIT THEN
   0 ;

: NAME-IMM-READS ( str -- n )
   dup CHECKER-FIND-ACTIVE-SYM IMM-READS ;

;package
package CHECKER-PREFLIGHT

PTR-VARIABLE TARGET-A
variable TARGET-U
PTR-VARIABLE BODY-A
variable BODY-U
variable VERDICT
variable ACTIVE

: TARGET-A@ ( -- ^u8 )
   TARGET-A @ ;

: TARGET-A! ( ^u8 -- )
   TARGET-A ! ;

: BODY-A@ ( -- ^u8 )
   BODY-A @ ;

: BODY-A! ( ^u8 -- )
   BODY-A ! ;

EXPORT CHECK:BIND-REC
EXPORT CHECK:CHECKER-FIND-ACTIVE-SYM
EXPORT CHECK:CHECKER-FIND-USIG-SYM
EXPORT CHECK:CK-REC-WID
EXPORT CHECK:IMM-READS
EXPORT CHECK:TBLEN
EXPORT CHECK:TBYTE@
EXPORT CHECK:TI
EXPORT CHECK:TOK-SYM-IMM?
: TAIL-WS? ( -- bool )
   TI @ BEGIN dup TBLEN @ < WHILE
      dup TBYTE@ 32 > IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT
   drop RES-TRUE ;

: FORCED? ( str -- bool ) {: s:str :}
   ACTIVE @ 0= IF RES-FALSE EXIT THEN
   TAIL-WS? 0= IF RES-FALSE EXIT THEN
   s TARGET-A@ TARGET-U @ >str STR:=CI ;

;package
package CHECK

: OPERANDS-SKIP ( n -- ) {: cnt:n :}
   0 BEGIN dup cnt < WHILE
      SKIP-PARSE-LIT-PAYLOAD
      1 +
   REPEAT drop ;

\ OPERANDS-SPENT is -1 while checking an engine-reconstructed definition buffer:
\ the engine already executed each immediate, so its payload is absent and the
\ scan must not skip. Only the CANDIDATE scans see raw source with the payload
\ present, and they bracket the flag to 0.
variable OPERANDS-SPENT
-1 OPERANDS-SPENT !

;package
package CHECKER-PREFLIGHT
EXPORT CHECK:DICT-CELL@

: BODY-TOK? ( str -- bool ) {: s:str :}
   s FORCED? IF RES-TRUE EXIT THEN
   s CHECKER-FIND-ACTIVE-SYM  BIND-REC @  {: sym:n rec:^ :}
   sym CHECKER-FIND-USIG-SYM 0= IF
      rec NULL-PTR = IF RES-FALSE EXIT THEN
      rec CK-REC-WID WL:PRIMITIVES <> IF RES-FALSE EXIT THEN
      rec CK-REC-FLAGS-SLOT DICT-CELL@ DNAME-IMM and 0 <> EXIT
   THEN
   s sym IMM-READS 0 >= IF RES-FALSE EXIT THEN
   s sym TOK-SYM-IMM? ;

;package
package CHECK

: REJECT-IMMEDIATE ( -- )
   -1 IMMERR !  RF-IMM CREJECT!  0 OK !  -1 FAILSET ! ;

\ ---- completion: the spellings that bind at a position -------------------------
PTR-VARIABLE VS-P   variable VS-CAP   variable VS-N   variable VS-I   \ slots: entry+1
PTR-VARIABLE VE-P   variable VE-CAP                   \ entries: byte offset, length
PTR-VARIABLE VB-P   variable VB-CAP   variable VB-N   \ their bytes: cells, bytes
PTR-VARIABLE VQ-P   variable VQ-CAP                   \ a qualified spelling: cells
2 constant VE-ROW
64 constant VS-CAP0
variable VIS-KIND
PTR-VARIABLE VIS-A   variable VIS-U                    \ the prefix, whole
variable VIS-QUAL                                      \ the prefix is PKG:tail
PTR-VARIABLE VIS-PA  variable VIS-PU                   \ its PKG, or PKG: less the colon; 0 bytes for none
PTR-VARIABLE VIS-OA  variable VIS-OU                   \ the open package; 0 bytes for none
defer VIS-VISIT ( str n n n -- )

: VB-AT ( n -- ^u8 ) VB-P @ swap + ;
: VQ-AT ( n -- ^u8 ) VQ-P @ swap + ;
: VS-CELL ( n -- ^n ) cells VS-P @ swap + ;

: VS-HASH ( str -- n )
   {: s:str :}
   0  s STR:LEN 0 ?do 31 *  s STR:DATA i + c@ STR:ASCII-LOWER + loop ;

: VS-ENTRY$ ( n -- str )
   {: e:n :}
   VE-P e VE-ROW NAV-CELL {: p:^ :}
   p @ VB-AT  p CELL + @ >str ;

\ The slot S folds to: the one holding it, or the empty one it would take.
: VS-SLOT ( str -- n )
   {: s:str :}
   s VS-HASH VS-CAP @ 1 - and VS-I !
   BEGIN VS-I @ VS-CELL @ 0 <> WHILE
      s  VS-I @ VS-CELL @ 1 - VS-ENTRY$  STR:=CI IF VS-I @ EXIT THEN
      VS-I @ 1 + VS-CAP @ 1 - and VS-I !
   REPEAT
   VS-I @ ;

\ N is a power of two.
: VS-MAP ( n -- )
   {: n:n :}
   NULL-PTR VS-P !  0 VS-CAP !
   VS-P VS-CAP n 1 ARENA-ROWS-ENSURE
   VS-CAP @ 0 ?do 0 i VS-CELL ! loop ;

: VS-GROW ( -- )
   VS-P @ VS-CAP @ {: old:^ oldcap:n :}
   oldcap 2 * VS-MAP
   VS-N @ 0 ?do  i 1 +  i VS-ENTRY$ VS-SLOT VS-CELL !  loop
   old oldcap cells ARENA-UNMAP ;

\ Put S in the set; true when it was not there.
: VS-ADD? ( str -- bool )
   {: s:str :}
   VS-N @ 1 + 2 * VS-CAP @ > IF VS-GROW THEN
   s VS-SLOT {: i:n :}
   i VS-CELL @ 0 <> IF RES-FALSE EXIT THEN
   VE-P VE-CAP VS-N @ 1 + VE-ROW ARENA-ROWS-ENSURE
   VB-P VB-CAP VB-N @ s STR:LEN + CELL + 1 - CELL / 1 ARENA-ROWS-ENSURE
   s STR:DATA  VB-N @ VB-AT  s STR:LEN >span ARENA-COPY
   VE-P VS-N @ VE-ROW NAV-CELL {: p:^ :}
   VB-N @ p !  s STR:LEN p CELL + !
   VB-N @ s STR:LEN + VB-N !
   VS-N @ 1 + i VS-CELL !
   VS-N @ 1 + VS-N !
   RES-TRUE ;

: VS-RELEASE ( -- )
   VS-P VS-CAP 1 ARENA-ROWS-RELEASE  0 VS-N !
   VE-P VE-CAP VE-ROW ARENA-ROWS-RELEASE
   VB-P VB-CAP 1 ARENA-ROWS-RELEASE  0 VB-N !
   VQ-P VQ-CAP 1 ARENA-ROWS-RELEASE ;

: VIS-PREFIX? ( str -- bool )
   {: s:str :}
   s STR:LEN VIS-U @ < IF RES-FALSE EXIT THEN
   s STR:DATA VIS-U @ >str  VIS-A @ VIS-U @ >str STR:=CI ;

\ Some PKG:tail starts with the prefix, folded: PKG starts with it, or it
\ starts with PKG and a colon.
: VIS-PKG? ( str -- bool )
   {: qs:str :}
   VIS-U @ qs STR:LEN <= IF qs STR:DATA VIS-U @ >str  VIS-A @ VIS-U @ >str STR:=CI EXIT THEN
   VIS-A @ qs STR:LEN + c@ 58 <> IF RES-FALSE EXIT THEN
   qs VIS-A @ qs STR:LEN >str STR:=CI ;

: VIS-QPREFIX? ( str str -- bool )
   {: qs:str s:str :}
   qs VIS-PKG? 0= IF RES-FALSE EXIT THEN
   VIS-U @ qs STR:LEN - 1 - {: ru:n :}
   ru 0 <= IF RES-TRUE EXIT THEN
   s STR:LEN ru < IF RES-FALSE EXIT THEN
   s STR:DATA ru >str  VIS-A @ qs STR:LEN + 1 +  ru >str STR:=CI ;

\ The dictionary record a walk's selection of SYM binds: the one the engine's
\ lookup found under live authority (WALK-REC), else the symbol's own.
: VIS-WALK-REC ( n -- ^n )
   {: sym:n :}
   WALK-REC @ IF BIND-REC @ EXIT THEN
   sym VIS-SYM-REC ;

\ The engine word a top-level find reaches when the walk selected no record:
\ PKG's public record of PKG:TAIL, else the global record of the tail or bare name.
: VIS-ENGINE-REC ( str -- ^n )
   {: s:str :}
   s CHECKER-QUALIFIED? 0= IF s BOOT:GLOBAL-WL CHECKER-RESOLVE:WL-PROBE EXIT THEN
   TOP-PUBLIC-REC {: rec:^ :}
   rec NULL-PTR <> IF rec EXIT THEN
   CHECKER-QTAIL$ BOOT:GLOBAL-WL CHECKER-RESOLVE:WL-PROBE ;

\ The selections, each with the symbol, its newest visible record+1 and the
\ dictionary record it binds, then whether the top-level walk rejected the name.
: VIS-TOP-PICK ( str -- n n ^n bool bool )
   {: s:str :}
   s WALK {: sym:n why:n :}
   why 0 <> IF 0 0 NULL-PTR RES-FALSE RES-TRUE EXIT THEN
   CHECKER-QBAD-TOK @ 0 <> IF 0 0 NULL-PTR RES-FALSE RES-FALSE EXIT THEN
   s sym TOP-BOUND-SYM nip {: s2:n ok:bool :}
   ok 0= IF 0 0 NULL-PTR RES-FALSE RES-FALSE EXIT THEN
   s2 0 <> IF
      s2  s2 USIG-NEWEST-VISIBLE  s2 VIS-WALK-REC  RES-TRUE RES-FALSE EXIT
   THEN
   WALK-REC @ IF 0 0 BIND-REC @ RES-TRUE RES-FALSE EXIT THEN
   s VIS-ENGINE-REC {: rec:^ :}
   rec NULL-PTR = IF 0 0 NULL-PTR RES-FALSE RES-FALSE EXIT THEN
   0 0 rec RES-TRUE RES-FALSE ;

: VIS-BODY-PICK ( str -- n n ^n bool bool )
   {: s:str :}
   s WALK {: sym:n why:n :}
   why 0 <>  sym 0=  WALK-REC @ 0=  and  or IF
      0 0 NULL-PTR RES-FALSE RES-FALSE EXIT
   THEN
   sym  sym 0= IF 0 ELSE sym USIG-NEWEST-VISIBLE THEN  sym VIS-WALK-REC
   RES-TRUE RES-FALSE ;

\ Select S with every walk output put back after, and control and liveness when CONTROLS.
\ A name the top-level walk rejected is not found, its control word BINDING-REJECTED alone.
: VIS-PICK ( str n bool -- n n ^n n bool )
   {: s:str kind:n controls:bool :}
   BIND-REC @ {: s-br:^ :}
   BIND-PEND-IX @ BIND-PEND-OFF @ BIND-SEEDED @ {: s-bpi:n s-bpo:n s-bs:n :}
   CK-USED-MASK @ {: s-um:n :}
   USH-PKG-A @ USH-PKG-U @ {: s-ha:n s-hn:n :}
   CHECKER-QBAD-TOK @ {: s-qb:n :}
   CHECKER-QA @ CHECKER-QU @ CHECKER-TA @ CHECKER-TU @ {: s-qa:^ s-qu:n s-ta:^ s-tu:n :}
   USING-UNBOUND @ WALK-REC @ WALK-USED @ {: s-ub:n s-wr:n s-wu:n :}
   HIDX-H @ HIDX-I @ HIDX-CUR @ USX-BP @ USX-BN @ {: s-hh:n s-hi:n s-hc:n s-xp:n s-xn:n :}
   PRM-FIRST @ PE-I @ NORET-CTL @ NORET-FMEND @ NRX-POS @
   {: s-pf:n s-pe:n s-nc:n s-nf:n s-np:n :}
   kind CHECKER-OWNER-ABI:VISIBLE-TOP = IF s VIS-TOP-PICK ELSE s VIS-BODY-PICK THEN
   {: sym:n rec1:n drec:^ ok:bool rejected:bool :}
   controls IF
      sym 0= IF drec NULL-PTR <> ELSE
         sym SYM-VISIBLE 0 <>
         rec1 0= IF RES-TRUE ELSE rec1 1 - E-PTR ER.ACTIVE @ EFF-DELETED <> THEN and
      THEN
      ok and
   ELSE RES-TRUE THEN {: live:bool :}
   controls live and IF
      sym TOP-CONTROL {: flags:n deferred:bool :}
      flags deferred IF CHECKER-OWNER-ABI:BINDING-DEFER or THEN
   ELSE 0 THEN {: ctl:n :}
   s-br BIND-REC !  s-bpi BIND-PEND-IX !  s-bpo BIND-PEND-OFF !  s-bs BIND-SEEDED !
   s-um CK-USED-MASK !
   s-ha USH-PKG-A !  s-hn USH-PKG-U !
   s-qb CHECKER-QBAD-TOK !
   s-qa CHECKER-QA !  s-qu CHECKER-QU !  s-ta CHECKER-TA !  s-tu CHECKER-TU !
   s-ub USING-UNBOUND !  s-wr WALK-REC !  s-wu WALK-USED !
   s-hh HIDX-H !  s-hi HIDX-I !  s-hc HIDX-CUR !  s-xp USX-BP !  s-xn USX-BN !
   s-pf PRM-FIRST !  s-pe PE-I !  s-nc NORET-CTL !  s-nf NORET-FMEND !  s-np NRX-POS !
   rejected IF
      0 0 NULL-PTR CHECKER-OWNER-ABI:BINDING-REJECTED RES-FALSE EXIT
   THEN
   controls live 0= and IF 0 0 NULL-PTR 0 RES-FALSE EXIT THEN
   sym rec1 drec ctl ok ;

\ The same top-level selection used by CHECKER-TOP-SYM, with the symbol,
\ its visible effect record's offset + 1 (0 for a primitive or an axiom),
\ and its control word. A rejection, missing binding, invisible symbol or
\ tombstone answers three zeroes.
: TOP-BINDING-REC ( str -- n n n ^n )
   {: s:str :}
   s CHECKER-OWNER-ABI:VISIBLE-TOP RES-TRUE VIS-PICK
   {: sym:n eff1:n drec:^ ctl:n found:bool :}
   found IF sym eff1 ctl drec ELSE 0 0 0 NULL-PTR THEN ;

: TOP-BINDING ( str -- n n n ) TOP-BINDING-REC drop ;

\ The source pre-pass's binding query: it reports and marks nothing, and keeps the
\ control word of a name the walk rejected, which TOP-BINDING answers as 0.
: CHECKER-VERIFY-TOP-BINDING ( str -- n n n )
   {: s:str :}
   s CHECKER-OWNER-ABI:VISIBLE-TOP RES-TRUE VIS-PICK
   {: sym:n eff1:n drec:^ ctl:n found:bool :}
   found IF sym eff1 ctl ELSE 0 0 ctl THEN ;

\ Locals answer here: an unqualified body token, inside a quotation too, where
\ a token that spells a live local is that local.
: VIS-LOCALS? ( -- bool )
   VIS-KIND @ CHECKER-OWNER-ABI:VISIBLE-BODY =  VIS-QUAL @ 0 = and ;

: VIS-LOCAL= ( str n -- bool )
   {: s:str ix:n :}
   s  ix LOC-NAME$  STR:= ;

\ A live local below IX is spelled S exactly: that spelling is the local's.
: VIS-HELD? ( str n -- bool )
   {: s:str ix:n :}
   VIS-LOCALS? 0= IF RES-FALSE EXIT THEN
   ix 0 ?do s i VIS-LOCAL= IF RES-TRUE UNLOOP EXIT THEN loop
   RES-FALSE ;

\ PKG:NAME, in VQ. Neither PKG nor NAME lies in VQ, so its growth moves
\ neither.
: VIS-QSPELL ( str str -- str )
   {: qs:str s:str :}
   qs STR:LEN 1 + s STR:LEN + {: len:n :}
   VQ-P VQ-CAP len CELL + 1 - CELL / 1 ARENA-ROWS-ENSURE
   qs STR:DATA  0 VQ-AT  qs STR:LEN >span ARENA-COPY
   58  qs STR:LEN VQ-AT  c!
   s STR:DATA  qs STR:LEN 1 + VQ-AT  s STR:LEN >span ARENA-COPY
   0 VQ-AT len >str ;

\ The qualifier a candidate behind PKG is spelled with: the prefix's own as
\ typed, else the spelling of the namespace record PKG names, a part's own
\ name after `<top>:`, else PKG as its source holds it.
: VIS-QUALIFIER ( str -- str )
   {: qs:str :}
   VIS-PU @ 0 <> IF VIS-PA @ VIS-PU @ >str EXIT THEN
   qs HEAD-ROW {: row:^ :}
   row NULL-PTR = IF qs EXIT THEN
   row CK-REC-NAME$ {: r:str :}
   r STR:DATA r STR:LEN qs STR:LEN - + qs STR:LEN >str ;

\ A selection's name and its declaration's location, from the selection alone;
\ 0 0 0 where it has no location.
: VIS-NAME ( n n ^n -- str n n n )
   {: sym:n rec1:n drec:^ :}
   rec1 DL-ROW-OF {: i:n named:bool :}
   named IF
      i DL-NAME$ sym SYM-NAME$ DECL-TAIL IF i DL-AT drop EXIT THEN drop
   THEN
   drec NULL-PTR <> IF drec CK-REC-NAME$ 0 0 0 EXIT THEN
   sym SYM-SPELLING$ 0 0 0 ;

\ The spelling a selection is offered as, and its location: its name, behind
\ the candidate's qualifier PKG when it has one (0 bytes for none).
: VIS-SPELL ( str n n ^n -- str n n n )
   {: qs:str sym:n rec1:n drec:^ :}
   sym rec1 drec VIS-NAME {: t:str v:n s:n e:n :}
   qs STR:LEN 0= IF t v s e EXIT THEN
   qs VIS-QUALIFIER t VIS-QSPELL  v s e ;

\ Offer the candidate generated as NAME behind PKG (0 bytes for a bare one)
\ when its whole spelling is new to the set and it binds, as its selection
\ spells and locates it, unless a local holds that exact spelling.
: VIS-OFFER ( str str -- )
   {: q:str t:str :}
   q STR:LEN 0= IF t ELSE q t VIS-QSPELL THEN {: f:str :}
   f VS-ADD? 0= IF EXIT THEN
   f VIS-KIND @ RES-FALSE VIS-PICK swap drop {: sym:n rec1:n drec:^ ok:bool :}
   ok 0= IF EXIT THEN
   q sym rec1 drec VIS-SPELL {: ss:str v:n s:n e:n :}
   ss #LOC @ VIS-HELD? IF EXIT THEN
   ss v s e VIS-VISIT ;

: VIS-QWORD ( str str -- )
   {: qs:str s:str :}
   qs STR:LEN 0= IF EXIT THEN
   qs s VIS-QPREFIX? 0= IF EXIT THEN
   qs s VIS-OFFER ;

: VIS-WORD ( str -- )
   {: s:str :}
   VIS-QUAL @ IF VIS-PA @ VIS-PU @ >str s VIS-QWORD EXIT THEN
   s VIS-PREFIX? IF NULL-PTR 0 >str s VIS-OFFER THEN
   VIS-OA @ VIS-OU @ >str s VIS-QWORD ;

: VIS-SYMS ( -- )
   SYM-N @ 1 ?do
      i SYM-NAME$ VIS-WORD
   loop ;

\ The qualifier PKG's words are spelled behind here: a top-level package's name,
\ B for part A:B where B names that part, else 0 bytes (no qualifier names it).
: VIS-PKG-QUAL ( str -- str )
   {: s:str :}
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 0= IF s EXIT THEN
   s STR:DATA ci + 1 + s STR:LEN ci - 1 - >str {: b:str :}
   s BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE {: part:^ :}
   part NULL-PTR <>  b HEAD-ROW part =  and IF b EXIT THEN
   s STR:DATA 0 >str ;

: VIS-PSYMS ( -- )
   SYM-N @ 1 ?do
      i SYM-ROW SYM.VIS @ SYM-PUBLIC = IF i SYM-PKG$ VIS-PKG-QUAL i SYM-NAME$ VIS-QWORD THEN
   loop ;

: VIS-WL ( str n -- )
   {: qs:str wid:n :}
   ndict@ 0 ?do
      i REC-AT {: rec:^ :}
      rec CK-REC-WID wid = IF
         rec CK-REC-NAME$ {: t:str :}
         t STR:LEN 0 <> IF qs t VIS-QWORD THEN
      THEN
   loop ;

\ A namespace record's first cell is its public wordlist, 0 for none.
: VIS-PACKAGE ( ^n -- )
   {: rec:^ :}
   rec @ {: wid:n :}
   rec CK-REC-NAME$ VIS-PKG-QUAL {: t:str :}
   wid 0=  t STR:LEN 0=  or IF EXIT THEN
   t VIS-PKG? 0= IF EXIT THEN
   t wid VIS-WL ;

: VIS-PACKAGES ( -- )
   ndict@ 0 ?do
      i REC-AT {: rec:^ :}
      rec CK-REC-WID BOOT:NAMESPACE-WL = IF rec VIS-PACKAGE THEN
   loop ;

: VIS-LOCAL ( n -- )
   {: ix:n :}
   ix LOC-NAME$ {: t:str :}
   t VIS-PREFIX? 0= IF EXIT THEN
   t ix VIS-HELD? IF EXIT THEN
   t 0 0 0 VIS-VISIT ;

: VIS-LOCALS ( -- )
   VIS-LOCALS? 0= IF EXIT THEN
   #LOC @ 0 ?do i VIS-LOCAL loop ;

\ Every dictionary record's name, so the engine words the store holds nothing
\ for are asked too. The selection, not this record, spells what is offered.
: VIS-RECS ( -- )
   ndict@ 0 ?do
      i REC-AT CK-REC-NAME$ {: t:str :}
      t STR:LEN 0 <> IF t VIS-WORD THEN
   loop ;

: VIS-RUN ( -- )
   VS-CAP0 VS-MAP
   VIS-LOCALS
   VIS-RECS
   VIS-SYMS
   VIS-QUAL @ IF EXIT THEN
   VIS-PACKAGES
   VIS-PSYMS ;

\ The prefix's own qualifier as typed: the PKG of PKG:tail (VIS-QUAL) or of
\ PKG:, the edge colon the split leaves an ordinary name; 0 bytes for any other
\ prefix.
: VIS-SPLIT ( str -- )
   {: s:str :}
   0 VIS-QUAL !  s STR:DATA VIS-PA !  0 VIS-PU !
   s CHECKER-QUALIFIED? IF -1 VIS-QUAL !  s STR:LEN CHECKER-TU @ - 1 - VIS-PU ! EXIT THEN
   CHECKER-QBAD-TOK @ IF EXIT THEN
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 1 =  ci s STR:LEN 1 - = and  s STR:LEN 1 > and IF s STR:LEN 1 - VIS-PU ! THEN ;

\ The qualifier the open package's words are spelled behind, 0 bytes when none
\ is open or the engine's package record names no package context.
: VIS-OPEN-PKG ( -- )
   AUTHORITY {: p:str mode:n ok:bool :}
   p STR:DATA VIS-OA !  0 VIS-OU !
   ok 0=  mode CHECKER-PACKAGE-NONE =  or IF EXIT THEN
   p VIS-PKG-QUAL dup STR:LEN VIS-OU ! STR:DATA VIS-OA ! ;

\ Enumerate for KIND under PREFIX to the visitor already set.
: VIS-ENUM ( str n -- )
   {: s:str kind:n :}
   CHECKER-QBAD-TOK @ {: s-qb:n :}
   CHECKER-QA @ CHECKER-QU @ CHECKER-TA @ CHECKER-TU @ {: s-qa:^ s-qu:n s-ta:^ s-tu:n :}
   s STR:DATA VIS-A !  s STR:LEN VIS-U !  kind VIS-KIND !
   s VIS-SPLIT
   VIS-OPEN-PKG
   -1 VIS-OPEN !
   [: VIS-RUN ;] catch {: rc:n :}
   0 VIS-OPEN !
   VS-RELEASE
   s-qb CHECKER-QBAD-TOK !
   s-qa CHECKER-QA !  s-qu CHECKER-QU !  s-ta CHECKER-TA !  s-tu CHECKER-TU !
   rc 0 <> IF rc throw THEN ;

;package
package CHECKER-RESOLVE
EXPORT CHECK:CUR-OWNED
EXPORT CHECK:CURSOR-BUSY
EXPORT CHECK:VIS-OPEN
EXPORT CHECK:VIS-VISIT
EXPORT CHECK:VIS-ENUM
\ The owner slot: the spellings that bind under PREFIX at a position of KIND
\ (CHECKER-OWNER-ABI:VISIBLE-*), each to VISIT once with its location.
: EACH-VISIBLE ( str n [ str n n n -- ] -- )
   CUR-OWNED @ 0 <>  VIS-OPEN @ 0 <> or  IF
      s" CHECKER-RESOLVE:EACH-VISIBLE" CURSOR-BUSY
   THEN
   is VIS-VISIT
   VIS-ENUM ;
;package
package CHECK

\ The check reached the cursor: keep what binds there for the owner's exit.
: CUR-FIRE ( str n -- )
   -1 CUR-DONE !
   ['] CUR-PEND is VIS-VISIT
   VIS-ENUM ;

\ The owning check has not reached the cursor, and no visitor runs.
: CUR-LIVE? ( -- bool )
   CUR-OWNED @ 0 <>  CUR-DONE @ 0 = and  VIS-OPEN @ 0 = and ;

SCRATCH{
PTR-VARIABLE IS-TA
variable IS-TU
}SCRATCH

\ ---- the token a keyword swallows -------------------------------------------
\ `is NAME` and `['] W` read their target with IS-NEXT-TOKEN, which walks TI
\ past it, so the scan loop's once-per-turn tape notify never sees it. The tape
\ holds every token this reader consumed in consumption order, and the native
\ elaborator binds the name from it, so the target's row is written straight
\ after the keyword's from the offset and length recorded here. A string
\ literal's payload is reported the same way: only the judgement knows what it
\ spent.
variable IS-TOFF                     \ where the token IS-NEXT-TOKEN last read starts
variable IS-PEND                     \ a swallowed token is waiting to be reported
variable IS-PEND-OFF                 \ its offset in the scanned text
variable IS-PEND-U                   \ and its length

: IS-PEND-ARM ( -- )
   IS-TOFF @ IS-PEND-OFF !
   IS-TU @ IS-PEND-U !
   -1 IS-PEND ! ;

\ IS-TA holds a token-start pointer, so its cell is declared storage and the
\ emitted token span keeps its ^u8 role.
: IS-TA@ ( -- ^u8 )
   IS-TA @ ;

: IS-TA! ( ^u8 -- )
   IS-TA ! ;

: IS-WS? ( n -- bool )
   32 <= ;

: IS-SKIP-WS ( -- )
   BEGIN TI @ TBLEN @ < WHILE
      TI @ TBYTE@ IS-WS? 0= IF exit THEN
      TI @ 1 + TI !
   REPEAT ;

: IS-NEXT-TOKEN ( -- str bool )
   IS-SKIP-WS
   TI @ TBLEN @ >= IF TBASE@ 0 >str RES-FALSE EXIT THEN
   TI @ IS-TOFF !
   TI @ TADDR IS-TA!
   0 IS-TU !
   BEGIN TI @ TBLEN @ < WHILE
      TI @ TBYTE@ IS-WS? IF
         IS-TA@ IS-TU @ >str RES-TRUE EXIT
      THEN
      IS-TU @ 1 + IS-TU !
      TI @ 1 + TI !
   REPEAT
   IS-TA@ IS-TU @ >str RES-TRUE ;

: IS-FAIL ( -- )
   0 OK !
   -1 FAILSET ! ;

\ The operand IS-NEXT-TOKEN read takes the pin.
: TARGET-PIN! ( -- )
   IS-TA@ IS-TU @ >str FAIL-PIN!  0 PIN-BODY-CALL !
   IS-TOFF @ FAILB !
   FAILB @ FAILTU @ + FAILE ! ;

\ A rejected tick or `is` and a left tick name the target, moving the pin off the
\ `[']` or `is` DO-TOK1 set.
: TICK-PIN ( -- )
   FAILSET @ 0 <> IF EXIT THEN
   TARGET-PIN! ;

: IS-TARGET-FAIL ( n -- ) {: sym:n :}
   sym 0= IF MD-IS-UNKNOWN ELSE MD-IS-NOT-DEFER THEN MDIAG!
   TICK-PIN  IS-FAIL ;

: IS-APPLY ( n -- )
   {: q:n :}
   q NO-SCOPE? 0= IF
      QUOT-HIT @ IF MD-LOCAL-ESCAPE ELSE MD-SCOPE-STORE THEN MDIAG! IS-FAIL EXIT
   THEN
   q QCON-BEGIN
   FRESH MK-ROW {: rest :}   q rest MK-PUSH {: want:n :}
   want SUNI-IN   \ the callable meets the defer's effect as a call's argument does
   OK @ IF QCON-OK? 0= IF MD-CALLABLE-NARROW MDIAG! IS-FAIL THEN THEN
   rest DCUR ! ;


\ The named operand IS-NEXT-TOKEN read, after the gap from GAP: a tick or `is`
\ target at the cursor fires the named kind with the bytes before it.
: CUR-NAMED ( n -- )
   {: gap:n :}
   CUR-LIVE? 0= IF EXIT THEN
   CUR-AT @ gap < IF -1 CUR-DONE ! EXIT THEN
   CUR-AT @  IS-TOFF @ IS-TU @ +  > IF EXIT THEN
   IS-TA@  CUR-AT @ IS-TOFF @ - 0 max >str  CHECKER-OWNER-ABI:VISIBLE-NAMED CUR-FIRE ;

\ No operand before the text's end: a cursor in that last gap fires it empty.
: CUR-NAMED-END ( n -- )
   {: gap:n :}
   CUR-LIVE? 0= IF EXIT THEN
   CUR-AT @ gap < IF -1 CUR-DONE ! EXIT THEN
   TBASE@ 0 >str CHECKER-OWNER-ABI:VISIBLE-NAMED CUR-FIRE ;

: IS-TARGET-TOK? ( -- bool )
   TI @ {: gap:n :}
   IS-NEXT-TOKEN 0= IF drop gap CUR-NAMED-END 0 PARSE-COMPLETE ! RES-FALSE EXIT THEN
   gap CUR-NAMED
   TOKFOLD drop
   IS-PEND-ARM
   RES-TRUE ;

\ The symbol the swallowed target names: its fold resolves, and the token as
\ written names a rejection, so a raised shadow locates in the file.
: IS-TARGET-SYM ( -- n )
   IS-TOFF @ IS-TU @ POSTPONED-REC {: prec:^ :}
   prec NULL-PTR <> IF
      prec FACTS-READ-XT  prec BIND-REC !  0 BIND-PEND-IX !  -1 WALK-REC !
      prec REC-HOME-SYM EXIT
   THEN
   TKF TKFU @ >str IS-TA@ IS-TU @ >str CHECKER-BIND-WHY {: sym:n why:n :}
   why 0= IF
      sym IS-TA@ IS-TU @ >str NAV-USE  sym IS-TA@ IS-TU @ >str BIND-REC @ USE-CHECK
   THEN
   sym 0= CHECKER-PREFIX-ACTIVE @ and IF
      IS-TOFF @ TSTART @ PREFIX-MISS-AT
   THEN
   sym ;

EXPORT CHECKER-TAPE:K-IS

: IS-TOK ( -- )
   IS-TARGET-TOK? 0= IF K-IS -1 0 EVENT!  MD-IS-MISSING MDIAG!  IS-FAIL EXIT THEN
   IS-TARGET-SYM {: sym:n :}
   K-IS  BIND-REC @ REC>INDEX  0 EVENT!
   sym 0=  IS-TA@ IS-TU @ >str UNSEEN-COVERS?  and IF TICK-PIN  UNSEEN-RAISE  EXIT THEN
   sym DFER-FIND-SYM 0= IF sym IS-TARGET-FAIL EXIT THEN
   TKF TKFU @ >str CHECKER-FIND-ACTIVE-SIG
   FEP-HIT? 0= IF IS-FAIL EXIT THEN
   \ The defer's term states the defer's facts, which a stored callable must not exceed.
   FEP @ EFF-QUOT {: q:n :}
   sym CTL-WORD-SYM CTL-STATABLE and CTL-THROW or q Q-FACTS!
   q IS-APPLY ;

\ A tick retains the target effect through calls, locals and typed storage.
: BTICK-CAND? ( str -- bool )
   s" [']" STR:= ;

: BTICK-PUSH ( n -- )
   DCUR @ MK-PUSH DCUR ! ;

\ `['] W` pushes a term with W's facts and W's throw
\ edge, and its cell no CP-NORET: with one `['] WDEAD catch` would certify code `hb` cannot compile.
: BTICK-EDGE ( n n -- n ) {: q:n sym:n :}
   sym CTL-WORD-SYM {: ctl:n :}
   ctl CTL-INHERITED and
   ctl XFER-FLAGS CTL-THROW and or  q Q-FACTS!
   ctl XFER-FLAGS CTL-THROW and 0= IF q EXIT THEN
   q
   \ a mask bit counts from the top of W's declared input row, the term's din
   ctl XFER-DMASK XMASK  ctl XFER-RMASK XMASK  QX!
   q ;

\ The walk bound a primitive's record (WL:PRIMITIVES) to no symbol: no row lets
\ this source call it. A does> clause's record also binds to none and stays
\ tickable.
: HIDDEN-REC? ( n -- bool ) {: sym:n :}
   sym 0 <>  WALK-REC @ 0=  or IF RES-FALSE EXIT THEN
   BIND-REC @ CK-REC-WID WL:PRIMITIVES = ;

\ A CHECKED TICK USES ITS CALLEE'S CALL AUTHORITY: an ABI-only row cannot
\ authorize the quotation any more than a direct call. Inside the owner its
\ private row binds and CALL-AUTHORITY admits the tick. Outside, a bound ABI
\ row rejects E-CAP-TRUSTED, an EXPORT alias included, and a hidden record
\ E-UNDEFINED.
: OWNED-TICK-REJECTED? ( n -- bool ) {: sym:n :}
   FEP-HIT? IF
      sym CALL-AUTHORITY CALL-REJECTED = IF
         FAILSET @ 0= IF TICK-PIN  -1 CAPREQ ! THEN
         0 OK !  -1 FAILSET !
         RES-TRUE EXIT
      THEN
      RES-FALSE EXIT
   THEN
   sym HIDDEN-REC? 0= IF RES-FALSE EXIT THEN
   TICK-PIN
   TKF TKFU @ >str CALL-UNDEFINED drop
   PE-N BTICK-PUSH
   RES-TRUE ;


\ Files the rejection a tick of SYM meets, true when it files one; when it
\ files none, FEP holds SYM's user signature, if it has one.
: TICK-REJECTED? ( n -- bool ) {: sym:n :}
   sym SCOPE-AUTH-SYM? IF
      TICK-PIN  MD-SCOPED-TICK MDIAG!  0 OK ! -1 FAILSET ! RES-TRUE EXIT
   THEN
   sym PRIM-TRUSTED-SYM? IF
      TORDER-ACTIVE @ TORDER-GATE = TORDER-ACTIVE @ TORDER-PARENT-GATE = or
      IF RF-CAP CREJECT! THEN
      TORDER-ACTIVE @ TORDER-UNKNOWN =
      TORDER-ACTIVE @ TORDER-PARENT-UNKNOWN = or
      RCOMPILE @ 0= and CREJECT @ 0= and IF
         TARGET-PIN!  -1 TORDER-UNCERTAIN !  -1 TORDER-SCAN-UNKNOWN !
      THEN
      FAILSET @ 0= IF TICK-PIN  -1 CAPREQ ! THEN
      0 OK !  -1 FAILSET !  RES-TRUE EXIT
   THEN
   FEP-CLEAR
   sym CHECKER-FIND-USIG-SYM drop
   sym OWNED-TICK-REJECTED? ;

EXPORT CHECKER-TAPE:K-TICK
EXPORT CHECKER-EFFECT-AUTHORITY:RECOVERY-USED!

: BTICK-TOK ( -- )
   IS-TARGET-TOK? 0= IF IS-FAIL EXIT THEN
   -1 CRTGT !                              \ the load's tick rejects its target while compiling
   IS-TARGET-SYM  WALK-REC @  {: sym:n rec:n :}
   sym DECLARATION-SYM? IF TICK-PIN REJECT-UNSAFE EXIT THEN
   K-TICK  BIND-REC @ REC>INDEX  0 EVENT!
   TKF TKFU @ >str BODY-KEYWORD? IF TKF TKFU @ >str REJECT-UNDEFINED EXIT THEN
   sym TICK-REJECTED? IF EXIT THEN
   \ A mover's token may be executed, so the body may move the root as a call does.
   sym CTL-FLAGS-SYM CTL-ROOTS and INHSET @ or INHSET !
   FEP-HIT? IF
      FEP @ ER.ACTIVE @ EFF-RECOVERY = IF
         FEP @ RECOVERY-ROW? 0= IF -1 CAPREQ ! 0 OK ! -1 FAILSET ! EXIT THEN
         RES-TRUE RECOVERY-USED!
      THEN
      FEP @ TICK-QUOT FEP @ USIG-SYM@ BTICK-EDGE BTICK-PUSH
      TICK-PIN  sym FEP @ LEFT-TYPES
   ELSE
      sym 0=  rec 0=  and IF TKF TKFU @ >str REJECT-UNDEFINED THEN
      OPAQUE-XT BTICK-PUSH
   THEN ;


\ --- layout stack-op typing -------------------
\ The stack words that move a layout value as one unit, by folded spelling; a
\ token is one only when it binds the engine's own word (TOK-CORE-OP?).
: LAYOUT-XPORT-TOK? ( str -- bool ) {: s:str :}
   s s" dup"   STR:= IF RES-TRUE EXIT THEN
   s s" drop"  STR:= IF RES-TRUE EXIT THEN
   s s" swap"  STR:= IF RES-TRUE EXIT THEN
   s s" over"  STR:= IF RES-TRUE EXIT THEN
   s s" nip"   STR:= IF RES-TRUE EXIT THEN
   s s" tuck"  STR:= IF RES-TRUE EXIT THEN
   s s" rot"   STR:= IF RES-TRUE EXIT THEN
   s s" -rot"  STR:= IF RES-TRUE EXIT THEN
   s s" 2dup"  STR:= IF RES-TRUE EXIT THEN
   s s" 2drop" STR:= IF RES-TRUE EXIT THEN
   s s" 2swap" STR:= IF RES-TRUE EXIT THEN
   s s" 2over" STR:= IF RES-TRUE EXIT THEN
   s s" >r"    STR:= IF RES-TRUE EXIT THEN
   s s" r>"    STR:= IF RES-TRUE EXIT THEN
   s s" r@"    STR:= IF RES-TRUE EXIT THEN
   s s" 2>r"   STR:= IF RES-TRUE EXIT THEN
   s s" 2r>"   STR:= IF RES-TRUE EXIT THEN
   s s" 2r@"   STR:= ;

\ --- construct form: `construct family variant` is a reserved checker token
\ protocol, not a word lookup. DO-TOK1 captures both operands before locals,
\ control dispatch and dictionary lookup, and resolves them through the
\ registry xts: the family in the ACTIVE package only, the variant within that
\ family. Stage engines without the registry keep the 0 hooks and fail closed.
: CONSTRUCT-BEGIN ( -- )
   EV-OPERAND
   1 CONM ! ;   \ enter family-token mode

EXPORT CHECKER-TAPE:K-CONSTRUCT

\ The token a construction fails to resolve, its family or its variant, files
\ the construction with no tag.
: CONSTRUCT-NONE ( -- )
   K-CONSTRUCT -1 0 EVENT! ;

\ --- record-at consumes `^F` and a cell count and answers `^F`,
\ preserving the family, so nothing is retyped and bounds stay the caller's.
\ A WIDE INSTANTIATION IS REJECTED: `F:AT` bakes the family's committed width,
\ which describes the layout only while every type argument is one cell.
: RECORD-AT-REJECT ( -- )
   MD-RECORD-AT-WIDE MDIAG!  TKF TKFU @ >str CAP-FAIL  0 OK ! ;
: RECORD-AT-EXACT? ( n -- bool ) {: famterm:n :}   \ declared layout == instantiated layout
   famterm TFAM-INST-WIDTH-XT  famterm PARAM>FAM TFAM-WIDTH@*  = ;
: RECORD-AT-STEP ( n -- )
   {: famterm:n :}
   famterm RECORD-AT-EXACT? 0= IF RECORD-AT-REJECT EXIT THEN
   FRESH MK-ROW {: base:n :}
   famterm MK-PTR base MK-PUSH  CC-N MK-CON swap MK-PUSH {: din:n :}   \ base, ^family<args>, count (an integer: a pointer is no stride)
   famterm MK-PTR base MK-PUSH {: dout:n :}                            \ base, ^family<args>
   din dout RECORDED-STEP ;
: RECORD-AT-STEP? ( -- bool )
   DCUR @ R-RES {: r0:n :}                                \ top = cell count
   r0 TAG S-PUSH <> IF RES-FALSE EXIT THEN
   r0 P>REST R-RES {: r1:n :}                             \ below = ^family<args>
   r1 TAG S-PUSH <> IF RES-FALSE EXIT THEN
   r1 P>TYPE T-RES {: pt:n :}
   pt TAG T-PTR <> IF RES-FALSE EXIT THEN
   pt PTR>INNER T-RES {: famterm:n :}
   famterm LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN        \ ordinary pointee: the plain row answers
   famterm RECORD-AT-STEP RES-TRUE ;

\ The steps that type an engine word by what it does, in their one order. Each
\ is asked only when the token binds that word (TOK-INTRINSIC, TOK-CORE-OP?);
\ any other binding of the spelling goes on to DO-TOK and is judged by its own
\ recorded effect.
: SPELLED-STEP? ( str -- bool ) {: s:str :}
   s TOK-INTRINSIC {: id:n :}
   s BIND-SOURCE-CALL
   LAYOUT-XPORT @ IF s WF-XPORT-RECORD THEN   \ width facts from the pre-op row
   id INTRINSIC-HIDE-ROW = IF HIDROW-STEP? EXIT THEN   \ depth/.s fail closed over a wide or open-width value
   s XPORT-STEP? IF RES-TRUE EXIT THEN
   s s TOK-CORE-OP? RS-TOK? IF RES-TRUE EXIT THEN
   id INTRINSIC-RECORD-AT = IF RECORD-AT-STEP? EXIT THEN
   RES-FALSE ;

\ The first token names the definition. Inside a verifier scope the text replays
\ recorded source, so the name's own record bounds what the body binds; on the
\ live load path, and for a candidate probe anywhere, the name claims nothing
\ and the body binds against the whole store.
: NAME-TOK ( -- )
   TKF NMB TKFU @ CCOPY  NMB NMA !  TKFU @ NMU !  TSTART @ NMOFF !  0 TOK0 !
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <>  CHK-PROBE @ 0=  and IF
      NMA @ NMU @ >str OWN-RECORD
   ELSE 0 THEN
   BIND-HORIZON ! ;

: REJECTION-TAKE ( n -- )
   dup REJECTION !  CAPTURE-CLEAR
   USING-KIND? IF USING-SAVE THEN ;

: LEFT-OFF? ( -- bool ) UNSEEN @ 0 <>  UNFIT @ 0=  and ;   \ an effect too deep to record is never left to the run

\ A body left to the run keeps its pin. Else the first token the load cannot compile takes it from
\ every failure before, else the first name a used public rejects (CUSING), else the first failure.
: REJECTION-STEP ( str -- )
   {: s:str :}
   LEFT-OFF? IF EXIT THEN
   CREJECT @ 0 <>  RCOMPILE @ 0=  and IF
      CRTGT @ IF TARGET-PIN! ELSE s FAIL-PIN! THEN
      CREJECT @ REJECTION-TAKE  -1 RCOMPILE !  EXIT
   THEN
   CUSING @ 0 <>  RCOMPILE @ 0=  and  REJECTION @ USING-KIND? 0=  and IF
      s FAIL-PIN!  CUSING @ REJECTION-TAKE  EXIT
   THEN
   \ Past a token left to the run a failed check names no rejection; the checks at ; do.
   FAILSET @ 0 <>  REJECTION @ 0=  and  UNSEEN @ 0=  and IF REJECTION-OF REJECTION ! THEN ;

: CF-OPEN? ( -- bool )
   LMODE @ 0 <>  #CFC @ 0 <>  or  CONM @ 0 <>  or  CHECKER-MATCH-MODE @ 0 <>  or ;

\ The span of closer CS: one past the body's end, or the given closer's own bytes.
: CLOSER-SPAN ( str -- n n )
   {: cs:str :}
   TBASE @ REJECTION:CLOSES? IF
      REJECTION:CLOSER$ dup STR:LEN swap STR:DATA TBASE @ -  tuck +  EXIT
   THEN
   TBLEN @  dup cs STR:LEN + ;

\ Pins the closer CS at its span.
: CLOSER-PIN! ( str -- )
   {: cs:str :}
   TBASE @ REJECTION:CLOSES? IF REJECTION:CLOSER$ ELSE cs THEN FAIL-PIN!
   cs CLOSER-SPAN  FAILE !  FAILB ! ;

\ Leaves the body to the run at closer CS for WHY, naming the call NS; the
\ current token's span stays.
: CLOSER-LEFT! ( str str n -- )
   {: cs:str ns:str why:n :}
   FAILB @ FAILE @ {: b:n e:n :}
   cs CLOSER-SPAN  FAILE !  FAILB !
   ns why LEFT-NAMED!
   b FAILB !  e FAILE ! ;

\ Rejects a structure open at closer CS, or at the given closer, as the load's
\ compiler does, unless a compile rejection or a token left to the run holds the pin.
: CLOSER-REJECT ( str -- )
   {: cs:str :}
   CF-OPEN? 0=  RCOMPILE @ 0 <>  or  LEFT-OFF? or IF EXIT THEN
   TBASE @ REJECTION:CLOSES? IF REJECTION:CLOSER$ STR:LEN ELSE cs STR:LEN THEN 0= IF EXIT THEN
   CONM @ 0 <> IF MD-CON-TRUNC ELSE
      CHECKER-MATCH-MODE @ 0 <>  MF-DEPTH @ 0 <>  or IF MD-TRUNC ELSE MD-CF-OPEN THEN
   THEN {: why:n :}
   why MDIAG !  RF-REASON REJECTION-TAKE  -1 RCOMPILE !
   cs CLOSER-PIN!
   why CF-FAIL ;

\ Rejects a does> head, closed by CS, that walked no straight-line `create`
\ or definer call, unless an earlier rejection holds the pin.
: DOES-UNMADE-REJECT ( str -- )
   {: cs:str :}
   WRAPMADE @ 0 <>  OK @ 0=  or  FAILSET @ 0 <>  or IF EXIT THEN
   cs CLOSER-PIN!
   MD-DOES-UNMADE CF-FAIL ;

\ A failed unjudged token no step settled drops its steps' width facts and
\ splices its declared ABI effect; an unsafe token has no effect to splice.
: UNJ-SETTLE ( bool -- ) {: unsafe:bool :}
   UNJ-SPLICED @ 0 <> IF EXIT THEN
   unsafe IF UNJ-LOST EXIT THEN
   TOK-ABI-EFF @ {: h:^ :}
   h NULL-PTR = IF UNJ-LOST EXIT THEN
   h E-HASR@ 0 <> IF UNJ-LOST EXIT THEN
   h E-INST-RESET
   h E-DIN@ E-INST {: din:n :}
   h E-DOUT@ E-INST {: dout:n :}
   UNJ-WF0 @ WF-TOKEN-CUT
   UNJ-PD @ UNJ-PR @  din dout UNJ-PD @ SPLICE-SHAPE  dout swap  UNJ-SPLICE ;

\ A body's `[char] x` compiles the literal x by its primitive row, never by a
\ word of that spelling, and swallows its operand.
: CHAR-LIT-TOK ( str -- )
   PE-SYM-OF PRIM-FIRST-SYM E-PTR EFF-APPLY
   LITERAL-PAYLOAD-STEP ;

: PKG-LIT-COPY-C ( ^u8 n -- ) {: a:^ i:n :}
   a i + c@ CHECKER-FOLD-C PKG-LIT-NAME i + c! ;

: PKG-LIT-NAME$ ( -- str )
   PKG-LIT-NAME PKG-LIT-U @ >str ;

\ A body's `[package]` compiles the open package's name by its primitive row:
\ the name of the record the engine's package cell holds, which a definition
\ published into another namespace (`: Q:Y`) does not change.
: PKG-LIT-TOK ( str -- )
   PE-SYM-OF PRIM-FIRST-SYM E-PTR EFF-APPLY
   PKG-LIVE-XT 0= IF CHECKER-PKG-CONTEXT-REJECT THEN {: t:str :}
   PKG-LIT-P PKG-LIT-CAP  t STR:LEN CELL / 1 +  1 ARENA-ROWS-ENSURE
   0 BEGIN dup t STR:LEN < WHILE
      t STR:DATA over PKG-LIT-COPY-C
      1 +
   REPEAT drop
   t STR:LEN PKG-LIT-U !  -1 PPAY-ON ! ;

\ One token of a `[type]` span read at depth d: the depth after it, then 0 to
\ read on, 1 when the spelling is done, 2 when the text ended or a `;` or
\ `;]` came first, which is left unread.
: TYPE-SPAN-TOK ( n -- n n ) {: d:n :}
   TI @ {: back:n :}
   IS-NEXT-TOKEN {: t:str got:bool :}
   got 0= IF 0 PARSE-COMPLETE !  d 2 EXIT THEN
   t TYPE-SPAN-END? IF back TI !  d 2 EXIT THEN
   d t CHECKER-TYPE-SPAN-STEP IF 1 ELSE 0 THEN ;

\ The span after `[type]` as the offsets of its first byte and of the byte
\ after it, and whether it holds a whole spelling.
: TYPE-LIT-SPAN ( -- n n bool )
   IS-SKIP-WS  TI @ {: start:n :}
   0 BEGIN TYPE-SPAN-TOK dup 0= WHILE drop REPEAT nip
   {: code:n :}
   start TI @ code 1 = ;

\ Whether t is open only in type variables that are not scopes, and its first
\ as spelled.
: REGION-OPEN?* ( n n -- n bool ) {: q:n t:n :}
   t T-RES {: x:n :}
   x ISVAR IF
      x PAY TVK@ TVK-SCOPE = IF q RES-FALSE EXIT THEN
      q 0= IF x ELSE q THEN RES-TRUE EXIT
   THEN
   x TAG T-STALE = IF q x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF q x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      q 0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG rot swap TWALK-DEEPER RECURSE TWALK-SHALLOWER
         0= IF nip RES-FALSE EXIT THEN
         swap 1 +
      REPEAT drop RES-TRUE EXIT
   THEN
   q  0 x RES-TRUE TYPE-VAR?* 0= ;

\ The first variable of t, a type of closed width open only in type variables
\ that are not scopes, and whether t is one.
: REGION-OPEN ( n -- n bool ) {: t:n :}
   t T-RES T-UNSTALE {: x:n :}
   x ISVAR IF 0 RES-FALSE EXIT THEN
   x LAYOUT-PARAM? IF
      TWALK-RESET x LAYOUT-WIDTH-OPEN? IF 0 RES-FALSE EXIT THEN
   THEN
   TWALK-RESET 0 x REGION-OPEN?* 0= IF drop 0 RES-FALSE EXIT THEN
   dup 0 <> ;

\ Whether every type variable in t but variable id q stands beneath a pointer.
: BY-VALUE-OK?* ( n n -- bool ) {: q:n t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         q over P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         0= IF drop RES-FALSE EXIT THEN
         P>REST R-RES
      REPEAT drop RES-TRUE EXIT
   THEN
   ISROW IF RES-TRUE EXIT THEN
   t T-RES {: x:n :}
   x ISVAR IF x PAY q = EXIT THEN
   x TAG T-PTR = IF RES-TRUE EXIT THEN
   x TAG T-STALE = IF q x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      q x Q>DIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      q x Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      q x Q>RIN TWALK-DEEPER RECURSE TWALK-SHALLOWER 0= IF RES-FALSE EXIT THEN
      q x Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG q swap TWALK-DEEPER RECURSE TWALK-SHALLOWER
         0= IF drop RES-FALSE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-TRUE ;

\ The members at and below row node, and one more than the index of the first,
\ deepest, whose variables other than id q are not all beneath a pointer, else 0.
: MEMBERS-BAD ( n n -- n n ) {: q:n node:n :}
   node R-RES {: r:n :}
   r TAG S-PUSH <> IF 0 0 EXIT THEN
   q r P>REST RECURSE {: below:n bad:n :}
   bad 0 <> IF below 1 + bad EXIT THEN
   TWALK-RESET q r P>TYPE BY-VALUE-OK?* IF below 1 + 0 ELSE below 1 + dup THEN ;

\ A record open in q lives in q's memory: one more than the index of its first
\ by-value member naming another variable, -1 for such a non-layout t, else 0.
: TYPE-LIT-MEMBER ( n n -- n ) {: q:n t:n :}
   t T-RES T-UNSTALE {: x:n :}
   x LAYOUT-PARAM? 0= IF
      TWALK-RESET q PAY x BY-VALUE-OK?* IF 0 ELSE -1 THEN EXIT
   THEN
   q PAY x TFAM-MEMBERS-XT MEMBERS-BAD nip ;

\ Whether t spells a quotation outside a family's members.
: QUOT-SPELLED?* ( n -- bool ) {: t:n :}
   t T-RES {: x:n :}
   x TAG T-QUOT = IF RES-TRUE EXIT THEN
   x TAG T-STALE = IF x STALE>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PTR = IF x PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-PARAM = IF
      0 BEGIN dup x PARAM>ARGC < WHILE
         x over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;

\ Why storage holds no t that parsed, member being TYPE-LIT-MEMBER's answer:
\ the first of scope, quotation, open width, linear value and member that holds.
: TYPE-LIT-WHY ( n n -- n ) {: t:n member:n :}
   t SCOPED-TYPE? IF MD-TYPE-SCOPE EXIT THEN
   TWALK-RESET t QUOT-SPELLED?* IF MD-TYPE-QUOT EXIT THEN
   t T-RES T-UNSTALE {: x:n :}
   x ISVAR IF MD-TYPE-WIDTH EXIT THEN
   x LAYOUT-PARAM? IF
      TWALK-RESET x LAYOUT-WIDTH-OPEN? IF MD-TYPE-WIDTH EXIT THEN
   THEN
   LBI-LINEAR @ IF MD-TYPE-LINEAR EXIT THEN
   x LAYOUT-PARAM? IF
      x LAYOUT-MEM-WHY dup MD-LINEAR-MEMORY =  swap MD-MEMORY-ARG = or
      IF MD-TYPE-LINEAR EXIT THEN
   THEN
   member 0 <> IF MD-TYPE-MEMBER EXIT THEN
   MD-TYPE-FORM ;

\ The span's bytes, q (0: closed), TYPE-LIT-MEMBER's answer, why storage holds
\ no such type (0: it does), and whether only a name the run defines fails it.
: TYPE-LIT-INFO ( str -- n n n n bool ) {: s:str :}
   SGBAD @ SGBAD-A @ SGBAD-U @ SGBAD-KIND @ {: sg:n sga:^ sgu:n sgk:n :}
   SGBAD-AR-DECL @ SGBAD-AR-GOT @ {: ard:n arg:n :}
   SGBAD-EXP-A @ SGBAD-EXP-U @ SGBAD-USED @ SGBAD-LOCAL @
   {: sgea:^ sgeu:n sgused:n sgloc:n :}
   SIG-UNRES @ SIG-UNRES-A @ SIG-UNRES-U @ {: un:n una:^ unu:n :}
   SGBAD-CLEAR SIG-UNRES-CLEAR
   0 LBI-SCHEME !  0 LBI-XT !  0 LBI-WIDTH !  0 LBI-EFFECT !
   0 LBI-LINEAR !
   s TYPE-SPAN-READ swap T-RES {: one:bool t:n :}
   t LBI-T !  one 0= LBI-BAD !
   SGBAD @ 0= one and {: parsed:bool :}
   parsed IF t TYPE-CLOSED? ELSE RES-FALSE THEN {: closed:bool :}
   parsed closed 0= and IF t REGION-OPEN ELSE 0 RES-FALSE THEN {: q:n open:bool :}
   open IF q t TYPE-LIT-MEMBER ELSE 0 THEN {: member:n :}
   \ Storage holds the type, so its open variables hold no linear value.
   open IF TWALK-RESET t NLINEAR-SPREAD* THEN
   parsed IF ARENA-TERM-INFO ELSE 0 RES-FALSE THEN {: bytes:n stored:bool :}
   STORAGE-UNRESOLVED? {: unres:bool :}
   sg SGBAD !  sga SGBAD-A !  sgu SGBAD-U !  sgk SGBAD-KIND !
   ard SGBAD-AR-DECL !  arg SGBAD-AR-GOT !
   sgea SGBAD-EXP-A !  sgeu SGBAD-EXP-U !  sgused SGBAD-USED !  sgloc SGBAD-LOCAL !
   un 0 <> unres 0= or IF
      un SIG-UNRES !  una SIG-UNRES-A !  unu SIG-UNRES-U !
   THEN
   stored  closed  open member 0= and  or  and IF 0
   ELSE parsed IF t member TYPE-LIT-WHY ELSE MD-TYPE-FORM THEN THEN {: why:n :}
   bytes q member why unres ;

: TYPE-LIT-WIDTH ( n -- n ) {: t:n :}
   PARAM-SCR-N @ {: base:n :}
   t PARAM-SCR+
   base s" width" WIDTH-FAM @ MK-PARAM ;

: TYPE-LIT-WIDTH-IN ( n n -- n ) {: t:n q:n :}
   PARAM-SCR-N @ {: base:n :}
   q PARAM-SCR+  t PARAM-SCR+
   base s" width-in" WIDTH-IN-FAM @ MK-PARAM ;

: TYPE-LIT-DIGITS! ( n -- )
   ERROR-TEXT:DIGITS$ {: t:str :}
   t STR:DATA TYPE-LIT-DIGITS t STR:LEN CCOPY  t STR:LEN TYPE-LIT-U ! ;

\ Pins the load's rejection on the span, or its `[type]` when empty, unless an
\ earlier rejection or a token left to the run holds it; t is 0 for no type.
: TYPE-LIT-FAIL ( n n n n n -- ) {: s:n e:n why:n t:n member:n :}
   RCOMPILE @ 0=  CREJECT @ 0= and  LEFT-OFF? 0= and IF
      why MDIAG !  t MDIAG-CELL !  member MDIAG-CELL-VAR !
      RF-REASON REJECTION-TAKE  -1 RCOMPILE !
      e s > IF
         s TADDR e s - >str FAIL-PIN!  s FAILB !  FAILB @ FAILTU @ + FAILE !
      ELSE
         TOK-SPELL-A @ TOK-SPELL-U @ >str FAIL-PIN!
      THEN
   THEN
   0 OK !  -1 FAILSET ! ;

\ A span left to the run leaves the definition to it, pinned on the name no
\ later token moves, and pushes a width of a fresh type no later token
\ rejects.
: TYPE-LIT-DEFER ( -- )
   SIG-UNRES-A @ SIG-UNRES-U @ >str FAIL-PIN!
   SIG-UNRES-A @ TBASE@ - FAILB !  FAILB @ SIG-UNRES-U @ + FAILE !
   -1 FAILSET !
   FRESH MK-VAR TYPE-LIT-WIDTH STEP-TYPE-OUT ;

\ A body's `[type] T` compiles the bytes T takes in storage as a number typed
\ width<T>, or width-in<q,T> for T open in type variables, q the first.
: TYPE-LIT-TOK ( -- )
   TYPE-LIT-SPAN {: s:n e:n whole:bool :}
   whole IF s TADDR e s - >str TYPE-LIT-INFO ELSE 0 0 0 MD-TYPE-FORM RES-FALSE THEN
   {: bytes:n q:n member:n why:n unres:bool :}
   unres IF TYPE-LIT-DEFER EXIT THEN
   why 0 <> IF s e why  whole IF LBI-T @ ELSE 0 THEN  member TYPE-LIT-FAIL EXIT THEN
   bytes K-INT swap 0 EVENT!
   q 0 <> IF LBI-T @ q TYPE-LIT-WIDTH-IN ELSE LBI-T @ TYPE-LIT-WIDTH THEN
   STEP-TYPE-OUT
   bytes TYPE-LIT-DIGITS!  -1 TPAY-ON ! ;

\ ---- postpone W ----------------------------------------------------------------
\ `postpone W` compiles `['] W compile,`, or a call of W when W is immediate:
\ the keyword files the tick, or nothing, and W's token files the call as K-CALL.
variable POST-ON      \ did the token just judged compile a postpone?
variable POST-KIND    \ the keyword's event kind and a0, while POST-ON
variable POST-A0

\ Binds the token to the record and its symbol, so BIND-TOK looks nothing up.
: CALL-PRESET ( ^n n -- ) {: run:^ sym:n :}
   -1 TOK-DONE !  sym TOK-SYM !  0 TOK-CTL !  0 TOK-DEAD !
   run TOK-REC !  0 TOK-PEND-IX !  0 TOK-PEND-OFF !  0 TOK-SEEDED !
   -1 TOK-LIVE-REC ! ;

: POSTPONE-UNDEFINED ( -- )
   TICK-PIN  TKF TKFU @ >str REJECT-UNDEFINED  IS-FAIL ;

\ W's record, the pending one when W is the definition being compiled, and W's
\ symbol.
: POSTPONE-TARGET ( -- ^n n )
   IS-TARGET-SYM {: sym:n :}
   BIND-REC @ {: rec:^ :}
   rec NULL-PTR <> IF rec sym EXIT THEN
   BIND-PEND-IX @ 0 = IF NULL-PTR sym EXIT THEN
   BIND-PEND-IX @ REC-AT sym ;

: POSTPONE-IMM? ( ^n -- bool ) {: rec:^ :}
   rec CK-REC-FLAGS-SLOT DICT-CELL@ DNAME-IMM and 0 <> ;

\ The kernel's `compile,` and its symbol: the probe reads WL:PRIMITIVES alone,
\ so a package's own `compile,` does not capture it.
: COMPILE-CALL-REC ( -- ^n n )
   s" compile," WL:PRIMITIVES CHECKER-RESOLVE:WL-PROBE {: run:^ :}
   run FACTS-READ-XT
   run REC-HOME-SYM {: sym:n :}
   run sym ;

\ A postponed token names its record even where a local of its spelling is
\ in scope.
: BODY-LOC-REF? ( str -- bool ) {: s:str :}
   TSTART @ s STR:LEN POSTPONED-REC NULL-PTR <> IF RES-FALSE EXIT THEN
   s LOC-REF? ;

SCRATCH{
\ BROW's open tail when a transport token began with no `:` signature in
\ force, else 0.
variable XPORT-TAIL
}SCRATCH

\ A transport token only moves what it takes from an unsigned definition's or a
\ quotation literal's open input: each plain var it binds there becomes UNSIZED.
: XPORT-TAIL-ARM ( -- )
   0 XPORT-TAIL !
   LAYOUT-XPORT @ 0=  QDEPTH @ 0=  SGSEEN @ 0 <>  and  or IF EXIT THEN
   BROW @ ROW-TAIL XPORT-TAIL ! ;
: XPORT-TAIL-MOVE ( -- )
   XPORT-TAIL @ dup 0= IF drop EXIT THEN
   R-RES BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE T-RES dup ISVAR IF
         PAY dup TVK@ TVK-ANY = IF TVK-UNSIZED TVK-LOWER-TO ELSE drop THEN
      ELSE drop THEN
      P>REST R-RES
   REPEAT drop ;

\ Answers whether the token is unjudged, and the OK, UNCK and FAILSET it came
\ in with, for DO-TOK-TAIL.
: DO-TOK-HEAD ( str -- bool n n n )
   {: s:str :}
   0 CALL-HIT !  0 TOK-DONE !  0 BWIN-HIT !
   NULL-PTR TOK-ABI-EFF !  0 TOK-ABI-DONE !
   s STR:DATA TOK-SPELL-A !  s STR:LEN TOK-SPELL-U !  0 CREJECT !  0 CRTGT !
   0 CUSING !  -1 USING-HOLD !
   s TOKFOLD drop
   BWIN-UNJUDGED @ 0 <> {: unj:bool :}       \ judged per token: OK := incoming AND this token
   OK @ {: ok-in:n :}  UNCK @ {: unck-in:n :}    \ an uncheckable token fails with OK still set
   FAILSET @ {: pin-in:n :}
   unj IF
      -1 OK !  0 UNCK !  -1 UNJ-TOK !  0 UNJ-SPLICED !  DCUR @ UNJ-PD !  RCUR @ UNJ-PR !  WF-N @ UNJ-WF0 !
   THEN
   s CAP-FAIL
   0 EXEC-OPAQUE !  0 CATCH-OPAQUE !
   FENCE-OK RAW-FENCE !  0 CELL-HIT !  0 FACT-HIT !  0 BASE-PTR-HIT !  0 STALE-HIT !  0 STALE-SELF !  0 SCOPE-HIT !
   TKF TKFU @ >str s" xt!" STR:= XT-DECL !          \ the sanctioned code-cell declaration point, open for this token only
   TKF TKFU @ >str LAYOUT-XPORT-TOK? IF
      TKF TKFU @ >str TOK-CORE-OP?
   ELSE RES-FALSE THEN LAYOUT-XPORT !  XPORT-TAIL-ARM
   NZ-OTHER NZ-IN !
   unj ok-in unck-in pin-in ;

: DO-TOK-TAIL ( str bool n n n -- )
   {: s:str unj:bool ok-in:n unck-in:n pin-in:n :}
   XPORT-TAIL-MOVE  WF-NOTE-STEP
   EXEC-OPAQUE @ IF MD-EXEC-OPAQUE MDIAG! THEN   \ name the opaque-execute reject on the pinned 'execute' token
   CATCH-OPAQUE @ IF MD-CATCH-OPAQUE MDIAG! THEN   \ name the opaque-catch reject on the pinned 'catch' token
   \ The raw-cell and base-address rejections name themselves where they are
   \ raised. The flags are dropped here because TRY-PRIMS applies candidate
   \ rows in turn and the next token must start clean.
   FENCE-OK RAW-FENCE !  0 CELL-HIT !  0 FACT-HIT !  0 BASE-PTR-HIT !  0 STALE-HIT !  0 STALE-SELF !  0 SCOPE-HIT !  0 XT-DECL !
   LIN-TAINT-SCAN
   NZ-STEP
   unj IF
      \ A token that never bound leaves the last token's TOK-SYM.
      OK @ 0=  UNCK @ 0 <>  or IF
         TOK-DONE @ 0 <>  TOK-SYM @ DECLARATION-SYM?  and UNJ-SETTLE
      THEN
      OK @ ok-in and OK !
      pin-in 0= IF UNCK @ unck-in or ELSE unck-in THEN UNCK !   \ a mark past the pin only settles
      0 UNJ-TOK !
   THEN
   OK @ 0=  FAILSET @ 0=  and IF -1 FAILSET ! THEN
   UNCK @  FAILSET @ 0=  and IF -1 FAILSET ! THEN
   0 USING-HOLD !
   s REJECTION-STEP
   TOKIX @ 1 + TOKIX ! ;

\ A declared type variable must remain a distinct variable after checking the
\ body. Specializing it to any concrete type would publish a more general
\ effect than the implementation supports. A variable must also retain its
\ declared kind: raw storage cannot narrow an unrestricted generic.
create NP-ORIG-KIND NP-CAP cells allot               \ initial kind of each declared quantifier
create NP-ROOT NP-CAP cells allot                    \ resolved root id of each seen quantifier
create NP-ROOT-OID NP-CAP cells allot                \ origin quantifier id that first reached a root
variable NP-SEEN-N

: NP-LETTER ( n -- n )   \ generic effect source letter, else '?'; not a declaration position
   {: id:n :}
   0 BEGIN dup 26 < WHILE
      dup NMAP-SLOT @ id = IF 97 + EXIT THEN
      1 +
   REPEAT drop 63 ;

: NP-ORIG+ ( n -- )   \ explicit source quantifiers, excluding schema-local variables
   {: id:n :}
   id NP-LETTER 63 = IF EXIT THEN
   0 BEGIN dup NP-ORIG-N @ < WHILE
      dup cells NP-ORIG + @ id = IF drop EXIT THEN
      1 +
   REPEAT drop
   NP-ORIG-N @ NP-CAP < IF
      id NP-ORIG-N @ cells NP-ORIG + !
      id TVK@ NP-ORIG-N @ cells NP-ORIG-KIND + !
      NP-ORIG-N @ 1 + NP-ORIG-N !
   THEN ;

: NP-COLLECT-TERM ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t ISVAR IF t PAY NP-ORIG+ EXIT THEN
   t TAG T-PTR = IF t PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-FORALL = IF t F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-QUOT = IF
      t Q>DIN  TWALK-DEEPER RECURSE TWALK-SHALLOWER
      t Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      t Q>RIN  TWALK-DEEPER RECURSE TWALK-SHALLOWER
      t Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   t TAG T-PARAM = IF
      t 3 TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup t PARAM>ARGC < WHILE
         t over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      t 3 TWALK-PASS
   THEN ;

: NP-COLLECT-ROW ( n -- )
   R-RES
   BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE NP-COLLECT-TERM
      P>REST R-RES
   REPEAT drop ;

: NP-COLLECT ( -- )
   0 NP-ORIG-N !  TWALK-RESET
   SGIN @ NP-COLLECT-ROW
   SGOUT @ NP-COLLECT-ROW
   SGHASR @ IF SGRIN @ NP-COLLECT-ROW  SGROUT @ NP-COLLECT-ROW THEN ;

variable SD-PASS
variable SD-MOVES   \ a checked `:` signature's rows: its body proves MOVED

\ At is 0 for a stack position, 1 for a stored one, 2 for any other.
: SD-VAR ( n n -- ) {: id:n at:n :}
   id NP-LETTER 63 = IF EXIT THEN
   SD-PASS @ 0= IF
      at 1 = id TVK@ TVK-ANY = and IF id TVK-STORED! THEN
      SD-MOVES @ IF
         at 0= id TVK@ TVK-CELL = and IF id TVK-MOVED! THEN
      THEN EXIT
   THEN
   at 1 <> id TVK@ TVK-STORED = and IF TVK-ANY id TVK! THEN
   at 0 <> id TVK@ TVK-MOVED = and IF TVK-CELL id TVK! THEN ;

\ Under a pointer every family argument is stored. By value an argument the
\ family's width reads sizes the value on the stack, so it is any other
\ position; one the width does not read is stored.
: SD-ARG-AT ( n n n -- n ) {: x:n slot:n at:n :}
   at 0 <> IF at EXIT THEN
   x PARAM>FAM dup 0 < IF drop 2 EXIT THEN
   slot TFAM-WIDTH-SLOT-XT IF 2 ELSE 1 THEN ;

: SD-TERM ( n n -- ) {: t:n at:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE at TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t T-RES {: x:n :}
   x ISVAR IF x PAY at SD-VAR EXIT THEN
   x TAG T-PTR = IF
      x PTR>INNER 1 TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-STALE = IF x STALE>INNER 2 TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-FORALL = IF x F>BODY 2 TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   x TAG T-QUOT = IF
      x Q>DIN  2 TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>DOUT 2 TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>RIN  2 TWALK-DEEPER RECURSE TWALK-SHALLOWER
      x Q>ROUT 2 TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   x TAG T-PARAM = IF
      x at TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup x PARAM>ARGC < WHILE
         dup x swap PARAM>ARG  over x swap at SD-ARG-AT
         TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      x at TWALK-PASS
   THEN ;

: SD-ROWS ( n n n n bool -- )
   {: din:n dout:n rin:n rout:n hasr:bool :}
   TWALK-RESET
   din 0 SD-TERM  dout 0 SD-TERM
   hasr IF rin 0 SD-TERM  rout 0 SD-TERM THEN ;

\ A declared ANY variable whose every occurrence in the rows is a stored
\ position is STORED. Declared means lettered in NMAP. With moves, a declared
\ CELL variable whose every occurrence is a stack position is MOVED.
: STORED-DERIVE-ROWS ( n n n n bool bool -- )
   {: din:n dout:n rin:n rout:n hasr:bool moves:bool :}
   moves SD-MOVES !
   0 SD-PASS !  din dout rin rout hasr SD-ROWS
   1 SD-PASS !  din dout rin rout hasr SD-ROWS ;

: STORED-DERIVE ( -- )
   SGIN @ SGOUT @ SGRIN @ SGROUT @ SGHASR @ RES-FALSE STORED-DERIVE-ROWS ;

\ A checked `:` signature's kinds: its body is checked to keep MOVED.
: BODY-KINDS-DERIVE ( -- )
   SGIN @ SGOUT @ SGRIN @ SGROUT @ SGHASR @ RES-TRUE STORED-DERIVE-ROWS ;

\ Child NS's built rows, kinded and checked as a parsed signature's (CTOR: a
\ generated constructor's); a rejection records a bad one. Answers offset+1.
: CHECKER-CHILD-ROWS ( str n n bool -- n )
   {: ns:str din:n dout:n ctor:bool :}
   din dout 0 0 RES-FALSE RES-FALSE STORED-DERIVE-ROWS
   SGBAD-CLEAR
   NULL-PTR 0 >str din dout 0 0 RES-FALSE ctor SIG-ROWS-CHECK
   SGBAD @ IF
      ns ns USIG-CERT-ADMIT
      NULL-PTR 0 >str ns USIG-ADD-BAD DL-TAKE
   ELSE NULL-PTR 0 >str ns din dout 0 0 RES-FALSE CHECKER-ROWS-PUBLISH THEN
   CHECKER-REC-SYM @ CK-CLOSE!
   CHECKER-REC-SYM @ USIG-NEWEST-VISIBLE ;

: NP-FAM ( n -- n )   \ resolved family id of a T-PARAM term, else -1
   T-RES dup TAG T-PARAM = IF PARAM>FAM ELSE drop -1 THEN ;

: NP-FAIL-SPEC ( n n -- )   \ quantifier id specialized to a concrete term (first-wins)
   {: oid:n rt:n :}
   NPBAD @ IF EXIT THEN
   -1 NPBAD !  0 NPBAD-KIND !
   oid NP-LETTER NPBAD-Q1 !  0 NPBAD-Q2 !  rt NPBAD-TERM ! ;

\ Kind 3 is the raw-storage restriction, kind 4 the DATA region and kind 5 the
\ null.
: NP-KIND-CODE ( n -- n )
   dup TVK-DBASE = IF drop 4 EXIT THEN
   TVK-NULL = IF 5 ELSE 3 THEN ;
: NP-FAIL-KIND ( n n -- ) {: oid:n rt:n :}
   NPBAD @ IF EXIT THEN
   -1 NPBAD !
   rt PAY TVK@ NP-KIND-CODE NPBAD-KIND !
   oid NP-LETTER NPBAD-Q1 !  0 NPBAD-Q2 !  rt NPBAD-TERM ! ;

: NP-FAIL-ALIAS ( n n -- )   \ two declared quantifiers unified (first-wins)
   {: oid:n other:n :}
   NPBAD @ IF EXIT THEN
   -1 NPBAD !  1 NPBAD-KIND !
   oid NP-LETTER NPBAD-Q1 !  other NP-LETTER NPBAD-Q2 !  0 NPBAD-TERM ! ;

: NP-SEEN-FIND ( n -- n )   \ index of a recorded root, else -1
   {: root:n :}
   0 BEGIN dup NP-SEEN-N @ < WHILE
      dup cells NP-ROOT + @ root = IF EXIT THEN
      1 +
   REPEAT drop -1 ;

: NP-SEEN-ADD ( n n -- )
   {: root:n oid:n :}
   NP-SEEN-N @ NP-CAP < IF
      root NP-SEEN-N @ cells NP-ROOT + !
      oid  NP-SEEN-N @ cells NP-ROOT-OID + !
      NP-SEEN-N @ 1 + NP-SEEN-N !
   THEN ;

create NP-INVARS NP-CAP cells allot   variable NP-INVARS-N   \ declared input var ids (dedup)
create NP-OUTVARS NP-CAP cells allot  variable NP-OUTVARS-N  \ declared output var ids (dedup)
variable NP-VARSET   \ which set NP-INVARS-WALK fills: 0 = inputs, 1 = outputs

: NP-INVARS+ ( n -- ) {: id:n :}
   0 BEGIN dup NP-INVARS-N @ < WHILE
      dup cells NP-INVARS + @ id = IF drop EXIT THEN  1 +
   REPEAT drop
   NP-INVARS-N @ NP-CAP < IF
      id NP-INVARS-N @ cells NP-INVARS + !  NP-INVARS-N @ 1 + NP-INVARS-N !
   THEN ;
: NP-INVARS-HAS? ( n -- bool ) {: id:n :}
   0 BEGIN dup NP-INVARS-N @ < WHILE
      dup cells NP-INVARS + @ id = IF drop RES-TRUE EXIT THEN  1 +
   REPEAT drop RES-FALSE ;
: NP-OUTVARS+ ( n -- ) {: id:n :}
   0 BEGIN dup NP-OUTVARS-N @ < WHILE
      dup cells NP-OUTVARS + @ id = IF drop EXIT THEN  1 +
   REPEAT drop
   NP-OUTVARS-N @ NP-CAP < IF
      id NP-OUTVARS-N @ cells NP-OUTVARS + !  NP-OUTVARS-N @ 1 + NP-OUTVARS-N !
   THEN ;
: NP-OUTVARS-HAS? ( n -- bool ) {: id:n :}
   0 BEGIN dup NP-OUTVARS-N @ < WHILE
      dup cells NP-OUTVARS + @ id = IF drop RES-TRUE EXIT THEN  1 +
   REPEAT drop RES-FALSE ;
: NP-VARS+ ( n -- )
   NP-VARSET @ IF NP-OUTVARS+ ELSE NP-INVARS+ THEN ;

\ THE NULL that reached a declared quantifier through an INPUT is not a
\ restriction the signature has to spell. TVK-DBASE is never excused, whatever
\ position it arrived through: an input-only quantifier is still one the
\ caller instantiates. The null has no such reach: it is one fixed address,
\ and the only value read through it is the trap.
: NP-KIND-EXCUSED? ( n n -- bool ) {: oid:n newk:n :}
   newk TVK-NULL <> IF RES-FALSE EXIT THEN
   oid NP-OUTVARS-HAS? IF RES-FALSE EXIT THEN
   oid NP-INVARS-HAS? ;

\ TVK-OFF is provenance, not a restriction: `( ^a -- ^a ) 8 +` keeps `a`
\ generic, and the mark only decides what a NULL meeting it becomes, so a
\ quantifier that comes back marked is still preserved. A call binds it to a
\ plain cell type only: LAYOUT-BLOCK? rejects a layout type.
: NP-KIND-SEEN ( n -- n )
   dup TVK-OFF = over ANY-KIND? or IF drop TVK-ANY THEN MOVED>CELL ;
: NP-CHECK-ONE ( n n -- )   \ preserve the declared quantifier and its kind
   {: oid:n k0:n :}
   k0 ANY-KIND? IF TVK-ANY ELSE k0 MOVED>CELL THEN {: kind:n :}
   oid MK-VAR T-RES {: rt:n :}
   rt ISVAR 0= IF
      oid rt NP-FAIL-SPEC
      EXIT
   THEN
   rt PAY TVK@ NP-KIND-SEEN kind <> IF
      rt PAY TVK@ TVK-CELL = kind TVK-ANY = and 0= IF
         oid rt PAY TVK@ NP-KIND-EXCUSED? 0= IF oid rt NP-FAIL-KIND EXIT THEN
      THEN
   THEN
   rt PAY NP-SEEN-FIND dup 0 < IF
      drop rt PAY oid NP-SEEN-ADD
   ELSE
      oid swap cells NP-ROOT-OID + @ NP-FAIL-ALIAS
   THEN ;

\ --- checked-mint output-provenance seal. A checked `:` definition may not
\ introduce, as an argument of a register-phantom CELL family in an OUTPUT, a
\ declared type variable unbound in its inputs: producing a cell of
\ input-unrelated type is a MINT, sound only behind an audited TRUSTED:
\ boundary. Raw declared identity (PAY, no T-RES): a body's speculative bind
\ does not hide a var whose declared occurrences are all outputs.
SCRATCH{
variable NP-CELL-TERM
}SCRATCH
variable NP-OUT-I


: NP-INVARS-WALK ( n -- ) {: t:n :}
   t R-RES dup TAG S-PUSH = IF
      BEGIN dup TAG S-PUSH = WHILE
         dup P>TYPE TWALK-DEEPER RECURSE TWALK-SHALLOWER
         P>REST R-RES
      REPEAT drop EXIT
   THEN drop
   t ISVAR IF t PAY NP-VARS+ EXIT THEN
   t TAG T-PTR = IF t PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-FORALL = IF t F>BODY TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-QUOT = IF
      t Q>DIN  TWALK-DEEPER RECURSE TWALK-SHALLOWER
      t Q>DOUT TWALK-DEEPER RECURSE TWALK-SHALLOWER
      t Q>RIN  TWALK-DEEPER RECURSE TWALK-SHALLOWER
      t Q>ROUT TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT
   THEN
   t TAG T-PARAM = IF
      \ Every write of NP-VARSET is followed by a TWALK-RESET before this walk.
      t 4 TWALK-PASSED? IF EXIT THEN
      0 BEGIN dup t PARAM>ARGC < WHILE            \ data-stack index (RECURSE-safe)
         t over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         1 +
      REPEAT drop
      t 4 TWALK-PASS EXIT
   THEN ;

: NP-CELLFAM? ( n -- bool )
   {: t:n :}   \ NOT a layout product/sum and NOT a checker-owned hidden physical field:
   t TAG T-PARAM = 0= IF RES-FALSE EXIT THEN            \ those carry their own construct/field discipline
   t PARAM>HID 0 > IF RES-FALSE EXIT THEN               \ hidden physical field (expanded layout bundle)
   t PARAM>FAM dup 0 < IF drop RES-FALSE EXIT THEN
   dup TFAM-LAYOUT?* IF drop RES-FALSE EXIT THEN
   TFAM-CELL?* ;

: NP-FAIL-FREEMINT ( n n -- )
   {: vid:n ct:n :}
   NPBAD @ IF EXIT THEN
   -1 NPBAD !  2 NPBAD-KIND !
   vid NP-LETTER NPBAD-Q1 !  0 NPBAD-Q2 !  ct NPBAD-TERM ! ;

: NP-FREE-SCAN ( n -- ) {: t:n :}
   t ISVAR IF
      \ only a USER-DECLARED quantifier (a..z, NP-LETTER != '?') can forge a mint;
      \ internal/fresh vars from family machinery are checker-owned, never user-writable.
      t PAY NP-LETTER 63 <>  t PAY NP-INVARS-HAS? 0=  and
      IF t PAY NP-CELL-TERM @ NP-FAIL-FREEMINT THEN EXIT
   THEN
   t TAG T-PTR = IF t PTR>INNER TWALK-DEEPER RECURSE TWALK-SHALLOWER EXIT THEN
   t TAG T-PARAM = IF
      0 BEGIN dup t PARAM>ARGC < WHILE            \ data-stack index (RECURSE-safe)
         t over PARAM>ARG TWALK-DEEPER RECURSE TWALK-SHALLOWER
         NPBAD @ IF drop EXIT THEN
         1 +
      REPEAT drop EXIT
   THEN ;                                         \ T-CON/T-ATOM/T-QUOT: no minted var

: NP-OUT-TERM ( n -- )
   {: t:n :}
   t NP-CELLFAM? 0= IF EXIT THEN
   t NP-CELL-TERM !
   0 NP-OUT-I !
   BEGIN NP-OUT-I @ t PARAM>ARGC < WHILE
      t NP-OUT-I @ PARAM>ARG NP-FREE-SCAN
      NPBAD @ IF EXIT THEN
      NP-OUT-I @ 1 + NP-OUT-I !
   REPEAT ;

: NP-OUT-ROW ( n -- )
   R-RES BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE NP-OUT-TERM
      NPBAD @ IF drop EXIT THEN
      P>REST R-RES
   REPEAT drop ;

\ A VALUE-RECORD input can existentially hold a polymorphic cell field, so a
\ checker-native field accessor surfaces cell vars unbound at the sig surface:
\ a checker-governed introduction, not a register mint. A wrapper mixing a
\ record input with a register mint is not sealed.
: NP-ROW-HAS-FIELD? ( n -- bool )
   R-RES BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE FIELD-PARAM? IF drop RES-TRUE EXIT THEN
      P>REST R-RES
   REPEAT drop RES-FALSE ;

: NP-MINT-CHECK ( -- )
   NPBAD @ IF EXIT THEN
   SGIN @ NP-ROW-HAS-FIELD? IF EXIT THEN
   SGHASR @ IF SGRIN @ NP-ROW-HAS-FIELD? IF EXIT THEN THEN
   0 NP-INVARS-N !  0 NP-VARSET !  TWALK-RESET
   SGIN @ NP-INVARS-WALK
   SGHASR @ IF SGRIN @ NP-INVARS-WALK THEN
   TWALK-RESET
   SGOUT @ NP-OUT-ROW
   NPBAD @ 0=  SGHASR @  and IF SGROUT @ NP-OUT-ROW THEN ;

\ The declared rows are quantifiers too: each named row and the implicit base
\ row stays a distinct unbound row after the body. A zero letter names that
\ base row.
: NP-FAIL-ROW ( n n n -- ) {: kind:n q1:n q2:n :}
   NPBAD @ IF EXIT THEN
   -1 NPBAD !  kind NPBAD-KIND !
   q1 NPBAD-Q1 !  q2 NPBAD-Q2 !  0 NPBAD-TERM ! ;

\ A row's root seen through a stale tail: the row a catch left stale is the row it
\ wraps, so a declared row bound to it aliases that row.
: NP-ROW-RES ( n -- n )
   R-RES dup STALE-ROW? IF STALE>INNER R-RES THEN ;
: NP-ROW-RAW ( n -- n ) cells SG-ROWS + @ ;
: NP-ROW-ROOT ( n -- n ) NP-ROW-RAW NP-ROW-RES ;
: NP-ROW-LET ( n -- n ) cells SG-ROWS-LET + @ ;

: NP-ALIAS-KIND ( n n -- n )
   R-RES STALE-ROW?  swap R-RES STALE-ROW?  or IF 8 EXIT THEN 6 ;

: NP-ROW-ONE ( n -- ) {: idx:n :}
   idx NP-ROW-ROOT {: root:n :}
   root TAG S-PUSH = IF 7 idx NP-ROW-LET 0 NP-FAIL-ROW EXIT THEN
   root SGDBASE @ NP-ROW-RES = IF
      idx NP-ROW-RAW SGDBASE @ NP-ALIAS-KIND
      idx NP-ROW-LET 0 NP-FAIL-ROW EXIT
   THEN
   idx 0 ?do
      i NP-ROW-ROOT root = IF
         i NP-ROW-RAW idx NP-ROW-RAW NP-ALIAS-KIND
         i NP-ROW-LET idx NP-ROW-LET NP-FAIL-ROW unloop EXIT
      THEN
   loop ;

: NP-ROWS-CHECK ( -- )
   SG-ROWS-N @ 0 ?do
      i NP-ROW-ONE
      NPBAD @ IF unloop EXIT THEN
   loop
   SG-ROWS-N @ IF
      SGDBASE @ NP-ROW-RES TAG S-PUSH = IF 7 0 0 NP-FAIL-ROW THEN
   THEN ;

: NP-CHECK ( -- )   \ check the quantifiers captured before the body ran
   0 NP-SEEN-N !
   0 NP-INVARS-N !  0 NP-OUTVARS-N !
   0 NP-VARSET !  TWALK-RESET
   SGIN @ NP-INVARS-WALK
   SGHASR @ IF SGRIN @ NP-INVARS-WALK THEN
   1 NP-VARSET !  TWALK-RESET
   SGOUT @ NP-INVARS-WALK
   SGHASR @ IF SGROUT @ NP-INVARS-WALK THEN
   0 NP-VARSET !
   0 BEGIN dup NP-ORIG-N @ < WHILE
      dup cells NP-ORIG + @
      over cells NP-ORIG-KIND + @ NP-CHECK-ONE
      NPBAD @ IF drop EXIT THEN
      1 +
   REPEAT drop
   NP-ROWS-CHECK
   NP-MINT-CHECK
   NPBAD @ 0=  OK @ and  IF RECUR-CHECK THEN ;

\ ---- the source-tape observer ---------------------------------------------------
\ CHECK-SCAN is the reader that turns a checked definition into tokens, so it
\ fills the compiler's source tape: any other producer would be a second lexer,
\ and the compiler would lower a token stream the checker never read. The
\ observer is called after the token is judged and its answer is never read:
\ it can abort a compilation but never accept one.
;package
package CHECKER-TAPE
private

\ The events go through declared dispatch cells: the cell holds an xt a
\ snapshot persists, and `defer`/`is` are the two points that tell the snapshot
\ writer so. INSTALL is last-writer-wins: two compilers legitimately reach one
\ live checker, each arming the tape with its own quotations, and a seeded
\ engine, whose captured cells arrive trapped, needs the first ARM to refill
\ them.
defer SCAN-XT ( str -- )
defer TOKEN-XT ( str n n n n -- )
defer DONE-XT ( str n -- )

\ A dispatch cell cannot be interrogated, so ARM asks this flag.
variable SET   0 SET !

\ Whether the observer is being told a verdict (DONE): the one time the table of
\ events holds the scan that publishes, so the one time EVENT may read it.
variable TELLING   0 TELLING !

\ Armed by the compilation unit that wants a tape, disarmed after it.
variable ARMED   0 ARMED !

: TAPE-INSTALL ( [ str -- ] [ str n n n n -- ] [ str n -- ] -- )
   is DONE-XT
   is TOKEN-XT
   is SCAN-XT
   1 SET ! ;

EXPORT CHECK:ALLDIG?
EXPORT CHECK:EV-LO
EXPORT CHECK:EV-N
EXPORT CHECK:EV-P
EXPORT CHECK:FLODIG?
EXPORT CHECK:NAV-CELL
EXPORT CHECK:REC-OFF
EXPORT CHECK:REC-RESET
EXPORT CHECK:REC-STEP
EXPORT CHECK:TKF
: ARM ( -- )
   SET @ 0= if s" checker: no source-tape observer to arm" EXIT-STATUS:INTERNAL die then
   ARMED @ 0 <> if s" checker: source-tape observer already armed" EXIT-STATUS:INTERNAL die then
   1 ARMED !
   REC-RESET ;

: DISARM ( -- )
   0 ARMED !
   REC-OFF ;

\ One structurally supplied token between two checker scans still occupies one
\ reported-token ordinal in the side tables, just as it does in the source tape.
: ADVANCE ( -- )
   REC-STEP ;

\ It asks the two predicates DO-TOK's own literal step asks, so the tape cannot
\ disagree with the checker about what a literal is.
: KIND ( str -- n ) {: s:str :}
   s ALLDIG? IF K-INT EXIT THEN
   s FLODIG? IF K-REAL EXIT THEN
   K-NAME ;

: SCAN-TOKEN ( str -- ) {: s:str :}
   s SCAN-XT ;

\ One token as the reader consumed it: bytes, byte offset in the scanned text,
\ bytes of text spanned, class, and whether it is the definition's name token
\ (parsed by the outer interpreter before compiling starts). The spanned length
\ equals the byte count for these three classes and is carried because the
\ string class differs.
: TOKEN ( str n n -- ) {: s:str off:n first:n :}
   s off s STR:LEN  first 0 = IF s KIND ELSE K-NAME THEN  first TOKEN-XT
   REC-STEP ;

\ The kind an `s"`, `c"` or `."` payload compiles, read from its opener, the
\ current token.
: STRING-KIND ( -- n )
   TKF c@ $63 = if K-COUNTED-STRING exit then
   TKF c@ $2E = if K-PRINTED-STRING exit then
   K-STRING ;

\ A string literal of KIND: its decoded BODY and the span its payload occupied,
\ or a `[package]` or `postpone` handle's keyword; never the name token.
: STRING ( str n n n -- ) {: s:str off:n ru:n kind:n :}
   s off ru kind 0 TOKEN-XT
   REC-STEP ;

: CHARACTER ( str n n -- ) {: s:str off:n ru:n :}
   s off ru K-CHAR 0 TOKEN-XT
   REC-STEP ;

\ A number the checker computed: its spelling is the value in decimal, its span
\ the source that names it (`[type] T`).
: INTEGER ( str n n -- ) {: s:str off:n ru:n :}
   s off ru K-INT 0 TOKEN-XT
   REC-STEP ;

\ What the checker judged the token at ordinal ORD to be, in the vocabulary
\ K-NAME opens: its event's kind, a0 and a1.
: EVENT ( n -- n n n )
   {: ord:n :}
   TELLING @ 0= IF
      s" checker: source-tape event asked for outside the observer's verdict"
      EXIT-STATUS:INTERNAL die
   THEN
   ord EV-LO @ <  ord EV-LO @ EV-N @ + >=  or IF
      s" checker: source-tape event asked for a token the scan did not report"
      EXIT-STATUS:INTERNAL die
   THEN
   EV-P ord EV-LO @ - EV-ROW NAV-CELL {: p:^ :}
   p @  p CELL + @  p 2 cells + @ ;

: DONE ( str n -- ) {: s:str verdict:n :}
   -1 TELLING !
   s verdict [: DONE-XT ;] [: 0 TELLING ! ;] finally ;

;package
package CHECK

-1 constant VERDICT-CHECKED
global
0 constant VERDICT-REJECTED
1 constant VERDICT-UNCHECKABLE
2 constant VERDICT-DEFERRED
private
\ No verdict yet: the walk has not reached CHECK-VERDICT.
-2 constant VERDICT-NONE

SCRATCH{
variable ZSHAPE   \ 0 empty, 1 core 0=, 2 literal zero, 3 zero then core <>, -1 other
}SCRATCH

: ZSUMMARY-TOKEN ( str -- ) {: s:str :}
   ZSHAPE @ 0= IF
      s s" 0=" STR:= IF
         s TOK-CORE-OP? IF 1 ZSHAPE ! EXIT THEN
      THEN
      s s" 0" STR:= IF 2 ZSHAPE ! EXIT THEN
   ELSE ZSHAPE @ 2 = IF
      s s" <>" STR:= IF
         s TOK-CORE-OP? IF 3 ZSHAPE ! EXIT THEN
      THEN
   THEN THEN
   -1 ZSHAPE ! ;

: ZSUMMARY-EFFECT? ( -- bool )
   SGSEEN @ 0= IF RES-FALSE EXIT THEN
   SGWIN @ ROW-TERMS 1 <> SGWOUT @ ROW-TERMS 1 <> or IF RES-FALSE EXIT THEN
   SGWIN @ R-RES P>TYPE T-RES CC-N MK-CON <> IF RES-FALSE EXIT THEN
   SGWOUT @ R-RES P>TYPE T-RES CC-BOOL MK-CON <> IF RES-FALSE EXIT THEN
   SGWIN @ R-RES P>REST R-RES SGWOUT @ R-RES P>REST R-RES <> IF RES-FALSE EXIT THEN
   SGHASR @ IF SGWRIN @ R-RES SGWROUT @ R-RES <> IF RES-FALSE EXIT THEN THEN
   RES-TRUE ;

EXPORT CHECKER-QUOT-FRESH:CLEAR

\ Every scan starts here, so a scan inside the compile window is rejected first,
\ before the reset clears the latches the pending definition's publication
\ reads (WRITE-WINDOW-CK).
: CHECK-CLEAR ( -- )
   WRAP-CLEAR  0 WRAPMADE !
   0 TI !  1 TOK0 !  0 NMU !  0 #LOC !  0 LMODE !  0 #CFC !  0 QDEPTH !  0 CONM !  0 FIELD-LOAN-PENDING !
   0 CF-LOOPS !
   0 ZSHAPE !
   0 CHECKER-MATCH-MODE !  0 MPEND !  0 MREJ !  0 MF-DEPTH !  0 MSEEN-N !
   0 MDIAG !  0 MDIAG-FAM !  0 MDIAG-SEEN !  0 MDIAG-VCNT !  0 MDIAG-NEED !  0 MDIAG-HAVE !
   0 MDIAG-LITV !  0 MDIAG-LITT !  0 MDIAG-LOCAL !  0 MDIAG-ZIN !  0 MDIAG-CELL !  0 MDIAG-CELL-VAR !
   0 UNFIT !
   FENCE-OK RAW-FENCE !  0 CELL-HIT !  0 FACT-HIT !  0 BASE-PTR-HIT !  0 SCOPE-HIT !  0 XT-DECL !
   0 FAILSET !  0 DEXP !  0 DEND !  0 DACT !  0 TRAIL-PIN !  0 RSBAD !  0 RSR-EXP !  0 DF-ACT !  0 DF-EXP !  -1 DVAR !  -1 CVLIVE !  -1 DPOS !  0 FAILTU !  0 SGSEEN !  0 SGDECL-BAD !  0 SGHASR !
   0 SGIN !  0 SGOUT !  0 SGRIN !  0 SGROUT !  0 SGDBASE !
   0 SGWIN !  0 SGWOUT !  0 SGWRIN !  0 SGWROUT !
   RBROW @ SGRBASE !   \ a definition with no signature reads only what it pushed too
   NULL-PTR SGA !  0 SGU !
   0 TOKIX !  0 FAILIX !  VERDICT-NONE DVERD !  0 BIND-HORIZON !
   0 FAILB !  0 FAILE !  0 XSET !  0 DEF-LSC !  0 XFACT !  PATH-LIVE PATH!  0 DEADERR !  NULL-PTR DEADTA !  0 DEADTU !
   0 THDMASK !  0 THRMASK !  0 THSET !  0 INHSET !
   0 REJECTION !  0 CREJECT !  0 CRTGT !  0 RCOMPILE !  0 CUSING !  0 PIN-BODY-CALL !
   SGBAD-CLEAR  SIG-UNRES-CLEAR
   0 UNSAFE !  0 RETIRED !  0 IMMERR !  0 LOCALBAD !  0 LOCALBAD-KIND !  0 LINLOCBAD !  0 UNDEFERR !  0 UNSEEN !  0 LEFT-CALL !  0 TAKES-LEFT !  0 QUALBAD !  0 CAPREQ !
   0 NP-ORIG-N !  0 CALL-MINT-N !  0 RECUR-MAP-N !  0 RECUR-INST-N !
   CLEAR  SG-ROWS-RESET
   0 NPBAD !  0 NPBAD-KIND !  0 NPBAD-Q1 !  0 NPBAD-Q2 !  0 NPBAD-TERM !
   0 LOCSEQ !
   0 WF-N !  0 WFN-N !  0 WFN-K !  0 RECW !  0 LOST-N !  0 UNJ-TOK !
   0 RECEFF !  0 RECEFF-ON !  0 RECEFF-UEND !  0 CLAUSE-WALK !  0 WALK-ITEMS !
   NZ-RESET ;

: CHECK-RESET {: t:str :}
   WRITE-WINDOW-CK
   t TORDER-SCAN!
   RES-FALSE RECOVERY-USED!
   FO-RESET
   t STR:LEN TOKBUF-ENSURE
   t STR:DATA TBASE !  t STR:LEN TBLEN !  NEW
   CHECK-CLEAR
   DOES-EFF-STEP ;                     \ only the check that FOLLOWS a clause is its definer's

\ ---- reporting one token to the source-tape observer ---------------------------
\ The report follows the judgement: a string literal's body is known only after
\ DO-TOK1 spends its payload, and the spelling cannot tell (a name token, a
\ token in a locals group, a match arm and a construct arm reach the judgement
\ without the payload skip). The authority is whether a payload was spent.
\ Two facts are taken before the judgement because it moves them: TI walks past
\ a spent payload (the token's own length), and the name branch clears TOK0.
variable SCAN-U
variable SCAN-TOK0

EXPORT CHECKER-TAPE:TOKEN

\ The token this turn's judgement swallowed, reported after the judgement's own
\ row (consumption order). It is never the name token: neither keyword can stand
\ there.
: SCAN-PEND-REPORT ( -- )
   IS-PEND @ 0= IF EXIT THEN
   0 IS-PEND !
   IS-PEND-OFF @ TADDR  IS-PEND-U @ >str  IS-PEND-OFF @  0  TOKEN ;

EXPORT CHECKER-TAPE:K-CHAR
EXPORT CHECKER-TAPE:STRING-KIND
EXPORT CHECKER-TAPE:K-STRING

\ The event of a token no step judged: a name with no record; a payload, the
\ literal its opener compiles; a `[package]` handle, a string; a `postpone`,
\ what it compiles before W's call.
: EV-UNJUDGED ( -- n n n )
   CPAY-ON @ IF K-CHAR  CPAY-B @ TADDR c@  0 EXIT THEN
   SPAY-ON @ IF STRING-KIND 0 0 EXIT THEN
   PPAY-ON @ IF K-STRING 0 0 EXIT THEN
   POST-ON @ IF POST-KIND @ POST-A0 @ 0 EXIT THEN
   K-NAME -1 0 ;

EXPORT CHECKER-TAPE:K-CALL

\ This turn's events, filed under the ordinals the reports take, on every pass:
\ the token's, and a swallowed token's as an operand, since its keyword's event
\ names what it resolved to. A string or character token reports its class
\ though its opener bound a call: a literal's payload is what it compiles.
: EV-COMMIT ( -- )
   EV-HIT @  CPAY-ON @ SPAY-ON @ or PPAY-ON @ or POST-ON @ or 0=  and
   IF EV-KIND @ EV-A0 @ EV-A1 @ ELSE EV-UNJUDGED THEN
   REC-IX @ EV-FILE
   IS-PEND @ IF
      POST-ON @ IF
         EV-KIND @ dup K-NAME = IF drop K-CALL THEN
         EV-A0 @ EV-A1 @
      ELSE K-OPERAND 0 0 THEN
      REC-IX @ 1 + EV-FILE
   THEN ;

EXPORT CHECKER-TAPE:K-COUNTED-STRING
EXPORT CHECKER-TAPE:COUNTED-MAX

\ A counted literal's decoded body of u bytes past its count byte is rejected at
\ its opener, the token at TSTART.
: SPAY-COUNTED-CK ( str -- str ) {: s:str :}
   STRING-KIND K-COUNTED-STRING =
   s STR:LEN COUNTED-MAX >  and IF
      TSTART @ TADDR SCAN-U @ >str  COUNTED-MAX REJECTION:COUNTED-RANGE
      EXIT-STATUS:REJECTED REJECTION:STOP
   THEN
   s ;

EXPORT CHECKER-TAPE:CHARACTER
EXPORT CHECKER-TAPE:STRING
EXPORT CHECKER-TAPE:INTEGER

\ What this token instantiated is filed before the token is reported, so the
\ row and its ordinal are made in one step: the ordinal is the one the observer
\ has not yet advanced.
: SCAN-REPORT ( -- )
   REC-COMMIT
   EV-COMMIT
   CPAY-ON @ IF
      CPAY-B @ TADDR CPAY-U @ >str TSTART @ TI @ TSTART @ -
      CHARACTER
      SCAN-PEND-REPORT EXIT
   THEN
   SPAY-ON @ IF
      SPAY-BYTES  SPAY-COUNTED-CK  SPAY-B @ SPAY-U @
      STRING-KIND  STRING
      SCAN-PEND-REPORT EXIT
   THEN
   PPAY-ON @ IF
      PKG-LIT-NAME$  TSTART @  SCAN-U @
      K-STRING  STRING
      SCAN-PEND-REPORT EXIT
   THEN
   TPAY-ON @ IF
      TYPE-LIT-DIGITS TYPE-LIT-U @ >str  TSTART @  TI @ TSTART @ -  INTEGER
      SCAN-PEND-REPORT EXIT
   THEN
   TSTART @ TADDR  SCAN-U @ >str  TSTART @  SCAN-TOK0 @  TOKEN
   SCAN-PEND-REPORT ;

EXPORT CHECKER-TAPE:ARMED

: TAPE-FEED? ( -- bool )
   ARMED @ 0 <> ;

\ These two read byte i only inside TBLEN: `and` evaluates both operands, so a
\ bound test beside the read reads past a text that ends where its mapping does.
: TBYTE=? ( n n -- bool ) {: i:n c:n :}
   i TBLEN @ >= IF RES-FALSE EXIT THEN
   i TBYTE@ c = ;
\ A captured token ends at any byte at or below 32, as the engine's does.
: TBLANK? ( n -- bool ) {: i:n :}
   i TBLEN @ >= IF RES-TRUE EXIT THEN
   i TBYTE@ 32 <= ;

\ ---- completion: the cursor in the body walk ------------------------------------
\ Each gap starts where the last token, or a payload it read, ended: a cursor
\ before it lay in bytes a token consumed and offers nothing. The definition's
\ name, a locals group and the operands the field, construct and match forms
\ read are not a word's place: a cursor there offers nothing either.
: CUR-TOKEN ( -- )
   CUR-LIVE? 0= IF EXIT THEN
   CUR-AT @ CUR-GAP @ < IF -1 CUR-DONE ! EXIT THEN
   CUR-AT @ TI @ > IF EXIT THEN
   TOK0 @ 0 <>  LMODE @ 0 <> or  FIELD-LOAN-PENDING @ 0 <> or  CONM @ 0 <> or  CHECKER-MATCH-MODE @ 0 <> or IF
      -1 CUR-DONE ! EXIT
   THEN
   TSTART @ TADDR  CUR-AT @ TSTART @ - 0 max >str  CHECKER-OWNER-ABI:VISIBLE-BODY CUR-FIRE ;

\ The '( ... )' that opens at TI: where, and whether it is the signature.
variable CUR-OPEN   variable CUR-PSIG

: CUR-PAREN-AT ( -- )
   TI @ CUR-OPEN !
   VSIG @ 0 <>  SGSEEN @ 0 = and  TOKIX @ 2 < and IF -1 ELSE 0 THEN CUR-PSIG ! ;

\ A cursor inside the signature or a comment offers nothing; one in the gap
\ before a comment is a token's place.
: CUR-PAREN ( -- )
   CUR-LIVE? 0= IF EXIT THEN
   CUR-AT @ CUR-GAP @ < IF -1 CUR-DONE ! EXIT THEN
   CUR-AT @ TI @ > IF EXIT THEN
   CUR-PSIG @ 0 <>  CUR-AT @ CUR-OPEN @ >  or IF -1 CUR-DONE ! EXIT THEN
   TBASE@ 0 >str CHECKER-OWNER-ABI:VISIBLE-BODY CUR-FIRE ;

: CUR-END ( -- )
   CUR-LIVE? 0= IF EXIT THEN
   CUR-AT @ CUR-GAP @ < IF -1 CUR-DONE ! EXIT THEN
   TBASE@ 0 >str CHECKER-OWNER-ABI:VISIBLE-BODY CUR-FIRE ;

\ Installs a parsed signature's rows ( din dout rin rout ); true when a type it
\ names is unresolved, which ends the walk.
: SIG-INSTALL ( n n n n -- bool )
   SIG-INPUT-FRESH
   SGBAD-FAIL!
   SIG-UNRES @ SGBAD @ 0= and IF
      2drop 2drop
      SIG-UNRES-A @ TBASE@ - FAILB !
      FAILB @ SIG-UNRES-U @ + FAILE !
      RES-TRUE EXIT
   THEN
   PD-BASE @ SGDBASE !
   SGHASR @ IF SGROUT !  SGRIN ! ELSE 2drop THEN
   SGOUT !  SGIN !
   SG-WRITTEN!  SG-SPLIT
   SGIN @ DCUR !  SGHASR @ IF SGRIN @ RCUR ! THEN
   -1 SGSEEN !
   \ The return tail a body may not bind: the row the `|` clause carries
   \ (SGRIN), or without a return clause the implicit base RBROW.
   SGHASR @ IF SGRIN @ ELSE RBROW @ THEN SGRBASE !
   SG-ROWS-COLLECT
   \ Cached first: RECURSE must not see a stored kind the body may lose.
   SIG-EFF-CACHE!
   BODY-KINDS-DERIVE
   NP-COLLECT
   SIG-BODY-FRESH
   SGBAD @ UNFIT @ or SGDECL-BAD !
   NZ-SEED
   RES-FALSE ;

\ The `cast:` or `linear:` declaration being certified and the token its
\ rejection names.
package CAST-ERROR
PTR-VARIABLE WORD-A   variable WORD-U
PTR-VARIABLE KEY-A    variable KEY-U
PTR-VARIABLE SIG-A    variable SIG-U
PTR-VARIABLE TOK-A    variable TOK-U
;package

\ An effect REC-SIG did not record (W-EFFECT-NOT-RECORDED). CHECK clears it,
\ not CHECK-RESET, which a does> clause also runs.
variable UNREC-DIN   CELLS-NONE UNREC-DIN !
variable UNREC-DOUT  CELLS-NONE UNREC-DOUT !
: CHECK-UNRECORDED! ( n n -- ) {: din:n dout:n :}
   din ROW-CELLS UNREC-DIN !
   dout ROW-CELLS UNREC-DOUT ! ;

\ ---- generates: rows ----------------------------------------------------------
\ A definer that writes its word as text has no clause, and the source
\ pre-verifier never runs that text. `generates: D ( effect )` states it: the
\ row's record lands on D's CREATES cell as a certified clause's does, so every
\ clause reader reads it unchanged. D is seen to read the source after it and is
\ not deferred, since the pre-pass takes the token after a call of D as the made
\ name.
0 constant GENR-UNRESOLVED                \ D names no word here
1 constant GENR-CREATES                   \ something already states what D makes
3 constant GENR-READS-NONE                \ D lacks CTL-PARSES, or is deferred

\ ---- parses: rows -------------------------------------------------------------
\ A top-level word that reads the source after it (CTL-PARSES) takes tokens no
\ scan knows without running it. `parses: W n` states that W reads n raw tokens,
\ `parses-through: W n ( E1 E2 )` that it reads n and then every token through
\ the first one equal to a listed terminator. The load keeps a row in PROW; the
\ source pre-verifier keeps it there and in its own scoped rows. Both check here,
\ so the pre-pass and the load accept the same rows.
0 constant PARSES-UNDEFINED               \ the target names no word here
1 constant PARSES-QUALIFIED               \ the target is a malformed qualified name
2 constant PARSES-SHADOW                  \ a used public shadows the global it names
3 constant PARSES-AMBIGUOUS               \ two used packages export its tail
4 constant PARSES-READS-NONE              \ it names a word that reads no source
5 constant PARSES-NO-TARGET               \ nothing follows the declarer
6 constant PARSES-COUNT                   \ the count is no number, or negative

\ ---- names: rows --------------------------------------------------------------
\ `names: W` states that W finds the word its top string operand ( ^u8 n )
\ names, so a string literal just before a call of W is a use of that word, at
\ the bytes between its quotes. The row is a trusted claim, never compared with
\ W's body; it marks W's symbol, so a redefinition drops it, an export carries
\ it, and a caller passing its own operand on declares its own row.
8 constant NAMES-NO-STRING                \ it names a word whose input row does not end in a string

: ANNOT-REC-SYM ( ^n -- n ) {: rec:^ :}
   rec REC-HOME drop {: p:str vis:n :}
   rec CK-REC-NAME$ {: t:str :}
   vis SYM-GLOBAL = IF t CHECKER-GLOBAL-SYM EXIT THEN
   p vis t CHECKER-PKG-SYM ;

: CTL-ADD-REC ( ^n n -- ) {: rec:^ flag:n :}
   rec ANNOT-REC-SYM {: sym:n :}
   sym sym CTL-FLAGS-SYM flag or
      sym CTL-MASKS-SYM NORET-ADD-SYM
   rec sym RECORD-CONTROL-AT! ;
: NOMINAL-ADD-REC ( ^n -- ) CTL-NOMINAL CTL-ADD-REC ;
\ Engine-build annotation, run immediately after a real registrar definition.
\ The dictionary's last record and its defining wordlist identify the binding;
\ neither the source spelling nor an active-package guess does.
: NOMINAL-PROVIDER ( -- )
   ndict@ 1- REC-AT NOMINAL-ADD-REC ;
\ The same annotation after a word that may move the source root (CTL-ROOTS).
: ROOT-MOVER ( -- )
   ndict@ 1- REC-AT CTL-ROOTS CTL-ADD-REC ;
\ The registrars above are found by name: a record's index holds only in the
\ process that made it, and a built hb numbers its records anew.
s" CHECKER-DEFRECORD" scope-find drop drop drop NOMINAL-ADD-REC
s" CHECKER-DEFLINEAR" scope-find drop drop drop NOMINAL-ADD-REC
;package
