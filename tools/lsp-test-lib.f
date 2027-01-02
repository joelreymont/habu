\ lsp-test-lib.f - the language server end to end: tools/lsp.f run as a
\ client runs it, with compatible cases sharing one child.
\ Run: bin/hb --load tools/lsp-test.f

\ How the server could fail, and the conversation that would show it:
\
\ Lifecycle
\ - initialize answers other than its capabilities: positions in utf-16, open
\   and close notifications, Full sync, workspace and document symbols,
\   references, rename with its prepare step, document highlights, document
\   links without resolve, full semantic tokens with their legend, the name
\   habu ............................................................. lifecycle
\ - shutdown answers other than a null result; exit after it exits other than
\   0 or writes to stderr ............................................ lifecycle
\ - a reply held until more input comes, or the end of input .. answers-at-once
\ - exit without shutdown exits 0, after initialize or as the first message
\   ............................................. exit-without-shutdown, exit-first
\ - input ending before exit exits 0 or says nothing ........ eof-before-exit
\ - input ending after shutdown exits other than 0 or says something
\   ...................................................... eof-after-shutdown
\ - a request before initialize served, or answered without its id; a
\   notification before it applied ........................ before-initialize
\ - initialize served twice ................................. initialize-twice
\ - a request after shutdown served; a notification after it applied
\   .......................................................... after-shutdown
\
\ Envelope
\ - an unknown request answered other than -32601; an unknown notification
\   answered ................................................. unknown-method
\ - an id not echoed byte for byte: 0, -7, 1.5e3, 30 digits, a string with
\   escapes, null ....................................................... ids
\ - a body that is not JSON, or empty, answered other than -32700 with id
\   null, or stopping the server .............................. body-not-json
\ - an array, a scalar, jsonrpc "1.0" or a method that is a number answered
\   other than -32600 with the id the message carries; a client's response
\   answered ................................................ invalid-request
\
\ Document sync
\ - open, change and close of a document: the close publishes anything but an
\   empty list for its URI ................................................ sync
\ - a URI matched or echoed as its JSON text instead of decoded (`\/`), or its
\   percent escapes decoded in the echo ................................... sync
\ - a document opened twice held twice, so two closes publish twice ...... sync
\ - a change or close of a document not open applied or silent; a URI that is
\   not a file URI opened; a change with a range applied under Full sync . sync
\ - params absent, of the wrong kind or with a version past a cell, or a URI
\   naming a path that holds a NUL, answered, applied or stopping the server,
\   each must log one line; params naming a member twice answered other than
\   -32600 with id null, or stopping the server ............... malformed-params
\
\ Framing
\ - a header form the transport takes rejected: a lower-case name, Content-Type
\   before and after, blanks and tabs around the value, leading zeros
\   ............................................................ frame-forms
\ - a framing fault survived or reported without its code: no Content-Length,
\   a line over LINE-CAP, a length over the maximum; each is its own
\   conversation ................................................... fault-*
\ - a request read before a framing fault not answered before the fault
\   stops the server ..................................... fault-after-request
\ - a 700 KB body, written in many pieces, rejected, cut or its document lost:
\   its last line's diagnostic proves the whole text checked ...... big-frame
\ - a closed stdout ending the server by SIGPIPE instead of exit 85 and the
\   throw that stopped it .................................... stdout-closed
\
\ Diagnostics, each checked against the test's own LSP-CHECK:VERIFY-BYTES of the
\ same text and path, whose packets, in order, must be the diagnostics' data
\ - an opened document's list not published with its version, or a diagnostic
\   whose range is not its packet's byte offsets in lines and UTF-16 units, or
\   whose severity, code, source, message or data is not the packet's
\   ...................................................... diagnostics-open
\ - a rejection after an undefined word not listed, or a definition that uses
\   the undefined one as declared listed ................... diagnostics-open
\ - a require of a file of the tree not resolved, or a changed document not
\   checked again .................................... diagnostics-require
\ - a change that came while another waited checked on its own, or a version
\   other than the newest published ................. diagnostics-supersede
\ - a definition whose effect names an unknown type and whose body an
\   undefined word given a packet at the type, or no E-UNDEFINED at the word
\   .................................................... diagnostics-one-rejection
\ - a TRUSTED: body's token the checker refuses not published at it
\   ....................................................... diagnostics-trusted
\ - a close publishing anything but an empty list without a version, or a
\   document opened and closed in one turn checked ...................... close
\ - a file the engine provides checked, or its list kept from the client
\   ........................................................ engine-provided
\ - a character counted in bytes instead of UTF-16 units ........ utf16-column
\ - a dependency's packets not published at its canonical file URI with
\   positions in its text on disk, its list not withdrawn once its packets are
\   gone, or published over the list of the open document that holds it
\   ............................................................. dependency
\ - a document whose check read a dependency not checked again once the
\   dependency is opened with other text, unsaved, or that check reading the
\   text on disk ....................................... dependency-open-edit
\ - a dependency's list not published again from disk once the document that
\   held it open closes ................................... dependency-close
\ - a watched disk dependency change not rechecking its open reader or
\   retracting the old dependency diagnostic ............ dependency-watched
\ - a previously missing target created on disk and announced by a watcher
\   leaving its open reader's missing-source diagnostic ... dependency-created
\ - a rejection only the loading document's context makes, in a dependency that is
\   open, or loaded through another file, not shown in that document's list at
\   its act that leads there, with the dependency's file and line
\   ..................................................... dependency-context
\ - a document whose check found no dependency not checked again once the
\   dependency opens, unsaved, or is saved ................ dependency-saved
\ - one not checked again once the dependency opens at the second path the
\   loader looked at ................................ dependency-second-path
\ - a dependency's list at its canonical URI kept once the client, naming it
\   through a symlink, opens it with other text, or a check reading the text
\   on disk in place of that one .......................... dependency-symlink
\ - a dependency two documents require withdrawn while one still does, not
\   published again by that one's check, or kept once neither does
\   ...................................................... dependency-shared
\ - one document's words seen by another's check ................ two-in-turn
\ - a check that ended without a verdict and wrote no packet leaving the list of
\   the text before, or a list or standard error that does not say how it ended
\   .................................................... incomplete, deadline
\ - the packets a check wrote before it ended with a status that is no
\   verdict not published, or the document not said rejected
\   ...................................................... incomplete-packets
\ - a definition never ended, at which the check ends, not said rejected, or
\   its rejection not published at it ............................... unended
\ - a definer with nothing after it, at which the check ends, not said
\   rejected, or the missing name not published at it ........... missing-name
\ - a packet placed at the name of the definition it rejects, a public word
\   of a private word's name, not published at that name, or the check not
\   going on past it .................................... duplicate-section
\ - a warning published with a severity other than 2 or not at the name of
\   the definition whose effect it did not record ............ not-recorded
\ - a bare use that names words of two used packages, or a global and a used
\   package's public word, in a body or a does> clause, not published at its
\   token as E-USING-AMBIGUOUS or E-USING-SHADOW-GLOBAL, or rejecting more
\   than its definition, so a later definition's packet goes unpublished
\   ................................ using-ambiguous, using-shadow, using-clause
\ - a duplicate definition, of the document's own word or of one a file it
\   requires defines, not published at the name defined again
\   ......................................... duplicate, duplicate-of-required
\ - a top-level word no scope defines not published at it as
\   E-UNDEFINED; what a word that parses its own input reads rejected; or a
\   check's stop at a word it cannot run not published there as a warning
\   ............................................................... top-level
\ - a top-level word given a cell its effect does not take not published at
\   it, or one whose dependency, open and unsaved, declares the effect judged
\   by the text on disk ..................................... top-level-effect
\ - a stored signature that does not parse, of a TRUSTED: that replaces a
\   colon definition `undefine` removed, not published as
\   E-BAD-STORED-SIGNATURE at its bad type ................. replaced-signature
\ - a signature note over two lines not published as its lines, the second
\   without the note's key ...................................... split-signature
\ - a name with two qualifiers, in a defer or in a definition whose body holds
\   an undefined word, given no E-BAD-QUALIFIED-RECORD at it, or the body it
\   keeps the load from reading given a packet
\   ....................................... malformed-record, malformed-rejected
\ - a body naming a word that only an evaluated text defines rejected
\   ....................................................... evaluated-definition
\
\ Workspace symbols
\ - a definition whose word holds the query, in an open document or a file one
\   requires, missing, or answered with another name, kind, package or range
\   than its line's, or at another URI than the one the client opened its
\   document by or its file's canonical one; a query compared with case
\   ........................................................ workspace-symbol
\ - a definition two open documents' checks reached listed twice, or one a
\   document's last check no longer retains still listed .... workspace-symbol
\ - a file two open documents' checks reached answered from the earlier check,
\   or not from the other once the later one's document closes
\   ........................................................ workspace-symbol
\ - params without a string query answered other than -32602 .. workspace-symbol
\ - a file a later check read with no definition left answered from an
\   earlier check, or still empty once the later one's document closes
\   .................................................. workspace-symbol-empty
\ - a duplicate declaration with a malformed effect published other than as
\   a duplicate, or listed beside the declaration retained before it
\   ................................................ workspace-symbol-retained
\ - a duplicate declaration with another effect, or with the
\   effect of the one before it, published other than as a duplicate or
\   listed; the declaration retained before it, a definition after it, a
\   rejected body whose signature the checker kept, or a declaration with a
\   malformed effect and none before it not listed
\   .............................................. workspace-symbol-redeclared
\ - a definition in a file a check reads twice listed twice
\   ........................................... workspace-symbol-reinclude
\ - an open document's definitions answered from another document's check,
\   or that check's definitions there placed other than where the open text,
\   which it read, places them; once the document closes, not where the file
\   on disk places them after that check runs again
\   ......................................... workspace-symbol-open-dependency
\ - a document in a directory whose name is 1, 2, 3 or 4 bytes long stopping the
\   server: its global words, two bytes each, put the empty package each of
\   their definition lines names at every even offset of the bytes the server
\   keeps them in, one of them where those bytes fill their room .. path-length-N
\ - a query after params nested past the 64 levels a cursor keeps inline not
\   read, so the request is rejected or stops the server ............ deep-params
\
\ Document symbols
\ - a definition the document's last completed check retained in it missing,
\   or answered other than as the flat SymbolInformation workspace symbols
\   give it: its name, kind and location at the document's URI over the
\   token that declared it; a definition of another open document or of a
\   file the document requires listed; a document with no definition answered
\   other than an empty list; a document not open, or params naming none,
\   answered other than -32602 ................................. document-symbol
\ - a request in the turn of a change answered before the check of the
\   changed text published, or still listing a definition the change removed;
\   a request with a change of its document read behind it answered other
\   than -32801, or that change not applied and checked after it; a client
\   whose initialize supports hierarchical document symbols answered other
\   than that flat list ........................... document-symbol-after-change
\ - a request after a change whose check did not complete answered with the
\   definitions of the text before it, which workspace symbols still list
\   ........................................................ incomplete-requests
\ - an open document's outline answered from a later check of another
\   document; with its file open again by another URI and other text, either
\   document's outline answered with the other's definitions or at the
\   other's URI
\   ......................................... workspace-symbol-open-dependency
\
\ Go to definition
\ - a use in an open document, at its first character or its last, or after a
\   character UTF-16 counts as one unit and UTF-8 as two bytes, not answered
\   with its declaring token's range at the URI the client opened the document
\   by; the character after a use, or a declaring token, answered with a
\   Location; a negative character answered other than -32602 .... definition
\ - a use of a dependency on disk only, its global or, qualified, its public
\   word, not answered with the declaring token's range in its text on disk
\   at its canonical file URI; the source-backed `require` that loads it,
\   whose file's index defers, answered with a Location
\   ........................................................ dependency-requests
\ - a use of a dependency open with lines inserted and swapped, unsaved, not
\   answered with its declaring token's range in the open text, which the
\   check read, at the URI the client opened it by .... dependency-open-requests
\ - a definition request after a missing loader target appears on disk
\   answering before its root is rechecked ..... definition-created-dependency
\ - a definition request after an unreadable loader target becomes readable
\   answering before its root is rechecked, or its root checked a third time
\   while the target stays as it is ........... definition-readable-dependency
\ - a use in a document whose file is open by another URI too not answered at
\   the URI the client opened the document by
\   ......................................... workspace-symbol-open-dependency
\ - a position in a document not open answered other than -32602
\   ................................................... definition-not-open
\ - a use asked about with the document's opening, answered before the check
\   it started published, or not with the declaration's
\   ................................................ definition-before-check
\ - a use asked about in the turn of a change that moved it and its
\   declaration, answered before the check of the changed text published, or
\   not with the declaration's new range ............. definition-after-change
\ - a use asked about after a change whose check did not complete answered
\   from the uses of the text before it, or the definitions of the last check
\   that completed not listed ............................ incomplete-requests
\ - a use of a primitive, in a body, at top level or ticked, not answered, by
\   definition and declaration, with its `EPRIM:` entry in its source; a use of
\   an engine word declared in source not answered with its declaration
\   there; either, after `undefine` and a definition of its spelling, not
\   answered with that definition ......................... definition-primitive
\ - a use of a primitive answered while the primitives' source is open with
\   other text, unsaved, whose entries no longer match the engine's, or not
\   answered from disk once it closes ................ definition-primitive-open
\ - with an engine file open, one of its declarations turned into a call that
\   keeps its spelling at the bytes the engine saved, a use of that word or of
\   another the file declares answered with a Location: the call defers the
\   file's whole index .................................. definition-engine-open
\ - a use of a SUMTYPE's generated constructor, qualified, not answered with
\   its VARIANT's name; a use of `create`, or of a word from an engine file
\   whose index a top-level dictionary call defers, answered with a Location;
\   a word from one with no such call not answered with its declaration
\   there, or answered with one once that file is open with other text
\   ......................................................... definition-sumtype
\ - a use of a word from an engine prefix file answered with a Location when
\   that file makes a top-level dictionary call, or once it is open with
\   other text, or not with its declaration there when it makes none
\   ................................................... definition-prefix-origin
\ - in a structure, a constant used or ticked, or a word ticked, before or
\   after a line whose word parses, not answered with its declaration;
\   BEGIN-STRUCTURE, +FIELD or END-STRUCTURE, or a token `char` or that word
\   parses, answered .................. definition-prefix-structure
\ - a definer's call whose operand declares a word of the same spelling
\   answered with that new word's declaration ......... definition-prefix-shadow
\
\ Hover
\ - a use, at its first character or its last, not answered with its
\   declaration's kind, word, effect, package, file relative to the working
\   directory and 1-based line as a fenced habu block, over the use .... hover
\ - a use of a dependency on disk, its global or, qualified, its public word,
\   not answered with its declaration there ............ dependency-requests
\ - a use of a dependency open with lines inserted and swapped, unsaved, not
\   answered with its declaration in the open text, which the check read
\   ................................................... dependency-open-requests
\ - a declaring token not answered with its definition, over it
\   ................................................................. hover
\ - a use of a word SCRATCH-BUFFER: made not answered with its definition
\   and its effect ( -- ^u8 ) ................................. hover-made
\ - a use of a word TYPED-BUFFER made not answered with its definition and
\   its effect ( n -- ^n ) ..................................... hover-made
\ - a use of either converter a DEFTYPE declares, both at its name's token,
\   in either case or package-qualified, not answered with that converter's
\   own definition ........................................ deftype-requests
\ - a comment, the space before a use or a stack comment answered other
\   than null ................................................ hover-none
\ - a client whose hovers take plain text answered other than with the
\   lines unfenced ...................................... hover-plaintext
\ - a position in a document not open answered other than -32602
\   ........................................................ hover-not-open
\ - a use asked about in the turn of a change that moved it and its
\   declaration answered before the check of the changed text, or not with
\   the declaration's new line ...................... hover-after-change
\
\ Document highlight
\ - a use, at its first character or its last, or the token declaring its
\   word, in an open document whose last check was verified, not answered
\   with that token and every use of the word in the document, each a Text
\   highlight over its range, the last after a character UTF-16 counts as one
\   unit and UTF-8 as two bytes; a token no use names not answered with
\   itself; the character after a use answered with any highlight; a negative
\   character answered other than -32602 ........................ highlight
\ - a use of either converter a DEFTYPE declares, both at its name's token,
\   in either case or package-qualified, answered with the other converter's
\   uses; that shared token, which selects neither word, answered other than
\   null .................................................. deftype-requests
\ - a use of a dependency on disk, its global or, qualified, its public word,
\   answered with its declaration, which is outside the document, or without
\   the use ............................................ dependency-requests
\ - a position in a document not open answered other than -32602
\   ..................................................... highlight-not-open
\ - a use asked about in the turn of a change that moved it and its
\   declaration answered before the check of the changed text published, or
\   from the uses of the text before it; a request with a change of its
\   document read behind it answered other than -32801
\   ..................................................... highlight-after-change
\ - a use in a document whose last check was rejected, or stopped at a
\   top-level word it does not run, answered other than null: neither verdict
\   says the check reported every use; go to definition at that byte not
\   answered from the same check .......................... unproved-requests
\ - a use asked about after a change whose check did not complete answered
\   other than null .................................... incomplete-requests
\ - a use of a word whose token, in a file included into two packages, or
\   again after `undefine`, declares the other's word too, answered other
\   than null: no use's spelling tells them apart ........ highlight-included
\ - a use of either of two words whose spellings differ only in case, which
\   one check declared at one token by reading its file twice, the file
\   changed on disk between the readings, answered other than null: Habu
\   compares names without case, so neither spelling tells them apart. No
\   conversation can change a file between a check's two readings of it
\   without racing the check, so this one runs the store and the highlight in
\   the test's own process, on the lines a verified check of such a race
\   stated .......................................... highlight-case-reread
\
\ Semantic tokens
\ - a word the last check bound in an open document not given one token over
\   each token declaring it and each use, in the order the tokens start, each
\   placed from the one before as LSP encodes them, typed function for a
\   word, variable for storage and variable readonly for a constant; the
\   string literal before a call of a word `names:` states not given its
\   token between its quotes, though the check publishes it after the call;
\   a character after one UTF-16 counts as one unit and UTF-8 as two bytes;
\   an EXPORT's operand not given the token of the word it is a use of; an
\   export's declaration, a use bound to it or a use of an engine word given
\   one ................................................... semantic-tokens
\ - the token at which a DEFTYPE declares both converters, neither word,
\   given one; a use of either, in either case or qualified, not a function
\   ...................................................... deftype-requests
\ - a use of a dependency on disk, its global or, qualified, its public word,
\   not typed by its declaration there .................. dependency-requests
\ - a document whose last check was rejected, or stopped at a top-level word
\   it does not run, not given the tokens of the words that check bound
\   ..................................................... unproved-requests
\ - tokens asked after a change whose check did not complete answered from
\   the check of the text before it ................... incomplete-requests
\
\ Declaration identities kept across checks: references states a use's
\ identity, but no reply states the store's groups, decls and uses whole,
\ which these cases compare. Each runs the store in the test's own process, on
\ the lines the test's own check of the text states
\ - an earlier check, replaced by its document's next one, changing a later
\   check's decls or uses: P:K and Q:K, from a file included into two
\   packages, each no longer naming its package and that package's decl's
\   visit, or their token no longer holding two decls ...... identities-remove
\ - a probe of a file on disk changing an open document's groups, decls or
\   uses while kept or once removed, or not keeping its use's identity
\   ....................................................... identities-probe
\
\ Completion
\ - a cursor in a body not answered, in a list that is not incomplete, with
\   the words of the document and of a dependency that would bind there, each
\   with its declared effect and the document's with its package, or with an
\   engine word's, without either, or with each converter of a DEFTYPE, which
\   share one token, with its own effect, qualified or not ...... completion
\ - a position in a document not open answered other than -32602
\   ................................................... completion-not-open
\ - a cursor asked about in the turn of a change not answered from the changed
\   text, or that text not checked after the answer ............. completion
\ - a completion publishing a list, or a rename applied after it in a document
\   whose check rejected it ............................ completion-rejected
\ - a bare prefix, or a package's name and an edge colon, answered without
\   a qualified spelling a qualified prefix offers there, or with another
\   detail .......................................................... completion
\ - a completion whose check did not complete answered other than with an empty
\   list, or its document not checked after it ......... completion-incomplete
\
\ Document links
\ - a loader of an open document whose file its last completed check read not
\   linked over its operand, after a character UTF-16 counts as one unit and
\   UTF-8 as two bytes, to the file's canonical file URI with no tooltip; one
\   whose file was held, the engine's or required before, linked otherwise
\   than there with a tooltip naming the file as hover does; a loader whose
\   file is not there linked ................................. document-link
\ - a loader's file open, through a symlink, not linked at the URI the client
\   opened it by, or linked there before it opened, or the document requiring
\   it not checked again once it opens ..................... document-link-open
\ - a document not open, or params naming none, answered other than -32602
\   .................................................. document-link-not-open
\ - links asked with the document's opening answered before the check it
\   started published ............................ document-link-before-check
\ - links asked in the turn of a change that moved a loader answered before
\   the check of the changed text, or not at its new place; asked with a
\   change read behind them, answered other than -32801
\   .............................................. document-link-after-change
\ - links asked after a change whose check did not complete answered from the
\   text before it, or from the loads that check reported
\   ................................................ document-link-incomplete
\
\ The files that reach a file
\ - asked of tools/lsp-workspace.f in the test's own process, over a fixture
\   tree: a file whose loads reach the file left out, or one whose loads do
\   not given; a file whose open text loads it but whose text on disk does
\   not left out, or a file loading one whose text on disk loads it but whose
\   open text does not given; a file that reaches it only through a file
\   outside the workspace left out, or that file given; a file under
\   .jj-ws.noindex/ given; the file itself not
\   given first, or given when neither the workspace nor an open document holds
\   it; a load of a file not there rejected; a file reached under two roots,
\   whose loads resolve against the root, walked under one; a file whose loader
\   names no literal path, or one there that cannot be read, not named with
\   its reason, or stopping the walk before a file it does not lie between;
\   a root that is not there not rejected, naming it; the requesting document
\   not given in its place by path when its loads do not reach the file, or
\   given twice when they do; asked again of another file over the same
\   graph, a file that reaches only the first given, or one that reaches the
\   other, under either root, left out ...................... workspace-reaching
\
\ References
\ - a use, at its first character or its last, or the token declaring its
\   word, in an open document whose check was verified, not answered with
\   every use of the word there, the declaration first when the request
\   includes it and only then; a primitive's use not answered with its `EPRIM:`
\   entry in its source and the use ................................. references
\ - a document not open answered other than -32602 ...... references-not-open
\ - params without context.includeDeclaration true or false, or with a
\   negative character, answered other than -32602 ................ references
\ - a file of a workspace folder whose loads reach the declaration, open or
\   on disk, directly, through another or through a file outside the
\   folders, left out; a same-spelled private word's uses listed; a folder
\   whose URI is not a file's not passed over; the declaration's file not
\   first or the rest not in the order of their paths; a warning sent when
\   every file is covered ................................ references-workspace
\ - P:K and Q:K from one included file, an EXPORT's operand and a use of
\   the export not each answered with its own word's uses, or the included
\   file, whose own check declares the global K at their token, and the
\   including file, whose other visit declares the other package's K there,
\   not named ........................................... references-identity
\ - the token a DEFTYPE's converters share answered other than -32803
\   naming the document; a use of either answered with the other's
\   .......................................................... deftype-requests
\ - a file whose check declares the word in two visits (include, undefine,
\   include) not named, or its uses listed ............... references-lifetimes
\ - a file of the folder whose check was rejected or deferred not named with
\   its verdict, its known uses omitted or the answer withheld; a request in
\   that document at a known use not answered with it and the warning, or at
\   an unresolved token given a guessed declaration ........ references-unverified
\ - a known use in a dependency outside the folder read by a partial check
\   omitted from the answer ........................ references-partial-dependency
\ - a queued edit of a file a rejected probe consumed answered from old bindings
\   ................................................. references-partial-edit
\ - an incomplete check after an edit answered -32801 from the old check's
\   source stamp, or run again for each request while nothing changes, or not
\   run again once another document opens ................ incomplete-requests
\ - two open aliases with different text treated as one source revision, or
\   ROOK's declaration and use placed at DUCK's URI .. references-open-alias
\ - a resolved use in an open rejected document rejected without its known
\   locations and warning ....................... references-rejected-selection
\ - a file whose loads discovery cannot find not named with its reason
\   ................................................ references-undiscoverable
\ - a file on disk whose loads reach the declaring document, open a line
\   down and unsaved, named, or its uses not listed ...... references-unsaved
\ - a declaring file moved on disk since the requesting check read it
\   not refreshed before the request's answer .............. references-stale
\ - the same when it changed only after the declaration, its span unchanged
\   ...................................................... references-digest
\ - a use in the requesting document still bound to a removed declaration
\   once its loads on disk no longer reach it ........... references-requester
\ - an empty workspaceFolders not winning over rootUri
\   .................................................. references-folders-empty
\ - a use in a file that is no subject, read by a subject's check: in the
\   folder, reached under another root than its own, or above it and open,
\   its own check rejected; not listed, or the file named
\   ....................................................... references-reaching
\ - a use in a file that loads nothing, read by the declaring document's
\   check, in the folder or above it, not listed, or the file named
\   ....................................................... references-fragment
\ - a use whose token another file's check, which does not reach the
\   declaration, binds to another word, not listed, or its file not named
\   ....................................................... references-conflict
\ - a shared use that another check binds to an engine word or primitive
\   not listed for the declaration, or its file not named
\   .......................................................... references-engine
\ - a file whose check read the declaring file but declares the word there
\   only into another package, binding its uses to that, not named, or its
\   use listed ............................................. references-package
\ - a file whose check includes the declaring file twice, declaring the
\   word at its token in one visit and another package's word there in the
\   other, not named, or its use of the word not listed ..... references-visits
\ - a word named in a string literal before a call of a word a names: clause
\   declares, the file's own or the engine's XREF-FIND, not listed among
\   its uses at the bytes between the quotes ................. references-named
\ - a check of a file on disk for its uses leaving its lines in the store
\   once its gather returns or throws, in the test's own process, since no
\   conversation can make a gather throw .................. references-probe
\ - a primitive's use, in files of the folder open, unsaved or on disk, not
\   answered with every use that binds the primitive, its entry in its source
\   first when the request includes the declaration; a use of a later
\   definition of its spelling listed; an elaborated primitive's use not
\   answered with its `ELAB:` entry; prepareRename or rename of a primitive
\   answered other than -32803 ............................ references-primitive
\ - a primitive whose entry spells its name in capitals not matched to the
\   checker's lower-case binding, so a use another file's check gathers is
\   left out .................................... references-primitive-uppercase
\ - a file that redefines the primitive, a rejected one with no use of it or
\   one loading an unsaved open dependency, among lanes checked at once,
\   answered otherwise than a serial gather would: a location lost, added or
\   out of order, or the rejected file not the one the warning names
\   .................................................. references-primitive-wave
\ - a file whose check ends without a verdict losing the uses of the other
\   files in its batch, or of a later file, or putting them out of order; it
\   not named incomplete .................... references-primitive-batch-failure
\ - with the primitives' source open with other text, unsaved, a primitive's
\   uses left out, or the declaration, asked for, given, or no warning naming
\   that source as unable to place it; asked without the declaration, the
\   source not named engine-provided ....... references-primitive-source-changed
\ - in the primitives' source, open, an entry's name, at its first character or
\   just after its last, not answered as a use of the primitive is, with the
\   source named engine-provided, or the byte before it answered with any
\   location; a later entry of an overloaded primitive not answered as its
\   first entry is ............................ references-primitive-declaration
\ - a rejected file's known use of a primitive left out, the file not named
\   rejected, or the primitive's entry left out because a file is not covered
\   .............................................. references-primitive-coverage
\ - a primitive's use in a file that another file's check, including it
\   into a package, binds to that package's word, left out, or the file not
\   named for that other binding ................. references-primitive-conflict
\ - an engine word declared in source, used in files of the folder open or
\   on disk, not answered with every use, its declaration there first when
\   the request includes it; that declaration, asked at in its source open,
\   as is or moved a line down, not answered so, with the source named
\   engine-provided, or go to definition not answered from the open text; a
\   same-spelled package word's use listed; prepareRename or rename answered
\   other than -32803 ......................... references-source-backed-builtin
\ - with that source open: its spelling at the declaration's saved byte as a
\   use, the declaration given, or no warning naming the source as unable to
\   place it, or that use, asked at, answered with any location; go to
\   definition answered with a Location once the word is retired or replaced,
\   its declaration rejected or parsed by another word, or the file deferred
\   or holding an opaque call, a replaced definer, an unended definition or
\   string, an unbalanced `;using` or more usings than the checker holds, or
\   a replaced declaration asked at answered with any location; a declaration
\   before a rejected cast or TRUSTED:, after a rejected one, or by TRUSTED:,
\   not answered by go to definition .......... references-source-backed-builtin
\ - an image word from an engine file whose index a top-level require
\   defers: its known uses left out, its declaration given, or the file not
\   named as unable to place it; one from a file of declarations only, closed
\   or open and moved, not answered with its declaration there and its uses;
\   a use of WORDS given a Location; a declaration with a trusted does>, whose
\   clause the scan skips, answered with the image's word, or a checked one
\   not answered with itself .................... references-source-backed-other
\
\ Rename
\ - a use at its first character or its last, a qualified use asked on its
\   qualifier, or the token declaring a word qualified into another wordlist
\   (Q:Y), in an open document whose check was verified, not answered with
\   the range of the token's tail, the bytes after its qualifier's colon,
\   which a rename edits; whitespace answered other than null
\   ............................................................ rename-prepare
\ - a use of a DEFTYPE converter, whose declaring token spells the type and
\   not the converter, or a use in a document whose check was rejected,
\   answered other than -32803 naming the file; a document not open answered
\   other than -32602 .......................................... rename-prepare
\ - a SUMTYPE variant's name, or a use of its generated constructor,
\   answered by prepareRename or rename other than -32803 ....... rename-sumtype
\ - a word an ordinary definer spelled VARIANT creates, asked at its
\   declaring operand, rejected, or not renamed there and at its use
\   ..................................................... rename-variant-definer
\ - a use in a document whose check was deferred, which did not cover the
\   whole file, answered by prepareRename or rename other than -32803 naming
\   the file ................................................. rename-unverified
\ - a use at its first character or its last, a qualified use asked on its
\   qualifier, or the token declaring a word qualified into another wordlist
\   (Q:Y), in an open document whose check was verified, not answered with
\   the changes that write the new name over the tail of the declaring token
\   and of each use, a qualifier kept; whitespace answered other than null
\   .................................................................... rename
\ - newName missing or not a string answered other than -32602; empty, or
\   holding a space, a control byte, a colon, a quote or a backslash,
\   answered other than -32803, or once the document is checked
\   .................................................................... rename
\ - a file of a workspace folder whose loads reach the declaration, open or
\   on disk, not edited, or under another URI than references gives; the
\   declaration's file not first or the rest not in the order of their paths
\   .......................................................... rename-workspace
\ - a file of the folder whose loads discovery cannot find not named, with
\   its reason as references' warning gives it, in a -32803 applying no edit
\   .......................................................... rename-uncovered
\ - a declaration in a file outside every workspace folder and open in no
\   document, or a use in such a file a file of a folder loads, not edited,
\   or under another URI than references gives ................. rename-outside
\ - a use references-reaching lists not edited, or under another URI than
\   references gives .......................................... rename-reaching
\ - a use references-fragment lists not edited ................ rename-fragment
\ - a use references-conflict names edited, or no -32803 naming its file; a
\   file that loads it, not verified and read by no verified check, not named
\   with its verdict in a -32803, or a file that loads nothing and that a
\   verified check read named for its own rejected check ...... rename-conflict
\ - a shared use bound to an engine word or primitive in another check
\   edited, or no -32803 naming its file ......................... rename-engine
\ - a declaring token that a check of a file including it into a package
\   declares as that package's word edited, or no -32803 naming that file,
\   on disk or open ............................................ rename-package
\ - a declaring token that a check of a file including it twice declares
\   as the word in one visit and as a package's word in the other edited,
\   or no -32803 naming that file ............................... rename-visits
\ - a use of an EXPORT, the EXPORT's operand, or the word it exports while a
\   file on disk exports it, answered other than -32803 naming the file that
\   exports it; prepareRename at the use answered other than -32803
\   ............................................................. rename-export
\ - a word named in a string literal before a call of a word a names: clause
\   declares, in a body or at top level, not edited between the quotes, or a
\   qualified one beyond its tail, beside the declaration and a body use;
\   asked at the literal, answered other than the same edits; a new name
\   with a colon first or last not written where no use is qualified, or
\   answered other than -32803 where one is ...................... rename-named
\ - a declaring file open with lines added above its declaration, unsaved,
\   not edited where its open text holds the declaration .......... rename-open
\
\ Cancellation
\ - a request with a cancel of it read behind it answered other than -32800,
\   the first of two completions ........................... cancel-completion
\ - a hover cancelled by its string id spelt another way served
\   ............................................................. cancel-hover
\ - a completion with a change of its document read behind it answered other
\   than -32801, or the change not applied and checked after it
\   ......................................................... content-modified
\ - a cancel of an id answered, never sent, of another kind or of a message
\   that is not a request answered, or cancelling a request ..... cancel-stray
\ - a request held when shutdown is read not answered first, a cancel of it
\   read past shutdown not counted, or a request after shutdown answered other
\   than -32600 .............................................. cancel-shutdown
\ - a malformed close read behind a definition request stopping the server
\   before its reply or not being logged when served ... definition-before-check
\ - a cancel of a references request, read between the checks of the files it
\   gathers from, not answered -32800 before the next check begins
\   ......................................................... references-cancel
\ - a change of an open document a references request gathers from, read
\   between its checks, not answered -32801 before the next check begins, or
\   the change applied before that answer or not checked after it
\   ....................................................... references-modified
\ - a queued unrelated open making references fail content-modified
\   ...................................................... references-unrelated
\ - a change of an open document a rename gathers from, read between its
\   checks, not answered -32801 before the next check begins, or the change
\   applied before that answer or not checked after it ........ rename-modified
\ - another request and the end of the input, or a framing fault, read by a
\   references request between its checks: either request left unanswered,
\   or the server not stopped once both are answered
\   ........................................... references-eof, references-fault
\ - a references request answered with another id once a 700 KB message read
\   between its checks moved the messages held ............ references-growth
\ - a definition request answered with another id once a 700 KB message read
\   after its first check moved the messages held .......... definition-growth
\
\ Not proven here: a packet line that is not JSON, that names no file, or that
\ names its file by a relative path, goes to stderr, but the checker writes
\ none of them - every packet names its file, by the canonical absolute path
\ the load gave it - so no conversation can make one. Nor can one make a check
\ outlast LSP-CHECK's deadline.
\
\ An isolated conversation is written to the server's stdin whole, and the
\ input then ends; its stdout, stderr and exit code are read after. The replies
\ come in the order of the messages they answer. The rest run over pipes the
\ test holds: answers-at-once keeps the input open, stdout-closed closes the
\ output first, and the checked cases are held turn by turn, the messages of a
\ turn written together once the server has answered the last and every publish
\ read as it comes, since the server checks a document only when no input
\ waits; references-eof and references-fault end their input before exit, and
\ what the server writes after is read once it ends. The directory the test
\ prints after `artifact:` keeps each case's input, output and stderr byte for
\ byte, plus the fixtures. `exits` records each process exit. A shared session
\ also has SESSION.trace.in, .trace.out and .trace.err for the full exchange;
\ rerun the driver for the same timed turns with fresh fixtures.
\
\ What a conversation proves is what the server writes and how it exits, and
\ none of that changes when the host is busy, so no wait in a conversation has
\ a clock: a conversation waits for its server however long it runs, compiling
\ its own source on a starved host included. A server that hangs is named by
\ its WAIT line.
\
\ The refs-halt cases test the input that comes while a request checks the
\ files it gathers from. The documents are opened and the request asked in one
\ turn, so each waits for a check when the request is served: d.f's check is
\ the request's turn, and the request then checks each text itself. Those
\ checks publish nothing: a document's list comes only from its own check, a
\ turn after the answer. So each conversation writes its next turn once it
\ hears d.f's list, which the request's own turn publishes. The request's
\ first references check is held by the gate its server checks through until
\ the case releases it: once its next turn is in the pipe, a streamed turn once
\ begun, since the server reads a message begun whole, and once its input has
\ ended when the turn ends it. So the request reads that turn before the check
\ is over however late the test writes it.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/test/assert.f
require tools/lsp-check.f
require src/lib/test/ending.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/byte-buffer.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/source.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/ffi-abi.f
require src/lib/engine-candidate.f
require src/lib/uri.f
require src/lib/content-length.f
require src/lib/json.f
require src/lib/json-rpc.f
require tools/check-verify-core.f
require tools/lsp-docs.f
require tools/lsp-text.f
require tools/lsp-defs.f
require tools/lsp-highlight.f
require tools/lsp-workspace.f
require tools/lsp-core.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/time.f

package LSP-TEST
using BUF

\ ---- storage ------------------------------------------------------------------

$10000 constant OUT-CAP
$1000 constant ERR-CAP
32000 constant BIG-LINES                 \ big-frame's document, 22 bytes a line escaped
512 constant PIPE-ATOM                   \ PIPE_BUF: the room POLLOUT promises a writer

OUT-CAP SPAN-BUFFER: OUT-SPAN
ERR-CAP SPAN-BUFFER: ERR-SPAN
variable OUT-LEN                         \ the bytes the server wrote to stdout,
variable OUT-AT                          \ of them the bytes read as frames,
variable ERR-LEN                         \ and the bytes it wrote to stderr

create LABEL-B HDR-BYTES allot           \ the conversation's name
create SESSION-B HDR-BYTES allot         \ the initialized process's name
create IN-B HDR-BYTES allot              \ its input
create WANT-B HDR-BYTES allot            \ the stderr it must write
TYPED-VARIABLE MSG-TEXT ^VEC:vector<u8>  \ a message, a reply or a line being composed
create PAR-B HDR-BYTES allot             \ a notification's params
create DIR-B HDR-BYTES allot             \ the artifact directory
create EXP-B HDR-BYTES allot             \ a publish expected
create PATH-B HDR-BYTES allot            \ a document's path
create TXT-B HDR-BYTES allot             \ a generated document
create BESIDE-B HDR-BYTES allot          \ the canonical path of the document open
create BESIDE-TEXT-B HDR-BYTES allot     \ beside the test's check, and its text

TYPED-VARIABLE IN-W fd                   \ a held conversation's ends of the server's stdin,
TYPED-VARIABLE OUT-R fd                  \ stdout
TYPED-VARIABLE ERR-R fd                  \ and stderr,
TYPED-VARIABLE OUT-OPEN bool             \ whether its stdout end is still open,
variable SENT                            \ and the bytes of its input written

PATH-CAP 3 * 7 + SPAN-BUFFER: URI-SPAN  \ a file URI: file:// and each byte escaped
TYPED-VARIABLE HL-W JSON:writer    \ a highlight written in this process
TYPED-VARIABLE SHARED? bool                \ a case uses the initialized session
TYPED-VARIABLE WORKSPACE? bool             \ shared cases use one fixed root
TYPED-VARIABLE SESSION-INIT [ -- ]
TYPED-VARIABLE SESSION-CASES [ -- renders nominal roots ]
32 constant OPEN-CAP
create OPEN-PATHS OPEN-CAP PATH-CAP * allot
OPEN-CAP TYPED-BUFFER OPEN-LENS n
variable OPEN-N

: READY ( ^a -- )  256 N>BLEN INIT ;
: BYTES+ ( str ^a -- )  {: s:str buf:^ :}  s STR:DATA s STR:LEN N>BLEN buf APPEND-SPAN ;
: BYTES! ( str ^a -- )  {: s:str buf:^ :}  s STR:DATA s STR:LEN N>BLEN buf REPLACE ;

: LABEL$ ( -- str )  LABEL-B SPAN$ BLEN>N >str ;
: SESSION$ ( -- str )  SESSION-B SPAN$ BLEN>N >str ;
: IN$ ( -- str )  IN-B SPAN$ BLEN>N >str ;
: WANT$ ( -- str )  WANT-B SPAN$ BLEN>N >str ;
: MSG$ ( -- str )  MSG-TEXT @ VEC:BYTES ;
: PAR$ ( -- str )  PAR-B SPAN$ BLEN>N >str ;
: DIR$ ( -- str )  DIR-B SPAN$ BLEN>N >str ;
: IN+ ( str -- )  IN-B BYTES+ ;
: WANT+ ( str -- )  WANT-B BYTES+ ;
: MSG+ ( str -- )  MSG-TEXT @ VEC:APPEND ;
: MSG-CLEAR ( -- )  MSG-TEXT @ 0 VEC:RESIZE ;
: PAR+ ( str -- )  PAR-B BYTES+ ;
: EXP$ ( -- str )  EXP-B SPAN$ BLEN>N >str ;
: EXP+ ( str -- )  EXP-B BYTES+ ;
: TXT$ ( -- str )  TXT-B SPAN$ BLEN>N >str ;
: OUT$ ( -- str )  OUT-SPAN SPAN:$ STR:DATA OUT-LEN @ >str ;
: ERR$ ( -- str )  ERR-SPAN SPAN:$ STR:DATA ERR-LEN @ >str ;

: INT$ ( n -- str )  SB-RESET FMT:SB-INT SB$ ;

\ ---- the input ----------------------------------------------------------------

: HEAD$ ( n -- str )
   SB-RESET
   s" Content-Length: " SB-APPEND
   FMT:SB-U
   s\" \r\n\r\n" SB-APPEND
   SB$ ;

\ The body must not live in SB, where the header is built.
: FRAMED ( str -- )
   {: s:str :}
   s STR:LEN HEAD$ IN+
   s IN+ ;

\ A body framed in another header form: BEFORE, the length, AFTER, the body.
: FORM ( str str str -- )
   {: s:str b:str c:str :}
   b IN+
   s STR:LEN INT$ IN+
   c IN+
   s IN+ ;

: ASK$ ( str str -- str )
   {: id:str m:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"method\":\"" MSG+ m MSG+ s\" \"}" MSG+
   MSG$ ;

: ASK ( str str -- )  ASK$ FRAMED ;

: TELL$ ( str str -- str )
   {: m:str p:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"method\":\"" MSG+ m MSG+ s\" \"" MSG+
   p STR:LEN 0 > if s\" ,\"params\":" MSG+ p MSG+ then
   s" }" MSG+
   MSG$ ;

: TELL ( str str -- )  TELL$ FRAMED ;

\ The client takes hovers in Markdown, as hover-plaintext's does not.
: INITIALIZE$ ( -- str )
   s\" {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{\"textDocument\":{\"hover\":{\"contentFormat\":[\"markdown\",\"plaintext\"]}}}}}" ;

: INITIALIZE ( -- )  INITIALIZE$ FRAMED ;
: SESSION-INITIALIZE ( -- )  SHARED? @ 0= if INITIALIZE then ;
: SHUTDOWN ( -- )  s" 2" s" shutdown" ASK ;
: EXIT-NOTE ( -- )  s" exit" s" " TELL ;

: SIGN-OFF ( -- )
   SHUTDOWN
   EXIT-NOTE ;

: URI-A ( -- str )  s\" \"file:///habu-lsp-test/a.f\"" ;
: URI-B ( -- str )  s\" \"file:///habu-lsp-test/a%20b.f\"" ;

: OPEN-PARAMS ( str str str -- )
   {: u:str v:str t:str :}
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ u PAR+
   s\" ,\"languageId\":\"habu\",\"version\":" PAR+ v PAR+
   s\" ,\"text\":" PAR+ t PAR+ s" }}" PAR+ ;

: CHANGE-PARAMS ( str str -- )
   {: u:str c:str :}
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ u PAR+
   s\" ,\"version\":2},\"contentChanges\":" PAR+ c PAR+ s" }" PAR+ ;

: OPEN-DOC ( str -- )
   s" 1" s\" \": A ( -- ) ;\\n\"" OPEN-PARAMS
   s" textDocument/didOpen" PAR$ TELL ;

\ Two whole texts, the last one the document's.
: CHANGE-DOC ( str -- )
   s\" [{\"text\":\"x\"},{\"text\":\": B ( -- ) ;\\n\"}]" CHANGE-PARAMS
   s" textDocument/didChange" PAR$ TELL ;

\ A change of a range, which Full sync never sends.
: RANGE-CHANGE ( str -- )
   s\" [{\"range\":{\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":0,\"character\":1}},\"text\":\"y\"}]"
   CHANGE-PARAMS
   s" textDocument/didChange" PAR$ TELL ;

: CLOSE-DOC ( str -- )
   {: u:str :}
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ u PAR+ s" }}" PAR+
   s" textDocument/didClose" PAR$ TELL ;

\ The workspace session reuses one root: the first path component names the
\ case and is dropped. Its live tree moves into that case's artifact afterward.
: FIXTURE ( str -- str )
   {: s:str :}
   DIR$ PATH-B BYTES!
   SHARED? @ if
      s" /" PATH-B BYTES+
      WORKSPACE? @ if s" workspace" else LABEL$ then PATH-B BYTES+
   then
   s" /" PATH-B BYTES+
   SHARED? @ WORKSPACE? @ and if
      s s" /" STR:FIND-SUB MATCH option
         none OF s ENDOF
         some OF {: cut:idx :} s STR:DATA cut IDX>N 1+ + s STR:LEN cut IDX>N 1+ - >str ENDOF
      ;MATCH
   else s then PATH-B BYTES+
   PATH-B SPAN$ BLEN>N >str ;

: IN-TREE ( str -- str )
   {: s:str :}
   SOURCE-ROOT:CWD$ PATH-B BYTES!
   s" /" PATH-B BYTES+
   s PATH-B BYTES+
   PATH-B SPAN$ BLEN>N >str ;

: A-PATH ( -- str )  s" a.f" FIXTURE ;
: B-PATH ( -- str )  s" b.f" FIXTURE ;

: URI-OF ( str -- str )
   URI-SPAN URI:PATH>FILE {: n:n :}
   URI-SPAN SPAN:$ STR:DATA n >str ;

: URI+ ( str -- )
   URI-OF {: a:str :}
   s\" \"" PAR+ a PAR+ s\" \"" PAR+ ;

\ The byte at A as JSON string text, in PAR: a quote, a backslash and LF
\ escaped; the texts here hold no other control byte.
: ESCAPED+ ( ^u8 -- )
   {: a:^ :}
   a c@ {: c:n :}
   c 10 = if s" \n" PAR+ exit then
   c 34 = if s\" \\\"" PAR+ exit then
   c 92 = if s" \\" PAR+ exit then
   a 1 >str PAR+ ;

: TEXT+ ( str -- )
   {: s:str :}
   s\" \"" PAR+
   s STR:LEN 0 ?do s STR:DATA i + ESCAPED+ loop
   s\" \"" PAR+ ;

: OPEN-AT ( n -- ^u8 )  PATH-CAP * OPEN-PATHS + ;
: OPEN-PATH ( n -- str )
   dup OPEN-AT swap OPEN-LENS @ >str ;

: OPEN-ADD ( str -- )
   SHARED? @ 0= if drop exit then
   {: p:str :}
   OPEN-N @ OPEN-CAP < p STR:LEN PATH-CAP <= and 0= if E-TBL-BOUNDS throw then
   OPEN-N @ {: idx:n :}
   p STR:DATA idx OPEN-AT p STR:LEN BYTE-COPY
   p STR:LEN idx OPEN-LENS !
   1 OPEN-N +! ;

: OPEN-REMOVE ( str -- )
   SHARED? @ 0= if drop exit then
   {: p:str :}
   OPEN-N @ 0 ?do
      i OPEN-PATH p STR:= if
         OPEN-N @ 1- {: last:n :}
         i last <> if
            last OPEN-AT i OPEN-AT last OPEN-LENS @ BYTE-COPY
            last OPEN-LENS @ i OPEN-LENS !
         then
         -1 OPEN-N +!
         unloop exit
      then
   loop ;

: OPENS ( str str n -- )
   {: p:str t:str v:n :}
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ p URI+
   s\" ,\"languageId\":\"habu\",\"version\":" PAR+ v INT$ PAR+
   s\" ,\"text\":" PAR+ t TEXT+ s" }}" PAR+
   s" textDocument/didOpen" PAR$ TELL
   p OPEN-ADD ;

: CHANGES ( str str n -- )
   {: p:str t:str v:n :}
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ p URI+
   s\" ,\"version\":" PAR+ v INT$ PAR+
   s\" },\"contentChanges\":[{\"text\":" PAR+ t TEXT+ s" }]}" PAR+
   s" textDocument/didChange" PAR$ TELL ;

: NAMING ( str -- )
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ URI+ s" }}" PAR+ ;

: SAVES ( str -- )  NAMING s" textDocument/didSave" PAR$ TELL ;
: CLOSE-WIRE ( str -- )  NAMING s" textDocument/didClose" PAR$ TELL ;
: CLOSES ( str -- )
   dup CLOSE-WIRE
   OPEN-REMOVE ;

: WATCHES ( str -- )
   PAR-B CLEAR
   s\" {\"changes\":[{\"uri\":" PAR+ URI+
   s\" ,\"type\":2}]}" PAR+
   s" workspace/didChangeWatchedFiles" PAR$ TELL ;

\ ---- the stderr expected ------------------------------------------------------

: IGNORED-HEAD ( str n -- )
   {: m:str code:n :}
   s\" lsp: ignored \"" WANT+ m WANT+ s\" \": throw " WANT+
   code INT$ WANT+ ;

: IGNORED ( str n -- )  IGNORED-HEAD s\" \n" WANT+ ;

\ The line of a throw that carried the reader's text W.
: IGNORED-WHY ( str n str -- )
   {: m:str code:n w:str :}
   m code IGNORED-HEAD s" : " WANT+ w WANT+ s\" \n" WANT+ ;

: STOPPED ( n -- )
   s" lsp: stopped by throw " WANT+ INT$ WANT+ s\" \n" WANT+ ;

: CUT-SHORT ( -- )  s\" lsp: input ended before exit\n" WANT+ ;

: UNAPPLIED ( str str n -- )
   {: m:str p:str code:n :}
   m p TELL
   m code IGNORED ;
: UNAPPLIED-WHY ( str str n str -- )
   {: m:str p:str code:n w:str :}
   m p TELL
   m code w IGNORED-WHY ;

\ The line about the check of the document at PATH, these words after its URI,
\ then the prose of the test's own check, ended by LF.
: SAID ( str str -- )
   {: p:str w:str :}
   s" lsp: " WANT+ p URI-OF WANT+ s" : " WANT+ w WANT+ s\" \n" WANT+
   LSP-CHECK:VERIFY-LOG$ {: log:str :}
   log STR:LEN 0= if exit then
   log WANT+
   log STR:DATA log STR:LEN + 1- c@ 10 <> if s\" \n" WANT+ then ;

\ The lines about a check that completed with this verdict: none unless the
\ test's own check wrote prose.
: COMPLETED ( str str -- )
   LSP-CHECK:VERIFY-LOG$ STR:LEN 0= if drop drop exit then
   SAID ;

\ ---- the check gate ------------------------------------------------------------

\ Every server spawns its checks on check-gate/gate, which runs the engine with
\ the same arguments. A references check (--of) first reads check-gate/release,
\ a FIFO the test holds open from HOLD-REFS, so it waits there until RELEASE.
\ RELEASE unlinks the FIFO before it closes the test's end, so no later check
\ opens it and the waiting one reads its end. While check-gate/unrun exists the
\ gate reads its stdin to the end and exits 89 without running the engine.
\ While check-gate/incomplete exists, a check whose arguments or stdin hold its
\ text, any check when it is empty, runs the engine without exec, then kills
\ itself.

PROCESS-SYMBOLS
FUNCTION: MKFIFO-CALL mkfifo ( ^u8 n -- i32 ) ;FUNCTION

384 constant FIFO-MODE                   \ 0600
TYPED-VARIABLE REFS-HELD? bool           \ the gate holds references checks
TYPED-VARIABLE GATE-W fd                 \ the test's end of the gate's FIFO

: GATE-PATH ( str -- str )
   {: s:str :}
   DIR$ PATH-B BYTES!
   s" /check-gate/" PATH-B BYTES+
   s PATH-B BYTES+
   PATH-B SPAN$ BLEN>N >str ;

\ The text in single quotes, each quote in it written '\''.
: QUOTED+ ( str -- )
   {: s:str :}
   s" '" TXT-B BYTES+
   s STR:LEN 0 ?do
      s STR:DATA i + 1 >str {: c:str :}
      c s" '" STR:= if s" '\''" else c then TXT-B BYTES+
   loop
   s" '" TXT-B BYTES+ ;

: GATE-TEXT ( -- )
   ENGINE-CANDIDATE:PATH$ {: hb:str :}
   TXT-B CLEAR
   s\" #!/bin/sh\nexport HABU_UNDER_TEST=" TXT-B BYTES+ hb QUOTED+
   s\" \nd=${0%/*}\ncase \" $* \" in *\" --of \"*)\n" TXT-B BYTES+
   s\"    { read -r _ < \"$d/release\"; } 2>/dev/null ;;\nesac\n"
   TXT-B BYTES+
   s\" if [ -e \"$d/unrun\" ]; then\n   cat >/dev/null\n   exit 89\nfi\n"
   TXT-B BYTES+
   s\" end=\nif [ -e \"$d/incomplete\" ]; then\n   end=1\n" TXT-B BYTES+
   s\"    if [ -s \"$d/incomplete\" ]; then\n      m=$(cat \"$d/incomplete\")\n"
   TXT-B BYTES+
   s\"       case \" $* \" in *\"$m\"*) ;;\n      *) cat >\"$d/stdin.$$\"\n"
   TXT-B BYTES+
   s\"          grep -qF -f \"$d/incomplete\" \"$d/stdin.$$\" || end=\n"
   TXT-B BYTES+
   s\"          exec <\"$d/stdin.$$\"\n         rm -f \"$d/stdin.$$\" ;;\n"
   TXT-B BYTES+
   s\"       esac\n   fi\nfi\n" TXT-B BYTES+
   s\" if [ -n \"$end\" ]; then\n   " TXT-B BYTES+
   hb QUOTED+ s\"  \"$@\"\n   kill -KILL $$\nfi\nexec " TXT-B BYTES+
   hb QUOTED+ s\"  \"$@\"\n" TXT-B BYTES+ ;

\ Written once, before the first server starts.
: WRITE-GATE ( -- )
   s" " GATE-PATH FS:MAKE-DIR
   GATE-TEXT
   s" gate" GATE-PATH TXT$ FS:WRITE-ALL
   s" gate" GATE-PATH FS:CHMOD-X ;

: HOLD-REFS ( -- )
   s" release" GATE-PATH FS:>PATHZ FIFO-MODE MKFIFO-CALL
   0 <> if E-FS-IO throw then
   s" release" GATE-PATH FS:OPEN-RDWR-NOFOLLOW GATE-W !
   true REFS-HELD? ! ;

: INCOMPLETE-ON ( -- )  s" incomplete" GATE-PATH s" " FS:WRITE-ALL ;

\ Only a check whose stdin holds the text ends incomplete.
: INCOMPLETE-FOR ( str -- )
   TXT-B BYTES!
   s" incomplete" GATE-PATH TXT$ FS:WRITE-ALL ;

: UNRUN-ON ( -- )  s" unrun" GATE-PATH s" " FS:WRITE-ALL ;

: MARKER-OFF ( str -- )
   GATE-PATH {: p:str :}
   p FS:EXISTS? 0= if exit then
   p FS:REMOVE-FILE ;

: INCOMPLETE-OFF ( -- )  s" incomplete" MARKER-OFF  s" unrun" MARKER-OFF ;

\ The markers go too, so a case that throws leaves none.
: RELEASE ( -- )
   INCOMPLETE-OFF
   REFS-HELD? @ 0= if exit then
   false REFS-HELD? !
   [: s" release" GATE-PATH FS:REMOVE-FILE ;]
   [: GATE-W @ FD>N close ;] finally ;

\ ---- running the server -------------------------------------------------------

: CONVERSATION ( str -- )
   LABEL-B BYTES!
   IN-B CLEAR
   WANT-B CLEAR
   0 OUT-LEN !
   0 OUT-AT !
   0 ERR-LEN ! ;

: STAGED ( -- str )
   ENGINE-CANDIDATE:PATH$
   s" --load" PROC-ARGV+
   s" tools/lsp.f" PROC-ARGV+
   s" HABU_UNDER_TEST" s" gate" GATE-PATH PROC-ENV+
   PROC-ENV-INHERIT-MISSING ;

: ARTIFACT$ ( str -- str )
   {: x:str :}
   SB-RESET
   DIR$ SB-APPEND s" /" SB-APPEND LABEL$ SB-APPEND x SB-APPEND
   SB$ ;

: ARCHIVE-STREAMS ( -- )
   s" .in" ARTIFACT$ IN$ FS:WRITE-ALL
   s" .out" ARTIFACT$ OUT$ FS:WRITE-ALL
   s" .err" ARTIFACT$ ERR$ FS:WRITE-ALL ;

: ARCHIVE ( n -- )
   {: rc:n :}
   ARCHIVE-STREAMS
   MSG-CLEAR
   LABEL$ MSG+ s"  " MSG+ rc INT$ MSG+ s\" \n" MSG+
   SB-RESET DIR$ SB-APPEND s" /exits" SB-APPEND
   SB$ MSG$ FS:APPEND-FILE ;

\ The shared session's complete byte trace includes initialize and shutdown;
\ its named case files are individual segments.
: TRACE$ ( str -- str )
   {: x:str :}
   SB-RESET DIR$ SB-APPEND s" /" SB-APPEND SESSION$ SB-APPEND
   s" .trace" SB-APPEND
   x SB-APPEND SB$ ;

: TRACE-WRITE ( -- )
   s" .in" TRACE$ IN$ FS:WRITE-ALL
   s" .out" TRACE$ OUT$ FS:WRITE-ALL
   s" .err" TRACE$ ERR$ FS:WRITE-ALL ;

: TRACE-APPEND ( -- )
   s" .in" TRACE$ IN$ FS:APPEND-FILE
   s" .out" TRACE$ OUT$ FS:APPEND-FILE
   s" .err" TRACE$ ERR$ FS:APPEND-FILE ;

\ The server ended so, and must have exited with this code; otherwise the
\ conversation and what the server wrote are printed.
: EXITED ( PROCESS:ending n -- )
   {: r want:n :}
   LABEL$ T-LABEL IN$ OUT$ ERR$ r want T-ENDING-EXITED=
   r PROCESS:ENDING>RC RC>N ARCHIVE ;

: TOOK ( n -- )
   {: ns:n :}
   SB-RESET
   s" lsp-test: " SB-APPEND LABEL$ SB-APPEND s"  " SB-APPEND
   ns 1000000 / FMT:SB-U s"  ms" SB-APPEND
   SB$ type cr ;

: HOLDS ( bool str -- )
   {: ok:bool r:str :}
   SB-RESET LABEL$ SB-APPEND s" : " SB-APPEND r SB-APPEND
   SB$ T-LABEL ok TTRUE ;

\ The capture writes the input in pieces, and one piece lands in the empty
\ pipe whole, so the server reads every message of a conversation no larger
\ before it would look for a document to check: none of these conversations
\ expects a check.
: CONVERSE ( n -- )
   {: rc:n :}
   IN$ STR:LEN PROCESS:STDIN-CHUNK-CAP <= s" input past one write" HOLDS
   mono-ns {: t0:n :}
   STAGED IN$ OUT-SPAN SPAN:$ dup STR:DATA swap STR:LEN >LEN ERR-SPAN SPAN:$ dup STR:DATA swap STR:LEN >LEN TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME {: o:len e:len r :}
   mono-ns t0 - TOOK
   o LEN>N OUT-LEN !
   e LEN>N ERR-LEN !
   r rc EXITED ;

\ ---- the output ---------------------------------------------------------------

: UNREAD ( -- str )  OUT-SPAN SPAN:$ STR:DATA OUT-AT @ +  OUT-LEN @ OUT-AT @ - >str ;

: ALIKE ( str str -- )  LABEL$ T-LABEL T$= ;

: FRAME-LEN ( str -- n )
   {: s:str :}
   s" Content-Length: " STR:LEN {: name:n :}
   s s\" \r\n\r\n" STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: end:n :}
   end name < if -1 exit then
   s STR:DATA name + end name - >str STR:>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

: MISFRAMED ( -- str )
   false s" output not framed as LSP frames it" HOLDS
   OUT-LEN @ OUT-AT !
   OUT-SPAN SPAN:$ STR:DATA 0 >str ;

\ The server frames a message as `Content-Length: N`, CR LF twice and N bytes,
\ the length without sign or leading zeros.
: NEXT-BODY ( -- str )
   UNREAD {: a:str :}
   a FRAME-LEN {: len:n :}
   len 0 < if MISFRAMED exit then
   len HEAD$ {: h:str :}
   a h STR:STARTS-WITH? 0= if MISFRAMED exit then
   h STR:LEN len + a STR:LEN > if MISFRAMED exit then
   h STR:LEN len + OUT-AT +!
   a STR:DATA h STR:LEN + len >str ;

: HEARD ( str -- )
   {: s:str :}
   NEXT-BODY s ALIKE ;

\ The next frame is an error reply to the request with this id's JSON text,
\ with this code. Its message is prose: only that it is a string is read.
: REJECTED ( str n -- )
   {: id:str code:n :}
   NEXT-BODY {: b:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+ s\" ,\"error\":{\"code\":" MSG+
   code INT$ MSG+ s\" ,\"message\":\"" MSG+
   b STR:DATA b STR:LEN MSG$ STR:LEN min >str MSG$ ALIKE
   b s\" \"}}" STR:ENDS-WITH? LABEL$ T-LABEL TTRUE ;

: CAPABILITIES ( -- )
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"capabilities\":{\"positionEncoding\":\"utf-16\"," MSG+
   s\" \"textDocumentSync\":{\"openClose\":true,\"change\":1,\"save\":{\"includeText\":false}}," MSG+
   s\" \"completionProvider\":{},\"definitionProvider\":true,\"declarationProvider\":true," MSG+
   s\" \"referencesProvider\":true," MSG+
   s\" \"renameProvider\":{\"prepareProvider\":true}," MSG+
   s\" \"hoverProvider\":true,\"documentHighlightProvider\":true," MSG+
   s\" \"documentSymbolProvider\":true," MSG+
   s\" \"documentLinkProvider\":{}," MSG+
   s\" \"semanticTokensProvider\":{\"legend\":{\"tokenTypes\":[\"function\",\"variable\"]," MSG+
   s\" \"tokenModifiers\":[\"readonly\"]},\"full\":true}," MSG+
   s\" \"workspaceSymbolProvider\":true}," MSG+
   s\" \"serverInfo\":{\"name\":\"habu\"}}}" MSG+
   MSG$ HEARD ;


: NULL-RESULT ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+ s\" ,\"result\":null}" MSG+
   MSG$ HEARD ;

: ENDS ( -- )
   UNREAD s" " ALIKE
   ERR$ WANT$ ALIKE ;

\ ---- conversations over pipes the test holds -----------------------------------

: SPAWN ( fd fd fd -- pid )
   {: i:fd o:fd e:fd :}
   STAGED i o e PROC-SPAWN-ARGV-ENV-IO ;

\ Waits until the descriptor holds a byte or its end, however long that takes.
: AWAIT ( fd -- )
   TIME:FOREVER PROCESS:POLL-IN-OR-TIMEOUT drop ;

\ A wait promises one byte, and READ-EXACT reads until its span is full, so each
\ read asks for one.
: BYTE ( n fd SPAN:span<u8> -- bool )
   {: got:n f:fd dst :}
   f AWAIT
   f dst got SPAN:SKIP 1 SPAN:TAKE FD:READ-EXACT MATCH FD:fill
      full OF true ENDOF
      eof OF drop false ENDOF
   ;MATCH ;

: DRAIN ( fd SPAN:span<u8> ^n -- )
   {: f:fd dst len:^ :}
   len @ begin
      dup len !
      dup dst SPAN:LEN < if dup f dst BYTE else false then
   while 1+ repeat drop ;

: KILLED ( pid -- PROCESS:status )
   dup PROCESS:SIGKILL PROCESS:KILL-RAW drop
   PROCESS:WAIT ;

\ The server's outcome once its output is read. A throw while reading kills it
\ and goes on.
: SETTLED ( n pid -- PROCESS:ending )
   {: code:n pid :}
   code 0= if pid PROCESS:WAIT PROCESS:STATUS>ENDING exit then
   pid KILLED drop
   code throw ;

: FIRST-BYTE ( fd fd -- )
   {: in-w:fd out-r:fd :}
   out-r [: dup AWAIT ;] catch {: code:n :}
   drop
   in-w FD>N close
   code 0<> if code throw then ;

: HEAR-AT-ONCE ( fd fd fd -- fd fd fd )
   {: in-w:fd out-r:fd err-r:fd :}
   in-w out-r FIRST-BYTE
   out-r OUT-SPAN OUT-LEN DRAIN
   err-r ERR-SPAN ERR-LEN DRAIN
   in-w out-r err-r ;

: HEAR-ERR ( fd -- fd )
   dup ERR-SPAN ERR-LEN DRAIN ;

\ The reply to initialize starts while the input stays open: a server that
\ waited for more input, or for its end, would never answer a client waiting
\ for that reply.
: TEST-ANSWERS-AT-ONCE ( -- )
   s" answers-at-once" CONVERSATION
   INITIALIZE
   CUT-SHORT
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   FD:PIPE-PAIR {: err-r:fd err-w:fd :}
   in-w FD:FD-CLOEXEC!
   in-w FD:FD-NOSIGPIPE!
   out-r FD:FD-CLOEXEC!
   err-r FD:FD-CLOEXEC!
   in-r out-w err-w SPAWN {: pid :}
   in-r FD>N close
   out-w FD>N close
   err-w FD>N close
   in-w IN$ FD:WRITE-FULL
   in-w out-r err-r [: HEAR-AT-ONCE ;] catch {: code:n :}
   drop 2drop
   out-r FD>N close
   err-r FD>N close
   code pid SETTLED 1 EXITED
   CAPABILITIES
   ENDS ;

\ The server's stdout has no reader. Its input is in the pipe whole and ended,
\ and a write with no reader fails at once, so nothing can hold it up.
: TEST-STDOUT-CLOSED ( -- )
   s" stdout-closed" CONVERSATION
   INITIALIZE
   SIGN-OFF
   E-FS-IO STOPPED
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   FD:PIPE-PAIR {: err-r:fd err-w:fd :}
   in-w IN$ FD:WRITE-FULL
   in-w FD>N close
   out-r FD>N close
   err-r FD:FD-CLOEXEC!
   in-r out-w err-w SPAWN {: pid :}
   in-r FD>N close
   out-w FD>N close
   err-w FD>N close
   err-r [: HEAR-ERR ;] catch {: code:n :}
   drop
   err-r FD>N close
   code pid SETTLED EXIT-STATUS:UNCAUGHT EXITED
   ENDS ;

\ ---- conversations ------------------------------------------------------------

: TEST-LIFECYCLE ( -- )
   s" lifecycle" CONVERSATION
   INITIALIZE
   s" initialized" s" {}" TELL
   SIGN-OFF
   0 CONVERSE
   CAPABILITIES
   s" 2" NULL-RESULT
   ENDS ;

: TEST-EXIT-WITHOUT-SHUTDOWN ( -- )
   s" exit-without-shutdown" CONVERSATION
   INITIALIZE
   EXIT-NOTE
   1 CONVERSE
   CAPABILITIES
   ENDS
   s" exit-first" CONVERSATION
   EXIT-NOTE
   INITIALIZE
   1 CONVERSE
   ENDS ;

: TEST-EOF-BEFORE-EXIT ( -- )
   s" eof-before-exit" CONVERSATION
   INITIALIZE
   CUT-SHORT
   1 CONVERSE
   CAPABILITIES
   ENDS ;

: TEST-EOF-AFTER-SHUTDOWN ( -- )
   s" eof-after-shutdown" CONVERSATION
   INITIALIZE
   SHUTDOWN
   0 CONVERSE
   CAPABILITIES
   s" 2" NULL-RESULT
   ENDS ;

: TEST-BEFORE-INITIALIZE ( -- )
   s" before-initialize" CONVERSATION
   s" 7" s" shutdown" ASK
   URI-A OPEN-DOC
   URI-A CLOSE-DOC
   INITIALIZE
   URI-A CLOSE-DOC
   s" textDocument/didClose" LSP:E-LSP-NOT-OPEN IGNORED
   SIGN-OFF
   0 CONVERSE
   s" 7" LSP:NOT-INITIALIZED REJECTED
   CAPABILITIES
   s" 2" NULL-RESULT
   ENDS ;

: TEST-INITIALIZE-TWICE ( -- )
   s" initialize-twice" CONVERSATION
   INITIALIZE
   s" 3" s" initialize" ASK
   SIGN-OFF
   0 CONVERSE
   CAPABILITIES
   s" 3" JSON-RPC:INVALID-REQUEST REJECTED
   s" 2" NULL-RESULT
   ENDS ;

: TEST-AFTER-SHUTDOWN ( -- )
   s" after-shutdown" CONVERSATION
   INITIALIZE
   URI-A OPEN-DOC
   SHUTDOWN
   s" 3" s" initialize" ASK
   s" 4" s" shutdown" ASK
   URI-A CLOSE-DOC
   EXIT-NOTE
   0 CONVERSE
   CAPABILITIES
   s" 2" NULL-RESULT
   s" 3" JSON-RPC:INVALID-REQUEST REJECTED
   s" 4" JSON-RPC:INVALID-REQUEST REJECTED
   ENDS ;

: TEST-FRAME-FORMS ( -- )
   s" frame-forms" CONVERSATION
   INITIALIZE$ s" content-length: " s\" \r\n\r\n" FORM
   s" 2" s" shutdown" ASK$
   s\" Content-Type: application/vscode-jsonrpc; charset=utf-8\r\nContent-Length: \t " s\" \t \r\n\r\n" FORM
   s" exit" s" " TELL$
   s" Content-Length: 000" s\" \r\nContent-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\n" FORM
   0 CONVERSE
   CAPABILITIES
   s" 2" NULL-RESULT
   ENDS ;

: FAULTED ( n -- )
   STOPPED
   EXIT-STATUS:UNCAUGHT CONVERSE
   ENDS ;

: LONG-LINE ( -- )
   s" X-Pad: " IN+
   CONTENT-LENGTH:LINE-CAP 6 - 0 ?do s" a" IN+ loop
   s\" \r\n\r\n" IN+ ;

: TEST-MALFORMED-FRAMES ( -- )
   s" fault-no-length" CONVERSATION
   s\" Content-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\n{}" IN+
   INITIALIZE
   E-CONTENT-LENGTH-MALFORMED FAULTED
   s" fault-long-line" CONVERSATION
   LONG-LINE
   INITIALIZE
   E-CONTENT-LENGTH-MALFORMED FAULTED
   s" fault-over-maximum" CONVERSATION
   s" Content-Length: " IN+ LSP:MAX-BODY 1+ INT$ IN+ s\" \r\n\r\n" IN+
   INITIALIZE
   E-CONTENT-LENGTH-MALFORMED FAULTED
   s" fault-after-request" CONVERSATION
   INITIALIZE
   s\" Content-Length: abc\r\n\r\n" IN+
   E-CONTENT-LENGTH-MALFORMED STOPPED
   EXIT-STATUS:UNCAUGHT CONVERSE
   CAPABILITIES
   ENDS ;

\ ---- diagnostics conversations, held turn by turn --------------------------------

: WRITABLE ( -- )
   IN-W @ FD:POLLOUT PROCESS:PFD!
   1 TIME:FOREVER PROCESS:POLL drop ;

: PIECE ( -- )
   IN$ {: a:str :}
   a STR:LEN SENT @ - PIPE-ATOM min {: k:n :}
   WRITABLE
   IN-W @ a STR:DATA SENT @ + k >str FD:WRITE-FULL
   k SENT +! ;

\ Writes the input not yet written piece by piece, each once the pipe has room
\ for it.
: STREAM ( -- )
   begin SENT @ IN$ STR:LEN < while PIECE repeat ;

\ A long turn, including one with long document paths, is streamed rather than
\ rejected by the test.
: SAY ( -- )
   IN$ {: a:str :}
   a STR:LEN SENT @ - {: left:n :}
   left PROCESS:STDIN-CHUNK-CAP > if STREAM exit then
   WRITABLE
   IN-W @ a STR:DATA SENT @ + left >str FD:WRITE-FULL
   a STR:LEN SENT ! ;

: WHOLE? ( -- bool )
   UNREAD {: a:str :}
   a FRAME-LEN {: len:n :}
   len 0 < if false exit then
   len HEAD$ STR:LEN len + a STR:LEN <= ;

\ Reads stdout until the output not yet read as frames holds a whole frame,
\ stdout ends or the output fills its span. Once HELD-BY has closed its end,
\ it reads nothing: the frames are the ones read before, and one missing fails
\ as the check that expects it.
: HEAR ( -- )
   begin
      WHOLE? 0= OUT-LEN @ OUT-SPAN SPAN:LEN < and OUT-OPEN @ and if
         OUT-LEN @ OUT-R @ OUT-SPAN BYTE
      else false then
   while 1 OUT-LEN +! repeat ;

: PUBLISHED ( str -- )
   {: u:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"method\":\"textDocument/publishDiagnostics\",\"params\":{\"uri\":" MSG+
   u MSG+ s\" ,\"diagnostics\":[]}}" MSG+
   HEAR
   MSG$ HEARD ;

: SESSION-CAPABILITIES ( -- )  SHARED? @ 0= if HEAR CAPABILITIES then ;

\ Reads stderr until it holds as many line ends as the conversation must write
\ there, or ends: a line longer or shorter than wanted fails only its own case.
: LOGGED ( -- )
   WANT$ 10 STR:COUNT-CHAR ERR$ 10 STR:COUNT-CHAR -
   begin
      dup 0 > ERR-LEN @ ERR-SPAN SPAN:LEN < and if
         ERR-LEN @ ERR-R @ ERR-SPAN BYTE
      else false then
   while
      1 ERR-LEN +!
      ERR$ STR:DATA ERR-LEN @ 1- + c@ 10 = if 1- then
   repeat drop ;

: DRAINED ( -- )
   OUT-R @ OUT-SPAN OUT-LEN DRAIN
   ERR-R @ ERR-SPAN ERR-LEN DRAIN ;

: FINISHED ( [ -- ] -- )
   execute
   SIGN-OFF
   SAY ;

\ Holds the conversation BODY writes.
: HELD-BY ( [ -- ] n -- bool )
   {: body rc:n :}
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   FD:PIPE-PAIR {: err-r:fd err-w:fd :}
   in-w FD:FD-CLOEXEC!
   in-w FD:FD-NOSIGPIPE!
   out-r FD:FD-CLOEXEC!
   err-r FD:FD-CLOEXEC!
   in-r out-w err-w SPAWN {: pid :}
   in-r FD>N close
   out-w FD>N close
   err-w FD>N close
   in-w IN-W !
   out-r OUT-R !
   true OUT-OPEN !
   err-r ERR-R !
   0 SENT !
   mono-ns {: t0:n :}
   body catch {: code:n :}
   in-w FD>N close
   \ A gate still held lets go once the input's end is in the pipe.
   RELEASE
   code 0= if [: DRAINED ;] catch else code then {: why:n :}
   false OUT-OPEN !
   out-r FD>N close
   err-r FD>N close
   mono-ns t0 - TOOK
   why 0= if pid PROCESS:WAIT else pid KILLED then PROCESS:STATUS>ENDING {: r :}
   why 0<> if
      SB-RESET LABEL$ SB-APPEND s" : throw" SB-APPEND SB$ T-LABEL
      why 0 T=
   then
   r rc EXITED
   why 0= ;

: HELD ( [ -- ] -- )
   {: turns :}
   [: turns FINISHED ;] 0 HELD-BY 0= if exit then
   s" 2" NULL-RESULT
   ENDS ;

\ ---- the diagnostics expected ----------------------------------------------------

variable PACKET-NEXT                     \ where the check's next packet starts

\ The test's own check of the text as the file at PATH, with the documents open
\ that OPEN gives, whose packets and prose the server's check of them must
\ publish and write, given the time the server gives the same check.
: CHECKS-WITH ( str str [ [ str str -- ] -- ] -- )
   0 PACKET-NEXT !
   LSP-CHECK:CHECK-MS >MS true LSP-CHECK:VERIFY-BYTES MATCH LSP-CHECK:verdict
      verified OF ENDOF
      rejected OF ENDOF
      engine-provided OF ENDOF
      held OF ENDOF
      incomplete OF PROCESS:ENDING>RC drop ENDOF
      deferred OF ENDOF
   ;MATCH ;

: CHECKS ( str str -- )  [: drop ;] CHECKS-WITH ;

\ The document at PATH is open with this text beside CHECKS-BESIDE's subject.
: BESIDE! ( str str -- )
   {: p:str t:str :}
   p SOURCE-ROOT:CANONICAL drop BESIDE-B BYTES!
   t BESIDE-TEXT-B BYTES! ;

: BESIDE ( [ str str -- ] -- )
   {: each :}
   BESIDE-B SPAN$ BLEN>N >str BESIDE-TEXT-B SPAN$ BLEN>N >str each execute ;

: CHECKS-BESIDE ( str str -- )  [: BESIDE ;] CHECKS-WITH ;

: PACKET-FROM$ ( n -- str )
   LSP-CHECK:VERIFY-OUT$ {: at:n a:str :}
   at a STR:LEN min {: from:n :}
   a STR:DATA from + a STR:LEN from - >str {: p:str :}
   p 10 STR:INDEX-OF MATCH option
      none OF p ENDOF
      some OF IDX>N p STR:DATA swap >str ENDOF
   ;MATCH ;

\ A string value's text between its quotes, escapes and all.
: RAW$ ( JSON:value -- str )
   JSON:TEXT$ {: t:str :}
   t STR:DATA 1+ t STR:LEN 2 - >str ;

: STRING-TEXT ( JSON:value -- str bool )
   {: v :}
   v JSON:STRING? if v RAW$ true exit then
   s" " false ;

\ The raw text of the object's member k when it is a string.
: MEMBER$ ( JSON:value str -- str bool )
   JSON:FIND MATCH option
      none OF s" " false ENDOF
      some OF STRING-TEXT ENDOF
   ;MATCH ;

\ The line of note k with the value v.
: KEY-LINE+ ( str str -- ) {: k:str v:str :}
   s" \n" EXP+ k EXP+ s" : " EXP+ v EXP+ ;

\ An array note k's item, when a string, as the server writes its line.
: ITEM-LINE+ ( JSON:value str -- ) {: item k:str :}
   item JSON:STRING? if k item RAW$ KEY-LINE+ then ;

\ A note with a string value, or an array of strings, as the server writes its
\ lines; any other value is passed over.
: NOTE+ ( JSON:value JSON:value -- )
   {: name v :}
   name RAW$ {: k:str :}
   v JSON:ARRAY? if v [: k ITEM-LINE+ ;] JSON:EACH exit then
   v JSON:STRING? if k v RAW$ KEY-LINE+ then ;

: NOTE-LINES+ ( JSON:value -- )
   {: notes :}
   notes JSON:OBJECT? if notes [: NOTE+ ;] JSON:EACH-MEMBER then ;

: NOTES+ ( JSON:value -- )
   s" notes" JSON:FIND MATCH option
      none OF ENDOF
      some OF NOTE-LINES+ ENDOF
   ;MATCH ;

: SOURCE-LINE+ ( JSON:value -- )
   {: e :}
   e JSON:OBJECT? 0= if exit then
   e s" source_line" MEMBER$ 0= if drop exit then
   s" \nevaluated: " EXP+ EXP+ ;

\ The evaluated place's source line as the server writes its line.
: EVALUATED+ ( JSON:value -- )
   s" evaluated" JSON:FIND MATCH option
      none OF ENDOF
      some OF SOURCE-LINE+ ENDOF
   ;MATCH ;

: MESSAGE+ ( str -- )
   JSON:PARSE {: s :}
   s\" \"" EXP+
   s s" message" MEMBER$ if EXP+ else drop then
   s EVALUATED+
   s NOTES+
   s s" help" MEMBER$ over STR:LEN 0 > and
   if s" \nhelp: " EXP+ EXP+ else drop then
   s\" \"" EXP+ ;

\ The publish the next frame must be, for the document or the file at PATH,
\ with this version, or without one for -1: begun, up to its list's bracket.
: EXPECT ( str n -- )
   {: p:str v:n :}
   EXP-B CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"method\":\"textDocument/publishDiagnostics\",\"params\":{\"uri\":\"" EXP+
   p URI-OF EXP+ s\" \"," EXP+
   v 0 >= if s\" \"version\":" EXP+ v INT$ EXP+ s" ," EXP+ then
   s\" \"diagnostics\":[" EXP+ ;

: RANGE+ ( n n n n -- )
   {: l1:n c1:n l2:n c2:n :}
   EXP$ s" [" STR:ENDS-WITH? 0= if s" ," EXP+ then
   s\" {\"range\":{\"start\":{\"line\":" EXP+ l1 INT$ EXP+
   s\" ,\"character\":" EXP+ c1 INT$ EXP+
   s\" },\"end\":{\"line\":" EXP+ l2 INT$ EXP+
   s\" ,\"character\":" EXP+ c2 INT$ EXP+
   s\" }}" EXP+ ;

: PACKET-FOR ( str -- str )
   {: c:str :}
   PACKET-NEXT @ PACKET-FROM$ {: a:str :}
   SB-RESET LABEL$ SB-APPEND s" : a packet for " SB-APPEND c SB-APPEND SB$ T-LABEL
   a STR:LEN 0 > TTRUE
   a STR:LEN 0= if a exit then
   PACKET-NEXT @ a STR:LEN + 1+ PACKET-NEXT !
   a ;

: CODED+ ( str str -- )
   {: c:str s:str :}
   s\" ,\"code\":\"" EXP+ c EXP+
   s\" \",\"source\":\"habu\",\"message\":" EXP+ s MESSAGE+
   s\" ,\"data\":" EXP+ s EXP+ s" }" EXP+ ;

: DIAG+ ( n n n n n str -- )
   {: l1:n c1:n l2:n c2:n sev:n c:str :}
   c PACKET-FOR {: a:str :}
   a STR:LEN 0= if exit then
   l1 c1 l2 c2 RANGE+
   s\" ,\"severity\":" EXP+ sev INT$ EXP+
   c a CODED+ ;

: PUBLISHES ( -- )
   s" ]}}" EXP+
   HEAR
   EXP$ HEARD ;

\ A batch of independent opens can publish in any order.
3 PTR-U8-TABLE PUB-BODIES
3 TYPED-BUFFER PUB-LENS n
3 TYPED-BUFFER PUB-USED bool
variable PUB-COUNT

: PUBLISH-BATCH ( n -- )
   {: count:n :}
   count PUB-COUNT !
   count 0 ?do
      HEAR NEXT-BODY {: body:str :}
      body STR:DATA PUB-BODIES i ptr-field !
      body STR:LEN i PUB-LENS !
      false i PUB-USED !
   loop ;

: PUBLISHES-ANY ( -- )
   s" ]}}" EXP+
   EXP$ {: want:str :}
   PUB-COUNT @ 0 ?do
      i PUB-USED @ 0= if
         PUB-BODIES i ptr-field @ i PUB-LENS @ >str want STR:= if
            true i PUB-USED ! unloop exit
         then
      then
   loop
   false LABEL$ T-LABEL TTRUE ;

\ The next frame begins as composed.
: BEGINS ( -- )
   HEAR NEXT-BODY {: b:str :}
   b STR:DATA b STR:LEN EXP$ STR:LEN min >str EXP$ ALIKE ;

\ The warning for the document at PATH whose check did not complete.
: NOTICE+ ( str str -- )
   {: p:str why:str :}
   s\" {\"severity\":\"warning\",\"code\":\"W-NOT-CHECKED\",\"message\":\"" TXT-B BYTES!
   why TXT-B BYTES+
   s\" \",\"file\":\"" TXT-B BYTES+ p SOURCE-ROOT:CANONICAL drop TXT-B BYTES+
   s\" \"}" TXT-B BYTES+
   0 0 0 0 RANGE+
   s\" ,\"severity\":2" EXP+
   s" W-NOT-CHECKED" TXT$ CODED+ ;

\ The dependency's rejection on this line of the file at PATH as the document that
\ loads it shows it, up to the message.
: LENT+ ( str n str -- )
   {: p:str l:n c:str :}
   s\" ,\"severity\":1,\"code\":\"" EXP+ c EXP+
   s\" \",\"source\":\"habu\",\"message\":\"" EXP+ p EXP+
   s" :" EXP+ l INT$ EXP+ s" : " EXP+ ;

\ The next frame is the empty list of the document at PATH at this version,
\ heard as it comes: the test runs no check of its own first, so the turn
\ after it is written while the server goes on.
: CLEAN ( str n -- )  EXPECT PUBLISHES ;

\ didClose may also retract diagnostics for a disk dependency. The final
\ request marks the end of the batch, so every preceding frame must be an
\ empty diagnostic publication.
: CLEANUP-REPLY? ( str -- bool )
   dup s\" {\"jsonrpc\":\"2.0\",\"id\":99999999,\"error\":{\"code\":-32601,\"message\":\"" STR:STARTS-WITH?
   >r s\" \"}}" STR:ENDS-WITH? r> and ;

: CLEANUP-EMPTY? ( str -- bool )
   dup s\" {\"jsonrpc\":\"2.0\",\"method\":\"textDocument/publishDiagnostics\",\"params\":{\"uri\":\"" STR:STARTS-WITH?
   >r s\" \",\"diagnostics\":[]}}" STR:ENDS-WITH? r> and ;

\ An empty body is MISFRAMED's, which has failed the case and read the rest.
: CLEANUP-DRAIN ( -- )
   begin
      HEAR NEXT-BODY dup STR:LEN 0= if drop exit then
      dup CLEANUP-REPLY? if drop exit then
      CLEANUP-EMPTY? LABEL$ T-LABEL TTRUE
   again ;

: TALK ( str [ -- ] -- )
   {: s:str turns :}
   s CONVERSATION
   SHARED? @ 0= if turns HELD exit then
   0 SENT !
   s" " ARTIFACT$ FS:MAKE-DIR
   turns execute
   LOGGED
   ENDS
   OPEN-N @ 0 > if
      OPEN-N @ 0 ?do OPEN-N @ 1- i - OPEN-PATH CLOSE-WIRE loop
      s" 99999999" s" habu/cleanup" ASK
      SAY
      CLEANUP-DRAIN
      0 OPEN-N !
   then
   ENDS
   ARCHIVE-STREAMS
   TRACE-APPEND
   WORKSPACE? @ if
      DIR$ PATH-B BYTES! s" /workspace" PATH-B BYTES+
      PATH-B SPAN$ BLEN>N >str s" /fixtures" ARTIFACT$ FS:RENAME-FILE
      DIR$ PATH-B BYTES! s" /workspace" PATH-B BYTES+
      PATH-B SPAN$ BLEN>N >str FS:MAKE-DIR
   then ;

\ Holds the conversation of this name, whose turns end its input before exit
\ and say what the server must write to stderr then; AFTER checks the frames
\ the server wrote once its input ended, among those read to its stdout's end
\ (HEAR). It must exit RC, nothing past them.
: TALK-CUT ( str [ -- ] [ -- ] n -- )
   {: a:str turns after rc:n :}
   a CONVERSATION
   turns rc HELD-BY 0= if exit then
   after execute
   ENDS ;

: UNKNOWN-METHOD-TURNS ( -- )
   s" 3" s" habu/unknown" ASK
   s" habu/unknown" s" {}" TELL
   SAY
   HEAR s" 3" JSON-RPC:METHOD-NOT-FOUND REJECTED ;

\ A string id with a quote, a backslash, \u and \/ escaped.
: ESCAPED-ID ( -- str )  s\" \"a\\\"b\\\\\\u00e9\\/c\"" ;
: LONG-ID ( -- str )  s" 123456789012345678901234567890" ;

: IDS-TURNS ( -- )
   s" 0" s" habu/unknown" ASK
   s" -7" s" habu/unknown" ASK
   s" 1.5e3" s" habu/unknown" ASK
   LONG-ID s" habu/unknown" ASK
   ESCAPED-ID s" habu/unknown" ASK
   s" null" s" habu/unknown" ASK
   SAY
   HEAR s" 0" JSON-RPC:METHOD-NOT-FOUND REJECTED
   HEAR s" -7" JSON-RPC:METHOD-NOT-FOUND REJECTED
   HEAR s" 1.5e3" JSON-RPC:METHOD-NOT-FOUND REJECTED
   HEAR LONG-ID JSON-RPC:METHOD-NOT-FOUND REJECTED
   HEAR ESCAPED-ID JSON-RPC:METHOD-NOT-FOUND REJECTED
   HEAR s" null" JSON-RPC:METHOD-NOT-FOUND REJECTED ;

: BODY-NOT-JSON-TURNS ( -- )
   s\" {\"jsonrpc\":" FRAMED
   s" " FRAMED
   SAY
   HEAR s" null" JSON-RPC:PARSE-ERROR REJECTED
   HEAR s" null" JSON-RPC:PARSE-ERROR REJECTED ;

: INVALID-REQUEST-TURNS ( -- )
   s" [1]" FRAMED
   s" 5" FRAMED
   s\" {\"jsonrpc\":\"1.0\",\"id\":3,\"method\":\"habu/unknown\"}" FRAMED
   s\" {\"jsonrpc\":\"2.0\",\"id\":4,\"method\":7}" FRAMED
   s\" {\"jsonrpc\":\"2.0\",\"id\":5,\"result\":null}" FRAMED
   s\" {\"jsonrpc\":\"2.0\",\"id\":6,\"error\":{\"code\":1,\"message\":\"m\"}}" FRAMED
   SAY
   HEAR s" null" JSON-RPC:INVALID-REQUEST REJECTED
   HEAR s" null" JSON-RPC:INVALID-REQUEST REJECTED
   HEAR s" 3" JSON-RPC:INVALID-REQUEST REJECTED
   HEAR s" 4" JSON-RPC:INVALID-REQUEST REJECTED ;

: SYNC-TURNS ( -- )
   s\" \"file:\\/\\/\\/habu-lsp-test\\/a.f\"" OPEN-DOC
   URI-A CHANGE-DOC
   URI-A CLOSE-DOC
   URI-B OPEN-DOC
   URI-B CLOSE-DOC
   URI-A OPEN-DOC
   URI-A OPEN-DOC
   URI-A CLOSE-DOC
   URI-A CLOSE-DOC
   s" textDocument/didClose" LSP:E-LSP-NOT-OPEN IGNORED
   URI-A CHANGE-DOC
   s" textDocument/didChange" LSP:E-LSP-NOT-OPEN IGNORED
   s\" \"untitled:Untitled-1\"" OPEN-DOC
   s" textDocument/didOpen" E-URI-SCHEME IGNORED
   s\" \"untitled:Untitled-1\"" CLOSE-DOC
   s" textDocument/didClose" LSP:E-LSP-NOT-OPEN IGNORED
   URI-A OPEN-DOC
   URI-A RANGE-CHANGE
   s" textDocument/didChange" LSP:E-LSP-PARAMS IGNORED
   URI-A CLOSE-DOC
   SAY
   URI-A PUBLISHED
   URI-B PUBLISHED
   URI-A PUBLISHED
   URI-A PUBLISHED ;

: BAD-OPENS ( -- )
   s" textDocument/didOpen" s" " LSP:E-LSP-PARAMS UNAPPLIED
   s" textDocument/didOpen" s" [1]" LSP:E-LSP-PARAMS UNAPPLIED
   s" textDocument/didOpen" s" {}" LSP:E-LSP-PARAMS UNAPPLIED
   s" 1" s" 1" s\" \"\"" OPEN-PARAMS
   s" textDocument/didOpen" PAR$ LSP:E-LSP-PARAMS UNAPPLIED
   URI-A s" 1.5" s\" \"\"" OPEN-PARAMS
   s" textDocument/didOpen" PAR$ LSP:E-LSP-PARAMS UNAPPLIED
   URI-A LONG-ID s\" \"\"" OPEN-PARAMS
   \ The column counts in the message's body, where the version's digits start.
   s" textDocument/didOpen" PAR$ JSON:E-MEMBER
   s" 1:140: expected a whole number from -9223372036854775808 to 9223372036854775807, found `123456789012345678901234567890`; write a whole number in that range"
   UNAPPLIED-WHY
   URI-A s" 1" s" null" OPEN-PARAMS
   s" textDocument/didOpen" PAR$ LSP:E-LSP-PARAMS UNAPPLIED
   s\" \"file:///habu-lsp-test/a%00.f\"" s" 1" s\" \"\"" OPEN-PARAMS
   s" textDocument/didOpen" PAR$ E-PATH-NUL UNAPPLIED ;

\ A close naming textDocument twice, the first copy this URI.
: CLOSE-TWICE ( str -- )
   {: u:str :}
   PAR-B CLEAR
   s\" {\"textDocument\":{\"uri\":" PAR+ u PAR+
   s\" },\"textDocument\":{}}" PAR+
   s" textDocument/didClose" PAR$ TELL ;

\ The reply to CLOSE-TWICE of URI-A: -32600, the null id and the reader's
\ text placing the second textDocument.
: TWICE-REJECTED ( -- )
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32600," MSG+
   s\" \"message\":\"1:112: expected a member name not used before in " MSG+
   s\" this object, found `\\\"textDocument\\\"`; " MSG+
   s\" remove the repeated member\"}}" MSG+
   HEAR
   MSG$ HEARD ;

: BAD-CHANGES ( -- )
   URI-A s" []" CHANGE-PARAMS
   s" textDocument/didChange" PAR$ LSP:E-LSP-PARAMS UNAPPLIED
   URI-A s" [1]" CHANGE-PARAMS
   s" textDocument/didChange" PAR$ LSP:E-LSP-PARAMS UNAPPLIED
   URI-A s" [{}]" CHANGE-PARAMS
   s" textDocument/didChange" PAR$ LSP:E-LSP-PARAMS UNAPPLIED
   URI-A CLOSE-TWICE
   s" textDocument/didClose" s\" {\"textDocument\":{}}" LSP:E-LSP-PARAMS UNAPPLIED ;

\ None of them stops the server, and the document open among them stays open.
: MALFORMED-PARAMS-TURNS ( -- )
   BAD-OPENS
   URI-A OPEN-DOC
   BAD-CHANGES
   URI-A CLOSE-DOC
   SAY
   TWICE-REJECTED
   URI-A PUBLISHED ;

\ ---- diagnostics ------------------------------------------------------------------

\ F's drop takes the only cell its effect leaves: E-MISMATCH at bytes 15-19.
: TEXT-F ( -- str )  s" : F ( n -- n ) drop ;" ;

: F-LISTED ( str n -- )
   {: p:str v:n :}
   TEXT-F p CHECKS
   p s" rejected" COMPLETED
   p v EXPECT 0 15 0 19 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: F-OPENED ( -- )
   SESSION-INITIALIZE
   A-PATH TEXT-F 1 OPENS
   SAY
   SESSION-CAPABILITIES
   A-PATH 1 F-LISTED ;

\ An undefined word rejects LSPT-U1. LSPT-U2 uses its declared effect and
\ certifies; LSPT-U3 calls it with nothing on the stack and LSPT-U4 leaves a
\ cell short, and each is rejected.
: TEXT-U ( -- str )
   s\" : LSPT-U1 ( n -- n ) NOPE ;\n: LSPT-U2 ( n -- n ) LSPT-U1 1 + ;\n: LSPT-U3 ( -- n ) LSPT-U1 ;\n: LSPT-U4 ( n -- n ) drop ;\n" ;

: OPEN-TURNS ( -- )
   F-OPENED
   A-PATH TEXT-U 2 CHANGES
   SAY
   TEXT-U A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 2 EXPECT
   0 21 0 25 1 s" E-UNDEFINED" DIAG+
   2 19 2 26 1 s" E-INPUT-UNDERFLOW" DIAG+
   3 21 3 25 1 s" E-MISMATCH" DIAG+
   PUBLISHES ;

: SUPERSEDE-TURNS ( -- )
   F-OPENED
   A-PATH s" : S ( n -- n ) ;" 2 CHANGES
   A-PATH s" y" 3 CHANGES
   A-PATH s\" ( v4 )\n: S ( n -- n ) drop ;" 4 CHANGES
   SAY
   s\" ( v4 )\n: S ( n -- n ) drop ;" A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 4 EXPECT 1 15 1 19 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: TEXT-X ( -- str )  s" : X ( n -- zz ) NOPE ;" ;

: ONE-REJECTION-TURNS ( -- )
   F-OPENED
   A-PATH TEXT-X 2 CHANGES
   SAY
   TEXT-X A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 2 EXPECT 0 16 0 20 1 s" E-UNDEFINED" DIAG+ PUBLISHES ;

\ A TRUSTED: body's tokens are refused as a `:` body's are.
: TEXT-TRUSTED ( -- str )  s" TRUSTED: X ( -- ) NOPE ;" ;

: TRUSTED-TOKEN-TURNS ( -- )
   F-OPENED
   A-PATH TEXT-TRUSTED 2 CHANGES
   SAY
   TEXT-TRUSTED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 2 EXPECT 0 18 0 22 1 s" E-UNDEFINED" DIAG+ PUBLISHES ;

: REQUIRES-FMT ( -- str )  s\" require src/lib/fmt.f\n: G ( n -- ) FMT:SB-U ;\n" ;
: UNDERFLOWS-FMT ( -- str )  s\" require src/lib/fmt.f\n: G ( -- ) FMT:SB-U ;\n" ;

: REQUIRE-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH REQUIRES-FMT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   REQUIRES-FMT A-PATH CHECKS
   A-PATH s" verified" COMPLETED
   A-PATH 1 EXPECT PUBLISHES
   A-PATH UNDERFLOWS-FMT 2 CHANGES
   SAY
   UNDERFLOWS-FMT A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 2 EXPECT 1 11 1 19 1 s" E-INPUT-UNDERFLOW" DIAG+ PUBLISHES ;

: CLOSE-TURNS ( -- )
   F-OPENED
   A-PATH CLOSES
   SAY
   A-PATH -1 EXPECT PUBLISHES
   A-PATH TEXT-F 1 OPENS
   A-PATH CLOSES
   SAY
   A-PATH -1 EXPECT PUBLISHES ;

\ The engine provides src/lib/string.f, so nothing is checked whatever its text.
: ENGINE-TURNS ( -- )
   SESSION-INITIALIZE
   s" src/lib/string.f" IN-TREE TEXT-F 1 OPENS
   SAY
   SESSION-CAPABILITIES
   s" src/lib/string.f" IN-TREE 1 EXPECT PUBLISHES ;

\ The emoji before H's drop is four bytes and two UTF-16 units.
: TEXT-H ( -- str )  s" ( 😀 ) : H ( n -- n ) drop ;" ;

: UTF16-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH TEXT-H 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-H A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 0 22 0 26 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: BIG-PATH ( -- str )  s" big.f" FIXTURE ;

: BIG-TEXT ( -- )
   TXT-B CLEAR
   BIG-LINES 0 ?do s\" ( twenty-byte line )\n" TXT-B BYTES+ loop
   TEXT-F TXT-B BYTES+ ;

: BIG-TURNS ( -- )
   SESSION-INITIALIZE
   SAY
   SESSION-CAPABILITIES
   BIG-TEXT
   BIG-PATH TXT$ 1 OPENS
   SAY
   TXT$ BIG-PATH CHECKS
   BIG-PATH s" rejected" COMPLETED
   BIG-PATH 1 EXPECT BIG-LINES 15 BIG-LINES 19 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: S-PATH ( -- str )  s" s.f" FIXTURE ;
: DEP-PATH ( -- str )  s" dep.f" FIXTURE ;
: TEXT-S ( -- str )  s\" require dep.f\n: S ( -- ) ;\n" ;
: DEP-BROKEN ( -- str )  s\" : D ( n -- n ) drop ;\n" ;
: DEP-FIXED ( -- str )  s\" : D ( n -- n ) ;\n" ;

: TEXT-SD ( -- str )  s\" require dep.f\n: S ( -- n ) 1 D ;\n" ;
: DEP-TWO ( -- str )  s\" : D ( n n -- n ) + ;\n" ;

: DEP-WRITTEN ( str -- )
   {: s:str :}
   DEP-PATH s FS:WRITE-ALL ;

\ The path the packets name dep.f by: its canonical one.
: DEP-CANON ( -- str )  DEP-PATH SOURCE-ROOT:CANONICAL drop ;

: LISTED ( str str n str -- )
   {: t:str p:str v:n w:str :}
   t p CHECKS
   p w COMPLETED
   p v EXPECT PUBLISHES ;

: BATCH-LISTED ( str str n str -- )
   {: t:str p:str v:n w:str :}
   t p CHECKS
   p w COMPLETED
   p v EXPECT PUBLISHES-ANY ;

\ The list at PATH, with this version or none for -1, holding the broken D's
\ packet, which the test's last check found first.
: D-LISTED ( str n -- )
   EXPECT 0 15 0 19 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

\ S requires dep.f, which is not open. Broken on disk, dep.f gets a list of its
\ own; fixed on disk, S's next check withdraws it. Opened with its fix while
\ broken on disk, its own check's list stands, and S, whose check read dep.f,
\ is checked again over the open text and publishes nothing over that list:
\ shutdown's reply comes next.
: DEPENDENCY-TURNS ( -- )
   DEP-BROKEN DEP-WRITTEN
   SESSION-INITIALIZE
   S-PATH TEXT-S 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-S S-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED
   DEP-FIXED DEP-WRITTEN
   S-PATH TEXT-S 2 CHANGES
   SAY
   TEXT-S S-PATH 2 s" verified" LISTED
   DEP-CANON -1 EXPECT PUBLISHES
   DEP-BROKEN DEP-WRITTEN
   DEP-PATH DEP-FIXED 1 OPENS
   SAY
   DEP-FIXED DEP-PATH CHECKS
   DEP-PATH s" verified" COMPLETED
   DEP-PATH 1 EXPECT PUBLISHES
   DEP-PATH DEP-FIXED BESIDE!
   TEXT-S S-PATH CHECKS-BESIDE
   S-PATH s" verified" COMPLETED
   S-PATH 2 EXPECT PUBLISHES ;

: DEP-WATCH-TURNS ( -- )
   DEP-BROKEN DEP-WRITTEN
   SESSION-INITIALIZE
   S-PATH TEXT-S 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-S S-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED
   DEP-FIXED DEP-WRITTEN
   DEP-PATH WATCHES
   SAY
   TEXT-S S-PATH 1 s" verified" LISTED
   DEP-CANON -1 EXPECT PUBLISHES ;

\ S calls D in dep.f, fixed on disk. Opened with a D taking two cells, unsaved,
\ dep.f has its own list, and S, whose check read dep.f, is checked again with
\ no save, over the open text: its list holds its call's underflow.
: DEP-OPEN-EDIT-TURNS ( -- )
   DEP-FIXED DEP-WRITTEN
   SESSION-INITIALIZE
   S-PATH TEXT-SD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SD S-PATH 1 s" verified" LISTED
   DEP-PATH DEP-TWO 1 OPENS
   SAY
   DEP-TWO DEP-PATH 1 s" verified" LISTED
   DEP-PATH DEP-TWO BESIDE!
   TEXT-SD S-PATH CHECKS-BESIDE
   S-PATH s" rejected" COMPLETED
   S-PATH 1 EXPECT 1 15 1 16 1 s" E-INPUT-UNDERFLOW" DIAG+ PUBLISHES ;

\ dep.f, broken on disk, opened and then closed. Open, it has its own list, and
\ S, whose check read dep.f, is checked again over the open text and shows the
\ rejection at its own require. dep.f's close publishes its empty list, and S,
\ checked again, publishes dep.f's list from disk again.
: DEP-CLOSE-TURNS ( -- )
   DEP-BROKEN DEP-WRITTEN
   SESSION-INITIALIZE
   S-PATH TEXT-S 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-S S-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED
   DEP-PATH DEP-BROKEN 1 OPENS
   SAY
   DEP-BROKEN DEP-PATH CHECKS
   DEP-PATH s" rejected" COMPLETED
   DEP-PATH 1 D-LISTED
   DEP-PATH DEP-BROKEN BESIDE!
   TEXT-S S-PATH CHECKS-BESIDE
   S-PATH s" rejected" COMPLETED
   S-PATH 1 EXPECT 0 8 0 13 RANGE+ DEP-CANON 1 s" E-MISMATCH" LENT+ BEGINS
   \ A document opened by an alias publishes at that URI. Withdraw the prior
   \ disk list at the canonical URI as well, so it cannot leave stale errors.
   DEP-CANON DEP-PATH STR:= 0= if DEP-CANON -1 EXPECT PUBLISHES then
   DEP-PATH CLOSES
   SAY
   DEP-PATH -1 EXPECT PUBLISHES
   TEXT-S S-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED ;

: CX-PATH ( -- str )  s" ctx.f" FIXTURE ;
: CX-MID-PATH ( -- str )  s" ctx-mid.f" FIXTURE ;
: TEXT-CX ( -- str )  s\" : OK ( -- ) ;\n: XX ( -- ) ;\n" ;
: LOADS-CX ( -- str )  s\" : XX ( -- ) ;\nrequire ctx.f\n" ;
: LOADS-CX-MID ( -- str )  s\" : XX ( -- ) ;\nrequire ctx-mid.f\n" ;

\ ctx.f, open, is right alone and its XX a duplicate only where S loads it: S's
\ list says so, at the require that leads to it, through ctx-mid.f too.
: DEP-CONTEXT-TURNS ( -- )
   CX-PATH TEXT-CX FS:WRITE-ALL
   CX-MID-PATH s\" require ctx.f\n" FS:WRITE-ALL
   SESSION-INITIALIZE
   CX-PATH TEXT-CX 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-CX CX-PATH 1 s" verified" LISTED
   CX-PATH TEXT-CX BESIDE!
   S-PATH LOADS-CX 1 OPENS
   SAY
   LOADS-CX S-PATH CHECKS-BESIDE
   S-PATH s" rejected" COMPLETED
   S-PATH 1 EXPECT 1 8 1 13 RANGE+
   CX-PATH SOURCE-ROOT:CANONICAL drop 2 s" E-DUPLICATE-DEFINITION" LENT+ BEGINS
   S-PATH LOADS-CX-MID 2 CHANGES
   SAY
   LOADS-CX-MID S-PATH CHECKS-BESIDE
   S-PATH s" rejected" COMPLETED
   S-PATH 2 EXPECT 1 8 1 17 RANGE+
   CX-PATH SOURCE-ROOT:CANONICAL drop 2 s" E-DUPLICATE-DEFINITION" LENT+ BEGINS ;

: SV-PATH ( -- str )  s" sv.f" FIXTURE ;
: SV-NEW-PATH ( -- str )  s" sv-new.f" FIXTURE ;
: TEXT-SV ( -- str )  s\" require sv-new.f\n: S ( -- ) ;\n" ;
: TEXT-SV-NEW ( -- str )  s\" : N ( -- ) ;\n" ;
: MW-PATH ( -- str )  s" mw.f" FIXTURE ;
: MW-NEW-PATH ( -- str )  s" mw-new.f" FIXTURE ;
: TEXT-MW ( -- str )  s\" require mw-new.f\n: M ( -- ) ;\n" ;
: SR-PATH ( -- str )  s" sr.f" FIXTURE ;
: SR-NEW-PATH ( -- str )  s" sr-new.f" FIXTURE ;
: TEXT-SR ( -- str )  s\" require sr-new.f\n: S ( -- ) ;\n" ;
: UR-PATH ( -- str )  s" ur.f" FIXTURE ;
: UR-DEP-PATH ( -- str )  s" ur-dep.f" FIXTURE ;
: TEXT-UR ( -- str )  s\" require ur-dep.f\n: U ( -- ) ;\n" ;

\ sv.f requires sv-new.f, which is nowhere: its list holds E-MISSING-SOURCE.
\ Opened, unsaved, sv-new.f is found: sv.f's check had looked for it, so sv.f,
\ unchanged, is checked again over the open text and verifies. Written and
\ saved, it leaves every open document waiting, and both are checked again:
\ sv-new.f comes first each time, the next waiting document after sv.f, the last
\ one checked.
: SAVE-TURNS ( -- )
   SESSION-INITIALIZE
   SV-PATH TEXT-SV 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SV SV-PATH CHECKS
   SV-PATH s" rejected" COMPLETED
   SV-PATH 1 EXPECT 0 8 0 16 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES
   SV-NEW-PATH TEXT-SV-NEW 1 OPENS
   SAY
   TEXT-SV-NEW SV-NEW-PATH 1 s" verified" LISTED
   SV-NEW-PATH TEXT-SV-NEW BESIDE!
   TEXT-SV SV-PATH CHECKS-BESIDE
   SV-PATH s" verified" COMPLETED
   SV-PATH 1 EXPECT PUBLISHES
   SV-NEW-PATH TEXT-SV-NEW FS:WRITE-ALL
   SV-NEW-PATH SAVES
   SAY
   TEXT-SV-NEW SV-NEW-PATH 1 s" verified" LISTED
   TEXT-SV SV-PATH CHECKS-BESIDE
   SV-PATH s" verified" COMPLETED
   SV-PATH 1 EXPECT PUBLISHES ;

: SP-NEW-PATH ( -- str )  s" lspt-second-path.f" IN-TREE ;
: TEXT-SP ( -- str )  s\" require lspt-second-path.f\n: S ( -- ) N ;\n" ;

\ The loader looks for the file beside sv.f, then in the server's tree, where it
\ opens, unsaved.
: SECOND-PATH-TURNS ( -- )
   SESSION-INITIALIZE
   SV-PATH TEXT-SP 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SP SV-PATH CHECKS
   SV-PATH s" rejected" COMPLETED
   SV-PATH 1 EXPECT 0 8 0 26 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES
   SP-NEW-PATH TEXT-SV-NEW 1 OPENS
   SAY
   TEXT-SV-NEW SP-NEW-PATH 1 s" verified" LISTED
   SP-NEW-PATH TEXT-SV-NEW BESIDE!
   TEXT-SP SV-PATH CHECKS-BESIDE
   SV-PATH s" verified" COMPLETED
   SV-PATH 1 EXPECT PUBLISHES ;

: MISSING-WATCH-TURNS ( -- )
   SESSION-INITIALIZE
   MW-PATH TEXT-MW 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-MW MW-PATH CHECKS
   MW-PATH s" rejected" COMPLETED
   MW-PATH 1 EXPECT 0 8 0 16 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES
   MW-NEW-PATH TEXT-SV-NEW FS:WRITE-ALL
   MW-NEW-PATH WATCHES
   SAY
   TEXT-MW MW-PATH 1 s" verified" LISTED ;

: LINK-S ( -- str )  s" link/s.f" FIXTURE ;
: LINK-DEP ( -- str )  s" link/dep.f" FIXTURE ;
: REAL-DEP ( -- str )  s" real/dep.f" FIXTURE ;

\ The canonical path under real, by which the packets name dep.f.
: REAL-CANON ( -- str )  REAL-DEP SOURCE-ROOT:CANONICAL drop ;

\ The client names S and dep.f through link, a symlink to real, and the
\ packets name dep.f by its canonical path, under real. Broken on disk, dep.f
\ gets a list at that canonical URI. Opened through link with a D taking two
\ cells, it has its own list at the link URI, and S, whose check read dep.f,
\ is checked again over the open text, which it reads under the canonical
\ path: its list holds its call's underflow, and the canonical one is
\ withdrawn.
: DEP-SYMLINK-TURNS ( -- )
   s" real" FIXTURE FS:MAKE-DIR
   s" real" s" link" FIXTURE FS:MAKE-SYMLINK
   REAL-DEP DEP-BROKEN FS:WRITE-ALL
   SESSION-INITIALIZE
   LINK-S TEXT-SD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SD LINK-S 1 s" rejected" LISTED
   REAL-CANON -1 D-LISTED
   LINK-DEP DEP-TWO 1 OPENS
   SAY
   DEP-TWO LINK-DEP 1 s" verified" LISTED
   LINK-DEP DEP-TWO BESIDE!
   TEXT-SD LINK-S CHECKS-BESIDE
   LINK-S s" rejected" COMPLETED
   LINK-S 1 EXPECT 1 15 1 16 1 s" E-INPUT-UNDERFLOW" DIAG+ PUBLISHES
   REAL-CANON -1 EXPECT PUBLISHES ;

: T-PATH ( -- str )  s" t.f" FIXTURE ;
: TEXT-T ( -- str )  s\" require dep.f\n: T ( -- ) ;\n" ;
: ALONE-S ( -- str )  s\" : S ( -- ) ;\n" ;
: ALONE-T ( -- str )  s\" : T ( -- ) ;\n" ;

: DEP-SHARED-TURNS ( -- )
   DEP-BROKEN DEP-WRITTEN
   SESSION-INITIALIZE
   S-PATH TEXT-S 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-S S-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED
   T-PATH TEXT-T 1 OPENS
   SAY
   TEXT-T T-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED
   S-PATH ALONE-S 2 CHANGES
   SAY
   ALONE-S S-PATH 2 s" verified" LISTED
   TEXT-T T-PATH 1 s" rejected" LISTED
   DEP-CANON -1 D-LISTED
   T-PATH ALONE-T 2 CHANGES
   SAY
   ALONE-T T-PATH 2 s" verified" LISTED
   DEP-CANON -1 EXPECT PUBLISHES ;

: DEFINES-A ( -- str )  s" : LSPT-ONLY-A ( -- ) ;" ;
: CALLS-A ( -- str )  s" : LSPT-B ( -- ) LSPT-ONLY-A ;" ;

: TWO-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH DEFINES-A 1 OPENS
   B-PATH CALLS-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEFINES-A A-PATH CHECKS
   A-PATH s" verified" COMPLETED
   A-PATH 1 EXPECT PUBLISHES
   CALLS-A B-PATH CHECKS
   B-PATH s" rejected" COMPLETED
   B-PATH 1 EXPECT 0 16 0 27 1 s" E-UNDEFINED" DIAG+ PUBLISHES ;

: UNENDED ( -- str )  s" : H6 ( n -- n ) 1" ;

: UNENDED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH UNENDED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   UNENDED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 0 2 0 4 1 s" E-VS-UNTERMINATED-DEFINITION" DIAG+ PUBLISHES ;

: MISSING-NAME ( -- str )  s" :" ;

: MISSING-NAME-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH MISSING-NAME 1 OPENS
   SAY
   SESSION-CAPABILITIES
   MISSING-NAME A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 0 0 0 1 1 s" E-MISSING-NAME" DIAG+ PUBLISHES ;

: TEXT-INC ( -- str )  s\" : INC-K ( -- n ) 1 ;\n" ;

\ The first text's rejection goes with it: the new text's list says only that it
\ was not checked.
: INCOMPLETE-TURNS ( -- )
   F-OPENED
   A-PATH TEXT-INC 2 CHANGES
   INCOMPLETE-ON
   SAY
   TEXT-INC A-PATH CHECKS
   A-PATH s" not checked: signal 9" SAID
   A-PATH 2 EXPECT A-PATH s" not checked: signal 9" NOTICE+ PUBLISHES
   LOGGED
   INCOMPLETE-OFF ;

\ s" and the text, which holds no quote, and a quote.
: LITERAL+ ( str -- )
   s\" s\" " TXT-B BYTES+ TXT-B BYTES+ s\" \"" TXT-B BYTES+ ;

\ A program that checks TEXT-F given the server's deadline, then a text whose load
\ never ends given one of a millisecond.
: DEADLINE-PROGRAM ( str -- )
   {: p:str :}
   s\" require tools/lsp-check.f\nrequire tools/lsp-docs.f\nrequire tools/lsp-defs.f\nrequire tools/lsp-diag.f\nLSP-DIAG:PREPARE\nLSP-DEFS:DEFS-PREPARE\n" TXT-B BYTES!
   p URI-OF LITERAL+ s"  1 " TXT-B BYTES+ p LITERAL+ s"  " TXT-B BYTES+
   TEXT-F LITERAL+ s\"  LSP-DOCS:DOC-OPEN\n" TXT-B BYTES+
   s\" 0 -1 LSP-CHECK:CHECK-MS >MS LSP-CHECK:RUN-AT\n0 2 s\\\" " TXT-B BYTES+
   s" : L ( -- ) begin again ;\nL\n" TXT-B BYTES+
   s\" \" LSP-DOCS:DOC-CHANGE\n0 -1 1 >MS LSP-CHECK:RUN-AT\n" TXT-B BYTES+ ;

\ A process of its own: RUN-AT publishes on standard output.
: TEST-DEADLINE ( -- )
   s" deadline" CONVERSATION
   A-PATH DEADLINE-PROGRAM
   s" deadline.f" FIXTURE TXT$ FS:WRITE-ALL
   ENGINE-CANDIDATE:PATH$
   s" --load" PROC-ARGV+ s" deadline.f" FIXTURE PROC-ARGV+ PROC-ENV-INHERIT-MISSING
   s" " OUT-SPAN SPAN:$ dup STR:DATA swap STR:LEN >LEN ERR-SPAN SPAN:$ dup STR:DATA swap STR:LEN >LEN TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME {: o:len e:len r :}
   o LEN>N OUT-LEN !
   e LEN>N ERR-LEN !
   r 0 EXITED
   A-PATH 1 F-LISTED
   A-PATH s" not checked: deadline passed" SAID
   A-PATH 2 EXPECT A-PATH s" not checked: deadline passed" NOTICE+ PUBLISHES
   ENDS ;

\ A signal ends the check after it wrote H1's packet: the packet stands after the
\ line that says so.
: TEXT-H1 ( -- str )  s\" : H1 ( n -- n ) NOSUCHWORD ;\n" ;

: INCOMPLETE-PACKET-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH TEXT-H1 1 OPENS
   INCOMPLETE-ON
   SAY
   SESSION-CAPABILITIES
   TEXT-H1 A-PATH CHECKS
   A-PATH s" not checked: signal 9" SAID
   A-PATH 1 EXPECT A-PATH s" not checked: signal 9" NOTICE+
   0 16 0 26 1 s" E-UNDEFINED" DIAG+ PUBLISHES
   INCOMPLETE-OFF ;

\ The public W shares the private W's tail: the packet is at the public
\ definition's name. The rejection rejects W alone: the check goes on, and M's
\ extra cell on line 7 is published beside it.
: SECTION-DUP ( -- str )
   s\" package LSPT-Q\nprivate\n: W ( n -- ) drop ;\npublic\n: W ( -- ) ;\n;package\n: LSPT-M ( -- ) 1 ;\n" ;

: SECTION-DUP-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH SECTION-DUP 1 OPENS
   SAY
   SESSION-CAPABILITIES
   SECTION-DUP A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 4 2 4 3 1 s" E-DUPLICATE-DEFINITION" DIAG+
   6 16 6 17 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

\ LSPT-WIDE's inferred effect holds a stale cell, which no effect text can say:
\ the check verifies it and warns at its name that the effect is not recorded.
: WIDENS ( -- str )
   s\" defer LSPT-T ( -- n )\n: LSPT-WIDE [: LSPT-T ;] catch ;\n" ;

: NOT-RECORDED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH WIDENS 1 OPENS
   SAY
   SESSION-CAPABILITIES
   WIDENS A-PATH CHECKS
   A-PATH s" verified" COMPLETED
   A-PATH 1 EXPECT 1 2 1 11 2 s" W-EFFECT-NOT-RECORDED" DIAG+ PUBLISHES ;

: TWO-USED ( -- str )
   s\" package LSPT-UA\npublic\n: LSPT-W ( n -- ) drop ;\n;package\npackage LSPT-UB\npublic\n: LSPT-W ( n -- ) drop ;\n;package\nusing LSPT-UA\nusing LSPT-UB\n: LSPT-U ( -- ) 1 LSPT-W ;\n: LSPT-M ( -- ) 1 ;\n;using\n;using\n" ;

: TWO-USED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH TWO-USED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TWO-USED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 10 18 10 24 1 s" E-USING-AMBIGUOUS" DIAG+
   11 16 11 17 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: GLOBAL-USED ( -- str )
   s\" : LSPT-SW ( n -- ) drop ;\npackage LSPT-SP\npublic\n: LSPT-SW ( n -- ) drop ;\n;package\nusing LSPT-SP\n: LSPT-SU ( -- ) 1 LSPT-SW ;\n: LSPT-M ( -- ) 1 ;\n;using\n" ;

: GLOBAL-USED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH GLOBAL-USED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   GLOBAL-USED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 6 19 6 26 1 s" E-USING-SHADOW-GLOBAL" DIAG+
   7 16 7 17 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: CLAUSE-USED ( -- str )
   s\" : LSPT-SW ( n -- ) drop ;\npackage LSPT-DA\npublic\n: LSPT-SW ( n -- ) drop ;\n: LSPT-DV ( n -- ) drop ;\n;package\npackage LSPT-DB\npublic\n: LSPT-DV ( n -- ) drop ;\n;package\nusing LSPT-DA\nusing LSPT-DB\n: LSPT-DS ( n -- ) create , does> ( -- ) @ LSPT-SW ;\n: LSPT-DM ( n -- ) create , does> ( -- ) @ LSPT-DV ;\n: LSPT-M ( -- ) 1 ;\n;using\n;using\n" ;

: CLAUSE-USED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH CLAUSE-USED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   CLAUSE-USED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 12 43 12 50 1 s" E-USING-SHADOW-GLOBAL" DIAG+
   13 43 13 50 1 s" E-USING-AMBIGUOUS" DIAG+
   14 16 14 17 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

\ DA defined twice: the packet at the second DA, line 1, characters 2-4.
: TEXT-DUP ( -- str )  s\" : DA ( -- n ) 1 ;\n: DA ( -- n ) 2 ;\n" ;

: DUPLICATE-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH TEXT-DUP 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-DUP A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 1 2 1 4 1 s" E-DUPLICATE-DEFINITION" DIAG+ PUBLISHES ;

: DD-DEP ( -- str )  s" dd-dep.f" FIXTURE ;
: TEXT-DD ( -- str )  s\" require dd-dep.f\n: LSPT-DD ( -- n ) 2 ;\n" ;

: DUP-REQUIRED-TURNS ( -- )
   DD-DEP s\" : LSPT-DD ( -- n ) 1 ;\n" FS:WRITE-ALL
   SESSION-INITIALIZE
   A-PATH TEXT-DD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-DD A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 1 2 1 9 1 s" E-DUPLICATE-DEFINITION" DIAG+ PUBLISHES ;

: UNDEFINED-AT-TOP ( -- str )  s\" 1 NOSUCHWORD drop\n" ;
\ GRAB's run reads the x as the load does, and HAND's enters a quotation whose
\ signal a check does not send: the check cannot tell what its load leaves.
: STOPS-AT-TOP ( -- str )
   s\" : GRAB ( -- ) parse-name drop ;\nGRAB x\n: HAND ( -- ) [: 0 0 kill drop ;] execute ;\nHAND\n: LATER ( -- ) ;\n" ;

\ A program may end itself with any status: text its load never reads is not
\ checked, and one that ends at its end is.
: ENDS-MIDWAY ( -- str )  s\" s\\\" one\\ntwo\" 3 die\n: LATER ( -- n ) ;\n" ;
: ENDS-LAST ( -- str )  s\" s\\\" one\\ntwo\" 3 die\n" ;
\ A record with no place stands at the document's start.
: REJECTS-PLACELESS ( -- str )
   s\" s\" E-MINE\" REJECTION:OPEN s\" mine\" REJECTION:EMIT-STR 70 REJECTION:END\n" ;

: TOP-LEVEL-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH UNDEFINED-AT-TOP 1 OPENS
   SAY
   SESSION-CAPABILITIES
   UNDEFINED-AT-TOP A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 0 2 0 12 1 s" E-UNDEFINED" DIAG+ PUBLISHES
   A-PATH STOPS-AT-TOP 2 CHANGES
   SAY
   STOPS-AT-TOP A-PATH CHECKS
   A-PATH s" deferred" COMPLETED
   A-PATH 2 EXPECT 3 0 3 4 2 s" E-CHECK-STOPPED" DIAG+ PUBLISHES
   A-PATH ENDS-MIDWAY 3 CHANGES
   SAY
   ENDS-MIDWAY A-PATH CHECKS
   A-PATH s" deferred" COMPLETED
   A-PATH 3 EXPECT 0 16 0 19 2 s" W-CHECK-ENDED" DIAG+ PUBLISHES
   A-PATH ENDS-LAST 4 CHANGES
   SAY
   ENDS-LAST A-PATH 4 s" verified" LISTED
   A-PATH REJECTS-PLACELESS 5 CHANGES
   SAY
   REJECTS-PLACELESS A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 5 EXPECT 0 0 0 0 1 s" E-MINE" DIAG+ PUBLISHES ;

: U3-PATH ( -- str )  s" u3.f" FIXTURE ;
: TEXT-U3-N ( -- str )  s\" : U3 ( n -- ) drop ;\n" ;
: TEXT-U3-BOOL ( -- str )  s\" : U3 ( bool -- ) drop ;\n" ;
: GIVES-U3 ( -- str )  s\" : U3 ( bool -- ) drop ;\n5 U3\n" ;
: REQUIRES-U3 ( -- str )  s\" require u3.f\n5 U3\n" ;

\ u3.f on disk takes the 5; open, it does not.
: TOP-EFFECT-TURNS ( -- )
   U3-PATH TEXT-U3-N FS:WRITE-ALL
   SESSION-INITIALIZE
   A-PATH GIVES-U3 1 OPENS
   SAY
   SESSION-CAPABILITIES
   GIVES-U3 A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 1 2 1 4 1 s" E-MISMATCH" DIAG+ PUBLISHES
   A-PATH REQUIRES-U3 2 CHANGES
   SAY
   REQUIRES-U3 A-PATH 2 s" verified" LISTED
   U3-PATH TEXT-U3-BOOL 1 OPENS
   SAY
   TEXT-U3-BOOL U3-PATH 1 s" verified" LISTED
   U3-PATH TEXT-U3-BOOL BESIDE!
   REQUIRES-U3 A-PATH CHECKS-BESIDE
   A-PATH s" rejected" COMPLETED
   A-PATH 2 EXPECT 1 2 1 4 1 s" E-MISMATCH" DIAG+ PUBLISHES ;

: EVALUATED ( -- str )  s\" s\" : G ( -- n ) 2 ;\" evaluate\n: F ( -- n ) G ;\n" ;

: EVALUATED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH EVALUATED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   EVALUATED A-PATH 1 s" verified" LISTED ;

\ ---- workspace symbols ------------------------------------------------------------

: SYM-A-PATH ( -- str )  s" sym-a.f" FIXTURE ;
: SYM-B-PATH ( -- str )  s" sym-b.f" FIXTURE ;
: SYM-DEP-PATH ( -- str )  s" sym-dep.f" FIXTURE ;
: SYM-DEP-CANON ( -- str )  SYM-DEP-PATH SOURCE-ROOT:CANONICAL drop ;
: TEXT-SYM-A ( -- str )  s\" require sym-dep.f\n: QUX-A ( -- n ) 1 ;\n: ZED ( -- n ) 4 ;\n" ;
: TEXT-SYM-A2 ( -- str )  s\" require sym-dep.f\n: QUX-AA ( -- n ) 1 ;\n" ;
: TEXT-SYM-B ( -- str )  s\" require sym-dep.f\n: QUX-B ( -- n ) 2 ;\n3 constant QUX-K\n" ;
: TEXT-SYM-DEP ( -- str )
   s\" package QD\n: QUX-P ( -- n ) 5 ;\n: QE:QUX-Q ( -- n ) 6 ;\npublic\n: QUX-DEP ( -- n ) 3 ;\nEXPORT QE:QUX-Q\n;package\nvariable QUX-V\n" ;

: SYMBOLS-ASK ( str str -- )
   {: id:str p:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"method\":\"workspace/symbol\",\"params\":" MSG+ p MSG+ s" }" MSG+
   MSG$ FRAMED ;

: SYMBOLS-START ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+ s\" ,\"result\":[" MSG+ ;

: SYMBOL+ ( str n str n n n str -- )
   {: w:str k:n u:str l:n c1:n c2:n p:str :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   s\" {\"name\":\"" MSG+ w MSG+
   s\" \",\"kind\":" MSG+ k INT$ MSG+
   s\" ,\"location\":{\"uri\":\"" MSG+ u MSG+
   s\" \",\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+ s" }}}" MSG+
   p STR:LEN 0 > if s\" ,\"containerName\":\"" MSG+ p MSG+ s\" \"" MSG+ then
   s" }" MSG+ ;

: SYMBOLS-END ( -- )
   s" ]}" MSG+
   HEAR
   MSG$ HEARD ;

\ Params nested past the 64 levels a cursor keeps inline.
100 constant DEEP-NEST

: DEEP-PARAMS ( -- str )
   PAR-B CLEAR
   s\" {\"deep\":" PAR+
   DEEP-NEST 0 ?do s" [" PAR+ loop
   DEEP-NEST 0 ?do s" ]" PAR+ loop
   s\" ,\"query\":\"habu-deep\"}" PAR+
   PAR$ ;

\ No document is open, so the list is empty.
: DEEP-PARAMS-TURNS ( -- )
   s" 3" DEEP-PARAMS SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START SYMBOLS-END ;

: OUTLINE-HEAD ( str str -- )
   {: id:str p:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"method\":\"textDocument/documentSymbol\",\"params\":{\"textDocument\":{\"uri\":\"" MSG+
   p URI-OF MSG+ ;

: OUTLINE-ASK ( str str -- )  OUTLINE-HEAD s\" \"}}}" MSG+ MSG$ FRAMED ;


: AT-ASK-WITH ( str str str n n str -- )
   {: m:str id:str p:str l:n c:n x:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"method\":\"" MSG+ m MSG+
   s\" \",\"params\":{\"textDocument\":{\"uri\":\"" MSG+
   p URI-OF MSG+
   s\" \"},\"position\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c INT$ MSG+ s" }" MSG+
   x MSG+ s" }}" MSG+
   MSG$ FRAMED ;

: AT-ASK ( str str str n n -- )  s" " AT-ASK-WITH ;

: DEFINITION-ASK ( str str n n -- )
   {: id:str p:str l:n c:n :}
   s" textDocument/definition" id p l c AT-ASK ;

: DECLARATION-ASK ( str str n n -- )
   {: id:str p:str l:n c:n :}
   s" textDocument/declaration" id p l c AT-ASK ;

: LOCATED ( str str n n n -- )
   {: id:str u:str l:n c1:n c2:n :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"result\":[{\"uri\":\"" MSG+ u MSG+
   s\" \",\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+ s" }}}]}" MSG+
   HEAR
   MSG$ HEARD ;

\ The dependency's symbols, each under the package the checker recorded it
\ in, folded: QUX-P, private in QD, bare; QE:QUX-Q, public in QE, by its
\ tail; QUX-DEP, public in QD, qualified by the package as recorded; QE:QUX-Q
\ re-exported public in QD, by its tail under QD; and the global QUX-V, bare,
\ in none.
: DEP-SYMBOLS+ ( -- )
   s" QUX-P" 12 SYM-DEP-CANON URI-OF 1 2 7 s" qd" SYMBOL+
   s" qe:QUX-Q" 12 SYM-DEP-CANON URI-OF 2 2 10 s" qe" SYMBOL+
   s" qd:QUX-DEP" 12 SYM-DEP-CANON URI-OF 4 2 9 s" qd" SYMBOL+
   s" qd:QUX-Q" 12 SYM-DEP-CANON URI-OF 5 7 15 s" qd" SYMBOL+
   s" QUX-V" 13 SYM-DEP-CANON URI-OF 7 9 14 s" " SYMBOL+ ;

: TEXT-SYM-DEP2 ( -- str )
   s\" package QD\npublic\n: QUX-NEW ( -- n ) 3 ;\n;package\nvariable QUX-V\n" ;

: DEP2-SYMBOLS+ ( -- )
   s" qd:QUX-NEW" 12 SYM-DEP-CANON URI-OF 2 2 9 s" qd" SYMBOL+
   s" QUX-V" 13 SYM-DEP-CANON URI-OF 4 9 14 s" " SYMBOL+ ;

\ A query lists each definition whose word holds it, check after check, oldest
\ first. A query holding a colon lists as well each word a caller spells
\ qualified whose package is the text before the colon, whole, and whose tail
\ holds the text after it, in another case: QUX-DEP and the re-exported QUX-Q,
\ not QD's private QUX-P nor QE's QUX-Q; QD:QE fits no name, so lists none.
: SYMBOL-TURNS ( -- )
   SYM-DEP-PATH TEXT-SYM-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   SYM-A-PATH TEXT-SYM-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SYM-A SYM-A-PATH 1 s" verified" LISTED
   SYM-B-PATH TEXT-SYM-B 1 OPENS
   SAY
   TEXT-SYM-B SYM-B-PATH 1 s" verified" LISTED
   s" 3" s\" {\"query\":\"qux\"}" SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" QUX-A" 12 SYM-A-PATH URI-OF 1 2 7 s" " SYMBOL+
   DEP-SYMBOLS+
   s" QUX-B" 12 SYM-B-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" QUX-K" 14 SYM-B-PATH URI-OF 2 11 16 s" " SYMBOL+
   SYMBOLS-END
   SYM-A-PATH TEXT-SYM-A2 2 CHANGES
   SAY
   TEXT-SYM-A2 SYM-A-PATH 2 s" verified" LISTED
   s" 4" s\" {\"query\":\"Qux-\"}" SYMBOLS-ASK
   SAY
   s" 4" SYMBOLS-START
   s" QUX-B" 12 SYM-B-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" QUX-K" 14 SYM-B-PATH URI-OF 2 11 16 s" " SYMBOL+
   DEP-SYMBOLS+
   s" QUX-AA" 12 SYM-A-PATH URI-OF 1 2 8 s" " SYMBOL+
   SYMBOLS-END
   s" 5" s\" {\"query\":\"QD:qux\"}" SYMBOLS-ASK
   SAY
   s" 5" SYMBOLS-START
   s" qd:QUX-DEP" 12 SYM-DEP-CANON URI-OF 4 2 9 s" qd" SYMBOL+
   s" qd:QUX-Q" 12 SYM-DEP-CANON URI-OF 5 7 15 s" qd" SYMBOL+
   SYMBOLS-END
   s" 10" s\" {\"query\":\"QD:qe\"}" SYMBOLS-ASK
   SAY
   s" 10" SYMBOLS-START SYMBOLS-END
   s" 6" s\" {\"query\":7}" SYMBOLS-ASK
   s" 7" s" workspace/symbol" ASK
   SAY
   HEAR s" 6" -32602 REJECTED
   HEAR s" 7" -32602 REJECTED
   SYM-DEP-PATH TEXT-SYM-DEP2 FS:WRITE-ALL
   SYM-B-PATH TEXT-SYM-B 2 CHANGES
   SAY
   TEXT-SYM-B SYM-B-PATH 2 s" verified" LISTED
   s" 8" s\" {\"query\":\"qux\"}" SYMBOLS-ASK
   SAY
   s" 8" SYMBOLS-START
   s" QUX-AA" 12 SYM-A-PATH URI-OF 1 2 8 s" " SYMBOL+
   DEP2-SYMBOLS+
   s" QUX-B" 12 SYM-B-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" QUX-K" 14 SYM-B-PATH URI-OF 2 11 16 s" " SYMBOL+
   SYMBOLS-END
   SYM-B-PATH CLOSES
   s" 9" s\" {\"query\":\"qux\"}" SYMBOLS-ASK
   SAY
   SYM-B-PATH -1 EXPECT PUBLISHES
   s" 9" SYMBOLS-START
   DEP-SYMBOLS+
   s" QUX-AA" 12 SYM-A-PATH URI-OF 1 2 8 s" " SYMBOL+
   SYMBOLS-END ;

: TEXT-SYM-DEP3 ( -- str )  s\" \\ no definition remains\n" ;

: EMPTY-TURNS ( -- )
   SYM-DEP-PATH TEXT-SYM-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   SYM-A-PATH TEXT-SYM-A 1 OPENS
   SYM-B-PATH TEXT-SYM-B 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SYM-A SYM-A-PATH 1 s" verified" LISTED
   TEXT-SYM-B SYM-B-PATH 1 s" verified" LISTED
   SYM-DEP-PATH TEXT-SYM-DEP3 FS:WRITE-ALL
   SYM-B-PATH TEXT-SYM-B 2 CHANGES
   SAY
   TEXT-SYM-B SYM-B-PATH 2 s" verified" LISTED
   s" 3" s\" {\"query\":\"qux\"}" SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" QUX-A" 12 SYM-A-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" QUX-B" 12 SYM-B-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" QUX-K" 14 SYM-B-PATH URI-OF 2 11 16 s" " SYMBOL+
   SYMBOLS-END
   SYM-B-PATH CLOSES
   s" 4" s\" {\"query\":\"qux\"}" SYMBOLS-ASK
   SAY
   SYM-B-PATH -1 EXPECT PUBLISHES
   s" 4" SYMBOLS-START
   DEP-SYMBOLS+
   s" QUX-A" 12 SYM-A-PATH URI-OF 1 2 7 s" " SYMBOL+
   SYMBOLS-END ;

\ NAV-RETAIN declared, then declared again with a bare ptr, an effect the
\ registrar would reject.
: TEXT-RETAINED ( -- str )
   s\" TRUSTED: NAV-RETAIN ( -- n ) 1 ;\nTRUSTED: NAV-RETAIN ( -- ^ ) ;\n" ;

\ NAV-WIDE declared, then declared again taking 256 cells; NAV-SAME declared
\ twice with one effect; NAV-ODD malformed with nothing declared before it;
\ NAV-KEPT's body rejected with its signature kept; NAV-LATER after them.
: REDECLARED-TEXT ( -- )
   TXT-B CLEAR
   s\" TRUSTED: NAV-WIDE ( n -- ) drop ;\nTRUSTED: NAV-WIDE (" TXT-B BYTES+
   256 0 ?do s"  n" TXT-B BYTES+ loop
   s\"  -- ) ;\nTRUSTED: NAV-SAME ( -- n ) 1 ;\nTRUSTED: NAV-SAME ( -- n ) 1 ;\n" TXT-B BYTES+
   s\" TRUSTED: NAV-ODD ( -- ^ ) ;\n: NAV-KEPT ( -- n n ) 8 ;\n: NAV-LATER ( -- n ) 2 ;\n" TXT-B BYTES+ ;

: RETAINED-PATH ( -- str )  s" retained.f" FIXTURE ;

: REDECLARED-PATH ( -- str )  s" redeclared.f" FIXTURE ;

\ The load rejects the redeclaration at its name as a duplicate, before its
\ effect (exit 70), and so does the check.
: RETAINED-TURNS ( -- )
   SESSION-INITIALIZE
   RETAINED-PATH TEXT-RETAINED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RETAINED RETAINED-PATH CHECKS
   RETAINED-PATH s" rejected" COMPLETED
   RETAINED-PATH 1 EXPECT 1 9 1 19 1 s" E-DUPLICATE-DEFINITION" DIAG+ PUBLISHES
   s" 3" s\" {\"query\":\"nav-retain\"}" SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" NAV-RETAIN" 12 RETAINED-PATH URI-OF 0 9 19 s" " SYMBOL+
   SYMBOLS-END ;

\ Each rejection is published, each redeclaration as a duplicate at its name, as
\ the load rejects it before its effect.
: REDECLARED-TURNS ( -- )
   REDECLARED-TEXT
   SESSION-INITIALIZE
   REDECLARED-PATH TXT$ 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TXT$ REDECLARED-PATH CHECKS
   REDECLARED-PATH s" rejected" COMPLETED
   REDECLARED-PATH 1 EXPECT
   1 9 1 17 1 s" E-DUPLICATE-DEFINITION" DIAG+
   3 9 3 17 1 s" E-DUPLICATE-DEFINITION" DIAG+
   4 22 4 23 1 s" E-BAD-STORED-SIGNATURE" DIAG+
   5 22 5 23 1 s" E-MISMATCH" DIAG+
   PUBLISHES
   s" 3" s\" {\"query\":\"nav\"}" SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" NAV-WIDE" 12 REDECLARED-PATH URI-OF 0 9 17 s" " SYMBOL+
   s" NAV-SAME" 12 REDECLARED-PATH URI-OF 2 9 17 s" " SYMBOL+
   s" NAV-ODD" 12 REDECLARED-PATH URI-OF 4 9 16 s" " SYMBOL+
   s" NAV-KEPT" 12 REDECLARED-PATH URI-OF 5 2 10 s" " SYMBOL+
   s" NAV-LATER" 12 REDECLARED-PATH URI-OF 6 2 11 s" " SYMBOL+
   SYMBOLS-END ;

: REP-DEP-PATH ( -- str )  s" rep-dep.f" FIXTURE ;
: REP-DEP-CANON ( -- str )  REP-DEP-PATH SOURCE-ROOT:CANONICAL drop ;
: REP-PATH ( -- str )  s" rep.f" FIXTURE ;
: TEXT-REP-DEP ( -- str )  s\" : REV-SHARED ( -- n ) 7 ;\n" ;
: TEXT-REP ( -- str )
   s\" include rep-dep.f\nundefine REV-SHARED\ninclude rep-dep.f\n" ;

: REINCLUDE-TURNS ( -- )
   REP-DEP-PATH TEXT-REP-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   REP-PATH TEXT-REP 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-REP REP-PATH 1 s" verified" LISTED
   s" 3" s\" {\"query\":\"rev-shared\"}" SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" REV-SHARED" 12 REP-DEP-CANON URI-OF 0 2 12 s" " SYMBOL+
   SYMBOLS-END ;

\ od-dep.f on disk, and the other text its open document holds, whose first
\ line is longer in bytes than in characters.
: OD-DEP-PATH ( -- str )  s" od-dep.f" FIXTURE ;
: OD-PATH ( -- str )  s" od.f" FIXTURE ;
: TEXT-OD-DISK ( -- str )  s\" ( disk )\n: REV-DISK ( -- n ) 7 ;\n" ;
: TEXT-OD-EDIT ( -- str )
   s\" ( unsaved é🙂 comment )\n: REV-EDIT ( -- n ) 8 ;\n" ;
: TEXT-OD ( -- str )  s\" require od-dep.f\n: REV-A ( -- n ) 1 ;\n" ;

\ od-twin.f, a symlink to od-dep.f, and the other text its open document
\ holds, whose definitions are on other lines than od-dep.f's.
: OD-TWIN-PATH ( -- str )  s" od-twin.f" FIXTURE ;
: TEXT-OD-TWIN ( -- str )
   s\" \\ twin\n\n: REV-TWIN ( -- n ) 9 ;\n: REV-USE ( -- n ) REV-TWIN ;\n" ;

: OPEN-DEP-TURNS ( -- )
   OD-DEP-PATH TEXT-OD-DISK FS:WRITE-ALL
   SESSION-INITIALIZE
   OD-DEP-PATH TEXT-OD-EDIT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-OD-EDIT OD-DEP-PATH 1 s" verified" LISTED
   OD-PATH TEXT-OD 1 OPENS
   SAY
   TEXT-OD OD-PATH 1 s" verified" LISTED
   s" 3" s\" {\"query\":\"rev-\"}" SYMBOLS-ASK
   s" 4" OD-DEP-PATH OUTLINE-ASK
   SAY
   s" 3" SYMBOLS-START
   s" REV-EDIT" 12 OD-DEP-PATH URI-OF 1 2 10 s" " SYMBOL+
   s" REV-A" 12 OD-PATH URI-OF 1 2 7 s" " SYMBOL+
   SYMBOLS-END
   s" 4" SYMBOLS-START
   s" REV-EDIT" 12 OD-DEP-PATH URI-OF 1 2 10 s" " SYMBOL+
   SYMBOLS-END
   s" od-dep.f" OD-TWIN-PATH FS:MAKE-SYMLINK
   OD-TWIN-PATH TEXT-OD-TWIN 1 OPENS
   SAY
   TEXT-OD-TWIN OD-TWIN-PATH 1 s" verified" LISTED
   TEXT-OD OD-PATH 1 s" verified" LISTED
   s" 5" OD-TWIN-PATH OUTLINE-ASK
   s" 6" OD-DEP-PATH OUTLINE-ASK
   s" 7" OD-TWIN-PATH 3 19 DEFINITION-ASK
   SAY
   s" 5" SYMBOLS-START
   s" REV-TWIN" 12 OD-TWIN-PATH URI-OF 2 2 10 s" " SYMBOL+
   s" REV-USE" 12 OD-TWIN-PATH URI-OF 3 2 9 s" " SYMBOL+
   SYMBOLS-END
   s" 6" SYMBOLS-START
   s" REV-EDIT" 12 OD-DEP-PATH URI-OF 1 2 10 s" " SYMBOL+
   SYMBOLS-END
   s" 7" OD-TWIN-PATH URI-OF 2 2 10 LOCATED
   OD-TWIN-PATH CLOSES
   SAY
   OD-TWIN-PATH -1 EXPECT PUBLISHES
   TEXT-OD OD-PATH 1 s" verified" LISTED
   OD-DEP-PATH CLOSES
   s" 8" s\" {\"query\":\"rev-\"}" SYMBOLS-ASK
   SAY
   OD-DEP-PATH -1 EXPECT PUBLISHES
   s" 8" SYMBOLS-START
   s" REV-EDIT" 12 OD-DEP-PATH URI-OF 1 2 10 s" " SYMBOL+
   s" REV-A" 12 OD-PATH URI-OF 1 2 7 s" " SYMBOL+
   SYMBOLS-END
   TEXT-OD OD-PATH 1 s" verified" LISTED
   s" 9" s\" {\"query\":\"rev-\"}" SYMBOLS-ASK
   SAY
   s" 9" SYMBOLS-START
   s" REV-DISK" 12 OD-DEP-PATH SOURCE-ROOT:CANONICAL drop URI-OF 1 2 10 s" " SYMBOL+
   s" REV-A" 12 OD-PATH URI-OF 1 2 7 s" " SYMBOL+
   SYMBOLS-END ;

: LENGTH-TEXT ( -- )
   TXT-B CLEAR
   s\" : Q ( -- ) ;\n" TXT-B BYTES+
   3 0 ?do
      36 0 ?do
         s" : " TXT-B BYTES+
         s" QXZ" STR:DATA j + c@ TXT-B APPEND-BYTE
         s" ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789" STR:DATA i + c@ TXT-B APPEND-BYTE
         s\"  ( -- ) ;\n" TXT-B BYTES+
      loop
   loop ;

variable LENGTH-N

: LENGTH-DIR ( -- str )  s" dddd" STR:DATA LENGTH-N @ >str FIXTURE ;

: LENGTH-PATH ( -- str )
   LENGTH-DIR drop
   s" /g.f" PATH-B BYTES+
   PATH-B SPAN$ BLEN>N >str ;

: LENGTH-TURNS ( -- )
   LENGTH-DIR FS:MAKE-DIR
   SESSION-INITIALIZE
   LENGTH-PATH TXT$ 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TXT$ LENGTH-PATH 1 s" verified" LISTED
   s" 3" s\" {\"query\":\"z9\"}" SYMBOLS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" Z9" 12 LENGTH-PATH URI-OF 108 2 4 s" " SYMBOL+
   SYMBOLS-END ;

\ ---- go to definition --------------------------------------------------------

: DEF-A-PATH ( -- str )  s" def-a.f" FIXTURE ;
: DEF-B-PATH ( -- str )  s" def-b.f" FIXTURE ;
: DEF-DEP-PATH ( -- str )  s" def-dep.f" FIXTURE ;
: DEF-DEP-CANON ( -- str )  DEF-DEP-PATH SOURCE-ROOT:CANONICAL drop ;

: TEXT-DEF-A ( -- str )
   s\" : DEF-ONE ( -- n ) 1 ;\n: DEF-TWO ( -- n ) DEF-ONE  1 + ;\n: DEF-THREE ( -- n ) s\" é\" drop DEF-ONE ;\n" ;

: TEXT-DEF-DEP ( -- str )
   s\" package DD\npublic\n: DEF-PUB ( -- n ) 3 ;\n;package\n: DEF-DEP ( -- n ) 4 ;\n" ;

: TEXT-DEF-B ( -- str )
   s\" require def-dep.f\n: DEF-USE ( -- n ) DEF-DEP DD:DEF-PUB + ;\n" ;

: NOWHERE ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+ s\" ,\"result\":[]}" MSG+
   HEAR
   MSG$ HEARD ;

: MISSING-REQUEST-TURNS ( -- )
   SESSION-INITIALIZE
   SR-PATH TEXT-SR 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SR SR-PATH CHECKS
   SR-PATH s" rejected" COMPLETED
   SR-PATH 1 EXPECT 0 8 0 16 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES
   SR-NEW-PATH TEXT-SV-NEW FS:WRITE-ALL
   s" 3" SR-PATH 1 2 DEFINITION-ASK
   SAY
   TEXT-SR SR-PATH 1 s" verified" LISTED
   s" 3" NOWHERE ;

: UNREAD-REQUEST-TURNS ( -- )
   UR-DEP-PATH TEXT-SV-NEW FS:WRITE-ALL
   UR-DEP-PATH 0 FS:CHMOD-MODE
   SESSION-INITIALIZE
   UR-PATH TEXT-UR 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-UR UR-PATH CHECKS
   UR-PATH s" rejected" COMPLETED
   UR-PATH 1 EXPECT 0 8 0 16 1 s" E-UNREADABLE-SOURCE" DIAG+ PUBLISHES
   s" 3" UR-PATH 1 2 DEFINITION-ASK
   SAY
   TEXT-UR UR-PATH CHECKS
   UR-PATH s" rejected" COMPLETED
   UR-PATH 1 EXPECT 0 8 0 16 1 s" E-UNREADABLE-SOURCE" DIAG+ PUBLISHES
   s" 3" NOWHERE
   s" 4" UR-PATH 1 2 DEFINITION-ASK
   SAY
   s" 4" NOWHERE
   UR-DEP-PATH FS:MODE-0644 FS:CHMOD-MODE
   s" 5" UR-PATH 1 2 DEFINITION-ASK
   SAY
   TEXT-UR UR-PATH 1 s" verified" LISTED
   s" 5" NOWHERE ;

: DEF-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEF-A-PATH 1 CLEAN
   s" 3" DEF-A-PATH 1 19 DEFINITION-ASK
   s" 4" DEF-A-PATH 1 25 DEFINITION-ASK
   s" 5" DEF-A-PATH 2 33 DEFINITION-ASK
   s" 6" DEF-A-PATH 1 26 DEFINITION-ASK
   s" 7" DEF-A-PATH 1 27 DEFINITION-ASK
   s" 8" DEF-A-PATH 1 2 DEFINITION-ASK
   s" 9" DEF-A-PATH 1 -1 DEFINITION-ASK
   SAY
   s" 3" DEF-A-PATH URI-OF 0 2 9 LOCATED
   s" 4" DEF-A-PATH URI-OF 0 2 9 LOCATED
   s" 5" DEF-A-PATH URI-OF 0 2 9 LOCATED
   s" 6" DEF-A-PATH URI-OF 0 2 9 LOCATED
   s" 7" NOWHERE
   s" 8" NOWHERE
   HEAR s" 9" -32602 REJECTED ;

\ A case that navigates into the tree finds its target's line or byte in the
\ file as it stands, not by a number every edit above the target moves.
DYNAMIC-BUFFER TREE-TEXT u8
: TREE-ROOM ( n -- ^u8 )
   1+ TREE-TEXT-RESERVE 0 TREE-TEXT ;
: TREE-READ ( str -- n )
   [: TREE-ROOM ;] SOURCE:READ-WHOLE-FILE ;
\ The text of the file at PATH, held until the next read.
: TREE$ ( str -- str )
   TREE-READ 0 TREE-TEXT swap >str ;

\ A file with no such line cannot hold the case's target.
: LINE-START ( n str -- n )
   {: size:n t:str :}
   size 0 ?do
      i 0= if 0 0= else i 1- TREE-TEXT c@ 10 = then
      if i TREE-TEXT size i - >str t STR:STARTS-WITH? if i unloop exit then then
   loop
   SB-RESET s" lsp-test: no line starts with " SB-APPEND t SB-APPEND
   SB$ EXIT-STATUS:FAILURE die ;

\ PATH and the line, counted from 0 as LSP positions are, of the first line of
\ the file there that starts with TEXT.
: PATH-LINE ( str str -- str n )
   {: p:str t:str :}
   p TREE-READ t LINE-START {: at:n :}
   p 0 at 0 ?do i TREE-TEXT c@ 10 = if 1+ then loop ;

: URI-LINE ( str str -- str n )
   PATH-LINE {: at:n :} URI-OF at ;

\ roles.f's NOMINAL-PROVIDER is a dictionary call; pointer-storage.f calls
\ nothing through the dictionary.
: AIO-PATH ( -- str )  s" src/lib/aio.f" IN-TREE ;
: AIO-PTR-PATH ( -- str )  s" src/core/pointer-storage.f" IN-TREE ;

: SUMTYPE-DEF-TURNS ( -- )
   SESSION-INITIALIZE
   AIO-PATH AIO-PATH TREE$ 1 OPENS
   SAY
   SESSION-CAPABILITIES
   AIO-PATH TREE$ AIO-PATH CHECKS
   AIO-PATH s" verified" COMPLETED
   AIO-PATH 1 EXPECT PUBLISHES
   s" 3" AIO-PATH s"    res 0 >= if res AIO-OUTCOME:READY" PATH-LINE 32 DEFINITION-ASK
   s" 4" AIO-PATH s"    r REC.TIMED-OUT @ 0 <> if AIO-OUTCOME:TIMED-OUT" PATH-LINE 42 DEFINITION-ASK
   s" 5" AIO-PATH s"    res ERR-CANCELED negate = if AIO-OUTCOME:CANCELLED" PATH-LINE 45 DEFINITION-ASK
   s" 6" AIO-PATH s"    res negate AIO-OUTCOME:REJECTED" PATH-LINE 27 DEFINITION-ASK
   s" 7" AIO-PATH s"    f FD>N events timeout MS>N HOST-POLL" PATH-LINE 5 DEFINITION-ASK
   s" 8" AIO-PATH s"    f FD>N events timeout MS>N HOST-POLL" PATH-LINE 25 DEFINITION-ASK
   s" 9" AIO-PATH s"    timeout MS>N HOST-TIMEOUT" PATH-LINE 11 DEFINITION-ASK
   s" 10" AIO-PATH s"    f FD>N buf cap count off KIND-READ" PATH-LINE 5 DEFINITION-ASK
   s" 14" AIO-PATH s" TASK:+USER AIO-REGISTERED n" PATH-LINE 0 DEFINITION-ASK
   s" 15" AIO-PATH s" create KIND-OPS" PATH-LINE 0 DEFINITION-ASK
   s" 16" AIO-PATH s" create NL-BYTE" PATH-LINE 0 DEFINITION-ASK
   s" 17" AIO-PATH s" PTR-VARIABLE SQ-BASE" PATH-LINE 2 DEFINITION-ASK
   s" 18" AIO-PATH s" PTR-VARIABLE CQ-BASE" PATH-LINE 2 DEFINITION-ASK
   s" 19" AIO-PATH s" PTR-VARIABLE SQE-BASE" PATH-LINE 2 DEFINITION-ASK
   SAY
   s" 3" AIO-PATH s"    VARIANT ready" URI-LINE 11 16 LOCATED
   s" 4" AIO-PATH s"    VARIANT timed-out" URI-LINE 11 20 LOCATED
   s" 5" AIO-PATH s"    VARIANT cancelled" URI-LINE 11 20 LOCATED
   s" 6" AIO-PATH s"    VARIANT rejected" URI-LINE 11 19 LOCATED
   s" 7" NOWHERE
   s" 8" NOWHERE
   s" 9" NOWHERE
   s" 10" NOWHERE
   s" 14" NOWHERE
   s" 15" NOWHERE
   s" 16" NOWHERE
   s" 17" AIO-PTR-PATH s" TRUSTED: PTR-VARIABLE" URI-LINE 9 21 LOCATED
   s" 18" AIO-PTR-PATH s" TRUSTED: PTR-VARIABLE" URI-LINE 9 21 LOCATED
   s" 19" AIO-PTR-PATH s" TRUSTED: PTR-VARIABLE" URI-LINE 9 21 LOCATED
   AIO-PTR-PATH s\" \\ changed\n" 1 OPENS
   SAY
   AIO-PTR-PATH 1 EXPECT PUBLISHES
   AIO-PATH TREE$ AIO-PATH CHECKS
   AIO-PATH s" verified" COMPLETED
   AIO-PATH 1 EXPECT PUBLISHES
   s" 20" AIO-PATH s" PTR-VARIABLE SQ-BASE" PATH-LINE 2 DEFINITION-ASK
   SAY
   s" 20" NOWHERE ;

\ A constructor's MATCH arm is a source reference that checked use collection
\ does not report. A rename of its generated word cannot safely edit the
\ declaration and call while leaving that arm spelling behind.
: CHOICE-PATH ( -- str )  s" sumtype-rename.f" FIXTURE ;
: CHOICE-TEXT ( -- str )
   s\" SUMTYPE choice\n  VARIANT red ;VARIANT\n  VARIANT blue ;VARIANT\n;SUMTYPE\n: PICK ( -- choice ) CHOICE:RED ;\n: PICK-CODE ( choice -- n ) MATCH choice red OF 1 ENDOF blue OF 2 ENDOF ;MATCH ;\n" ;

: VARIANT-DEF-PATH ( -- str )  s" variant-definer-rename.f" FIXTURE ;
: VARIANT-DEF-TEXT ( -- str )
   s\" : VARIANT ( n -- ) create , does> ( -- n ) @ ;\n7 VARIANT SEVEN\n: READ-SEVEN ( -- n ) SEVEN ;\n" ;

: PRIM-PATH ( -- str )  s" prim-nav.f" FIXTURE ;
: PRIM-SOURCE-PATH ( -- str )  s" src/habu/prims.f" IN-TREE ;
: SCRIPT-ARGV-PATH ( -- str )  s" src/os/script-argv.f" IN-TREE ;
: TEXT-PRIM-NAV ( -- str )
   s\" : PRIM-MUL ( -- n ) 2 3 * ;\n2 3 * drop\n' * drop\nundefine *\n: * ( n n -- n ) + ;\n: PRIM-SHADOW ( -- n ) 2 3 * ;\nscript-argc drop\nscript-arg-start drop\nundefine script-argc\n: script-argc ( -- n ) 7 ;\nscript-argc drop\n" ;

: PRIM-DEF-TURNS ( -- )
   SESSION-INITIALIZE
   PRIM-PATH TEXT-PRIM-NAV 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PRIM-NAV PRIM-PATH 1 s" verified" LISTED
   s" 3" PRIM-PATH 0 24 DEFINITION-ASK
   s" 4" PRIM-PATH 1 4 DEFINITION-ASK
   s" 5" PRIM-PATH 2 2 DEFINITION-ASK
   s" 6" PRIM-PATH 5 27 DEFINITION-ASK
   s" 7" PRIM-PATH 0 24 DECLARATION-ASK
   s" 8" PRIM-PATH 6 2 DEFINITION-ASK
   s" 9" PRIM-PATH 6 2 DECLARATION-ASK
   s" 10" PRIM-PATH 7 2 DEFINITION-ASK
   s" 11" PRIM-PATH 7 2 DECLARATION-ASK
   s" 12" PRIM-PATH 10 2 DEFINITION-ASK
   s" 13" PRIM-PATH 10 2 DECLARATION-ASK
   SAY
   s" 3" PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 LOCATED
   s" 4" PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 LOCATED
   s" 5" PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 LOCATED
   s" 6" PRIM-PATH URI-OF 4 2 3 LOCATED
   s" 7" PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 LOCATED
   s" 8" SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " URI-LINE 2 13 LOCATED
   s" 9" SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " URI-LINE 2 13 LOCATED
   s" 10" SCRIPT-ARGV-PATH s" : SCRIPT-ARG-START " URI-LINE 2 18 LOCATED
   s" 11" SCRIPT-ARGV-PATH s" : SCRIPT-ARG-START " URI-LINE 2 18 LOCATED
   s" 12" PRIM-PATH URI-OF 9 2 13 LOCATED
   s" 13" PRIM-PATH URI-OF 9 2 13 LOCATED ;

: PRIM-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   PRIM-PATH TEXT-PRIM-NAV 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PRIM-NAV PRIM-PATH 1 s" verified" LISTED
   PRIM-SOURCE-PATH s\" \\ changed\n" 1 OPENS
   SAY
   PRIM-SOURCE-PATH 1 EXPECT PUBLISHES
   PRIM-PATH 1 EXPECT PUBLISHES
   s" 3" PRIM-PATH 0 24 DEFINITION-ASK
   SAY
   s" 3" NOWHERE
   PRIM-SOURCE-PATH CLOSES
   SAY
   PRIM-SOURCE-PATH -1 EXPECT PUBLISHES
   TEXT-PRIM-NAV PRIM-PATH 1 s" verified" LISTED
   s" 4" PRIM-PATH 0 24 DEFINITION-ASK
   SAY
   s" 4" PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 LOCATED ;

: ENGINE-OPEN-SOURCE ( -- str )
   SCRIPT-ARGV-PATH TREE-READ {: size:n :}
   32 size s" : SCRIPT-ARGC " LINE-START TREE-TEXT c!
   0 TREE-TEXT size >str ;

: ENGINE-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   PRIM-PATH TEXT-PRIM-NAV 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PRIM-NAV PRIM-PATH 1 s" verified" LISTED
   SCRIPT-ARGV-PATH ENGINE-OPEN-SOURCE 1 OPENS
   SAY
   SCRIPT-ARGV-PATH 1 EXPECT PUBLISHES
   PRIM-PATH 1 EXPECT PUBLISHES
   s" 3" PRIM-PATH 6 2 DEFINITION-ASK
   s" 4" PRIM-PATH 7 2 DEFINITION-ASK
   SAY
   s" 3" NOWHERE
   s" 4" NOWHERE ;

: PREFIX-SOURCE-PATH ( -- str )  s" src/core/sumtype.f" IN-TREE ;
: PREFIX-TARGET-PATH ( -- str )
   HB-TARGET-MACOS? if s" src/os/macos/target.f" IN-TREE exit then
   s" src/os/linux/target.f" IN-TREE ;
: PREFIX-USE-PATH ( -- str )  s" prefix-origin.f" FIXTURE ;
: PREFIX-USE ( -- str )
   s\" NEWTYPE prefix-role\n: target-probe ( -- bool ) HB-TARGET-MACOS? ;\n: pre-cap ( -- n ) PATH-CAP ;\n" ;

: PREFIX-STRUCT-PATH ( -- str )  s" prefix-structure.f" FIXTURE ;
: PREFIX-STRUCT ( -- str )
   s\" 8 constant STRUCT-NAV-WIDTH 1 constant S\nBEGIN-STRUCTURE STRUCT-NAV\nSTRUCT-NAV-WIDTH +FIELD STRUCT-NAV.F\nchar S drop\n' STRUCT-NAV-WIDTH drop\nEND-STRUCTURE\n: STRUCT-SKIP ( -- ) parse-name drop ;\nparses: STRUCT-SKIP 1\nBEGIN-STRUCTURE STRUCT-NAV-2\nSTRUCT-SKIP STRUCT-NAV-WIDTH\n8 +FIELD STRUCT-NAV-2.F\nEND-STRUCTURE\nBEGIN-STRUCTURE STRUCT-NAV-3\n' STRUCT-SKIP drop\nSTRUCT-NAV-WIDTH +FIELD STRUCT-NAV-3.F\nEND-STRUCTURE\n" ;

: PREFIX-DEF-TURNS ( -- )
   SESSION-INITIALIZE
   PREFIX-USE-PATH PREFIX-USE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   PREFIX-USE PREFIX-USE-PATH 1 s" verified" LISTED
   s" 3" PREFIX-USE-PATH 0 2 DEFINITION-ASK
   s" 4" PREFIX-USE-PATH 0 2 DECLARATION-ASK
   s" 5" PREFIX-USE-PATH 1 28 DEFINITION-ASK
   s" 6" PREFIX-USE-PATH 1 28 DECLARATION-ASK
   s" 10" PREFIX-USE-PATH 2 20 DEFINITION-ASK
   SAY
   s" 3" NOWHERE
   s" 4" NOWHERE
   s" 5" PREFIX-TARGET-PATH s" : HB-TARGET-MACOS? " URI-LINE 2 18 LOCATED
   s" 6" PREFIX-TARGET-PATH s" : HB-TARGET-MACOS? " URI-LINE 2 18 LOCATED
   s" 10" NOWHERE
   PREFIX-SOURCE-PATH s\" \\ changed\n" 1 OPENS
   SAY
   PREFIX-SOURCE-PATH 1 EXPECT PUBLISHES
   PREFIX-USE-PATH 1 EXPECT PUBLISHES
   s" 7" PREFIX-USE-PATH 0 2 DEFINITION-ASK
   SAY
   s" 7" NOWHERE ;

: PREFIX-STRUCT-TURNS ( -- )
   SESSION-INITIALIZE
   PREFIX-STRUCT-PATH PREFIX-STRUCT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   PREFIX-STRUCT PREFIX-STRUCT-PATH 1 s" verified" LISTED
   s" 8" PREFIX-STRUCT-PATH 1 2 DEFINITION-ASK
   s" 9" PREFIX-STRUCT-PATH 2 2 DEFINITION-ASK
   s" 10" PREFIX-STRUCT-PATH 2 18 DEFINITION-ASK
   s" 11" PREFIX-STRUCT-PATH 3 5 DEFINITION-ASK
   s" 12" PREFIX-STRUCT-PATH 4 3 DEFINITION-ASK
   s" 13" PREFIX-STRUCT-PATH 5 2 DEFINITION-ASK
   s" 14" PREFIX-STRUCT-PATH 9 13 DEFINITION-ASK
   s" 15" PREFIX-STRUCT-PATH 13 3 DEFINITION-ASK
   s" 16" PREFIX-STRUCT-PATH 14 3 DEFINITION-ASK
   SAY
   s" 8" NOWHERE
   s" 9" PREFIX-STRUCT-PATH URI-OF 0 11 27 LOCATED
   s" 10" NOWHERE
   s" 11" NOWHERE
   s" 12" PREFIX-STRUCT-PATH URI-OF 0 11 27 LOCATED
   s" 13" NOWHERE
   s" 14" NOWHERE
   s" 15" PREFIX-STRUCT-PATH URI-OF 6 2 13 LOCATED
   s" 16" PREFIX-STRUCT-PATH URI-OF 0 11 27 LOCATED ;

: PREFIX-SHADOW-PATH ( -- str )  s" prefix-shadow.f" FIXTURE ;
: PREFIX-SHADOW ( -- str )
   s\" package REVIEW\nTYPED-VARIABLE a n\nTYPED-VARIABLE TYPED-VARIABLE n\n;package\n" ;

: PREFIX-SHADOW-TURNS ( -- )
   SESSION-INITIALIZE
   PREFIX-SHADOW-PATH PREFIX-SHADOW 1 OPENS
   SAY
   SESSION-CAPABILITIES
   PREFIX-SHADOW PREFIX-SHADOW-PATH 1 s" verified" LISTED
   s" 3" PREFIX-SHADOW-PATH 2 2 DEFINITION-ASK
   SAY
   s" 3" NOWHERE ;

: DEF-OD-DEP-PATH ( -- str )  s" def-od-dep.f" FIXTURE ;
: DEF-OD-DEP-CANON ( -- str )  DEF-OD-DEP-PATH SOURCE-ROOT:CANONICAL drop ;
: DEF-OD-PATH ( -- str )  s" def-od.f" FIXTURE ;
: TEXT-DEF-OD-DISK ( -- str )
   s\" : DEF-DEPA ( -- n ) 1 ;\n: DEF-DEPB ( -- n n ) 2 3 ;\n" ;
: TEXT-DEF-OD-EDIT ( -- str )
   s\" \\ one\n\\ two\n\\ three\n: DEF-DEPB ( -- n n ) 2 3 ;\n: DEF-DEPA ( -- n ) 1 ;\n" ;
: TEXT-DEF-OD ( -- str )
   s\" require def-od-dep.f\n: DEF-USE ( -- n ) DEF-DEPA DEF-DEPB + + ;\n" ;

: DEF-NOT-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   s" 3" DEF-A-PATH 1 19 DEFINITION-ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32602 REJECTED ;

: DEF-BEFORE-CHECK-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-A 1 OPENS
   s" 3" DEF-A-PATH 1 19 DEFINITION-ASK
   s" textDocument/didClose" s\" {\"textDocument\":{}}" LSP:E-LSP-PARAMS UNAPPLIED
   SAY
   SESSION-CAPABILITIES
   DEF-A-PATH 1 CLEAN
   s" 3" DEF-A-PATH URI-OF 0 2 9 LOCATED ;

: TEXT-DEF-A-MOVED ( -- str )
   s\" \\ two lines\n\\ above\n: DEF-ONE ( -- n ) 1 ;\n: DEF-TWO ( -- n ) DEF-ONE 1 + ;\n: DEF-THREE ( -- n ) s\" é\" drop DEF-ONE ;\n" ;

: DEF-AFTER-CHANGE-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEF-A-PATH 1 CLEAN
   DEF-A-PATH TEXT-DEF-A-MOVED 2 CHANGES
   s" 3" DEF-A-PATH 3 19 DEFINITION-ASK
   SAY
   DEF-A-PATH 2 CLEAN
   s" 3" DEF-A-PATH URI-OF 2 2 9 LOCATED ;

: TEXT-DEF-C ( -- str )
   s\" : DEF-ONE ( -- n ) 1 ;\n: DEF-TWO ( -- n ) 2 ;\n: DEF-SUM ( -- n ) DEF-ONE DEF-TWO + ;\n" ;

: TEXT-DEF-C-SWAPPED ( -- str )
   s\" : DEF-ONE ( -- n ) 1 ;\n: DEF-TWO ( -- n ) 2 ;\n: DEF-SUM ( -- n ) DEF-TWO DEF-ONE + ;\n" ;

\ ---- document symbols --------------------------------------------------------

: SYM-NONE-PATH ( -- str )  s" sym-none.f" FIXTURE ;
: TEXT-SYM-NONE ( -- str )  s\" \\ no definition\n" ;

: OUTLINE-TURNS ( -- )
   SYM-DEP-PATH TEXT-SYM-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   SYM-A-PATH TEXT-SYM-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SYM-A SYM-A-PATH 1 s" verified" LISTED
   SYM-B-PATH TEXT-SYM-B 1 OPENS
   SAY
   TEXT-SYM-B SYM-B-PATH 1 s" verified" LISTED
   SYM-NONE-PATH TEXT-SYM-NONE 1 OPENS
   SAY
   TEXT-SYM-NONE SYM-NONE-PATH 1 s" verified" LISTED
   s" 3" SYM-A-PATH OUTLINE-ASK
   s" 4" SYM-B-PATH OUTLINE-ASK
   s" 5" SYM-NONE-PATH OUTLINE-ASK
   s" 6" DEF-A-PATH OUTLINE-ASK
   s" 7" s" textDocument/documentSymbol" ASK
   SAY
   s" 3" SYMBOLS-START
   s" QUX-A" 12 SYM-A-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" ZED" 12 SYM-A-PATH URI-OF 2 2 5 s" " SYMBOL+
   SYMBOLS-END
   s" 4" SYMBOLS-START
   s" QUX-B" 12 SYM-B-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" QUX-K" 14 SYM-B-PATH URI-OF 2 11 16 s" " SYMBOL+
   SYMBOLS-END
   s" 5" SYMBOLS-START SYMBOLS-END
   HEAR s" 6" -32602 REJECTED
   HEAR s" 7" -32602 REJECTED ;

: HIERARCHICAL-CLIENT ( -- )
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":" MSG+
   s\" {\"textDocument\":{\"documentSymbol\":{\"hierarchicalDocumentSymbolSupport\":true}}}}}" MSG+
   MSG$ FRAMED ;

: OUTLINE-AFTER-CHANGE-TURNS ( -- )
   SYM-DEP-PATH TEXT-SYM-DEP FS:WRITE-ALL
   HIERARCHICAL-CLIENT
   SYM-A-PATH TEXT-SYM-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-SYM-A SYM-A-PATH 1 s" verified" LISTED
   SYM-A-PATH TEXT-SYM-A2 2 CHANGES
   s" 3" SYM-A-PATH OUTLINE-ASK
   SAY
   TEXT-SYM-A2 SYM-A-PATH 2 s" verified" LISTED
   s" 3" SYMBOLS-START
   s" QUX-AA" 12 SYM-A-PATH URI-OF 1 2 8 s" " SYMBOL+
   SYMBOLS-END
   s" 4" SYM-A-PATH OUTLINE-ASK
   SYM-A-PATH TEXT-SYM-A 3 CHANGES
   SAY
   HEAR s" 4" -32801 REJECTED
   TEXT-SYM-A SYM-A-PATH 3 s" verified" LISTED
   s" 5" SYM-A-PATH OUTLINE-ASK
   SAY
   s" 5" SYMBOLS-START
   s" QUX-A" 12 SYM-A-PATH URI-OF 1 2 7 s" " SYMBOL+
   s" ZED" 12 SYM-A-PATH URI-OF 2 2 5 s" " SYMBOL+
   SYMBOLS-END ;

\ ---- hover -------------------------------------------------------------------

: INITIALIZE-AS ( str -- )
   {: f:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{\"textDocument\":{\"hover\":{\"contentFormat\":" MSG+
   f MSG+ s" }}}}}" MSG+
   MSG$ FRAMED ;

: PLAIN-CLIENT ( -- )  s\" [\"plaintext\"]" INITIALIZE-AS ;

: HOVER-ASK ( str str n n -- )
   {: id:str p:str l:n c:n :}
   s" textDocument/hover" id p l c AT-ASK ;

: HV+ ( str -- )  TXT-B BYTES+ ;

\ A path as a hover names its file: relative to the working directory, which
\ the server shares, when the file lies inside it, else the path.
: WHERE+ ( str -- )  SOURCE-ROOT:CWD$ SOURCE-ROOT:RELATIVE HV+ ;

\ The next frame answers the request with this id's JSON text with a hover of
\ this kind, whose value TXT-B holds, over characters C1 to C2 of line L.
: HOVERED ( str str n n n -- )
   {: id:str k:str l:n c1:n c2:n :}
   PAR-B CLEAR TXT$ TEXT+
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"result\":{\"contents\":{\"kind\":\"" MSG+ k MSG+
   s\" \",\"value\":" MSG+ PAR$ MSG+
   s\" },\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+ s" }}}}" MSG+
   HEAR
   MSG$ HEARD ;

: HOVER-A-PATH ( -- str )  s" hover-a.f" IN-TREE ;
: TEXT-HOVER-A ( -- str )
   s\" package HV\n: HV-ONE ( -- n ) 1 ;\n: HV-TWO ( -- n ) HV-ONE 1 + ;\n;package\n" ;

: TEXT-HOVER-A-MOVED ( -- str )
   s\" \\ two lines\n\\ above\npackage HV\n: HV-ONE ( -- n ) 1 ;\n: HV-TWO ( -- n ) HV-ONE 1 + ;\n;package\n" ;

\ HV-ONE's lines, declared on this 1-based line.
: HV-ONE-LINES ( n -- )
   {: line:n :}
   s\" : HV-ONE ( -- n )\n\\ package hv, hover-a.f:" HV+
   SB-RESET line FMT:SB-INT SB$ HV+ ;

: HV-ONE-MD ( n -- )
   TXT-B CLEAR s\" ```habu\n" HV+ HV-ONE-LINES s\" \n```" HV+ ;

: HOVER-TURNS ( -- )
   SESSION-INITIALIZE
   HOVER-A-PATH TEXT-HOVER-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   HOVER-A-PATH 1 CLEAN
   s" 3" HOVER-A-PATH 2 18 HOVER-ASK
   s" 4" HOVER-A-PATH 2 23 HOVER-ASK
   s" 5" HOVER-A-PATH 1 2 HOVER-ASK
   s" 6" HOVER-A-PATH 1 7 HOVER-ASK
   SAY
   2 HV-ONE-MD s" 3" s" markdown" 2 18 24 HOVERED
   2 HV-ONE-MD s" 4" s" markdown" 2 18 24 HOVERED
   2 HV-ONE-MD s" 5" s" markdown" 1 2 8 HOVERED
   2 HV-ONE-MD s" 6" s" markdown" 1 2 8 HOVERED ;

\ Go to definition and hover over a dependency open with lines inserted and
\ swapped, unsaved.
: OPEN-DEP-ASKS-TURNS ( -- )
   DEF-OD-DEP-PATH TEXT-DEF-OD-DISK FS:WRITE-ALL
   SESSION-INITIALIZE
   DEF-OD-DEP-PATH TEXT-DEF-OD-EDIT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-DEF-OD-EDIT DEF-OD-DEP-PATH 1 s" verified" LISTED
   DEF-OD-PATH TEXT-DEF-OD 1 OPENS
   SAY
   TEXT-DEF-OD DEF-OD-PATH 1 s" verified" LISTED
   s" 3" DEF-OD-PATH 1 19 DEFINITION-ASK
   s" 4" DEF-OD-PATH 1 28 DEFINITION-ASK
   s" 5" DEF-OD-PATH 1 19 HOVER-ASK
   s" 6" DEF-OD-PATH 1 28 HOVER-ASK
   SAY
   s" 3" DEF-OD-DEP-PATH URI-OF 4 2 10 LOCATED
   s" 4" DEF-OD-DEP-PATH URI-OF 3 2 10 LOCATED
   TXT-B CLEAR s\" ```habu\n: DEF-DEPA ( -- n )\n\\ " HV+ DEF-OD-DEP-CANON WHERE+ s\" :5\n```" HV+
   s" 5" s" markdown" 1 19 27 HOVERED
   TXT-B CLEAR s\" ```habu\n: DEF-DEPB ( -- n n )\n\\ " HV+ DEF-OD-DEP-CANON WHERE+ s\" :4\n```" HV+
   s" 6" s" markdown" 1 28 36 HOVERED ;

: HOVER-MADE-PATH ( -- str )  s" hover-made.f" IN-TREE ;
: TEXT-HOVER-MADE ( -- str )
   s\" package HV-M\n16 SCRATCH-BUFFER: SB\n4 TYPED-BUFFER HV-TB n\n: HV-P ( -- ^u8 ) SB ;\n: HV-T ( -- n ) 0 HV-TB @ ;\n;package\n" ;

\ The lines of word W, which definer K made with effect E on 1-based line L,
\ as Markdown.
: MADE-MD ( str str str n -- )
   {: k:str w:str e:str l:n :}
   TXT-B CLEAR s\" ```habu\n" HV+ k HV+ s"  " HV+ w HV+
   s"  ( " HV+ e HV+ s\"  )\n\\ package hv-m, hover-made.f:" HV+
   SB-RESET l FMT:SB-INT SB$ HV+ s\" \n```" HV+ ;

: HOVER-MADE-TURNS ( -- )
   SESSION-INITIALIZE
   HOVER-MADE-PATH TEXT-HOVER-MADE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   HOVER-MADE-PATH 1 CLEAN
   s" 3" HOVER-MADE-PATH 3 18 HOVER-ASK
   s" 4" HOVER-MADE-PATH 4 18 HOVER-ASK
   SAY
   s" SCRATCH-BUFFER:" s" SB" s" -- ^u8" 2 MADE-MD
   s" 3" s" markdown" 3 18 20 HOVERED
   s" TYPED-BUFFER" s" HV-TB" s" n -- ^n" 3 MADE-MD
   s" 4" s" markdown" 4 18 23 HOVERED ;

: HOVER-CVT-PATH ( -- str )  s" hover-cvt.f" IN-TREE ;
: TEXT-HOVER-CVT ( -- str )
   s\" require src/lib/type/deftype.f\npackage HV-P\npublic\nDEFTYPE CVT-T\n: HV-CVT ( -- n ) 5 >CVT-T CVT-T>N >cvt-t cvt-t>n ;\n;package\n: HV-Q ( -- n ) 5 HV-P:>CVT-T HV-P:CVT-T>N ;\n" ;

\ The lines of CVT-T's converter W, of effect E, as Markdown.
: CVT-MD ( str str -- )
   {: w:str e:str :}
   TXT-B CLEAR s\" ```habu\nDEFTYPE " HV+ w HV+
   s"  ( " HV+ e HV+ s\"  )\n\\ package hv-p, hover-cvt.f:4\n```" HV+ ;

: HOVER-NONE-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-A-MOVED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEF-A-PATH 1 CLEAN
   s" 3" DEF-A-PATH 0 3 HOVER-ASK
   s" 4" DEF-A-PATH 3 18 HOVER-ASK
   s" 5" DEF-A-PATH 3 12 HOVER-ASK
   SAY
   HEAR s" 3" NULL-RESULT
   HEAR s" 4" NULL-RESULT
   HEAR s" 5" NULL-RESULT ;

: HOVER-PLAIN-TURNS ( -- )
   PLAIN-CLIENT
   HOVER-A-PATH TEXT-HOVER-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   HOVER-A-PATH 1 CLEAN
   s" 3" HOVER-A-PATH 2 18 HOVER-ASK
   SAY
   TXT-B CLEAR 2 HV-ONE-LINES
   s" 3" s" plaintext" 2 18 24 HOVERED ;

: HOVER-NOT-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   s" 3" HOVER-A-PATH 2 18 HOVER-ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32602 REJECTED ;

: HOVER-AFTER-CHANGE-TURNS ( -- )
   SESSION-INITIALIZE
   HOVER-A-PATH TEXT-HOVER-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   HOVER-A-PATH 1 CLEAN
   HOVER-A-PATH TEXT-HOVER-A-MOVED 2 CHANGES
   s" 3" HOVER-A-PATH 4 18 HOVER-ASK
   SAY
   HOVER-A-PATH 2 CLEAN
   4 HV-ONE-MD s" 3" s" markdown" 4 18 24 HOVERED ;

\ ---- document highlight ------------------------------------------------------

: HIGHLIGHT-ASK ( str str n n -- )
   {: id:str p:str l:n c:n :}
   s" textDocument/documentHighlight" id p l c AT-ASK ;

\ The highlight the answer SYMBOLS-START began lists next: a Text one from
\ character C1 to C2 of line L.
: HIGHLIGHT+ ( n n n -- )
   {: l:n c1:n c2:n :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   s\" {\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+ s\" }},\"kind\":1}" MSG+ ;

\ The next frame answers the request with this id's JSON text with DEF-ONE's
\ declaring token and its two uses, in TEXT-DEF-A moved this many lines down.
: DEF-ONE-LIT ( str n -- )
   {: id:str down:n :}
   id SYMBOLS-START
   down 2 9 HIGHLIGHT+
   down 1+ 19 26 HIGHLIGHT+
   down 2 + 32 39 HIGHLIGHT+
   SYMBOLS-END ;

: HIGHLIGHT-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEF-A-PATH 1 CLEAN
   s" 3" DEF-A-PATH 1 19 HIGHLIGHT-ASK
   s" 4" DEF-A-PATH 1 25 HIGHLIGHT-ASK
   s" 5" DEF-A-PATH 0 3 HIGHLIGHT-ASK
   s" 6" DEF-A-PATH 1 2 HIGHLIGHT-ASK
   s" 7" DEF-A-PATH 1 26 HIGHLIGHT-ASK
   s" 8" DEF-A-PATH 1 27 HIGHLIGHT-ASK
   s" 9" DEF-A-PATH 1 -1 HIGHLIGHT-ASK
   SAY
   s" 3" 0 DEF-ONE-LIT
   s" 4" 0 DEF-ONE-LIT
   s" 5" 0 DEF-ONE-LIT
   s" 6" SYMBOLS-START 1 2 9 HIGHLIGHT+ SYMBOLS-END
   s" 7" 0 DEF-ONE-LIT
   s" 8" SYMBOLS-START SYMBOLS-END
   HEAR s" 9" -32602 REJECTED ;

: HIGHLIGHT-NOT-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   s" 3" DEF-A-PATH 1 19 HIGHLIGHT-ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32602 REJECTED ;

: HIGHLIGHT-AFTER-CHANGE-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEF-A-PATH 1 CLEAN
   DEF-A-PATH TEXT-DEF-A-MOVED 2 CHANGES
   s" 3" DEF-A-PATH 3 19 HIGHLIGHT-ASK
   SAY
   DEF-A-PATH 2 CLEAN
   s" 3" 2 DEF-ONE-LIT
   s" 4" DEF-A-PATH 3 19 HIGHLIGHT-ASK
   DEF-A-PATH TEXT-DEF-A 3 CHANGES
   SAY
   HEAR s" 4" -32801 REJECTED
   DEF-A-PATH 3 CLEAN
   s" 5" DEF-A-PATH 1 19 HIGHLIGHT-ASK
   SAY
   s" 5" 0 DEF-ONE-LIT ;

: HU-PATH ( -- str )  s" hu.f" FIXTURE ;
: HD-PATH ( -- str )  s" hd.f" FIXTURE ;
: TEXT-HU ( -- str )  s\" : HU-ONE ( -- n ) 1 ;\n: HU-BAD ( -- ) HU-ONE ;\n" ;
: TEXT-HD ( -- str )
   s\" : HD-ONE ( -- n ) 1 ;\n: HD-TWO ( -- n ) HD-ONE ;\n: PN ( -- ) [: 0 0 kill drop ;] execute ;\nPN\n: LATER ( -- ) ;\n" ;

: HL-COMMON-PATH ( -- str )  s" hl-common.f" FIXTURE ;
: HL-TWICE-PATH ( -- str )  s" hl-twice.f" FIXTURE ;
: HL-UNDEF-PATH ( -- str )  s" hl-undef.f" FIXTURE ;
: TEXT-HL-COMMON ( -- str )  s\" : HL-K ( -- n ) 1 ;\n" ;
: TEXT-HL-TWICE ( -- str )
   s\" package HLP\npublic\ninclude hl-common.f\n;package\npackage HLQ\npublic\ninclude hl-common.f\n;package\n: HL-BOTH ( -- n ) HLP:HL-K HLQ:HL-K + ;\n" ;
: TEXT-HL-UNDEF ( -- str )
   s\" include hl-common.f\n: HL-U1 ( -- n ) HL-K ;\nundefine HL-K\ninclude hl-common.f\n: HL-U2 ( -- n ) HL-K ;\n" ;

\ HLP:HL-K and HLQ:HL-K, then the first global HL-K and the second, each
\ answered null.
: HIGHLIGHT-INCLUDED-TURNS ( -- )
   HL-COMMON-PATH TEXT-HL-COMMON FS:WRITE-ALL
   SESSION-INITIALIZE
   HL-TWICE-PATH TEXT-HL-TWICE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-HL-TWICE HL-TWICE-PATH 1 s" verified" LISTED
   HL-UNDEF-PATH TEXT-HL-UNDEF 1 OPENS
   SAY
   TEXT-HL-UNDEF HL-UNDEF-PATH 1 s" verified" LISTED
   s" 3" HL-TWICE-PATH 8 19 HIGHLIGHT-ASK
   s" 4" HL-TWICE-PATH 8 28 HIGHLIGHT-ASK
   s" 7" HL-UNDEF-PATH 1 17 HIGHLIGHT-ASK
   s" 8" HL-UNDEF-PATH 4 17 HIGHLIGHT-ASK
   SAY
   HEAR s" 3" NULL-RESULT
   HEAR s" 4" NULL-RESULT
   HEAR s" 7" NULL-RESULT
   HEAR s" 8" NULL-RESULT ;

\ hl-case.f, on disk, as the second of one check's two readings of it read it:
\ between the readings the file changed from `: K ( -- n ) 1 ;` to this text.
: HL-CASE-PATH ( -- str )  s" hl-case.f" FIXTURE ;
: HL-REREAD-PATH ( -- str )  s" hl-reread.f" FIXTURE ;
: TEXT-HL-CASE ( -- str )  s\" : k ( -- n ) 2 ;\n" ;
: TEXT-HL-REREAD ( -- str )
   s\" package P\npublic\ninclude hl-case.f\n;package\npackage Q\npublic\ninclude hl-case.f\n;package\n: HL-BOTH ( -- n ) P:K Q:k + ;\n" ;

: HL-CASE-DEF+ ( str str -- )
   {: w:str p:str :}
   s\" {\"kind\":\":\",\"class\":\"word\",\"word\":\"" PAR+ w PAR+
   s\" \",\"package\":\"" PAR+ p PAR+
   s\" \",\"visibility\":\"public\",\"effect\":\"-- n\",\"file\":" PAR+
   HL-CASE-PATH TEXT+ s\" ,\"byte_start\":2,\"byte_end\":3}\n" PAR+ ;

: HL-CASE-USE+ ( n n -- )
   {: from:n to:n :}
   s\" {\"byte_start\":" PAR+ from INT$ PAR+
   s\" ,\"byte_end\":" PAR+ to INT$ PAR+
   s\" ,\"in\":" PAR+ HL-REREAD-PATH TEXT+
   s\" ,\"file\":" PAR+ HL-CASE-PATH TEXT+
   s\" ,\"target_start\":2,\"target_end\":3}\n" PAR+ ;

: HL-NULL-AT ( n n n str -- )
   {: slot:n line:n ch:n l:str :}
   slot LSP-DOCS:DOC-TEXT$ LSP-TEXT:TEXT!
   line ch LSP-TEXT:OFFSET-AT {: at:n :}
   l T-LABEL
   HL-W MSG-TEXT @ JSON:OPEN slot at LSP-HIGHLIGHT:ANSWER
   JSON:WRITTEN$ s" null" T$=
   HL-W JSON:CLOSE ;

: HL-REREAD-ASK ( n -- )
   {: slot:n :}
   PAR-B CLEAR
   s\" {\"file\":" PAR+ HL-REREAD-PATH TEXT+
   s\" }\n{\"file\":" PAR+ HL-CASE-PATH TEXT+ s\" }\n" PAR+
   PAR$ STR:LEN {: files:n :}
   s" K" s" p" HL-CASE-DEF+
   s" k" s" q" HL-CASE-DEF+
   PAR$ STR:LEN {: defs:n :}
   107 110 HL-CASE-USE+
   111 114 HL-CASE-USE+
   PAR$ {: a:str :}
   a STR:DATA files >str  a STR:DATA files + defs files - >str  a STR:DATA defs + a STR:LEN defs - >str  s" " slot true true
   LSP-DEFS:DEFS-KEEP
   slot 8 20 s" highlight-case-reread: P:K" HL-NULL-AT
   slot 8 24 s" highlight-case-reread: Q:k" HL-NULL-AT ;

: HIGHLIGHT-CASE-REREAD ( -- )
   HL-CASE-PATH TEXT-HL-CASE FS:WRITE-ALL
   HL-REREAD-PATH URI-OF 1 HL-REREAD-PATH TEXT-HL-REREAD LSP-DOCS:DOC-OPEN
   HL-REREAD-PATH URI-OF LSP-DOCS:DOC-FIND MATCH option
      some OF HL-REREAD-ASK ENDOF
      none OF s" highlight-case-reread: open" T-LABEL false TTRUE ENDOF
   ;MATCH ;

\ ---- semantic tokens ---------------------------------------------------------

: TOKENS-ASK ( str str -- )
   {: id:str p:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"method\":\"textDocument/semanticTokens/full\",\"params\":{\"textDocument\":{\"uri\":\"" MSG+
   p URI-OF MSG+ s\" \"}}}" MSG+
   MSG$ FRAMED ;

: TOKENS-START ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+ s\" ,\"result\":{\"data\":[" MSG+ ;

\ The token the answer TOKENS-START began lists next, as LSP encodes one: the
\ lines after the last token's line, the characters after the last token's
\ start on that line, else after its line's start, its length, its type's
\ index in the legend and its modifiers' bits.
: TOKEN+ ( n n n n n -- )
   {: dl:n dc:n len:n ty:n mods:n :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   dl INT$ MSG+ s" ," MSG+ dc INT$ MSG+ s" ," MSG+ len INT$ MSG+ s" ," MSG+
   ty INT$ MSG+ s" ," MSG+ mods INT$ MSG+ ;

\ TOKEN+ for a function, a variable, and a variable readonly, by the legend
\ initialize states.
: FUNCTION+ ( n n n -- )  0 0 TOKEN+ ;
: VARIABLE+ ( n n n -- )  1 0 TOKEN+ ;
: READONLY+ ( n n n -- )  1 1 TOKEN+ ;

: TOKENS-END ( -- )
   s" ]}}" MSG+
   HEAR
   MSG$ HEARD ;

: TOK-PATH ( -- str )  s" tok.f" FIXTURE ;
: TEXT-TOK ( -- str )
   TXT-B CLEAR
   s\" : ROOK ( -- n ) 1 ;\n: LOOK ( str -- ) drop ;\nnames: LOOK\n" HV+
   s\" 7 constant K7\nvariable V7\npackage TP\n: PRIV ( -- n ) K7 V7 @ + ;\n" HV+
   s\" public\n: PUB ( -- n ) PRIV ROOK + ;\nEXPORT ROOK\n;package\n" HV+
   s\" : SEEK ( -- n ) s\" é\" drop s\" ROOK\" LOOK TP:PUB dup + TP:ROOK + ;\n" HV+
   TXT$ ;

: TOKENS-TURNS ( -- )
   SESSION-INITIALIZE
   TOK-PATH TEXT-TOK 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-TOK TOK-PATH 1 s" verified" LISTED
   s" 3" TOK-PATH TOKENS-ASK
   SAY
   s" 3" TOKENS-START
   0 2 4 FUNCTION+  1 2 4 FUNCTION+  1 7 4 FUNCTION+
   1 11 2 READONLY+  1 9 2 VARIABLE+
   2 2 4 FUNCTION+  0 14 2 READONLY+  0 3 2 VARIABLE+
   2 2 3 FUNCTION+  0 13 4 FUNCTION+  0 5 4 FUNCTION+
   1 7 4 FUNCTION+
   2 2 4 FUNCTION+  0 28 4 FUNCTION+  0 6 4 FUNCTION+  0 5 6 FUNCTION+
   TOKENS-END ;

\ Each request at a use of a dependency on disk, its global and, qualified,
\ its public word. The engine's require binding is known, but include.f's
\ top-level dictionary calls defer its whole source index.
: DEP-ASKS-TURNS ( -- )
   DEF-DEP-PATH TEXT-DEF-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   DEF-B-PATH TEXT-DEF-B 1 OPENS
   SAY
   SESSION-CAPABILITIES
   DEF-B-PATH 1 CLEAN
   s" 3" DEF-B-PATH 1 19 DEFINITION-ASK
   s" 4" DEF-B-PATH 1 27 DEFINITION-ASK
   s" 5" DEF-B-PATH 1 27 DECLARATION-ASK
   s" 6" DEF-B-PATH 0 2 DEFINITION-ASK
   s" 7" DEF-B-PATH 1 19 HOVER-ASK
   s" 8" DEF-B-PATH 1 27 HOVER-ASK
   s" 9" DEF-B-PATH 1 19 HIGHLIGHT-ASK
   s" 10" DEF-B-PATH 1 27 HIGHLIGHT-ASK
   s" 11" DEF-B-PATH TOKENS-ASK
   SAY
   s" 3" DEF-DEP-CANON URI-OF 4 2 9 LOCATED
   s" 4" DEF-DEP-CANON URI-OF 2 2 9 LOCATED
   s" 5" DEF-DEP-CANON URI-OF 2 2 9 LOCATED
   s" 6" NOWHERE
   TXT-B CLEAR s\" ```habu\n: DEF-DEP ( -- n )\n\\ " HV+ DEF-DEP-CANON WHERE+ s\" :5\n```" HV+
   s" 7" s" markdown" 1 19 26 HOVERED
   TXT-B CLEAR s\" ```habu\n: DEF-PUB ( -- n )\n\\ package dd, " HV+ DEF-DEP-CANON WHERE+ s\" :3\n```" HV+
   s" 8" s" markdown" 1 27 37 HOVERED
   s" 9" SYMBOLS-START 1 19 26 HIGHLIGHT+ SYMBOLS-END
   s" 10" SYMBOLS-START 1 27 37 HIGHLIGHT+ SYMBOLS-END
   s" 11" TOKENS-START
   1 2 7 FUNCTION+  0 17 7 FUNCTION+  0 8 10 FUNCTION+
   TOKENS-END ;

: UNPROVED-ASKS-TURNS ( -- )
   SESSION-INITIALIZE
   HU-PATH TEXT-HU 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-HU HU-PATH CHECKS
   HU-PATH s" rejected" COMPLETED
   HU-PATH 1 EXPECT 1 16 1 22 1 s" E-MISMATCH" DIAG+ PUBLISHES
   HD-PATH TEXT-HD 1 OPENS
   SAY
   TEXT-HD HD-PATH CHECKS
   HD-PATH s" deferred" COMPLETED
   HD-PATH 1 EXPECT 3 0 3 2 2 s" E-CHECK-STOPPED" DIAG+ PUBLISHES
   s" 3" HU-PATH 1 16 HIGHLIGHT-ASK
   s" 4" HU-PATH 1 16 DEFINITION-ASK
   s" 5" HD-PATH 1 18 HIGHLIGHT-ASK
   s" 6" HD-PATH 1 18 DEFINITION-ASK
   s" 7" HU-PATH TOKENS-ASK
   s" 8" HD-PATH TOKENS-ASK
   SAY
   HEAR s" 3" NULL-RESULT
   s" 4" HU-PATH URI-OF 0 2 8 LOCATED
   HEAR s" 5" NULL-RESULT
   s" 6" HD-PATH URI-OF 0 2 8 LOCATED
   s" 7" TOKENS-START
   0 2 6 FUNCTION+  1 2 6 FUNCTION+  0 14 6 FUNCTION+
   TOKENS-END
   s" 8" TOKENS-START
   0 2 6 FUNCTION+  1 2 6 FUNCTION+  0 16 6 FUNCTION+
   1 2 2 FUNCTION+  1 0 2 FUNCTION+
   TOKENS-END ;

\ ---- declaration identities --------------------------------------------------

create SNAP-B HDR-BYTES allot
create WAS-B HDR-BYTES allot

: SNAP$ ( -- str )  SNAP-B SPAN$ BLEN>N >str ;
: WAS$ ( -- str )  WAS-B SPAN$ BLEN>N >str ;
: SNAP+ ( str -- )  SNAP-B BYTES+ ;
: SNAP-INT+ ( n -- )  s"  " SNAP+ INT$ SNAP+ ;

: ID-INC-PATH ( -- str )  s" id-inc.f" FIXTURE ;
: ID-TWICE-PATH ( -- str )  s" id-twice.f" FIXTURE ;
: ID-DT-PATH ( -- str )  s" id-dt.f" FIXTURE ;
: ID-PROBE-PATH ( -- str )  s" id-probe.f" FIXTURE ;
: TEXT-ID-INC ( -- str )  s\" : K ( -- n ) 1 ;\n" ;
: TEXT-ID-TWICE ( -- str )
   s\" package P\npublic\ninclude id-inc.f\n;package\npackage Q\npublic\ninclude id-inc.f\n;package\n: ID-BOTH ( -- n ) P:K Q:K + ;\n" ;
: TEXT-ID-DT ( -- str )
   s\" require src/lib/type/deftype.f\npackage ID-DT\npublic\nDEFTYPE ID-CVT\n: ID-USE ( -- n ) 5 >ID-CVT ID-CVT>N ;\n;package\n" ;
: TEXT-ID-PROBE ( -- str )
   s\" package R\npublic\ninclude id-inc.f\n;package\n: ID-R ( -- n ) R:K ;\n" ;

: ID-CHECK ( str str -- bool )
   [: drop ;] LSP-CHECK:CHECK-MS >MS true LSP-CHECK:VERIFY-BYTES MATCH LSP-CHECK:verdict
      verified OF true ENDOF
      rejected OF false ENDOF
      engine-provided OF false ENDOF
      held OF false ENDOF
      incomplete OF drop false ENDOF
      deferred OF false ENDOF
   ;MATCH ;

: ID-OPEN ( str str -- n )
   {: p:str t:str :}
   p URI-OF 1 p t LSP-DOCS:DOC-OPEN
   p URI-OF LSP-DOCS:DOC-FIND MATCH option
      some OF ENDOF
      none OF s" identities: open" T-LABEL false TTRUE -1 ENDOF
   ;MATCH ;

: ID-KEEP ( n str -- )
   {: slot:n l:str :}
   slot LSP-DOCS:DOC-TEXT$ slot LSP-DOCS:DOC-PATH$ ID-CHECK {: ok:bool :}
   l T-LABEL ok TTRUE
   LSP-CHECK:VERIFY-FILES$ LSP-CHECK:VERIFY-DEFS$ LSP-CHECK:VERIFY-USES$
   LSP-CHECK:VERIFY-UNREAD$ slot true ok
   LSP-DEFS:DEFS-KEEP ;

: SNAP-GROUP ( n -- )
   {: g:n :}
   s"  " SNAP+ g LSP-DEFS:GROUP-PATH$ SNAP+
   s"  " SNAP+ g LSP-DEFS:GROUP-URI$ SNAP+
   g LSP-DEFS:GROUP-OVER? if s"  over" else s"  answers" then SNAP+
   g LSP-DEFS:GROUP-OWN? if s"  own" else s"  dependency" then SNAP+ ;

: SNAP-SLOT ( n -- )
   {: slot:n :}
   slot LSP-DEFS:DEFS-DECL-RANGE ?do
      s" decl" SNAP+ i LSP-DEFS:DECL-GROUP SNAP-GROUP
      i LSP-DEFS:DECL-BYTES swap SNAP-INT+ SNAP-INT+
      i LSP-DEFS:DECL-VISIT SNAP-INT+
      s"  " SNAP+ i LSP-DEFS:DECL-NAME$ SNAP+
      s"  " SNAP+ i LSP-DEFS:DECL-PACKAGE$ SNAP+
      i LSP-DEFS:DECL-VIS SNAP-INT+ s\" \n" SNAP+
   loop
   slot LSP-DEFS:DEFS-USE-RANGE ?do
      s" use" SNAP+ i LSP-DEFS:USE-GROUP SNAP-GROUP
      i LSP-DEFS:USE-BYTES swap SNAP-INT+ SNAP-INT+
      i LSP-DEFS:USE-TARGET swap SNAP-INT+ SNAP-INT+
      i LSP-DEFS:USE-VISIT SNAP-INT+
      s"  " SNAP+ i LSP-DEFS:USE-NAME$ SNAP+
      s"  " SNAP+ i LSP-DEFS:USE-PACKAGE$ SNAP+
      i LSP-DEFS:USE-VIS SNAP-INT+ s\" \n" SNAP+
   loop ;

: SNAP ( n n -- )
   {: a:n b:n :}
   SNAP-B CLEAR
   a SNAP-SLOT b SNAP-SLOT ;

: WAS! ( -- )  SNAP$ WAS-B BYTES! ;

: DECLS-AT ( n n n n -- n )
   {: slot:n g:n s:n e:n :}
   0 slot LSP-DEFS:DEFS-DECL-RANGE ?do
      i LSP-DEFS:DECL-GROUP g =
      i LSP-DEFS:DECL-BYTES e = swap s = and and if 1+ then
   loop ;

: VISIT-OF ( n n n n str str n -- n )
   {: slot:n g:n s:n e:n nm:str p:str v:n :}
   slot LSP-DEFS:DEFS-DECL-RANGE ?do
      i LSP-DEFS:DECL-GROUP g =
      i LSP-DEFS:DECL-BYTES e = swap s = and and
      i LSP-DEFS:DECL-NAME$ nm STR:= and
      i LSP-DEFS:DECL-PACKAGE$ p STR:= and
      i LSP-DEFS:DECL-VIS v = and
      if i LSP-DEFS:DECL-VISIT unloop exit then
   loop
   0 ;

: USE-NAMES ( n n str str str -- )
   {: slot:n u:n nm:str p:str l:str :}
   l T-LABEL u LSP-DEFS:USE-NAME$ nm T$=
   l T-LABEL u LSP-DEFS:USE-PACKAGE$ p T$=
   l T-LABEL u LSP-DEFS:USE-VISIT 0 > TTRUE
   u LSP-DEFS:USE-TARGET {: s:n e:n :}
   slot u LSP-DEFS:USE-GROUP s e nm p u LSP-DEFS:USE-VIS VISIT-OF
   l T-LABEL u LSP-DEFS:USE-VISIT T= ;

\ Rechecking id-dt.f leaves id-twice.f's two K identities intact: each use of
\ P:K and Q:K names the package it selects and that package's decl's visit,
\ and their token holds two decls, one visit each. The two checks also read
\ include.f, so the newer check can answer for that shared loader source in
\ place of the older one's group.
: ID-REMOVE ( n n -- )
   {: dt:n twice:n :}
   dt s" identities-remove: verified" ID-KEEP
   twice LSP-DEFS:DEFS-USE-RANGE {: lim:n first:n :}
   s" identities-remove: uses" T-LABEL lim first - 3 >= TTRUE
   lim first - 3 < if exit then
   lim 3 - {: use:n :}
   use LSP-DEFS:USE-GROUP {: g:n :}
   use LSP-DEFS:USE-TARGET {: s:n e:n :}
   twice use s" k" s" p" s" identities-remove: P:K" USE-NAMES
   twice use 1+ s" k" s" q" s" identities-remove: Q:K" USE-NAMES
   s" identities-remove: one token" T-LABEL use 1+ LSP-DEFS:USE-GROUP g T=
   s" identities-remove: two decls" T-LABEL twice g s e DECLS-AT 2 T=
   s" identities-remove: two visits" T-LABEL
   use LSP-DEFS:USE-VISIT use 1+ LSP-DEFS:USE-VISIT <> TTRUE ;

: ID-PROBE ( n n -- )
   {: dt:n twice:n :}
   dt twice SNAP WAS!
   TEXT-ID-PROBE ID-PROBE-PATH ID-CHECK {: ok:bool :}
   s" identities-probe: verified" T-LABEL ok TTRUE
   LSP-CHECK:VERIFY-FILES$ LSP-CHECK:VERIFY-DEFS$ LSP-CHECK:VERIFY-USES$ ok -1
   LSP-DEFS:DEFS-PROBE
   dt twice SNAP
   s" identities-probe: kept" T-LABEL SNAP$ WAS$ T$=
   LSP-DEFS:PROBE LSP-DEFS:DEFS-USE-RANGE {: lim:n first:n :}
   s" identities-probe: R:K" T-LABEL lim first - 1 >= TTRUE
   lim first - 1 >= if
      lim 1- {: use:n :}
      LSP-DEFS:PROBE use s" k" s" r" s" identities-probe: R:K" USE-NAMES
   then
   LSP-DEFS:DEFS-UNPROBE
   dt twice SNAP
   s" identities-probe: removed" T-LABEL SNAP$ WAS$ T$=
   s" identities-probe: no decl" T-LABEL
   LSP-DEFS:PROBE LSP-DEFS:DEFS-DECL-RANGE = TTRUE ;

: TEST-IDENTITIES ( -- )
   ID-INC-PATH TEXT-ID-INC FS:WRITE-ALL
   ID-PROBE-PATH TEXT-ID-PROBE FS:WRITE-ALL
   ID-DT-PATH TEXT-ID-DT ID-OPEN {: dt:n :}
   ID-TWICE-PATH TEXT-ID-TWICE ID-OPEN {: twice:n :}
   dt s" identities: id-dt.f verified" ID-KEEP
   twice s" identities: id-twice.f verified" ID-KEEP
   dt twice ID-REMOVE
   dt twice ID-PROBE ;

\ ---- completion --------------------------------------------------------------

: CMP-A-PATH ( -- str )  s" cmpl-a.f" FIXTURE ;
: CMP-DEP-PATH ( -- str )  s" cmpl-dep.f" FIXTURE ;

: TEXT-CMP-DEP ( -- str )  s\" : CMPL-DEP ( n -- n ) 4 + ;\n" ;

: TEXT-CMP-A ( -- str )
   s\" require cmpl-dep.f\npackage CMPA\n: CMPL-ONE ( -- n ) 1 ;\n: CMPL-TWO ( -- n ) CMPL-ONE CMPL-DEP 1 2 swap 2drop ;\n;package\nrequire src/lib/type/deftype.f\nDEFTYPE CMPL-T\n: CMPL-CVT ( -- n ) 5 >CMPL-T CMPL-T>N ;\npackage CMPQ\npublic\nDEFTYPE CMPQ-T\n;package\n: CMPQ-USE ( -- n ) 5 CMPQ:>CMPQ-T CMPQ:CMPQ-T>N ;\n" ;

\ TEXT-CMP-A with CMPL-ONE renamed CMPL-NEW, the body's bytes unmoved.
: TEXT-CMP-A-NEW ( -- str )
   s\" require cmpl-dep.f\npackage CMPA\n: CMPL-NEW ( -- n ) 5 ;\n: CMPL-TWO ( -- n ) CMPL-NEW CMPL-DEP 1 2 swap 2drop ;\n;package\nrequire src/lib/type/deftype.f\nDEFTYPE CMPL-T\n: CMPL-CVT ( -- n ) 5 >CMPL-T CMPL-T>N ;\npackage CMPQ\npublic\nDEFTYPE CMPQ-T\n;package\n: CMPQ-USE ( -- n ) 5 CMPQ:>CMPQ-T CMPQ:CMPQ-T>N ;\n" ;

: COMPLETION-ASK ( str str n n -- )
   {: id:str p:str l:n c:n :}
   s" textDocument/completion" id p l c AT-ASK ;

: ITEMS-START ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"result\":{\"isIncomplete\":false,\"items\":[" MSG+ ;

: ITEM+ ( str str -- )
   {: w:str d:str :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   s\" {\"label\":\"" MSG+ w MSG+ s\" \"" MSG+
   d STR:LEN 0 > if s\" ,\"detail\":\"" MSG+ d MSG+ s\" \"" MSG+ then
   s" }" MSG+ ;

: ITEMS-END ( -- )
   s" ]}}" MSG+
   HEAR
   MSG$ HEARD ;

\ A request publishes nothing but its answer. In CMPQ-USE's body, at CMPQ, the
\ package's name, a bare prefix, and at CMPQ:, its name and an edge colon,
\ each answer holds every qualified spelling that the qualified prefixes
\ CMPQ:> and CMPQ:C there offer, with the same detail: the client's filter of
\ the first answer as the token grows to either keeps what a later request
\ would offer. CMPL asked about in the turn of the change that renamed
\ CMPL-ONE is answered from the changed text, whose own check still follows.
: CMP-TURNS ( -- )
   CMP-DEP-PATH TEXT-CMP-DEP FS:WRITE-ALL
   CMP-A-PATH TEXT-CMP-A 1 OPENS
   SAY
   TEXT-CMP-A CMP-A-PATH 1 s" verified" LISTED
   s" 3" CMP-A-PATH 3 24 COMPLETION-ASK
   s" 4" CMP-A-PATH 3 45 COMPLETION-ASK
   s" 5" CMP-A-PATH 7 27 COMPLETION-ASK
   s" 6" CMP-A-PATH 7 37 COMPLETION-ASK
   s" 7" CMP-A-PATH 12 32 COMPLETION-ASK
   s" 8" CMP-A-PATH 12 47 COMPLETION-ASK
   s" 9" CMP-A-PATH 12 26 COMPLETION-ASK
   s" 10" CMP-A-PATH 12 27 COMPLETION-ASK
   SAY
   s" 3" ITEMS-START
   s" CMPL-DEP" s" ( n -- n )" ITEM+
   s" CMPL-ONE" s" ( -- n ) \\ package cmpa" ITEM+
   ITEMS-END
   s" 4" ITEMS-START
   s" swap" s" " ITEM+
   ITEMS-END
   s" 5" ITEMS-START
   s" >CMPL-T" s" ( n -- cmpl-t )" ITEM+
   ITEMS-END
   s" 6" ITEMS-START
   s" CMPL-T>N" s" ( cmpl-t -- n )" ITEM+
   ITEMS-END
   s" 7" ITEMS-START
   s" CMPQ:>CMPQ-T" s" ( n -- cmpq-t ) \\ package cmpq" ITEM+
   ITEMS-END
   s" 8" ITEMS-START
   s" CMPQ:CMPQ-T>N" s" ( cmpq-t -- n ) \\ package cmpq" ITEM+
   ITEMS-END
   s" 9" ITEMS-START
   s" CMPQ:>CMPQ-T" s" ( n -- cmpq-t ) \\ package cmpq" ITEM+
   s" CMPQ:CMPQ-T>N" s" ( cmpq-t -- n ) \\ package cmpq" ITEM+
   ITEMS-END
   s" 10" ITEMS-START
   s" CMPQ:>CMPQ-T" s" ( n -- cmpq-t ) \\ package cmpq" ITEM+
   s" CMPQ:CMPQ-T>N" s" ( cmpq-t -- n ) \\ package cmpq" ITEM+
   ITEMS-END
   CMP-A-PATH TEXT-CMP-A-NEW 2 CHANGES
   s" 11" CMP-A-PATH 3 24 COMPLETION-ASK
   SAY
   s" 11" ITEMS-START
   s" CMPL-DEP" s" ( n -- n )" ITEM+
   s" CMPL-NEW" s" ( -- n ) \\ package cmpa" ITEM+
   ITEMS-END
   TEXT-CMP-A-NEW CMP-A-PATH 2 s" verified" LISTED
   CMP-A-PATH CLOSES SAY
   CMP-A-PATH -1 EXPECT PUBLISHES ;

\ A completion in a document whose check rejected it leaves that check's answer:
\ no list comes, and the rename is not applied.
: CMP-REJECTED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH GIVES-U3 1 OPENS
   SAY
   SESSION-CAPABILITIES
   GIVES-U3 A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 1 2 1 4 1 s" E-MISMATCH" DIAG+ PUBLISHES
   s" 3" A-PATH 0 18 COMPLETION-ASK
   s" textDocument/prepareRename" s" 4" A-PATH 0 3 AT-ASK
   SAY
   s" 3" ITEMS-START MSG$ EXP-B BYTES! BEGINS
   HEAR s" 4" -32803 REJECTED ;

: CMP-NOT-OPEN-TURNS ( -- )
   s" 3" CMP-A-PATH 2 24 COMPLETION-ASK
   SAY
   HEAR s" 3" -32602 REJECTED ;

\ ---- document links ----------------------------------------------------------

: LK-PATH ( -- str )  s" lk.f" FIXTURE ;
: LK-DEP-PATH ( -- str )  s" lk-dep.f" FIXTURE ;
: LK-INC-PATH ( -- str )  s" lk-inc.f" FIXTURE ;
: LK-REAL-DEP ( -- str )  s" lk-real/lk-dep.f" FIXTURE ;
: LK-LINK-DEP ( -- str )  s" lk-link/lk-dep.f" FIXTURE ;
: LK-LINK-DOC ( -- str )  s" lk-link/lk.f" FIXTURE ;

\ The path the load lines name the file at this path by.
: LK-CANON ( str -- str )  SOURCE-ROOT:CANONICAL drop ;

: TEXT-LK-LOADED ( -- str )  s\" \\ loaded\n" ;
: TEXT-LK-ONE ( -- str )  s\" require lk-dep.f\n" ;
: TEXT-LK-MOVED ( -- str )  s\" \\ moved\nrequire lk-dep.f\n" ;

\ After a comment holding a character UTF-16 counts as one unit and UTF-8 as
\ two bytes, lk-dep.f required; src/lib/string.f required, which the engine
\ provides; lk-dep.f required again by a string; lk-inc.f included; and
\ lk-gone.f, which is not there, required, where the check stops.
: TEXT-LK ( -- str )
   s\" ( é ) require lk-dep.f\nrequire src/lib/string.f\ns\" lk-dep.f\" required\ninclude lk-inc.f\nrequire lk-gone.f\n" ;

: LINKS-ASK ( str str -- )
   {: id:str p:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"method\":\"textDocument/documentLink\",\"params\":{\"textDocument\":{\"uri\":\"" MSG+
   p URI-OF MSG+ s\" \"}}}" MSG+
   MSG$ FRAMED ;

: LINKS-START ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+ s\" ,\"result\":[" MSG+ ;

: LINK+ ( n n n str -- )
   {: l:n c1:n c2:n p:str :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   s\" {\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+
   s\" }},\"target\":\"" MSG+ p URI-OF MSG+ s\" \"" MSG+ ;

: READ-LINK+ ( n n n str -- )  LINK+ s" }" MSG+ ;

: HELD-LINK+ ( n n n str -- )
   {: l:n c1:n c2:n p:str :}
   l c1 c2 p LINK+
   TXT-B CLEAR
   s" held " HV+ p WHERE+
   s" : this loader did not read it; the engine provides it or it was already recorded." HV+
   PAR-B CLEAR TXT$ TEXT+
   s\" ,\"tooltip\":" MSG+ PAR$ MSG+ s" }" MSG+ ;

: LINKS-END ( -- )
   s" ]}" MSG+
   HEAR
   MSG$ HEARD ;

\ Each loader of TEXT-LK the check reached and whose file it selected is a
\ link over its operand, in the order of the text: lk-dep.f's first require
\ and lk-inc.f's include read their files, linked with no tooltip; the
\ engine's src/lib/string.f and lk-dep.f's second require are held, each with
\ its tooltip, src/lib/string.f named relative to the working directory, which
\ the server shares, and lk-dep.f, outside it, by its path. lk-gone.f, which
\ the check could not read, has its E-MISSING-SOURCE and no link.
: LINK-TURNS ( -- )
   LK-DEP-PATH TEXT-LK-LOADED FS:WRITE-ALL
   LK-INC-PATH TEXT-LK-LOADED FS:WRITE-ALL
   SESSION-INITIALIZE
   LK-PATH TEXT-LK 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-LK LK-PATH CHECKS
   LK-PATH s" rejected" COMPLETED
   LK-PATH 1 EXPECT 4 8 4 17 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES
   s" 3" LK-PATH LINKS-ASK
   SAY
   s" 3" LINKS-START
   0 14 22 LK-DEP-PATH LK-CANON READ-LINK+
   1 8 24 s" src/lib/string.f" IN-TREE LK-CANON HELD-LINK+
   2 3 11 LK-DEP-PATH LK-CANON HELD-LINK+
   3 8 16 LK-INC-PATH LK-CANON READ-LINK+
   LINKS-END ;

: LINK-OPEN-TURNS ( -- )
   s" lk-real" FIXTURE FS:MAKE-DIR
   s" lk-real" s" lk-link" FIXTURE FS:MAKE-SYMLINK
   LK-REAL-DEP TEXT-LK-LOADED FS:WRITE-ALL
   SESSION-INITIALIZE
   LK-LINK-DOC TEXT-LK-ONE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-LK-ONE LK-LINK-DOC 1 s" verified" LISTED
   s" 3" LK-LINK-DOC LINKS-ASK
   SAY
   s" 3" LINKS-START 0 8 16 LK-REAL-DEP LK-CANON READ-LINK+ LINKS-END
   LK-LINK-DEP TEXT-LK-LOADED 1 OPENS
   s" 4" LK-LINK-DOC LINKS-ASK
   SAY
   TEXT-LK-ONE LK-LINK-DOC 1 s" verified" LISTED
   s" 4" LINKS-START 0 8 16 LK-LINK-DEP READ-LINK+ LINKS-END
   TEXT-LK-LOADED LK-LINK-DEP 1 s" verified" LISTED ;

: LINK-NOT-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   s" 3" LK-PATH LINKS-ASK
   s" 4" s" textDocument/documentLink" ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32602 REJECTED
   HEAR s" 4" -32602 REJECTED ;

: LINK-BEFORE-CHECK-TURNS ( -- )
   LK-DEP-PATH TEXT-LK-LOADED FS:WRITE-ALL
   SESSION-INITIALIZE
   LK-PATH TEXT-LK-ONE 1 OPENS
   s" 3" LK-PATH LINKS-ASK
   SAY
   SESSION-CAPABILITIES
   TEXT-LK-ONE LK-PATH 1 s" verified" LISTED
   s" 3" LINKS-START 0 8 16 LK-DEP-PATH LK-CANON READ-LINK+ LINKS-END ;

: LINK-AFTER-CHANGE-TURNS ( -- )
   LK-DEP-PATH TEXT-LK-LOADED FS:WRITE-ALL
   SESSION-INITIALIZE
   LK-PATH TEXT-LK-ONE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-LK-ONE LK-PATH 1 s" verified" LISTED
   LK-PATH TEXT-LK-MOVED 2 CHANGES
   s" 3" LK-PATH LINKS-ASK
   SAY
   TEXT-LK-MOVED LK-PATH 2 s" verified" LISTED
   s" 3" LINKS-START 1 8 16 LK-DEP-PATH LK-CANON READ-LINK+ LINKS-END
   s" 4" LK-PATH LINKS-ASK
   LK-PATH TEXT-LK-ONE 3 CHANGES
   SAY
   HEAR s" 4" -32801 REJECTED
   TEXT-LK-ONE LK-PATH 3 s" verified" LISTED ;

: LINK-INCOMPLETE-TURNS ( -- )
   LK-DEP-PATH TEXT-LK-LOADED FS:WRITE-ALL
   SESSION-INITIALIZE
   LK-PATH TEXT-LK-ONE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-LK-ONE LK-PATH 1 s" verified" LISTED
   LK-PATH TEXT-LK-MOVED 2 CHANGES
   s" 3" LK-PATH LINKS-ASK
   INCOMPLETE-ON
   SAY
   TEXT-LK-MOVED LK-PATH CHECKS
   LK-PATH s" not checked: signal 9" SAID
   LK-PATH 2 EXPECT LK-PATH s" not checked: signal 9" NOTICE+ PUBLISHES
   s" 3" LINKS-START LINKS-END
   LOGGED
   INCOMPLETE-OFF ;

\ ---- the files that reach a file -----------------------------------------------

\ The number in a file's name is the case it serves. A case names a path by
\ its bytes after the tree's canonical path and its slash.
create WS-B HDR-BYTES allot
variable WS-ROOT-U

: WS+ ( str -- )  WS-B BYTES+ ;
: WS$ ( -- str )  WS-B SPAN$ BLEN>N >str ;

: IN-GRAPH ( str -- str )
   {: s:str :}
   SB-RESET s" graph/" SB-APPEND s SB-APPEND SB$ FIXTURE ;

: WS-DIR ( str -- )  IN-GRAPH FS:MAKE-DIR ;

: WS-FILE ( str str -- )
   {: n:str t:str :}
   n IN-GRAPH t FS:WRITE-ALL ;

: WS-CANON ( str -- str )  IN-GRAPH SOURCE-ROOT:CANONICAL drop ;

: WS-NAME ( str -- str )
   {: s:str :}
   s STR:LEN WS-ROOT-U @ < if s exit then
   s STR:DATA WS-ROOT-U @ + s STR:LEN WS-ROOT-U @ - >str ;

\ 1: a1 loads b1, which loads f1; u1 loads nothing. 2: a2 loads b2, which
\ loads f2 on disk and nothing open. 3: c3 loads nothing on disk and f3
\ open. 4: a4 loads out/b4, which loads f4 from a4's root, w/.
\ 5: .jj-ws.noindex/a5 loads f5. 6: m6 loads a file not there, then f6. 7: p/a7
\ and q/b7 load s/x7, which loads y7 from the root it is reached under: p/y7
\ loads nothing, q/y7 loads f7. 8: dyn/d8 loads at top level a path its command
\ line names, which no walk can read, z8 cannot be read, and e8 loads out/h8,
\ which loads f1 from e8's root, dyn/. 9: p/a9 and q/b9 load out/x9, which loads
\ f9 from either root.
: WS-TREE ( -- )
   s" graph" FIXTURE FS:MAKE-DIR
   s" w" WS-DIR s" out" WS-DIR s" dyn" WS-DIR
   s" w/.jj-ws.noindex" WS-DIR s" w/p" WS-DIR s" w/q" WS-DIR s" w/s" WS-DIR
   s" w/a1.f" s\" require b1.f\n" WS-FILE
   s" w/b1.f" s\" require f1.f\n" WS-FILE
   s" w/f1.f" s\" : F1 ( -- ) ;\n" WS-FILE
   s" w/u1.f" s\" : U1 ( -- ) ;\n" WS-FILE
   s" w/a2.f" s\" require b2.f\n" WS-FILE
   s" w/b2.f" s\" require f2.f\n" WS-FILE
   s" w/f2.f" s\" : F2 ( -- ) ;\n" WS-FILE
   s" w/c3.f" s\" : C3 ( -- ) ;\n" WS-FILE
   s" w/f3.f" s\" : F3 ( -- ) ;\n" WS-FILE
   s" w/a4.f" s\" require ../out/b4.f\n" WS-FILE
   s" out/b4.f" s\" require f4.f\n" WS-FILE
   s" w/f4.f" s\" : F4 ( -- ) ;\n" WS-FILE
   s" w/.jj-ws.noindex/a5.f" s\" require ../f5.f\n" WS-FILE
   s" w/f5.f" s\" : F5 ( -- ) ;\n" WS-FILE
   s" w/m6.f" s\" require nothere.f\nrequire f6.f\n" WS-FILE
   s" w/f6.f" s\" : F6 ( -- ) ;\n" WS-FILE
   s" w/p/a7.f" s\" require ../s/x7.f\n" WS-FILE
   s" w/q/b7.f" s\" require ../s/x7.f\n" WS-FILE
   s" w/s/x7.f" s\" require y7.f\n" WS-FILE
   s" w/p/y7.f" s\" : Y7 ( -- ) ;\n" WS-FILE
   s" w/q/y7.f" s\" require ../f7.f\n" WS-FILE
   s" w/f7.f" s\" : F7 ( -- ) ;\n" WS-FILE
   s" w/p/a9.f" s\" require ../../out/x9.f\n" WS-FILE
   s" w/q/b9.f" s\" require ../../out/x9.f\n" WS-FILE
   s" out/x9.f" s\" require ../f9.f\n" WS-FILE
   s" w/f9.f" s\" : F9 ( -- ) ;\n" WS-FILE
   s" dyn/d8.f" s\" 0 SCRIPT-ARGV$ included\n" WS-FILE
   s" dyn/e8.f" s\" require ../out/h8.f\n" WS-FILE
   s" out/h8.f" s\" require ../w/f1.f\n" WS-FILE
   s" dyn/z8.f" s\" : Z8 ( -- ) ;\n" WS-FILE
   s" dyn/z8.f" IN-GRAPH 0 FS:CHMOD-MODE ;

: WS-OPENS ( [ str str -- ] -- )
   {: q :}
   s" w/b2.f" WS-CANON s\" : B2 ( -- ) ;\n" q execute
   s" w/c3.f" WS-CANON s\" require f3.f\n" q execute ;

: WS-ANSWER$ ( -- str )
   WS-B CLEAR
   LSP-WORKSPACE:REJECTED? if
      s" rejected " WS+ LSP-WORKSPACE:BLOCKED$ WS-NAME WS+ WS$ exit
   then
   LSP-WORKSPACE:SUBJECTS 0 ?do
      i 0 > if s"  " WS+ then
      i LSP-WORKSPACE:SUBJECT$ WS-NAME WS+
   loop
   LSP-WORKSPACE:UNREADABLE 0 ?do
      s" ; " WS+
      i LSP-WORKSPACE:UNREADABLE$ swap WS-NAME WS+ s" : " WS+ WS+
   loop
   WS$ ;

\ The files that reach the file of the first name, given with the document of
\ the second, must be these. WS-B holds the first's path while the second's
\ is made.
: REACHES ( str str str -- )
   {: f:str d:str w:str :}
   WS-B CLEAR f WS-CANON WS+
   WS$ d WS-CANON [: WS-OPENS ;] LSP-WORKSPACE:REACHING
   SB-RESET s" workspace-reaching: " SB-APPEND f SB-APPEND s" , " SB-APPEND d SB-APPEND
   SB$ T-LABEL
   WS-ANSWER$ w T$= ;

: REACHES-AGAIN ( str str -- )
   {: f:str w:str :}
   WS-B CLEAR f WS-CANON WS+
   WS$ LSP-WORKSPACE:REACHING-AGAIN
   SB-RESET s" workspace-reaching: again " SB-APPEND f SB-APPEND
   SB$ T-LABEL
   WS-ANSWER$ w T$= ;

: WORKSPACE-REACHING ( -- )
   WS-TREE
   s" graph" FIXTURE SOURCE-ROOT:CANONICAL drop STR:LEN 1+ WS-ROOT-U !
   s" w" IN-GRAPH LSP-WORKSPACE:ROOT+
   s" w/f1.f" s" w/a1.f" s" w/f1.f w/a1.f w/b1.f" REACHES
   s" w/b1.f" s" w/b1.f w/a1.f" REACHES-AGAIN
   s" w/f2.f" s" w/a2.f" s" w/f2.f w/a2.f" REACHES
   s" w/f3.f" s" w/c3.f" s" w/f3.f w/c3.f" REACHES
   s" w/f4.f" s" w/a4.f" s" w/f4.f w/a4.f" REACHES
   s" out/b4.f" s" w/a4.f" s" w/a4.f" REACHES
   s" w/f5.f" s" w/f5.f" s" w/f5.f" REACHES
   s" w/f6.f" s" w/m6.f" s" w/f6.f w/m6.f" REACHES
   s" w/f7.f" s" w/q/b7.f" s" w/f7.f w/q/b7.f w/q/y7.f" REACHES
   s" w/f7.f" s" w/p/a7.f" s" w/f7.f w/p/a7.f w/q/b7.f w/q/y7.f" REACHES
   s" w/s/x7.f" s" w/s/x7.f w/p/a7.f w/q/b7.f" REACHES-AGAIN
   s" w/f9.f" s" w/p/a9.f" s" w/f9.f w/p/a9.f w/q/b9.f" REACHES
   s" dyn" IN-GRAPH LSP-WORKSPACE:ROOT+
   s" w/f1.f" s" w/f1.f"
   s" w/f1.f dyn/e8.f w/a1.f w/b1.f; dyn/d8.f: E-DISC-DYNAMIC; dyn/z8.f: cannot be read"
   REACHES
   s" r9" WS-DIR
   s" r9/l9.f"
   s\" package R9 public\n: W ( -- ) ;\nparses-through: W 1 ( ;W R9:;W )\n;package\n" WS-FILE
   s" r9/u9.f" s\" require l9.f\nR9:W required f9.f R9:;W\nrequire f9.f\n" WS-FILE
   s" r9/a9.f" s\" require u9.f\n" WS-FILE
   s" r9/f9.f" s\" : F9 ( -- ) ;\n" WS-FILE
   s" r9" IN-GRAPH LSP-WORKSPACE:ROOT+
   s" r9/f9.f" s" r9/u9.f"
   s" r9/f9.f r9/a9.f r9/u9.f; dyn/d8.f: E-DISC-DYNAMIC; dyn/z8.f: cannot be read"
   REACHES
   s" gone" IN-GRAPH LSP-WORKSPACE:ROOT+
   s" w/f1.f" s" w/f1.f" s" rejected gone" REACHES ;

\ ---- references --------------------------------------------------------------

\ A file the server reads from disk is named by its canonical path, at that
\ path's file URI; an open document is at the URI the client opened it by.
: CANON ( str -- str )  FIXTURE SOURCE-ROOT:CANONICAL drop ;
: DISK-URI ( str -- str )  CANON URI-OF ;
: OPEN-URI ( str -- str )  FIXTURE URI-OF ;

: REFS-FILE ( str str -- )
   {: n:str t:str :}
   n FIXTURE t FS:WRITE-ALL ;

: REFS-DIR ( str -- )  FIXTURE FS:MAKE-DIR ;

: REF-A-PATH ( -- str )  s" ref-a.f" FIXTURE ;
: TEXT-REF-A ( -- str )  s\" : ROOK ( -- n ) 1 ;\n: TWO ( -- n ) ROOK  ROOK + ;\n" ;
: TEXT-RF ( -- str )  s\" : ROOK ( -- n ) 1 ;\n" ;
: TEXT-RF-MOVED ( -- str )  s\" \\ moved\n: ROOK ( -- n ) 1 ;\n" ;
: TEXT-RF-TAIL ( -- str )  s\" : ROOK ( -- n ) 1 ;\n\\ tail\n" ;
: TEXT-RD ( -- str )  s\" require f.f\n: DU ( -- n ) ROOK ;\n" ;
: TEXT-RE ( -- str )  s\" require f.f\n: EU ( -- n ) ROOK ROOK + ;\n" ;
: TEXT-RS ( -- str )  s\" require f.f\n: SU ( -- n ) ROOK ;\n" ;
: TEXT-RS-BAD ( -- str )  s\" require f.f\n: SU ( -- ) ROOK ;\n" ;
\ The file's check as a document, by loading it, and its check by the verifier,
\ for references and rename, both stop or defer at PN: it parses and enters a
\ quotation whose signal a check does not send.
: TEXT-RS-PN ( -- str )
   s\" require f.f\n: SU ( -- n ) ROOK ;\n: PN ( -- ) parse-name drop [: 0 0 kill drop ;] execute ;\nPN anything\n: LATER ( -- ) ;\n" ;
: TEXT-RS-DEP ( -- str )
   s\" require ../out/u.f\n: PN ( -- ) parse-name drop ;\nPN anything\n" ;
: TEXT-RU-DEP ( -- str )
   s\" require ../w/f.f\n: OU ( -- n ) ROOK ;\n" ;
: TEXT-RSI ( -- str )  s\" include f.f\n: SU ( -- n ) ROOK ;\n" ;
: TEXT-RT ( -- str )  s\" require s.f\n: TU ( -- n ) ROOK SU + ;\n" ;
: TEXT-RO ( -- str )  s\" require ../out/m.f\n: OU ( -- n ) ROOK ;\n" ;
: TEXT-RM ( -- str )  s\" include f.f\n" ;
: TEXT-RY ( -- str )
   s\" require f.f\npackage YP\n: ROOK ( -- n ) 3 ;\n: YU ( -- n ) ROOK ;\n;package\n" ;
: TEXT-RG ( -- str )  s\" : KAY ( -- n ) 1 ;\n" ;
: TEXT-LIFE ( -- str )
   s\" include g.f\nundefine KAY\ninclude g.f\n: LU ( -- n ) KAY ;\n" ;
: TEXT-RVG ( -- str )  s\" : GROOK ( -- n ) 1 ;\n" ;
: TEXT-RVH ( -- str )  s\" require lib/g.f\n: HU ( -- n ) GROOK ;\n" ;
: TEXT-RVE ( -- str )  s\" require ../h.f\nrequire lib/g.f\n: EU ( -- n ) GROOK ;\n" ;

: TEXT-RID ( -- str )
   TXT-B CLEAR
   s\" package RP\npublic\ninclude g.f\n: PU ( -- n ) KAY ;\n;package\n" HV+
   s\" package RQ\npublic\ninclude g.f\n;package\n" HV+
   s\" : UQ ( -- n ) RP:KAY RQ:KAY + ;\n" HV+
   s\" package EX\n: EK ( -- n ) 1 ;\n: EIN ( -- n ) EK ;\npublic\nEXPORT EK\n;package\n" HV+
   s\" : EOUT ( -- n ) EX:EK ;\n" HV+
   TXT$ ;

\ A shared workspace session has already initialized with its fixed root.
: INITIALIZE-WITH ( str -- )
   {: m:str :}
   SHARED? @ if exit then
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{}," MSG+
   m MSG+ s" }}" MSG+
   MSG$ FRAMED ;

: ROOT-URI+ ( str -- )
   PAR-B CLEAR s\" \"rootUri\":" PAR+ FIXTURE URI+ ;

: WORKSPACE-INIT ( -- )
   s" workspace" FIXTURE FS:MAKE-DIR
   s" workspace/w" FIXTURE FS:MAKE-DIR
   s" workspace/w" ROOT-URI+ PAR$ INITIALIZE-WITH ;

: DECL-TOO ( -- str )  s\" ,\"context\":{\"includeDeclaration\":true}" ;
: DECL-NOT ( -- str )  s\" ,\"context\":{\"includeDeclaration\":false}" ;

: REFS-ASK ( str str n n str -- )
   {: id:str p:str l:n c:n x:str :}
   s" textDocument/references" id p l c x AT-ASK-WITH ;

: REF+ ( str n n n -- )
   {: u:str l:n c1:n c2:n :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   s\" {\"uri\":\"" MSG+ u MSG+
   s\" \",\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+ s" }}}" MSG+ ;

: NOT-COVERED ( n -- )
   {: n:n :}
   n INT$ EXP+
   n 1 = if s"  file not covered:" else s"  files not covered:" then EXP+ ;

\ The warning the next frame must be, sent before an answer that leaves N
\ files out, begun in EXP: NAMED+ adds each file, NAMED-END hears it.
: NAMED ( n -- )
   {: n:n :}
   EXP-B CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"method\":\"window/showMessage\",\"params\":{\"type\":2," EXP+
   s\" \"message\":\"References may be incomplete: " EXP+ n NOT-COVERED ;

\ The rejection the next frame must be, of the rename with this id's JSON text
\ whose gather left N files out, begun in EXP: NAMED+ adds each file,
\ NAMED-END hears it.
: NOT-APPLIED ( str n -- )
   {: id:str n:n :}
   EXP-B CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" EXP+ id EXP+
   s\" ,\"error\":{\"code\":-32803,\"message\":\"Rename not applied: " EXP+ n NOT-COVERED ;

\ The file at this canonical path left out, named relative to the working
\ directory the server shares, and why.
: NAMED+ ( str str -- )
   {: p:str w:str :}
   s" \n" EXP+
   p SOURCE-ROOT:CWD$ SOURCE-ROOT:RELATIVE EXP+
   s" : " EXP+ w EXP+ ;

: NAMED-END ( -- )
   s\" \"}}" EXP+
   HEAR
   EXP$ HEARD ;

\ A conflict's first frame is its warning or rejection. Consume an unexpected
\ edit or location answer too, so a regression fails on that answer directly.
: CONFLICT-FIRST? ( -- bool )
   s\" \"}}" EXP+
   HEAR
   NEXT-BODY EXP$ STR:= ;

: ELSEWHERE+ ( str n str -- )
   {: p:str l:n s:str :}
   p CANON s" the token at line " NAMED+
   l INT$ EXP+
   s"  is bound to another word under " EXP+
   s CANON SOURCE-ROOT:CWD$ SOURCE-ROOT:RELATIVE EXP+ ;

: FAILED ( str str -- )
   {: id:str p:str :}
   HEAR
   OUT-AT @ {: from:n :}
   id -32803 REJECTED
   OUT-SPAN SPAN:$ STR:DATA from + OUT-AT @ from - >str
   p SOURCE-ROOT:CWD$ SOURCE-ROOT:RELATIVE STR:CONTAINS?
   s" -32803 names the file" HOLDS ;

: ROOK-DECL+ ( -- )  REF-A-PATH URI-OF 0 2 6 REF+ ;
: ROOK-USES+ ( -- )
   REF-A-PATH URI-OF 1 15 19 REF+
   REF-A-PATH URI-OF 1 21 25 REF+ ;

: REFS-TURNS ( -- )
   SESSION-INITIALIZE
   REF-A-PATH TEXT-REF-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-REF-A REF-A-PATH 1 s" verified" LISTED
   s" 3" REF-A-PATH 1 15 DECL-TOO REFS-ASK
   s" 4" REF-A-PATH 1 23 DECL-NOT REFS-ASK
   s" 5" REF-A-PATH 0 2 DECL-TOO REFS-ASK
   s" 6" REF-A-PATH 1 19 DECL-TOO REFS-ASK
   s" 7" REF-A-PATH 1 20 DECL-TOO REFS-ASK
   s" 8" REF-A-PATH 0 6 DECL-TOO REFS-ASK
   s" 9" REF-A-PATH 0 7 DECL-TOO REFS-ASK
   s" 10" REF-A-PATH 1 26 DECL-TOO REFS-ASK
   s" 11" REF-A-PATH 1 15 s" " REFS-ASK
   s" 12" REF-A-PATH 1 15 s\" ,\"context\":{}" REFS-ASK
   s" 13" REF-A-PATH 1 15 s\" ,\"context\":{\"includeDeclaration\":\"yes\"}" REFS-ASK
   s" 14" REF-A-PATH 1 -1 DECL-TOO REFS-ASK
   SAY
   s" 3" SYMBOLS-START ROOK-DECL+ ROOK-USES+ SYMBOLS-END
   s" 4" SYMBOLS-START ROOK-USES+ SYMBOLS-END
   s" 5" SYMBOLS-START ROOK-DECL+ ROOK-USES+ SYMBOLS-END
   s" 6" SYMBOLS-START ROOK-DECL+ ROOK-USES+ SYMBOLS-END
   s" 7" SYMBOLS-START SYMBOLS-END
   s" 8" SYMBOLS-START ROOK-DECL+ ROOK-USES+ SYMBOLS-END
   s" 9" SYMBOLS-START SYMBOLS-END
   s" 10" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: + " URI-LINE 7 8 REF+
   REF-A-PATH URI-OF 1 26 27 REF+
   SYMBOLS-END
   HEAR s" 11" -32602 REJECTED
   HEAR s" 12" -32602 REJECTED
   HEAR s" 13" -32602 REJECTED
   HEAR s" 14" -32602 REJECTED ;

: REFS-NOT-OPEN-TURNS ( -- )
   SESSION-INITIALIZE
   s" 3" REF-A-PATH 1 15 DECL-TOO REFS-ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32602 REJECTED ;

: REFS-WS-TREE ( -- )
   s" refs-ws" REFS-DIR s" refs-ws/w" REFS-DIR s" refs-ws/out" REFS-DIR
   s" refs-ws/w/f.f" TEXT-RF REFS-FILE
   s" refs-ws/w/d.f" TEXT-RD REFS-FILE
   s" refs-ws/w/e.f" TEXT-RE REFS-FILE
   s" refs-ws/w/s.f" TEXT-RSI REFS-FILE
   s" refs-ws/w/t.f" TEXT-RT REFS-FILE
   s" refs-ws/w/o.f" TEXT-RO REFS-FILE
   s" refs-ws/out/m.f" TEXT-RM REFS-FILE
   s" refs-ws/w/y.f" TEXT-RY REFS-FILE ;

\ The uses of f.f's ROOK in the folder, in the order of their files' paths.
: WS-USES+ ( -- )
   s" refs-ws/w/d.f" OPEN-URI 1 14 18 REF+
   s" refs-ws/w/e.f" OPEN-URI 1 14 18 REF+
   s" refs-ws/w/e.f" OPEN-URI 1 19 23 REF+
   s" refs-ws/w/o.f" DISK-URI 1 14 18 REF+
   s" refs-ws/w/s.f" DISK-URI 1 14 18 REF+
   s" refs-ws/w/t.f" DISK-URI 1 14 18 REF+ ;

\ No warning comes: out/m.f, which o.f's check reads, holds no use.
: REFS-WS-TURNS ( -- )
   REFS-WS-TREE
   PAR-B CLEAR
   s\" \"workspaceFolders\":[{\"uri\":\"untitled:x\",\"name\":\"x\"},{\"uri\":" PAR+
   s" refs-ws/w" FIXTURE URI+ s\" ,\"name\":\"w\"}]" PAR+
   PAR$ INITIALIZE-WITH
   s" refs-ws/w/d.f" FIXTURE TEXT-RD 1 OPENS
   s" refs-ws/w/e.f" FIXTURE TEXT-RE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" refs-ws/w/d.f" FIXTURE 1 s" verified" LISTED
   TEXT-RE s" refs-ws/w/e.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-ws/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   s" 3" SYMBOLS-START s" refs-ws/w/f.f" DISK-URI 0 2 6 REF+ WS-USES+ SYMBOLS-END ;

: KAY-DECL+ ( -- )  s" refs-id/g.f" DISK-URI 0 2 5 REF+ ;
: ID-REF+ ( n n n -- )
   {: l:n c1:n c2:n :}
   s" refs-id/id.f" OPEN-URI l c1 c2 REF+ ;

: KAY-NAMED ( -- )
   2 NAMED s" refs-id/g.f" CANON
   s" declares another word at the declaration's token" NAMED+
   s" refs-id/id.f" CANON
   s" declares another word at the declaration's token" NAMED+ NAMED-END ;
: REFS-ID-TURNS ( -- )
   s" refs-id" REFS-DIR
   s" refs-id/g.f" TEXT-RG REFS-FILE
   SESSION-INITIALIZE
   s" refs-id/id.f" FIXTURE TEXT-RID 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RID s" refs-id/id.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-id/id.f" FIXTURE 9 14 DECL-TOO REFS-ASK
   s" 4" s" refs-id/id.f" FIXTURE 9 21 DECL-TOO REFS-ASK
   s" 7" s" refs-id/id.f" FIXTURE 14 7 DECL-TOO REFS-ASK
   s" 8" s" refs-id/id.f" FIXTURE 16 16 DECL-TOO REFS-ASK
   SAY
   KAY-NAMED
   s" 3" SYMBOLS-START KAY-DECL+ 3 14 17 ID-REF+ 9 14 20 ID-REF+ SYMBOLS-END
   KAY-NAMED s" 4" SYMBOLS-START KAY-DECL+ 9 21 27 ID-REF+ SYMBOLS-END
   s" 7" SYMBOLS-START 11 2 4 ID-REF+ 12 15 17 ID-REF+ 14 7 9 ID-REF+ SYMBOLS-END
   s" 8" SYMBOLS-START 14 7 9 ID-REF+ 16 16 21 ID-REF+ SYMBOLS-END ;

: CVT-REF+ ( n n n -- )
   {: l:n c1:n c2:n :}
   HOVER-CVT-PATH URI-OF l c1 c2 REF+ ;

\ Each request at either converter a DEFTYPE declares, at its name's token, in
\ either case or package-qualified. A qualified use's whole spelling is
\ neither converter's word, so the server compares its tail, the bytes after
\ its colon.
: DEFTYPE-ASKS-TURNS ( -- )
   SESSION-INITIALIZE
   HOVER-CVT-PATH TEXT-HOVER-CVT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   HOVER-CVT-PATH 1 CLEAN
   s" 3" HOVER-CVT-PATH 4 20 HOVER-ASK
   s" 4" HOVER-CVT-PATH 4 27 HOVER-ASK
   s" 5" HOVER-CVT-PATH 4 35 HOVER-ASK
   s" 6" HOVER-CVT-PATH 4 42 HOVER-ASK
   s" 7" HOVER-CVT-PATH 6 18 HOVER-ASK
   s" 8" HOVER-CVT-PATH 6 30 HOVER-ASK
   s" 9" HOVER-CVT-PATH 4 20 HIGHLIGHT-ASK
   s" 10" HOVER-CVT-PATH 6 30 HIGHLIGHT-ASK
   s" 11" HOVER-CVT-PATH 3 9 HIGHLIGHT-ASK
   s" 12" HOVER-CVT-PATH TOKENS-ASK
   s" 13" HOVER-CVT-PATH 4 20 DECL-TOO REFS-ASK
   s" 14" HOVER-CVT-PATH 6 30 DECL-NOT REFS-ASK
   s" 15" HOVER-CVT-PATH 3 9 DECL-TOO REFS-ASK
   SAY
   s" >CVT-T" s" n -- hv-p:cvt-t" CVT-MD s" 3" s" markdown" 4 20 26 HOVERED
   s" CVT-T>N" s" hv-p:cvt-t -- n" CVT-MD s" 4" s" markdown" 4 27 34 HOVERED
   s" >CVT-T" s" n -- hv-p:cvt-t" CVT-MD s" 5" s" markdown" 4 35 41 HOVERED
   s" CVT-T>N" s" hv-p:cvt-t -- n" CVT-MD s" 6" s" markdown" 4 42 49 HOVERED
   s" >CVT-T" s" n -- hv-p:cvt-t" CVT-MD s" 7" s" markdown" 6 18 29 HOVERED
   s" CVT-T>N" s" hv-p:cvt-t -- n" CVT-MD s" 8" s" markdown" 6 30 42 HOVERED
   s" 9" SYMBOLS-START
   3 8 13 HIGHLIGHT+ 4 20 26 HIGHLIGHT+ 4 35 41 HIGHLIGHT+ 6 18 29 HIGHLIGHT+
   SYMBOLS-END
   s" 10" SYMBOLS-START
   3 8 13 HIGHLIGHT+ 4 27 34 HIGHLIGHT+ 4 42 49 HIGHLIGHT+ 6 30 42 HIGHLIGHT+
   SYMBOLS-END
   HEAR s" 11" NULL-RESULT
   s" 12" TOKENS-START
   4 2 6 FUNCTION+  0 18 6 FUNCTION+  0 7 7 FUNCTION+
   0 8 6 FUNCTION+  0 7 7 FUNCTION+
   2 2 4 FUNCTION+  0 16 11 FUNCTION+  0 12 12 FUNCTION+
   TOKENS-END
   s" 13" SYMBOLS-START
   3 8 13 CVT-REF+ 4 20 26 CVT-REF+ 4 35 41 CVT-REF+ 6 18 29 CVT-REF+
   SYMBOLS-END
   s" 14" SYMBOLS-START
   4 27 34 CVT-REF+ 4 42 49 CVT-REF+ 6 30 42 CVT-REF+
   SYMBOLS-END
   s" 15" HOVER-CVT-PATH FAILED ;

\ g.f, which no folder holds, is not named: a verified check reads it.
: REFS-LIFE-TURNS ( -- )
   s" refs-life" REFS-DIR
   s" refs-life/g.f" TEXT-RG REFS-FILE
   SESSION-INITIALIZE
   s" refs-life/life.f" FIXTURE TEXT-LIFE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-LIFE s" refs-life/life.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-life/life.f" FIXTURE 3 14 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-life/life.f" CANON s" several declaration visits" NAMED+ NAMED-END
   s" 3" SYMBOLS-START s" refs-life/g.f" DISK-URI 0 2 5 REF+ SYMBOLS-END ;

: UNV-ANSWER ( str bool n -- )
   {: id:str opened:bool at:n :}
   id SYMBOLS-START
   s" refs-unv/w/f.f" DISK-URI 0 2 6 REF+
   s" refs-unv/w/d.f" OPEN-URI 1 14 18 REF+
   opened if s" refs-unv/w/s.f" OPEN-URI else s" refs-unv/w/s.f" DISK-URI then
   1 at at 4 + REF+
   SYMBOLS-END ;

: REFS-UNV-TURNS ( -- )
   s" refs-unv" REFS-DIR s" refs-unv/w" REFS-DIR
   s" refs-unv/w/f.f" TEXT-RF REFS-FILE
   s" refs-unv/w/d.f" TEXT-RD REFS-FILE
   s" refs-unv/w/s.f" TEXT-RS-BAD REFS-FILE
   s" refs-unv/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-unv/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" refs-unv/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-unv/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-unv/w/s.f" CANON s" rejected" NAMED+ NAMED-END
   s" 3" false 12 UNV-ANSWER
   s" refs-unv/w/s.f" TEXT-RS-PN REFS-FILE
   s" 4" s" refs-unv/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-unv/w/s.f" CANON s" deferred" NAMED+ NAMED-END
   s" 4" false 14 UNV-ANSWER
   s" refs-unv/w/s.f" FIXTURE TEXT-RS-PN 1 OPENS
   s" 5" s" refs-unv/w/s.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   s" 6" s" refs-unv/w/s.f" FIXTURE 3 4 DECL-TOO REFS-ASK
   SAY
   TEXT-RS-PN s" refs-unv/w/s.f" FIXTURE CHECKS
   s" refs-unv/w/s.f" FIXTURE s" deferred" COMPLETED
   s" refs-unv/w/s.f" FIXTURE 1 EXPECT 3 0 3 2 2 s" E-CHECK-STOPPED" DIAG+ PUBLISHES
   1 NAMED s" refs-unv/w/s.f" CANON s" deferred" NAMED+ NAMED-END
   s" 5" true 14 UNV-ANSWER
   s" 6" SYMBOLS-START SYMBOLS-END ;

: REFS-REJECTED-TURNS ( -- )
   s" refs-rejected" REFS-DIR s" refs-rejected/w" REFS-DIR
   s" refs-rejected/w/f.f" TEXT-RF REFS-FILE
   s" refs-rejected/w/s.f" TEXT-RS-BAD REFS-FILE
   s" refs-rejected/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-rejected/w/s.f" FIXTURE TEXT-RS-BAD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RS-BAD s" refs-rejected/w/s.f" FIXTURE CHECKS
   s" refs-rejected/w/s.f" FIXTURE s" rejected" COMPLETED
   s" refs-rejected/w/s.f" FIXTURE 1 EXPECT 1 12 1 16 1 s" E-MISMATCH" DIAG+ PUBLISHES
   s" 3" s" refs-rejected/w/s.f" FIXTURE 1 12 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-rejected/w/s.f" CANON s" rejected" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   s" refs-rejected/w/f.f" DISK-URI 0 2 6 REF+
   s" refs-rejected/w/s.f" OPEN-URI 1 12 16 REF+
   SYMBOLS-END ;

: REFS-DEP-TURNS ( -- )
   s" refs-dep" REFS-DIR s" refs-dep/w" REFS-DIR s" refs-dep/out" REFS-DIR
   s" refs-dep/w/f.f" TEXT-RF REFS-FILE
   s" refs-dep/w/d.f" TEXT-RD REFS-FILE
   s" refs-dep/w/s.f" TEXT-RS-DEP REFS-FILE
   s" refs-dep/out/u.f" TEXT-RU-DEP REFS-FILE
   s" refs-dep/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-dep/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" refs-dep/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-dep/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-dep/w/s.f" CANON s" deferred" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   s" refs-dep/w/f.f" DISK-URI 0 2 6 REF+
   s" refs-dep/out/u.f" DISK-URI 1 14 18 REF+
   s" refs-dep/w/d.f" OPEN-URI 1 14 18 REF+
   SYMBOLS-END ;

: TEXT-REFS-READ ( -- str )
   s\" require d.f\ninclude x.f\n: EU ( -- n ) ROOK ;\n: BAD ( -- ) NO-SUCH-WORD ;\n" ;
: TEXT-REFS-READ-X ( -- str )  s\" \\ no changes to ROOK\n" ;
: TEXT-REFS-READ-EDIT ( -- str )
   s\" \\ changed after the probe read it\n" ;

\ The edit is written once d.f's list is heard, as the refs-halt cases write
\ their next turn, and the gate holds the request's references checks until
\ it is in the pipe: the check of e.f, which reads x.f, ends after the request
\ can read the edit however late the test writes it.
: REFS-PARTIAL-EDIT-TURNS ( -- )
   s" refs-read" REFS-DIR s" refs-read/w" REFS-DIR
   s" refs-read/w/d.f" TEXT-RF REFS-FILE
   s" refs-read/w/e.f" TEXT-REFS-READ REFS-FILE
   s" refs-read/w/x.f" TEXT-REFS-READ-X REFS-FILE
   s" refs-read/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-read/w/d.f" FIXTURE TEXT-RF 1 OPENS
   s" refs-read/w/x.f" FIXTURE TEXT-REFS-READ-X 1 OPENS
   s" 3" s" refs-read/w/d.f" FIXTURE 0 2 DECL-TOO REFS-ASK
   SAY SESSION-CAPABILITIES
   s" refs-read/w/d.f" FIXTURE 1 CLEAN
   s" refs-read/w/x.f" FIXTURE TEXT-REFS-READ-EDIT 2 CHANGES
   s" 4" s" refs-read/w/x.f" FIXTURE OUTLINE-ASK
   SAY
   RELEASE
   HEAR s" 3" -32801 REJECTED
   s" refs-read/w/x.f" FIXTURE 2 CLEAN
   s" 4" SYMBOLS-START SYMBOLS-END ;

: REFS-ALIAS-A ( -- str )  s" refs-alias/a.f" FIXTURE ;
: REFS-ALIAS-B ( -- str )  s" refs-alias/b.f" FIXTURE ;
: TEXT-REFS-ALIAS-A ( -- str )  s\" : DUCK ( -- n ) 1 ;\n" ;
: TEXT-REFS-ALIAS-B ( -- str )
   s\" : ROOK ( -- n ) 1 ;\n: USE-ROOK ( -- n ) ROOK ;\n" ;

\ Two URIs of one canonical file have different open buffers. The check of
\ b.f owns ROOK's declaration; a.f cannot certify or supply its uses.
: REFS-ALIAS-TURNS ( -- )
   s" refs-alias" REFS-DIR
   REFS-ALIAS-A TEXT-REFS-ALIAS-A FS:WRITE-ALL
   s" a.f" REFS-ALIAS-B FS:MAKE-SYMLINK
   SESSION-INITIALIZE
   REFS-ALIAS-A TEXT-REFS-ALIAS-A 1 OPENS
   SAY SESSION-CAPABILITIES
   REFS-ALIAS-A 1 CLEAN
   REFS-ALIAS-B TEXT-REFS-ALIAS-B 1 OPENS
   SAY REFS-ALIAS-B 1 CLEAN
   s" 3" REFS-ALIAS-B 1 20 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-alias/a.f" CANON s" source revision differs" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   REFS-ALIAS-B URI-OF 0 2 6 REF+
   SYMBOLS-END ;

: REFS-LD-TURNS ( -- )
   s" refs-ld" REFS-DIR s" refs-ld/w" REFS-DIR
   s" refs-ld/w/f.f" TEXT-RF REFS-FILE
   s" refs-ld/w/d.f" TEXT-RD REFS-FILE
   s" refs-ld/w/ld.f" s\" 0 SCRIPT-ARGV$ included\n" REFS-FILE
   s" refs-ld/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-ld/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" refs-ld/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-ld/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-ld/w/ld.f" CANON s" E-DISC-DYNAMIC" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   s" refs-ld/w/f.f" DISK-URI 0 2 6 REF+
   s" refs-ld/w/d.f" OPEN-URI 1 14 18 REF+
   SYMBOLS-END ;

: REFS-UNSAVED-TURNS ( -- )
   s" refs-uns" REFS-DIR s" refs-uns/w" REFS-DIR
   s" refs-uns/w/f.f" TEXT-RF REFS-FILE
   s" refs-uns/w/s.f" TEXT-RS REFS-FILE
   s" refs-uns/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-uns/w/f.f" FIXTURE TEXT-RF-MOVED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RF-MOVED s" refs-uns/w/f.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-uns/w/f.f" FIXTURE 1 2 DECL-TOO REFS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" refs-uns/w/f.f" OPEN-URI 1 2 6 REF+
   s" refs-uns/w/s.f" DISK-URI 1 14 18 REF+
   SYMBOLS-END ;

: REFS-DIGEST-TURNS ( -- )
   s" refs-dig" REFS-DIR s" refs-dig/w" REFS-DIR
   s" refs-dig/w/f.f" TEXT-RF REFS-FILE
   s" refs-dig/w/d.f" TEXT-RD REFS-FILE
   s" refs-dig/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-dig/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" refs-dig/w/d.f" FIXTURE 1 s" verified" LISTED
   s" refs-dig/w/f.f" TEXT-RF-TAIL REFS-FILE
   s" 3" s" refs-dig/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   TEXT-RD s" refs-dig/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" SYMBOLS-START
   s" refs-dig/w/f.f" DISK-URI 0 2 6 REF+
   s" refs-dig/w/d.f" OPEN-URI 1 14 18 REF+
   SYMBOLS-END ;

: TEXT-RDB ( -- str )  s\" require b.f\n: DU ( -- n ) ROOK ;\n" ;
: TEXT-RSTL ( -- str )  s\" require ../lib/f.f\n: DU ( -- n ) ROOK ;\n" ;

: REFS-STALE-TURNS ( -- )
   s" refs-stl" REFS-DIR s" refs-stl/lib" REFS-DIR s" refs-stl/w" REFS-DIR
   s" refs-stl/lib/f.f" TEXT-RF REFS-FILE
   s" refs-stl/w/d.f" TEXT-RSTL REFS-FILE
   s" refs-stl/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-stl/w/d.f" FIXTURE TEXT-RSTL 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RSTL s" refs-stl/w/d.f" FIXTURE 1 s" verified" LISTED
   s" refs-stl/lib/f.f" TEXT-RF-MOVED REFS-FILE
   s" 3" s" refs-stl/w/d.f" FIXTURE 1 14 DECL-TOO REFS-ASK
   SAY
   TEXT-RSTL s" refs-stl/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" SYMBOLS-START
   s" refs-stl/lib/f.f" DISK-URI 1 2 6 REF+
   s" refs-stl/w/d.f" OPEN-URI 1 14 18 REF+
   SYMBOLS-END ;

: REFS-REQ-TURNS ( -- )
   s" refs-req" REFS-DIR s" refs-req/w" REFS-DIR
   s" refs-req/w/f.f" TEXT-RF REFS-FILE
   s" refs-req/w/b.f" TEXT-RM REFS-FILE
   s" refs-req/w/d.f" TEXT-RDB REFS-FILE
   s" refs-req/w/s.f" TEXT-RS REFS-FILE
   s" refs-req/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-req/w/d.f" FIXTURE TEXT-RDB 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RDB s" refs-req/w/d.f" FIXTURE 1 s" verified" LISTED
   s" refs-req/w/b.f" s\" \\ nothing\n" REFS-FILE
   s" 3" s" refs-req/w/d.f" FIXTURE 1 14 DECL-NOT REFS-ASK
   SAY
   TEXT-RDB s" refs-req/w/d.f" FIXTURE CHECKS
   s" refs-req/w/d.f" FIXTURE s" rejected" COMPLETED
   s" refs-req/w/d.f" FIXTURE 1 EXPECT
   1 14 1 18 1 s" E-UNDEFINED" DIAG+ PUBLISHES
   s" 3" SYMBOLS-START SYMBOLS-END ;

: REFS-FE-TURNS ( -- )
   s" refs-fe" REFS-DIR s" refs-fe/w" REFS-DIR
   s" refs-fe/w/f.f" TEXT-RF REFS-FILE
   s" refs-fe/w/d.f" TEXT-RD REFS-FILE
   s" refs-fe/w/s.f" TEXT-RS REFS-FILE
   PAR-B CLEAR s\" \"workspaceFolders\":[],\"rootUri\":" PAR+ s" refs-fe/w" FIXTURE URI+
   PAR$ INITIALIZE-WITH
   s" refs-fe/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" refs-fe/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-fe/w/d.f" FIXTURE 1 14 DECL-NOT REFS-ASK
   SAY
   s" 3" SYMBOLS-START s" refs-fe/w/d.f" OPEN-URI 1 14 18 REF+ SYMBOLS-END ;

\ A tree of the folder w whose files' own loads reach no declaration that a
\ check reads them under: f.f declares ROOK; q/b.f, open, requires ../s/x.f
\ and y.f, which x.f requires too, found only under q/, the root that reached
\ x.f, where q/y.f includes ../f.f; b.f and x.f use ROOK. lib/g.f declares
\ GROOK; e.f, open, requires it and ../h.f, above the folder and open, whose
\ load of lib/g.f resolves against e.f's root, the folder, and whose own check
\ is rejected; e.f and h.f use GROOK.
: TEXT-RXB ( -- str )  s\" require ../s/x.f\nrequire y.f\n: BU ( -- n ) ROOK ;\n" ;
: TEXT-RXX ( -- str )  s\" require y.f\n: XU ( -- n ) ROOK ;\n" ;
: TEXT-RXY ( -- str )  s\" include ../f.f\n" ;

: REFS-RCH-TURNS ( -- )
   s" refs-rch" REFS-DIR s" refs-rch/w" REFS-DIR s" refs-rch/w/q" REFS-DIR
   s" refs-rch/w/s" REFS-DIR s" refs-rch/w/lib" REFS-DIR
   s" refs-rch/w/f.f" TEXT-RF REFS-FILE
   s" refs-rch/w/q/b.f" TEXT-RXB REFS-FILE
   s" refs-rch/w/s/x.f" TEXT-RXX REFS-FILE
   s" refs-rch/w/q/y.f" TEXT-RXY REFS-FILE
   s" refs-rch/w/lib/g.f" TEXT-RVG REFS-FILE
   s" refs-rch/h.f" TEXT-RVH REFS-FILE
   s" refs-rch/w/e.f" TEXT-RVE REFS-FILE
   s" refs-rch/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-rch/w/q/b.f" FIXTURE TEXT-RXB 1 OPENS
   s" refs-rch/w/e.f" FIXTURE TEXT-RVE 1 OPENS
   s" refs-rch/h.f" FIXTURE TEXT-RVH 1 OPENS
   SAY
   SESSION-CAPABILITIES
   3 PUBLISH-BATCH
   TEXT-RXB s" refs-rch/w/q/b.f" FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-RVE s" refs-rch/w/e.f" FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-RVH s" refs-rch/h.f" FIXTURE CHECKS
   s" refs-rch/h.f" FIXTURE s" rejected" COMPLETED
   s" refs-rch/h.f" FIXTURE 1 EXPECT 0 8 0 15 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES-ANY
   s" 3" s" refs-rch/w/q/b.f" FIXTURE 2 14 DECL-TOO REFS-ASK
   s" 4" s" refs-rch/w/e.f" FIXTURE 2 14 DECL-TOO REFS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" refs-rch/w/f.f" DISK-URI 0 2 6 REF+
   s" refs-rch/w/q/b.f" OPEN-URI 2 14 18 REF+
   s" refs-rch/w/s/x.f" DISK-URI 1 14 18 REF+
   SYMBOLS-END
   s" 4" SYMBOLS-START
   s" refs-rch/w/lib/g.f" DISK-URI 0 2 7 REF+
   s" refs-rch/h.f" OPEN-URI 1 14 19 REF+
   s" refs-rch/w/e.f" OPEN-URI 2 14 19 REF+
   SYMBOLS-END ;

: TEXT-RFD ( -- str )
   s\" : ROOK ( -- n ) 1 ;\ninclude ../z.f\ninclude y.f\n: DU ( -- n ) ROOK ;\n" ;
: TEXT-RFZ ( -- str )  s\" : ZU ( -- n ) ROOK ;\n" ;
: TEXT-RFY ( -- str )  s\" : YU ( -- n ) ROOK ;\n" ;

: REFS-FRG-TURNS ( -- )
   s" refs-frg" REFS-DIR s" refs-frg/w" REFS-DIR
   s" refs-frg/w/d.f" TEXT-RFD REFS-FILE
   s" refs-frg/z.f" TEXT-RFZ REFS-FILE
   s" refs-frg/w/y.f" TEXT-RFY REFS-FILE
   s" refs-frg/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-frg/w/d.f" FIXTURE TEXT-RFD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RFD s" refs-frg/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-frg/w/d.f" FIXTURE 0 2 DECL-TOO REFS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" refs-frg/w/d.f" OPEN-URI 0 2 6 REF+
   s" refs-frg/w/d.f" OPEN-URI 3 14 18 REF+
   s" refs-frg/w/y.f" DISK-URI 0 14 18 REF+
   s" refs-frg/z.f" DISK-URI 0 14 18 REF+
   SYMBOLS-END ;

: TEXT-RCD ( -- str )  s\" : ROOK ( -- n ) 1 ;\ninclude z.f\n" ;
: TEXT-RCE ( -- str )  s\" : ROOK ( -- n ) 2 ;\ninclude z.f\n" ;
: TEXT-RCE-BAD ( -- str )
   s\" : ROOK ( -- n ) 2 ;\ninclude z.f\n: EU ( -- n ) NOPE ;\n" ;

: REFS-CNF-TURNS ( -- )
   s" refs-cnf" REFS-DIR s" refs-cnf/w" REFS-DIR
   s" refs-cnf/w/d.f" TEXT-RCD REFS-FILE
   s" refs-cnf/w/e.f" TEXT-RCE REFS-FILE
   s" refs-cnf/w/z.f" TEXT-RFZ REFS-FILE
   s" refs-cnf/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-cnf/w/d.f" FIXTURE TEXT-RCD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RCD s" refs-cnf/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-cnf/w/d.f" FIXTURE 0 2 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-cnf/w/z.f" 1 s" refs-cnf/w/e.f" ELSEWHERE+ NAMED-END
   s" 3" SYMBOLS-START
   s" refs-cnf/w/d.f" OPEN-URI 0 2 6 REF+
   s" refs-cnf/w/z.f" DISK-URI 0 14 18 REF+
   SYMBOLS-END ;

\ d.f checks z.f inside REVIEW, where DUP and >U8 are private.
\ z.f alone, and e.f requiring it, check the same bytes outside REVIEW,
\ binding the engine's primitive and image word. These checks verify, so each
\ shared token conflicts.
: TEXT-ENG-D ( -- str )
   s\" package REVIEW\n: DUP ( n -- n n ) 0 over + ;\n: >U8 ( n -- u8 ) drop 0 ;\ninclude z.f\n;package\n" ;
: TEXT-ENG-Z ( -- str )
   s\" : ZU ( n -- n n ) DUP ;\n: AU ( n -- u8 ) >U8 ;\n" ;
: TEXT-ENG-E ( -- str )  s\" require z.f\n" ;

\ References of REVIEW's DUP, which z.f alone binds to the primitive, and of
\ its >U8, which z.f alone binds to the image word.
: REFS-ENG-TURNS ( -- )
   s" refs-eng" REFS-DIR s" refs-eng/w" REFS-DIR
   s" refs-eng/w/d.f" TEXT-ENG-D REFS-FILE
   s" refs-eng/w/z.f" TEXT-ENG-Z REFS-FILE
   s" refs-eng/w/e.f" TEXT-ENG-E REFS-FILE
   s" refs-eng/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-eng/w/d.f" FIXTURE TEXT-ENG-D 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-ENG-D s" refs-eng/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-eng/w/d.f" FIXTURE 1 2 DECL-TOO REFS-ASK
   s" 4" s" refs-eng/w/d.f" FIXTURE 2 2 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-eng/w/z.f" 1 s" refs-eng/w/z.f" ELSEWHERE+
   CONFLICT-FIRST? dup s" primitive binding conflicts" HOLDS if
      s" 3" SYMBOLS-START
      s" refs-eng/w/d.f" OPEN-URI 1 2 5 REF+
      s" refs-eng/w/z.f" DISK-URI 0 18 21 REF+ SYMBOLS-END
   then
   1 NAMED s" refs-eng/w/z.f" 2 s" refs-eng/w/z.f" ELSEWHERE+
   CONFLICT-FIRST? dup s" image binding conflicts" HOLDS if
      s" 4" SYMBOLS-START
      s" refs-eng/w/d.f" OPEN-URI 2 2 5 REF+
      s" refs-eng/w/z.f" DISK-URI 1 17 20 REF+ SYMBOLS-END
   then ;

: TEXT-RPKG ( -- str )
   s\" package RQ\npublic\ninclude f.f\n: QU ( -- n ) ROOK ;\n;package\n" ;

\ A rename of the token would change q.f's composition, so q.f is named.
: REFS-PKG-TURNS ( -- )
   s" refs-pkg" REFS-DIR s" refs-pkg/w" REFS-DIR
   s" refs-pkg/w/f.f" TEXT-RF REFS-FILE
   s" refs-pkg/w/q.f" TEXT-RPKG REFS-FILE
   s" refs-pkg/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-pkg/w/f.f" FIXTURE TEXT-RF 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RF s" refs-pkg/w/f.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-pkg/w/f.f" FIXTURE 0 2 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-pkg/w/q.f" CANON
   s" declares another word at the declaration's token" NAMED+ NAMED-END
   s" 3" SYMBOLS-START s" refs-pkg/w/f.f" OPEN-URI 0 2 6 REF+ SYMBOLS-END ;

\ A rename of the token would change RQ's word too, so q2.f is named.
: TEXT-RVIS ( -- str )
   TXT-B CLEAR
   s\" include f.f\npackage RQ\npublic\ninclude f.f\n;package\n" HV+
   s\" : QU ( -- n ) RQ:ROOK ROOK + ;\n" HV+
   TXT$ ;
: REFS-VIS-TURNS ( -- )
   s" refs-vis" REFS-DIR s" refs-vis/w" REFS-DIR
   s" refs-vis/w/f.f" TEXT-RF REFS-FILE
   s" refs-vis/w/q2.f" TEXT-RVIS REFS-FILE
   s" refs-vis/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-vis/w/f.f" FIXTURE TEXT-RF 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RF s" refs-vis/w/f.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-vis/w/f.f" FIXTURE 0 2 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-vis/w/q2.f" CANON
   s" declares another word at the declaration's token" NAMED+ NAMED-END
   s" 3" SYMBOLS-START s" refs-vis/w/f.f" OPEN-URI 0 2 6 REF+
   s" refs-vis/w/q2.f" DISK-URI 5 22 26 REF+ SYMBOLS-END ;

: TEXT-RN ( -- str )
   TXT-B CLEAR
   s\" : ROOK ( -- n ) 1 ;\n: LOOK ( str -- ) drop ;\nnames: LOOK\n" HV+
   s\" : SEEK ( -- ) s\" ROOK\" LOOK ;\n: SEEK2 ( -- ) s\" ROOK\" XREF-FIND drop ;\n" HV+
   s\" : TWO ( -- n ) ROOK 1 + ;\n" HV+
   TXT$ ;

: RN-PATH ( -- str )  s" ref-n.f" FIXTURE ;
: RN-REF+ ( n n n -- )
   {: l:n c1:n c2:n :}
   RN-PATH URI-OF l c1 c2 REF+ ;
: RN-USES+ ( -- )  3 17 21 RN-REF+  4 18 22 RN-REF+  5 15 19 RN-REF+ ;

: REFS-NAMED-TURNS ( -- )
   SESSION-INITIALIZE
   RN-PATH TEXT-RN 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RN RN-PATH 1 s" verified" LISTED
   s" 3" RN-PATH 0 2 DECL-TOO REFS-ASK
   s" 4" RN-PATH 3 17 DECL-TOO REFS-ASK
   s" 5" RN-PATH 4 21 DECL-NOT REFS-ASK
   SAY
   s" 3" SYMBOLS-START 0 2 6 RN-REF+ RN-USES+ SYMBOLS-END
   s" 4" SYMBOLS-START 0 2 6 RN-REF+ RN-USES+ SYMBOLS-END
   s" 5" SYMBOLS-START RN-USES+ SYMBOLS-END ;

: TEXT-PR-A ( -- str )  s\" : A ( -- n ) 2 3 * ;\n" ;
: TEXT-PR-B ( -- str )  s\" : B ( -- n ) 4 5 * ;\n" ;
: TEXT-PR-C ( -- str )  s\" : C ( -- n ) 6 7 * ;\n" ;
: TEXT-PR-ELAB ( -- str )
   s\" : E ( n [ n -- n ] -- n ) execute ;\n" ;
: TEXT-PR-SHADOW ( -- str )
   s\" undefine *\n: * ( n n -- n ) + ;\n: S ( -- n ) 2 3 * ;\n" ;
: PR-A-PATH ( -- str )  s" refs-prim/w/a.f" FIXTURE ;
: PR-C-PATH ( -- str )  s" refs-prim/w/c.f" FIXTURE ;

: PRIM-REF-TREE ( -- )
   s" refs-prim" REFS-DIR s" refs-prim/w" REFS-DIR
   s" refs-prim/w/a.f" TEXT-PR-A REFS-FILE
   s" refs-prim/w/b.f" TEXT-PR-B REFS-FILE
   s" refs-prim/w/e.f" TEXT-PR-ELAB REFS-FILE
   s" refs-prim/w/s.f" TEXT-PR-SHADOW REFS-FILE ;

: PRIM-DECL-TREE ( -- )
   s" refs-prim-decl" REFS-DIR s" refs-prim-decl/w" REFS-DIR
   s" refs-prim-decl/w/a.f" TEXT-PR-A REFS-FILE
   s" refs-prim-decl/w/b.f" TEXT-PR-B REFS-FILE
   s" refs-prim-decl/w/s.f" TEXT-PR-SHADOW REFS-FILE ;
: PR-DECL-A-PATH ( -- str )  s" refs-prim-decl/w/a.f" FIXTURE ;

: PRIM-REF-USES ( -- )
   s" refs-prim/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim/w/b.f" DISK-URI 0 17 18 REF+
   s" refs-prim/w/c.f" OPEN-URI 0 17 18 REF+ ;

: PRIM-REF-TURNS ( -- )
   PRIM-REF-TREE
   s" refs-prim/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   PR-A-PATH TEXT-PR-A 1 OPENS
   PR-C-PATH TEXT-PR-C 1 OPENS
   s" refs-prim/w/e.f" FIXTURE TEXT-PR-ELAB 1 OPENS
   SAY
   SESSION-CAPABILITIES
   3 PUBLISH-BATCH
   TEXT-PR-A PR-A-PATH 1 s" verified" BATCH-LISTED
   TEXT-PR-C PR-C-PATH 1 s" verified" BATCH-LISTED
   TEXT-PR-ELAB s" refs-prim/w/e.f" FIXTURE 1 s" verified" BATCH-LISTED
   s" 3" PR-A-PATH 0 17 DECL-TOO REFS-ASK
   s" 4" PR-C-PATH 0 17 DECL-NOT REFS-ASK
   s" textDocument/prepareRename" s" 5" PR-A-PATH 0 17 AT-ASK
   s" textDocument/rename" s" 6" PR-A-PATH 0 17
   s\" ,\"newName\":\"CROW\"" AT-ASK-WITH
   s" 7" s" refs-prim/w/e.f" FIXTURE 0 26 DECL-TOO REFS-ASK
   SAY
   s" 3" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 REF+
   PRIM-REF-USES SYMBOLS-END
   s" 4" SYMBOLS-START PRIM-REF-USES SYMBOLS-END
   HEAR s" 5" -32803 REJECTED
   HEAR s" 6" -32803 REJECTED
   s" 7" SYMBOLS-START
   PRIM-SOURCE-PATH s" ELAB: execute" URI-LINE 6 13 REF+
   s" refs-prim/w/e.f" OPEN-URI 0 26 33 REF+
   SYMBOLS-END ;

: TEXT-PR-UPPER ( -- str )
   s\" : A ( -- ) NULL-PTR drop ;\n" ;

: PRIM-UPPER-TURNS ( -- )
   s" refs-prim-upper" REFS-DIR s" refs-prim-upper/w" REFS-DIR
   s" refs-prim-upper/w/a.f" TEXT-PR-UPPER REFS-FILE
   s" refs-prim-upper/w/b.f" TEXT-PR-UPPER REFS-FILE
   s" refs-prim-upper/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-prim-upper/w/a.f" FIXTURE TEXT-PR-UPPER 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PR-UPPER s" refs-prim-upper/w/a.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-prim-upper/w/a.f" FIXTURE 0 12 DECL-NOT REFS-ASK
   SAY
   s" 3" SYMBOLS-START
   s" refs-prim-upper/w/a.f" OPEN-URI 0 11 19 REF+
   s" refs-prim-upper/w/b.f" DISK-URI 0 11 19 REF+
   SYMBOLS-END ;

\ More subjects than one lane checks, so two lanes run at once.
: PRIM-WAVE-PATH ( n -- str )
   {: k:n :}
   SB-RESET s" refs-prim-wave/w/" SB-APPEND
   k 10 < if s" 0" SB-APPEND then
   k FMT:SB-U s" .f" SB-APPEND SB$ ;

: TEXT-PR-WAVE-DEP ( -- str )
   s\" require dep.f\n: A ( -- n ) 2 3 * DEP + ;\n" ;
: TEXT-PR-WAVE-BAD ( -- str )
   s\" : B ( -- n ) NOPE ;\n" ;
: TEXT-PR-DEP-DISK ( -- str )
   s\" : DEP ( -- n ) NOPE ;\n" ;
: TEXT-PR-DEP-OPEN ( -- str )
   s\" : DEP ( -- n ) 3 ;\n" ;

: PRIM-WAVE-TURNS ( -- )
   s" refs-prim-wave" REFS-DIR s" refs-prim-wave/w" REFS-DIR
   66 0 ?do
      i PRIM-WAVE-PATH
      i 17 = if TEXT-PR-SHADOW else
      i 31 = if TEXT-PR-WAVE-DEP else
      i 33 = if TEXT-PR-WAVE-BAD else TEXT-PR-A then then then
      REFS-FILE
   loop
   s" refs-prim-wave/w/dep.f" TEXT-PR-DEP-DISK REFS-FILE
   s" refs-prim-wave/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   0 PRIM-WAVE-PATH FIXTURE TEXT-PR-A 1 OPENS
   s" refs-prim-wave/w/dep.f" FIXTURE TEXT-PR-DEP-OPEN 2 OPENS
   SAY
   SESSION-CAPABILITIES
   2 PUBLISH-BATCH
   TEXT-PR-A 0 PRIM-WAVE-PATH FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-PR-DEP-OPEN s" refs-prim-wave/w/dep.f" FIXTURE 2 s" verified" BATCH-LISTED
   s" 3" 0 PRIM-WAVE-PATH FIXTURE 0 17 DECL-NOT REFS-ASK
   SAY
   1 NAMED 33 PRIM-WAVE-PATH CANON s" rejected" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   66 0 ?do
      i 17 <> i 33 <> and if
         i PRIM-WAVE-PATH
         i 0= if OPEN-URI else DISK-URI then
         i 31 = if 1 else 0 then 17 18 REF+
      then
   loop
   SYMBOLS-END ;

\ A subject in the second lane whose check ends without a verdict makes that
\ lane retry individually, including a later subject.
: PRIM-FAIL-PATH ( n -- str )
   {: k:n :}
   SB-RESET s" refs-prim-fail/w/" SB-APPEND
   k 10 < if s" 0" SB-APPEND then
   k FMT:SB-U s" .f" SB-APPEND SB$ ;

: PRIM-BATCH-FAIL-TURNS ( -- )
   s" refs-prim-fail" REFS-DIR s" refs-prim-fail/w" REFS-DIR
   67 0 ?do i PRIM-FAIL-PATH TEXT-PR-A REFS-FILE loop
   s" refs-prim-fail/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-prim-fail/w/00.f" FIXTURE TEXT-PR-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PR-A s" refs-prim-fail/w/00.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-prim-fail/w/00.f" FIXTURE 0 17 DECL-NOT REFS-ASK
   65 PRIM-FAIL-PATH CANON INCOMPLETE-FOR
   SAY
   1 NAMED 65 PRIM-FAIL-PATH CANON s" incomplete" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   67 0 ?do
      i 65 <> if
         i PRIM-FAIL-PATH
         i 0= if OPEN-URI else DISK-URI then
         0 17 18 REF+
      then
   loop
   SYMBOLS-END
   INCOMPLETE-OFF ;

\ The checker still gives uses their canonical entry marker.
: PRIM-MISSING-TURNS ( -- )
   s" refs-prim-missing" REFS-DIR s" refs-prim-missing/w" REFS-DIR
   s" refs-prim-missing/w/a.f" TEXT-PR-A REFS-FILE
   s" refs-prim-missing/w/b.f" TEXT-PR-B REFS-FILE
   s" refs-prim-missing/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-prim-missing/w/a.f" FIXTURE TEXT-PR-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PR-A s" refs-prim-missing/w/a.f" FIXTURE 1 s" verified" LISTED
   PRIM-SOURCE-PATH s\" \\ changed\n" 1 OPENS
   SAY
   PRIM-SOURCE-PATH 1 EXPECT PUBLISHES
   s" refs-prim-missing/w/a.f" FIXTURE 1 EXPECT PUBLISHES
   s" 3" s" refs-prim-missing/w/a.f" FIXTURE 0 17 DECL-NOT REFS-ASK
   s" 4" s" refs-prim-missing/w/a.f" FIXTURE 0 17 DECL-TOO REFS-ASK
   SAY
   1 NAMED PRIM-SOURCE-PATH s" engine-provided" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   s" refs-prim-missing/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim-missing/w/b.f" DISK-URI 0 17 18 REF+
   SYMBOLS-END
   1 NAMED PRIM-SOURCE-PATH s" primitive source cannot be located" NAMED+ NAMED-END
   s" 4" SYMBOLS-START
   s" refs-prim-missing/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim-missing/w/b.f" DISK-URI 0 17 18 REF+
   SYMBOLS-END ;

: PRIM-DECL-TURNS ( -- )
   PRIM-DECL-TREE
   s" refs-prim-decl/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   SAY
   SESSION-CAPABILITIES
   PR-DECL-A-PATH TEXT-PR-A 1 OPENS
   PRIM-SOURCE-PATH dup TREE$ 1 OPENS
   STREAM
   2 PUBLISH-BATCH
   TEXT-PR-A PR-DECL-A-PATH 1 s" verified" BATCH-LISTED
   PRIM-SOURCE-PATH 1 EXPECT PUBLISHES-ANY
   s" 3" PRIM-SOURCE-PATH s" EPRIM: * " PATH-LINE 7 DECL-TOO REFS-ASK
   s" 4" PRIM-SOURCE-PATH s" EPRIM: * " PATH-LINE 6 DECL-TOO REFS-ASK
   s" 5" PRIM-SOURCE-PATH s" EPRIM: +      PE-PTR-A-OFF " PATH-LINE
   7 DECL-TOO REFS-ASK
   s" 6" PRIM-SOURCE-PATH s" EPRIM: * " PATH-LINE 7 DECL-NOT REFS-ASK
   s" 7" PRIM-SOURCE-PATH s" EPRIM: * " PATH-LINE 8 DECL-TOO REFS-ASK
   SAY
   1 NAMED PRIM-SOURCE-PATH s" engine-provided" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 REF+
   s" refs-prim-decl/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim-decl/w/b.f" DISK-URI 0 17 18 REF+
   SYMBOLS-END
   s" 4" SYMBOLS-START SYMBOLS-END
   1 NAMED PRIM-SOURCE-PATH s" engine-provided" NAMED+ NAMED-END
   s" 5" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: + " URI-LINE 7 8 REF+
   s" refs-prim-decl/w/s.f" DISK-URI 1 17 18 REF+
   SYMBOLS-END
   1 NAMED PRIM-SOURCE-PATH s" engine-provided" NAMED+ NAMED-END
   s" 6" SYMBOLS-START
   s" refs-prim-decl/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim-decl/w/b.f" DISK-URI 0 17 18 REF+
   SYMBOLS-END
   1 NAMED PRIM-SOURCE-PATH s" engine-provided" NAMED+ NAMED-END
   s" 7" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 REF+
   s" refs-prim-decl/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim-decl/w/b.f" DISK-URI 0 17 18 REF+
   SYMBOLS-END ;

: TEXT-PR-BAD ( -- str )  s\" : BAD ( -- n ) 2 3 * NOPE ;\n" ;
: PRIM-COVER-TURNS ( -- )
   s" refs-prim-cover" REFS-DIR s" refs-prim-cover/w" REFS-DIR
   s" refs-prim-cover/w/a.f" TEXT-PR-A REFS-FILE
   s" refs-prim-cover/w/bad.f" TEXT-PR-BAD REFS-FILE
   s" refs-prim-cover/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-prim-cover/w/a.f" FIXTURE TEXT-PR-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-PR-A s" refs-prim-cover/w/a.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-prim-cover/w/a.f" FIXTURE 0 17 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-prim-cover/w/bad.f" CANON s" rejected" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: * " URI-LINE 7 8 REF+
   s" refs-prim-cover/w/a.f" OPEN-URI 0 17 18 REF+
   s" refs-prim-cover/w/bad.f" DISK-URI 0 19 20 REF+
   SYMBOLS-END ;

: PRIM-CONFLICT-TURNS ( -- )
   s" refs-prim-conflict" REFS-DIR s" refs-prim-conflict/w" REFS-DIR
   s" refs-prim-conflict/w/d.f" TEXT-ENG-D REFS-FILE
   s" refs-prim-conflict/w/z.f" TEXT-ENG-Z REFS-FILE
   s" refs-prim-conflict/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" refs-prim-conflict/w/z.f" FIXTURE TEXT-ENG-Z 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-ENG-Z s" refs-prim-conflict/w/z.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" refs-prim-conflict/w/z.f" FIXTURE 0 18 DECL-TOO REFS-ASK
   SAY
   1 NAMED s" refs-prim-conflict/w/z.f"
   1 s" refs-prim-conflict/w/d.f" ELSEWHERE+ NAMED-END
   s" 3" SYMBOLS-START
   PRIM-SOURCE-PATH s" EPRIM: dup " URI-LINE 7 10 REF+
   s" refs-prim-conflict/w/z.f" OPEN-URI 0 18 21 REF+
   SYMBOLS-END ;

variable PROBE-DECLS

: PROBE-SEEN ( -- )  LSP-DEFS:PROBE LSP-DEFS:DEFS-DECL-RANGE - PROBE-DECLS ! ;
: PROBE-THROWN ( -- )  PROBE-SEEN LSP:E-LSP-PARAMS throw ;

: REFS-PROBE ( -- )
   0 PROBE-DECLS !
   TEXT-ID-PROBE ID-PROBE-PATH s" " -1 [: PROBE-SEEN ;] LSP-CHECK:USES
   s" references-probe: verified" T-LABEL LSP-CHECK:OUTCOME$ s" verified" T$=
   s" references-probe: gathered" T-LABEL PROBE-DECLS @ 0 > TTRUE
   s" references-probe: removed" T-LABEL
   LSP-DEFS:PROBE LSP-DEFS:DEFS-DECL-RANGE = TTRUE
   0 PROBE-DECLS !
   [: TEXT-ID-PROBE ID-PROBE-PATH s" " -1 [: PROBE-THROWN ;] LSP-CHECK:USES ;]
   LSP:E-LSP-PARAMS TTHROWSQ
   s" references-probe: gathered, then thrown" T-LABEL PROBE-DECLS @ 0 > TTRUE
   s" references-probe: removed after the throw" T-LABEL
   LSP-DEFS:PROBE LSP-DEFS:DEFS-DECL-RANGE = TTRUE ;

: TEXT-BI-A ( -- str )
   s\" : A ( -- n ) SCRIPT-ARGC ;\n: C ( -- n ) SCRIPT-ARG-START ;\n" ;
: TEXT-BI-B ( -- str )  s\" : B ( -- n ) SCRIPT-ARGC ;\n" ;
: TEXT-BI-SHADOW ( -- str )
   s\" package SH\n: SCRIPT-ARGC ( -- n ) 1 ;\n: S ( -- n ) SCRIPT-ARGC ;\n;package\n" ;
: BI-A-PATH ( -- str )  s" refs-builtin/w/a.f" FIXTURE ;
\ The image's saved byte for SCRIPT-ARGC: where its declaration's name starts
\ in the file. The fake puts the same spelling there as an ordinary use.
: BI-FAKE-AT ( -- n )
   SCRIPT-ARGV-PATH TREE-READ s" : SCRIPT-ARGC " LINE-START 2 + ;
: BI-SOURCE-FAKE$ ( -- str )
   TXT-B CLEAR
   BI-FAKE-AT 0 ?do s"  " HV+ loop
   s\" SCRIPT-ARGC drop\n" HV+
   TXT$ ;

: BI-SOURCE-SHIFT$ ( str -- str )
   {: path:str :}
   TXT-B CLEAR
   s\" \n" HV+
   path TREE$ HV+
   TXT$ ;

: BI-SOURCE-UNENDED$ ( -- str )
   TXT-B CLEAR
   SCRIPT-ARGV-PATH TREE$ HV+
   s\" \n: BAD ( -- n" HV+
   TXT$ ;

: BI-SOURCE-UNBALANCED$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\n;using\n" ;
: BI-SOURCE-RETIRED$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\nundefine SCRIPT-ARGC\n" ;
: BI-SOURCE-REPLACED$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\nundefine SCRIPT-ARGC\n: SCRIPT-ARGC ( -- n ) 2 ;\n" ;
: BI-SOURCE-TRUST-UNENDED$ ( -- str )
   s\" TRUSTED: SCRIPT-ARGC ( -- n ) 1" ;
: BI-SOURCE-USING-CRASH$ ( -- str )
   TXT-B CLEAR
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\n" HV+
   17 0 ?do s\" using SOURCE-ROOT\n" HV+ loop
   TXT$ ;
: BI-SOURCE-CAST-REJECTED$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\nCAST: LV-BAD-TAIL ( R n -- S n )\n" ;

: BI-SOURCE-REJECTED$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) drop ;\n: SCRIPT-ARG-START ( -- n ) 1 ;\n" ;
: BI-SOURCE-PARSED$ ( -- str )
   s\" : SKIP-DECL ( -- ) 8 0 do parse-name drop loop ;\nparses: SKIP-DECL 8\nSKIP-DECL : SCRIPT-ARGC ( -- n ) 1 ;\n" ;
: BI-SOURCE-UNTERM$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\ns\" unclosed\n" ;
: BI-SOURCE-DEFERRED$ ( -- str )
   s\" : MK ( -- ) create 0 , ;\nparses: MK 1\nMK THING\n: SCRIPT-ARGC ( -- n ) THING @ ;\n" ;
: BI-SOURCE-OPAQUE$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\ns\" undefine SCRIPT-ARGC\" evaluate\n" ;
: BI-SOURCE-REPLACED-DEFINER$ ( -- str )
   s\" package LSPRET\n: BEGIN-STRUCTURE ( -- ) 2 0 do parse-name drop loop ;\nBEGIN-STRUCTURE X END-STRUCTURE\n;package\n: SCRIPT-ARGC ( -- n ) 2 ;\n" ;
: BI-SOURCE-REJECTED-TRUST$ ( -- str )
   s\" : SCRIPT-ARGC ( -- n ) 1 ;\nTRUSTED: REVIEW-BAD ( -- zzz-unknown ) 1 ;\n" ;
: BI-SOURCE-REJECTED-OPAQUE$ ( -- str )
   TXT-B CLEAR
   BI-SOURCE-REJECTED-TRUST$ HV+
   s\" undefine SCRIPT-ARGC\n" HV+
   TXT$ ;
: BI-SOURCE-TRUST$ ( -- str )
   s\" TRUSTED: SCRIPT-ARGC ( -- n ) 1 ;\n" ;
: BI-SOURCE-TRUST-DOES-BAD$ ( -- str )
   s\" TRUSTED: PTR-VARIABLE ( -- ) create 0 , does> ( -- ^^a ) drop ;\n" ;
: BI-SOURCE-TRUST-DOES$ ( -- str )
   s\" TRUSTED: PTR-VARIABLE ( -- ) create 0 , does> ( -- ^^a ) ;\n" ;
: BI-SOURCE-CHECKED-DOES$ ( -- str )
   s\" : PTR-VARIABLE ( -- ) create 0 , does> ( -- ^a ) ;\n" ;

: BI-USES+ ( -- )
   s" refs-builtin/w/a.f" OPEN-URI 0 13 24 REF+
   s" refs-builtin/w/b.f" DISK-URI 0 13 24 REF+ ;

: REFS-BUILTIN-TURNS ( -- )
   s" refs-builtin" REFS-DIR s" refs-builtin/w" REFS-DIR
   s" refs-builtin/w/a.f" TEXT-BI-A REFS-FILE
   s" refs-builtin/w/b.f" TEXT-BI-B REFS-FILE
   s" refs-builtin/w/shadow.f" TEXT-BI-SHADOW REFS-FILE
   s" refs-builtin/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   BI-A-PATH TEXT-BI-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-BI-A BI-A-PATH 1 s" verified" LISTED
   s" 3" BI-A-PATH 0 16 DECL-TOO REFS-ASK
   s" 4" BI-A-PATH 0 16 DECL-NOT REFS-ASK
   s" 12" BI-A-PATH 1 16 DECL-TOO REFS-ASK
   s" textDocument/prepareRename" s" 10" BI-A-PATH 0 16 AT-ASK
   s" textDocument/rename" s" 11" BI-A-PATH 0 16
   s\" ,\"newName\":\"CROW\"" AT-ASK-WITH
   SAY
   s" 3" SYMBOLS-START
   SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " URI-LINE 2 13 REF+ BI-USES+ SYMBOLS-END
   s" 4" SYMBOLS-START BI-USES+ SYMBOLS-END
   s" 12" SYMBOLS-START
   SCRIPT-ARGV-PATH s" : SCRIPT-ARG-START " URI-LINE 2 18 REF+
   s" refs-builtin/w/a.f" OPEN-URI 1 13 29 REF+
   SYMBOLS-END
   HEAR s" 10" -32803 REJECTED
   HEAR s" 11" -32803 REJECTED
   SCRIPT-ARGV-PATH dup TREE$ 1 OPENS
   STREAM
   SCRIPT-ARGV-PATH 1 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 5" SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " PATH-LINE 3 DECL-TOO REFS-ASK
   s" 6" SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " PATH-LINE 3 DECL-NOT REFS-ASK
   SAY
   1 NAMED SCRIPT-ARGV-PATH s" engine-provided" NAMED+ NAMED-END
   s" 5" SYMBOLS-START
   SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " URI-LINE 2 13 REF+ BI-USES+ SYMBOLS-END
   1 NAMED SCRIPT-ARGV-PATH s" engine-provided" NAMED+ NAMED-END
   s" 6" SYMBOLS-START BI-USES+ SYMBOLS-END
   SCRIPT-ARGV-PATH BI-SOURCE-SHIFT$ SCRIPT-ARGV-PATH swap 2 CHANGES
   SAY
   SCRIPT-ARGV-PATH 2 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 13" BI-A-PATH 0 16 DEFINITION-ASK
   s" 14" SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " PATH-LINE 1+ 3 DECL-TOO REFS-ASK
   SAY
   s" 13" SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " URI-LINE 1+ 2 13 LOCATED
   1 NAMED SCRIPT-ARGV-PATH s" engine-provided" NAMED+ NAMED-END
   s" 14" SYMBOLS-START
   SCRIPT-ARGV-PATH s" : SCRIPT-ARGC " URI-LINE 1+ 2 13 REF+
   BI-USES+ SYMBOLS-END
   BI-SOURCE-FAKE$ SCRIPT-ARGV-PATH swap 3 CHANGES
   SAY
   SCRIPT-ARGV-PATH 3 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 7" BI-A-PATH 0 16 DECL-TOO REFS-ASK
   BI-FAKE-AT 1+ {: fake:n :}
   s" 8" SCRIPT-ARGV-PATH 0 fake DECL-TOO REFS-ASK
   s" 9" BI-A-PATH 0 16 DECL-NOT REFS-ASK
   SAY
   1 NAMED SCRIPT-ARGV-PATH s" built-in source cannot be located" NAMED+ NAMED-END
   s" 7" SYMBOLS-START BI-USES+ SYMBOLS-END
   s" 8" SYMBOLS-START SYMBOLS-END
   1 NAMED SCRIPT-ARGV-PATH s" engine-provided" NAMED+ NAMED-END
   s" 9" SYMBOLS-START BI-USES+ SYMBOLS-END
   BI-SOURCE-UNENDED$ SCRIPT-ARGV-PATH swap 4 CHANGES
   SAY
   SCRIPT-ARGV-PATH 4 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 15" BI-A-PATH 0 16 DEFINITION-ASK
   s" 16" BI-A-PATH 0 16 DECL-TOO REFS-ASK
   SAY
   s" 15" NOWHERE
   1 NAMED SCRIPT-ARGV-PATH s" built-in source cannot be located" NAMED+ NAMED-END
   s" 16" SYMBOLS-START BI-USES+ SYMBOLS-END
   BI-SOURCE-UNBALANCED$ SCRIPT-ARGV-PATH swap 5 CHANGES
   SAY
   SCRIPT-ARGV-PATH 5 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 17" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 17" NOWHERE
   BI-SOURCE-RETIRED$ SCRIPT-ARGV-PATH swap 6 CHANGES
   SAY
   SCRIPT-ARGV-PATH 6 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 18" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 18" NOWHERE
   BI-SOURCE-REPLACED$ SCRIPT-ARGV-PATH swap 7 CHANGES
   SAY
   SCRIPT-ARGV-PATH 7 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 19" BI-A-PATH 0 16 DEFINITION-ASK
   s" 20" SCRIPT-ARGV-PATH 0 3 DECL-TOO REFS-ASK
   s" 22" SCRIPT-ARGV-PATH 2 3 DECL-TOO REFS-ASK
   SAY
   s" 19" NOWHERE
   s" 20" SYMBOLS-START SYMBOLS-END
   s" 22" SYMBOLS-START SYMBOLS-END
   BI-SOURCE-TRUST-UNENDED$ SCRIPT-ARGV-PATH swap 8 CHANGES
   SAY
   SCRIPT-ARGV-PATH 8 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 21" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 21" NOWHERE
   BI-SOURCE-USING-CRASH$ SCRIPT-ARGV-PATH swap 9 CHANGES
   SAY
   SCRIPT-ARGV-PATH 9 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 23" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 23" NOWHERE
   \ A rejected cast is skipped as a rejected declaration is: the accepted one
   \ before it is located.
   BI-SOURCE-CAST-REJECTED$ SCRIPT-ARGV-PATH swap 10 CHANGES
   SAY
   SCRIPT-ARGV-PATH 10 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 24" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 24" SCRIPT-ARGV-PATH URI-OF 0 2 13 LOCATED
   BI-SOURCE-REPLACED$ SCRIPT-ARGV-PATH swap 11 CHANGES
   SAY
   SCRIPT-ARGV-PATH 11 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 25" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 25" NOWHERE
   BI-SOURCE-REJECTED$ SCRIPT-ARGV-PATH swap 12 CHANGES
   SAY
   SCRIPT-ARGV-PATH 12 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 26" BI-A-PATH 0 16 DEFINITION-ASK
   s" 27" BI-A-PATH 1 16 DEFINITION-ASK
   SAY
   s" 26" NOWHERE
   s" 27" SCRIPT-ARGV-PATH URI-OF 1 2 18 LOCATED
   BI-SOURCE-PARSED$ SCRIPT-ARGV-PATH swap 13 CHANGES
   SAY
   SCRIPT-ARGV-PATH 13 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 28" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 28" NOWHERE
   BI-SOURCE-UNTERM$ SCRIPT-ARGV-PATH swap 14 CHANGES
   SAY
   SCRIPT-ARGV-PATH 14 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 29" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 29" NOWHERE
   BI-SOURCE-DEFERRED$ SCRIPT-ARGV-PATH swap 15 CHANGES
   SAY
   SCRIPT-ARGV-PATH 15 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 30" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 30" NOWHERE
   BI-SOURCE-OPAQUE$ SCRIPT-ARGV-PATH swap 16 CHANGES
   SAY
   SCRIPT-ARGV-PATH 16 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 31" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 31" NOWHERE
   BI-SOURCE-REPLACED-DEFINER$ SCRIPT-ARGV-PATH swap 17 CHANGES
   SAY
   SCRIPT-ARGV-PATH 17 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 32" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 32" NOWHERE
   \ A rejected structural declaration must not hide a later opaque call.
   BI-SOURCE-REJECTED-OPAQUE$ SCRIPT-ARGV-PATH swap 18 CHANGES
   SAY
   SCRIPT-ARGV-PATH 18 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 33" BI-A-PATH 0 16 DEFINITION-ASK
   s" 34" SCRIPT-ARGV-PATH 0 3 DECL-TOO REFS-ASK
   SAY
   s" 33" NOWHERE
   s" 34" SYMBOLS-START SYMBOLS-END
   \ Without the call, the accepted declaration survives that same rejection.
   BI-SOURCE-REJECTED-TRUST$ SCRIPT-ARGV-PATH swap 19 CHANGES
   SAY
   SCRIPT-ARGV-PATH 19 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 35" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 35" SCRIPT-ARGV-PATH URI-OF 0 2 13 LOCATED
   BI-SOURCE-TRUST$ SCRIPT-ARGV-PATH swap 20 CHANGES
   SAY
   SCRIPT-ARGV-PATH 20 EXPECT PUBLISHES
   BI-A-PATH 1 EXPECT PUBLISHES
   s" 36" BI-A-PATH 0 16 DEFINITION-ASK
   SAY
   s" 36" SCRIPT-ARGV-PATH URI-OF 0 9 20 LOCATED ;

\ xref.f's top-level require defers its index; code-bytes.f holds only
\ declarations.
: TEXT-BI-OTHER ( -- str )
   s\" : X ( ^n -- n ) XREF-START ;\n: Y ( n n -- bool ) CODE-BYTES:IN-CODE? ;\n: Z ( -- ) WORDS ;\n" ;
: BI-OTHER-PATH ( -- str )  s" refs-builtin-other/w/a.f" FIXTURE ;

: REFS-BUILTIN-OTHER-TURNS ( -- )
   s" refs-builtin-other" REFS-DIR s" refs-builtin-other/w" REFS-DIR
   s" refs-builtin-other/w/a.f" TEXT-BI-OTHER REFS-FILE
   s" refs-builtin-other/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   BI-OTHER-PATH TEXT-BI-OTHER 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-BI-OTHER BI-OTHER-PATH 1 s" verified" LISTED
   s" 3" BI-OTHER-PATH 0 22 DECL-TOO REFS-ASK
   s" 4" BI-OTHER-PATH 1 32 DECL-TOO REFS-ASK
   s" 5" BI-OTHER-PATH 2 15 DEFINITION-ASK
   SAY
   1 NAMED s" src/habu/xref.f" IN-TREE s" built-in source cannot be located" NAMED+ NAMED-END
   s" 3" SYMBOLS-START
   BI-OTHER-PATH URI-OF 0 19 29 REF+
   SYMBOLS-END
   s" 4" SYMBOLS-START
   s" src/habu/code-bytes.f" IN-TREE
   s" : IN-CODE? " URI-LINE 2 10 REF+
   BI-OTHER-PATH URI-OF 1 20 39 REF+
   SYMBOLS-END
   s" 5" NOWHERE
   s" src/habu/code-bytes.f" IN-TREE dup TREE$ 1 OPENS
   STREAM
   s" src/habu/code-bytes.f" IN-TREE 1 EXPECT PUBLISHES
   BI-OTHER-PATH 1 EXPECT PUBLISHES
   s" src/habu/code-bytes.f" IN-TREE BI-SOURCE-SHIFT$
   s" src/habu/code-bytes.f" IN-TREE swap 2 CHANGES
   SAY
   s" src/habu/code-bytes.f" IN-TREE 2 EXPECT PUBLISHES
   BI-OTHER-PATH 1 EXPECT PUBLISHES
   s" 6" BI-OTHER-PATH 1 32 DEFINITION-ASK
   s" 7" s" src/habu/code-bytes.f" IN-TREE
   s" : IN-CODE? " PATH-LINE 1+ 3 DECL-TOO REFS-ASK
   SAY
   s" 6" s" src/habu/code-bytes.f" IN-TREE
   s" : IN-CODE? " URI-LINE 1+ 2 10 LOCATED
   1 NAMED s" src/habu/code-bytes.f" IN-TREE s" engine-provided" NAMED+ NAMED-END
   s" 7" SYMBOLS-START
   s" src/habu/code-bytes.f" IN-TREE
   s" : IN-CODE? " URI-LINE 1+ 2 10 REF+
   BI-OTHER-PATH URI-OF 1 20 39 REF+
   SYMBOLS-END
   \ Trusted bodies are skipped, so neither clause's acceptance is known.
   \ A declaration cursor must not select the image's PTR-VARIABLE from them.
   AIO-PTR-PATH BI-SOURCE-TRUST-DOES-BAD$ 1 OPENS
   SAY
   AIO-PTR-PATH 1 EXPECT PUBLISHES
   s" 8" AIO-PTR-PATH 0 11 DECL-TOO REFS-ASK
   SAY
   s" 8" SYMBOLS-START SYMBOLS-END
   BI-SOURCE-TRUST-DOES$ AIO-PTR-PATH swap 2 CHANGES
   SAY
   AIO-PTR-PATH 2 EXPECT PUBLISHES
   s" 9" AIO-PTR-PATH 0 11 DECL-TOO REFS-ASK
   SAY
   s" 9" SYMBOLS-START SYMBOLS-END
   BI-SOURCE-CHECKED-DOES$ AIO-PTR-PATH swap 3 CHANGES
   SAY
   AIO-PTR-PATH 3 EXPECT PUBLISHES
   s" 10" AIO-PTR-PATH 0 3 DECL-TOO REFS-ASK
   SAY
   2 NAMED AIO-PTR-PATH s" engine-provided" NAMED+
   s" src/habu/code-bytes.f" IN-TREE s" engine-provided" NAMED+ NAMED-END
   s" 10" SYMBOLS-START
   AIO-PTR-PATH URI-OF 0 2 14 REF+
   SYMBOLS-END ;

\ Requests asked in the turn of a change whose check did not complete: no
\ check is of the document's text, so none is answered from one, while
\ workspace symbols still list the definitions of the last check that
\ completed. Each request about the document finds that check's inputs stale
\ and checks it again (CHECK-WAITING), so each of the five ends without a
\ verdict and says so.
\ The five requests about the document share the check the first one starts; once
\ another document opens, a sixth starts the next.
: INCOMPLETE-ASKS-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-C 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-DEF-C DEF-A-PATH 1 s" verified" LISTED
   DEF-A-PATH TEXT-DEF-C-SWAPPED 2 CHANGES
   s" 3" DEF-A-PATH 2 19 DEFINITION-ASK
   s" 4" s\" {\"query\":\"def-\"}" SYMBOLS-ASK
   s" 5" DEF-A-PATH OUTLINE-ASK
   s" 6" DEF-A-PATH 2 19 HIGHLIGHT-ASK
   s" 7" DEF-A-PATH TOKENS-ASK
   s" 8" DEF-A-PATH 2 19 DECL-NOT REFS-ASK
   INCOMPLETE-ON
   SAY
   TEXT-DEF-C-SWAPPED DEF-A-PATH CHECKS
   DEF-A-PATH s" not checked: signal 9" SAID
   DEF-A-PATH 2 EXPECT DEF-A-PATH s" not checked: signal 9" NOTICE+ PUBLISHES
   s" 3" NOWHERE
   s" 4" SYMBOLS-START
   s" DEF-ONE" 12 DEF-A-PATH URI-OF 0 2 9 s" " SYMBOL+
   s" DEF-TWO" 12 DEF-A-PATH URI-OF 1 2 9 s" " SYMBOL+
   s" DEF-SUM" 12 DEF-A-PATH URI-OF 2 2 9 s" " SYMBOL+
   SYMBOLS-END
   s" 5" SYMBOLS-START SYMBOLS-END
   HEAR s" 6" NULL-RESULT
   s" 7" TOKENS-START TOKENS-END
   s" 8" NOWHERE
   LOGGED
   INCOMPLETE-OFF
   B-PATH TEXT-INC 1 OPENS
   s" 9" DEF-A-PATH 2 19 DEFINITION-ASK
   SAY
   TEXT-DEF-C-SWAPPED DEF-A-PATH 2 s" verified" LISTED
   s" 9" DEF-A-PATH URI-OF 1 2 9 LOCATED
   TEXT-INC B-PATH 1 s" verified" LISTED ;

: TEST-REFERENCES ( -- )
   s" references" [: REFS-TURNS ;] TALK
   s" references-not-open" [: REFS-NOT-OPEN-TURNS ;] TALK
   s" references-identity" [: REFS-ID-TURNS ;] TALK
   s" deftype-requests" [: DEFTYPE-ASKS-TURNS ;] TALK
   s" references-lifetimes" [: REFS-LIFE-TURNS ;] TALK
   s" references-open-alias" [: REFS-ALIAS-TURNS ;] TALK
   s" incomplete-requests" [: INCOMPLETE-ASKS-TURNS ;] TALK
   s" references-named" [: REFS-NAMED-TURNS ;] TALK ;


\ ---- rename ------------------------------------------------------------------

: PREPARE-ASK ( str str n n -- )
   {: id:str p:str l:n c:n :}
   s" textDocument/prepareRename" id p l c AT-ASK ;

: RANGED ( str n n n -- )
   {: id:str l:n c1:n c2:n :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"result\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+ s" }}}" MSG+
   HEAR
   MSG$ HEARD ;

: RN-PREP-PATH ( -- str )  s" rn-prep.f" FIXTURE ;
: TEXT-RN-PREP ( -- str )
   s\" package RNP\npublic\n: ROOK ( -- n ) 1 ;\n: TWO ( -- n ) ROOK ROOK  + ;\n;package\n: Q:Y ( -- n ) RNP:ROOK ;\n: RU ( -- n ) Q:Y 1 + ;\n" ;

: RENAME-PREPARE-TURNS ( -- )
   SESSION-INITIALIZE
   RN-PREP-PATH TEXT-RN-PREP 1 OPENS
   SAY
   SESSION-CAPABILITIES
   RN-PREP-PATH 1 CLEAN
   HOVER-CVT-PATH TEXT-HOVER-CVT 1 OPENS
   SAY
   HOVER-CVT-PATH 1 CLEAN
   HU-PATH TEXT-HU 1 OPENS
   SAY
   TEXT-HU HU-PATH CHECKS
   HU-PATH s" rejected" COMPLETED
   HU-PATH 1 EXPECT 1 16 1 22 1 s" E-MISMATCH" DIAG+ PUBLISHES
   s" 3" RN-PREP-PATH 3 15 PREPARE-ASK
   s" 4" RN-PREP-PATH 3 18 PREPARE-ASK
   s" 5" RN-PREP-PATH 5 2 PREPARE-ASK
   s" 6" RN-PREP-PATH 5 15 PREPARE-ASK
   s" 7" RN-PREP-PATH 3 14 PREPARE-ASK
   s" 8" HOVER-CVT-PATH 4 20 PREPARE-ASK
   s" 9" HU-PATH 1 16 PREPARE-ASK
   s" 10" REF-A-PATH 1 15 PREPARE-ASK
   s" 11" RN-PREP-PATH 3 19 PREPARE-ASK
   s" 12" RN-PREP-PATH 3 24 PREPARE-ASK
   s" 13" RN-PREP-PATH 3 25 PREPARE-ASK
   s" 14" RN-PREP-PATH 2 6 PREPARE-ASK
   s" 15" RN-PREP-PATH 2 7 PREPARE-ASK
   SAY
   s" 3" 3 15 19 RANGED
   s" 4" 3 15 19 RANGED
   s" 5" 5 4 5 RANGED
   s" 6" 5 19 23 RANGED
   HEAR s" 7" NULL-RESULT
   s" 8" HOVER-CVT-PATH FAILED
   s" 9" s" hu.f" CANON FAILED
   HEAR s" 10" -32602 REJECTED
   s" 11" 3 15 19 RANGED
   s" 12" 3 20 24 RANGED
   HEAR s" 13" NULL-RESULT
   s" 14" 2 2 6 RANGED
   HEAR s" 15" NULL-RESULT ;

: RENAME-ASK ( str str n n str -- )
   {: id:str p:str l:n c:n x:str :}
   s" textDocument/rename" id p l c x AT-ASK-WITH ;

: CROW ( -- str )  s\" ,\"newName\":\"CROW\"" ;

: SUMTYPE-RENAME-TURNS ( -- )
   SESSION-INITIALIZE
   CHOICE-PATH CHOICE-TEXT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   CHOICE-TEXT CHOICE-PATH 1 s" verified" LISTED
   s" 3" CHOICE-PATH 1 11 PREPARE-ASK
   s" 4" CHOICE-PATH 4 29 PREPARE-ASK
   s" 5" CHOICE-PATH 4 29 CROW RENAME-ASK
   SAY
   HEAR s" 3" -32803 REJECTED
   HEAR s" 4" -32803 REJECTED
   HEAR s" 5" -32803 REJECTED ;

: EDITS-START ( str -- )
   {: id:str :}
   MSG-CLEAR
   s\" {\"jsonrpc\":\"2.0\",\"id\":" MSG+ id MSG+
   s\" ,\"result\":{\"changes\":{" MSG+ ;

: EDITS-IN ( str -- )
   {: u:str :}
   MSG$ s" {" STR:ENDS-WITH? 0= if s" ]," MSG+ then
   s\" \"" MSG+ u MSG+ s\" \":[" MSG+ ;

: EDIT-AS+ ( n n n str -- )
   {: l:n c1:n c2:n t:str :}
   MSG$ s" [" STR:ENDS-WITH? 0= if s" ," MSG+ then
   s\" {\"range\":{\"start\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c1 INT$ MSG+
   s\" },\"end\":{\"line\":" MSG+ l INT$ MSG+
   s\" ,\"character\":" MSG+ c2 INT$ MSG+
   s\" }},\"newText\":\"" MSG+ t MSG+ s\" \"}" MSG+ ;
: EDIT+ ( n n n -- )  s" CROW" EDIT-AS+ ;

: EDITS-END ( -- )
   s" ]}}}" MSG+
   HEAR
   MSG$ HEARD ;

: VARIANT-DEFINER-RENAME-TURNS ( -- )
   SESSION-INITIALIZE
   VARIANT-DEF-PATH VARIANT-DEF-TEXT 1 OPENS
   SAY
   SESSION-CAPABILITIES
   VARIANT-DEF-TEXT VARIANT-DEF-PATH 1 s" verified" LISTED
   s" 3" VARIANT-DEF-PATH 1 11 PREPARE-ASK
   s" 4" VARIANT-DEF-PATH 2 22 CROW RENAME-ASK
   SAY
   s" 3" 1 10 15 RANGED
   s" 4" EDITS-START VARIANT-DEF-PATH URI-OF EDITS-IN
   1 10 15 EDIT+  2 22 27 EDIT+
   EDITS-END ;

: ROOK-EDITS ( str -- )
   EDITS-START RN-PREP-PATH URI-OF EDITS-IN
   2 2 6 EDIT+  3 15 19 EDIT+  3 20 24 EDIT+  5 19 23 EDIT+
   EDITS-END ;

\ The malformed names are asked with the document's opening: each is answered
\ before its check publishes.
: RENAME-TURNS ( -- )
   SESSION-INITIALIZE
   RN-PREP-PATH TEXT-RN-PREP 1 OPENS
   s" 3" RN-PREP-PATH 3 15 s" " RENAME-ASK
   s" 4" RN-PREP-PATH 3 15 s\" ,\"newName\":5" RENAME-ASK
   s" 5" RN-PREP-PATH 3 15 s\" ,\"newName\":\"\"" RENAME-ASK
   s" 6" RN-PREP-PATH 3 15 s\" ,\"newName\":\"RO OK\"" RENAME-ASK
   s" 7" RN-PREP-PATH 3 15 s\" ,\"newName\":\"RO\\tOK\"" RENAME-ASK
   s" 8" RN-PREP-PATH 3 15 s\" ,\"newName\":\"RNP:ROOT\"" RENAME-ASK
   s" 9" RN-PREP-PATH 3 15 s\" ,\"newName\":\"RO\\\"OK\"" RENAME-ASK
   s" 10" RN-PREP-PATH 3 15 s\" ,\"newName\":\"RO\\\\OK\"" RENAME-ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32602 REJECTED
   HEAR s" 4" -32602 REJECTED
   HEAR s" 5" -32803 REJECTED
   HEAR s" 6" -32803 REJECTED
   HEAR s" 7" -32803 REJECTED
   HEAR s" 8" -32803 REJECTED
   HEAR s" 9" -32803 REJECTED
   HEAR s" 10" -32803 REJECTED
   RN-PREP-PATH 1 CLEAN
   s" 11" RN-PREP-PATH 3 15 CROW RENAME-ASK
   s" 12" RN-PREP-PATH 3 18 CROW RENAME-ASK
   s" 13" RN-PREP-PATH 5 15 CROW RENAME-ASK
   s" 14" RN-PREP-PATH 5 2 CROW RENAME-ASK
   s" 15" RN-PREP-PATH 3 14 CROW RENAME-ASK
   s" 16" RN-PREP-PATH 3 19 CROW RENAME-ASK
   s" 17" RN-PREP-PATH 2 6 CROW RENAME-ASK
   s" 18" RN-PREP-PATH 3 25 CROW RENAME-ASK
   SAY
   s" 11" ROOK-EDITS
   s" 12" ROOK-EDITS
   s" 13" ROOK-EDITS
   s" 14" EDITS-START RN-PREP-PATH URI-OF EDITS-IN 5 4 5 EDIT+  6 16 17 EDIT+ EDITS-END
   HEAR s" 15" NULL-RESULT
   s" 16" ROOK-EDITS
   s" 17" ROOK-EDITS
   HEAR s" 18" NULL-RESULT ;

: RENAME-WS-TURNS ( -- )
   s" rn-ws" REFS-DIR s" rn-ws/w" REFS-DIR
   s" rn-ws/w/f.f" TEXT-RF REFS-FILE
   s" rn-ws/w/d.f" TEXT-RD REFS-FILE
   s" rn-ws/w/s.f" TEXT-RS REFS-FILE
   s" rn-ws/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-ws/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" rn-ws/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-ws/w/d.f" FIXTURE 1 14 CROW RENAME-ASK
   SAY
   s" 3" EDITS-START
   s" rn-ws/w/f.f" DISK-URI EDITS-IN 0 2 6 EDIT+
   s" rn-ws/w/d.f" OPEN-URI EDITS-IN 1 14 18 EDIT+
   s" rn-ws/w/s.f" DISK-URI EDITS-IN 1 14 18 EDIT+
   EDITS-END ;

: RENAME-LD-TURNS ( -- )
   s" rn-ld" REFS-DIR s" rn-ld/w" REFS-DIR
   s" rn-ld/w/f.f" TEXT-RF REFS-FILE
   s" rn-ld/w/d.f" TEXT-RD REFS-FILE
   s" rn-ld/w/ld.f" s\" 0 SCRIPT-ARGV$ included\n" REFS-FILE
   s" rn-ld/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-ld/w/d.f" FIXTURE TEXT-RD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RD s" rn-ld/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-ld/w/d.f" FIXTURE 1 14 CROW RENAME-ASK
   SAY
   s" 3" 1 NOT-APPLIED s" rn-ld/w/ld.f" CANON s" E-DISC-DYNAMIC" NAMED+ NAMED-END ;

: RENAME-UNV-TURNS ( -- )
   s" rn-unv" REFS-DIR s" rn-unv/w" REFS-DIR
   s" rn-unv/w/f.f" TEXT-RF REFS-FILE
   s" rn-unv/w/s.f" TEXT-RS-PN REFS-FILE
   s" rn-unv/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-unv/w/s.f" FIXTURE TEXT-RS-PN 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RS-PN s" rn-unv/w/s.f" FIXTURE CHECKS
   s" rn-unv/w/s.f" FIXTURE s" deferred" COMPLETED
   s" rn-unv/w/s.f" FIXTURE 1 EXPECT 3 0 3 2 2 s" E-CHECK-STOPPED" DIAG+ PUBLISHES
   s" 3" s" rn-unv/w/s.f" FIXTURE 1 14 PREPARE-ASK
   s" 4" s" rn-unv/w/s.f" FIXTURE 1 14 CROW RENAME-ASK
   SAY
   s" 3" s" rn-unv/w/s.f" CANON FAILED
   s" 4" s" rn-unv/w/s.f" CANON FAILED ;

\ rn-out/h.f loads lib/g.f from e.f's root, the folder.
: TEXT-RVF ( -- str )  s\" : ROOK ( -- n ) 1 ;\n: FU ( -- n ) ROOK ;\n" ;
: TEXT-RVD ( -- str )  s\" require ../f.f\n: DU ( -- n ) ROOK ;\n" ;

: RENAME-OUT-TURNS ( -- )
   s" rn-out" REFS-DIR s" rn-out/w" REFS-DIR s" rn-out/w/lib" REFS-DIR
   s" rn-out/f.f" TEXT-RVF REFS-FILE
   s" rn-out/w/d.f" TEXT-RVD REFS-FILE
   s" rn-out/w/lib/g.f" TEXT-RVG REFS-FILE
   s" rn-out/h.f" TEXT-RVH REFS-FILE
   s" rn-out/w/e.f" TEXT-RVE REFS-FILE
   s" rn-out/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-out/w/d.f" FIXTURE TEXT-RVD 1 OPENS
   s" rn-out/w/e.f" FIXTURE TEXT-RVE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   2 PUBLISH-BATCH
   TEXT-RVD s" rn-out/w/d.f" FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-RVE s" rn-out/w/e.f" FIXTURE 1 s" verified" BATCH-LISTED
   s" 3" s" rn-out/w/d.f" FIXTURE 1 14 CROW RENAME-ASK
   s" 4" s" rn-out/w/e.f" FIXTURE 2 14 CROW RENAME-ASK
   SAY
   s" 3" EDITS-START
   s" rn-out/f.f" DISK-URI EDITS-IN 0 2 6 EDIT+ 1 14 18 EDIT+
   s" rn-out/w/d.f" OPEN-URI EDITS-IN 1 14 18 EDIT+
   EDITS-END
   s" 4" EDITS-START
   s" rn-out/w/lib/g.f" DISK-URI EDITS-IN 0 2 7 EDIT+
   s" rn-out/h.f" DISK-URI EDITS-IN 1 14 19 EDIT+
   s" rn-out/w/e.f" OPEN-URI EDITS-IN 2 14 19 EDIT+
   EDITS-END ;

: RENAME-RCH-TURNS ( -- )
   s" rn-rch" REFS-DIR s" rn-rch/w" REFS-DIR s" rn-rch/w/q" REFS-DIR
   s" rn-rch/w/s" REFS-DIR s" rn-rch/w/lib" REFS-DIR
   s" rn-rch/w/f.f" TEXT-RF REFS-FILE
   s" rn-rch/w/q/b.f" TEXT-RXB REFS-FILE
   s" rn-rch/w/s/x.f" TEXT-RXX REFS-FILE
   s" rn-rch/w/q/y.f" TEXT-RXY REFS-FILE
   s" rn-rch/w/lib/g.f" TEXT-RVG REFS-FILE
   s" rn-rch/h.f" TEXT-RVH REFS-FILE
   s" rn-rch/w/e.f" TEXT-RVE REFS-FILE
   s" rn-rch/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-rch/w/q/b.f" FIXTURE TEXT-RXB 1 OPENS
   s" rn-rch/w/e.f" FIXTURE TEXT-RVE 1 OPENS
   s" rn-rch/h.f" FIXTURE TEXT-RVH 1 OPENS
   SAY
   SESSION-CAPABILITIES
   3 PUBLISH-BATCH
   TEXT-RXB s" rn-rch/w/q/b.f" FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-RVE s" rn-rch/w/e.f" FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-RVH s" rn-rch/h.f" FIXTURE CHECKS
   s" rn-rch/h.f" FIXTURE s" rejected" COMPLETED
   s" rn-rch/h.f" FIXTURE 1 EXPECT 0 8 0 15 1 s" E-MISSING-SOURCE" DIAG+ PUBLISHES-ANY
   s" 3" s" rn-rch/w/q/b.f" FIXTURE 2 14 CROW RENAME-ASK
   s" 4" s" rn-rch/w/e.f" FIXTURE 2 14 CROW RENAME-ASK
   SAY
   s" 3" EDITS-START
   s" rn-rch/w/f.f" DISK-URI EDITS-IN 0 2 6 EDIT+
   s" rn-rch/w/q/b.f" OPEN-URI EDITS-IN 2 14 18 EDIT+
   s" rn-rch/w/s/x.f" DISK-URI EDITS-IN 1 14 18 EDIT+
   EDITS-END
   s" 4" EDITS-START
   s" rn-rch/w/lib/g.f" DISK-URI EDITS-IN 0 2 7 EDIT+
   s" rn-rch/h.f" OPEN-URI EDITS-IN 1 14 19 EDIT+
   s" rn-rch/w/e.f" OPEN-URI EDITS-IN 2 14 19 EDIT+
   EDITS-END ;

: RENAME-FRG-TURNS ( -- )
   s" rn-frg" REFS-DIR s" rn-frg/w" REFS-DIR
   s" rn-frg/w/d.f" TEXT-RFD REFS-FILE
   s" rn-frg/z.f" TEXT-RFZ REFS-FILE
   s" rn-frg/w/y.f" TEXT-RFY REFS-FILE
   s" rn-frg/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-frg/w/d.f" FIXTURE TEXT-RFD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RFD s" rn-frg/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-frg/w/d.f" FIXTURE 0 2 CROW RENAME-ASK
   SAY
   s" 3" EDITS-START
   s" rn-frg/w/d.f" OPEN-URI EDITS-IN 0 2 6 EDIT+ 3 14 18 EDIT+
   s" rn-frg/w/y.f" DISK-URI EDITS-IN 0 14 18 EDIT+
   s" rn-frg/z.f" DISK-URI EDITS-IN 0 14 18 EDIT+
   EDITS-END ;

: RENAME-CNF-TURNS ( -- )
   s" rn-cnf" REFS-DIR s" rn-cnf/w" REFS-DIR
   s" rn-cnf/w/d.f" TEXT-RCD REFS-FILE
   s" rn-cnf/w/e.f" TEXT-RCE REFS-FILE
   s" rn-cnf/w/z.f" TEXT-RFZ REFS-FILE
   s" rn-cnf/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-cnf/w/d.f" FIXTURE TEXT-RCD 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RCD s" rn-cnf/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-cnf/w/d.f" FIXTURE 0 2 CROW RENAME-ASK
   SAY
   s" 3" 1 NOT-APPLIED s" rn-cnf/w/z.f" 1 s" rn-cnf/w/e.f" ELSEWHERE+ NAMED-END
   s" rn-cnf/w/e.f" TEXT-RCE-BAD REFS-FILE
   s" 4" s" rn-cnf/w/d.f" FIXTURE 0 2 CROW RENAME-ASK
   SAY
   s" 4" 2 NOT-APPLIED
   s" rn-cnf/w/z.f" 1 s" rn-cnf/w/e.f" ELSEWHERE+
   s" rn-cnf/w/e.f" CANON s" rejected" NAMED+ NAMED-END ;

: RENAME-ENG-TURNS ( -- )
   s" rn-eng" REFS-DIR s" rn-eng/w" REFS-DIR
   s" rn-eng/w/d.f" TEXT-ENG-D REFS-FILE
   s" rn-eng/w/z.f" TEXT-ENG-Z REFS-FILE
   s" rn-eng/w/e.f" TEXT-ENG-E REFS-FILE
   s" rn-eng/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-eng/w/d.f" FIXTURE TEXT-ENG-D 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-ENG-D s" rn-eng/w/d.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-eng/w/d.f" FIXTURE 1 2 CROW RENAME-ASK
   s" 4" s" rn-eng/w/d.f" FIXTURE 2 2 CROW RENAME-ASK
   SAY
   s" 3" 1 NOT-APPLIED s" rn-eng/w/z.f" 1 s" rn-eng/w/z.f" ELSEWHERE+
   CONFLICT-FIRST? s" primitive rename rejects edits" HOLDS
   s" 4" 1 NOT-APPLIED s" rn-eng/w/z.f" 2 s" rn-eng/w/z.f" ELSEWHERE+
   CONFLICT-FIRST? s" image rename rejects edits" HOLDS ;

: RENAME-PKG-TURNS ( -- )
   s" rn-pkg" REFS-DIR s" rn-pkg/w" REFS-DIR
   s" rn-pkg/w/f.f" TEXT-RF REFS-FILE
   s" rn-pkg/w/q.f" TEXT-RPKG REFS-FILE
   s" rn-pkg/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-pkg/w/f.f" FIXTURE TEXT-RF 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RF s" rn-pkg/w/f.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-pkg/w/f.f" FIXTURE 0 2 CROW RENAME-ASK
   SAY
   s" 3" 1 NOT-APPLIED s" rn-pkg/w/q.f" CANON
   s" declares another word at the declaration's token" NAMED+ NAMED-END
   s" rn-pkg/w/q.f" FIXTURE TEXT-RPKG 1 OPENS
   s" 4" s" rn-pkg/w/f.f" FIXTURE 0 2 CROW RENAME-ASK
   SAY
   s" 4" 1 NOT-APPLIED s" rn-pkg/w/q.f" CANON
   s" declares another word at the declaration's token" NAMED+ NAMED-END
   s" rn-pkg/w/q.f" FIXTURE 1 CLEAN ;

: RENAME-VIS-TURNS ( -- )
   s" rn-vis" REFS-DIR s" rn-vis/w" REFS-DIR
   s" rn-vis/w/f.f" TEXT-RF REFS-FILE
   s" rn-vis/w/q2.f" TEXT-RVIS REFS-FILE
   s" rn-vis/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-vis/w/f.f" FIXTURE TEXT-RF 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RF s" rn-vis/w/f.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-vis/w/f.f" FIXTURE 0 2 CROW RENAME-ASK
   SAY
   s" 3" 1 NOT-APPLIED s" rn-vis/w/q2.f" CANON
   s" declares another word at the declaration's token" NAMED+ NAMED-END ;

: TEXT-RX ( -- str )  s\" require f.f\npackage RX\npublic\nEXPORT ROOK\n;package\n" ;
: TEXT-RU ( -- str )  s\" require x.f\n: UU ( -- n ) RX:ROOK ;\n" ;

\ Once x.f is opened and checked, the EXPORT's operand asked there: -32803
\ naming x.f, then u.f's list, from its check over the open x.f, a turn after
\ the answer.
: RENAME-EXP-TURNS ( -- )
   s" rn-exp" REFS-DIR s" rn-exp/w" REFS-DIR
   s" rn-exp/w/f.f" TEXT-RF REFS-FILE
   s" rn-exp/w/x.f" TEXT-RX REFS-FILE
   s" rn-exp/w/u.f" TEXT-RU REFS-FILE
   s" rn-exp/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-exp/w/f.f" FIXTURE TEXT-RF 1 OPENS
   s" rn-exp/w/u.f" FIXTURE TEXT-RU 1 OPENS
   SAY
   SESSION-CAPABILITIES
   2 PUBLISH-BATCH
   TEXT-RF s" rn-exp/w/f.f" FIXTURE 1 s" verified" BATCH-LISTED
   TEXT-RU s" rn-exp/w/u.f" FIXTURE 1 s" verified" BATCH-LISTED
   s" 3" s" rn-exp/w/f.f" FIXTURE 0 2 CROW RENAME-ASK
   s" 4" s" rn-exp/w/u.f" FIXTURE 1 14 CROW RENAME-ASK
   s" 5" s" rn-exp/w/u.f" FIXTURE 1 14 PREPARE-ASK
   SAY
   s" 3" s" rn-exp/w/x.f" CANON FAILED
   s" 4" s" rn-exp/w/x.f" CANON FAILED
   s" 5" s" rn-exp/w/x.f" CANON FAILED
   s" rn-exp/w/x.f" FIXTURE TEXT-RX 1 OPENS
   s" 6" s" rn-exp/w/x.f" FIXTURE 3 7 CROW RENAME-ASK
   SAY
   s" rn-exp/w/x.f" FIXTURE 1 CLEAN
   s" 6" s" rn-exp/w/x.f" CANON FAILED
   s" rn-exp/w/u.f" FIXTURE 1 CLEAN ;

: RNN-PATH ( -- str )  s" rn-named.f" FIXTURE ;
: TEXT-RNN ( -- str )
   TXT-B CLEAR
   s\" : ROOK ( -- n ) 1 ;\n: LOOK ( str -- ) drop ;\nnames: LOOK\n" HV+
   s\" : SEEK ( -- ) s\" ROOK\" LOOK ;\n: TWO ( -- n ) ROOK 1 + ;\ns\" ROOK\" LOOK\n" HV+
   s\" package RNN\npublic\n: ROOK ( -- n ) 2 ;\n;package\n" HV+
   s\" : SEEK2 ( -- ) s\" RNN:ROOK\" LOOK ;\ns\" RNN:ROOK\" LOOK\n" HV+
   TXT$ ;

\ rn-named.f's global ROOK edited to this text where it is declared and used
\ and between each literal's quotes, in the answer to the request with this
\ id's JSON text.
: RNN-EDITS ( str str -- )
   {: id:str t:str :}
   id EDITS-START RNN-PATH URI-OF EDITS-IN
   0 2 6 t EDIT-AS+  3 17 21 t EDIT-AS+  4 15 19 t EDIT-AS+  5 3 7 t EDIT-AS+
   EDITS-END ;

: RENAME-NAMED-TURNS ( -- )
   SESSION-INITIALIZE
   RNN-PATH TEXT-RNN 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RNN RNN-PATH 1 s" verified" LISTED
   s" 3" RNN-PATH 0 2 CROW RENAME-ASK
   s" 4" RNN-PATH 3 18 CROW RENAME-ASK
   s" 5" RNN-PATH 8 2 CROW RENAME-ASK
   s" 6" RNN-PATH 0 2 s\" ,\"newName\":\"CROW:\"" RENAME-ASK
   s" 7" RNN-PATH 0 2 s\" ,\"newName\":\":CROW\"" RENAME-ASK
   s" 8" RNN-PATH 8 2 s\" ,\"newName\":\"CROW:\"" RENAME-ASK
   SAY
   s" 3" s" CROW" RNN-EDITS
   s" 4" s" CROW" RNN-EDITS
   s" 5" EDITS-START RNN-PATH URI-OF EDITS-IN
   8 2 6 EDIT+  10 22 26 EDIT+  11 7 11 EDIT+
   EDITS-END
   s" 6" s" CROW:" RNN-EDITS
   s" 7" s" :CROW" RNN-EDITS
   HEAR s" 8" -32803 REJECTED ;

: TEXT-RF-DOWN ( -- str )  s\" \\ one\n\\ two\n: ROOK ( -- n ) 1 ;\n" ;
: RENAME-OPEN-TURNS ( -- )
   s" rn-uns" REFS-DIR s" rn-uns/w" REFS-DIR
   s" rn-uns/w/f.f" TEXT-RF REFS-FILE
   s" rn-uns/w/s.f" TEXT-RS REFS-FILE
   s" rn-uns/w" ROOT-URI+ PAR$ INITIALIZE-WITH
   s" rn-uns/w/f.f" FIXTURE TEXT-RF-DOWN 1 OPENS
   s" rn-uns/w/s.f" FIXTURE TEXT-RS 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-RF-DOWN s" rn-uns/w/f.f" FIXTURE 1 s" verified" LISTED
   TEXT-RS s" rn-uns/w/s.f" FIXTURE 1 s" verified" LISTED
   s" 3" s" rn-uns/w/s.f" FIXTURE 1 14 CROW RENAME-ASK
   SAY
   s" 3" EDITS-START
   s" rn-uns/w/f.f" OPEN-URI EDITS-IN 2 2 6 EDIT+
   s" rn-uns/w/s.f" OPEN-URI EDITS-IN 1 14 18 EDIT+
   EDITS-END ;

: TEST-RENAMES ( -- )
   s" rename-prepare" [: RENAME-PREPARE-TURNS ;] TALK
   s" rename-sumtype" [: SUMTYPE-RENAME-TURNS ;] TALK
   s" rename-variant-definer" [: VARIANT-DEFINER-RENAME-TURNS ;] TALK
   s" rename" [: RENAME-TURNS ;] TALK
   s" rename-named" [: RENAME-NAMED-TURNS ;] TALK ;


\ ---- cancellation ------------------------------------------------------------

: CANCELS ( str -- )
   {: id:str :}
   PAR-B CLEAR
   s\" {\"id\":" PAR+ id PAR+ s" }" PAR+
   s" $/cancelRequest" PAR$ TELL ;

: CANCEL-CMP-TURNS ( -- )
   CMP-DEP-PATH TEXT-CMP-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   CMP-A-PATH TEXT-CMP-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-CMP-A CMP-A-PATH 1 s" verified" LISTED
   s" 3" CMP-A-PATH 3 24 COMPLETION-ASK
   s" 4" CMP-A-PATH 3 45 COMPLETION-ASK
   s" 3" CANCELS
   SAY
   HEAR s" 3" -32800 REJECTED
   s" 4" ITEMS-START
   s" swap" s" " ITEM+
   ITEMS-END ;

: CANCEL-HOVER-TURNS ( -- )
   SESSION-INITIALIZE
   HOVER-A-PATH TEXT-HOVER-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   HOVER-A-PATH 1 CLEAN
   s\" \"h\\/3\"" HOVER-A-PATH 4 18 HOVER-ASK
   s\" \"h/3\"" CANCELS
   SAY
   HEAR s\" \"h\\/3\"" -32800 REJECTED ;

: MODIFIED-TURNS ( -- )
   CMP-DEP-PATH TEXT-CMP-DEP FS:WRITE-ALL
   SESSION-INITIALIZE
   CMP-A-PATH TEXT-CMP-A 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-CMP-A CMP-A-PATH 1 s" verified" LISTED
   s" 3" CMP-A-PATH 3 24 COMPLETION-ASK
   CMP-A-PATH TEXT-CMP-A-NEW 2 CHANGES
   SAY
   HEAR s" 3" -32801 REJECTED
   TEXT-CMP-A-NEW CMP-A-PATH 2 s" verified" LISTED ;

: STRAY-TURNS ( -- )
   SESSION-INITIALIZE
   s" 3" s" habu/unknown" ASK
   SAY
   SESSION-CAPABILITIES
   HEAR s" 3" -32601 REJECTED
   s" 4" s" habu/unknown" ASK
   s" 3" CANCELS
   s" 9" CANCELS
   s\" \"4\"" CANCELS
   s\" {\"jsonrpc\":\"1.0\",\"id\":6,\"method\":\"habu/unknown\"}" FRAMED
   s" 6" CANCELS
   s" 5" s" habu/unknown" ASK
   s" 5" CANCELS
   SAY
   HEAR s" 4" -32601 REJECTED
   HEAR s" 6" -32600 REJECTED
   HEAR s" 5" -32800 REJECTED ;

\ A request, shutdown, a cancel of the request, a request after shutdown and
\ a cancel of it, and exit, read together: the held request is answered
\ before shutdown, -32800, its cancel counting though read past shutdown;
\ shutdown is answered null, the request after it -32600, since a server shut
\ down takes no cancel, and exit after shutdown exits 0.
: TEST-CANCEL-SHUTDOWN ( -- )
   s" cancel-shutdown" CONVERSATION
   SESSION-INITIALIZE
   s" 3" s" habu/unknown" ASK
   SHUTDOWN
   s" 3" CANCELS
   s" 4" s" habu/unknown" ASK
   s" 4" CANCELS
   EXIT-NOTE
   0 CONVERSE
   CAPABILITIES
   s" 3" -32800 REJECTED
   s" 2" NULL-RESULT
   s" 4" -32600 REJECTED
   ENDS ;

\ No folder is given, so a request about ROOK gathers from the open documents,
\ d.f first, then the rest in the order of their paths.
: TEXT-HE ( -- str )  s\" require d.f\n: EU ( -- n ) ROOK ;\n" ;
: TEXT-HG ( -- str )  s\" require d.f\n: GU ( -- n ) ROOK ;\n" ;
: TEXT-HH ( -- str )  s\" require d.f\n: HU ( -- n ) ROOK ;\n" ;
: TEXT-HH-NEW ( -- str )  s\" require d.f\n: HU ( -- n ) ROOK ROOK + ;\n" ;

: HALT-TREE ( -- )
   s" refs-halt" FIXTURE FS:MAKE-DIRS
   s" refs-halt/d.f" TEXT-RF REFS-FILE
   s" refs-halt/e.f" TEXT-HE REFS-FILE
   s" refs-halt/g.f" TEXT-HG REFS-FILE
   s" refs-halt/h.f" TEXT-HH REFS-FILE ;

\ The four opened and ROOK's declaration asked about by the request ASK
\ writes, id 3, in one turn.
: HALT-START ( [ -- ] -- )
   {: ask :}
   HALT-TREE
   SESSION-INITIALIZE
   s" refs-halt/d.f" FIXTURE TEXT-RF 1 OPENS
   s" refs-halt/e.f" FIXTURE TEXT-HE 1 OPENS
   s" refs-halt/g.f" FIXTURE TEXT-HG 1 OPENS
   s" refs-halt/h.f" FIXTURE TEXT-HH 1 OPENS
   ask execute
   SAY
   SESSION-CAPABILITIES
   s" refs-halt/d.f" FIXTURE 1 CLEAN ;

: HALT-REFS ( -- )  s" 3" s" refs-halt/d.f" FIXTURE 0 2 DECL-TOO REFS-ASK ;
: HALT-RENAME ( -- )  s" 3" s" refs-halt/d.f" FIXTURE 0 2 CROW RENAME-ASK ;

\ d.f and e.f alone opened and ROOK's declaration asked about, by this id's
\ JSON text, in one turn.
: PAIR-START ( str -- )
   {: id:str :}
   HALT-TREE
   SESSION-INITIALIZE
   s" refs-halt/d.f" FIXTURE TEXT-RF 1 OPENS
   s" refs-halt/e.f" FIXTURE TEXT-HE 1 OPENS
   id s" refs-halt/d.f" FIXTURE 0 2 DECL-TOO REFS-ASK
   SAY
   SESSION-CAPABILITIES
   s" refs-halt/d.f" FIXTURE 1 CLEAN ;

\ The answer to the request with this id's JSON text: the declaration and
\ e.f's use.
: PAIR-ANSWER ( str -- )
   {: id:str :}
   id SYMBOLS-START
   s" refs-halt/d.f" OPEN-URI 0 2 6 REF+
   s" refs-halt/e.f" OPEN-URI 1 14 18 REF+
   SYMBOLS-END ;

: REFS-CANCEL-TURNS ( -- )
   [: HALT-REFS ;] HALT-START
   s" 3" CANCELS
   SAY
   RELEASE
   HEAR s" 3" -32800 REJECTED
   s" refs-halt/e.f" FIXTURE 1 CLEAN
   s" refs-halt/g.f" FIXTURE 1 CLEAN
   s" refs-halt/h.f" FIXTURE 1 CLEAN ;

: HALT-MODIFIED ( [ -- ] -- )
   HALT-START
   s" refs-halt/h.f" FIXTURE TEXT-HH-NEW 2 CHANGES
   SAY
   RELEASE
   HEAR s" 3" -32801 REJECTED
   s" refs-halt/e.f" FIXTURE 1 CLEAN
   s" refs-halt/g.f" FIXTURE 1 CLEAN
   s" refs-halt/h.f" FIXTURE 2 CLEAN ;

: REFS-MODIFIED-TURNS ( -- )  [: HALT-REFS ;] HALT-MODIFIED ;
: RENAME-MODIFIED-TURNS ( -- )  [: HALT-RENAME ;] HALT-MODIFIED ;

\ An unrelated document opened while references gathers cannot change the
\ selected declaration or any file this request reads.
: REFS-UNRELATED-TURNS ( -- )
   [: HALT-REFS ;] HALT-START
   s" refs-halt/u.f" s\" : UNRELATED ( -- n ) 1 ;\n" REFS-FILE
   s" refs-halt/u.f" FIXTURE s\" : UNRELATED ( -- n ) 1 ;\n" 1 OPENS
   SAY
   RELEASE
   s" 3" SYMBOLS-START
   s" refs-halt/d.f" OPEN-URI 0 2 6 REF+
   s" refs-halt/e.f" OPEN-URI 1 14 18 REF+
   s" refs-halt/g.f" OPEN-URI 1 14 18 REF+
   s" refs-halt/h.f" OPEN-URI 1 14 18 REF+
   SYMBOLS-END
   s" refs-halt/e.f" FIXTURE 1 CLEAN
   s" refs-halt/g.f" FIXTURE 1 CLEAN
   s" refs-halt/h.f" FIXTURE 1 CLEAN
   s" refs-halt/u.f" FIXTURE 1 CLEAN ;

: REFS-EOF-TURNS ( -- )
   s" 3" PAIR-START
   s" 4" s" habu/unknown" ASK
   SAY
   CUT-SHORT ;

: REFS-FAULT-TURNS ( -- )
   s" 3" PAIR-START
   s" 4" s" habu/unknown" ASK
   s\" Content-Length: abc\r\n\r\n" IN+
   SAY
   E-CONTENT-LENGTH-MALFORMED STOPPED ;

: REFS-CUT-AFTER ( -- )
   s" 3" PAIR-ANSWER
   HEAR s" 4" -32601 REJECTED ;

\ big-frame's comment lines alone: about 700 KB.
: BIG-QUIET ( -- )
   TXT-B CLEAR
   BIG-LINES 0 ?do s\" ( twenty-byte line )\n" TXT-B BYTES+ loop ;

\ The document is src/lib/string.f, which the engine provides, so nothing
\ checks its text.
: REFS-GROWTH-TURNS ( -- )
   s\" \"refs-grow\"" PAIR-START
   BIG-QUIET
   s" src/lib/string.f" IN-TREE TXT$ 1 OPENS
   PIECE
   RELEASE
   STREAM
   s\" \"refs-grow\"" PAIR-ANSWER
   s" refs-halt/e.f" FIXTURE 1 CLEAN
   s" src/lib/string.f" IN-TREE 1 CLEAN ;

: DEF-GROWTH-TURNS ( -- )
   HALT-TREE
   SESSION-INITIALIZE
   s" refs-halt/e.f" FIXTURE TEXT-HE 1 OPENS
   s\" \"def-grow\"" s" refs-halt/e.f" FIXTURE 1 14 DEFINITION-ASK
   SAY
   SESSION-CAPABILITIES
   s" refs-halt/e.f" FIXTURE 1 CLEAN
   BIG-QUIET
   s" src/lib/string.f" IN-TREE TXT$ 1 OPENS
   STREAM
   s\" \"def-grow\"" s" refs-halt/d.f" DISK-URI 0 2 6 LOCATED
   s" src/lib/string.f" IN-TREE 1 CLEAN ;

: HALT-TALK ( str [ -- ] -- )
   {: a:str turns :}
   HOLD-REFS
   [: a turns TALK ;] [: RELEASE ;] finally ;

: HALT-CUT ( str [ -- ] [ -- ] n -- )
   {: a:str turns after rc:n :}
   HOLD-REFS
   [: a turns after rc TALK-CUT ;] [: RELEASE ;] finally ;

\ Each starts its own server, whose references checks the gate holds.
: REFS-HALTS ( -- )
   s" references-cancel" [: REFS-CANCEL-TURNS ;] HALT-TALK
   s" references-modified" [: REFS-MODIFIED-TURNS ;] HALT-TALK
   s" rename-modified" [: RENAME-MODIFIED-TURNS ;] HALT-TALK
   s" references-unrelated" [: REFS-UNRELATED-TURNS ;] HALT-TALK
   s" references-growth" [: REFS-GROWTH-TURNS ;] HALT-TALK
   s" references-eof" [: REFS-EOF-TURNS ;] [: REFS-CUT-AFTER ;] 1 HALT-CUT
   s" references-fault" [: REFS-FAULT-TURNS ;] [: REFS-CUT-AFTER ;]
      EXIT-STATUS:UNCAUGHT HALT-CUT ;

: TEST-CANCELS ( -- )
   s" cancel-completion" [: CANCEL-CMP-TURNS ;] TALK
   s" cancel-hover" [: CANCEL-HOVER-TURNS ;] TALK
   s" content-modified" [: MODIFIED-TURNS ;] TALK
   s" cancel-stray" [: STRAY-TURNS ;] TALK
   s" definition-growth" [: DEF-GROWTH-TURNS ;] TALK ;

\ The completion's check ends and its answer comes; the document still waits, and
\ its own check, which ends so too, follows.
: COMPLETION-INCOMPLETE-TURNS ( -- )
   SESSION-INITIALIZE
   DEF-A-PATH TEXT-DEF-C 1 OPENS
   SAY SESSION-CAPABILITIES
   TEXT-DEF-C DEF-A-PATH 1 s" verified" LISTED
   DEF-A-PATH TEXT-DEF-C-SWAPPED 2 CHANGES
   s" 3" DEF-A-PATH 20 0 COMPLETION-ASK
   UNRUN-ON
   SAY
   TEXT-DEF-C-SWAPPED DEF-A-PATH CHECKS
   2 0 ?do DEF-A-PATH s" not checked: exit 89" SAID loop
   s" 3" ITEMS-START ITEMS-END
   DEF-A-PATH 2 EXPECT DEF-A-PATH s" not checked: exit 89" NOTICE+ PUBLISHES
   LOGGED
   INCOMPLETE-OFF ;

: COMPLETION-CASES ( -- )
   s" completion" [: CMP-TURNS ;] TALK
   s" completion-rejected" [: CMP-REJECTED-TURNS ;] TALK
   s" completion-not-open" [: CMP-NOT-OPEN-TURNS ;] TALK
   s" completion-incomplete" [: COMPLETION-INCOMPLETE-TURNS ;] TALK ;

: TEST-COMPLETIONS ( -- )
   COMPLETION-CASES ;

\ One initialized child serves every compatible case in this session.
: SESSION-TURNS ( -- )
   SESSION-INIT @ execute
   SAY HEAR CAPABILITIES
   TRACE-WRITE
   WORKSPACE? @ if s" workspace/w" FIXTURE FS:REMOVE-DIR then
   true SHARED? !
   SESSION-CASES @ execute
   false SHARED? !
   SESSION$ CONVERSATION
   0 SENT ! ;

: SESSION-RUN ( str [ -- ] [ -- renders nominal roots ] -- )
   {: a:str init cases :}
   a SESSION-B BYTES!
   init SESSION-INIT !
   cases SESSION-CASES !
   a CONVERSATION
   [: [: SESSION-TURNS ;] FINISHED ;] 0 HELD-BY if
      s" 2" NULL-RESULT ENDS
      TRACE-APPEND
   then
   false SHARED? ! ;

: TEST-LINKS ( -- )
   s" document-link" [: LINK-TURNS ;] TALK
   s" document-link-open" [: LINK-OPEN-TURNS ;] TALK
   s" document-link-not-open" [: LINK-NOT-OPEN-TURNS ;] TALK
   s" document-link-before-check" [: LINK-BEFORE-CHECK-TURNS ;] TALK
   s" document-link-after-change" [: LINK-AFTER-CHANGE-TURNS ;] TALK
   s" document-link-incomplete" [: LINK-INCOMPLETE-TURNS ;] TALK ;

: TEST-HOVERS ( -- )
   s" hover" [: HOVER-TURNS ;] TALK
   s" dependency-open-requests" [: OPEN-DEP-ASKS-TURNS ;] TALK
   s" hover-made" [: HOVER-MADE-TURNS ;] TALK
   s" hover-none" [: HOVER-NONE-TURNS ;] TALK
   s" hover-not-open" [: HOVER-NOT-OPEN-TURNS ;] TALK
   s" hover-after-change" [: HOVER-AFTER-CHANGE-TURNS ;] TALK ;

: TEST-HIGHLIGHTS ( -- )
   s" highlight" [: HIGHLIGHT-TURNS ;] TALK
   s" highlight-not-open" [: HIGHLIGHT-NOT-OPEN-TURNS ;] TALK
   s" highlight-after-change" [: HIGHLIGHT-AFTER-CHANGE-TURNS ;] TALK
   s" highlight-included" [: HIGHLIGHT-INCLUDED-TURNS ;] TALK
   HIGHLIGHT-CASE-REREAD ;

: TEST-TOKENS ( -- )
   s" semantic-tokens" [: TOKENS-TURNS ;] TALK
   s" dependency-requests" [: DEP-ASKS-TURNS ;] TALK
   s" unproved-requests" [: UNPROVED-ASKS-TURNS ;] TALK ;

\ Off until an engine word has a source location.
false constant ENGINE-ORIGINS?

: TEST-DEFINITIONS ( -- )
   s" definition" [: DEF-TURNS ;] TALK
   ENGINE-ORIGINS? if
      s" definition-primitive" [: PRIM-DEF-TURNS ;] TALK
   then
   s" definition-primitive-open" [: PRIM-OPEN-TURNS ;] TALK
   ENGINE-ORIGINS? if
      s" definition-engine-open" [: ENGINE-OPEN-TURNS ;] TALK
      s" definition-prefix-origin" [: PREFIX-DEF-TURNS ;] TALK
   then
   s" definition-prefix-structure" [: PREFIX-STRUCT-TURNS ;] TALK
   s" definition-prefix-shadow" [: PREFIX-SHADOW-TURNS ;] TALK
   ENGINE-ORIGINS? if
      s" definition-sumtype" [: SUMTYPE-DEF-TURNS ;] TALK
   then
   s" definition-not-open" [: DEF-NOT-OPEN-TURNS ;] TALK
   s" definition-before-check" [: DEF-BEFORE-CHECK-TURNS ;] TALK
   s" definition-after-change" [: DEF-AFTER-CHANGE-TURNS ;] TALK
   s" definition-created-dependency" [: MISSING-REQUEST-TURNS ;] TALK
   s" definition-readable-dependency" [: UNREAD-REQUEST-TURNS ;] TALK ;

: TEST-SYMBOLS ( -- )
   s" workspace-symbol" [: SYMBOL-TURNS ;] TALK
   s" workspace-symbol-empty" [: EMPTY-TURNS ;] TALK
   s" workspace-symbol-retained" [: RETAINED-TURNS ;] TALK
   s" workspace-symbol-redeclared" [: REDECLARED-TURNS ;] TALK
   s" workspace-symbol-reinclude" [: REINCLUDE-TURNS ;] TALK
   s" workspace-symbol-open-dependency" [: OPEN-DEP-TURNS ;] TALK
   LENGTH-TEXT
   5 1 ?do
      i LENGTH-N !
      SB-RESET s" path-length-" SB-APPEND i FMT:SB-INT
      SB$ [: LENGTH-TURNS ;] TALK
   loop ;

: TEST-OUTLINES ( -- )
   s" document-symbol" [: OUTLINE-TURNS ;] TALK ;

: REPLACED-TRUSTED ( -- str )  s\" : X ( -- ) ;\nundefine X\nTRUSTED: X ( -- zz ) ;\n" ;

: REPLACED-SIGNATURE-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH REPLACED-TRUSTED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   REPLACED-TRUSTED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 2 16 2 18 1 s" E-BAD-STORED-SIGNATURE" DIAG+ PUBLISHES ;

: SPLIT-SIGNATURE ( -- str )  s\" : X ( -- ) ;\nundefine X\nTRUSTED: X ( --\n   zz ) ;\n" ;

: SPLIT-SIGNATURE-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH SPLIT-SIGNATURE 1 OPENS
   SAY
   SESSION-CAPABILITIES
   SPLIT-SIGNATURE A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT 3 3 3 5 1 s" E-BAD-STORED-SIGNATURE" DIAG+ PUBLISHES
   LABEL$ T-LABEL  EXP$ s\" \\nsignature: --\\n   zz\\nhelp: " STR:CONTAINS? TTRUE ;

: MALFORMED-DEFER ( -- str )  s\" defer DIAG:MAL:NAME ( -- )\n" ;

: MALFORMED-RECORD-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH MALFORMED-DEFER 1 OPENS
   SAY
   SESSION-CAPABILITIES
   MALFORMED-DEFER A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT
   0 6 0 19 1 s" E-BAD-QUALIFIED-RECORD" DIAG+ PUBLISHES ;

: MALFORMED-REJECTED ( -- str )  s\" : P:Q:R ( -- ) NOPE ;\n" ;

: MALFORMED-REJECTED-TURNS ( -- )
   SESSION-INITIALIZE
   A-PATH MALFORMED-REJECTED 1 OPENS
   SAY
   SESSION-CAPABILITIES
   MALFORMED-REJECTED A-PATH CHECKS
   A-PATH s" rejected" COMPLETED
   A-PATH 1 EXPECT
   0 2 0 7 1 s" E-BAD-QUALIFIED-RECORD" DIAG+ PUBLISHES ;

: UQ-PATH ( -- str )  s" uq/r/a.f" FIXTURE ;
: TEXT-UQ ( -- str )  s\" require sib.f\n: A ( -- n ) UQ-ONE ;\n" ;

: UQ-WRITTEN ( -- )
   s" uq/r" FIXTURE FS:MAKE-DIRS
   s" uq/lib" FIXTURE FS:MAKE-DIRS
   s" uq/lib/word.f" FIXTURE s\" : UQ-ONE ( -- n ) 1 ;\n" FS:WRITE-ALL
   s" uq/r/sib.f" FIXTURE s\" require ../lib/word.f\n" FS:WRITE-ALL
   UQ-PATH TEXT-UQ FS:WRITE-ALL ;

: UQ-HELP$ ( -- str )
   MSG-CLEAR
   s" \nhelp: add `require ../lib/word.f` to `" MSG+
   UQ-PATH SOURCE-ROOT:CANONICAL drop MSG+  s" `" MSG+
   MSG$ ;

\ The subject calls a word of the file only its sibling required, in a
\ workspace the server's working directory is not above: the help spells the
\ require as the subject can write it.
: UNREQUIRED-TURNS ( -- )
   UQ-WRITTEN
   SESSION-INITIALIZE
   UQ-PATH TEXT-UQ 1 OPENS
   SAY
   SESSION-CAPABILITIES
   TEXT-UQ UQ-PATH CHECKS
   UQ-PATH s" rejected" COMPLETED
   UQ-PATH 1 EXPECT 1 13 1 19 1 s" E-UNREQUIRED" DIAG+
   EXP$ UQ-HELP$ STR:CONTAINS? s" the help's require" HOLDS
   PUBLISHES ;

: TEST-DIAGNOSTICS ( -- )
   s" unrequired" [: UNREQUIRED-TURNS ;] TALK
   s" diagnostics-open" [: OPEN-TURNS ;] TALK
   s" diagnostics-require" [: REQUIRE-TURNS ;] TALK
   s" diagnostics-supersede" [: SUPERSEDE-TURNS ;] TALK
   s" diagnostics-one-rejection" [: ONE-REJECTION-TURNS ;] TALK
   s" diagnostics-trusted" [: TRUSTED-TOKEN-TURNS ;] TALK
   s" close" [: CLOSE-TURNS ;] TALK
   s" engine-provided" [: ENGINE-TURNS ;] TALK
   s" utf16-column" [: UTF16-TURNS ;] TALK
   s" big-frame" [: BIG-TURNS ;] TALK
   s" dependency" [: DEPENDENCY-TURNS ;] TALK
   s" dependency-watched" [: DEP-WATCH-TURNS ;] TALK
   s" dependency-open-edit" [: DEP-OPEN-EDIT-TURNS ;] TALK
   s" dependency-close" [: DEP-CLOSE-TURNS ;] TALK
   s" dependency-context" [: DEP-CONTEXT-TURNS ;] TALK
   s" dependency-saved" [: SAVE-TURNS ;] TALK
   s" dependency-second-path" [: SECOND-PATH-TURNS ;] TALK
   s" dependency-created" [: MISSING-WATCH-TURNS ;] TALK
   s" dependency-symlink" [: DEP-SYMLINK-TURNS ;] TALK
   s" dependency-shared" [: DEP-SHARED-TURNS ;] TALK
   s" two-in-turn" [: TWO-TURNS ;] TALK
   s" unended" [: UNENDED-TURNS ;] TALK
   s" missing-name" [: MISSING-NAME-TURNS ;] TALK
   s" incomplete" [: INCOMPLETE-TURNS ;] TALK
   s" incomplete-packets" [: INCOMPLETE-PACKET-TURNS ;] TALK
   s" duplicate-section" [: SECTION-DUP-TURNS ;] TALK
   s" not-recorded" [: NOT-RECORDED-TURNS ;] TALK
   s" using-ambiguous" [: TWO-USED-TURNS ;] TALK
   s" using-shadow" [: GLOBAL-USED-TURNS ;] TALK
   s" using-clause" [: CLAUSE-USED-TURNS ;] TALK
   s" duplicate" [: DUPLICATE-TURNS ;] TALK
   s" duplicate-of-required" [: DUP-REQUIRED-TURNS ;] TALK
   s" top-level" [: TOP-LEVEL-TURNS ;] TALK
   s" top-level-effect" [: TOP-EFFECT-TURNS ;] TALK
   s" replaced-signature" [: REPLACED-SIGNATURE-TURNS ;] TALK
   s" split-signature" [: SPLIT-SIGNATURE-TURNS ;] TALK
   s" malformed-record" [: MALFORMED-RECORD-TURNS ;] TALK
   s" malformed-rejected" [: MALFORMED-REJECTED-TURNS ;] TALK
   s" evaluated-definition" [: EVALUATED-TURNS ;] TALK ;

public

: TEST-INIT ( -- )
   false SHARED? !
   0 OPEN-N !
   LABEL-B READY
   SESSION-B READY
   IN-B READY
   WANT-B READY
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW MSG-TEXT !
   PAR-B READY
   DIR-B READY
   EXP-B READY
   PATH-B READY
   TXT-B READY
   BESIDE-B READY
   BESIDE-TEXT-B READY
   SNAP-B READY
   WAS-B READY
   WS-B READY
   LSP-DEFS:DEFS-PREPARE
   s" habu-lsp-test" FS:MKTEMP-DIR DIR-B BYTES!
   WRITE-GATE
   T-RESET ;

\ These rooted cases share one initialize and a freshly written fixture tree.
: WORKSPACE-CASES ( -- )
   s" references-unverified" [: REFS-UNV-TURNS ;] TALK
   s" references-partial-dependency" [: REFS-DEP-TURNS ;] TALK
   s" references-partial-edit" [: REFS-PARTIAL-EDIT-TURNS ;] HALT-TALK
   s" references-rejected-selection" [: REFS-REJECTED-TURNS ;] TALK
   s" references-undiscoverable" [: REFS-LD-TURNS ;] TALK
   s" references-unsaved" [: REFS-UNSAVED-TURNS ;] TALK
   s" references-digest" [: REFS-DIGEST-TURNS ;] TALK
   s" references-stale" [: REFS-STALE-TURNS ;] TALK
   s" references-requester" [: REFS-REQ-TURNS ;] TALK
   s" references-reaching" [: REFS-RCH-TURNS ;] TALK
   s" references-fragment" [: REFS-FRG-TURNS ;] TALK
   s" references-conflict" [: REFS-CNF-TURNS ;] TALK
   s" references-engine" [: REFS-ENG-TURNS ;] TALK
   s" references-package" [: REFS-PKG-TURNS ;] TALK
   s" references-visits" [: REFS-VIS-TURNS ;] TALK
   s" references-primitive" [: PRIM-REF-TURNS ;] TALK
   s" references-primitive-uppercase" [: PRIM-UPPER-TURNS ;] TALK
   s" references-primitive-wave" [: PRIM-WAVE-TURNS ;] TALK
   s" references-primitive-batch-failure" [: PRIM-BATCH-FAIL-TURNS ;] TALK
   s" references-primitive-declaration" [: PRIM-DECL-TURNS ;] TALK
   s" references-primitive-source-changed" [: PRIM-MISSING-TURNS ;] TALK
   s" references-primitive-coverage" [: PRIM-COVER-TURNS ;] TALK
   s" references-primitive-conflict" [: PRIM-CONFLICT-TURNS ;] TALK
   ENGINE-ORIGINS? if
      s" references-source-backed-builtin" [: REFS-BUILTIN-TURNS ;] TALK
      s" references-source-backed-other" [: REFS-BUILTIN-OTHER-TURNS ;] TALK
   then
   s" rename-workspace" [: RENAME-WS-TURNS ;] TALK
   s" rename-uncovered" [: RENAME-LD-TURNS ;] TALK
   s" rename-unverified" [: RENAME-UNV-TURNS ;] TALK
   s" rename-outside" [: RENAME-OUT-TURNS ;] TALK
   s" rename-reaching" [: RENAME-RCH-TURNS ;] TALK
   s" rename-fragment" [: RENAME-FRG-TURNS ;] TALK
   s" rename-conflict" [: RENAME-CNF-TURNS ;] TALK
   s" rename-engine" [: RENAME-ENG-TURNS ;] TALK
   s" rename-package" [: RENAME-PKG-TURNS ;] TALK
   s" rename-visits" [: RENAME-VIS-TURNS ;] TALK
   s" rename-export" [: RENAME-EXP-TURNS ;] TALK
   s" rename-open" [: RENAME-OPEN-TURNS ;] TALK ;

: SPECIAL-CASES ( -- )
   s" references-workspace" [: REFS-WS-TURNS ;] TALK
   s" references-folders-empty" [: REFS-FE-TURNS ;] TALK
   TEST-DEADLINE
   s" hover-plaintext" [: HOVER-PLAIN-TURNS ;] TALK
   s" document-symbol-after-change" [: OUTLINE-AFTER-CHANGE-TURNS ;] TALK
   REFS-HALTS ;

: DEFAULT-CASES ( -- )
   s" unknown-method" [: UNKNOWN-METHOD-TURNS ;] TALK
   s" ids" [: IDS-TURNS ;] TALK
   s" body-not-json" [: BODY-NOT-JSON-TURNS ;] TALK
   s" invalid-request" [: INVALID-REQUEST-TURNS ;] TALK
   s" sync" [: SYNC-TURNS ;] TALK
   s" malformed-params" [: MALFORMED-PARAMS-TURNS ;] TALK
   s" deep-params" [: DEEP-PARAMS-TURNS ;] TALK
   TEST-DIAGNOSTICS
   TEST-SYMBOLS
   TEST-OUTLINES
   TEST-DEFINITIONS
   TEST-HOVERS
   TEST-HIGHLIGHTS
   TEST-TOKENS
   TEST-IDENTITIES
   REFS-PROBE
   TEST-COMPLETIONS
   TEST-LINKS
   WORKSPACE-REACHING
   TEST-REFERENCES
   TEST-RENAMES
   TEST-CANCELS ;

: TEST ( -- )
   TEST-INIT
   TEST-LIFECYCLE
   TEST-ANSWERS-AT-ONCE
   TEST-EXIT-WITHOUT-SHUTDOWN
   TEST-EOF-BEFORE-EXIT
   TEST-EOF-AFTER-SHUTDOWN
   TEST-BEFORE-INITIALIZE
   TEST-INITIALIZE-TWICE
   TEST-AFTER-SHUTDOWN
   TEST-FRAME-FORMS
   TEST-MALFORMED-FRAMES
   TEST-STDOUT-CLOSED
   TEST-CANCEL-SHUTDOWN
   s" lsp-session" [: INITIALIZE ;] [: DEFAULT-CASES ;] SESSION-RUN
   true WORKSPACE? !
   s" workspace-session" [: WORKSPACE-INIT ;] [: WORKSPACE-CASES ;] SESSION-RUN
   false WORKSPACE? !
   SPECIAL-CASES
   SB-RESET s" artifact: " SB-APPEND DIR$ SB-APPEND SB$ type cr
   T-REPORT ;

;using
;package
