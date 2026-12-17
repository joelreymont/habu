\ vocabulary.f - restrict loaded source to admitted packages' public words, and
\ answer whether a package is defined. A harness loads the packages a design may
\ call, admits each, seals and reads the design inside one compiled word: a token
\ the harness reads after RESTRICT is gated too.
\ STORAGE CLASS. TASK-LOCAL: the seal and require identity live in the sealing
\ task's DATA header.

package VOCABULARY
private

TYPED-VARIABLE REQUIRE-XT [ -- renders parses nominal roots ]
' require REQUIRE-XT !

public

\ Admit the public words of the package this span names. A name no package
\ owns exits with an E-POLICY record whose note `package` holds the name.
: ALLOW-PACKAGE ( str -- ) policy-admit ;

\ Whether a top-level package of this name is defined, in any case; a part's
\ `A:B` answers false. A task sees only the packages defined before it started.
: PACKAGE? ( str -- bool ) {: s:str :}
   s [char] : STR:COUNT-CHAR 0<> if false exit then
   s BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Opt in to ordinary static require within this canonical searchable directory.
\ The resolver and loader then reject a canonical path outside it (`..`,
\ absolute, symlink, library fallback) before a registry hit or a read, in checks
\ before RESTRICT and in the sealed load, the harness's `script-required` entry
\ included.
: SOURCE-ROOT! ( str -- ) REQUIRE-XT @ SOURCE-ROOT:POLICY-ROOT ;

\ Scopes the root and the nested-require owner around one callback: restores both
\ on return or throw, nests, rejects once sealed, and throws 70 on leaving if its
\ callback sealed.
: WITH-SOURCE-ROOT ( str [ -- ] -- ) REQUIRE-XT @ SOURCE-ROOT:POLICY-WITH-ROOT ;

\ Seals, with no unseal: from then on the engine rejects every token outside the
\ vocabulary, at the token, before anything it names runs. A built image starts
\ unsealed, with nothing admitted. In the vocabulary: a `:` definition with `\`
\ and `( ... )` comments; a number literal; a `{: :}` group or a name it bound;
\ fourteen keywords (if else then {: :} s" S\" [package] package public private
\ ;package using ;using) and, in a body, [type]; a word the sealed source
\ defined; a public word of an admitted package that checked source may call;
\ after SOURCE-ROOT!, a top-level global `require` with a literal path. `using`
\ does not admit a package, and `package` rejects one that existed at the seal
\ (inside it its private words would come first); a package the sealed source
\ made opens and reopens as usual. The checker still certifies every body, and an
\ admitted program runs as it does unsealed, but calls words older than the seal,
\ or of files outside the root, with no require.
\ No back edge is in the vocabulary (forward branches only; no loop, recursion or
\ xt; no self-name before `;`; no source read under the default seal), so a sealed
\ load's calls are ordered by dictionary index and every run is bounded down to
\ the admitted words; with a root, `require` reads each file once. An admitted
\ package must guarantee that every public word terminates (a throw counts), a
\ parsing word reads boundedly many tokens, no word stores to an address its caller
\ supplies, and no word widens what the design can name (evaluate or included
\ on caller data).
\ Rejections print an E-POLICY rejection record. A token outside the
\ vocabulary (placed at the token), a package that predates the seal,
\ SOURCE-ROOT! or WITH-SOURCE-ROOT once sealed, and a source outside the root
\ throw 70, which a `catch` around `included` takes. ALLOW-PACKAGE or RESTRICT
\ once sealed, an unknown package and a package publishing a word spelled like
\ a dispatched keyword, case folded (tier 0 would read it as the keyword, not
\ the word), exit with 107; their records note `package` and `keyword`, and are
\ placed at the top-level token being run, or nowhere on a task's thread.
: RESTRICT ( -- ) policy-seal ;

;package
