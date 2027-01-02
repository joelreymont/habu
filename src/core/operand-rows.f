\ operand-rows.f - the `parses:`, `parses-through:` and `names:` words.

package CHECK
using QUOT
using BASE
using TERM
using REG
using NUMBER
using NAV
using TOKBUF
using REC

private
\ The keyword token the engine just read, as the declaration's first operand.
: DECL-KEYWORD$ ( -- str )
   data-base TKA-CELL + 0 ptr-field @
   data-base TKL-CELL + @ >str ;

global
\ `parses: W n` and `parses-through: W n ( E1 E2 )`, at top level after W's
\ definition, read as the source pre-verifier reads them, checked by the checker
\ and kept in it by W's symbol and in W's facts text, for the source
\ pre-verifier, which never reads an engine-provided file. The keyword is the
\ last token the engine read when the word starts (TKA-CELL). Their intrinsic id
\ bars both from checked bodies. They load after the hook so this checker records them
\ and INTRINSIC tags each (CTL-PARSES, INTRINSIC-CTL): a word checker.f defines is
\ recorded by the build's checker, which may know no such word.
: parses: ( -- )
   DECL-KEYWORD$
   parse-name parse-name s" " RES-FALSE RES-FALSE PARSES-KEEP ;
INTRINSIC-PARSES INTRINSIC

: parses-through: ( -- )
   DECL-KEYWORD$
   parse-name parse-name PARSES-LIST-LOAD RES-TRUE PARSES-KEEP ;
INTRINSIC-PARSES-THROUGH INTRINSIC

\ `names: W`, at top level after W's definition: W looks its string operand up
\ as a name, so a string literal before a call of W is a use of the word it
\ names. Read as the source pre-verifier reads it, checked by the checker, which
\ marks W's symbol, barred from checked bodies and tagged as the two above are.
: names: ( -- )
   DECL-KEYWORD$
   parse-name CHECKER-NAMES-DECL ;
INTRINSIC-NAMES INTRINSIC
;using
;using
;using
;using
;using
;using
;using
;using
;package
