\ jmespath.f - JMESPath, package JMESPATH: COMPILE reads an expression into
\ a tree, and SEARCH evaluates the tree over a JSON:value, appending the
\ result's JSON text.
\
\ CONTRACT. The language of the JMESPath specification
\ (https://jmespath.org/specification.html) as jmespath.py reads it and its
\ compliance tests check: identifiers, quoted with JSON's escapes; sub-
\ expressions; indexes and slices, negative steps included; list, object
\ and filter projections, flatten, and where each projection stops;
\ multi-select lists and hashes; pipes; ||, && and !, with JMESPath's
\ truthiness; comparisons, == and != on any values, the orders on numbers
\ only; `@`; JSON literals in backticks; raw strings. Null propagates as
\ the specification says. Built-in functions are not implemented: COMPILE
\ refuses every function call with E-UNKNOWN-FUNCTION. A grammar rule
\ jmespath.py relaxes holds here: a multi-select hash's pairs and a call's
\ arguments are separated by commas, and & starts only a function's
\ argument. A literal is JSON as JSON:PARSE reads it, so a repeated member
\ name is a syntax error. Numbers compare by value with
\ JSON:NUMBER-COMPARE and values by JSON:VALUE=, with no conversion to
\ binary64. Errors are the specification's kinds, each a code of its own
\ thrown with a REASON text.
\ STORAGE CLASS. CALLER-OWNED: COMPILE's tree lies in the arena the caller
\ gives it, read-only after; SEARCH borrows the value's text and appends to
\ the caller's vector. Each call's scratch is an ARENA:WITH of its own; no
\ module state.

require src/lib/jmespath/node.f
require src/lib/jmespath/lex.f
require src/lib/jmespath/compile.f
require src/lib/jmespath/search.f

package JMESPATH
seal-package
;package
