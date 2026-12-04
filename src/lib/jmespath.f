\ jmespath.f - JMESPath, package JMESPATH: COMPILE reads an expression into
\ a tree, and SEARCH evaluates the tree over a JSON:value, appending the
\ result's JSON text.
\
\ CONTRACT. The whole JMESPath specification
\ (https://jmespath.org/specification.html) as jmespath.py reads it and its
\ compliance tests check: identifiers, quoted with JSON's escapes; sub-
\ expressions; indexes and slices, negative steps included; list, object
\ and filter projections, flatten, and where each projection stops;
\ multi-select lists and hashes; pipes; ||, && and !, with JMESPath's
\ truthiness; comparisons, == and != on any values, the orders on numbers
\ only; `@`; JSON literals in backticks; raw strings; the 26 built-in
\ functions, each with the specification's signature, and expression
\ references. Null propagates as the specification says: a sub-expression
\ runs its right side on whatever its left answers, null included, so
\ `missing.type(@)` is "null". A grammar rule
\ jmespath.py relaxes holds here: a multi-select hash's pairs and a call's
\ arguments are separated by commas, and & starts only a function's
\ argument. A literal is JSON as JSON:PARSE reads it, so a repeated member
\ name is a syntax error. Numbers compare by value with
\ JSON:NUMBER-COMPARE and values by JSON:VALUE=, with no conversion to
\ binary64; sum, avg, ceil and floor compute exactly in DECIMAL.
\ Errors are the specification's kinds, each a code of its own thrown with
\ a REASON text: an unknown function and a wrong count of arguments at
\ COMPILE, an argument of a wrong type at SEARCH; and E-LIMIT for SEARCH's
\ budget (BUDGET).
\ BUDGET. n, SEARCH's caller's, is the most bytes the search may ask its
\ scratch for in total: each allocation and each resize counts its full
\ size before it is made, freed or not. Past n, the search throws E-LIMIT
\ with a REASON text naming n. The engine and its visits, at most one per
\ level of the expression's nesting, are not counted, nor the scratch
\ JSON:PARSE, JSON:VALUE=, the JSON readers' cursors and SORT:STABLE-SORT!
\ take and free within one call, which grows with the value that call
\ reads.
\ STORAGE CLASS. CALLER-OWNED: COMPILE's tree lies in the arena the caller
\ gives it, read-only after; SEARCH borrows the value's text and appends to
\ the caller's vector. Each call's scratch is an ARENA:WITH of its own; no
\ module state.

require src/lib/jmespath/signature.f
require src/lib/jmespath/node.f
require src/lib/jmespath/lex.f
require src/lib/jmespath/compile.f
require src/lib/jmespath/engine.f
require src/lib/jmespath/functions.f
require src/lib/jmespath/search.f

package JMESPATH
seal-package
;package
