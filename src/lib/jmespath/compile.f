\ compile.f - JMESPATH:COMPILE, the parse of an expression's tokens into its
\ tree. A file of package JMESPATH (src/lib/jmespath.f).
\
\ The parse is jmespath.py's Pratt parser run as a machine on a stack of
\ frames in the scratch arena, so nothing recurses as deep as the expression
\ nests. Each step answers the action that comes next. nud reads the token
\ that starts an expression, under a frame of the binding power the
\ expression stops at, and either makes a node, which it delivers, or
\ pushes a frame waiting for the node it still needs and starts another
\ expression. deliver hands the node just made to the frame on top, which
\ joins it and delivers again or reads on. operator, at an expression's
\ frame, applies the next token as an operator while it binds tighter than
\ the frame's power, else delivers the frame's node to the frame below.
\ After the root receives the tree the next token must be the end. A call of
\ a function JMESPath lacks, a call with a count of arguments its function
\ does not take or a slice step of 0, the first in the text, then throws its
\ code: none ends the parse, so a syntax error anywhere comes first.

require src/lib/error.f
require src/lib/string.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/json/value.f
require src/lib/jmespath/signature.f
require src/lib/jmespath/node.f
require src/lib/jmespath/lex.f

package JMESPATH
private

\ What a frame waits for: an expression's frame its next operator, the
\ others the node that completes them. binary makes a node of its kind from
\ its left and the node; condition and filter are a filter's two parts.
ENUM pending DERIVE eq
   expression negation paren binary multi-list multi-hash call condition
   filter expref root
;ENUM

ENUM action DERIVE eq nud deliver operator done ;ENUM

\ power: an expression's binding power. left: the node made so far; for a
\ multi-list, multi-hash or call, the node its elements join. cond: a
\ filter's condition. kind, relation and offset: the node binary makes,
\ offset an infix operator's. last: the element joined last; count: the
\ elements joined.
STRUCTURE frame DERIVE addr
   FIELD pending pending
   FIELD outer ^frame
   FIELD power n
   FIELD left ^node
   FIELD cond ^node
   FIELD kind kind
   FIELD relation relation
   FIELD offset n
   FIELD last ^node
   FIELD count n
;STRUCTURE

\ pos: the current token's index. top: the innermost frame. node: the node
\ being delivered, the tree once done. fault: the token of the first call
\ or zero step, which throws code with the expected text once the parse
\ ends.
STRUCTURE parser DERIVE addr
   FIELD source ^source
   FIELD pos n
   FIELD top ^frame
   FIELD node ^node
   FIELD fault ^token
   FIELD code n
   FIELD expected str
;STRUCTURE

ARENA FRAMES frame
ARENA PARSERS parser

10 constant PROJECTION-STOP   \ a token below this power ends a projection

: POWER ( lexeme -- n )
   MATCH lexeme
      eof OF 0 ENDOF  name OF 0 ENDOF  quoted OF 0 ENDOF
      number OF 0 ENDOF  literal OF 0 ENDOF  raw OF 0 ENDOF
      rbracket OF 0 ENDOF  rbrace OF 0 ENDOF  rparen OF 0 ENDOF
      comma OF 0 ENDOF  colon OF 0 ENDOF  at-sign OF 0 ENDOF
      amp OF 0 ENDOF
      pipe OF 1 ENDOF  pipes OF 2 ENDOF  amps OF 3 ENDOF
      compare OF 5 ENDOF  flatten OF 9 ENDOF
      star OF 20 ENDOF  filter OF 21 ENDOF  dot OF 40 ENDOF
      bang OF 45 ENDOF  lbrace OF 50 ENDOF  lbracket OF 55 ENDOF
      lparen OF 60 ENDOF
   ;MATCH ;

\ ---- tokens ---------------------------------------------------------------

\ The token k after the current one, the last, eof, past it.
: TOKEN ( ^parser n -- ^token ) {: p:^ k:n :}
   p PARSER-SOURCE @ SOURCE-TOKENS @ {: ts:^ :}
   ts  p PARSER-POS @ k +  ts VEC:COUNT 1- min  VEC:AT ;

: PEEK ( ^parser n -- lexeme ) TOKEN TOKEN-LEXEME @ ;

: ON? ( ^parser lexeme -- bool ) {: p:^ x :}
   p 0 PEEK x LEXEME-EQ ;

: ADVANCE ( ^parser -- ) 1 swap PARSER-POS +! ;

\ Rejects the current token: e is what belongs there.
: SYNTAX ( ^parser str -- ) {: p:^ e:str :}
   p PARSER-SOURCE @ p 0 TOKEN e TOKEN-REJECT ;

: EXPECT ( ^parser lexeme str -- ) {: p:^ x e:str :}
   p x ON? 0= if p e SYNTAX then
   p ADVANCE ;

\ Keeps the first fault the text holds.
: FAULT ( ^parser ^token n str -- ) {: p:^ k:^ code:n e:str :}
   p PARSER-FAULT @ NULL-PTR <> if exit then
   k p PARSER-FAULT !  code p PARSER-CODE !  e p PARSER-EXPECTED ! ;

\ ---- nodes and frames -----------------------------------------------------

: NEW-NODE ( ^parser kind -- ^node ) {: p:^ k :}
   p PARSER-SOURCE @ SOURCE-ARENA @ NODES-NEW {: nd:^ :}
   k nd NODE-KIND !
   nd ;

: IDENTITY ( ^parser -- ^node ) KIND-IDENTITY NEW-NODE ;

: UNARY ( ^parser kind ^node -- ^node ) {: p:^ k a:^ :}
   p k NEW-NODE {: nd:^ :}
   a nd NODE-A !
   nd ;

: BINARY ( ^parser kind ^node ^node -- ^node ) {: p:^ k a:^ b:^ :}
   p k a UNARY {: nd:^ :}
   b nd NODE-B !
   nd ;

: PUSH ( ^parser pending -- ^frame ) {: p:^ w :}
   p PARSER-SOURCE @ SOURCE-SCRATCH @ FRAMES-NEW {: f:^ :}
   w f FRAME-PENDING !
   p PARSER-TOP @ f FRAME-OUTER !
   f p PARSER-TOP !
   f ;

: PUSH-LEFT ( ^parser pending ^node -- ^frame ) {: p:^ w left:^ :}
   p w PUSH {: f:^ :}
   left f FRAME-LEFT !
   f ;

: POP ( ^parser -- ) {: p:^ :}
   p PARSER-TOP @ FRAME-OUTER @ p PARSER-TOP ! ;

\ Appends the node to the frame's left's elements.
: JOIN ( ^frame ^node -- ) {: f:^ nd:^ :}
   f FRAME-LAST @ {: l:^ :}
   l NULL-PTR = if nd f FRAME-LEFT @ NODE-FIRST ! else nd l NODE-NEXT ! then
   nd f FRAME-LAST !
   1 f FRAME-COUNT +! ;

\ ---- the machine's moves --------------------------------------------------

\ Starts an expression that stops at a token of power bp or less.
: EXPRESSION ( ^parser n -- action ) {: p:^ bp:n :}
   bp p PENDING-EXPRESSION PUSH FRAME-POWER !
   ACTION-NUD ;

: GIVE ( ^parser ^node -- action ) {: p:^ nd:^ :}
   nd p PARSER-NODE !
   ACTION-DELIVER ;

: MULTI-LIST ( ^parser -- action ) {: p:^ :}
   p PENDING-MULTI-LIST  p KIND-MULTI-LIST NEW-NODE  PUSH-LEFT drop
   p 0 EXPRESSION ;

\ Reads a key and its colon and joins a pair whose value comes next.
: PAIR ( ^parser ^frame -- ) {: p:^ f:^ :}
   p LEXEME-NAME ON? p LEXEME-QUOTED ON? or 0= if p s" a key" SYNTAX then
   p 0 TOKEN TOKEN-NAME @ {: key:str :}
   p ADVANCE
   p LEXEME-COLON s" : after a key" EXPECT
   p KIND-PAIR NEW-NODE {: nd:^ :}
   key nd NODE-NAME !
   p PARSER-SOURCE @ key ENCODED nd NODE-VALUE !
   f nd JOIN ;

: MULTI-HASH ( ^parser -- action ) {: p:^ :}
   p PENDING-MULTI-HASH  p KIND-MULTI-HASH NEW-NODE  PUSH-LEFT {: f:^ :}
   p f PAIR
   p 0 EXPRESSION ;

\ What follows a dot.
: DOT-RIGHT ( ^parser n -- action ) {: p:^ bp:n :}
   p LEXEME-NAME ON?  p LEXEME-QUOTED ON? or  p LEXEME-STAR ON? or if
      p bp EXPRESSION exit
   then
   p LEXEME-LBRACKET ON? if p ADVANCE p MULTI-LIST exit then
   p LEXEME-LBRACE ON? if p ADVANCE p MULTI-HASH exit then
   p s" a name, *, [ or { after ." SYNTAX ;

\ What a projection runs on each element: nothing when the next token binds
\ below PROJECTION-STOP, else a bracket, a filter or what follows a dot.
: PROJECTED ( ^parser n -- action ) {: p:^ bp:n :}
   p 0 PEEK POWER PROJECTION-STOP < if p p IDENTITY GIVE exit then
   p LEXEME-LBRACKET ON?  p LEXEME-FILTER ON? or if p bp EXPRESSION exit then
   p LEXEME-DOT ON? if p ADVANCE p bp DOT-RIGHT exit then
   p s" ., [ or [? after a projection" SYNTAX ;

\ A projection of kind k over the node, of binding power bp.
: PROJECT ( ^parser kind ^node n -- action ) {: p:^ k left:^ bp:n :}
   p PENDING-BINARY left PUSH-LEFT FRAME-KIND k swap !
   p bp PROJECTED ;

\ ---- brackets -------------------------------------------------------------

: INDEX-START? ( ^parser -- bool ) {: p:^ :}
   p LEXEME-NUMBER ON? p LEXEME-COLON ON? or ;

: SLICE? ( ^node -- bool ) NODE-KIND @ KIND-SLICE KIND-EQ ;

\ Reads the number of slice part i, 0 start, 1 stop, 2 step.
: SLICE-NUMBER ( ^parser ^node n -- ) {: p:^ nd:^ i:n :}
   p 0 TOKEN {: k:^ :}
   k TOKEN-NUMBER @ {: v:n :}
   i 0= if v OPTION:SOME nd NODE-START ! then
   i 1 = if v OPTION:SOME nd NODE-STOP ! then
   i 2 = if
      v nd NODE-STEP !
      v 0= if p k E-INVALID-VALUE s" a slice step other than 0" FAULT then
   then
   p ADVANCE
   p LEXEME-COLON ON? p LEXEME-RBRACKET ON? or 0= if
      p s" : or ] after a slice's number" SYNTAX
   then ;

\ Reads one number or colon of a slice, part i, answering the part next.
: SLICE-ITEM ( ^parser ^node n -- n ) {: p:^ nd:^ i:n :}
   p LEXEME-COLON ON? if
      i 2 = if p s" ] after a slice's step" SYNTAX then
      p ADVANCE  i 1+ exit
   then
   p LEXEME-NUMBER ON? 0= if p s" a number, : or ] in a slice" SYNTAX then
   p nd i SLICE-NUMBER  i ;

\ start:stop:step up to the ], each part and the second colon optional.
: SLICE ( ^parser -- ^node ) {: p:^ :}
   p KIND-SLICE NEW-NODE {: nd:^ :}
   1 nd NODE-STEP !
   0 begin p LEXEME-RBRACKET ON? 0= while p nd rot SLICE-ITEM repeat drop
   p ADVANCE
   nd ;

\ An index or slice; the [ is read and the current token starts it.
: INDEX ( ^parser -- ^node ) {: p:^ :}
   p LEXEME-COLON ON?  p 1 PEEK LEXEME-COLON LEXEME-EQ  or if
      p SLICE exit
   then
   p KIND-INDEX NEW-NODE {: nd:^ :}
   p 0 TOKEN TOKEN-NUMBER @ nd NODE-INDEX !
   p ADVANCE
   p LEXEME-RBRACKET s" ] after an index" EXPECT
   nd ;

\ A [ that starts an expression, read.
: BRACKET-HEAD ( ^parser -- action ) {: p:^ :}
   p INDEX-START? if
      p INDEX {: nd:^ :}
      nd SLICE? if
         p KIND-PROJECTION nd LEXEME-STAR POWER PROJECT exit
      then
      p nd GIVE exit
   then
   p LEXEME-STAR ON?  p 1 PEEK LEXEME-RBRACKET LEXEME-EQ  and if
      p ADVANCE p ADVANCE
      p KIND-PROJECTION p IDENTITY LEXEME-STAR POWER PROJECT exit
   then
   p MULTI-LIST ;

\ A [ after the node, read.
: BRACKET ( ^parser ^node -- action ) {: p:^ left:^ :}
   p INDEX-START? if
      p KIND-CHAIN left p INDEX BINARY {: nd:^ :}
      nd NODE-B @ SLICE? if
         p KIND-PROJECTION nd LEXEME-STAR POWER PROJECT exit
      then
      p nd GIVE exit
   then
   p LEXEME-STAR s" *, a number or : after [" EXPECT
   p LEXEME-RBRACKET s" ] after [*" EXPECT
   p KIND-PROJECTION left LEXEME-STAR POWER PROJECT ;

\ A filter's condition over the node comes next; the [? is read.
: CONDITION ( ^parser ^node -- action ) {: p:^ left:^ :}
   p PENDING-CONDITION left PUSH-LEFT drop
   p 0 EXPRESSION ;

\ ---- nud ------------------------------------------------------------------

: LOOKUP ( ^parser ^token -- ^node ) {: p:^ k:^ :}
   p KIND-LOOKUP NEW-NODE {: nd:^ :}
   k TOKEN-NAME @ nd NODE-NAME !
   nd ;

: LITERAL ( ^parser ^token -- ^node ) {: p:^ k:^ :}
   p KIND-LITERAL NEW-NODE {: nd:^ :}
   k TOKEN-VALUE @ nd NODE-VALUE !
   nd ;

\ A quoted name is never a function's.
: QUOTED ( ^parser ^token -- action ) {: p:^ k:^ :}
   p LEXEME-LPAREN ON? if p s" a name not quoted before (" SYNTAX then
   p p k LOOKUP GIVE ;

: STAR-HEAD ( ^parser -- action ) {: p:^ :}
   p LEXEME-RBRACKET ON? if
      p p KIND-VALUES p IDENTITY p IDENTITY BINARY GIVE exit
   then
   p KIND-VALUES p IDENTITY LEXEME-STAR POWER PROJECT ;

\ & starts only a function's argument: the frame under this expression's is
\ a call's.
: REFERENCE ( ^parser ^token -- action ) {: p:^ k:^ :}
   p PARSER-TOP @ FRAME-OUTER @ FRAME-PENDING @ PENDING-CALL PENDING-EQ 0= if
      p PARSER-SOURCE @ k s" an expression; & starts a function's argument"
      TOKEN-REJECT
   then
   p PENDING-EXPREF PUSH drop
   p 0 EXPRESSION ;

: NUD-MORE ( ^parser ^token lexeme -- action ) {: p:^ k:^ x :}
   x LEXEME-LPAREN LEXEME-EQ if
      p PENDING-PAREN PUSH drop  p 0 EXPRESSION exit
   then
   x LEXEME-BANG LEXEME-EQ if
      p PENDING-NEGATION PUSH drop  p LEXEME-BANG POWER EXPRESSION exit
   then
   x LEXEME-FLATTEN LEXEME-EQ if
      p KIND-PROJECTION  p KIND-FLATTEN p IDENTITY UNARY
      LEXEME-FLATTEN POWER PROJECT exit
   then
   x LEXEME-LBRACKET LEXEME-EQ if p BRACKET-HEAD exit then
   x LEXEME-AMP LEXEME-EQ if p k REFERENCE exit then
   p PARSER-SOURCE @ k s" an expression" TOKEN-REJECT ;

\ Reads the token that starts an expression.
: NUD ( ^parser -- action ) {: p:^ :}
   p 0 TOKEN {: k:^ :}
   k TOKEN-LEXEME @ {: x :}
   p ADVANCE
   x LEXEME-NAME LEXEME-EQ if p p k LOOKUP GIVE exit then
   x LEXEME-QUOTED LEXEME-EQ if p k QUOTED exit then
   x LEXEME-LITERAL LEXEME-EQ  x LEXEME-RAW LEXEME-EQ  or if
      p p k LITERAL GIVE exit
   then
   x LEXEME-AT-SIGN LEXEME-EQ if p p IDENTITY GIVE exit then
   x LEXEME-STAR LEXEME-EQ if p STAR-HEAD exit then
   x LEXEME-FILTER LEXEME-EQ if p p IDENTITY CONDITION exit then
   x LEXEME-LBRACE LEXEME-EQ if p MULTI-HASH exit then
   p k x NUD-MORE ;

\ ---- led ------------------------------------------------------------------

\ A binary operator of kind k over the node, the current token.
: INFIX ( ^parser ^node kind -- action ) {: p:^ left:^ k :}
   p 0 TOKEN {: op:^ :}
   p ADVANCE
   p PENDING-BINARY left PUSH-LEFT {: f:^ :}
   k f FRAME-KIND !
   op TOKEN-RELATION @ f FRAME-RELATION !
   op TOKEN-OFFSET @ f FRAME-OFFSET !
   p op TOKEN-LEXEME @ POWER EXPRESSION ;

\ A dot after the node, read: a projection of an object's values at `.*`.
: DOT ( ^parser ^node -- action ) {: p:^ left:^ :}
   p LEXEME-STAR ON? if
      p ADVANCE  p KIND-VALUES left LEXEME-DOT POWER PROJECT exit
   then
   p PENDING-BINARY left PUSH-LEFT FRAME-KIND KIND-CHAIN swap !
   p LEXEME-DOT POWER DOT-RIGHT ;

\ ---- calls ----------------------------------------------------------------

\ The frame's node, its elements joined, delivered.
: CLOSE-LIST ( ^parser ^frame -- action ) {: p:^ f:^ :}
   p ADVANCE  p POP  p f FRAME-LEFT @ GIVE ;

: BUILTIN@ ( ^frame -- builtin ) FRAME-LEFT @ NODE-BUILTIN @ ;

\ The text e, then what the call's function takes: `2 arguments to
\ ends_with`, `at least 1 argument to merge`; in the scratch arena.
: TAKES$ ( ^parser builtin str -- str ) {: p:^ b e:str :}
   p PARSER-SOURCE @ NEW-BYTES {: out:^ :}
   e out VEC:APPEND
   b VARIADIC? if s" at least " out VEC:APPEND then
   b ARITY {: n:n :}
   n FMT:INT$ out VEC:APPEND
   n 1 = if s"  argument to " else s"  arguments to " then out VEC:APPEND
   b NAME$ out VEC:APPEND
   out VEC:BYTES ;

\ Faults at the call's ) when it has fewer arguments than its function
\ takes, then closes it.
: CLOSE-CALL ( ^parser ^frame -- action ) {: p:^ f:^ :}
   f BUILTIN@ {: b :}
   f FRAME-COUNT @ b ARITY < if
      p p 0 TOKEN E-INVALID-ARITY  p b s" " TAKES$  FAULT
   then
   p f CLOSE-LIST ;

\ Faults at a comma after as many arguments as the call's function takes,
\ when it takes no more.
: FULL-CALL ( ^parser ^frame -- ) {: p:^ f:^ :}
   f BUILTIN@ {: b :}
   p LEXEME-COMMA ON?  b VARIADIC? 0= and
   f FRAME-COUNT @ b ARITY >= and if
      p p 0 TOKEN E-INVALID-ARITY  p b s" ) after " TAKES$  FAULT
   then ;

\ A ( after the node, a function's name. An unknown name faults at the
\ name, before any token of the call could fault for its arguments' count:
\ only the first fault is kept, so an unknown function's is.
: CALL ( ^parser ^node -- action ) {: p:^ left:^ :}
   left NODE-KIND @ KIND-LOOKUP KIND-EQ 0= if
      p s" a function's name before (" SYNTAX
   then
   p -1 TOKEN {: name:^ :}
   p ADVANCE
   p KIND-FUNCTION NEW-NODE {: nd:^ :}
   left NODE-NAME @ nd NODE-NAME !
   name TOKEN-OFFSET @ nd NODE-OFFSET !
   left NODE-NAME @ NAMED MATCH option
      none OF p name E-UNKNOWN-FUNCTION s" a JMESPath function" FAULT ENDOF
      some OF nd NODE-BUILTIN ! ENDOF
   ;MATCH
   p PENDING-CALL nd PUSH-LEFT {: f:^ :}
   p LEXEME-RPAREN ON? if p f CLOSE-CALL exit then
   p 0 EXPRESSION ;

: LED-MORE ( ^parser ^node lexeme -- action ) {: p:^ left:^ x :}
   x LEXEME-LPAREN LEXEME-EQ if p left CALL exit then
   x LEXEME-FILTER LEXEME-EQ if p ADVANCE p left CONDITION exit then
   x LEXEME-FLATTEN LEXEME-EQ if
      p ADVANCE
      p KIND-PROJECTION  p KIND-FLATTEN left UNARY
      LEXEME-FLATTEN POWER PROJECT exit
   then
   x LEXEME-LBRACKET LEXEME-EQ if p ADVANCE p left BRACKET exit then
   p s" an operator or the end of the expression" SYNTAX ;

\ Applies the current token, an operator, to the node.
: LED ( ^parser ^node -- action ) {: p:^ left:^ :}
   p 0 PEEK {: x :}
   x LEXEME-DOT LEXEME-EQ if p ADVANCE p left DOT exit then
   x LEXEME-PIPE LEXEME-EQ if p left KIND-CHAIN INFIX exit then
   x LEXEME-PIPES LEXEME-EQ if p left KIND-EITHER INFIX exit then
   x LEXEME-AMPS LEXEME-EQ if p left KIND-BOTH INFIX exit then
   x LEXEME-COMPARE LEXEME-EQ if p left KIND-COMPARE INFIX exit then
   p left x LED-MORE ;

\ ---- deliver --------------------------------------------------------------

: CLOSE-BINARY ( ^parser ^frame ^node -- action ) {: p:^ f:^ nd:^ :}
   p POP
   p f FRAME-KIND @ f FRAME-LEFT @ nd BINARY {: made:^ :}
   f FRAME-RELATION @ made NODE-RELATION !
   f FRAME-OFFSET @ made NODE-OFFSET !
   p made GIVE ;

: LIST-ITEM ( ^parser ^frame ^node -- action ) {: p:^ f:^ nd:^ :}
   f nd JOIN
   p LEXEME-RBRACKET ON? if p f CLOSE-LIST exit then
   p LEXEME-COMMA s" , or ] after an element" EXPECT
   p 0 EXPRESSION ;

\ The keys of the frame's pairs, in the scratch arena.
: PAIR-KEYS ( ^parser ^frame -- ^VEC:vector<str> ) {: p:^ f:^ :}
   p PARSER-SOURCE @ SOURCE-SCRATCH @ ARENA:ALLOCATOR
   0 [type] str VEC:NEW {: keys:^ :}
   f FRAME-LEFT @ NODE-FIRST @ begin dup NULL-PTR <> while
      dup NODE-NAME @ keys VEC:PUSH !  NODE-NEXT @
   repeat drop
   keys ;

\ Pair q, the i-th, given last, LATEST's answer: the key's first pair
\ takes the result of the key's last, and the others are hidden. At the
\ first, the last's own entry turns -1, which the key's later pairs find.
: TAKE ( ^node ^VEC:vector<n> n -- ) {: q:^ last:^ i:n :}
   last i VEC:AT @ {: w:n :}
   w q NODE-LATEST !
   w 0< if true q NODE-HIDDEN ! exit then
   last w VEC:AT {: lw:^ :}
   lw @ 0< q NODE-HIDDEN !
   -1 lw ! ;

\ Hides every pair but its key's first, which keeps the key's place in
\ the hash and takes its last pair's result, then closes the hash.
: CLOSE-HASH ( ^parser ^frame -- action ) {: p:^ f:^ :}
   p PARSER-SOURCE @ SOURCE-SCRATCH @ ARENA:ALLOCATOR
   p f PAIR-KEYS  LATEST {: last:^ :}
   f FRAME-LEFT @ NODE-FIRST @  0
   begin over NULL-PTR <> while
      {: q:^ i:n :}
      q last i TAKE
      q NODE-NEXT @  i 1+
   repeat drop drop
   p f CLOSE-LIST ;

: HASH-ITEM ( ^parser ^frame ^node -- action ) {: p:^ f:^ nd:^ :}
   nd f FRAME-LAST @ NODE-A !
   p LEXEME-RBRACE ON? if p f CLOSE-HASH exit then
   p LEXEME-COMMA s" , or } after a value" EXPECT
   p f PAIR
   p 0 EXPRESSION ;

: CALL-ITEM ( ^parser ^frame ^node -- action ) {: p:^ f:^ nd:^ :}
   f nd JOIN
   p LEXEME-RPAREN ON? if p f CLOSE-CALL exit then
   p f FULL-CALL
   p LEXEME-COMMA s" , or ) after an argument" EXPECT
   p 0 EXPRESSION ;

\ After the condition: what the filter runs on each element it keeps.
: CONDITION-ITEM ( ^parser ^frame ^node -- action ) {: p:^ f:^ nd:^ :}
   nd f FRAME-COND !
   p LEXEME-RBRACKET s" ] after a filter's condition" EXPECT
   PENDING-FILTER f FRAME-PENDING !
   p LEXEME-FLATTEN ON? if p p IDENTITY GIVE exit then
   p LEXEME-FILTER POWER PROJECTED ;

: FILTER-ITEM ( ^parser ^frame ^node -- action ) {: p:^ f:^ nd:^ :}
   p POP
   p KIND-FILTER f FRAME-LEFT @ nd BINARY {: made:^ :}
   f FRAME-COND @ made NODE-C !
   p made GIVE ;

: UNARY-ITEM ( ^parser kind ^node -- action ) {: p:^ k nd:^ :}
   p POP  p p k nd UNARY GIVE ;

: PAREN-ITEM ( ^parser ^node -- action ) {: p:^ nd:^ :}
   p LEXEME-RPAREN s" ) after an expression" EXPECT
   p POP  p nd GIVE ;

\ Hands the node just made to the frame on top.
: DELIVER ( ^parser -- action ) {: p:^ :}
   p PARSER-TOP @ {: f:^ :}
   p PARSER-NODE @ {: nd:^ :}
   f FRAME-PENDING @ MATCH pending
      expression OF nd f FRAME-LEFT ! ACTION-OPERATOR ENDOF
      negation OF p KIND-NEGATION nd UNARY-ITEM ENDOF
      paren OF p nd PAREN-ITEM ENDOF
      binary OF p f nd CLOSE-BINARY ENDOF
      multi-list OF p f nd LIST-ITEM ENDOF
      multi-hash OF p f nd HASH-ITEM ENDOF
      call OF p f nd CALL-ITEM ENDOF
      condition OF p f nd CONDITION-ITEM ENDOF
      filter OF p f nd FILTER-ITEM ENDOF
      expref OF p KIND-EXPREF nd UNARY-ITEM ENDOF
      root OF ACTION-DONE ENDOF
   ;MATCH ;

\ At an expression's frame: the next token as its operator, or the frame's
\ node to the frame below.
: OPERATOR ( ^parser -- action ) {: p:^ :}
   p PARSER-TOP @ {: f:^ :}
   f FRAME-POWER @  p 0 PEEK POWER < if p f FRAME-LEFT @ LED exit then
   p POP
   p f FRAME-LEFT @ GIVE ;

: STEP ( ^parser action -- action ) {: p:^ a :}
   a MATCH action
      nud OF p NUD ENDOF
      deliver OF p DELIVER ENDOF
      operator OF p OPERATOR ENDOF
      done OF ACTION-DONE ENDOF
   ;MATCH ;

: PARSE-ALL ( ^parser -- ) {: p:^ :}
   p PENDING-ROOT PUSH drop
   p 0 EXPRESSION
   begin dup ACTION-DONE ACTION-EQ 0= while p swap STEP repeat drop
   p LEXEME-EOF ON? 0= if
      p s" an operator or the end of the expression" SYNTAX
   then
   p PARSER-FAULT @ {: k:^ :}
   k NULL-PTR = if exit then
   p PARSER-SOURCE @ k TOKEN-OFFSET @ k TOKEN-LEN @
   p PARSER-EXPECTED @ p PARSER-CODE @ FAIL ;

: BUILD ( ^ARENA:arena str ^ARENA:arena -- expr ) {: sc:^ t:str a:^ :}
   sc PARSERS-NEW {: p:^ :}
   t a sc LEX p PARSER-SOURCE !
   p PARSE-ALL
   p PARSER-NODE @ EXPR-MAKE ;

public

\ The expression's tree in the arena, which owns it: nodes, names and
\ literal values; it borrows nothing from the text. A text that is not
\ JMESPath throws E-SYNTAX; a slice step of 0 E-INVALID-VALUE; a call of a
\ function JMESPath lacks E-UNKNOWN-FUNCTION; a call with a count of
\ arguments its function does not take E-INVALID-ARITY. Each states `at N:
\ expected X, found Y` through REASON, N the byte offset of Y.
: COMPILE ( str ^ARENA:arena -- expr ) {: t:str a:^ :}
   [: t a BUILD ;] ARENA:WITH ;

;package
