\ effect.f - the type and effect values a definer builds a definition from: a
\ type is a schema node, an effect a type whose node is a quotation, its
\ inputs and outputs deepest first, and `define-word` opens a definition from a
\ name and an effect; KEYWORD, OPERAND, TYPE-ITEM, CALL, LOCAL and LOCAL@
\ append its items. VARIABLE-OF declares a variable of a type.
\ Each word asks the running engine's checker: in a build a definer is the
\ tree's copy, whose checker certifies nothing, and a node only the checker
\ that certifies made can reach it. The nodes are transient: they end with
\ the file that built them.

package EFFECT
EXPORT BOOT:data-base
EXPORT PROVIDED-XT:TYPE-OP
EXPORT PROVIDED-XT:ITEM-RUN
EXPORT PROVIDED-XT:VARIABLE-RUN
EXPORT PROVIDED-XT:DEFINE-RUN

CAST: >TYPE ( n -- type )
CAST: TYPE>N ( type -- n )

: OP ( n n n -- type ) TYPE-OP >TYPE ;

public

: N ( -- type ) TYPE-OP-ABI:INT 0 0 OP ;

\ The built-in type the spelling names (`n`, `u8`), else the family it names as
\ source where the definer runs would, over fresh parameters; else rejected.
: NAMED ( str -- type ) {: s:str :}
   TYPE-OP-ABI:NAMED s STR:DATA NULL-PTR - s STR:LEN OP ;

\ The one type the text spells (`^u8`, `nullable<u8>`), read as a declaration
\ where the definer runs reads it; a letter is rejected.
: READ-TYPE ( str -- type ) {: s:str :}
   TYPE-OP-ABI:READ s STR:DATA NULL-PTR - s STR:LEN OP ;

: PTR ( type -- type ) {: t:type :}
   TYPE-OP-ABI:PTR t TYPE>N 0 OP ;

\ The effect with no inputs and no outputs.
: EMPTY ( -- type ) TYPE-OP-ABI:EFFECT 0 0 OP ;

\ Effect E with T as its new top input.
: IN ( type type -- type ) {: e:type t:type :}
   TYPE-OP-ABI:IN e TYPE>N t TYPE>N OP ;

\ Effect E with T as its new top output.
: OUT ( type type -- type ) {: e:type t:type :}
   TYPE-OP-ABI:OUT e TYPE>N t TYPE>N OP ;

\ Appends the keyword the string spells (`match`, `of`, `begin`).
: KEYWORD ( str -- ) 0 ITEM-ABI:KEYWORD ITEM-RUN ;

\ Appends an operand: the variant name an `of` arm or a `construct` takes.
: OPERAND ( str -- ) 0 ITEM-ABI:OPERAND ITEM-RUN ;

\ Appends type T, shown in the listing as the string spells it.
: TYPE-ITEM ( str type -- ) TYPE>N ITEM-ABI:TYPE ITEM-RUN ;

\ Appends a call of the word the name binds where the definer runs.
: CALL ( str -- ) 0 ITEM-ABI:CALL ITEM-RUN ;

\ Appends a local of type T to the open `{:` group and answers its index,
\ which counts the locals the definition declared before it.
: LOCAL ( type -- n ) {: t:type :}
   data-base BODY-ITEMS:LOCALS-CELL + @ {: i:n :}
   s" EFFECT:LOCAL" t TYPE>N ITEM-ABI:LOCAL ITEM-RUN
   i ;

\ Appends a read of the local whose index LOCAL answered.
: LOCAL@ ( n -- ) {: i:n :}
   s" EFFECT:LOCAL@" i ITEM-ABI:LOCAL-REF ITEM-RUN ;

\ Declares the variable the string names, holding one T, as
\ TYPED-VARIABLE does.
: VARIABLE-OF ( str type -- ) {: t:type :}
   t TYPE>N VARIABLE-RUN ;

global
\ A definer's opener: the definition the string names, with effect E, in the
\ running engine.
: define-word ( str type -- ) {: e:type :}
   e TYPE>N DEFINE-RUN ;

;package
