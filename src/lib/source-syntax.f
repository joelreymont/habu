\ Pure source token classes shared by the loader and the interpreter's reader.
\ STORAGE CLASS. CALLER-OWNED: pure predicates over the caller's bytes; no
\ module state.
require src/lib/string.f

package SOURCE-SYNTAX
public

: PARSING-KEYWORD? ( str -- bool ) {: s:str :}
   s s" char" STR:=CI if STR:TRUE exit then
   s s" [char]" STR:=CI if STR:TRUE exit then
   s s" '" STR:= if STR:TRUE exit then
   s s" [']" STR:= ;

\ In a body only the bracketed keywords and `postpone` parse, once no live
\ local claims the token; `char` and `'` there are names.
: BODY-PARSING-KEYWORD? ( str -- bool ) {: s:str :}
   s s" [char]" STR:=CI if STR:TRUE exit then
   s s" postpone" STR:=CI if STR:TRUE exit then
   s s" [']" STR:= ;

\ The engine opens a definition body at these.
: BODY-OPENER? ( str -- bool ) {: s:str :}
   s s" :" STR:= if STR:TRUE exit then
   s s" TRUSTED:" STR:=CI if STR:TRUE exit then
   s s" kernel:" STR:=CI ;

\ Keywords only while the engine interprets: in a body `create` is a call and
\ the others are undefined, so a scanner asks these outside a definition.
: DEFINER-KEYWORD? ( str -- bool ) {: s:str :}
   s s" cast:" STR:=CI if STR:TRUE exit then
   s s" linear:" STR:=CI if STR:TRUE exit then
   s s" defer" STR:=CI if STR:TRUE exit then
   s s" create" STR:=CI if STR:TRUE exit then
   s s" variable" STR:=CI if STR:TRUE exit then
   s s" constant" STR:=CI ;

private
EXPORT CHECKER-RESOLVE:KEYWORD-ID
EXPORT CHECKER-RESOLVE:BLOCK-OPENER-ID?
EXPORT CHECKER-RESOLVE:BLOCK-CLOSER-ID?

public
\ Block tokens alter local lifetime only after byte-exact local lookup.
: BLOCK-OPENER? ( str -- bool )
   KEYWORD-ID BLOCK-OPENER-ID? ;

: BLOCK-CLOSER? ( str -- bool )
   KEYWORD-ID BLOCK-CLOSER-ID? ;

: ENTRY-OPENER? ( str -- bool ) {: s:str :}
   s s" EPRIM:" STR:=CI if STR:TRUE exit then
   s s" EPPRIM:" STR:=CI ;

\ Both closers write the open entry, so either ends an entry of either family.
: ENTRY-CLOSER? ( str -- bool ) {: s:str :}
   s s" EPRIM;" STR:=CI if STR:TRUE exit then
   s s" ECLOSE-PRIVATE" STR:=CI ;

: ENTRY-ATOM? ( str -- bool ) {: s:str :}
   s STR:LEN 3 >= if s STR:DATA 3 >str s" PE-" STR:=CI if STR:TRUE exit then then
   s STR:LEN 4 >= if s STR:DATA 4 >str s" ;PE-" STR:=CI if STR:TRUE exit then then
   s s" ETRUSTED-ONLY" STR:=CI if STR:TRUE exit then
   s s" EIMMEDIATE" STR:=CI if STR:TRUE exit then
   s s" EFIXED-ABI" STR:=CI ;

: ENTRY-REF? ( str -- bool ) s" REF" STR:=CI ;

;package
