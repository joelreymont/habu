\ check/number.f - NUMBER owns a token's number class. A literal read as a
\ name, or a name read as a number, would give the token the wrong class.
\ Loads before checker.f, where RES-TRUE is defined, so the class scan uses
\ the same bools here.

package CHECK
private
package NUMBER

public
: DIGIT? {: c :} c 47 > c 58 < and ;
private

: HEXD? {: c :} c DIGIT?  c 96 > c 103 < and or  c 64 > c 71 < and or ;

\ The same answers CHECK:RES-TRUE and CHECK:RES-FALSE give, which this file
\ loads before.
: RES-TRUE ( -- bool )
   0 0= ;

: RES-FALSE ( -- bool )
   0 0= 0= ;

\ A token's number class: NUM-INT for an int literal, d+ | -d+ | $h+ | -$h+
\ (the engine's number tokens); NUM-REAL for a float literal, -?d*.d+ alone; else
\ NUM-NONE. A decimal out of range keeps its shape, so it stays a number.
public
0 constant NUM-NONE
1 constant NUM-INT
2 constant NUM-REAL
private

\ The first index at or past i whose byte is no digit, hex ones when hex.
: DIGITS-END ( ^u8 n n bool -- n ) {: a:^ u:n i:n hex:bool :}
   i BEGIN dup u < WHILE
      dup a + c@  hex IF HEXD? ELSE DIGIT? THEN  0= IF EXIT THEN
      1 +
   REPEAT ;

\ Whether the bytes from i to the end are one or more digits.
: DIGITS-TAIL? ( ^u8 n n bool -- bool ) {: a:^ u:n i:n hex:bool :}
   i u <  a u i hex DIGITS-END u =  and ;

\ One scan, which stops at the first byte no number has there.
public
: NUM-CLASS ( str -- n ) {: s:str :}
   s STR:DATA s STR:LEN {: a u :}
   u 0 > IF a c@ 45 = IF 1 ELSE 0 THEN ELSE 0 THEN {: i :}
   i u < 0= IF NUM-NONE EXIT THEN
   a i + c@ 36 = IF
      a u i 1 + RES-TRUE DIGITS-TAIL? IF NUM-INT ELSE NUM-NONE THEN EXIT
   THEN
   a u i RES-FALSE DIGITS-END {: e :}
   e u = IF NUM-INT EXIT THEN
   a e + c@ 46 <> IF NUM-NONE EXIT THEN
   a u e 1 + RES-FALSE DIGITS-TAIL? IF NUM-REAL ELSE NUM-NONE THEN ;
private

;package
;package
