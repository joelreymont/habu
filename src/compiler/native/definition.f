\ definition.f - the compiler-neutral step around one pending definition's
\ lowering: staging, the checker scan and verdict, name and arity checks,
\ publication by kind, the pending callback stub, and retraction on rejection.
\ src/habu/t0.f calls it on every target.

require src/core/exit-status.f
require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/habu/boot-cells.f
require src/habu/layout.f
require src/habu/xref.f
require src/compiler/workspace.f
require src/core/checker.f
require src/core/check-walk.f
require src/core/check-hook.f
require src/compiler/native/checker-owner.f
require src/compiler/native/dict.f
require src/compiler/native/emission.f
require src/compiler/native/publish.f
require src/compiler/native/does-frame.f
require src/compiler/native/callback-stub.f

package NDEFINITION

public

\ Everything the run needs, parked in cells: the whole run is one quotation under catch (compiler.f RUN).
0 CWORK-VARIABLE M-VERDICT n                   \ the verdict the recorded scan reached
0 CWORK-VARIABLE M-SIG-REJECTED bool           \ the checker rejected a TRUSTED: definition's signature
0 CWORK-VARIABLE M-DOES n                      \ byte split after `does> `, or zero
0 CWORK-VARIABLE M-DOES-SIG ^u8
0 CWORK-VARIABLE M-DOES-SIG-U n
0 CWORK-VARIABLE M-DOES-MADE n                 \ the created effect the clause certified, offset+1, or zero
0 CWORK-VARIABLE M-FIXED-VAL n                  \ the pending definer's value or dispatch cell
0 CWORK-VARIABLE M-OPEN n                      \ a compilation is running

\ The bytes from a `does>` keyword's start to its clause: the keyword and the
\ blank M-DOES points just past.
6 constant DOES-SPAN

\ The definition's name is its source spelling, whole, which stays put until the
\ next definition is recorded: no copy that a longer name could run past.
0 CWORK-VARIABLE NAME-A ^u8
0 CWORK-VARIABLE NAME-U n

private

EXPORT BOOT:data-base
EXPORT CHECK:CLOSER-ARM
EXPORT CHECK:TRUST-DECLARED
EXPORT CHECK:TRUST-REJECTED
EXPORT CHECK:CHECK-UNJUDGED!
EXPORT CHECK:CHECK-DOES-DIN-CELLS
EXPORT CHECK:CHECK-DOES-DOUT-CELLS
EXPORT CHECK:CHECK-UNRECORDED-DIN
EXPORT CHECK:CHECK-UNRECORDED-DOUT
EXPORT CHECK:MADE-TEXT

0 CWORK-VARIABLE M-SRC ^u8
0 CWORK-VARIABLE M-SRC-U n
0 CWORK-VARIABLE M-STORE-END n                 \ where the checker store ended at STAGE-UNIT
0 CWORK-VARIABLE M-HEAD-RECOVERY bool          \ a split definition's head bound a recovery record
-1 CWORK-VARIABLE M-CB-SLOT n                   \ -1 outside a callback accessor definition
0 CWORK-VARIABLE M-CB-THUNK n
0 CWORK-VARIABLE M-CB-ENTRY n

public

: SRC$ ( -- str )
   M-SRC @ M-SRC-U @ >str ;

: DOES-BYTE@ ( -- n )
   data-base DOESB-CELL + @ ;

: NAME$ ( -- str )
   NAME-A @ NAME-U @ >str ;

\ A compiler entry reached while a compilation runs would stage one definition
\ over another's state.
: IDLE-CK ( -- )
   M-OPEN @ 0<> if E-COMP-STATE throw then ;

: STUB-PENDING? ( -- bool )
   M-CB-SLOT @ 0 >= ;

\ The next definition is an accessor that owns one anonymous C entry after
\ its ordinary return. The entry is published with that definition's emission.
: CALLBACK-STUB! ( n n -- ) {: k:n thunk:n :}
   IDLE-CK
   STUB-PENDING? if E-COMP-STATE throw then
   k M-CB-SLOT !  thunk M-CB-THUNK !  0 M-CB-ENTRY ! ;

: CALLBACK-STUB@ ( -- n )
   M-CB-ENTRY @ dup 0= if E-COMP-STATE throw then ;

\ A compiler arms NCBSTUB before the accessor's first walk, so each emission
\ carries the stub; STUB-TAKE reads the host's placed entry.
: STUB-ARM ( -- )
   STUB-PENDING? if M-CB-SLOT @ M-CB-THUNK @ NCBSTUB:SET then ;

: STUB-TAKE ( -- )
   STUB-PENDING? if NCBSTUB:ENTRY@ M-CB-ENTRY ! then ;

: STUB-END ( -- )
   -1 M-CB-SLOT ! ;

private

: DOES-SIG-FIELD ( -- ^^u8 )
   data-base TCSIG-A-CELL CELL / ptr-field ;

public

: TRUSTED? ( -- bool )
   data-base TRUSTED-CELL + @ 0<> ;

private

: TRUST-SIG-A-FIELD ( -- ^^u8 )
   data-base TSIG-A-CELL CELL / ptr-field ;

: TRUST-SIG$ ( -- str )
   TRUST-SIG-A-FIELD @  data-base TSIG-U-CELL + @ >str ;

EXPORT CHECK:MULTI-ERR?
\ A multi-error run, whose reader catches E-COMP-RECOVERY and reads on.
: RECOVERING? ( -- bool )
   MULTI-ERR? ;

\ A TRUSTED: body whose tokens were refused stops a load as a rejected `:` body
\ does; a recovering load reads on, and VERDICT-CK abandons the definition.
: CHECK-PARENT ( str -- n )
   {: s:str :}
   TRUSTED? if -1 CHECKER-OWNER:BIND-REGIME!
      s CHECK-UNJUDGED!
      dup 0 =  RECOVERING? 0=  and if EXIT-STATUS:REJECTED throw then
      exit then
   0 CHECKER-OWNER:BIND-REGIME!
   s CHECK:DEFINITION ;

public

: CHECK-SOURCE ( -- n )
   SRC$ CHECK-PARENT ;

private

\ A rejected clause is reported as CHECK:DEFINITION reports a rejected body: the
\ checker's reason, then its reject status, which the run names the
\ definition under. The clause is named by the caller, from its open unit.
: CLAUSE-CK ( n str -- )
   CHECKER-OWNER:DOES-REPORT -1 <> if EXIT-STATUS:REJECTED throw then ;

\ The engine records the split just past the `does> ` it consumed, so a cut
\ that is not just past a `does> ` in this source means the source and the
\ pending definition disagree.
: DOES-CUT-CK ( -- )
   M-SRC @ {: src:^ :}
   M-DOES @ {: cut:n :}
   cut DOES-SPAN < cut M-SRC-U @ > or if E-NFEED-CUT throw then
   src cut DOES-SPAN - +  DOES-SPAN 1-  >str
   s" does>" STR:=CI 0= if E-NFEED-CUT throw then
   src cut 1- + c@ 32 <> if E-NFEED-CUT throw then ;

EXPORT CHECKER-EFFECT-AUTHORITY:RECOVERY-USED?
EXPORT CHECKER-TAPE:ADVANCE

public

\ The `does>` split's head. The caller advances its own record past the
\ `does>` token and checks the clause (CHECK-DOES-CLAUSE).
: CHECK-DOES-HEAD ( -- )
   DOES-CUT-CK
   DOES--FRAME-INPUT:START DOES-FRAME:MOVE
   M-DOES @ {: cut:n :}
   M-SRC @ cut DOES-SPAN - >str CHECK-PARENT
   drop
   \ The clause's scan clears the checker's recovery flag, so keep the head's.
   RECOVERY-USED? M-HEAD-RECOVERY !
   DOES--FRAME-INPUT:HEAD DOES-FRAME:MOVE ;

\ The `does>` clause of the unit ns after head verdict n; ADVANCE steps past `does>`. In a
\ recovering load a clause rejected with a record answers 0, so the definer is reported once.
: CHECK-DOES-CLAUSE ( n str -- n )
   {: head:n ns:str :}
   head -1 <>  TRUSTED? 0=  head 0 =  or  and if head exit then
   ADVANCE
   M-DOES @ {: cut:n :}
   M-SRC @ cut +  M-SRC-U @ cut -  >str {: c:str :}
   c CLOSER-ARM
   c  M-DOES-SIG @ M-DOES-SIG-U @ >str  ns
   CHECKER-OWNER:DOES-CHECK {: v:n eff:n :}
   RECOVERING? v 0 = v 1 = or and if v ns CHECKER-OWNER:DOES-REPORT drop 0 exit then
   v ns CLAUSE-CK
   CHECK-DOES-DIN-CELLS 0 <  CHECK-DOES-DOUT-CELLS 0 <  or if E-COMP-ARITY throw then
   eff M-DOES-MADE !
   eff DOES-FRAME:CLAUSE
   -1 ;

public

\ The facts text a does> patch gives each made word: the certified clause's
\ created effect with its measured facts. No signature, no text.
: DOES-TEXT ( -- str )
   M-DOES-SIG-U @ 0= if s" " exit then
   M-DOES-MADE @ {: made:n :}
   made 0= if E-COMP-STATE throw then
   made MADE-TEXT 0= if E-COMP-STATE throw then ;

\ A TRUSTED: definition's signature, which no scan certified, and whether the
\ checker rejected it. Run once the scan has recorded the name's exact spelling
\ from the tape: the pending dictionary record holds only a qualified name's
\ tail.
: DECLARE-SIG ( -- bool )
   TRUSTED? 0= if false exit then
   NAME$ TRUST-SIG$ TRUST-DECLARED ;

private

EXPORT CHECK:CHECKER-RETRACT-RECORDS
EXPORT CHECK:CHECKER-RECORDS-END

public

\ A recovering reader takes E-COMP-RECOVERY for a rejected or uncheckable body,
\ a recovery-record binding, or a rejected TRUSTED: signature or body.
: VERDICT-CK ( -- )
   TRUSTED? 0= M-DOES @ 0<> or  M-VERDICT @ 0 = or if M-VERDICT @ -1 <> if
      M-VERDICT @ 0 = M-VERDICT @ 1 = or if
         RECOVERING? if E-COMP-RECOVERY throw then
      then
      E-COMP-VERDICT throw
   then then
   RECOVERING? if
      RECOVERY-USED? M-HEAD-RECOVERY @ or
      if E-COMP-RECOVERY throw then
      M-SIG-REJECTED @ if E-COMP-RECOVERY throw then
   then ;

private

\ ---- which word the source published -----------------------------------------
\ The pending record is the unpublished slot the count still points at, which is
\ exactly the slot publish.f will commit.
: REC-INDEX ( -- n )
   ndict@ ;

EXPORT CHECKER-RESOLVE:HEAD-RECORD

: QUALIFIED-RECORD-NAME? ( ^n str n -- bool )
   {: rec:^ s:str split:n :}
   s STR:DATA split 1+ ZPTR+  s STR:LEN split - 1-  >str {: tail:str :}
   rec tail XREF-MATCH? 0= if false exit then
   s STR:DATA split >str HEAD-RECORD MATCH nullable
      none OF false ENDOF
      some OF XREF-PKG-PUBLIC  rec XREF-WORDLIST  = ENDOF
   ;MATCH ;

: RECORD-NAME? ( ^n str -- bool )
   {: rec:^ s:str :}
   s XREF-QUAL-INDEX {: split:n :}
   split 0 < if rec s XREF-MATCH? exit then
   rec s split QUALIFIED-RECORD-NAME? ;

\ The compiler owns one pending record, so the dictionary count must not move.
: PUBLISHED-NONE ( n -- ) {: before:n :}
   ndict@ before <> if E-COMP-NAME throw then ;

public

: SOURCE-PUBLICATION-CK ( n -- ) {: before:n :}
   before PUBLISHED-NONE ;

\ The tape chose the pending name before a later tentative record could overwrite
\ its slot. An ordinary record stores a bare tail even when the source token was
\ qualified, so that spelling also has to name the namespace whose public WID
\ owns the record. Matching only the tail would let another package impersonate
\ this definition.
: RECORD-NAME-CK ( -- )
   REC-INDEX XREF-REC  NAME$  RECORD-NAME? 0= if
      E-COMP-NAME throw
   then ;

\ ---- what the definition takes and leaves ------------------------------------
\ The arity is asked with the definition's source spelling, NAME$: bare for an
\ author's private definition, qualified when a public definition names a
\ different wordlist. A TRUSTED: effect is registered under that same spelling.
\
\ ARITY-NONE is rejected here. Only a definition with no recordable
\ declaration reaches the rejection (no signature, an unparsable one, or one with
\ a scope scheme): CHECK:DEFINITION has rejected every uncertified body. After a
\ certified scan nothing reaches it either: a package opened and closed by the source is
\ E-COMP-NAME, an unsigned body answers its inferred effect, and one whose
\ effect is unrecorded (W-EFFECT-NOT-RECORDED) answers the checker's
\ unrecorded input and output cells; no checker record carries them for callers.
: ARITY-CK ( -- )
   NAME$ NDICT:SPELL-ARITY drop NDICT:ARITY-NONE <> if exit then
   CHECK-UNRECORDED-DIN 0 <  CHECK-UNRECORDED-DOUT 0 <  or
   if E-COMP-ARITY throw then ;

private

\ ---- publication and rejection -------------------------------------------------
\ Drops a rejected definition's checker records from M-STORE-END on, or its
\ does> frame, so a redefinition is no duplicate.
: RETRACT ( -- )
   M-DOES @ 0<> if DOES--FRAME-INPUT:FAIL DOES-FRAME:MOVE exit then
   M-STORE-END @ CHECKER-RETRACT-RECORDS ;

EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
TKA-CELL RESERVED-PTR-U8-CELL READ-AT

\ The word record r names, or the code at xt for no record (r is -1), written
\ into the open record.
: CALLEE. ( n n -- ) {: r:n xt:n :}
   r 0 < if s" the code at " REJECTION:EMIT-STR  xt REJECTION:EMIT-N exit then
   96 REJECTION:EMIT1  r XREF-REC XREF-NAME$ REJECTION:EMIT-STR  96 REJECTION:EMIT1 ;

public

\ The target word entering at xt has no host code: a cross-build's host routine
\ for it ends here. No reader can move a library's word to a `host` section.
: TARGET-ERROR ( n -- )
   {: xt:n :}
   xt XREF:ENTRY-REC {: r:n :}
   s" E-TARGET-WORD" REJECTION:OPEN
   s" a build cannot run " REJECTION:EMIT-STR
   r 0 >= if s" target word " REJECTION:EMIT-STR then
   r xt CALLEE.
   SRCLOC:TOKEN$ >str REJECTION:AT
   s" runs a target word" REJECTION:EMIT-STR
   r 0 >= if
      REJECTION:HELP
      s" call " REJECTION:EMIT-STR  r xt CALLEE.
      s"  only inside a definition the target runs; a word of the program's own"
      REJECTION:EMIT-STR
      s"  that the build must run goes in a `host` section" REJECTION:EMIT-STR
   then
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The `;` that ends the definition: the token the engine read last, whose
\ address in the input places a rejection there on its line.
: CLOSE$ ( -- str ) READ-AT @ data-base TKL-CELL + @ >str ;

\ Rolls back a unit whose compile ended with code rc, and throws nothing: the
\ compile throws rc in its catch's own unit, which keeps a carried record.
: SETTLE-UNIT ( n -- )
   {: rc:n :}
   rc E-COMP-RECOVERY = if
      \ A withheld definer whose unit gave it no record to mark is rolled back.
      M-DOES @ 0<> if
         M-STORE-END @ DOES-FRAME:MADE? 0= if
            DOES--FRAME-INPUT:FAIL DOES-FRAME:MOVE exit
         then
      else
         TRUSTED? if NAME$ TRUST-REJECTED then
      then
      DOES--FRAME-INPUT:WITHHELD DOES-FRAME:MOVE exit
   then
   rc 0 <> if RETRACT then ;

: STAGE-UNIT ( str -- )
   {: ss:str :}
   0 CHECKER-OWNER:BIND-REGIME!
   ss STR:DATA M-SRC ! ss STR:LEN M-SRC-U !
   0 M-VERDICT !
   false M-SIG-REJECTED !
   CHECKER-RECORDS-END M-STORE-END !
   DOES-BYTE@ M-DOES !
   DOES-SIG-FIELD @ M-DOES-SIG !
   data-base TCSIG-U-CELL + @ M-DOES-SIG-U !
   0 M-DOES-MADE !
   false M-HEAD-RECOVERY !
   0 M-FIXED-VAL !
   0 NAME-U ! ;

seal-package

;package
