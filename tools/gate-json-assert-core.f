\ gate-json-assert-core.f - native JSON assertion library for gate tests.

require src/lib/error.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/json.f
require src/core/exit-status.f
require src/lib/adt/option.f
require src/lib/json/value.f

TYPED-VARIABLE GJA-STR-V nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE GJA-LINE-A nullable<VEC:vector<str>> SCRATCH-ONLY   \ the captured lines

variable GJA-LINE#
variable GJA-LS
variable GJA-LX

: GJA-TRUE ( -- bool )
   0 0= ;

: GJA-FAIL ( str -- )
   EXIT-STATUS:FAILURE die ;

\ The vector is made by the first line stored.
: GJA-LINE! ( str n -- )
   {: s:str k :}
   GJA-LINE-A @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] str VEC:NEW dup NULLABLE:SOME GJA-LINE-A ! ENDOF
      some OF ENDOF
   ;MATCH {: v:^ :}
   v k 1+ VEC:ENSURE-N
   s v k VEC:AT ! ;

\ Empty before any line is stored.
: GJA-LINE$ ( n -- str )
   {: k :}
   GJA-LINE-A @ MATCH nullable
      none OF s" " ENDOF
      some OF k VEC:AT @ ENDOF
   ;MATCH ;

: GJA-LINE-A@ ( n -- ^u8 )
   GJA-LINE$ STR:DATA ;

: GJA-LINE+ ( str -- )
   {: s:str :}
   s STR:LEN dup 0 > IF
      s STR:DATA over + 1- c@ 13 = IF 1- THEN
   THEN
   s STR:DATA swap >str GJA-LINE# @ GJA-LINE!
   GJA-LINE# @ 1+ GJA-LINE# ! ;

: GJA-SPLIT-LINES ( str -- )
   {: s:str :}
   0 GJA-LINE# !
   GJA-LINE-A @ MATCH nullable
      none OF ENDOF
      some OF 0 VEC:RESIZE ENDOF
   ;MATCH
   0 GJA-LS !
   0 GJA-LX !
   begin GJA-LX @ s STR:LEN < while
      s STR:DATA GJA-LX @ + c@ 10 = IF
         s STR:DATA GJA-LS @ + GJA-LX @ GJA-LS @ - >str GJA-LINE+
         GJA-LX @ 1+ GJA-LS !
      THEN
      GJA-LX @ 1+ GJA-LX !
   repeat
   GJA-LS @ s STR:LEN < IF
      s STR:DATA GJA-LS @ + s STR:LEN GJA-LS @ - >str GJA-LINE+
   THEN ;

\ The line's value; a malformed line throws the reader's code and a member
\ name repeated anywhere in it, a notes label among them, E-MEMBER.
: GJA-PARSE ( str -- JSON:value )
   JSON:PARSE ;

: GJA-FIELD? ( JSON:value str -- JSON:value bool )
   {: value key:str :}
   value key JSON:FIND MATCH option
      none OF value false ENDOF
      some OF true ENDOF
   ;MATCH ;

: GJA-REQ ( JSON:value str -- JSON:value )
   GJA-FIELD? 0= if drop s" missing JSON field" GJA-FAIL then ;

: GJA-OBJ ( JSON:value -- )
   JSON:OBJECT? 0= IF s" expected JSON object" GJA-FAIL THEN ;

: GJA-INT ( JSON:value -- n )
   {: value :}
   value JSON:INTEGER? 0= if s" expected JSON integer" GJA-FAIL then
   value JSON:>N {: n:n :}
   n 0 < if s" expected unsigned JSON integer" GJA-FAIL then n ;

: GJA-ASSERT-STR ( JSON:value str -- )
   JSON:STRING= 0= IF s" unexpected JSON string" GJA-FAIL THEN ;

: GJA-STR-VEC ( -- ^VEC:vector<u8> )
   GJA-STR-V @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME GJA-STR-V ! ENDOF
      some OF ENDOF
   ;MATCH ;

: GJA-STRING$ ( JSON:value -- str )
   {: value :}
   value JSON:STRING? 0= if s" expected JSON string" GJA-FAIL then
   GJA-STR-VEC {: v:^ :}
   v 0 VEC:RESIZE  value v JSON:APPEND-STRING  v VEC:BYTES ;

: GJA-NONEMPTY-STR ( JSON:value -- )
   GJA-STRING$ STR:LEN 0= IF s" expected nonempty JSON string" GJA-FAIL THEN ;

: GJA-REQ-STRF ( JSON:value str -- )
   GJA-REQ GJA-STRING$ drop ;

: GJA-REQ-INTF ( JSON:value str -- )
   GJA-REQ GJA-INT drop ;

: GJA-ASSERT-INT-FIELD ( JSON:value str n -- )
   {: root:JSON:value key:str want :}
   root key GJA-REQ GJA-INT want <> IF s" unexpected JSON integer field" GJA-FAIL THEN ;

: GJA-HAS? ( JSON:value str -- bool )
   GJA-FIELD? {: value:JSON:value found:bool :} found ;

: GJA-NO-FIELD ( JSON:value str -- )
   GJA-HAS? IF s" unexpected JSON field" GJA-FAIL THEN ;

: GJA-FORM-KEY? ( JSON:value -- bool )
   {: k :}
   k s" severity" JSON:STRING= IF GJA-TRUE exit THEN
   k s" code" JSON:STRING= IF GJA-TRUE exit THEN
   k s" message" JSON:STRING= IF GJA-TRUE exit THEN
   k s" file" JSON:STRING= IF GJA-TRUE exit THEN
   k s" line" JSON:STRING= IF GJA-TRUE exit THEN
   k s" column" JSON:STRING= IF GJA-TRUE exit THEN
   k s" byte_start" JSON:STRING= IF GJA-TRUE exit THEN
   k s" byte_end" JSON:STRING= IF GJA-TRUE exit THEN
   k s" token" JSON:STRING= IF GJA-TRUE exit THEN
   k s" source_line" JSON:STRING= IF GJA-TRUE exit THEN
   k s" label" JSON:STRING= IF GJA-TRUE exit THEN
   k s" evaluated" JSON:STRING= IF GJA-TRUE exit THEN
   k s" notes" JSON:STRING= IF GJA-TRUE exit THEN
   k s" help" JSON:STRING= ;

: GJA-EVALUATED-KEY? ( JSON:value -- bool )
   {: k :}
   k s" source_line" JSON:STRING= IF GJA-TRUE exit THEN
   k s" column" JSON:STRING= IF GJA-TRUE exit THEN
   k s" token" JSON:STRING= ;

\ Fails naming the key.
: GJA-KEY-FAIL ( JSON:value -- )
   {: k :}
   GJA-STR-VEC {: v:^ :}
   v 0 VEC:RESIZE  s" unexpected JSON field " v VEC:APPEND
   k v JSON:APPEND-STRING
   v VEC:BYTES GJA-FAIL ;

\ Fails unless key? accepts the member's name.
: GJA-KEY ( JSON:value JSON:value [ JSON:value -- bool ] -- )
   {: k value key? :}
   k key? execute 0= IF k GJA-KEY-FAIL THEN ;

\ Fails unless key? accepts each key of the object.
: GJA-KEYS ( JSON:value [ JSON:value -- bool ] -- )
   {: obj key? :}
   obj [: key? GJA-KEY ;] JSON:EACH-MEMBER ;

: GJA-FORM-KEYS ( JSON:value -- )
   [: GJA-FORM-KEY? ;] GJA-KEYS ;

: GJA-EVALUATED ( JSON:value -- ) {: ev:JSON:value :}
   ev GJA-OBJ
   ev s" source_line" GJA-REQ-STRF
   ev s" column" GJA-REQ GJA-INT 1 < IF s" evaluated column is below 1" GJA-FAIL THEN
   ev s" token" GJA-REQ-STRF
   ev [: GJA-EVALUATED-KEY? ;] GJA-KEYS ;

: GJA-PLACED ( JSON:value -- ) {: root:JSON:value :}
   root s" file" GJA-REQ GJA-NONEMPTY-STR
   root s" line" GJA-REQ-INTF
   root s" column" GJA-REQ-INTF
   root s" byte_start" GJA-REQ GJA-INT
   root s" byte_end" GJA-REQ GJA-INT
   > IF s" byte_start is past byte_end" GJA-FAIL THEN
   root s" token" GJA-REQ-STRF
   root s" source_line" GJA-REQ-STRF
   root s" label" GJA-REQ-STRF
   root s" evaluated" GJA-HAS? IF root s" evaluated" GJA-REQ GJA-EVALUATED THEN ;

: GJA-UNPLACED ( JSON:value -- ) {: root:JSON:value :}
   root s" column" GJA-NO-FIELD
   root s" byte_start" GJA-NO-FIELD
   root s" byte_end" GJA-NO-FIELD
   root s" source_line" GJA-NO-FIELD
   root s" evaluated" GJA-NO-FIELD ;

\ A notes object holds each label once: GJA-PARSE rejects a repeated key.
\ REJECTION makes a label's value an array only while notes repeat it back to
\ back, so a label repeated with another between would repeat a key here.
: GJA-NOTES ( JSON:value -- )
   GJA-OBJ ;

\ A record in REJECTION's JSON form (src/core/rejection.f); a record with no
\ line is placed at a file alone, with file and label, or nowhere.
: GJA-RECORD-FORM ( JSON:value -- ) {: root:JSON:value :}
   root GJA-OBJ
   root s" severity" GJA-REQ {: sev :}
   sev s" error" JSON:STRING= sev s" warning" JSON:STRING= or
   0= IF s" severity is neither error nor warning" GJA-FAIL THEN
   root s" code" GJA-REQ GJA-NONEMPTY-STR
   root s" message" GJA-REQ-STRF
   root s" line" GJA-HAS? IF root GJA-PLACED ELSE root GJA-UNPLACED THEN
   root s" notes" GJA-HAS? IF root s" notes" GJA-REQ GJA-NOTES THEN
   root s" help" GJA-HAS? IF root s" help" GJA-REQ-STRF THEN
   root GJA-FORM-KEYS ;
