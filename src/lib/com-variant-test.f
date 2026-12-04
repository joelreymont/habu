\ E2E of COM's VARIANT and SAFEARRAY words against Windows' own servers:
\ Scripting.Dictionary, WScript.Shell's Environment and the Decimal record of
\ the registered mscorlib type library (.NET Framework 4). A windows-x86-64
\ program: build it and run its MAIN by hand; it needs COM, so it runs in no
\ suite. Fails on: a value of any type set or read wrong through a COM call; a
\ getter reading another type than the variant holds, or not throwing
\ E-VARIANT; "missing" not taken as an omitted optional argument; an array's
\ type, count or elements wrong, or its copy not the variant's own; an
\ element ARRAY! stores not read back by ARRAY@, or one of another type than
\ the array's taken; a VARIANT-OF not holding zero of its type; records
\ not laid at their type's field offsets; an interface a VARIANT or array
\ holds released twice or never.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-variant.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/utf16.f

package COM-VARIANT-TEST
private

LIBRARY oleaut32.dll
FUNCTION: LOAD-REG-TLB LoadRegTypeLib ( ^u8 n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: COPY-ARRAY SafeArrayCopy ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: ACCESS-DATA SafeArrayAccessData ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: UNACCESS-DATA SafeArrayUnaccessData ( n -- i32 ) ;FUNCTION

GUID: DICTIONARY {ee09b103-97e0-11cf-978f-00a02463e06f}
GUID: IDICTIONARY {42c642c1-97e1-11cf-978f-00a02463e06f}
GUID: WSH-SHELL {72c24dd5-d70a-438b-8a42-98424b88afb8}
GUID: IWSH-SHELL {f935dc21-1cf0-11d0-adb9-00c04fd58a0b}
GUID: MSCORLIB {bed7f4ea-1a96-11d2-8f08-00a0c9a6186d}

\ Vtable byte offsets.
8 constant ADDREF-SLOT
16 constant RELEASE-SLOT
72 constant ITEM-SLOT              \ IDictionary::get_Item
80 constant ADD-SLOT               \ IDictionary::Add
88 constant COUNT-SLOT             \ IDictionary::get_Count
104 constant ITEMS-SLOT            \ IDictionary::Items
120 constant KEYS-SLOT             \ IDictionary::Keys
64 constant ENVIRONMENT-SLOT       \ IWshShell::get_Environment
56 constant ENV-ITEM-SLOT          \ IWshEnvironment::get_Item
24 constant TYPE-COUNT-SLOT        \ ITypeLib::GetTypeInfoCount
32 constant TYPE-INFO-SLOT         \ ITypeLib::GetTypeInfo
40 constant TYPE-KIND-SLOT         \ ITypeLib::GetTypeInfoType
72 constant DOCUMENTATION-SLOT     \ ITypeLib::GetDocumentation
24 constant TYPE-ATTR-SLOT         \ ITypeInfo::GetTypeAttr
48 constant VAR-DESC-SLOT          \ ITypeInfo::GetVarDesc
152 constant RELEASE-ATTR-SLOT     \ ITypeInfo::ReleaseTypeAttr
168 constant RELEASE-VAR-SLOT      \ ITypeInfo::ReleaseVarDesc
80 constant GET-FIELD-SLOT         \ IRecordInfo::GetField

$80020004 constant MISSING         \ DISP_E_PARAMNOTFOUND
1 constant TKIND-RECORD
\ TYPEATTR's cbSizeInstance (u32) and cVars (u16), VARDESC's oInst (u32).
40 constant SIZE-AT
50 constant VARS-AT
16 constant OFFSET-AT
\ Decimal's fields, all I4: flags, hi, lo, mid.
4 constant FIELDS
3 constant RECORDS

CAST: UNKNOWN>N ( COM:unknown -- n )
CAST: ARRAY>N ( COM:array -- n )
CAST: >BYTES ( n -- ^u8 )

: CELLS-IN ( ^ARENA:arena n -- ^n ) cells ARENA:ALLOC drop CELL-VIEW ;

\ The object's reference count: Release's answer after an AddRef.
: REFS ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a u ADDREF-SLOT 0 COM:METHOD COM:DONE-N drop
   a u RELEASE-SLOT 0 COM:METHOD COM:DONE-N ;

: TEXT ( ^ARENA:arena str -- ^COM:value )
   {: a:^ s:str :}
   a COM:VARIANT {: v:^ :}
   s v COM:STR>VARIANT
   v ;

: I4 ( ^ARENA:arena n -- ^COM:value )
   {: a:^ n:n :}
   a COM:VARIANT {: v:^ :}
   n v COM:I4>VARIANT
   v ;

: ADD ( ^ARENA:arena COM:unknown str ^COM:value -- )
   {: a:^ d:COM:unknown key:str item:^ :}
   a d ADD-SLOT 2 COM:METHOD
   a key TEXT FFI:>CELL COM:PASS item FFI:>CELL COM:PASS COM:DONE ;

\ Item of the key, a VARIANT.
: ITEM ( ^ARENA:arena COM:unknown str -- ^COM:value )
   {: a:^ d:COM:unknown key:str :}
   a COM:VARIANT {: out:^ :}
   a d ITEM-SLOT 2 COM:METHOD
   a key TEXT FFI:>CELL COM:PASS out FFI:>CELL COM:PASS COM:DONE
   out ;

\ Items or Keys, a VARIANT.
: LISTED ( ^ARENA:arena COM:unknown n -- ^COM:value )
   {: a:^ d:COM:unknown slot:n :}
   a COM:VARIANT {: out:^ :}
   a d slot 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   out ;

: COUNT ( ^ARENA:arena COM:unknown -- n )
   {: a:^ d:COM:unknown :}
   a 1 CELLS-IN {: out:^ :}
   a d COUNT-SLOT 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   out @ $FFFFFFFF and ;

\ The text element n of the array holds.
: ELEMENT-TEXT ( ^ARENA:arena COM:array n -- str )
   {: a:^ arr:COM:array n:n :}
   a COM:VARIANT {: v:^ :}
   arr n v COM:ARRAY@
   a v COM:VARIANT>STR ;

: TEST-ITEMS ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a d s" one" a -42 I4 ADD
   a COM:VARIANT {: two:^ :}
   2.5 two COM:R8>VARIANT
   a d s" two" two ADD
   s" Count answers the two keys Add stored" T-LABEL
   a d COUNT 2 T=
   a d s" one" ITEM {: one:^ :}
   s" an I4 item reads back as VT_I4" T-LABEL
   one COM:VARIANT-TYPE COM:VT-I4 T=
   s" an I4 item reads back sign-extended" T-LABEL
   one COM:VARIANT>N -42 T=
   a d s" two" ITEM {: back:^ :}
   s" an R8 item reads back as VT_R8" T-LABEL
   back COM:VARIANT-TYPE COM:VT-R8 T=
   s" an R8 item reads back its value" T-LABEL
   back COM:VARIANT>R IEEE754:F64>BITS 2.5 IEEE754:F64>BITS T=
   a d KEYS-SLOT LISTED {: keys:^ :}
   s" Keys answers an array of VARIANT" T-LABEL
   keys COM:VARIANT-TYPE COM:VT-ARRAY COM:VT-VARIANT or T=
   keys COM:VARIANT>ARRAY {: arr:COM:array :}
   s" ARRAY-TYPE answers VT_VARIANT" T-LABEL
   arr COM:ARRAY-TYPE COM:VT-VARIANT T=
   s" ARRAY-COUNT answers the two keys" T-LABEL
   arr COM:ARRAY-COUNT 2 T=
   s" ARRAY@ reads the first key" T-LABEL
   a arr 0 ELEMENT-TEXT s" one" T$=
   s" ARRAY@ reads the second key" T-LABEL
   a arr 1 ELEMENT-TEXT s" two" T$= ;

: TEST-BOOL ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a COM:VARIANT {: yes:^ :}
   true yes COM:BOOL>VARIANT
   a d s" yes" yes ADD
   s" a BOOL item reads back as Habu's true" T-LABEL
   a d s" yes" ITEM COM:VARIANT>BOOL TTRUE ;

: FILL ( ^ARENA:arena COM:array -- )
   {: a:^ arr:COM:array :}
   a 7 I4 arr 0 COM:ARRAY!
   a 8 I4 arr 1 COM:ARRAY!
   a -9 I4 arr 2 COM:ARRAY! ;

: ELEMENT-N ( ^ARENA:arena COM:array n -- n )
   {: a:^ arr:COM:array n:n :}
   a COM:VARIANT {: v:^ :}
   arr n v COM:ARRAY@
   v COM:VARIANT>N ;

: TEST-ARRAY ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a COM:VT-I4 3 COM:NEW-ARRAY {: arr:COM:array :}
   a arr FILL
   a COM:VARIANT {: v:^ :}
   arr v COM:ARRAY>VARIANT
   a d s" arr" v ADD
   a d s" arr" ITEM {: back:^ :}
   s" an array item reads back as an array of I4" T-LABEL
   back COM:VARIANT-TYPE COM:VT-ARRAY COM:VT-I4 or T=
   s" ARRAY>VARIANT holds a copy of the array" T-LABEL
   v COM:VARIANT>ARRAY ARRAY>N arr ARRAY>N T<>
   back COM:VARIANT>ARRAY {: copy:COM:array :}
   s" the copy's ARRAY-TYPE is VT_I4" T-LABEL
   copy COM:ARRAY-TYPE COM:VT-I4 T=
   s" the copy's ARRAY-COUNT is 3" T-LABEL
   copy COM:ARRAY-COUNT 3 T=
   s" the copy's elements are the ones ARRAY! wrote" T-LABEL
   a copy 0 ELEMENT-N 7 T=
   a copy 1 ELEMENT-N 8 T=
   a copy 2 ELEMENT-N -9 T= ;

\ A VARIANT ARRAY@ reads from element 0 of a one-element array of VARTYPE n
\ into which ARRAY! stored the given one.
: ROUND-TRIP ( ^ARENA:arena n ^COM:value -- ^COM:value )
   {: a:^ vt:n x:^ :}
   a vt 1 COM:NEW-ARRAY {: arr:COM:array :}
   x arr 0 COM:ARRAY!
   a COM:VARIANT {: back:^ :}
   arr 0 back COM:ARRAY@
   back ;

: TEST-ELEMENTS ( ^ARENA:arena -- )
   {: a:^ :}
   s" a BSTR element reads back its text" T-LABEL
   a  a COM:VT-BSTR  a s" word" TEXT  ROUND-TRIP
   COM:VARIANT>STR s" word" T$=
   a COM:VT-VARIANT a 6 I4 ROUND-TRIP {: v:^ :}
   s" a VARIANT element reads back its type" T-LABEL
   v COM:VARIANT-TYPE COM:VT-I4 T=
   s" a VARIANT element reads back its value" T-LABEL
   v COM:VARIANT>N 6 T= ;

\ The second dictionary's reference count while one VARIANT in an inner arena holds it.
: HELD ( ^ARENA:arena COM:unknown ^ARENA:arena -- n )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: v:^ :}
   other COM:VT-DISPATCH v COM:UNKNOWN>VARIANT
   a other REFS ;

\ ... and while an interface VARIANT>UNKNOWN answers holds it too.
: TAKEN ( ^ARENA:arena COM:unknown ^ARENA:arena -- n n )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: v:^ :}
   other COM:VT-UNKNOWN v COM:UNKNOWN>VARIANT
   in v COM:VARIANT>UNKNOWN drop UNKNOWN>N
   a other REFS ;

\ ... and while a NEW-ARRAY of VARIANT holds it in its element; the VARIANT
\ ARRAY! copied lets its own reference go.
: ARRAYED ( ^ARENA:arena COM:unknown ^ARENA:arena -- n )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: v:^ :}
   other COM:VT-UNKNOWN v COM:UNKNOWN>VARIANT
   v  in COM:VT-VARIANT 1 COM:NEW-ARRAY  0 COM:ARRAY!
   0 v COM:I4>VARIANT
   a other REFS ;

\ ... and while Items' VARIANT and its copy in an ARRAY-SLOT hold it.
: SLOTTED ( ^ARENA:arena COM:unknown COM:unknown ^ARENA:arena -- n n )
   {: a:^ d:COM:unknown other:COM:unknown in:^ :}
   in d ITEMS-SLOT LISTED COM:VARIANT>ARRAY {: items:COM:array :}
   in COM:ARRAY-SLOT {: slot:^ :}
   items ARRAY>N slot BYTE-VIEW COPY-ARRAY
   s" SafeArrayCopy copies Items into an ARRAY-SLOT" T-LABEL 0 T=
   slot @ COM:ARRAY-COUNT
   a other REFS ;

: TEST-INTERFACES ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE {: other:COM:unknown :}
   a other REFS {: base:n :}
   a other [: HELD ;] ARENA:WITH
   s" UNKNOWN>VARIANT holds a reference" T-LABEL base 1+ T=
   s" a VARIANT releases its interface with its arena" T-LABEL
   a other REFS base T=
   a other [: TAKEN ;] ARENA:WITH {: p:n refs:n :}
   s" VARIANT>UNKNOWN answers the interface held" T-LABEL
   p other UNKNOWN>N T=
   s" VARIANT>UNKNOWN holds a reference of its own" T-LABEL refs base 2 + T=
   s" VARIANT>UNKNOWN's reference is released with its arena" T-LABEL
   a other REFS base T=
   a other [: ARRAYED ;] ARENA:WITH
   s" a NEW-ARRAY of VARIANT holds a reference in its element" T-LABEL
   base 1+ T=
   s" NEW-ARRAY destroys its array with its arena" T-LABEL
   a other REFS base T=
   a COM:VARIANT {: v:^ :}
   other COM:VT-DISPATCH v COM:UNKNOWN>VARIANT
   a d s" obj" v ADD
   a d s" obj" ITEM {: back:^ :}
   s" a DISPATCH item reads back as VT_DISPATCH" T-LABEL
   back COM:VARIANT-TYPE COM:VT-DISPATCH T=
   a back COM:VARIANT>UNKNOWN {: u:COM:unknown held:bool :}
   s" VARIANT>UNKNOWN of a DISPATCH item answers true" T-LABEL
   held TTRUE
   s" a DISPATCH item reads back the same interface" T-LABEL
   u UNKNOWN>N other UNKNOWN>N T=
   a other REFS {: held:n :}
   a d other [: SLOTTED ;] ARENA:WITH {: n:n inside:n :}
   s" the ARRAY-SLOT copy counts every item" T-LABEL n a d COUNT T=
   s" Items and the ARRAY-SLOT copy each hold the interface" T-LABEL
   inside held 2 + T=
   s" an ARRAY-SLOT destroys its array with its arena" T-LABEL
   a other REFS held T= ;

\ WScript.Shell's Environment takes an optional VARIANT: "missing" answers
\ the System environment; VT_EMPTY is E_INVALIDARG, another VT_ERROR a type
\ mismatch.
: TEST-MISSING ( ^ARENA:arena -- )
   {: a:^ :}
   a WSH-SHELL IWSH-SHELL COM:CREATE-INSTANCE {: shell:COM:unknown :}
   a COM:VARIANT {: none:^ :}
   none COM:MISSING>VARIANT
   s" missing is VT_ERROR" T-LABEL
   none COM:VARIANT-TYPE COM:VT-ERROR T=
   s" missing reads back DISP_E_PARAMNOTFOUND" T-LABEL
   none COM:VARIANT>N MISSING T=
   a COM:OUT-SLOT {: env:^ :}
   a shell ENVIRONMENT-SLOT 2 COM:METHOD
   none FFI:>CELL COM:PASS env FFI:>CELL COM:PASS COM:DONE
   a 1 CELLS-IN {: out:^ :}
   a env @ ENV-ITEM-SLOT 2 COM:METHOD
   a s" OS" COM:>BSTR COM:PASS out FFI:>CELL COM:PASS COM:DONE
   s" Environment with missing answers the System environment" T-LABEL
   a out @ COM:BSTR> s" Windows_NT" T$= ;

\ mscorlib's type index of the record named Decimal.
: DECIMAL-AT ( ^ARENA:arena COM:unknown -- n )
   {: a:^ lib:COM:unknown :}
   a 4 CELLS-IN {: outs:^ :}
   a lib TYPE-COUNT-SLOT 0 COM:METHOD COM:DONE-N 0 ?do
      a lib TYPE-KIND-SLOT 2 COM:METHOD i COM:PASS outs FFI:>CELL COM:PASS
      COM:DONE
      outs @ $FFFFFFFF and TKIND-RECORD = if
         a lib DOCUMENTATION-SLOT 5 COM:METHOD i COM:PASS
         outs 1 cells + FFI:>CELL COM:PASS 0 COM:PASS 0 COM:PASS 0 COM:PASS
         COM:DONE
         a outs 1 cells + @ COM:BSTR> s" Decimal" STR:= if i unloop exit then
      then
   loop
   s" mscorlib has a record named Decimal" T-LABEL T-FAIL -1 ;

\ The record's size, and its fields' offsets into `offsets`.
: LAYOUT ( ^ARENA:arena COM:unknown ^n -- n )
   {: a:^ info:COM:unknown offsets:^ :}
   a 1 CELLS-IN {: out:^ :}
   a info TYPE-ATTR-SLOT 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   out @ >BYTES {: attr:^ :}
   attr SIZE-AT + LE:U32@ {: size:n :}
   s" Decimal has four fields" T-LABEL
   attr VARS-AT + LE:U16@ FIELDS T=
   a info RELEASE-ATTR-SLOT 1 COM:METHOD attr FFI:>CELL COM:PASS
   COM:DONE-N drop
   FIELDS 0 ?do
      a info VAR-DESC-SLOT 2 COM:METHOD i COM:PASS out FFI:>CELL COM:PASS
      COM:DONE
      out @ >BYTES {: desc:^ :}
      desc OFFSET-AT + LE:U32@ offsets i cells + !
      a info RELEASE-VAR-SLOT 1 COM:METHOD desc FFI:>CELL COM:PASS
      COM:DONE-N drop
   loop
   size ;

\ The records' address while the array is locked.
: LOCK ( ^ARENA:arena COM:array -- ^u8 )
   {: a:^ arr:COM:array :}
   a 1 CELLS-IN {: out:^ :}
   arr ARRAY>N out BYTE-VIEW ACCESS-DATA
   s" SafeArrayAccessData locks the records" T-LABEL 0 T=
   out @ >BYTES ;

: UNLOCK ( COM:array -- ) ARRAY>N UNACCESS-DATA drop ;

\ The IRecordInfo's reference count while NEW-RECORDS' array in an inner arena
\ holds it.
: RECORDED ( ^ARENA:arena COM:unknown ^ARENA:arena -- n )
   {: a:^ ri:COM:unknown in:^ :}
   in ri RECORDS COM:NEW-RECORDS drop
   a ri REFS ;

\ Field f of record r holds r * 10 + f + 1.
: WRITE-RECORDS ( n ^n ^u8 -- )
   {: size:n offsets:^ p:^ :}
   RECORDS 0 ?do
      FIELDS 0 ?do
         j 10 * i + 1+  p j size * + offsets i cells + @ + LE:U32!
      loop
   loop ;

\ How many fields hold what WRITE-RECORDS wrote.
: READ-RECORDS ( n ^n ^u8 -- n )
   {: size:n offsets:^ p:^ :}
   0
   RECORDS 0 ?do
      FIELDS 0 ?do
         p j size * + offsets i cells + @ + LE:U32@  j 10 * i + 1+ = if 1+ then
      loop
   loop ;

\ IRecordInfo's own read of record 1's field `lo`.
: FIELD-LO ( ^ARENA:arena COM:unknown n ^u8 -- n )
   {: a:^ ri:COM:unknown size:n p:^ :}
   a COM:VARIANT {: v:^ :}
   a ri GET-FIELD-SLOT 3 COM:METHOD p size + FFI:>CELL COM:PASS
   a s" lo" COM:>BSTR COM:PASS v FFI:>CELL COM:PASS COM:DONE
   v COM:VARIANT>N ;

: TEST-RECORDS ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:OUT-SLOT {: lib:^ :}
   MSCORLIB 2 4 0 lib BYTE-VIEW LOAD-REG-TLB
   s" mscorlib 2.4 is registered" T-LABEL 0 T=
   a lib @ DECIMAL-AT {: at:n :}
   a COM:OUT-SLOT {: info:^ :}
   a lib @ TYPE-INFO-SLOT 2 COM:METHOD at COM:PASS info FFI:>CELL COM:PASS
   COM:DONE
   a FIELDS CELLS-IN {: offsets:^ :}
   a info @ offsets LAYOUT {: size:n :}
   a info @ COM:RECORD-INFO {: ri:COM:unknown :}
   a ri REFS {: base:n :}
   a ri [: RECORDED ;] ARENA:WITH
   s" NEW-RECORDS' array holds a reference to its IRecordInfo" T-LABEL
   \ The array's own reference, taken by SafeArrayCreateVectorEx.
   base 1+ T=
   s" NEW-RECORDS destroys its array with its arena" T-LABEL
   a ri REFS base T=
   a ri RECORDS COM:NEW-RECORDS {: arr:COM:array :}
   s" NEW-RECORDS' array is of VT_RECORD" T-LABEL
   arr COM:ARRAY-TYPE COM:VT-RECORD T=
   s" NEW-RECORDS' array holds three records" T-LABEL
   arr COM:ARRAY-COUNT RECORDS T=
   a arr LOCK {: p:^ :}
   size offsets p WRITE-RECORDS
   s" IRecordInfo reads a field where it was written" T-LABEL
   a ri size p FIELD-LO 13 T=
   arr UNLOCK
   a COM:VARIANT {: v:^ :}
   arr v COM:ARRAY>VARIANT
   s" a record array's VARIANT is an array of VT_RECORD" T-LABEL
   v COM:VARIANT-TYPE COM:VT-ARRAY COM:VT-RECORD or T=
   v COM:VARIANT>ARRAY {: copy:COM:array :}
   a copy LOCK {: q:^ :}
   s" the VARIANT's copy holds every field written" T-LABEL
   size offsets q READ-RECORDS RECORDS FIELDS * T=
   copy UNLOCK
   s" ARRAY@ of an array of RECORD throws E-VARIANT" T-LABEL
   [: arr 0 v COM:ARRAY@ ;] COM:E-VARIANT TTHROWSQ ;

\ A null array, which a method may answer.
: TEST-NULL ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:ARRAY-SLOT @ {: none:COM:array :}
   s" ARRAY-COUNT of a null array is 0" T-LABEL
   none COM:ARRAY-COUNT 0 T=
   a COM:VARIANT {: v:^ :}
   s" ARRAY@ of a null array throws E-COM" T-LABEL
   [: none 0 v COM:ARRAY@ ;] COM:E-COM TTHROWSQ ;

\ The code the body throws and the text it states.
: STATED ( [ -- ] -- n str )
   catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code t ;

: TEST-ZERO ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:VT-BSTR COM:VARIANT-OF {: s:^ :}
   s" VARIANT-OF holds its VARTYPE" T-LABEL
   s COM:VARIANT-TYPE COM:VT-BSTR T=
   s" VARIANT-OF's BSTR is the empty text" T-LABEL
   a s COM:VARIANT>STR s" " T$=
   a COM:VT-UNKNOWN COM:VARIANT-OF {: u:^ :}
   s" VARIANT>UNKNOWN of a null interface answers false" T-LABEL
   a u COM:VARIANT>UNKNOWN nip TFALSE ;

: TEST-MISMATCH ( ^ARENA:arena -- )
   {: a:^ :}
   a s" text" TEXT {: t:^ :}
   a 5 I4 {: n:^ :}
   s" VARIANT>STR of an I4 throws E-VARIANT" T-LABEL
   [: a n COM:VARIANT>STR drop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>R of an I4 throws E-VARIANT" T-LABEL
   [: n COM:VARIANT>R fdrop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>UNKNOWN of an I4 throws E-VARIANT" T-LABEL
   [: a n COM:VARIANT>UNKNOWN drop drop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>ARRAY of an I4 throws E-VARIANT" T-LABEL
   [: n COM:VARIANT>ARRAY drop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>BOOL of an I4 throws E-VARIANT" T-LABEL
   [: n COM:VARIANT>BOOL drop ;] COM:E-VARIANT TTHROWSQ
   s" STR>VARIANT of an overlong NUL throws E-UTF8" T-LABEL
   [: s\" \xC0\x80" n COM:STR>VARIANT ;] UTF16:E-UTF8 TTHROWSQ
   s" a rejected STR>VARIANT leaves the I4" T-LABEL
   n COM:VARIANT>N 5 T=
   s" UNKNOWN>VARIANT of VT_I4 throws E-VARIANT" T-LABEL
   [: a COM:OUT-SLOT @ COM:VT-I4 n COM:UNKNOWN>VARIANT ;] COM:E-VARIANT TTHROWSQ
   s" NEW-ARRAY of VT_EMPTY throws E-VARIANT" T-LABEL
   [: a COM:VT-EMPTY 1 COM:NEW-ARRAY drop ;] COM:E-VARIANT TTHROWSQ
   [: t COM:VARIANT>N drop ;] STATED {: code:n text:str :}
   s" VARIANT>N of a BSTR throws E-VARIANT" T-LABEL
   code COM:E-VARIANT T=
   s" E-VARIANT's text names the expected and found types" T-LABEL
   text s" expected an integer type or ERROR, found BSTR; VARIANT-TYPE answers the type to read it by"
   T$=
   a COM:VT-I4 1 COM:NEW-ARRAY {: arr:COM:array :}
   [: t arr 0 COM:ARRAY! ;] STATED {: put:n why:str :}
   s" ARRAY! of a BSTR into an array of I4 throws E-VARIANT" T-LABEL
   put COM:E-VARIANT T=
   s" ARRAY!'s E-VARIANT names the array's type and the VARIANT's" T-LABEL
   why s" expected I4, found BSTR; set the VARIANT with the setter of the array's element type"
   T$= ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE {: d:COM:unknown :}
   a d TEST-ITEMS
   a d TEST-BOOL
   a d TEST-ARRAY
   a TEST-ELEMENTS
   a TEST-ZERO
   a d TEST-INTERFACES
   a TEST-MISSING
   a TEST-RECORDS
   a TEST-NULL
   a TEST-MISMATCH ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
