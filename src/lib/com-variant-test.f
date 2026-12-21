\ E2E of COM's VARIANT and SAFEARRAY words against Windows'
\ own servers: Scripting.Dictionary, WScript.Shell's
\ Environment and the Decimal record of the registered
\ mscorlib type library (.NET Framework 4). A windows-x86-64
\ program: build it and run its MAIN by hand; it needs COM,
\ so it runs in no suite. Fails on: a value of any type set
\ or read wrong through a COM call; a getter reading a
\ by-reference variant or another type than the variant
\ holds, or not throwing E-VARIANT; "missing" not taken as
\ an omitted optional argument; an array's type, count or
\ elements wrong, or its copy not the variant's own; an
\ element read or stored through a VARIANT of another type,
\ value or position, or read from a records array; a null
\ array not rejected;
\ ARRAY-COUNT of a 2-D or 3-D array other than its elements'
\ count, or ELEMENT>VARIANT's or VARIANT>ELEMENT's positions
\ in such an array, from 0 or other lower bounds, not in
\ .NET's enumeration order, or one past the last not
\ rejected;
\ ARRAY-DIMS miscounting a null, one- or two-dimensional
\ array's dimensions; ZERO-BASED? true of a null,
\ two-dimensional or from-1 array, or false of one from 0
\ (an empty one too); REF>VARIANT taking a referent of
\ another type or an unsupported VARTYPE, or clearing its
\ argument before rejecting; records not laid at their
\ type's field offsets; an interface a VARIANT or array
\ holds released twice or never; VARIANT>STR? answering some
\ for a VT_BSTR holding NULL, or other than some empty text
\ for an empty BSTR; VARIANT>R8S misreading an R8 array's
\ doubles or their count, answering any for an empty or
\ null array, or reading an I4 array as R8; ARRAY-BOUND misreading a dimension's lower
\ bound or count, or taking one outside 1..ARRAY-DIMS or of
\ a null array; INDEXED>VARIANT misreading an element of a
\ 2-D I4 or VARIANT array, or taking an index out of bounds
\ or outside a LONG, another count of indices than
\ ARRAY-DIMS, or a null array.
\ VARIANT>VARIANT's copy of a BSTR, I4, BOOL, R8, DISPATCH
\ or BSTR array wrong in type or value, not its own, or
\ changed by clearing or overwriting its source; a copy over
\ a VARIANT not releasing what it held.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-variant.f
require src/lib/adt/option.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/utf16.f
require src/lib/vector.f

package COM-VARIANT-TEST
private

LIBRARY oleaut32.dll
FUNCTION: LOAD-REG-TLB LoadRegTypeLib
   ( ^u8 n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: COPY-ARRAY SafeArrayCopy
   ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: CREATE-VECTOR SafeArrayCreateVector
   ( n n n -- n ) ;FUNCTION
FUNCTION: CREATE-ARRAY SafeArrayCreate
   ( n n ^u8 -- n ) ;FUNCTION
FUNCTION: PUT-ELEMENT SafeArrayPutElement
   ( n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: GET-LBOUND SafeArrayGetLBound
   ( n n ^u8 -- i32 ) ;FUNCTION

GUID: DICTIONARY {ee09b103-97e0-11cf-978f-00a02463e06f}
GUID: IDICTIONARY {42c642c1-97e1-11cf-978f-00a02463e06f}
GUID: WSH-SHELL {72c24dd5-d70a-438b-8a42-98424b88afb8}
GUID: IWSH-SHELL {f935dc21-1cf0-11d0-adb9-00c04fd58a0b}
GUID: MSCORLIB {bed7f4ea-1a96-11d2-8f08-00a0c9a6186d}

\ Vtable byte offsets.
8 constant ADDREF-SLOT
16 constant RELEASE-SLOT
72 constant ITEM-SLOT          \ IDictionary::get_Item
80 constant ADD-SLOT           \ IDictionary::Add
88 constant COUNT-SLOT         \ IDictionary::get_Count
104 constant ITEMS-SLOT        \ IDictionary::Items
120 constant KEYS-SLOT         \ IDictionary::Keys
64 constant ENVIRONMENT-SLOT   \ IWshShell::get_Environment
56 constant ENV-ITEM-SLOT      \ IWshEnvironment::get_Item
24 constant TYPE-COUNT-SLOT    \ ITypeLib::GetTypeInfoCount
32 constant TYPE-INFO-SLOT     \ ITypeLib::GetTypeInfo
40 constant TYPE-KIND-SLOT     \ ITypeLib::GetTypeInfoType
72 constant DOCUMENTATION-SLOT \ ITypeLib::GetDocumentation
24 constant TYPE-ATTR-SLOT     \ ITypeInfo::GetTypeAttr
48 constant VAR-DESC-SLOT      \ ITypeInfo::GetVarDesc
152 constant RELEASE-ATTR-SLOT \ ITypeInfo::ReleaseTypeAttr
168 constant RELEASE-VAR-SLOT  \ ITypeInfo::ReleaseVarDesc
80 constant GET-FIELD-SLOT     \ IRecordInfo::GetField

$80020004 constant MISSING         \ DISP_E_PARAMNOTFOUND
$8002000B constant BAD-INDEX       \ DISP_E_BADINDEX
1 constant TKIND-RECORD
\ TYPEATTR's cbSizeInstance (u32) and cVars (u16), VARDESC's
\ oInst (u32).
40 constant SIZE-AT
50 constant VARS-AT
16 constant OFFSET-AT
\ Decimal's fields, all I4: flags, hi, lo, mid.
4 constant FIELDS
3 constant RECORDS
24 constant VARIANT-SIZE

CAST: UNKNOWN>N ( COM:unknown -- n )
CAST: ARRAY>N ( COM:array -- n )
CAST: >VALUE ( ^u8 -- ^COM:value )
CAST: >BYTES ( n -- ^u8 )
CAST: >ARRAY ( n -- COM:array )

\ An OLE date: 2023-03-15 06:00.
: WHEN ( -- r ) 45000.25 ;

: CELLS-IN ( ^ARENA:arena n -- ^n )
   cells ARENA:ALLOC drop CELL-VIEW ;

\ The object's reference count: Release's answer after an
\ AddRef.
: REFS ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a u ADDREF-SLOT 0 COM:METHOD COM:DONE-N drop
   a u RELEASE-SLOT 0 COM:METHOD COM:DONE-N ;

: TEXT ( ^ARENA:arena str -- ^COM:value )
   {: a:^ s:str :}
   a COM:VARIANT {: v:^ :}
   s v COM:STR>VARIANT
   v ;

: NUMBER ( ^ARENA:arena n n -- ^COM:value )
   {: a:^ n:n vt:n :}
   a COM:VARIANT {: v:^ :}
   n vt v COM:N>VARIANT
   v ;

: ADD ( ^ARENA:arena COM:unknown str ^COM:value -- )
   {: a:^ d:COM:unknown key:str item:^ :}
   a d ADD-SLOT 2 COM:METHOD
   a key TEXT FFI:>CELL COM:PASS item FFI:>CELL COM:PASS
   COM:DONE ;

\ Item of the key, a VARIANT.
: ITEM ( ^ARENA:arena COM:unknown str -- ^COM:value )
   {: a:^ d:COM:unknown key:str :}
   a COM:VARIANT {: out:^ :}
   a d ITEM-SLOT 2 COM:METHOD
   a key TEXT FFI:>CELL COM:PASS out FFI:>CELL COM:PASS
   COM:DONE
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
   a d COUNT-SLOT 1 COM:METHOD out FFI:>CELL COM:PASS
   COM:DONE
   out @ $FFFFFFFF and ;

: KEY-TEXTS ( ^ARENA:arena ^u8 -- str str )
   {: a:^ p:^ :}
   a p >VALUE COM:VARIANT>STR
   a p VARIANT-SIZE + >VALUE COM:VARIANT>STR ;

: TEST-ITEMS ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a d s" one" a -42 COM:VT-I4 NUMBER ADD
   a COM:VARIANT {: two:^ :}
   2.5 COM:VT-R8 two COM:R>VARIANT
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
   back COM:VARIANT>R IEEE754:F64>BITS
   2.5 IEEE754:F64>BITS T=
   a d KEYS-SLOT LISTED {: keys:^ :}
   s" Keys answers an array of VARIANT" T-LABEL
   keys COM:VARIANT-TYPE COM:VT-ARRAY COM:VT-VARIANT or T=
   keys COM:VARIANT>ARRAY {: arr:COM:array :}
   s" ARRAY-TYPE answers VT_VARIANT" T-LABEL
   arr COM:ARRAY-TYPE COM:VT-VARIANT T=
   s" ARRAY-COUNT answers the two keys" T-LABEL
   arr COM:ARRAY-COUNT 2 T=
   a arr [: KEY-TEXTS ;] COM:WITH-DATA {: k0:str k1:str :}
   s" WITH-DATA reads the first key" T-LABEL
   k0 s" one" T$=
   s" WITH-DATA reads the second key" T-LABEL
   k1 s" two" T$= ;

: TEST-DATE ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a COM:VARIANT {: when:^ :}
   WHEN COM:VT-DATE when COM:R>VARIANT
   a d s" when" when ADD
   a d s" when" ITEM {: back:^ :}
   s" a DATE item reads back as VT_DATE" T-LABEL
   back COM:VARIANT-TYPE COM:VT-DATE T=
   s" a DATE item reads back its value" T-LABEL
   back COM:VARIANT>R IEEE754:F64>BITS
   WHEN IEEE754:F64>BITS T=
   a d s" yes" a -1 COM:VT-BOOL NUMBER ADD
   s" a BOOL item reads back as Habu's true" T-LABEL
   a d s" yes" ITEM COM:VARIANT>N -1 T=
   a COM:VARIANT {: four:^ :}
   2.5 COM:VT-R4 four COM:R>VARIANT
   a d s" four" four ADD
   a d s" four" ITEM {: single:^ :}
   s" an R4 item reads back as VT_R4" T-LABEL
   single COM:VARIANT-TYPE COM:VT-R4 T=
   s" an R4 item reads back its value" T-LABEL
   single COM:VARIANT>R IEEE754:F64>BITS
   2.5 IEEE754:F64>BITS T= ;

: FILL ( ^u8 -- ) {: p:^ :}
   7 p LE:U32!  8 p 4 + LE:U32!  -9 p 8 + LE:U32! ;

: READ-I4 ( ^u8 -- n n n ) {: p:^ :}
   p LE:S32@  p 4 + LE:S32@  p 8 + LE:S32@ ;

: TEST-ARRAY ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a COM:VT-I4 3 COM:NEW-ARRAY {: arr:COM:array :}
   arr [: FILL ;] COM:WITH-DATA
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
   copy [: READ-I4 ;] COM:WITH-DATA {: x:n y:n z:n :}
   s" the copy's elements are the ones written" T-LABEL
   x 7 T=  y 8 T=  z -9 T= ;

\ An array of the VARIANT's type with the VARIANT stored at
\ position 1, sent through the dictionary under the key;
\ answers the array Item reads back.
: SENT ( ^ARENA:arena COM:unknown str ^COM:value n
      -- COM:array )
   {: a:^ d:COM:unknown key:str x:^ vt:n :}
   a vt 2 COM:NEW-ARRAY {: arr:COM:array :}
   x arr 1 COM:VARIANT>ELEMENT
   a COM:VARIANT {: v:^ :}
   arr v COM:ARRAY>VARIANT
   a d key v ADD
   a d key ITEM COM:VARIANT>ARRAY ;

\ Element 1 of the array, in a VARIANT.
: SECOND ( ^ARENA:arena COM:array -- ^COM:value )
   {: a:^ arr:COM:array :}
   a COM:VARIANT {: x:^ :}
   arr 1 x COM:ELEMENT>VARIANT
   x ;

\ Sends n in an integer array of type vt; the key is the
\ case's label.
: ROUND-N ( ^ARENA:arena COM:unknown str n n -- )
   {: a:^ d:COM:unknown key:str n:n vt:n :}
   a d key a n vt NUMBER vt SENT {: arr:COM:array :}
   a arr SECOND {: x:^ :}
   key T-LABEL
   x COM:VARIANT-TYPE vt T=
   x COM:VARIANT>N n T= ;

: TEST-ELEMENTS ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a d s" an I4 element reads back its type and value"
   -70000 COM:VT-I4 ROUND-N
   a d s" an I2 element reads back its type and value"
   -300 COM:VT-I2 ROUND-N
   a d s" a UI1 element reads back its type and value"
   200 COM:VT-UI1 ROUND-N
   a d s" a BOOL element reads back its type and true"
   -1 COM:VT-BOOL ROUND-N
   a COM:VARIANT {: r:^ :}
   2.5 COM:VT-R8 r COM:R>VARIANT
   a  a d s" r8" r COM:VT-R8 SENT  SECOND {: real:^ :}
   s" an R8 element reads back as VT_R8" T-LABEL
   real COM:VARIANT-TYPE COM:VT-R8 T=
   s" an R8 element reads back its value" T-LABEL
   real COM:VARIANT>R IEEE754:F64>BITS
   2.5 IEEE754:F64>BITS T=
   a  a d s" bstr" a s" body" TEXT COM:VT-BSTR SENT  SECOND
   {: b:^ :}
   s" a BSTR element reads back as VT_BSTR" T-LABEL
   b COM:VARIANT-TYPE COM:VT-BSTR T=
   s" a BSTR element reads back its text" T-LABEL
   a b COM:VARIANT>STR s" body" T$=
   a  a d s" variant" a s" inner" TEXT COM:VT-VARIANT SENT
   SECOND {: v:^ :}
   s" a VARIANT element reads back as the VARIANT stored"
   T-LABEL
   v COM:VARIANT-TYPE COM:VT-BSTR T=
   a v COM:VARIANT>STR s" inner" T$= ;

\ The second dictionary's reference count while an array in
\ an inner arena holds it, and while a VARIANT read from
\ that array holds it too.
: FILLED ( ^ARENA:arena COM:unknown ^COM:value ^ARENA:arena
      -- n n )
   {: a:^ other:COM:unknown x:^ in:^ :}
   in COM:VT-DISPATCH 1 COM:NEW-ARRAY {: arr:COM:array :}
   x arr 0 COM:VARIANT>ELEMENT
   a other REFS
   arr 0 in COM:VARIANT COM:ELEMENT>VARIANT
   a other REFS ;

: TEST-DISPATCH ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE
   {: other:COM:unknown :}
   a COM:VARIANT {: x:^ :}
   other COM:VT-DISPATCH x COM:UNKNOWN>VARIANT
   a other REFS {: base:n :}
   a other x [: FILLED ;] ARENA:WITH {: stored:n read:n :}
   s" VARIANT>ELEMENT's array holds a reference of its own"
   T-LABEL
   stored base 1+ T=
   s" ELEMENT>VARIANT's VARIANT holds a reference of its own"
   T-LABEL
   read base 2 + T=
   s" the array and VARIANT release theirs with their arena"
   T-LABEL
   a other REFS base T=
   a d s" objs" x COM:VT-DISPATCH SENT {: arr:COM:array :}
   s" a DISPATCH array read back is of VT_DISPATCH" T-LABEL
   arr COM:ARRAY-TYPE COM:VT-DISPATCH T=
   a arr SECOND {: back:^ :}
   s" a DISPATCH element reads back as VT_DISPATCH" T-LABEL
   back COM:VARIANT-TYPE COM:VT-DISPATCH T=
   s" a DISPATCH element reads back the same interface"
   T-LABEL
   a back COM:VARIANT>UNKNOWN UNKNOWN>N other UNKNOWN>N T=
   a other REFS {: held:n :}
   arr 1 back COM:ELEMENT>VARIANT
   s" ELEMENT>VARIANT releases what its VARIANT held"
   T-LABEL
   a other REFS held T= ;

\ An I4 array from 1 holding 7, 8 and -9, destroyed with the
\ arena.
: FROM-ONE ( ^ARENA:arena -- COM:array )
   {: a:^ :}
   a COM:ARRAY-SLOT {: slot:^ :}
   COM:VT-I4 1 3 CREATE-VECTOR >ARRAY slot !
   slot @ {: arr:COM:array :}
   arr [: FILL ;] COM:WITH-DATA
   arr ;

: TEST-POSITIONS ( ^ARENA:arena -- )
   {: a:^ :}
   a FROM-ONE {: arr:COM:array :}
   a COM:VARIANT {: x:^ :}
   arr 0 x COM:ELEMENT>VARIANT
   s" position 0 of an array from 1 is its first element"
   T-LABEL
   x COM:VARIANT>N 7 T=
   arr 2 x COM:ELEMENT>VARIANT
   s" position 2 of an array from 1 is its last element"
   T-LABEL
   x COM:VARIANT>N -9 T=
   s" ELEMENT>VARIANT past the last position throws E-COM"
   T-LABEL
   [: arr 3 x COM:ELEMENT>VARIANT ;] COM:E-COM TTHROWSQ
   s" that E-COM is DISP_E_BADINDEX" T-LABEL
   COM:FAILURE {: hr:n text:str :} hr BAD-INDEX T=
   a 5 COM:VT-I4 NUMBER {: five:^ :}
   s" VARIANT>ELEMENT before position 0 throws E-COM"
   T-LABEL
   [: five arr -1 COM:VARIANT>ELEMENT ;] COM:E-COM TTHROWSQ ;

\ The second dictionary's reference count while one VARIANT
\ in an inner arena holds it.
: HELD ( ^ARENA:arena COM:unknown ^ARENA:arena -- n )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: v:^ :}
   other COM:VT-DISPATCH v COM:UNKNOWN>VARIANT
   a other REFS ;

\ ... and while an interface VARIANT>UNKNOWN answers holds
\ it too.
: TAKEN ( ^ARENA:arena COM:unknown ^ARENA:arena -- n n )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: v:^ :}
   other COM:VT-UNKNOWN v COM:UNKNOWN>VARIANT
   in v COM:VARIANT>UNKNOWN UNKNOWN>N
   a other REFS ;

: PUT ( COM:unknown ^u8 -- )
   >VALUE COM:VT-UNKNOWN swap COM:UNKNOWN>VARIANT ;
\ ... and while a NEW-ARRAY of VARIANT holds it in its
\ element.
: ARRAYED ( ^ARENA:arena COM:unknown ^ARENA:arena -- n )
   {: a:^ other:COM:unknown in:^ :}
   other in COM:VT-VARIANT 1 COM:NEW-ARRAY
   [: PUT ;] COM:WITH-DATA
   a other REFS ;

\ ... and while Items' VARIANT and its copy in an ARRAY-SLOT
\ hold it.
: SLOTTED ( ^ARENA:arena COM:unknown COM:unknown
      ^ARENA:arena -- n n )
   {: a:^ d:COM:unknown other:COM:unknown in:^ :}
   in d ITEMS-SLOT LISTED COM:VARIANT>ARRAY
   {: items:COM:array :}
   in COM:ARRAY-SLOT {: slot:^ :}
   items ARRAY>N slot BYTE-VIEW COPY-ARRAY
   s" SafeArrayCopy copies Items into an ARRAY-SLOT"
   T-LABEL 0 T=
   slot @ COM:ARRAY-COUNT
   a other REFS ;

: TEST-INTERFACES ( ^ARENA:arena COM:unknown -- )
   {: a:^ d:COM:unknown :}
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE
   {: other:COM:unknown :}
   a other REFS {: base:n :}
   a other [: HELD ;] ARENA:WITH
   s" UNKNOWN>VARIANT holds a reference" T-LABEL base 1+ T=
   s" a VARIANT releases its interface with its arena"
   T-LABEL
   a other REFS base T=
   a other [: TAKEN ;] ARENA:WITH {: p:n refs:n :}
   s" VARIANT>UNKNOWN answers the interface held" T-LABEL
   p other UNKNOWN>N T=
   s" VARIANT>UNKNOWN holds a reference of its own"
   T-LABEL refs base 2 + T=
   s" VARIANT>UNKNOWN's reference is released with its arena"
   T-LABEL
   a other REFS base T=
   a other [: ARRAYED ;] ARENA:WITH
   s" a NEW-ARRAY of VARIANT holds a reference in its element"
   T-LABEL
   base 1+ T=
   s" NEW-ARRAY destroys its array with its arena" T-LABEL
   a other REFS base T=
   a COM:VARIANT {: v:^ :}
   other COM:VT-DISPATCH v COM:UNKNOWN>VARIANT
   a d s" obj" v ADD
   a d s" obj" ITEM {: back:^ :}
   s" a DISPATCH item reads back as VT_DISPATCH" T-LABEL
   back COM:VARIANT-TYPE COM:VT-DISPATCH T=
   s" a DISPATCH item reads back the same interface" T-LABEL
   a back COM:VARIANT>UNKNOWN UNKNOWN>N other UNKNOWN>N T=
   a other REFS {: held:n :}
   a d other [: SLOTTED ;] ARENA:WITH {: n:n inside:n :}
   s" the ARRAY-SLOT copy counts every item" T-LABEL
   n a d COUNT T=
   s" Items and the ARRAY-SLOT copy each hold the interface"
   T-LABEL
   inside held 2 + T=
   s" an ARRAY-SLOT destroys its array with its arena"
   T-LABEL
   a other REFS held T= ;

\ WScript.Shell's Environment takes an optional VARIANT:
\ "missing" answers the System environment; VT_EMPTY is
\ E_INVALIDARG, another VT_ERROR a type mismatch.
: TEST-MISSING ( ^ARENA:arena -- )
   {: a:^ :}
   a WSH-SHELL IWSH-SHELL COM:CREATE-INSTANCE
   {: shell:COM:unknown :}
   a MISSING COM:VT-ERROR NUMBER {: none:^ :}
   s" missing is VT_ERROR" T-LABEL
   none COM:VARIANT-TYPE COM:VT-ERROR T=
   s" missing reads back DISP_E_PARAMNOTFOUND" T-LABEL
   none COM:VARIANT>N MISSING T=
   a COM:OUT-SLOT {: env:^ :}
   a shell ENVIRONMENT-SLOT 2 COM:METHOD
   none FFI:>CELL COM:PASS env FFI:>CELL COM:PASS COM:DONE
   a 1 CELLS-IN {: out:^ :}
   a env @ ENV-ITEM-SLOT 2 COM:METHOD
   a s" OS" COM:>BSTR COM:PASS out FFI:>CELL COM:PASS
   COM:DONE
   s" Environment with missing answers the System environment"
   T-LABEL
   a out @ COM:BSTR> s" Windows_NT" T$= ;

\ mscorlib's type index of the record named Decimal.
: DECIMAL-AT ( ^ARENA:arena COM:unknown -- n )
   {: a:^ lib:COM:unknown :}
   a 4 CELLS-IN {: outs:^ :}
   a lib TYPE-COUNT-SLOT 0 COM:METHOD COM:DONE-N 0 ?do
      a lib TYPE-KIND-SLOT 2 COM:METHOD i COM:PASS
      outs FFI:>CELL COM:PASS
      COM:DONE
      outs @ $FFFFFFFF and TKIND-RECORD = if
         a lib DOCUMENTATION-SLOT 5 COM:METHOD i COM:PASS
         outs 1 cells + FFI:>CELL COM:PASS
         0 COM:PASS 0 COM:PASS 0 COM:PASS
         COM:DONE
         a outs 1 cells + @ COM:BSTR> s" Decimal" STR:= if
            i unloop exit
         then
      then
   loop
   s" mscorlib has a record named Decimal" T-LABEL
   T-FAIL -1 ;

\ The record's size, and its fields' offsets into `offsets`.
: LAYOUT ( ^ARENA:arena COM:unknown ^n -- n )
   {: a:^ info:COM:unknown offsets:^ :}
   a 1 CELLS-IN {: out:^ :}
   a info TYPE-ATTR-SLOT 1 COM:METHOD out FFI:>CELL COM:PASS
   COM:DONE
   out @ >BYTES {: attr:^ :}
   attr SIZE-AT + LE:U32@ {: size:n :}
   s" Decimal has four fields" T-LABEL
   attr VARS-AT + LE:U16@ FIELDS T=
   a info RELEASE-ATTR-SLOT 1 COM:METHOD
   attr FFI:>CELL COM:PASS
   COM:DONE-N drop
   FIELDS 0 ?do
      a info VAR-DESC-SLOT 2 COM:METHOD i COM:PASS
      out FFI:>CELL COM:PASS
      COM:DONE
      out @ >BYTES {: desc:^ :}
      desc OFFSET-AT + LE:U32@ offsets i cells + !
      a info RELEASE-VAR-SLOT 1 COM:METHOD
      desc FFI:>CELL COM:PASS
      COM:DONE-N drop
   loop
   size ;

\ The IRecordInfo's reference count while NEW-RECORDS' array
\ in an inner arena holds it.
: RECORDED ( ^ARENA:arena COM:unknown ^ARENA:arena -- n )
   {: a:^ ri:COM:unknown in:^ :}
   in ri RECORDS COM:NEW-RECORDS drop
   a ri REFS ;

\ Field f of record r holds r * 10 + f + 1.
: WRITE-RECORDS ( n ^n ^u8 -- )
   {: size:n offsets:^ p:^ :}
   RECORDS 0 ?do
      FIELDS 0 ?do
         j 10 * i + 1+
         p j size * + offsets i cells + @ + LE:U32!
      loop
   loop ;

\ How many fields hold what WRITE-RECORDS wrote.
: READ-RECORDS ( n ^n ^u8 -- n )
   {: size:n offsets:^ p:^ :}
   0
   RECORDS 0 ?do
      FIELDS 0 ?do
         p j size * + offsets i cells + @ + LE:U32@
         j 10 * i + 1+ = if 1+ then
      loop
   loop ;

\ IRecordInfo's own read of record 1's field `lo`.
: FIELD-LO ( ^ARENA:arena COM:unknown n ^u8 -- n )
   {: a:^ ri:COM:unknown size:n p:^ :}
   a COM:VARIANT {: v:^ :}
   a ri GET-FIELD-SLOT 3 COM:METHOD
   p size + FFI:>CELL COM:PASS
   a s" lo" COM:>BSTR COM:PASS v FFI:>CELL COM:PASS COM:DONE
   v COM:VARIANT>N ;

: TEST-RECORDS ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:OUT-SLOT {: lib:^ :}
   MSCORLIB 2 4 0 lib BYTE-VIEW LOAD-REG-TLB
   s" mscorlib 2.4 is registered" T-LABEL 0 T=
   a lib @ DECIMAL-AT {: at:n :}
   a COM:OUT-SLOT {: info:^ :}
   a lib @ TYPE-INFO-SLOT 2 COM:METHOD at COM:PASS
   info FFI:>CELL COM:PASS
   COM:DONE
   a FIELDS CELLS-IN {: offsets:^ :}
   a info @ offsets LAYOUT {: size:n :}
   a info @ COM:RECORD-INFO {: ri:COM:unknown :}
   a ri REFS {: base:n :}
   a ri [: RECORDED ;] ARENA:WITH
   s" NEW-RECORDS' array holds a reference to its IRecordInfo"
   T-LABEL
   \ The array's own reference, taken by
   \ SafeArrayCreateVectorEx.
   base 1+ T=
   s" NEW-RECORDS destroys its array with its arena" T-LABEL
   a ri REFS base T=
   a ri RECORDS COM:NEW-RECORDS {: arr:COM:array :}
   a COM:VARIANT {: x:^ :}
   s" ELEMENT>VARIANT of a records array throws E-VARIANT"
   T-LABEL
   [: arr 0 x COM:ELEMENT>VARIANT ;] COM:E-VARIANT TTHROWSQ
   s" NEW-RECORDS' array is of VT_RECORD" T-LABEL
   arr COM:ARRAY-TYPE COM:VT-RECORD T=
   s" NEW-RECORDS' array holds three records" T-LABEL
   arr COM:ARRAY-COUNT RECORDS T=
   size offsets arr [: WRITE-RECORDS ;] COM:WITH-DATA
   s" IRecordInfo reads a field where WITH-DATA wrote it"
   T-LABEL
   a ri size arr [: FIELD-LO ;] COM:WITH-DATA 13 T=
   a COM:VARIANT {: v:^ :}
   arr v COM:ARRAY>VARIANT
   s" a record array's VARIANT is an array of VT_RECORD"
   T-LABEL
   v COM:VARIANT-TYPE COM:VT-ARRAY COM:VT-RECORD or T=
   s" the VARIANT's copy holds every field written" T-LABEL
   size offsets v COM:VARIANT>ARRAY
   [: READ-RECORDS ;] COM:WITH-DATA
   RECORDS FIELDS * T= ;

\ A null array, which a method may answer.
: TEST-NULL ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:ARRAY-SLOT @ {: none:COM:array :}
   s" ARRAY-COUNT of a null array is 0" T-LABEL
   none COM:ARRAY-COUNT 0 T=
   s" WITH-DATA runs its body with a null array" T-LABEL
   none [: drop true ;] COM:WITH-DATA TTRUE
   a COM:VARIANT {: x:^ :}
   s" ELEMENT>VARIANT of a null array throws E-COM" T-LABEL
   [: none 0 x COM:ELEMENT>VARIANT ;] COM:E-COM TTHROWSQ
   s" ARRAY-BOUND of a null array throws E-COM" T-LABEL
   [: none 1 COM:ARRAY-BOUND 2drop ;] COM:E-COM TTHROWSQ
   a ARENA:ALLOCATOR 1 [type] n VEC:NEW {: one:^ :}
   s" INDEXED>VARIANT of a null array throws E-COM" T-LABEL
   [: none one x COM:INDEXED>VARIANT ;] COM:E-COM TTHROWSQ ;

\ SafeArrayCreate's SAFEARRAYBOUND d, from 0, dimension 1's
\ first: the count, then the lower bound.
: BOUND! ( n n ^u8 n -- )
   {: c:n lb:n p:^ d:n :}
   c  p d 8 * + LE:U32!
   lb  p d 8 * + 4 + LE:U32! ;

\ An I4 array of two dimensions of two elements from 0,
\ destroyed with the arena.
: SQUARE ( ^ARENA:arena -- COM:array )
   {: a:^ :}
   a 2 CELLS-IN BYTE-VIEW {: bounds:^ :}
   2 0 bounds 0 BOUND!  2 0 bounds 1 BOUND!
   a COM:ARRAY-SLOT {: slot:^ :}
   COM:VT-I4 2 bounds CREATE-ARRAY >ARRAY slot !
   slot @ ;

\ A 2x3 array from 1 and from -1, destroyed with the arena.
: GRID ( ^ARENA:arena n -- COM:array )
   {: a:^ vt:n :}
   a 2 CELLS-IN BYTE-VIEW {: bounds:^ :}
   2 1 bounds 0 BOUND!  3 -1 bounds 1 BOUND!
   a COM:ARRAY-SLOT {: slot:^ :}
   vt 2 bounds CREATE-ARRAY >ARRAY slot !
   slot @ ;

\ rgIndices of element (r, c), dimension 1's first.
: AT-RC ( ^ARENA:arena n n -- ^u8 )
   {: a:^ r:n c:n :}
   a 1 CELLS-IN BYTE-VIEW {: at:^ :}
   r at LE:U32!  c at 4 + LE:U32!
   at ;

\ Element (r, c) of the grid holds r * 10 + c.
: PUT-I4 ( ^ARENA:arena COM:array n n -- )
   {: a:^ arr:COM:array r:n c:n :}
   a 1 CELLS-IN BYTE-VIEW {: x:^ :}
   r 10 * c + x LE:U32!
   arr ARRAY>N a r c AT-RC x PUT-ELEMENT
   s" SafeArrayPutElement puts a grid element" T-LABEL
   0 T= ;

\ Element (r, c) of a VARIANT grid holds the text, a BSTR.
: PUT-TEXT ( ^ARENA:arena COM:array n n str -- )
   {: a:^ arr:COM:array r:n c:n s:str :}
   a COM:VARIANT {: x:^ :}
   s x COM:STR>VARIANT
   arr ARRAY>N a r c AT-RC x BYTE-VIEW PUT-ELEMENT
   s" SafeArrayPutElement puts a VARIANT element" T-LABEL
   0 T= ;

: INDICES ( ^ARENA:arena n n -- ^VEC:vector<n> )
   {: a:^ r:n c:n :}
   a ARENA:ALLOCATOR 2 [type] n VEC:NEW {: v:^ :}
   r v 0 VEC:AT !  c v 1 VEC:AT !
   v ;

\ Reads element (r, c) into x by INDEXED>VARIANT, answering
\ its throw code.
: READ-RC ( ^ARENA:arena COM:array n n ^COM:value -- n )
   {: a:^ arr:COM:array r:n c:n x:^ :}
   a r c INDICES {: v:^ :}
   [: arr v x COM:INDEXED>VARIANT ;] catch ;

: CHECK-I4 ( ^ARENA:arena COM:array n n -- )
   {: a:^ arr:COM:array r:n c:n :}
   a COM:VARIANT {: x:^ :}
   s" INDEXED>VARIANT reads a grid element" T-LABEL
   a arr r c x READ-RC {: code:n :}
   code 0 T=
   code 0<> if exit then
   x COM:VARIANT-TYPE COM:VT-I4 T=
   x COM:VARIANT>N r 10 * c + T= ;

: CHECK-STR ( ^ARENA:arena COM:array n n str -- )
   {: a:^ arr:COM:array r:n c:n want:str :}
   a COM:VARIANT {: x:^ :}
   s" INDEXED>VARIANT reads a VARIANT element" T-LABEL
   a arr r c x READ-RC {: code:n :}
   code 0 T=
   code 0<> if exit then
   a x COM:VARIANT>STR want T$= ;

\ Every element of the grid, by PUT-I4 and by CHECK-I4.
: PUT-ALL ( ^ARENA:arena COM:array -- )
   {: a:^ arr:COM:array :}
   3 0 ?do 2 0 ?do a arr i 1+ j 1- PUT-I4 loop loop ;

: CHECK-ALL ( ^ARENA:arena COM:array -- )
   {: a:^ arr:COM:array :}
   3 0 ?do 2 0 ?do a arr i 1+ j 1- CHECK-I4 loop loop ;

\ SafeArrayGetLBound's lower bound of dimension d.
: LBOUND ( ^ARENA:arena COM:array n -- n )
   {: a:^ arr:COM:array d:n :}
   a 1 CELLS-IN BYTE-VIEW {: out:^ :}
   arr ARRAY>N d out GET-LBOUND
   s" SafeArrayGetLBound answers S_OK" T-LABEL 0 T=
   out LE:S32@ ;

: CHECK-BOUNDS ( ^ARENA:arena COM:array -- )
   {: a:^ arr:COM:array :}
   a arr 1 LBOUND {: one:n :}
   a arr 2 LBOUND {: two:n :}
   s" ARRAY-BOUND of dimension 1 is GetLBound's, 2 long"
   T-LABEL
   arr 1 COM:ARRAY-BOUND 2 T= one T=
   s" ARRAY-BOUND of dimension 2 is GetLBound's, 3 long"
   T-LABEL
   arr 2 COM:ARRAY-BOUND 3 T= two T= ;

: CHECK-BAD-INDEX ( -- )
   s" that E-COM is DISP_E_BADINDEX" T-LABEL
   COM:FAILURE {: hr:n text:str :} hr BAD-INDEX T= ;

: TEST-BOUND-THROWS ( COM:array -- )
   {: arr:COM:array :}
   s" ARRAY-BOUND of dimension 0 throws E-COM" T-LABEL
   [: arr 0 COM:ARRAY-BOUND 2drop ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX
   s" ARRAY-BOUND past ARRAY-DIMS throws E-COM" T-LABEL
   [: arr 3 COM:ARRAY-BOUND 2drop ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX ;

: TEST-INDEX-THROWS ( ^ARENA:arena COM:array -- )
   {: a:^ arr:COM:array :}
   a COM:VARIANT {: x:^ :}
   a ARENA:ALLOCATOR 1 [type] n VEC:NEW {: one:^ :}
   s" one index into a 2-D array throws E-VARIANT" T-LABEL
   [: arr one x COM:INDEXED>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   a ARENA:ALLOCATOR 3 [type] n VEC:NEW {: three:^ :}
   s" three indices into a 2-D array throw E-VARIANT"
   T-LABEL
   [: arr three x COM:INDEXED>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   a 3 0 INDICES {: past:^ :}
   s" an index past dimension 1's last throws E-COM" T-LABEL
   [: arr past x COM:INDEXED>VARIANT ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX
   a 1 -2 INDICES {: before:^ :}
   s" an index before dimension 2's first throws E-COM"
   T-LABEL
   [: arr before x COM:INDEXED>VARIANT ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX
   a $100000001 0 INDICES {: wide:^ :}
   s" an index outside a LONG throws E-COM" T-LABEL
   [: arr wide x COM:INDEXED>VARIANT ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX ;

: TEST-GRID ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:VT-I4 GRID {: arr:COM:array :}
   a arr PUT-ALL
   a arr CHECK-BOUNDS
   a arr CHECK-ALL
   arr TEST-BOUND-THROWS
   a arr TEST-INDEX-THROWS
   a COM:VT-VARIANT GRID {: texts:COM:array :}
   a texts 2 -1 s" low" PUT-TEXT
   a texts 1 1 s" high" PUT-TEXT
   a texts 2 -1 s" low" CHECK-STR
   a texts 1 1 s" high" CHECK-STR ;

\ 100 + k at each memory slot k of the k R8 elements.
: FILL-SLOTS ( ^u8 n -- )
   {: p:^ k:n :}
   k 0 ?do
      100 i + s>f IEEE754:F64>BITS  p i 8 * + LE:U64!
   loop ;

\ An R8 array of SafeArrayCreate's dims bounds, destroyed with
\ the arena; its k elements hold FILL-SLOTS's values.
: SHAPED ( ^ARENA:arena ^u8 n n -- COM:array )
   {: a:^ bounds:^ dims:n k:n :}
   a COM:ARRAY-SLOT {: slot:^ :}
   COM:VT-R8 dims bounds CREATE-ARRAY >ARRAY slot !
   slot @ {: arr:COM:array :}
   arr [: k FILL-SLOTS ;] COM:WITH-DATA
   arr ;

\ A 2x3 R8 array, dimension 1 from lo1, dimension 2 from lo2.
: R8-2X3 ( ^ARENA:arena n n -- COM:array )
   {: a:^ lo1:n lo2:n :}
   a 2 CELLS-IN BYTE-VIEW {: bounds:^ :}
   2 lo1 bounds 0 BOUND!  3 lo2 bounds 1 BOUND!
   a bounds 2 6 SHAPED ;

\ A 2x3x2 R8 array from 0.
: R8-2X3X2 ( ^ARENA:arena -- COM:array )
   {: a:^ :}
   a 3 CELLS-IN BYTE-VIEW {: bounds:^ :}
   2 0 bounds 0 BOUND!  3 0 bounds 1 BOUND!
   2 0 bounds 2 BOUND!
   a bounds 3 12 SHAPED ;

\ The hex digit of n, below 16.
: HEX ( n -- n )
   dup 10 < if [char] 0 + exit then
   10 - [char] a + ;

\ The memory slot of each element by ELEMENT>VARIANT, in
\ position order, one hex digit each.
: WALKED ( ^ARENA:arena COM:array -- str )
   {: a:^ arr:COM:array :}
   a COM:VARIANT {: x:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   arr COM:ARRAY-COUNT 0 ?do
      arr i x COM:ELEMENT>VARIANT
      x COM:VARIANT>R f>s 100 - HEX >U8  v VEC:PUSH c!
   loop
   v VEC:BYTES ;

\ The walks are .NET's, observed on CLR 4.0.30319.42000: the
\ enumerator of Marshal.GetObjectForNativeVariant's Array.
: CHECK-2X3 ( ^ARENA:arena -- )
   {: a:^ :}
   a 0 0 R8-2X3 {: arr:COM:array :}
   s" ARRAY-COUNT of a 2x3 array is 6" T-LABEL
   arr COM:ARRAY-COUNT 6 T=
   s" positions walk a 2x3 array in .NET's order" T-LABEL
   a arr WALKED s" 024135" T$= ;

: CHECK-2X3X2 ( ^ARENA:arena -- )
   {: a:^ :}
   a R8-2X3X2 {: arr:COM:array :}
   s" ARRAY-COUNT of a 2x3x2 array is 12" T-LABEL
   arr COM:ARRAY-COUNT 12 T=
   s" positions walk a 2x3x2 array in .NET's order" T-LABEL
   a arr WALKED s" 06284a17395b" T$=
   a COM:VARIANT {: x:^ :}
   s" ELEMENT>VARIANT at ARRAY-COUNT throws E-COM" T-LABEL
   [: arr 12 x COM:ELEMENT>VARIANT ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX
   s" ELEMENT>VARIANT before position 0 throws E-COM" T-LABEL
   [: arr -1 x COM:ELEMENT>VARIANT ;] COM:E-COM TTHROWSQ
   CHECK-BAD-INDEX ;

\ Position 1 of the 2x3 from 1 and 5 is element (1, 6),
\ memory slot 2: .NET's second.
: CHECK-FROM-1-5 ( ^ARENA:arena -- )
   {: a:^ :}
   a 1 5 R8-2X3 {: arr:COM:array :}
   s" ARRAY-COUNT of a 2x3 array from 1 and 5 is 6" T-LABEL
   arr COM:ARRAY-COUNT 6 T=
   s" positions walk a 2x3 array from 1 and 5 in .NET's order"
   T-LABEL
   a arr WALKED s" 024135" T$=
   a COM:VARIANT {: x:^ :}
   7.5 COM:VT-R8 x COM:R>VARIANT
   x arr 1 COM:VARIANT>ELEMENT
   a COM:VARIANT {: y:^ :}
   s" VARIANT>ELEMENT at position 1 stores element (1, 6)"
   T-LABEL
   a arr 1 6 y READ-RC 0 T=
   y COM:VARIANT>R IEEE754:F64>BITS
   7.5 IEEE754:F64>BITS T= ;

: TEST-DIMENSIONS ( ^ARENA:arena -- )
   {: a:^ :}
   [: a CHECK-2X3 ;] T-CASE
   [: a CHECK-2X3X2 ;] T-CASE
   [: a CHECK-FROM-1-5 ;] T-CASE ;

\ .NET reads an array as T[] only when it is one-dimensional
\ and from 0.
: TEST-SHAPE ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:VT-I4 3 COM:NEW-ARRAY {: arr:COM:array :}
   a COM:VT-I4 0 COM:NEW-ARRAY {: empty:COM:array :}
   a COM:ARRAY-SLOT @ {: none:COM:array :}
   a FROM-ONE {: one:COM:array :}
   a SQUARE {: sq:COM:array :}
   s" ZERO-BASED? of a NEW-ARRAY is true" T-LABEL
   arr COM:ZERO-BASED? TTRUE
   s" ZERO-BASED? of an empty NEW-ARRAY is true" T-LABEL
   empty COM:ZERO-BASED? TTRUE
   s" ZERO-BASED? of a null array is false" T-LABEL
   none COM:ZERO-BASED? TFALSE
   s" ZERO-BASED? of an array from 1 is false" T-LABEL
   one COM:ZERO-BASED? TFALSE
   s" ZERO-BASED? of a 2-D array from 0 is false" T-LABEL
   sq COM:ZERO-BASED? TFALSE
   s" ARRAY-DIMS of a NEW-ARRAY is 1" T-LABEL
   arr COM:ARRAY-DIMS 1 T=
   s" ARRAY-DIMS of a null array is 0" T-LABEL
   none COM:ARRAY-DIMS 0 T=
   s" ARRAY-DIMS of a 2-D array is 2" T-LABEL
   sq COM:ARRAY-DIMS 2 T= ;

\ The option holds the text.
: SOME$= ( option<str> str -- )
   {: want:str :}
   MATCH option
      none OF false TTRUE ENDOF
      some OF want T$= ENDOF
   ;MATCH ;

: NONE? ( option<str> -- )
   MATCH option
      none OF true TTRUE ENDOF
      some OF drop false TTRUE ENDOF
   ;MATCH ;

\ A VARIANT of the VARTYPE holding a null pointer; nothing
\ to clear.
: NULL-OF ( ^ARENA:arena n -- ^COM:value )
   {: a:^ vt:n :}
   a VARIANT-SIZE ARENA:ALLOC drop {: p:^ :}
   vt p LE:U16!
   p >VALUE ;

: TEST-NULL-BSTR ( ^ARENA:arena -- )
   {: a:^ :}
   s" VARIANT>STR? of a VT_BSTR holding NULL is none"
   T-LABEL
   a a COM:VT-BSTR NULL-OF COM:VARIANT>STR? NONE?
   s" VARIANT>STR? of an empty BSTR is some empty text"
   T-LABEL
   a a s" " TEXT COM:VARIANT>STR? s" " SOME$= ;

: FILL-R8 ( ^u8 -- ) {: p:^ :}
   1.5 IEEE754:F64>BITS p LE:U64!
   -2.25 IEEE754:F64>BITS p 8 + LE:U64!
   1000000.5 IEEE754:F64>BITS p 16 + LE:U64! ;

\ An R8 array of k elements from 0, FILL-R8's when k is 3,
\ held by a VARIANT.
: R8-VARIANT ( ^ARENA:arena n -- ^COM:value )
   {: a:^ k:n :}
   a COM:VT-R8 k COM:NEW-ARRAY {: arr:COM:array :}
   k 3 = if arr [: FILL-R8 ;] COM:WITH-DATA then
   a COM:VARIANT {: x:^ :}
   arr x COM:ARRAY>VARIANT
   x ;

: BITS@ ( ^VEC:vector<r> n -- n )
   VEC:AT @ IEEE754:F64>BITS ;

\ VT_ARRAY | VT_R8 over SafeArrayCreate's array of three I4s,
\ destroyed with the arena; VariantClear never sees the VARIANT.
: I4-AS-R8 ( ^ARENA:arena -- ^COM:value )
   {: a:^ :}
   a 1 CELLS-IN BYTE-VIEW {: bound:^ :}
   3 bound LE:U32!  0 bound 4 + LE:U32!
   a COM:ARRAY-SLOT {: slot:^ :}
   COM:VT-I4 1 bound CREATE-ARRAY >ARRAY slot !
   a VARIANT-SIZE ARENA:ALLOC drop {: p:^ :}
   COM:VT-ARRAY COM:VT-R8 or p LE:U16!
   slot @ ARRAY>N p 8 + LE:U64!
   p >VALUE ;

: TEST-R8S ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:ALLOCATOR a 3 R8-VARIANT COM:VARIANT>R8S
   {: v:^ :}
   s" VARIANT>R8S reads an R8 array's count" T-LABEL
   v VEC:COUNT 3 T=
   s" VARIANT>R8S reads an R8 array's doubles in order"
   T-LABEL
   v 0 BITS@ 1.5 IEEE754:F64>BITS T=
   v 1 BITS@ -2.25 IEEE754:F64>BITS T=
   v 2 BITS@ 1000000.5 IEEE754:F64>BITS T=
   s" VARIANT>R8S of an empty R8 array is empty" T-LABEL
   a ARENA:ALLOCATOR a 0 R8-VARIANT COM:VARIANT>R8S
   VEC:COUNT 0 T=
   s" VARIANT>R8S of a null R8 array is empty" T-LABEL
   a ARENA:ALLOCATOR a COM:VT-ARRAY COM:VT-R8 or NULL-OF
   COM:VARIANT>R8S VEC:COUNT 0 T=
   a I4-AS-R8 {: x:^ :}
   s" VARIANT>R8S of an I4 array held as R8 throws E-VARIANT"
   T-LABEL
   [: a ARENA:ALLOCATOR x COM:VARIANT>R8S drop ;]
   COM:E-VARIANT TTHROWSQ ;

\ The text E-VARIANT states for a BSTR read as an integer.
: STATED ( ^COM:value -- n str )
   {: v:^ :}
   [: v COM:VARIANT>N drop ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code t ;

: TEST-MISMATCH ( ^ARENA:arena -- )
   {: a:^ :}
   a s" text" TEXT {: t:^ :}
   a 5 COM:VT-I4 NUMBER {: n:^ :}
   s" VARIANT>STR of an I4 throws E-VARIANT" T-LABEL
   [: a n COM:VARIANT>STR drop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>R of an I4 throws E-VARIANT" T-LABEL
   [: n COM:VARIANT>R fdrop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>UNKNOWN of an I4 throws E-VARIANT" T-LABEL
   [: a n COM:VARIANT>UNKNOWN drop ;] COM:E-VARIANT TTHROWSQ
   s" VARIANT>ARRAY of an I4 throws E-VARIANT" T-LABEL
   [: n COM:VARIANT>ARRAY drop ;] COM:E-VARIANT TTHROWSQ
   s" N>VARIANT of VT_BSTR throws E-VARIANT" T-LABEL
   [: 1 COM:VT-BSTR n COM:N>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   s" R>VARIANT of VT_I4 throws E-VARIANT" T-LABEL
   [: 1.0 COM:VT-I4 n COM:R>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   s" STR>VARIANT of an overlong NUL throws E-UTF8" T-LABEL
   [: s\" \xC0\x80" n COM:STR>VARIANT ;]
   UTF16:E-UTF8 TTHROWSQ
   s" a rejected STR>VARIANT leaves the I4" T-LABEL
   n COM:VARIANT>N 5 T=
   s" UNKNOWN>VARIANT of VT_I4 throws E-VARIANT" T-LABEL
   [: a COM:OUT-SLOT @ COM:VT-I4 n COM:UNKNOWN>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   s" NEW-ARRAY of VT_EMPTY throws E-VARIANT" T-LABEL
   [: a COM:VT-EMPTY 1 COM:NEW-ARRAY drop ;]
   COM:E-VARIANT TTHROWSQ
   s" VARIANT>ELEMENT of a BSTR into an I4 array throws E-VARIANT"
   T-LABEL
   [: t a COM:VT-I4 1 COM:NEW-ARRAY 0 COM:VARIANT>ELEMENT ;]
   COM:E-VARIANT TTHROWSQ
   a 9 COM:VT-I4 NUMBER {: y:^ :}
   s" REF>VARIANT to a referent of another type throws E-VARIANT"
   T-LABEL
   [: t COM:VT-I4 y COM:REF>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   s" REF>VARIANT of VT_CY throws E-VARIANT" T-LABEL
   [: n COM:VT-CY y COM:REF>VARIANT ;]
   COM:E-VARIANT TTHROWSQ
   s" a rejected REF>VARIANT leaves its argument" T-LABEL
   y COM:VARIANT>N 9 T=
   n COM:VT-I4 y COM:REF>VARIANT
   s" VARIANT>N of a by-reference VARIANT throws E-VARIANT"
   T-LABEL
   [: y COM:VARIANT>N drop ;] COM:E-VARIANT TTHROWSQ
   t STATED {: code:n text:str :}
   s" VARIANT>N of a BSTR throws E-VARIANT" T-LABEL
   code COM:E-VARIANT T=
   s" E-VARIANT's text names the expected and found types"
   T-LABEL
   text s" expected an integer type, BOOL or ERROR, found BSTR; VARIANT-TYPE answers the type to read it by"
   T$= ;

\ A copy of x in a fresh VARIANT of the arena.
: COPIED ( ^ARENA:arena ^COM:value -- ^COM:value )
   {: a:^ x:^ :}
   a COM:VARIANT {: y:^ :}
   x y COM:VARIANT>VARIANT
   y ;

\ The value cell, 8 bytes in: a BSTR's, interface's or
\ array's pointer.
: BITS ( ^COM:value -- n ) BYTE-VIEW 8 + LE:U64@ ;

: CLEARED ( ^COM:value -- )
   0 COM:VT-EMPTY rot COM:N>VARIANT ;

: R-BITS ( ^COM:value -- n )
   COM:VARIANT>R IEEE754:F64>BITS ;

: TEST-COPY-TEXT ( ^ARENA:arena -- )
   {: a:^ :}
   a s" copied" TEXT {: x:^ :}
   a x COPIED {: y:^ :}
   s" a BSTR copy holds a BSTR of its own" T-LABEL
   y BITS x BITS T<>
   s" sought" x COM:STR>VARIANT
   s" a BSTR copy keeps its text past the source" T-LABEL
   a y COM:VARIANT>STR s" copied" T$= ;

\ Copies n of type vt, sets the source to m, and checks the
\ copy's type and value under the label.
: ROUND-COPY ( ^ARENA:arena str n n n -- )
   {: a:^ label:str n:n m:n vt:n :}
   a n vt NUMBER {: x:^ :}
   a x COPIED {: y:^ :}
   m vt x COM:N>VARIANT
   label T-LABEL
   y COM:VARIANT-TYPE vt T=
   y COM:VARIANT>N n T= ;

: TEST-COPY-VALUES ( ^ARENA:arena -- )
   {: a:^ :}
   a s" an I4 copy keeps its value past the source"
   -42 5 COM:VT-I4 ROUND-COPY
   a s" a BOOL copy keeps true past the source"
   -1 0 COM:VT-BOOL ROUND-COPY
   a COM:VARIANT {: x:^ :}
   2.5 COM:VT-R8 x COM:R>VARIANT
   a x COPIED {: y:^ :}
   x CLEARED
   s" an R8 copy keeps its value past the source" T-LABEL
   y COM:VARIANT-TYPE COM:VT-R8 T=
   y R-BITS 2.5 IEEE754:F64>BITS T= ;

\ The second dictionary's reference count while x in an
\ inner arena holds it, while a copy of x does too, and once
\ x is cleared; and the interface the copy holds.
: COPY-REFS
   ( ^ARENA:arena COM:unknown ^ARENA:arena -- n n n n )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: x:^ :}
   other COM:VT-DISPATCH x COM:UNKNOWN>VARIANT
   a other REFS
   in x COPIED {: y:^ :}
   a other REFS
   x CLEARED
   a other REFS
   y BITS ;

: TEST-COPY-DISPATCH ( ^ARENA:arena -- )
   {: a:^ :}
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE
   {: other:COM:unknown :}
   a other REFS {: base:n :}
   a other [: COPY-REFS ;] ARENA:WITH
   {: held:n both:n kept:n p:n :}
   s" a DISPATCH copy holds a reference of its own" T-LABEL
   both held 1+ T=
   s" a DISPATCH copy keeps its reference past the source"
   T-LABEL kept base 1+ T=
   s" a DISPATCH copy keeps its interface" T-LABEL
   p other UNKNOWN>N T=
   s" a DISPATCH copy releases its reference with its arena"
   T-LABEL a other REFS base T= ;

\ A BSTR array holding "left" and "right", in a VARIANT.
: TEXTS ( ^ARENA:arena -- ^COM:value )
   {: a:^ :}
   a COM:VT-BSTR 2 COM:NEW-ARRAY {: arr:COM:array :}
   a s" left" TEXT arr 0 COM:VARIANT>ELEMENT
   a s" right" TEXT arr 1 COM:VARIANT>ELEMENT
   a COM:VARIANT {: x:^ :}
   arr x COM:ARRAY>VARIANT
   x ;

\ The text at position n of the array y holds.
: TEXT-AT ( ^ARENA:arena ^COM:value n -- str )
   {: a:^ y:^ n:n :}
   a COM:VARIANT {: e:^ :}
   y COM:VARIANT>ARRAY n e COM:ELEMENT>VARIANT
   a e COM:VARIANT>STR ;

: TEST-COPY-ARRAY ( ^ARENA:arena -- )
   {: a:^ :}
   a TEXTS {: x:^ :}
   a x COPIED {: y:^ :}
   s" an array copy holds an array of its own" T-LABEL
   y BITS x BITS T<>
   x CLEARED
   s" an array copy keeps its type past the source" T-LABEL
   y COM:VARIANT-TYPE COM:VT-ARRAY COM:VT-BSTR or T=
   s" an array copy keeps its texts past the source" T-LABEL
   a y 0 TEXT-AT s" left" T$=
   a y 1 TEXT-AT s" right" T$= ;

\ The second dictionary's reference count once a BSTR is
\ copied over a VARIANT in an inner arena that holds it; the
\ copy's text.
: OVERWRITTEN
   ( ^ARENA:arena COM:unknown ^ARENA:arena -- n str )
   {: a:^ other:COM:unknown in:^ :}
   in COM:VARIANT {: y:^ :}
   other COM:VT-DISPATCH y COM:UNKNOWN>VARIANT
   in s" over" TEXT y COM:VARIANT>VARIANT
   a other REFS
   a y COM:VARIANT>STR ;

: TEST-COPY-OVER ( ^ARENA:arena -- )
   {: a:^ :}
   a s" held" TEXT {: y:^ :}
   a s" over" TEXT y COM:VARIANT>VARIANT
   s" a copy over a BSTR holds the source's text" T-LABEL
   a y COM:VARIANT>STR s" over" T$=
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE
   {: other:COM:unknown :}
   a other REFS {: base:n :}
   a other [: OVERWRITTEN ;] ARENA:WITH {: refs:n s:str :}
   s" a copy over an interface releases it" T-LABEL
   refs base T=
   s" a copy over an interface holds the source's text"
   T-LABEL
   s s" over" T$=
   s" its arena leaves the interface no extra reference"
   T-LABEL
   a other REFS base T= ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a DICTIONARY IDICTIONARY COM:CREATE-INSTANCE
   {: d:COM:unknown :}
   a d TEST-ITEMS
   a d TEST-DATE
   a d TEST-ARRAY
   a d TEST-ELEMENTS
   a d TEST-DISPATCH
   a TEST-POSITIONS
   a d TEST-INTERFACES
   a TEST-MISSING
   a TEST-RECORDS
   a TEST-NULL
   a TEST-DIMENSIONS
   a TEST-SHAPE
   a TEST-GRID
   a TEST-NULL-BSTR
   a TEST-R8S
   a TEST-MISMATCH
   a TEST-COPY-TEXT
   a TEST-COPY-VALUES
   a TEST-COPY-DISPATCH
   a TEST-COPY-ARRAY
   a TEST-COPY-OVER ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
