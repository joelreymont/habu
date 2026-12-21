\ com-variant.f - COM values in VARIANTs and SAFEARRAYs,
\ package COM. VARIANT answers a zeroed VARIANT (VT_EMPTY),
\ cleared by VariantClear at its arena's release, unless
\ RELEASE-IF's gate refuses, and by each setter before it
\ stores; the BSTR, interface or array copy a setter stores
\ is the variant's own. A getter but VARIANT>R8S reads only
\ the types it names, VT_BYREF never, and throws E-VARIANT
\ with the found and expected types otherwise. REF>VARIANT
\ makes a by-reference argument pointing into another
\ variant, its referent: the member a call passes it to
\ writes the referent, which the getter of its type reads.
\ ARRAY-COUNT, ELEMENT>VARIANT and VARIANT>ELEMENT take
\ arrays of any number of dimensions: a position counts the
\ elements in the order .NET enumerates the Array its
\ interop makes of the SAFEARRAY, as .NET 10's olevariant.cpp
\ CreateArrayRefForSafeArray and TransposeArrayData build it,
\ the last dimension varying fastest, each from its lower
\ bound.
\ ARRAY-DIMS, ARRAY-BOUND and ZERO-BASED? give an array's
\ shape, and INDEXED>VARIANT reads an element by its indices.
\ NEW-ARRAY and NEW-RECORDS make arrays of one dimension
\ from 0, destroyed at their arena's release unless
\ RELEASE-IF's gate refuses.
\ VARIANT>VARIANT is a setter whose source may hold any
\ type, VT_BYREF included.
\ The field words copy a BSTR, interface or VARIANT field of
\ a native record, at its address, to and from Habu values,
\ as .NET marshals a record's fields: a copy out never takes
\ the field's own, a copy in gives the field its own, which
\ the FREE, RELEASE and CLEAR words give back. RECORDS> and
\ >RECORDS copy a record array to and from a vector, a body
\ copying each element's fields.
\ STORAGE CLASS. TASK-LOCAL: the cell SafeArrayGetVartype,
\ SafeArrayCopy and SafeArrayAccessData answer into.
\ CALLER-OWNED: the indices INDEXED>VARIANT, ELEMENT>VARIANT
\ and VARIANT>ELEMENT pass, a heap block freed before each
\ returns or throws.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/adt/option.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/float32.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/task.f
require src/lib/vector.f
require src/lib/adt/nullable.f

package COM
public

\ An x64 VARIANT: the VARTYPE in the low 16 bits of the
\ first cell, the value in the second, a record's
\ IRecordInfo in the third.
STRUCTURE value OPAQUE DERIVE addr
   FIELD vt n
   FIELD data n
   FIELD extra n
;STRUCTURE

\ A SAFEARRAY pointer.
NEWTYPE array

private

LIBRARY oleaut32.dll
FUNCTION: CLEAR-VARIANT VariantClear
   ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: COPY-VARIANT VariantCopy
   ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: CREATE-VECTOR SafeArrayCreateVector
   ( n n n -- n ) ;FUNCTION
FUNCTION: CREATE-VECTOR-EX SafeArrayCreateVectorEx
   ( n n n n -- n ) ;FUNCTION
FUNCTION: DESTROY-ARRAY SafeArrayDestroy
   ( n -- i32 ) ;FUNCTION
FUNCTION: COPY-ARRAY SafeArrayCopy
   ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: ARRAY-VARTYPE SafeArrayGetVartype
   ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: ACCESS-DATA SafeArrayAccessData
   ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: UNACCESS-DATA SafeArrayUnaccessData
   ( n -- i32 ) ;FUNCTION
FUNCTION: RECORD-INFO-OF GetRecordInfoFromTypeInfo
   ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: GET-ELEMENT SafeArrayGetElement
   ( n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: PUT-ELEMENT SafeArrayPutElement
   ( n ^u8 ^u8 -- i32 ) ;FUNCTION

$4000 constant VT-BYREF
\ A SAFEARRAY's cDims (u16) and its first bound's cElements
\ (u32) and lLbound (i32).
0 constant DIMS-AT
24 constant COUNT-AT
\ A SAFEARRAY's cbElements (u32).
4 constant SIZE-AT
28 constant BOUND-AT
\ A SAFEARRAYBOUND's bytes; rgsabound holds dimension 1's
\ last.
8 constant BOUND-BYTES

CAST: >VALUE ( ^u8 -- ^value )
CAST: >ARRAY ( n -- array )
CAST: ARRAY>N ( array -- n )
\ A SAFEARRAY pointer, none for a null array.
CAST: ARRAY>BYTES ( array -- nullable<u8> )
CAST: >ARRAY-CELL ( ^u8 -- ^array )
CAST: >UNKNOWN ( n -- unknown )
CAST: >BYTES ( n -- ^u8 )

TASK:+USER ANSWER n

\ A VARIANT's action: one not VT_EMPTY is cleared unless
\ RELEASE-IF's gate refuses, and then never.
: CLEAR-HELD ( ^u8 -- )
   {: p:^ :}
   p >VALUE VALUE-VT @ $FFFF and VT-EMPTY = if exit then
   RELEASE? if p CLEAR-VARIANT drop then ;

\ An ARRAY-SLOT's action: a held array is destroyed unless
\ RELEASE-IF's gate refuses, and then never.
: DESTROY-HELD ( ^u8 -- )
   CELL-VIEW @ {: p:n :}
   p 0= if exit then
   RELEASE? if p DESTROY-ARRAY drop then ;

: CLEAR ( ^value -- )
   FRESH BYTE-VIEW CLEAR-VARIANT CHECKED ;

: STORE ( n n ^value -- )
   {: v:n vt:n x:^ :}
   v x VALUE-DATA !
   vt x VALUE-VT ! ;

: BASE-TEXT ( n -- )
   {: t:n :}
   t VT-NAME {: s:str :}
   s STR:LEN 0<> if s REASON:APPEND exit then
   s" VARTYPE " REASON:APPEND t FMT:INT$ REASON:APPEND ;

: TYPE-TEXT ( n -- )
   {: vt:n :}
   vt VT-BYREF and 0<> if s" BYREF " REASON:APPEND then
   vt VT-ARRAY and 0<> if s" ARRAY of " REASON:APPEND then
   vt $FFF and BASE-TEXT ;

\ Throws E-VARIANT for VARTYPE n where the first text's
\ types were expected, the second text its fix.
: MISMATCH ( n str str -- )
   {: vt:n want:str fix:str :}
   REASON:OPEN
   REASON:EXPECTED want REASON:APPEND
   REASON:FOUND vt TYPE-TEXT
   REASON:FIX fix REASON:APPEND
   E-VARIANT REASON:STOP ;

: HELD-MISMATCH ( n str -- )
   s" VARIANT-TYPE answers the type to read it by"
   MISMATCH ;

: SET-MISMATCH ( n str -- )
   s" set the value with the setter of its type" MISMATCH ;

\ An integer VARTYPE's width in bits, 0 for any other type.
: WIDTH ( n -- n )
   {: vt:n :}
   vt VT-I1 = vt VT-UI1 = or if 8 exit then
   vt VT-I2 = vt VT-UI2 = or vt VT-BOOL = or if 16 exit then
   vt VT-I4 = vt VT-UI4 = or vt VT-INT = or vt VT-UINT = or
   vt VT-ERROR = or if 32 exit then
   vt VT-I8 = vt VT-UI8 = or if 64 exit then
   0 ;

\ ERROR, an HRESULT, is unsigned: it reads as its 32 bits.
: SIGNED? ( n -- bool )
   {: vt:n :}
   vt VT-I1 = vt VT-I2 = or vt VT-I4 = or vt VT-INT = or
   vt VT-BOOL = or ;

: LOW-BITS ( n n -- n )
   {: v:n w:n :}
   w 64 = if v exit then
   v 1 w lshift 1- and ;

\ Sign-extends a w-bit value.
: EXTEND ( n n -- n )
   {: v:n w:n :}
   1 w 1- lshift {: m:n :}
   v m xor m - ;

: NO-VALUE? ( n -- bool )
   {: vt:n :}
   vt VT-EMPTY = vt VT-NULL = or ;

: INTERFACE? ( n -- bool )
   {: vt:n :}
   vt VT-UNKNOWN = vt VT-DISPATCH = or ;

: REAL? ( n -- bool )
   {: vt:n :}
   vt VT-R4 = vt VT-R8 = or vt VT-DATE = or ;

\ VARIANT_TRUE is -1, Habu's true.
: BOOL-BITS ( n -- n ) 0<> if -1 exit then 0 ;

public

: VARIANT ( ^ARENA:arena -- ^value )
   VALUE-BYTES [: CLEAR-HELD ;] ARENA:ALLOC-DISPOSE drop
   >VALUE ;

: VARIANT-TYPE ( ^value -- n ) VALUE-VT @ $FFFF and ;

: N>VARIANT ( n n ^value -- )
   {: v:n vt:n x:^ :}
   vt NO-VALUE? if x CLEAR 0 vt x STORE exit then
   vt WIDTH {: w:n :}
   w 0= if
      vt s" an integer type, BOOL, ERROR, EMPTY or NULL"
      SET-MISMATCH
   then
   vt VT-BOOL = if v BOOL-BITS else v then {: bits:n :}
   x CLEAR
   bits w LOW-BITS vt x STORE ;

: R>VARIANT ( r n ^value -- )
   {: v:r vt:n x:^ :}
   vt REAL? 0= if vt s" R4, R8 or DATE" SET-MISMATCH then
   x CLEAR
   vt VT-R4 = if v F32:NARROW else v IEEE754:F64>BITS then
   vt x STORE ;

: STR>VARIANT ( str ^value -- )
   {: s:str x:^ :}
   s NEW-BSTR {: b:n :}
   x [: CLEAR ;] catch {: code:n :}
   code 0<> if b SYS-FREE code throw then
   b VT-BSTR x STORE ;

\ A null interface is stored as null.
: UNKNOWN>VARIANT ( unknown n ^value -- )
   {: u:unknown vt:n x:^ :}
   vt INTERFACE? 0= if
      vt s" UNKNOWN or DISPATCH" SET-MISMATCH
   then
   x CLEAR
   u UNKNOWN>N {: p:n :}
   p 0<> if p ADDREF then
   p vt x STORE ;

: ARRAY>VARIANT ( array ^value -- )
   {: arr:array x:^ :}
   FRESH
   arr ARRAY>N ANSWER BYTE-VIEW ARRAY-VARTYPE CHECKED
   ANSWER @ $FFFF and {: vt:n :}
   FRESH
   arr ARRAY>N ANSWER BYTE-VIEW COPY-ARRAY CHECKED
   ANSWER @ {: copy:n :}
   x [: CLEAR ;] catch {: code:n :}
   code 0<> if copy DESTROY-ARRAY drop code throw then
   copy VT-ARRAY vt or x STORE ;

\ A VT_BYREF x copies its pointer, AddRefing nothing behind
\ it, as Microsoft's VariantCopy documentation states.
: VARIANT>VARIANT ( ^value ^value -- )
   {: x:^ y:^ :}
   FRESH
   y BYTE-VIEW x BYTE-VIEW COPY-VARIANT CHECKED ;

private

: REFERENT? ( n -- bool )
   VT-ARRAY invert and {: vt:n :}
   vt WIDTH 0<>  vt REAL? or  vt INTERFACE? or
   vt VT-BSTR = or ;

: REF-MISMATCH ( n -- )
   s" VARIANT; an integer type, BOOL, ERROR, R4, R8, DATE, BSTR, UNKNOWN or DISPATCH; or an ARRAY of one of those"
   s" pass the VARTYPE the parameter points at" MISMATCH ;

: HELD-REF-MISMATCH ( n -- )
   s" EMPTY or the VARTYPE the parameter points at"
   s" set the referent with the setter of that type, or leave it EMPTY"
   MISMATCH ;

: REF-VALUE ( ^value n ^value -- )
   {: x:^ vt:n y:^ :}
   x VARIANT-TYPE {: held:n :}
   held VT-EMPTY = if 0 vt x STORE then
   held VT-EMPTY <> held vt <> and if
      held HELD-REF-MISMATCH
   then
   y CLEAR
   x VALUE-DATA FFI:>CELL  VT-BYREF vt or  y STORE ;

public

\ y is valid while its referent x is; clearing y leaves x,
\ which owns what the member stores. An [out] member frees
\ nothing x held: pass x EMPTY.
: REF>VARIANT ( ^value n ^value -- )
   {: x:^ vt:n y:^ :}
   vt VT-VARIANT = if
      y CLEAR
      x FFI:>CELL VT-BYREF VT-VARIANT or y STORE exit
   then
   vt REFERENT? 0= if vt REF-MISMATCH then
   x vt y REF-VALUE ;

: VARIANT>N ( ^value -- n )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt WIDTH {: w:n :}
   w 0= if
      vt s" an integer type, BOOL or ERROR" HELD-MISMATCH
   then
   x VALUE-DATA @ w LOW-BITS {: v:n :}
   vt SIGNED? if v w EXTEND exit then
   v ;

: VARIANT>R ( ^value -- r )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt REAL? 0= if vt s" R4, R8 or DATE" HELD-MISMATCH then
   x VALUE-DATA @ {: bits:n :}
   vt VT-R4 = if bits F32:WIDEN exit then
   bits IEEE754:BITS>F64 ;

\ A copy in the arena; the variant keeps its BSTR. A null
\ BSTR is the empty text.
: VARIANT>STR ( ^ARENA:arena ^value -- str )
   {: a:^ x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt VT-BSTR <> if vt s" BSTR" HELD-MISMATCH then
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   x VALUE-DATA @ {: b:n :}
   b 0<> if b v COPY-BSTR then
   v VEC:BYTES ;

\ As VARIANT>STR, but none for a null BSTR, which .NET reads
\ as a null string, and some of the text, maybe empty,
\ otherwise.
: VARIANT>STR? ( ^ARENA:arena ^value -- option<str> )
   {: a:^ x:^ :}
   x VARIANT-TYPE VT-BSTR = if
      x VALUE-DATA @ 0= if OPTION:NONE exit then
   then
   a x VARIANT>STR OPTION:SOME ;

\ AddRef'd and released with the arena; a null interface
\ answers null.
: VARIANT>UNKNOWN ( ^ARENA:arena ^value -- unknown )
   {: a:^ x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt INTERFACE? 0= if
      vt s" UNKNOWN or DISPATCH" HELD-MISMATCH
   then
   a OUT-SLOT {: out:^ :}
   x VALUE-DATA @ {: p:n :}
   p 0<> if p ADDREF then
   p >UNKNOWN out !
   out @ ;

\ Borrowed: valid while the variant holds it.
: VARIANT>ARRAY ( ^value -- array )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt VT-ARRAY and 0= vt VT-BYREF and 0<> or if
      vt s" an ARRAY" HELD-MISMATCH
   then
   x VALUE-DATA @ >ARRAY ;

\ A cell for an array out-parameter, zero until a method
\ writes one there; that array is destroyed with the arena,
\ a cell still 0 destroys nothing.
: ARRAY-SLOT ( ^ARENA:arena -- ^array )
   1 cells [: DESTROY-HELD ;] ARENA:ALLOC-DISPOSE drop
   >ARRAY-CELL ;

private

\ SafeArrayCreateVector and its Ex form answer null, not an
\ HRESULT, for want of memory once the element type is one
\ they take.
: MADE ( n ^array -- array )
   {: p:n out:^ :}
   p 0= if E-OUTOFMEMORY FAIL then
   p >ARRAY out !
   out @ ;

: ELEMENT? ( n -- bool )
   {: vt:n :}
   vt WIDTH 0<>  vt REAL? or  vt INTERFACE? or
   vt VT-BSTR = or  vt VT-VARIANT = or ;

\ rgsabound[k], the bound of dimension ARRAY-DIMS - k.
: NTH-BOUND ( ^u8 n -- ^u8 ) BOUND-BYTES * + COUNT-AT + ;

public

: NEW-ARRAY ( ^ARENA:arena n n -- array )
   {: a:^ vt:n count:n :}
   vt ELEMENT? 0= if
      vt s" an integer type, BOOL, ERROR, R4, R8, DATE, BSTR, VARIANT, UNKNOWN or DISPATCH"
      s" pass the element's VARTYPE; NEW-RECORDS makes an array of records"
      MISMATCH
   then
   a ARRAY-SLOT {: out:^ :}
   FRESH
   vt 0 count CREATE-VECTOR out MADE ;

: RECORD-INFO ( ^ARENA:arena unknown -- unknown )
   {: a:^ type-info:unknown :}
   a OUT-SLOT {: out:^ :}
   FRESH
   type-info UNKNOWN>N out BYTE-VIEW RECORD-INFO-OF CHECKED
   out @ ;

: NEW-RECORDS ( ^ARENA:arena unknown n -- array )
   {: a:^ info:unknown count:n :}
   a ARRAY-SLOT {: out:^ :}
   FRESH
   VT-RECORD 0 count info UNKNOWN>N CREATE-VECTOR-EX
   out MADE ;

\ The array's element count, its dimensions' counts
\ multiplied, 0 for a null array: the count of .NET's Array.
: ARRAY-COUNT ( array -- n )
   ARRAY>BYTES MATCH nullable
      none OF 0 exit ENDOF
      some OF ENDOF
   ;MATCH {: p:^ :}
   1  p DIMS-AT + LE:U16@ 0 ?do
      p i NTH-BOUND LE:U32@ *
   loop ;

\ The array's dimension count, 0 for a null array.
: ARRAY-DIMS ( array -- n )
   ARRAY>BYTES MATCH nullable
      none OF 0 exit ENDOF
      some OF ENDOF
   ;MATCH DIMS-AT + LE:U16@ ;

\ True only for a non-null array of one dimension whose
\ lower bound is 0, the shape .NET reads as T[].
: ZERO-BASED? ( array -- bool )
   ARRAY>BYTES MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: p:^ :}
   p DIMS-AT + LE:U16@ 1 <> if false exit then
   p BOUND-AT + LE:S32@ 0= ;

: ARRAY-TYPE ( array -- n )
   FRESH
   ARRAY>N ANSWER BYTE-VIEW ARRAY-VARTYPE CHECKED
   ANSWER @ $FFFF and ;

private

: DATA-BODY ( R ^u8 [ R ^u8 -- S ] -- S ) execute ;

public

\ Runs the body with the elements' address while the array
\ is locked, and unlocks it however the body ends; a null
\ array's body gets the address of no bytes, and nothing is
\ locked.
: WITH-DATA ( R array [ R &^u8 -- S ] -- S )
   {: arr:array body :}
   arr ARRAY>BYTES MATCH nullable
      none OF s" " STR:DATA body DATA-BODY exit ENDOF
      some OF drop ENDOF
   ;MATCH
   FRESH
   arr ARRAY>N ANSWER BYTE-VIEW ACCESS-DATA CHECKED
   ANSWER @ >BYTES {: p:^ :}
   p body [: DATA-BODY ;]
   [: arr ARRAY>N UNACCESS-DATA drop ;] finally ;

private

\ The vector is made once the lock is held: a lock that
\ fails makes none.
: READ-R8 ( ^ALLOC:allocator n ^u8 -- ^VEC:vector<r> )
   {: al:^ k:n p:^ :}
   al k [type] r VEC:NEW-N {: v:^ :}
   k 0 ?do
      p i 8 * + LE:U64@ IEEE754:BITS>F64  v i VEC:AT !
   loop
   v ;

\ An R8 array's count; another element size throws E-VARIANT, where .NET
\ throws SafeArrayTypeMismatchException.
: R8-COUNT ( ^u8 -- n ) {: p:^ :}
   p SIZE-AT + LE:U32@ 8 <> if
      VT-ARRAY VT-R8 or s" an array of 8-byte elements" HELD-MISMATCH
   then
   p COUNT-AT + LE:U32@ ;

public

\ The doubles of the array x holds, in the allocator; a null
\ array's are none. x holds a one-dimensional VT_ARRAY|VT_R8
\ array, as nothing here checks but its 8-byte elements.
: VARIANT>R8S ( ^ALLOC:allocator ^value -- ^VEC:vector<r> )
   {: al:^ x:^ :}
   x VALUE-DATA @ >ARRAY {: arr:array :}
   arr ARRAY>BYTES MATCH nullable
      none OF 0 ENDOF
      some OF R8-COUNT ENDOF
   ;MATCH {: k:n :}
   al k arr [: READ-R8 ;] WITH-DATA ;

private

\ DISP_E_BADINDEX, SafeArrayGetElement's answer for an index
\ out of bounds.
$8002000B constant BAD-INDEX

\ Throws DISP_E_BADINDEX for an index outside a LONG.
: IN-LONG ( n -- n )
   {: i:n :}
   i -2147483648 < i 2147483647 > or if
      FRESH BAD-INDEX FAIL
   then
   i ;

\ rest's index in rgsabound[k], from its lower bound, into
\ at; answers the rest for the dimensions before it.
: PUT-DIGIT ( ^u8 n n ^u8 -- n )
   {: p:^ k:n rest:n at:^ :}
   p k NTH-BOUND {: q:^ :}
   rest q LE:U32@ /mod {: digit:n higher:n :}
   q BOUND-AT COUNT-AT - + LE:S32@ digit + IN-LONG
   at  p DIMS-AT + LE:U16@ 1- k - 4 * +  LE:U32!
   higher ;

\ Position n's rgIndices into at, dimension 1's first as
\ SafeArrayGetElement reads them.
: PUT-POSITION ( ^u8 n ^u8 -- )
   {: p:^ n:n at:^ :}
   n  p DIMS-AT + LE:U16@ 0 ?do
      p i rot at PUT-DIGIT
   loop drop ;

\ The array's element type, one a VARIANT holds by value.
: ELEMENT-TYPE ( array -- n )
   ARRAY-TYPE {: vt:n :}
   vt ELEMENT? 0= if
      vt VT-ARRAY or
      s" an array of an integer type, BOOL, ERROR, R4, R8, DATE, BSTR, VARIANT, UNKNOWN or DISPATCH"
      s" WITH-DATA reads and writes records" MISMATCH
   then
   vt ;

\ Empties x for an element of type vt, answering where
\ SafeArrayGetElement writes it: x itself for a VARIANT.
: EMPTIED ( ^value n -- ^u8 )
   {: x:^ vt:n :}
   x CLEAR
   0 VT-EMPTY x STORE
   vt VT-VARIANT = if x BYTE-VIEW exit then
   x VALUE-DATA BYTE-VIEW ;

\ What SafeArrayPutElement copies from: a BSTR or an
\ interface itself, the address of any other value.
: PUT-VALUE ( ^value n -- ^u8 )
   {: x:^ vt:n :}
   x VARIANT-TYPE {: held:n :}
   held vt <> if
      held vt VT-NAME
      s" set the VARIANT to the array's element type"
      MISMATCH
   then
   vt VT-BSTR = vt INTERFACE? or if
      x VALUE-DATA @ >BYTES exit
   then
   x VALUE-DATA BYTE-VIEW ;

\ Runs the body with position n's rgIndices; n outside 0 to
\ ARRAY-COUNT - 1, or of a null array, throws DISP_E_BADINDEX.
: AT-POSITION ( array n [ ^u8 -- ] -- )
   {: arr:array n:n body :}
   FRESH
   n 0<  n arr ARRAY-COUNT >= or if BAD-INDEX FAIL then
   arr ARRAY>N >BYTES {: p:^ :}
   HEAP:ALLOCATOR p DIMS-AT + LE:U16@ 4 * ALLOC:BYTES drop
   {: at:^ :}
   [: p n at PUT-POSITION  at body execute ;]
   [: HEAP:ALLOCATOR at ALLOC:FREE ;] finally ;

\ A copy of the element at rgIndices at into x.
: GET-AT ( ^u8 array ^value -- )
   {: at:^ arr:array x:^ :}
   arr ELEMENT-TYPE {: vt:n :}
   x vt EMPTIED {: dest:^ :}
   FRESH
   arr ARRAY>N at dest GET-ELEMENT CHECKED
   vt VT-VARIANT <> if vt x VALUE-VT ! then ;

\ Stores a copy of x at rgIndices at.
: PUT-AT ( ^u8 ^value array -- )
   {: at:^ x:^ arr:array :}
   arr ELEMENT-TYPE {: vt:n :}
   vt VT-VARIANT = if x BYTE-VIEW else x vt PUT-VALUE then
   {: src:^ :}
   FRESH
   arr ARRAY>N at src PUT-ELEMENT CHECKED ;

public

\ A copy of the element at position n, the element VARIANT
\ itself in an array of VARIANT; the BSTR, interface or
\ array copied is the variant's own.
: ELEMENT>VARIANT ( array n ^value -- )
   {: arr:array n:n x:^ :}
   arr n [: arr x GET-AT ;] AT-POSITION ;

\ Stores a copy at position n: the VARIANT itself in an
\ array of VARIANT, else its value, of the element type. The
\ variant keeps its own.
: VARIANT>ELEMENT ( ^value array n -- )
   {: x:^ arr:array n:n :}
   arr n [: x arr PUT-AT ;] AT-POSITION ;

private

\ The SAFEARRAYBOUND of dimension d.
: BOUND-OF ( array n -- ^u8 )
   {: arr:array d:n :}
   FRESH
   arr ARRAY>BYTES MATCH nullable
      none OF BAD-INDEX FAIL ENDOF
      some OF ENDOF
   ;MATCH {: p:^ :}
   p DIMS-AT + LE:U16@ {: dims:n :}
   d 1 < d dims > or if BAD-INDEX FAIL then
   p  dims d -  NTH-BOUND ;

\ Throws E-VARIANT for k indices into n dimensions.
: INDEX-MISMATCH ( n n -- )
   {: dims:n k:n :}
   REASON:OPEN
   REASON:EXPECTED dims FMT:INT$ REASON:APPEND
   s"  indices, one per dimension" REASON:APPEND
   REASON:FOUND k FMT:INT$ REASON:APPEND
   REASON:FIX s" pass ARRAY-DIMS indices" REASON:APPEND
   E-VARIANT REASON:STOP ;

\ rgIndices as SafeArrayGetElement reads them: LONGs,
\ dimension 1's first, not reversed as rgsabound is.
: PUT-INDICES ( ^VEC:vector<n> ^u8 -- )
   {: v:^ at:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT @ IN-LONG  at i 4 * + LE:U32!
   loop ;

: READ-AT ( array ^VEC:vector<n> ^u8 ^value -- )
   {: arr:array v:^ at:^ x:^ :}
   v at PUT-INDICES
   at arr x GET-AT ;

public

\ Dimension n's lower bound and element count; dimensions
\ count from 1, the leftmost, as SafeArrayGetLBound's do.
: ARRAY-BOUND ( array n -- n n )
   BOUND-OF {: q:^ :}
   q BOUND-AT COUNT-AT - + LE:S32@
   q LE:U32@ ;

\ A copy of the element at one index per dimension, given in
\ dimension order, as ELEMENT>VARIANT copies one.
: INDEXED>VARIANT ( array ^VEC:vector<n> ^value -- )
   {: arr:array v:^ x:^ :}
   arr ARRAY-DIMS {: dims:n :}
   dims 0= if FRESH BAD-INDEX FAIL then
   v VEC:COUNT {: k:n :}
   k dims <> if dims k INDEX-MISMATCH then
   HEAP:ALLOCATOR dims 4 * ALLOC:BYTES drop {: at:^ :}
   [: arr v at x READ-AT ;]
   [: HEAP:ALLOCATOR at ALLOC:FREE ;] finally ;


\ The record words. A field's ^u8 is its address in a native
\ record; a field may sit at any alignment the record's
\ packing gives it.

\ The text of the field's BSTR, copied into the arena; the
\ BSTR stays the field's. A null BSTR is the empty text.
: FIELD>STR ( ^ARENA:arena ^u8 -- str )
   {: a:^ p:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   p LE:U64@ {: b:n :}
   b 0<> if b v COPY-BSTR then
   v VEC:BYTES ;

\ As FIELD>STR, but none for a null BSTR, which .NET reads as
\ a null string.
: FIELD>STR? ( ^ARENA:arena ^u8 -- option<str> )
   {: a:^ p:^ :}
   p LE:U64@ 0= if OPTION:NONE exit then
   a p FIELD>STR OPTION:SOME ;

\ A new BSTR of the text into a zero field, the field's to
\ free with FREE-STR-FIELD.
: STR>FIELD ( str ^u8 -- )
   {: s:str p:^ :}
   s NEW-BSTR p LE:U64! ;

\ Frees the field's BSTR and zeroes the field.
: FREE-STR-FIELD ( ^u8 -- )
   {: p:^ :}
   p LE:U64@ SYS-FREE
   0 p LE:U64! ;

\ The field's interface with one more reference, released
\ with the arena; a null field answers null.
: FIELD>UNKNOWN ( ^ARENA:arena ^u8 -- unknown )
   {: a:^ p:^ :}
   a OUT-SLOT {: out:^ :}
   p LE:U64@ {: u:n :}
   u 0<> if u ADDREF then
   u >UNKNOWN out !
   out @ ;

\ Stores the interface into a zero field with one more
\ reference, the field's to give back with
\ RELEASE-UNKNOWN-FIELD; null stores null.
: UNKNOWN>FIELD ( unknown ^u8 -- )
   {: u:unknown p:^ :}
   u UNKNOWN>N {: n:n :}
   n 0<> if n ADDREF then
   n p LE:U64! ;

\ Releases the field's interface and zeroes the field, unless
\ RELEASE-IF's gate refuses, which leaves both for good.
: RELEASE-UNKNOWN-FIELD ( ^u8 -- )
   {: p:^ :}
   p LE:U64@ {: u:n :}
   u 0= if exit then
   RELEASE? 0= if exit then
   0 p LE:U64!
   u RELEASE ;

\ None for a VT_EMPTY field, else a VariantCopy of it in a
\ VARIANT of the arena; the field keeps its own.
: FIELD>VARIANT ( ^ARENA:arena ^u8 -- nullable<value> )
   {: a:^ p:^ :}
   p LE:U16@ VT-EMPTY = if NULLABLE:NONE exit then
   a VARIANT {: x:^ :}
   FRESH
   x BYTE-VIEW p COPY-VARIANT CHECKED
   x NULLABLE:SOME ;

\ A VariantCopy of the value into a zero field, the field's to
\ clear with CLEAR-VARIANT-FIELD; none leaves it VT_EMPTY.
: VARIANT>FIELD ( nullable<value> ^u8 -- )
   {: x:nullable<value> p:^ :}
   x MATCH nullable
      none OF ENDOF
      some OF {: v:^ :}
         FRESH
         p v BYTE-VIEW COPY-VARIANT CHECKED
      ENDOF
   ;MATCH ;

\ VariantClear of the field, unless RELEASE-IF's gate refuses.
: CLEAR-VARIANT-FIELD ( ^u8 -- ) CLEAR-HELD ;

private

\ Throws E-VARIANT for an array not of one dimension from 0.
: SHAPE-MISMATCH ( ^u8 -- )
   {: p:^ :}
   p DIMS-AT + LE:U16@ {: dims:n :}
   REASON:OPEN
   REASON:EXPECTED
   s" an array of one dimension from 0" REASON:APPEND
   REASON:FOUND
   dims 1 = if
      s" one dimension from " REASON:APPEND
      p BOUND-AT + LE:S32@ FMT:INT$ REASON:APPEND
   else
      dims FMT:INT$ REASON:APPEND
      s"  dimensions" REASON:APPEND
   then
   REASON:FIX
   s" record arrays are read as .NET reads T[]"
   REASON:APPEND
   E-VARIANT REASON:STOP ;

\ Throws E-VARIANT unless the array's elements are n bytes;
\ .NET checks no record's size and steps by its own.
: ELEMENT-SIZE ( ^u8 n -- )
   {: p:^ n:n :}
   p SIZE-AT + LE:U32@ {: got:n :}
   got n = if exit then
   REASON:OPEN
   REASON:EXPECTED s" elements of " REASON:APPEND
   n FMT:INT$ REASON:APPEND s"  bytes" REASON:APPEND
   REASON:FOUND got FMT:INT$ REASON:APPEND
   s"  bytes" REASON:APPEND
   REASON:FIX
   s" pass the record's size in its type library"
   REASON:APPEND
   E-VARIANT REASON:STOP ;

\ The count of a non-null array of VT_RECORD, one dimension
\ from 0 and elements of n bytes; E-VARIANT for any other.
: RECORD-COUNT ( array n -- n )
   {: arr:array n:n :}
   arr ARRAY-TYPE {: vt:n :}
   vt VT-RECORD <> if
      vt VT-ARRAY or s" an ARRAY of RECORD"
      s" ARRAY-TYPE answers the type to read it by" MISMATCH
   then
   arr ARRAY>N >BYTES {: p:^ :}
   arr ZERO-BASED? 0= if p SHAPE-MISMATCH then
   p n ELEMENT-SIZE
   p COUNT-AT + LE:U32@ ;

: READ-EACH ( ^u8 ^ARENA:arena ^VEC:vector<t> n [ ^ARENA:arena ^u8 ^t -- ] -- )
   {: p:^ a:^ v:^ n:n body :}
   v VEC:COUNT 0 ?do
      a  p i n * +  v i VEC:AT  body execute
   loop ;

: WRITE-EACH ( ^u8 ^VEC:vector<t> n [ ^t ^u8 -- ] -- )
   {: p:^ v:^ n:n body :}
   v VEC:COUNT 0 ?do
      v i VEC:AT  p i n * +  body execute
   loop ;

public

\ A new vector in the arena of the records the array holds,
\ the body copying each, at its n bytes, into its element
\ while the array is locked; none for a null array. The array
\ must be VT_RECORD, of one dimension from 0, with elements of
\ n bytes, else E-VARIANT; it stays the caller's.
: RECORDS> ( ^ARENA:arena array n width<t> [ ^ARENA:arena ^u8 ^t -- ] -- nullable<VEC:vector<t>> )
   {: a:^ arr:array n:n w body :}
   arr ARRAY>BYTES MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF drop ENDOF
   ;MATCH
   arr n RECORD-COUNT {: k:n :}
   a ARENA:ALLOCATOR k w VEC:NEW-N {: v:^ :}
   arr [: a v n body READ-EACH ;] WITH-DATA
   v NULLABLE:SOME ;

\ A VT_RECORD array of the vector's count, one dimension from
\ 0, made with the IRecordInfo into the slot, a slot still 0,
\ which destroys it, its records' fields cleared, at its
\ arena's release; the body copies each element into its
\ record, zeroed, while the array is locked. E-VARIANT unless
\ the IRecordInfo's records are n bytes.
: >RECORDS ( unknown ^VEC:vector<t> n [ ^t ^u8 -- ] ^array -- )
   {: info:unknown v:^ n:n body out:^ :}
   FRESH
   VT-RECORD 0 v VEC:COUNT info UNKNOWN>N CREATE-VECTOR-EX
   out MADE {: arr:array :}
   arr ARRAY>N >BYTES n ELEMENT-SIZE
   arr [: v n body WRITE-EACH ;] WITH-DATA ;

;package
