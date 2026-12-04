\ com-variant.f - COM values in VARIANTs and SAFEARRAYs, package COM. VARIANT
\ answers a zeroed VARIANT (VT_EMPTY), cleared by VariantClear at its arena's
\ release and before each store by the setters (I4>VARIANT, I2>VARIANT,
\ R8>VARIANT, BOOL>VARIANT, STR>VARIANT, UNKNOWN>VARIANT, ARRAY>VARIANT,
\ MISSING>VARIANT) and ARRAY@; the BSTR, interface or array copy one stores
\ is the variant's own. A getter reads only the types it names, VT_BYREF
\ never, and throws E-VARIANT with the found and expected types otherwise.
\ The words read arrays of one dimension, whose elements ARRAY@ and ARRAY!
\ move through a VARIANT; NEW-ARRAY and NEW-RECORDS make them from 0,
\ destroyed at their arena's release.
\ STORAGE CLASS. TASK-LOCAL: the cell SafeArrayGetVartype, SafeArrayCopy,
\ SafeArrayAccessData and SafeArrayGetLBound answer into, and the element
\ index ARRAY@ and ARRAY! pass.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/float32.f
require src/lib/fmt.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/task.f
require src/lib/vector.f

package COM
public

\ An x64 VARIANT: the VARTYPE in the low 16 bits of the first cell, the value
\ in the second, a record's IRecordInfo in the third.
STRUCTURE value OPAQUE DERIVE addr
   FIELD vt n
   FIELD data n
   FIELD extra n
;STRUCTURE

\ A SAFEARRAY pointer.
NEWTYPE array

private

LIBRARY oleaut32.dll
FUNCTION: CLEAR-VARIANT VariantClear ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: CREATE-VECTOR SafeArrayCreateVector ( n n n -- n ) ;FUNCTION
FUNCTION: CREATE-VECTOR-EX SafeArrayCreateVectorEx ( n n n n -- n ) ;FUNCTION
FUNCTION: DESTROY-ARRAY SafeArrayDestroy ( n -- i32 ) ;FUNCTION
FUNCTION: COPY-ARRAY SafeArrayCopy ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: ARRAY-VARTYPE SafeArrayGetVartype ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: ACCESS-DATA SafeArrayAccessData ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: UNACCESS-DATA SafeArrayUnaccessData ( n -- i32 ) ;FUNCTION
FUNCTION: RECORD-INFO-OF GetRecordInfoFromTypeInfo ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: GET-ELEMENT SafeArrayGetElement ( n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: PUT-ELEMENT SafeArrayPutElement ( n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LOWER-BOUND SafeArrayGetLBound ( n n ^u8 -- i32 ) ;FUNCTION

$4000 constant VT-BYREF
$80020004 constant DISP-E-PARAMNOTFOUND
\ A SAFEARRAY's cDims (u16) and its first bound's cElements (u32).
0 constant DIMS-AT
24 constant COUNT-AT

CAST: >VALUE ( ^u8 -- ^value )
CAST: >ARRAY ( n -- array )
CAST: ARRAY>N ( array -- n )
CAST: ARRAY>BYTES ( array -- ^u8 )
CAST: >ARRAY-CELL ( ^u8 -- ^array )
CAST: >UNKNOWN ( n -- unknown )
CAST: >BYTES ( n -- ^u8 )

TASK:+USER ANSWER n

: CLEAR-HELD ( ^u8 -- ) CLEAR-VARIANT drop ;

: DESTROY-HELD ( ^u8 -- )
   CELL-VIEW @ {: p:n :}
   p 0<> if p DESTROY-ARRAY drop then ;

: CLEAR ( ^value -- ) FRESH BYTE-VIEW CLEAR-VARIANT CHECKED ;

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

: FOUND-STOP ( n str -- )
   {: vt:n fix:str :}
   REASON:FOUND vt TYPE-TEXT
   REASON:FIX fix REASON:APPEND
   E-VARIANT REASON:STOP ;

\ Throws E-VARIANT for VARTYPE n where the first text's types were expected,
\ the second text its fix.
: MISMATCH ( n str str -- )
   {: vt:n want:str fix:str :}
   REASON:OPEN
   REASON:EXPECTED want REASON:APPEND
   vt fix FOUND-STOP ;

\ Throws E-VARIANT for the first VARTYPE where the second was expected, the
\ text its fix.
: TYPE-MISMATCH ( n n str -- )
   {: vt:n want:n fix:str :}
   REASON:OPEN
   REASON:EXPECTED want TYPE-TEXT
   vt fix FOUND-STOP ;

: HELD-MISMATCH ( n str -- )
   s" VARIANT-TYPE answers the type to read it by" MISMATCH ;

: SET-MISMATCH ( n str -- )
   s" set the value with the setter of its type" MISMATCH ;

\ An integer VARTYPE's width in bits, 0 for any other type.
: WIDTH ( n -- n )
   {: vt:n :}
   vt VT-I1 = vt VT-UI1 = or if 8 exit then
   vt VT-I2 = vt VT-UI2 = or if 16 exit then
   vt VT-I4 = vt VT-UI4 = or vt VT-INT = or vt VT-UINT = or
   vt VT-ERROR = or if 32 exit then
   vt VT-I8 = vt VT-UI8 = or if 64 exit then
   0 ;

\ ERROR, an HRESULT, is unsigned: it reads as its 32 bits.
: SIGNED? ( n -- bool )
   {: vt:n :}
   vt VT-I1 = vt VT-I2 = or vt VT-I4 = or vt VT-INT = or ;

: LOW-BITS ( n n -- n )
   {: v:n w:n :}
   w 64 = if v exit then
   v 1 w lshift 1- and ;

\ Sign-extends a w-bit value.
: EXTEND ( n n -- n )
   {: v:n w:n :}
   1 w 1- lshift {: m:n :}
   v m xor m - ;

: INTERFACE? ( n -- bool )
   {: vt:n :}
   vt VT-UNKNOWN = vt VT-DISPATCH = or ;

: REAL? ( n -- bool )
   {: vt:n :}
   vt VT-R4 = vt VT-R8 = or vt VT-DATE = or ;

\ Clears the VARIANT, then stores the value as VARTYPE n.
: SET ( n n ^value -- ) dup CLEAR STORE ;

public

: VARIANT ( ^ARENA:arena -- ^value )
   VALUE-BYTES [: CLEAR-HELD ;] ARENA:ALLOC-DISPOSE drop >VALUE ;

\ A VARIANT holding zero of VARTYPE n: a BSTR or interface of it is null.
: VARIANT-OF ( ^ARENA:arena n -- ^value )
   {: a:^ vt:n :}
   a VARIANT {: x:^ :}
   0 vt x STORE
   x ;

: VARIANT-TYPE ( ^value -- n ) VALUE-VT @ $FFFF and ;

: I4>VARIANT ( n ^value -- )
   {: v:n x:^ :}
   v 32 LOW-BITS VT-I4 x SET ;

: I2>VARIANT ( n ^value -- )
   {: v:n x:^ :}
   v 16 LOW-BITS VT-I2 x SET ;

: R8>VARIANT ( r ^value -- )
   {: v:r x:^ :}
   v IEEE754:F64>BITS VT-R8 x SET ;

\ VARIANT_TRUE is -1, Habu's true, in 16 bits.
: BOOL>VARIANT ( bool ^value -- )
   {: b:bool x:^ :}
   b bool>n 16 LOW-BITS VT-BOOL x SET ;

\ COM's "argument not given".
: MISSING>VARIANT ( ^value -- )
   {: x:^ :}
   DISP-E-PARAMNOTFOUND VT-ERROR x SET ;

: STR>VARIANT ( str ^value -- )
   {: s:str x:^ :}
   s NEW-BSTR {: b:n :}
   x [: CLEAR ;] catch {: code:n :}
   code 0<> if b SYS-FREE code throw then
   b VT-BSTR x STORE ;

\ A null interface is stored as null.
: UNKNOWN>VARIANT ( unknown n ^value -- )
   {: u:unknown vt:n x:^ :}
   vt INTERFACE? 0= if vt s" UNKNOWN or DISPATCH" SET-MISMATCH then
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

: VARIANT>N ( ^value -- n )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt WIDTH {: w:n :}
   w 0= if vt s" an integer type or ERROR" HELD-MISMATCH then
   x VALUE-DATA @ w LOW-BITS {: v:n :}
   vt SIGNED? if v w EXTEND exit then
   v ;

: VARIANT>BOOL ( ^value -- bool )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt VT-BOOL <> if vt s" BOOL" HELD-MISMATCH then
   x VALUE-DATA @ $FFFF and 0<> ;

: VARIANT>R ( ^value -- r )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt REAL? 0= if vt s" R4, R8 or DATE" HELD-MISMATCH then
   x VALUE-DATA @ {: bits:n :}
   vt VT-R4 = if bits F32:WIDEN exit then
   bits IEEE754:BITS>F64 ;

\ A copy in the arena; the variant keeps its BSTR. A null BSTR is the empty
\ text.
: VARIANT>STR ( ^ARENA:arena ^value -- str )
   {: a:^ x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt VT-BSTR <> if vt s" BSTR" HELD-MISMATCH then
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   x VALUE-DATA @ {: b:n :}
   b 0<> if b v COPY-BSTR then
   v VEC:BYTES ;

\ AddRef'd and released with the arena; a null interface (Nothing) answers
\ null and false.
: VARIANT>UNKNOWN ( ^ARENA:arena ^value -- unknown bool )
   {: a:^ x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt INTERFACE? 0= if vt s" UNKNOWN or DISPATCH" HELD-MISMATCH then
   a OUT-SLOT {: out:^ :}
   x VALUE-DATA @ {: p:n :}
   p 0<> if p ADDREF then
   p >UNKNOWN out !
   out @ p 0<> ;

\ Borrowed: valid while the variant holds it.
: VARIANT>ARRAY ( ^value -- array )
   {: x:^ :}
   x VARIANT-TYPE {: vt:n :}
   vt VT-ARRAY and 0= vt VT-BYREF and 0<> or if
      vt s" an ARRAY" HELD-MISMATCH
   then
   x VALUE-DATA @ >ARRAY ;

\ A cell for an array out-parameter, zero until a method writes one there;
\ that array is destroyed with the arena, a cell still 0 destroys nothing.
: ARRAY-SLOT ( ^ARENA:arena -- ^array )
   1 cells [: DESTROY-HELD ;] ARENA:ALLOC-DISPOSE drop >ARRAY-CELL ;

private

\ SafeArrayCreateVectorEx answers null, not an HRESULT; of VT_RECORD, a type
\ it takes, only for want of memory.
: MADE ( n ^array -- array )
   {: p:n out:^ :}
   p 0= if E-OUTOFMEMORY FAIL then
   p >ARRAY out !
   out @ ;

\ SafeArrayCreateVector answers null, not an HRESULT, for a type it takes
\ no array of and for want of memory alike.
: NO-ARRAY ( n -- )
   {: vt:n :}
   REASON:OPEN
   s" the system made no array of " REASON:APPEND vt TYPE-TEXT
   s" : it takes no array of that type, or memory ran out" REASON:APPEND
   E-VARIANT REASON:STOP ;

public

: NEW-ARRAY ( ^ARENA:arena n n -- array )
   {: a:^ vt:n count:n :}
   a ARRAY-SLOT {: out:^ :}
   vt 0 count CREATE-VECTOR {: p:n :}
   p 0= if vt NO-ARRAY then
   p >ARRAY out !
   out @ ;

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
   VT-RECORD 0 count info UNKNOWN>N CREATE-VECTOR-EX out MADE ;

: ARRAY-COUNT ( array -- n )
   ARRAY>BYTES {: p:^ :}
   p NULL-PTR = if 0 exit then
   p DIMS-AT + LE:U16@ {: dims:n :}
   dims 1 <> if
      REASON:OPEN
      REASON:EXPECTED s" an array of one dimension" REASON:APPEND
      REASON:FOUND dims FMT:INT$ REASON:APPEND s"  dimensions" REASON:APPEND
      REASON:FIX s" COM:array words read one-dimensional arrays" REASON:APPEND
      E-VARIANT REASON:STOP
   then
   p COUNT-AT + LE:U32@ ;

: ARRAY-TYPE ( array -- n )
   FRESH
   ARRAY>N ANSWER BYTE-VIEW ARRAY-VARTYPE CHECKED
   ANSWER @ $FFFF and ;

private

\ Rejects an array of RECORD or DECIMAL, whose element is wider than the
\ VARIANT's value cell ARRAY@ and ARRAY! move it through.
: CELL-ELEMENT ( n -- )
   {: vt:n :}
   vt VT-RECORD <> vt VT-DECIMAL <> and if exit then
   vt VT-ARRAY or
   s" an ARRAY of VARIANT or of a type of 8 bytes at most"
   s" ARRAY@ and ARRAY! move no RECORD or DECIMAL element" MISMATCH ;

\ The index SafeArrayGetElement and SafeArrayPutElement take for element n,
\ counted from the lower bound. ARRAY-COUNT rejects an array of more
\ dimensions, whose indices would be read past ANSWER.
: INDEX ( array n -- ^u8 )
   {: arr:array n:n :}
   arr ARRAY-COUNT drop
   FRESH
   arr ARRAY>N 1 ANSWER BYTE-VIEW LOWER-BOUND CHECKED
   ANSWER BYTE-VIEW LE:S32@ n + ANSWER !
   ANSWER BYTE-VIEW ;

\ Where an element of VARTYPE n is in the VARIANT: the VARIANT itself for
\ VARIANT, else its value cell.
: SLOT-OF ( ^value n -- ^u8 )
   {: x:^ vt:n :}
   vt VT-VARIANT = if x BYTE-VIEW exit then
   x VALUE-DATA BYTE-VIEW ;

\ SafeArrayPutElement's value: a BSTR or interface itself, any other value's
\ address.
: PUT-ARG ( ^value n -- n )
   {: x:^ vt:n :}
   vt VT-BSTR = vt INTERFACE? or if x VALUE-DATA @ exit then
   x vt SLOT-OF FFI:>CELL ;

: DATA-BODY ( R ^u8 [ R ^u8 -- S ] -- S ) execute ;

\ Runs the body with the elements' address while the array is locked, and
\ unlocks it however the body ends; a null array's body gets the null address
\ and nothing is locked.
: WITH-DATA ( R array [ R ^u8 -- S ] -- S )
   {: arr:array body :}
   arr ARRAY>BYTES NULL-PTR = if arr ARRAY>BYTES body DATA-BODY exit then
   FRESH
   arr ARRAY>N ANSWER BYTE-VIEW ACCESS-DATA CHECKED
   ANSWER @ >BYTES {: p:^ :}
   p body [: DATA-BODY ;] [: arr ARRAY>N UNACCESS-DATA drop ;] finally ;

public

\ Clears the VARIANT, then copies element n in: an element of VARIANT as it
\ is, any other as a VARIANT of the array's element type.
: ARRAY@ ( array n ^value -- )
   {: arr:array n:n x:^ :}
   arr ARRAY-TYPE {: vt:n :}
   vt CELL-ELEMENT
   arr n INDEX {: at:^ :}
   x CLEAR
   0 x VALUE-DATA !
   FRESH
   arr ARRAY>N at x vt SLOT-OF GET-ELEMENT CHECKED
   vt VT-VARIANT <> if vt x VALUE-VT ! then ;

\ Copies the VARIANT's value in as element n; the VARIANT holds the array's
\ element type, any type for an array of VARIANT.
: ARRAY! ( ^value array n -- )
   {: x:^ arr:array n:n :}
   arr ARRAY-TYPE {: vt:n :}
   vt CELL-ELEMENT
   x VARIANT-TYPE {: held:n :}
   vt VT-VARIANT <> held vt <> and if
      held vt s" set the VARIANT with the setter of the array's element type"
      TYPE-MISMATCH
   then
   arr n INDEX {: at:^ :}
   FRESH
   arr ARRAY>N at x vt PUT-ARG PUT-ELEMENT CHECKED ;

;package
