\ com.f - calls into COM interfaces on Windows, package COM. Every method call
\ goes through oleaut32's DispCallFunc: METHOD names the vtable byte offset
\ and argument count, PASS, PASS-R and PASS-R4 stage each argument as a VT_I8,
\ VT_R8 or VT_R4 VARIANTARG, and DONE or DONE-N make the call, whose result is
\ read as VT_UI4, the method's 32-bit result. An interface CREATE-INSTANCE,
\ QUERY, QUERY? or OWN answers, or a method writes into an OUT-SLOT cell, is
\ released when its arena is, newest first, as are >BSTR's strings and
\ RETAIN's references; a call record lives in the arena METHOD takes.
\ RELEASE-NOW releases a held reference before its arena ends. RELEASE-IF
\ ends an arena asking a gate before each interface, VARIANT or array
\ release. COM text is WTF-8, so any BSTR, an unpaired surrogate included,
\ converts to it and back unchanged.
\ A failed HRESULT (bit 31 set) is thrown as E-COM, stated with the IErrorInfo
\ description and not logged. DONE takes the thread's error object's
\ description unasked; DONE-OF, for a call through an interface the caller
\ names, only when the called object vouches for it through ISupportErrorInfo,
\ as .NET does. Each call first clears the thread's error object, so a
\ description is the failing call's; .NET clears none, so its description can
\ be one an earlier, unrelated call left on the thread. HRESULTs are answered
\ as their 32 bits.
\ A call through a null interface (METHOD, and so QUERY, QUERY?, IDENTITY and
\ every binding, or RETAIN) calls nothing and throws E-COM with E_POINTER,
\ 0x80004003, and no description: the library's defined failure for a null
\ `this`, where DispCallFunc would call the vtable offset as an address, and
\ .NET throws NullReferenceException. Releasing a null releases nothing.
\ STORAGE CLASS. TASK-LOCAL: the latest E-COM's HRESULT, whether it took a
\ description, and the description, a vector the task's ending releases (the
\ main task's lasts the process), the VARIANT AddRef and Release answer into,
\ and RELEASE-IF's gate.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/arena.f
require src/lib/adt/option.f
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/float32.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/task.f
require src/lib/utf16.f
require src/lib/uuid.f
require src/lib/vector.f

package COM
private

\ Codes -10140..-10149, the block after CMS's.
-10140 constant E-FIRST
-10149 constant E-LAST

public

-10140 s" a COM call answered a failed HRESULT" ERROR:FAULT E-COM
-10141 s" a VARIANT, array or VARTYPE was another type than the word takes" ERROR:CODE E-VARIANT

0 constant VT-EMPTY
1 constant VT-NULL
2 constant VT-I2
3 constant VT-I4
4 constant VT-R4
5 constant VT-R8
6 constant VT-CY
7 constant VT-DATE
8 constant VT-BSTR
9 constant VT-DISPATCH
10 constant VT-ERROR
11 constant VT-BOOL
12 constant VT-VARIANT
13 constant VT-UNKNOWN
14 constant VT-DECIMAL
16 constant VT-I1
17 constant VT-UI1
18 constant VT-UI2
19 constant VT-UI4
20 constant VT-I8
21 constant VT-UI8
22 constant VT-INT
23 constant VT-UINT
24 constant VT-VOID
25 constant VT-HRESULT
26 constant VT-PTR
27 constant VT-SAFEARRAY
28 constant VT-CARRAY
29 constant VT-USERDEFINED
30 constant VT-LPSTR
31 constant VT-LPWSTR
36 constant VT-RECORD
$2000 constant VT-ARRAY

\ The VARTYPE's name without VT_; empty for a flagged or unknown VARTYPE.
: VT-NAME ( n -- str )
   case
      VT-EMPTY of s" EMPTY" endof
      VT-NULL of s" NULL" endof
      VT-I2 of s" I2" endof
      VT-I4 of s" I4" endof
      VT-R4 of s" R4" endof
      VT-R8 of s" R8" endof
      VT-CY of s" CY" endof
      VT-DATE of s" DATE" endof
      VT-BSTR of s" BSTR" endof
      VT-DISPATCH of s" DISPATCH" endof
      VT-ERROR of s" ERROR" endof
      VT-BOOL of s" BOOL" endof
      VT-VARIANT of s" VARIANT" endof
      VT-UNKNOWN of s" UNKNOWN" endof
      VT-DECIMAL of s" DECIMAL" endof
      VT-I1 of s" I1" endof
      VT-UI1 of s" UI1" endof
      VT-UI2 of s" UI2" endof
      VT-UI4 of s" UI4" endof
      VT-I8 of s" I8" endof
      VT-UI8 of s" UI8" endof
      VT-INT of s" INT" endof
      VT-UINT of s" UINT" endof
      VT-VOID of s" VOID" endof
      VT-HRESULT of s" HRESULT" endof
      VT-PTR of s" PTR" endof
      VT-SAFEARRAY of s" SAFEARRAY" endof
      VT-CARRAY of s" CARRAY" endof
      VT-USERDEFINED of s" USERDEFINED" endof
      VT-LPSTR of s" LPSTR" endof
      VT-LPWSTR of s" LPWSTR" endof
      VT-RECORD of s" RECORD" endof
      s" " swap
   endcase ;

\ An interface pointer.
NEWTYPE unknown
\ A method call being staged.
NEWTYPE call

private

LIBRARY oleaut32.dll
FUNCTION: DISP-CALL DispCallFunc ( n n n n n nullable<u8> nullable<u8> ^u8 -- i32 ) ;FUNCTION
FUNCTION: SYS-ALLOC SysAllocStringLen ( ^u8 n -- n ) ;FUNCTION
FUNCTION: SYS-FREE SysFreeString ( n -- ) ;FUNCTION
FUNCTION: SYS-BYTES SysStringByteLen ( n -- u32 ) ;FUNCTION
FUNCTION: GET-ERROR-INFO GetErrorInfo ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-ERROR-INFO SetErrorInfo ( n n -- i32 ) ;FUNCTION
LIBRARY ole32.dll
FUNCTION: CO-INIT CoInitializeEx ( n n -- i32 ) ;FUNCTION
FUNCTION: CO-UNINIT CoUninitialize ( -- ) ;FUNCTION
FUNCTION: CO-CREATE CoCreateInstance ( ^u8 n n ^u8 ^u8 -- i32 ) ;FUNCTION

4 constant CC-STDCALL
2 constant COINIT-APARTMENT        \ COINIT_APARTMENTTHREADED
$15 constant CLSCTX-SERVER         \ in-process, local and remote servers
$80004002 constant E-NOINTERFACE
$80004003 constant E-POINTER
$8007000E constant E-OUTOFMEMORY
$FFFFFFFF constant LOW32
\ IUnknown's, IErrorInfo's and ISupportErrorInfo's vtable byte offsets.
0 constant QUERY-SLOT
8 constant ADDREF-SLOT
16 constant RELEASE-SLOT
40 constant DESCRIPTION-SLOT
24 constant SUPPORTS-SLOT          \ InterfaceSupportsErrorInfo

\ An x64 VARIANTARG: vt in the low 16 bits of the first cell, whose three
\ reserved words stay zero, and the value in the second.
STRUCTURE arg DERIVE addr
   FIELD vt n
   FIELD value n
   FIELD high n
;STRUCTURE

\ METHOD's record. `values` holds `count` VARIANTARGs and the result's, then
\ `args`, their addresses, then `types`, their VARTYPEs.
STRUCTURE frame DERIVE addr
   FIELD this n
   FIELD offset n
   FIELD count n
   FIELD staged n
   FIELD values ^u8
   FIELD args ^u8
   FIELD types ^u8
;STRUCTURE

CAST: >ARG ( ^u8 -- ^arg )
CAST: >FRAME ( ^u8 -- ^frame )
CAST: FRAME>CALL ( ^frame -- call )
CAST: CALL>FRAME ( call -- ^frame )
CAST: UNKNOWN>N ( unknown -- n )
CAST: >UNKNOWN-CELL ( ^u8 -- ^unknown )
\ A BSTR's characters, SysStringByteLen bytes long.
CAST: BSTR>BYTES ( n -- ^u8 )

\ The task's latest E-COM: its HRESULT, its description, none until
\ the task's first, and whether it took one, LAST-TEXT's bytes empty when not.
TASK:+USER LAST-HR n
TASK:+USER LAST-TEXT nullable<VEC:vector<u8>>
TASK:+USER LAST-TOOK bool
TASK:+USER RELEASED arg
\ RELEASE-IF's gate and the ^x it is asked with, the gate none outside a
\ RELEASE-IF and while it runs; GATE-ARG means nothing while the gate is none.
TASK:+USER GATE option<[ ^u8 -- bool ]>
TASK:+USER GATE-ARG ^u8

: FAILED? ( n -- bool ) $80000000 and 0<> ;

: RELEASE ( n -- )
   dup 0= if drop exit then
   RELEASE-SLOT CC-STDCALL VT-UI4 0 NULLABLE:NONE NULLABLE:NONE
   RELEASED BYTE-VIEW
   DISP-CALL drop ;

\ Whether a release goes ahead: always outside a RELEASE-IF, else the gate's
\ answer. The gate runs with none set, so an arena it ends releases
\ everything; one that throws leaves the release undone.
: RELEASE? ( -- bool )
   GATE @ {: kept :}
   kept MATCH option
      none OF true ENDOF
      some OF {: gate :}
         OPTION:NONE GATE !
         [: GATE-ARG @ gate execute ;] [: kept GATE ! ;] finally
      ENDOF
   ;MATCH ;

\ An OUT-SLOT's action: a held interface is released unless RELEASE-IF's gate
\ refuses, and then never.
: RELEASE-HELD ( ^u8 -- )
   CELL-VIEW @ {: u:n :}
   u 0= if exit then
   RELEASE? if u RELEASE then ;

public

\ A cell for an interface out-parameter, zero until a method writes one there;
\ that interface is released with the arena, a cell still 0 releases nothing.
: OUT-SLOT ( ^ARENA:arena -- ^unknown )
   1 cells [: RELEASE-HELD ;] ARENA:ALLOC-DISPOSE drop >UNKNOWN-CELL ;

private

: FRESH ( -- ) 0 0 SET-ERROR-INFO drop ;

: FREE-HELD-BSTR ( ^u8 -- ) CELL-VIEW @ SYS-FREE ;

: NTH-ARG ( ^frame n -- ^arg )
   ARG-BYTES * swap FRAME-VALUES @ + >ARG ;

: STAGE ( call n n -- call )
   {: c:call vt:n v:n :}
   c CALL>FRAME {: f:^ :}
   f FRAME-STAGED @ {: i:n :}
   f i NTH-ARG {: a:^ :}
   vt a ARG-VT !
   v a ARG-VALUE !
   vt f FRAME-TYPES @ i 2 * + LE:U16!
   a FFI:>CELL f FRAME-ARGS @ i cells + CELL-VIEW !
   i 1+ f FRAME-STAGED !
   c ;

\ DispCallFunc's HRESULT and the method's result.
: INVOKE ( call -- n n )
   CALL>FRAME {: f:^ :}
   FRESH
   f f FRAME-COUNT @ NTH-ARG {: r:^ :}
   f FRAME-THIS @ f FRAME-OFFSET @ CC-STDCALL VT-UI4 f FRAME-COUNT @
   f FRAME-TYPES @ NULLABLE:SOME f FRAME-ARGS @ NULLABLE:SOME
   r BYTE-VIEW DISP-CALL
   r ARG-VALUE @ LOW32 and ;

\ METHOD without its null test: a null `this` has DispCallFunc call the
\ offset as an address, and the calls FAIL makes test their own.
: RAW-METHOD ( ^ARENA:arena unknown n n -- call )
   {: a:^ u:unknown off:n count:n :}
   a FRAME-BYTES ARENA:ALLOC drop >FRAME {: f:^ :}
   count 1+ ARG-BYTES * {: arg-bytes:n :}
   a arg-bytes count cells + count 2 * + ARENA:ALLOC drop {: p:^ :}
   p f FRAME-VALUES !
   p arg-bytes + f FRAME-ARGS !
   p arg-bytes + count cells + f FRAME-TYPES !
   u UNKNOWN>N f FRAME-THIS !
   off f FRAME-OFFSET !
   count f FRAME-COUNT !
   f FRAME>CALL ;

public

: PASS ( call n -- call ) VT-I8 swap STAGE ;

: PASS-R ( call r -- call ) IEEE754:F64>BITS VT-R8 swap STAGE ;

\ r rounded to the nearest single-precision value.
: PASS-R4 ( call r -- call ) F32:NARROW VT-R4 swap STAGE ;

private

: TEXT-DISPOSE ( -- )
   LAST-TEXT @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE LAST-TEXT ! ;

: TEXT-REGISTER ( -- )
   TASK:SELF-N 0= if exit then
   [: TEXT-DISPOSE ;] TASK:SELF TASK:AT-EXIT ;

\ A rejected registration releases the vector, so a live one has its release armed.
: TEXT-MAKE ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME LAST-TEXT !
   [: TEXT-REGISTER ;] catch {: code:n :}
   code 0<> if TEXT-DISPOSE code throw then ;

\ The task's description, made at its first E-COM.
: TEXT-OPEN ( -- ^VEC:vector<u8> )
   LAST-TEXT @ MATCH nullable
      none OF TEXT-MAKE ENDOF
      some OF ENDOF
   ;MATCH ;

: COPY-BSTR ( n ^VEC:vector<u8> -- )
   {: b:n v:^ :}
   b BSTR>BYTES b SYS-BYTES >str v UTF16:APPEND-LE>WTF8 ;

: APPEND-BSTR ( n ^VEC:vector<u8> -- )
   {: b:n v:^ :}
   [: b v COPY-BSTR ;] [: b SYS-FREE ;] finally ;

public

\ The BSTR's text copied into the arena; the BSTR is freed. A null BSTR is
\ the empty text.
: BSTR> ( ^ARENA:arena n -- str )
   {: a:^ b:n :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   b 0<> if b v APPEND-BSTR then
   v VEC:BYTES ;

\ BSTR> answering some of the text, empty for a zero-length BSTR, and none
\ for a null one, which .NET reads as a null string.
: BSTR>? ( ^ARENA:arena n -- option<str> )
   {: a:^ b:n :}
   b 0= if OPTION:NONE exit then
   a b BSTR> OPTION:SOME ;

private

\ RESTATE's store. The description may be the latest's own bytes and its copy
\ may throw, so the copy comes before they or a cell change.
: LATEST! ( n option<str> -- )
   {: code:n d:option<str> :}
   TEXT-OPEN {: v:^ :}
   d MATCH option
      none OF v 0 VEC:RESIZE false ENDOF
      some OF {: s:str :}
         v VEC:COUNT {: k:n :}
         s v VEC:APPEND
         v VEC:BYTES STR:DATA {: p:^ :}
         p k + p s STR:LEN BYTE-COPY
         v s STR:LEN VEC:RESIZE-N
         true
      ENDOF
   ;MATCH {: took:bool :}
   code LOW32 and LAST-HR !
   took LAST-TOOK ! ;

public

\ Makes n's low 32 bits and the description the task's latest E-COM, as the
\ call that failed with them left it; no log, no COM call, no throw. A caller
\ whose throw must be its own, such as REASON:THROW-STAMPED's, throws E-COM
\ next.
: RESTATE ( n option<str> -- ) LATEST! ;

\ RESTATE, then throws E-COM stated as a failed call is.
: RAISE ( n option<str> -- )
   RESTATE
   REASON:OPEN  s" HRESULT 0x" REASON:APPEND
   LAST-HR @ 8 FMT:HEX-WIDTH$ REASON:APPEND
   TEXT-OPEN VEC:BYTES {: text:str :}
   text STR:LEN 0<> if s" : " REASON:APPEND text REASON:VISIBLE then
   E-COM REASON:STOP ;

private

\ Takes the thread's error object and, when `vouched` answers true for it,
\ answers its description's BSTR, the caller's to free: 0 for none.
: DESCRIBE ( ^ARENA:arena [ ^ARENA:arena -- bool ] -- n )
   {: a:^ vouched :}
   a OUT-SLOT {: info:^ :}
   0 info BYTE-VIEW GET-ERROR-INFO drop
   info @ UNKNOWN>N 0= if 0 exit then
   a vouched execute 0= if 0 exit then
   a 1 cells ARENA:ALLOC drop CELL-VIEW {: out:^ :}
   a info @ DESCRIPTION-SLOT 1 RAW-METHOD
   out FFI:>CELL PASS INVOKE {: hr:n result:n :}
   hr FAILED? result FAILED? or if 0 exit then
   out @ ;

\ RAISE with the description of the thread's error object when `vouched`
\ answers true; not logged, since callers catch E-COM to go on.
: FAIL-BY ( n [ ^ARENA:arena -- bool ] -- )
   {: code:n vouched :}
   [: dup vouched DESCRIBE BSTR>? code swap RAISE ;] ARENA:WITH ;

\ FAIL-BY taking the description unasked.
: FAIL ( n -- ) [: drop true ;] FAIL-BY ;

: CHECKED ( n -- ) dup FAILED? if FAIL then drop ;

\ E-COM with E_POINTER and no description, for a call through a null `this`.
: NULL-THIS ( -- ) FRESH E-POINTER FAIL ;

: ADDREF ( n -- )
   dup 0= if NULL-THIS then
   ADDREF-SLOT CC-STDCALL VT-UI4 0 NULLABLE:NONE NULLABLE:NONE
   RELEASED BYTE-VIEW
   DISP-CALL drop ;

public

: METHOD ( ^ARENA:arena unknown n n -- call )
   {: a:^ u:unknown off:n count:n :}
   u UNKNOWN>N 0= if NULL-THIS then
   a u off count RAW-METHOD ;

private

\ A BSTR of the text, the caller's to free. The UTF-16 is staged on the heap
\ in 2 bytes a text byte, the most any byte takes.
: NEW-BSTR ( str -- n )
   {: s:str :}
   HEAP:ALLOCATOR s STR:LEN 2 * [type] u8 VEC:NEW-N {: v:^ :}
   [: s v VEC:SPAN UTF16:WTF8>LE 2 /  v VEC:SPAN SPAN:$ STR:DATA swap
      FRESH SYS-ALLOC ;]
   [: v VEC:DELETE ;] finally {: b:n :}
   b 0= if E-OUTOFMEMORY FAIL then
   b ;

\ Registry-format GUID text: {xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx}.
: REGISTRY? ( str -- bool )
   {: s:str :}
   s STR:LEN 38 <> if false exit then
   s STR:DATA c@ [char] { <> if false exit then
   s STR:DATA 37 + c@ [char] } <> if false exit then
   s STR:DATA 1+ 36 >str UUID:TEXT? ;

: HEX-AT ( str n n -- n )
   {: s:str at:n len:n :}
   0 len 0 ?do 4 lshift s STR:DATA at + i + c@ STR:HEX-DIGIT-VALUE or loop ;

: HEX+ ( ^VEC:vector<u8> n n -- )
   {: v:^ value:n width:n :}
   value width FMT:HEX-WIDTH$ v VEC:APPEND ;

: BYTES+ ( ^VEC:vector<u8> ^u8 n n -- )
   {: v:^ g:^ from:n to:n :}
   to from ?do v g i + c@ 2 HEX+ loop ;

public

\ The GUID's 16 bytes, Data1-3 little-endian, and true; any other text:
\ false, the bytes untouched.
: TEXT>GUID ( str ^u8 -- bool )
   {: s:str g:^ :}
   s REGISTRY? 0= if false exit then
   s 1 8 HEX-AT g LE:U32!
   s 10 4 HEX-AT g 4 + LE:U16!
   s 15 4 HEX-AT g 6 + LE:U16!
   2 0 ?do s 20 i 2 * + 2 HEX-AT >U8 g 8 + i + c! loop
   6 0 ?do s 25 i 2 * + 2 HEX-AT >U8 g 10 + i + c! loop
   true ;

\ The GUID's registry-format text, upper case as StringFromGUID2 writes it.
: GUID>TEXT ( ^ARENA:arena ^u8 -- str )
   {: a:^ g:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" {" v VEC:APPEND  v g LE:U32@ 8 HEX+
   s" -" v VEC:APPEND  v g 4 + LE:U16@ 4 HEX+
   s" -" v VEC:APPEND  v g 6 + LE:U16@ 4 HEX+
   s" -" v VEC:APPEND  v g 8 10 BYTES+
   s" -" v VEC:APPEND  v g 10 16 BYTES+
   s" }" v VEC:APPEND
   v VEC:BYTES ;

private

: GUID-REJECT ( str -- )
   {: t:str :}
   s" E-BAD-DECLARATION" REJECTION:OPEN
   s" `GUID:` takes a GUID in registry format" REJECTION:EMIT-STR
   t REJECTION:AT  s" not a GUID" REJECTION:EMIT-STR
   REJECTION:HELP
   s" write it as {xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx}, 32 hex digits" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: GUID, ( str -- )
   {: s:str :}
   here BYTE-VIEW {: g:^ :}
   16 allot
   s g TEXT>GUID 0= if s GUID-REJECT then ;

: OWN-IN ( unknown ^ARENA:arena -- ) OUT-SLOT ! ;

public

\ The method's 32-bit result; E-COM only when DispCallFunc fails.
: DONE-N ( call -- n )
   INVOKE {: hr:n result:n :}
   hr CHECKED
   result ;

: DONE ( call -- ) DONE-N CHECKED ;

\ Defines NAME ( -- ^u8 ), the 16 bytes of the GUID the text after it names.
\ Global: a package word ending in a colon cannot be reached qualified.
global
: GUID: ( -- )
   create parse-name GUID,
   does> ( -- ^u8 ) ;
parses: GUID: 2
public

\ Runs the body in a single-threaded apartment with an arena its interfaces
\ live in, released before the apartment is left, however the body ends.
: WITH-STA ( R [ R &^ARENA:arena -- S ] -- S )
   {: body :}
   FRESH
   0 COINIT-APARTMENT CO-INIT CHECKED
   body [: ARENA:WITH ;] [: CO-UNINIT ;] finally ;

: CREATE-INSTANCE ( ^ARENA:arena ^u8 ^u8 -- unknown )
   {: a:^ clsid:^ iid:^ :}
   a OUT-SLOT {: out:^ :}
   FRESH
   clsid 0 CLSCTX-SERVER iid out BYTE-VIEW CO-CREATE CHECKED
   out @ ;

\ QueryInterface's result, and whether the object answers the IID; E-COM for
\ any failure but E_NOINTERFACE.
: QUERY? ( ^ARENA:arena unknown ^u8 -- unknown bool )
   {: a:^ u:unknown iid:^ :}
   a OUT-SLOT {: out:^ :}
   a u QUERY-SLOT 2 METHOD iid FFI:>CELL PASS out FFI:>CELL PASS
   DONE-N {: hr:n :}
   hr E-NOINTERFACE = if out @ false exit then
   hr CHECKED
   out @ true ;

: QUERY ( ^ARENA:arena unknown ^u8 -- unknown )
   {: a:^ u:unknown iid:^ :}
   a OUT-SLOT {: out:^ :}
   a u QUERY-SLOT 2 METHOD iid FFI:>CELL PASS out FFI:>CELL PASS DONE
   out @ ;

\ The interface, released with the arena, or at once when the arena cannot
\ take it.
: OWN ( ^ARENA:arena unknown -- unknown )
   {: a:^ u:unknown :}
   u a [: OWN-IN ;] catch {: code:n :}
   code 0<> if u UNKNOWN>N RELEASE code throw then
   u ;

\ An OUT-SLOT holding one more reference to the interface; the cell is taken
\ before the AddRef, so an arena that cannot take it adds no reference.
: RETAIN ( ^ARENA:arena unknown -- ^unknown )
   {: a:^ u:unknown :}
   a OUT-SLOT {: held:^ :}
   u UNKNOWN>N ADDREF
   u held !
   held ;

\ Releases the interface now, zeroing the cell first so its arena releases
\ nothing for it. Not gated: a caller that needs permission asks first.
: RELEASE-NOW ( ^unknown -- )
   {: held:^ :}
   held @ UNKNOWN>N {: u:n :}
   u 0= if exit then
   0 held BYTE-VIEW CELL-VIEW !
   u RELEASE ;

private

CAST: CELL>UNKNOWN ( n -- unknown )

public

\ The null interface pointer, passed for an interface argument that names no
\ object; no method is called through it.
: NULL ( -- unknown ) 0 CELL>UNKNOWN ;

\ Whether the interface pointer is null: one a method answers for no object,
\ or one read from an OUT-SLOT no method wrote.
: NULL? ( unknown -- bool ) UNKNOWN>N 0= ;

private

GUID: IID-UNKNOWN {00000000-0000-0000-c000-000000000046}

\ The object's IUnknown pointer, its reference released before it answers.
: IDENTITY-IN ( ^ARENA:arena unknown -- n )
   {: a:^ u:unknown :}
   a 1 cells ARENA:ALLOC drop CELL-VIEW {: out:^ :}
   a u QUERY-SLOT 2 METHOD IID-UNKNOWN FFI:>CELL PASS out FFI:>CELL PASS DONE
   out @ {: id:n :}
   id RELEASE
   id ;

public

\ The object's IUnknown pointer, alike from each of its interfaces; it names
\ the object only while a reference is held, as a freed object's can be reused.
: IDENTITY ( unknown -- n )
   {: u:unknown :}
   [: u IDENTITY-IN ;] ARENA:WITH ;

private

GUID: IID-SUPPORT-ERROR-INFO {DF0B3D60-548F-101B-8E65-08002B2BD119}

\ Whether QueryInterface for ISupportErrorInfo and InterfaceSupportsErrorInfo
\ of the IID both answer S_OK, as .NET asks. INVOKE keeps FAIL from re-entry.
: VOUCHES? ( ^ARENA:arena unknown ^u8 -- bool )
   {: a:^ u:unknown iid:^ :}
   a OUT-SLOT {: support:^ :}
   a u QUERY-SLOT 2 RAW-METHOD
   IID-SUPPORT-ERROR-INFO FFI:>CELL PASS support FFI:>CELL PASS
   INVOKE {: hr:n result:n :}
   hr 0<> result 0<> or if false exit then
   support @ UNKNOWN>N 0= if false exit then
   a support @ SUPPORTS-SLOT 1 RAW-METHOD iid FFI:>CELL PASS
   INVOKE {: asked:n answer:n :}
   asked 0= answer 0= and ;

public

\ DONE for a call through the interface the IID names: a failure takes the
\ error object's description only when the called object vouches for it.
: DONE-OF ( call ^u8 -- )
   {: c:call iid:^ :}
   c CALL>FRAME FRAME-THIS @ CELL>UNKNOWN {: u:unknown :}
   c INVOKE {: hr:n result:n :}
   hr CHECKED
   result FAILED? 0= if exit then
   result [: u iid VOUCHES? ;] FAIL-BY ;

private

CAST: GATE>STORED ( [ ^x -- bool ] -- [ ^u8 -- bool ] )
CAST: ARG>STORED ( ^x -- ^u8 )

public

\ Ends the arena as ARENA:RELEASE does, its children's included, asking gate
\ with x before each interface, VARIANT or array release its COM actions do,
\ newest first; false leaves that one unreleased for good. The gate holds for
\ this call on this task only, and not while it runs; the previous one is
\ back when it returns or throws, and an arena ended any other way releases
\ everything. A gate that throws leaves that release undone; the remaining
\ actions still run, each release still asked, and the first code is
\ rethrown. The gate reads no local: RELEASE-IF keeps it while it runs.
: RELEASE-IF ( ^ARENA:arena ^x [ ^x -- bool ] -- )
   {: a:^ x:^ gate :}
   GATE @ {: old :}
   GATE-ARG @ {: old-x:^ :}
   x ARG>STORED GATE-ARG !
   gate GATE>STORED OPTION:SOME GATE !
   [: a ARENA:RELEASE ;] [: old GATE !  old-x GATE-ARG ! ;] finally ;

\ A BSTR of the text, freed with the arena.
: >BSTR ( ^ARENA:arena str -- n )
   {: a:^ s:str :}
   a 1 cells [: FREE-HELD-BSTR ;] ARENA:ALLOC-DISPOSE drop CELL-VIEW {: held:^ :}
   s NEW-BSTR dup held ! ;

\ The task's latest E-COM: its HRESULT and the description it took, empty
\ for none. Valid until the task's next E-COM.
: FAILURE ( -- n str )
   LAST-HR @
   LAST-TEXT @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;

\ The latest E-COM's description, of any length, or none when it took none;
\ valid as long as FAILURE.
: DESCRIPTION ( -- option<str> )
   LAST-TEXT @ MATCH nullable
      none OF OPTION:NONE ENDOF
      some OF
         LAST-TOOK @ if VEC:BYTES OPTION:SOME else drop OPTION:NONE then
      ENDOF
   ;MATCH ;

;package
