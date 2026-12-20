\ E2E of COM calls by name and the Running Object Table against Windows' own
\ servers: Scripting.FileSystemObject, Scripting.Dictionary and WScript.Shell,
\ two objects of COM-OBJECT's registered under item monikers, and one whose
\ Invoke defers its exception to a fill-in. A windows-x86-64 program: build it
\ and run its MAIN by hand; it needs COM, so it runs in no suite. Fails on: a
\ ProgID's CLSID wrong, or an unknown one not E-COM; a member's DISPID or
\ result wrong; arguments passed out of order; a put not naming its value; an
\ unknown name or a member's exception not E-COM, or the exception's scode or
\ description lost, a deferred fill-in's included; RUNNING not finding a
\ registered object, answering another, heeding the name's case, or finding
\ one Revoke removed; RUNNING-NAMES missing a registered name; MONIKER-NAME
\ not reading a name that holds an unpaired surrogate as its WTF-8, or
\ RUNNING-NAMES listing that name or RUNNING failing a walk past it; RUNNING's
\ answer not a reference of its own, released with RUNNING's arena; a member
\ behind CreateStdDispatch not writing a by-reference long, BSTR or VARIANT
\ to its referent, or a VARIANT by reference for a long* not answering
\ DISP_E_TYPEMISMATCH.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-dispatch.f
require src/lib/com-object.f
require src/lib/com-typelib.f
require src/lib/com-variant.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/string.f
require src/lib/task.f
require src/lib/test/assert.f
require src/lib/vector.f

package COM-DISPATCH-TEST
private

LIBRARY ole32.dll
FUNCTION: GET-ROT GetRunningObjectTable ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: ITEM-MONIKER CreateItemMoniker ( n n ^u8 -- i32 ) ;FUNCTION
LIBRARY oleaut32.dll
FUNCTION: SYS-ALLOC-STRING SysAllocString ( n -- n ) ;FUNCTION
FUNCTION: NEW-TYPELIB CreateTypeLib2 ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: STD-DISPATCH CreateStdDispatch ( n n n ^u8 -- i32 ) ;FUNCTION
LIBRARY kernel32.dll
FUNCTION: PROCESS-ID GetCurrentProcessId ( -- u32 ) ;FUNCTION

\ IRunningObjectTable's vtable byte offsets.
24 constant REGISTER-SLOT
32 constant REVOKE-SLOT
\ Dictionary.Add's error 457, a key already present, as its scode.
$800A01C9 constant KEY-EXISTS
$80020009 constant DISP-E-EXCEPTION
$8000FFFF constant E-UNEXPECTED
\ EXCEPINFO's byte offsets: bstrDescription, pfnDeferredFillIn, scode.
16 constant TEXT-AT
48 constant FILL-AT
56 constant SCODE-AT
\ The scode the fill-in sets.
$80040201 constant FILLED
$80020005 constant DISP-E-TYPEMISMATCH
3 constant SYS-WIN64
\ FUNCDESC and ELEMDESC numbers COM does not publish.
1 constant FUNC-PURE-VIRTUAL
1 constant INVOKE-FUNC
4 constant CC-STDCALL
1 constant FLAG-IN
2 constant FLAG-OUT
\ ICreateTypeLib's and ICreateTypeInfo's vtable byte offsets.
24 constant NEW-INFO-SLOT
24 constant GUID-SLOT
64 constant ADD-REF-SLOT
72 constant ADD-FUNC-SLOT
80 constant ADD-IMPL-SLOT
120 constant FUNC-NAMES-SLOT
200 constant LAY-OUT-SLOT

GUID: FSO {0d43fe01-f093-11cf-8940-00a0c9054228}
GUID: DICTIONARY {ee09b103-97e0-11cf-978f-00a02463e06f}
GUID: WSH-SHELL {72c24dd5-d70a-438b-8a42-98424b88afb8}
GUID: IDISPATCH {00020400-0000-0000-c000-000000000046}
GUID: ITYPEINFO {00020401-0000-0000-c000-000000000046}
GUID: IBYREF {7d3c9a52-1e4b-4f08-9c6d-2a5b8e0f1c37}

create VTBL 3 cells allot
create DISPATCH-VTBL 7 cells allot
\ The fill-in's entry, and the BSTR whose copy it describes the exception
\ with.
create FILL-ENTRY 1 cells allot
create FILL-TEXT 1 cells allot
create BYREF-VTBL 4 cells allot
\ The BSTR whose copies Update writes.
create BYREF-TEXT 1 cells allot

CAST: UNKNOWN>N ( COM:unknown -- n )

: ARGS ( ^ARENA:arena -- ^VEC:vector<^COM:value> )
   ARENA:ALLOCATOR 0 [type] ^COM:value VEC:NEW ;

: STR-ARG ( ^ARENA:arena ^VEC:vector<^COM:value> str -- )
   {: a:^ args:^ s:str :}
   a COM:VARIANT {: v:^ :}
   s v COM:STR>VARIANT
   v args VEC:PUSH ! ;

: CALL ( ^ARENA:arena COM:unknown str n ^VEC:vector<^COM:value> -- ^COM:value )
   {: a:^ u:COM:unknown name:str flags:n args:^ :}
   a u  u name COM:DISPATCH-ID  flags args COM:DISPATCH-CALL ;

: CALL-STR ( ^ARENA:arena COM:unknown str n ^VEC:vector<^COM:value> -- str )
   {: a:^ u:COM:unknown name:str flags:n args:^ :}
   a  a u name flags args CALL  COM:VARIANT>STR ;

: TEST-CLSID ( ^ARENA:arena -- )
   {: a:^ :}
   a 16 ARENA:ALLOC drop {: out:^ :}
   s" Scripting.FileSystemObject" out COM:CLSID-OF
   s" CLSID-OF answers the ProgID's registered CLSID" T-LABEL
   out 16 >str FSO 16 >str STR:= TTRUE
   s" CLSID-OF of an unregistered ProgID throws E-COM" T-LABEL
   [: s" Habu.NoSuchClass" out COM:CLSID-OF ;] COM:E-COM TTHROWSQ ;

: TEST-DRIVES ( ^ARENA:arena COM:unknown -- )
   {: a:^ fso:COM:unknown :}
   a fso s" Drives" COM:DISPATCH-PROPERTYGET a ARGS CALL {: v:^ :}
   a v COM:VARIANT>UNKNOWN {: drives:COM:unknown :}
   s" a property get reads the Drives collection's Count" T-LABEL
   a drives s" Count" COM:DISPATCH-PROPERTYGET a ARGS CALL
   COM:VARIANT>N 0 > TTRUE ;

: TEST-FSO ( ^ARENA:arena -- )
   {: a:^ :}
   a FSO IDISPATCH COM:CREATE-INSTANCE {: fso:COM:unknown :}
   s" a method with no arguments answers its result" T-LABEL
   a fso s" GetTempName" COM:DISPATCH-METHOD a ARGS CALL-STR
   s" .tmp" STR:ENDS-WITH? TTRUE
   a ARGS {: two:^ :}
   a two s" a" STR-ARG
   a two s" b" STR-ARG
   s" a method takes its arguments in order" T-LABEL
   a fso s" BuildPath" COM:DISPATCH-METHOD two CALL-STR s" a\b" T$=
   a fso TEST-DRIVES
   s" DISPATCH-ID of a name the object lacks throws E-COM" T-LABEL
   [: fso s" NoSuchMember" COM:DISPATCH-ID drop ;] COM:E-COM TTHROWSQ ;

: TEST-DICTIONARY ( ^ARENA:arena -- )
   {: a:^ :}
   a DICTIONARY IDISPATCH COM:CREATE-INSTANCE {: d:COM:unknown :}
   a ARGS {: pair:^ :}
   a pair s" k" STR-ARG
   a pair s" v" STR-ARG
   a d s" Item" COM:DISPATCH-PROPERTYPUT pair CALL drop
   a ARGS {: key:^ :}
   a key s" k" STR-ARG
   s" a property put stores what a get reads back" T-LABEL
   a d s" Item" COM:DISPATCH-PROPERTYGET key CALL-STR s" v" T$=
   s" a member's exception throws E-COM" T-LABEL
   [: a d s" Add" COM:DISPATCH-METHOD pair CALL drop ;] COM:E-COM TTHROWSQ
   s" FAILURE answers the exception's scode" T-LABEL
   COM:FAILURE drop KEY-EXISTS T= ;

\ RegRead of an absent key raises an exception whose description names it.
: TEST-DESCRIPTION ( ^ARENA:arena -- )
   {: a:^ :}
   a WSH-SHELL IDISPATCH COM:CREATE-INSTANCE {: shell:COM:unknown :}
   a ARGS {: key:^ :}
   a key s" HKCU\Software\habu-dispatch-test\absent" STR-ARG
   s" an exception with a description throws E-COM" T-LABEL
   [: a shell s" RegRead" COM:DISPATCH-METHOD key CALL drop ;]
   COM:E-COM TTHROWSQ
   s" FAILURE answers the exception's description" T-LABEL
   COM:FAILURE nip s" habu-dispatch-test" STR:COUNT-SUB 1 T= ;

\ An item moniker's name, unique to the process: the prefix, then the PID.
: ITEM ( ^ARENA:arena str -- str )
   {: a:^ prefix:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   prefix v VEC:APPEND
   PROCESS-ID FMT:INT$ v VEC:APPEND
   v VEC:BYTES ;

: JOIN ( ^ARENA:arena str str -- str )
   {: a:^ left:str right:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   left v VEC:APPEND
   right v VEC:APPEND
   v VEC:BYTES ;

\ An item moniker's display name: its delimiter, then its item.
: SHOWN ( ^ARENA:arena str -- str ) s" !" swap JOIN ;

: ROT ( ^ARENA:arena -- COM:unknown )
   COM:OUT-SLOT {: out:^ :}
   0 out BYTE-VIEW GET-ROT
   s" GetRunningObjectTable succeeds" T-LABEL 0 T=
   out @ ;

: MONIKER ( ^ARENA:arena str -- COM:unknown )
   {: a:^ item:str :}
   a COM:OUT-SLOT {: out:^ :}
   a s" !" COM:>BSTR  a item COM:>BSTR  out BYTE-VIEW ITEM-MONIKER
   s" CreateItemMoniker succeeds" T-LABEL 0 T=
   out @ ;

\ The registration's key.
: REGISTER ( ^ARENA:arena COM:unknown COM:unknown COM:unknown -- n )
   {: a:^ table:COM:unknown obj:COM:unknown m:COM:unknown :}
   a 1 cells ARENA:ALLOC drop CELL-VIEW {: key:^ :}
   a table REGISTER-SLOT 4 COM:METHOD  0 COM:PASS
   obj UNKNOWN>N COM:PASS  m UNKNOWN>N COM:PASS  key FFI:>CELL COM:PASS
   COM:DONE
   key @ ;

: REVOKE ( ^ARENA:arena COM:unknown n -- )
   {: a:^ table:COM:unknown key:n :}
   a table REVOKE-SLOT 1 COM:METHOD key COM:PASS COM:DONE ;

: FOUND ( ^ARENA:arena str COM:unknown -- )
   {: a:^ shown:str obj:COM:unknown :}
   a shown COM:RUNNING TTRUE
   UNKNOWN>N obj UNKNOWN>N T= ;

: HAS? ( ^VEC:vector<str> str -- bool )
   {: names:^ want:str :}
   false names VEC:COUNT 0 ?do names i VEC:AT @ want STR:= or loop ;

: LOOKUPS ( ^ARENA:arena str str COM:unknown COM:unknown -- )
   {: a:^ item:str other:str one:COM:unknown two:COM:unknown :}
   s" RUNNING answers the object registered under the name" T-LABEL
   a a item SHOWN one FOUND
   s" RUNNING answers the object of a second name" T-LABEL
   a a other SHOWN two FOUND
   a s" HABU-DISPATCH-TEST-" ITEM {: upper:str :}
   s" RUNNING ignores the name's case" T-LABEL
   a a upper SHOWN one FOUND
   a ARENA:ALLOCATOR 0 [type] str VEC:NEW {: names:^ :}
   a names COM:RUNNING-NAMES
   s" RUNNING-NAMES holds the name" T-LABEL
   names a item SHOWN HAS? TTRUE
   s" RUNNING-NAMES holds the second name" T-LABEL
   names a other SHOWN HAS? TTRUE ;

\ U+D800, unpaired, as WTF-8.
: LONE ( -- str ) s\" \xED\xA0\x80" ;

\ Whether MONIKER-NAME reads the entry's name as the text.
: NAME-IS? ( COM:unknown ^ARENA:arena COM:unknown str -- bool )
   {: m:COM:unknown a:^ ctx:COM:unknown want:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ctx m v COM:MONIKER-NAME 0= if false exit then
   v VEC:BYTES want STR:= ;

\ Whether MONIKER-NAME reads the text as an entry's name in a walk of the
\ table.
: READS? ( ^ARENA:arena str -- bool )
   {: a:^ want:str :}
   a COM:RUNNING-TABLE {: table:COM:unknown :}
   a COM:BIND-CONTEXT {: ctx:COM:unknown :}
   a table COM:RUNNING-MONIKERS {: e:COM:unknown :}
   false begin a e COM:NEXT-MONIKER while
      a ctx want NAME-IS? or
   repeat drop ;

\ The table holds an entry whose name is the item's, then LONE.
: LONE-CASES ( ^ARENA:arena str -- )
   {: a:^ item:str :}
   a a item LONE JOIN SHOWN {: lone:str :}
   s" MONIKER-NAME reads a name holding an unpaired surrogate as WTF-8" T-LABEL
   a lone READS? TTRUE
   a ARENA:ALLOCATOR 0 [type] str VEC:NEW {: names:^ :}
   a names COM:RUNNING-NAMES
   s" RUNNING-NAMES leaves out a name that is not UTF-8" T-LABEL
   names lone HAS? TFALSE
   s" RUNNING walks past a name that is not UTF-8" T-LABEL
   a a a item s" -absent" JOIN SHOWN COM:RUNNING TFALSE drop ;

\ IUnknown's AddRef and Release vtable byte offsets.
8 constant ADDREF-AT
16 constant RELEASE-AT

\ The object's reference count, as Release answers it after an AddRef.
: REFS ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a u ADDREF-AT 0 COM:METHOD COM:DONE-N drop
   a u RELEASE-AT 0 COM:METHOD COM:DONE-N ;

: HELD ( ^ARENA:arena str COM:unknown -- )
   {: a:^ item:str one:COM:unknown :}
   a one REFS {: before:n :}
   ARENA:NEW {: r:^ :}
   r a item SHOWN COM:RUNNING drop drop
   s" RUNNING's answer is a reference of its own" T-LABEL
   a one REFS before 1+ T=
   r ARENA:RELEASE
   s" released with RUNNING's arena" T-LABEL
   a one REFS before T= ;

: TEST-RUNNING ( ^ARENA:arena -- )
   {: a:^ :}
   VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   a VTBL BYTE-VIEW VTBL BYTE-VIEW 0 COM:OBJECT {: one:COM:unknown :}
   a VTBL BYTE-VIEW VTBL BYTE-VIEW 0 COM:OBJECT {: two:COM:unknown :}
   a s" habu-dispatch-test-" ITEM {: item:str :}
   a item s" -other" JOIN {: other:str :}
   a ROT {: table:COM:unknown :}
   a table one  a item MONIKER  REGISTER {: key-one:n :}
   a table two  a other MONIKER  REGISTER {: key-two:n :}
   a table one  a a item LONE JOIN MONIKER  REGISTER {: key-lone:n :}
   [: a item other one two LOOKUPS  a item one HELD  a item LONE-CASES ;]
   [: a table key-one REVOKE  a table key-two REVOKE
      a table key-lone REVOKE ;] finally
   s" RUNNING answers false for a name Revoke removed" T-LABEL
   a a item SHOWN COM:RUNNING TFALSE drop ;

: FILL-IMPL ( ^u8 -- n )
   {: e:^ :}
   FILLED e SCODE-AT + LE:U32!
   FILL-TEXT @ SYS-ALLOC-STRING e TEXT-AT + CELL-VIEW !
   0 ;

\ IDispatch::Invoke, leaving its exception to the fill-in.
: INVOKE-IMPL ( n n n n n n n ^u8 n -- n )
   {: this:n id:n riid:n lcid:n flags:n params:n result:n e:^ arg-err:n :}
   FILL-ENTRY @ e FILL-AT + CELL-VIEW !
   DISP-E-EXCEPTION ;

CALLBACK: ON-FILL ( ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK
CALLBACK: ON-INVOKE ( n n n n n n n ^u8 n -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK

' FILL-IMPL ON-FILL-BODY !
' INVOKE-IMPL ON-INVOKE-BODY !

: TEST-FILL ( ^ARENA:arena -- )
   {: a:^ :}
   a s" habu fill-in" COM:>BSTR FILL-TEXT !
   ON-FILL TASK:CALLER-CONTEXT FFI-CB:ENTRY FILL-ENTRY !
   DISPATCH-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   ON-INVOKE TASK:CALLER-CONTEXT FFI-CB:ENTRY DISPATCH-VTBL 6 cells + !
   a DISPATCH-VTBL BYTE-VIEW IDISPATCH 1 COM:OBJECT {: obj:COM:unknown :}
   s" an exception a fill-in completes throws E-COM" T-LABEL
   [: a obj 1 COM:DISPATCH-METHOD a ARGS COM:DISPATCH-CALL drop ;]
   COM:E-COM TTHROWSQ
   COM:FAILURE {: hr:n text:str :}
   s" FAILURE answers the fill-in's scode" T-LABEL
   hr FILLED T=
   s" FAILURE answers the fill-in's description" T-LABEL
   text s" habu fill-in" T$= ;

\ Fails the case and stops it on a failed HRESULT.
: MADE ( n -- )
   {: hr:n :}
   hr 0 T=
   hr 0<> if COM:E-COM throw then ;

\ n zeroed bytes, n a whole number of cells.
: ZEROS ( ^ARENA:arena n -- ^u8 )
   {: a:^ n:n :}
   a n ARENA:ALLOC drop {: p:^ :}
   n 0 ?do 0 p i + CELL-VIEW ! 1 cells +loop
   p ;

\ The ELEMDESC at p: a pointer to the VARTYPE, with the PARAMFLAGs.
: PARAM! ( ^ARENA:arena n n ^u8 -- )
   {: a:^ vt:n flags:n p:^ :}
   a 16 ZEROS {: to:^ :}
   vt to 8 + LE:U16!
   to FFI:>CELL p CELL-VIEW !
   COM:VT-PTR p 8 + LE:U16!
   flags p 24 + LE:U16! ;

: NAME! ( ^ARENA:arena str ^u8 n -- )
   {: a:^ s:str p:^ i:n :}
   a s COM:>BSTR p i cells + CELL-VIEW ! ;

: UPDATE-NAMES ( ^ARENA:arena -- ^u8 )
   {: a:^ :}
   a 32 ZEROS {: p:^ :}
   a s" Update" p 0 NAME!
   a s" count" p 1 NAME!
   a s" text" p 2 NAME!
   a s" value" p 3 NAME!
   p ;

\ HRESULT Update([in, out] long* count, [out] BSTR* text,
\ [in, out] VARIANT* value), pure virtual, DISPID 1.
: UPDATE-DESC ( ^ARENA:arena -- ^u8 )
   {: a:^ :}
   a 96 ZEROS {: ps:^ :}
   a COM:VT-I4 FLAG-IN FLAG-OUT or ps PARAM!
   a COM:VT-BSTR FLAG-OUT ps 32 + PARAM!
   a COM:VT-VARIANT FLAG-IN FLAG-OUT or ps 64 + PARAM!
   a 88 ZEROS {: f:^ :}
   1 f LE:U32!
   ps FFI:>CELL f 16 + CELL-VIEW !
   FUNC-PURE-VIRTUAL f 24 + LE:U32!
   INVOKE-FUNC f 28 + LE:U32!
   CC-STDCALL f 32 + LE:U32!
   3 f 36 + LE:U16!
   COM:VT-HRESULT f 56 + LE:U16!
   f ;

: ADD-UPDATE ( ^ARENA:arena COM:unknown -- )
   {: a:^ info:COM:unknown :}
   a info ADD-FUNC-SLOT 2 COM:METHOD 0 COM:PASS
   a UPDATE-DESC FFI:>CELL COM:PASS COM:DONE
   a info FUNC-NAMES-SLOT 3 COM:METHOD 0 COM:PASS
   a UPDATE-NAMES FFI:>CELL COM:PASS 4 COM:PASS COM:DONE ;

: UNKNOWN-INFO ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   a a s" C:\Windows\System32\stdole2.tlb" COM:LOAD-TYPELIB
   s" IUnknown" COM:FIND-TYPE drop ;

\ The type derives from IUnknown, so LayOut places Update in the fourth slot.
: DERIVE ( ^ARENA:arena COM:unknown -- )
   {: a:^ info:COM:unknown :}
   a 8 ZEROS {: href:^ :}
   a info ADD-REF-SLOT 2 COM:METHOD a UNKNOWN-INFO UNKNOWN>N COM:PASS
   href FFI:>CELL COM:PASS COM:DONE
   a info ADD-IMPL-SLOT 2 COM:METHOD 0 COM:PASS href LE:U32@ COM:PASS
   COM:DONE ;

\ The ITypeInfo of interface IByRef : IUnknown, of a type library never
\ saved.
: BYREF-INFO ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   a COM:OUT-SLOT {: lib:^ :}
   s" CreateTypeLib2 makes a type library" T-LABEL
   SYS-WIN64 a s" habu-byref.tlb" COM:>BSTR lib BYTE-VIEW NEW-TYPELIB MADE
   a COM:OUT-SLOT {: info:^ :}
   a lib @ NEW-INFO-SLOT 3 COM:METHOD a s" IByRef" COM:>BSTR COM:PASS
   COM:TKIND-INTERFACE COM:PASS info FFI:>CELL COM:PASS COM:DONE
   a info @ GUID-SLOT 1 COM:METHOD IBYREF FFI:>CELL COM:PASS COM:DONE
   a info @ DERIVE
   a info @ ADD-UPDATE
   a info @ LAY-OUT-SLOT 0 COM:METHOD COM:DONE
   a info @ ITYPEINFO COM:QUERY ;

\ Update: count += the I4 value holds, then text and value hold copies of
\ BYREF-TEXT.
: UPDATE-IMPL ( n ^u8 ^u8 ^u8 -- n )
   {: this:n count:^ text:^ v:^ :}
   v LE:U16@ COM:VT-I4 <> if E-UNEXPECTED exit then
   count LE:S32@  v 8 + LE:S32@ +  count LE:U32!
   BYREF-TEXT @ SYS-ALLOC-STRING text CELL-VIEW !
   BYREF-TEXT @ SYS-ALLOC-STRING v 8 + CELL-VIEW !
   COM:VT-BSTR v LE:U16!
   0 ;

CALLBACK: ON-UPDATE ( n ^u8 ^u8 ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK

' UPDATE-IMPL ON-UPDATE-BODY !

\ The IDispatch CreateStdDispatch makes for a Habu IByRef object, which is
\ its controlling unknown.
: BYREF-DISPATCH ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   a s" by reference" COM:>BSTR BYREF-TEXT !
   BYREF-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   ON-UPDATE TASK:CALLER-CONTEXT FFI-CB:ENTRY BYREF-VTBL 3 cells + !
   a BYREF-VTBL BYTE-VIEW IBYREF 1 COM:OBJECT UNKNOWN>N {: obj:n :}
   a BYREF-INFO UNKNOWN>N {: info:n :}
   a COM:OUT-SLOT {: inner:^ :}
   s" CreateStdDispatch makes the object's IDispatch" T-LABEL
   obj obj info inner BYTE-VIEW STD-DISPATCH MADE
   a inner @ IDISPATCH COM:QUERY ;

: REF-ARG ( ^ARENA:arena ^VEC:vector<^COM:value> ^COM:value n -- )
   {: a:^ args:^ x:^ vt:n :}
   a COM:VARIANT {: y:^ :}
   x vt y COM:REF>VARIANT
   y args VEC:PUSH ! ;

\ Calls Update with count 41 by reference as VARTYPE n, an EMPTY text and
\ the value I4 1; answers the three referents.
: UPDATE ( ^ARENA:arena COM:unknown n -- ^COM:value ^COM:value ^COM:value )
   {: a:^ d:COM:unknown vt:n :}
   a COM:VARIANT {: count:^ :}
   41 COM:VT-I4 count COM:N>VARIANT
   a COM:VARIANT {: text:^ :}
   a COM:VARIANT {: value:^ :}
   1 COM:VT-I4 value COM:N>VARIANT
   a ARGS {: args:^ :}
   a args count vt REF-ARG
   a args text COM:VT-BSTR REF-ARG
   a args value COM:VT-VARIANT REF-ARG
   a d  d s" Update" COM:DISPATCH-ID  COM:DISPATCH-METHOD args
   COM:DISPATCH-CALL drop
   count text value ;

: TEST-BYREF ( ^ARENA:arena -- )
   {: a:^ :}
   a BYREF-DISPATCH {: d:COM:unknown :}
   a d COM:VT-I4 UPDATE {: count:^ text:^ value:^ :}
   s" a member writes an [in, out] long to its referent" T-LABEL
   count COM:VARIANT>N 42 T=
   s" an EMPTY referent reads the BSTR a member writes" T-LABEL
   a text COM:VARIANT>STR s" by reference" T$=
   s" a VARIANT by reference holds the type a member writes" T-LABEL
   a value COM:VARIANT>STR s" by reference" T$=
   s" a VARIANT by reference for an [in, out] long throws E-COM" T-LABEL
   [: a d COM:VT-VARIANT UPDATE drop drop drop ;] COM:E-COM TTHROWSQ
   s" Invoke answers DISP_E_TYPEMISMATCH for it" T-LABEL
   COM:FAILURE drop DISP-E-TYPEMISMATCH T= ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEST-CLSID
   a TEST-FSO
   a TEST-DICTIONARY
   a TEST-DESCRIPTION
   a TEST-RUNNING
   a TEST-FILL
   a TEST-BYREF ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
