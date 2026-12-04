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
\ one Revoke removed; RUNNING-NAMES missing a registered name.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-dispatch.f
require src/lib/com-object.f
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

GUID: FSO {0d43fe01-f093-11cf-8940-00a0c9054228}
GUID: DICTIONARY {ee09b103-97e0-11cf-978f-00a02463e06f}
GUID: WSH-SHELL {72c24dd5-d70a-438b-8a42-98424b88afb8}
GUID: IDISPATCH {00020400-0000-0000-c000-000000000046}

create VTBL 3 cells allot
create DISPATCH-VTBL 7 cells allot
\ The fill-in's entry, and the BSTR whose copy it describes the exception
\ with.
create FILL-ENTRY 1 cells allot
create FILL-TEXT 1 cells allot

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
   a v COM:VARIANT>UNKNOWN {: drives:COM:unknown held:bool :}
   s" a property get answers the Drives collection" T-LABEL
   held TTRUE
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
   [: a item other one two LOOKUPS ;]
   [: a table key-one REVOKE  a table key-two REVOKE ;] finally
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

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEST-CLSID
   a TEST-FSO
   a TEST-DICTIONARY
   a TEST-DESCRIPTION
   a TEST-RUNNING
   a TEST-FILL ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
