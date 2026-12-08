\ E2E of COM's type library reader against Windows' own libraries: scrrun.dll
\ loaded by path, stdole by its registration. A windows-x86-64 program: build
\ it and run its MAIN by hand; it needs COM, so it runs in no suite. It prints
\ every scrrun type. Fails on: a library not loaded from the path
\ or registration given; TYPE-COUNT not the library's count; TYPE-INFO n not
\ the type the library's n-th name names; FIND-TYPE answering a type for a
\ name the library lacks; an enum constant's value, a parameter's name, flags
\ or type, an alias's named type included, or a vtable offset READ-TYPE reads
\ wrong, the offsets shown by real
\ calls on a Scripting.Dictionary; a record's size or field offsets read
\ wrong; VTABLE-TYPE missing a dual interface's vtable or answering one for
\ an interface or a non-dual dispinterface; TYPELIB-NAME or TYPELIB-ID
\ misreading the library's name, LIBID or version.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-typelib.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/test/assert.f

package COM-TYPELIB-TEST
private

GUID: STDOLE {00020430-0000-0000-c000-000000000046}

72 constant DOCUMENTATION-SLOT     \ ITypeLib::GetDocumentation
1 constant PARAMFLAG-IN
4 constant INVOKE-PUT

: SCRRUN ( -- str ) s" C:\Windows\System32\scrrun.dll" ;

: CELL-IN ( ^ARENA:arena -- ^n ) 1 cells ARENA:ALLOC drop CELL-VIEW ;

\ The library's own name for its n-th type.
: NTH-NAME ( ^ARENA:arena COM:unknown n -- str )
   {: a:^ lib:COM:unknown i:n :}
   a CELL-IN {: out:^ :}
   a lib DOCUMENTATION-SLOT 5 COM:METHOD i COM:PASS out FFI:>CELL COM:PASS
   0 COM:PASS 0 COM:PASS 0 COM:PASS COM:DONE
   a out @ COM:BSTR> ;

\ The index of the type's function of that name, -1 when it has none.
: FUNC-INDEX ( ^COM:type str -- n )
   {: t:^ name:str :}
   t COM-TYPE:FUNCS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT COM-FUNC:NAME @ name STR:= if i unloop exit then
   loop -1 ;

\ The index of the type's property put of that name, -1 when it has none.
: PUT-INDEX ( ^COM:type str -- n )
   {: t:^ name:str :}
   t COM-TYPE:FUNCS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: f:^ :}
      f COM-FUNC:NAME @ name STR:=
      f COM-FUNC:INVOKE @ INVOKE-PUT =  and if i unloop exit then
   loop -1 ;

: VAR-INDEX ( ^COM:type str -- n )
   {: t:^ name:str :}
   t COM-TYPE:VARS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT COM-VAR:NAME @ name STR:= if i unloop exit then
   loop -1 ;

\ The record field's offset, -1 when the type has no such field.
: FIELD-OFFSET ( ^COM:type str -- n )
   {: t:^ name:str :}
   t name VAR-INDEX {: i:n :}
   i 0< if -1 exit then
   t COM-TYPE:VARS @ i VEC:AT COM-VAR:OFFSET @ ;

: SHOW-N ( n -- ) FMT:INT$ type s"  " type ;

: SHOW-DESC ( ^COM:desc -- )
   {: d:^ :}
   d COM-DESC:VT @ SHOW-N
   d COM-DESC:NAME @ STR:LEN 0<> if
      d COM-DESC:NAME @ type s" /" type d COM-DESC:KIND @ SHOW-N
   then
   d COM-DESC:INNER @ MATCH nullable
      none OF ENDOF
      some OF s" > " type RECURSE ENDOF
   ;MATCH ;

: SHOW-FUNC ( ^COM:func -- )
   {: f:^ :}
   s"   " type f COM-FUNC:OFFSET @ SHOW-N f COM-FUNC:NAME @ type
   s"  invoke " type f COM-FUNC:INVOKE @ SHOW-N s" ( " type
   f COM-FUNC:PARAMS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: p:^ :}
      p COM-PARAM:NAME @ type s" :" type p COM-PARAM:FLAGS @ SHOW-N p COM-PARAM:DESC @ SHOW-DESC
   loop
   s" ) " type f COM-FUNC:RESULT @ SHOW-DESC cr ;

: SHOW-VAR ( ^COM:var -- )
   {: v:^ :}
   s"   " type v COM-VAR:NAME @ type s"  = " type v COM-VAR:VALUE @ SHOW-N
   s" at " type v COM-VAR:OFFSET @ SHOW-N v COM-VAR:DESC @ SHOW-DESC cr ;

: SHOW-TYPE ( ^COM:type -- )
   {: t:^ :}
   t COM-TYPE:NAME @ type s"  kind " type t COM-TYPE:KIND @ SHOW-N
   s" size " type t COM-TYPE:SIZE @ SHOW-N s" vft " type t COM-TYPE:VFT @ SHOW-N
   t COM-TYPE:BASES @ {: b:^ :}
   b VEC:COUNT 0 ?do s" : " type b i VEC:AT @ type loop cr
   t COM-TYPE:FUNCS @ {: fv:^ :}
   fv VEC:COUNT 0 ?do fv i VEC:AT SHOW-FUNC loop
   t COM-TYPE:VARS @ {: vv:^ :}
   vv VEC:COUNT 0 ?do vv i VEC:AT SHOW-VAR loop ;

\ Lists the n-th type, a dual interface by its vtable, and answers whether
\ READ-TYPE named it as the library names its n-th type.
: LIST-ONE ( ^ARENA:arena COM:unknown n -- bool )
   {: a:^ lib:COM:unknown i:n :}
   a lib i COM:TYPE-INFO {: ti:COM:unknown :}
   a ti COM:READ-TYPE {: t:^ :}
   a ti COM:VTABLE-TYPE if a swap COM:READ-TYPE SHOW-TYPE else drop t SHOW-TYPE then
   t COM-TYPE:NAME @ a lib i NTH-NAME STR:= ;

\ How many types READ-TYPE named other than the library does.
: LIST ( ^ARENA:arena COM:unknown -- n )
   {: a:^ lib:COM:unknown :}
   0 lib COM:TYPE-COUNT 0 ?do a lib i LIST-ONE 0= if 1+ then loop ;

\ An I4 VARIANT holding n.
: VARIANT-I4 ( ^ARENA:arena n -- n )
   {: a:^ v:n :}
   a 24 ARENA:ALLOC drop {: p:^ :}
   COM:VT-I4 p LE:U16!  v p 8 + LE:U32!
   p FFI:>CELL ;

: DICT-COUNT ( ^ARENA:arena COM:unknown n -- n )
   {: a:^ d:COM:unknown off:n :}
   a CELL-IN {: out:^ :}
   a d off 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   out BYTE-VIEW LE:S32@ ;

: DICT-ADD ( ^ARENA:arena COM:unknown n n n -- )
   {: a:^ d:COM:unknown off:n k:n v:n :}
   a d off 2 COM:METHOD a k VARIANT-I4 COM:PASS a v VARIANT-I4 COM:PASS COM:DONE ;

: TEST-LIST ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   s" TYPE-INFO n reads the type the library names n-th" T-LABEL
   a lib LIST 0 T=
   lib COM:TYPE-COUNT {: n:n :}
   s" TYPE-INFO past TYPE-COUNT's last type throws E-COM" T-LABEL
   [: a lib n COM:TYPE-INFO drop ;] COM:E-COM TTHROWSQ ;

: ENUM-VALUE ( ^ARENA:arena COM:unknown str str -- n )
   {: a:^ lib:COM:unknown enum:str name:str :}
   a lib enum COM:FIND-TYPE 0= if drop -99 exit then {: ti:COM:unknown :}
   a ti COM:READ-TYPE {: t:^ :}
   t name VAR-INDEX {: i:n :}
   i 0< if -99 exit then
   t COM-TYPE:VARS @ i VEC:AT COM-VAR:VALUE @ ;

: TEST-ENUMS ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   s" READ-TYPE reads Tristate's TristateTrue as -1" T-LABEL
   a lib s" Tristate" s" TristateTrue" ENUM-VALUE -1 T=
   s" READ-TYPE reads Tristate's TristateUseDefault as -2" T-LABEL
   a lib s" Tristate" s" TristateUseDefault" ENUM-VALUE -2 T=
   s" READ-TYPE reads CompareMethod's TextCompare as 1" T-LABEL
   a lib s" CompareMethod" s" TextCompare" ENUM-VALUE 1 T=
   s" READ-TYPE reads IOMode's ForAppending as 8" T-LABEL
   a lib s" IOMode" s" ForAppending" ENUM-VALUE 8 T= ;

: PARAM-AT ( ^COM:type n n -- ^COM:param )
   {: t:^ fi:n pi:n :}
   t COM-TYPE:FUNCS @ fi VEC:AT COM-FUNC:PARAMS @ pi VEC:AT ;

: TEST-ADD-PARAMS ( ^COM:type n -- )
   {: t:^ ai:n :}
   s" READ-TYPE names Add's parameters Key and Item" T-LABEL
   t ai 0 PARAM-AT COM-PARAM:NAME @ s" Key" STR:=
   t ai 1 PARAM-AT COM-PARAM:NAME @ s" Item" STR:= and TTRUE
   s" READ-TYPE reads Add's Key as an in VARIANT*" T-LABEL
   t ai 0 PARAM-AT {: p:^ :}
   p COM-PARAM:FLAGS @ PARAMFLAG-IN =
   p COM-PARAM:DESC @ COM-DESC:VT @ 26 = and
   p COM-PARAM:DESC @ COM-DESC:INNER @ MATCH nullable
      none OF false ENDOF
      some OF COM-DESC:VT @ 12 = ENDOF
   ;MATCH and TTRUE ;

\ Count and Add called at the offsets READ-TYPE read, on a Dictionary made
\ from the coclass's and the interface's GUIDs READ-TYPE read.
: TEST-CALLS ( ^ARENA:arena COM:unknown ^COM:type n n -- )
   {: a:^ lib:COM:unknown t:^ ci:n ai:n :}
   a lib s" Dictionary" COM:FIND-TYPE {: cls:COM:unknown found:bool :}
   s" LOAD-TYPELIB's scrrun library has Dictionary" T-LABEL found TTRUE
   found 0= if exit then
   a a cls COM:READ-TYPE COM-TYPE:GUID @ t COM-TYPE:GUID @ COM:CREATE-INSTANCE
   {: d:COM:unknown :}
   t COM-TYPE:FUNCS @ ci VEC:AT COM-FUNC:OFFSET @ {: co:n :}
   t COM-TYPE:FUNCS @ ai VEC:AT COM-FUNC:OFFSET @ {: ao:n :}
   s" Count at READ-TYPE's offset answers 0 for a new Dictionary" T-LABEL
   a d co DICT-COUNT 0 T=
   a d ao 1 10 DICT-ADD
   a d ao 2 20 DICT-ADD
   s" Count answers 2 after two Adds at READ-TYPE's offset" T-LABEL
   a d co DICT-COUNT 2 T= ;

\ CompareMode's property put, whose parameter is the enum CompareMethod.
: TEST-COMPARE-MODE ( ^COM:type -- )
   {: t:^ :}
   t s" CompareMode" PUT-INDEX {: mi:n :}
   s" READ-TYPE reads IDictionary's CompareMode put" T-LABEL
   mi 0< 0= TTRUE
   mi 0< if exit then
   t COM-TYPE:FUNCS @ mi VEC:AT COM-FUNC:PARAMS @ 0 VEC:AT
   COM-PARAM:DESC @ {: d:^ :}
   s" READ-TYPE reads CompareMode's parameter as the enum CompareMethod" T-LABEL
   d COM-DESC:VT @ 29 =  d COM-DESC:NAME @ s" CompareMethod" STR:= and
   d COM-DESC:KIND @ COM:TKIND-ENUM = and TTRUE ;

\ GetStandardStream's first parameter, typed by the alias StandardStreamTypes
\ that MIDL makes of a typedef enum.
: TEST-ALIAS ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   a lib s" IFileSystem3" COM:FIND-TYPE {: fs:COM:unknown found:bool :}
   s" LOAD-TYPELIB's scrrun library has IFileSystem3" T-LABEL found TTRUE
   found 0= if exit then
   a fs COM:READ-TYPE {: t:^ :}
   t s" GetStandardStream" FUNC-INDEX {: gi:n :}
   s" READ-TYPE reads IFileSystem3's GetStandardStream" T-LABEL
   gi 0< 0= TTRUE
   gi 0< if exit then
   t gi 0 PARAM-AT COM-PARAM:DESC @ {: d:^ :}
   s" READ-TYPE reads GetStandardStream's first parameter as the alias StandardStreamTypes" T-LABEL
   d COM-DESC:VT @ 29 =  d COM-DESC:NAME @ s" StandardStreamTypes" STR:= and
   d COM-DESC:KIND @ COM:TKIND-ALIAS = and TTRUE
   s" READ-TYPE reads the alias StandardStreamTypes as naming an enum" T-LABEL
   d COM-DESC:INNER @ MATCH nullable
      none OF false ENDOF
      some OF dup COM-DESC:VT @ 29 =  swap COM-DESC:KIND @ COM:TKIND-ENUM = and ENDOF
   ;MATCH TTRUE ;

: TEST-DICTIONARY ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   a lib s" IDictionary" COM:FIND-TYPE {: disp:COM:unknown found:bool :}
   s" LOAD-TYPELIB's scrrun library has IDictionary" T-LABEL found TTRUE
   found 0= if exit then
   a disp COM:VTABLE-TYPE {: vt:COM:unknown dual:bool :}
   s" VTABLE-TYPE of the dual IDictionary answers its vtable interface" T-LABEL
   dual TTRUE
   dual 0= if exit then
   a vt COM:READ-TYPE {: t:^ :}
   s" IDictionary's vtable type is an interface" T-LABEL
   t COM-TYPE:KIND @ COM:TKIND-INTERFACE T=
   s" VTABLE-TYPE of IDictionary's vtable interface answers false" T-LABEL
   a vt COM:VTABLE-TYPE nip TFALSE
   t s" Count" FUNC-INDEX {: ci:n :}
   t s" Add" FUNC-INDEX {: ai:n :}
   s" READ-TYPE reads IDictionary's Count and Add" T-LABEL
   ci 0< 0=  ai 0< 0=  and TTRUE
   ci 0<  ai 0<  or if exit then
   t ai TEST-ADD-PARAMS
   t TEST-COMPARE-MODE
   a lib t ci ai TEST-CALLS ;

\ stdole's FontEvents is a dispinterface that is not dual.
: TEST-FONT-EVENTS ( ^ARENA:arena COM:unknown -- )
   {: a:^ ole:COM:unknown :}
   a ole s" FontEvents" COM:FIND-TYPE {: fe:COM:unknown found:bool :}
   s" REGISTERED-TYPELIB of stdole 2.0 finds FontEvents" T-LABEL found TTRUE
   found 0= if exit then
   s" VTABLE-TYPE of a non-dual dispinterface answers false" T-LABEL
   a fe COM:VTABLE-TYPE nip TFALSE ;

: TEST-GUID ( ^ARENA:arena COM:unknown -- )
   {: a:^ ole:COM:unknown :}
   a ole s" GUID" COM:FIND-TYPE {: g:COM:unknown found:bool :}
   s" REGISTERED-TYPELIB of stdole 2.0 finds GUID" T-LABEL found TTRUE
   found 0= if exit then
   a g COM:READ-TYPE {: t:^ :}
   s" READ-TYPE reads GUID as a 16-byte record" T-LABEL
   t COM-TYPE:KIND @ COM:TKIND-RECORD =  t COM-TYPE:SIZE @ 16 = and TTRUE
   s" READ-TYPE reads GUID's Data2 at offset 4" T-LABEL
   t s" Data2" FIELD-OFFSET 4 T=
   s" READ-TYPE reads GUID's Data4 at offset 8" T-LABEL
   t s" Data4" FIELD-OFFSET 8 T= ;

: TEST-LIB ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   s" TYPELIB-NAME reads scrrun's name" T-LABEL
   a lib COM:TYPELIB-NAME s" Scripting" T$=
   a 16 ARENA:ALLOC drop {: g:^ :}
   lib g COM:TYPELIB-ID {: major:n minor:n :}
   s" TYPELIB-ID reads scrrun's LIBID" T-LABEL
   a g COM:GUID>TEXT s" {420B2830-E718-11CF-893D-00A0C9054228}" T$=
   s" TYPELIB-ID reads scrrun's version 1.0" T-LABEL
   major 1 T=  minor 0 T= ;

: TEST-STDOLE ( ^ARENA:arena -- )
   {: a:^ :}
   a STDOLE 2 0 COM:REGISTERED-TYPELIB {: ole:COM:unknown :}
   a ole s" IUnknown" COM:FIND-TYPE {: unk:COM:unknown found:bool :}
   s" REGISTERED-TYPELIB of stdole 2.0 finds IUnknown" T-LABEL found TTRUE
   found 0= if exit then
   a unk COM:READ-TYPE {: t:^ :}
   s" READ-TYPE reads IUnknown's Release at vtable offset 16" T-LABEL
   t s" Release" FUNC-INDEX {: ri:n :}
   ri 0< if -1 else t COM-TYPE:FUNCS @ ri VEC:AT COM-FUNC:OFFSET @ then 16 T=
   s" VTABLE-TYPE of an interface answers false" T-LABEL
   a unk COM:VTABLE-TYPE nip TFALSE
   s" FIND-TYPE of a missing name answers false" T-LABEL
   a ole s" NoSuchType" COM:FIND-TYPE nip TFALSE
   a ole TEST-FONT-EVENTS
   a ole TEST-GUID ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a SCRRUN COM:LOAD-TYPELIB {: lib:COM:unknown :}
   a lib TEST-DICTIONARY
   a lib TEST-ENUMS
   a lib TEST-ALIAS
   a lib TEST-LIST
   a lib TEST-LIB
   a TEST-STDOLE ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
