\ com-dispatch.f - COM calls by member name and the Running Object Table,
\ package COM. DISPATCH-ID and DISPATCH-CALL take an IDispatch interface.
\ A member's exception (DISP_E_EXCEPTION) is thrown as E-COM with its
\ scode, or DISP_E_EXCEPTION when it sets none, and its description.
\ STORAGE CLASS. CALLER-OWNED: no module state.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-variant.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/string.f
require src/lib/unicode.f
require src/lib/utf16.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package COM
public

\ DISPATCH-CALL's flags, as Invoke's wFlags.
1 constant DISPATCH-METHOD
2 constant DISPATCH-PROPERTYGET
4 constant DISPATCH-PROPERTYPUT

private

LIBRARY ole32.dll
FUNCTION: CLSID-FROM-PROGID CLSIDFromProgID ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: GET-ROT GetRunningObjectTable ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: NEW-BIND-CTX CreateBindCtx ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: TASK-MEM-FREE CoTaskMemFree ( n -- ) ;FUNCTION
LIBRARY oleaut32.dll
FUNCTION: NEW-ERROR-INFO CreateErrorInfo ( ^u8 -- i32 ) ;FUNCTION

-3 constant DISPID-PROPERTYPUT
$80020009 constant DISP-E-EXCEPTION
$400 constant LOCALE-USER          \ LOCALE_USER_DEFAULT
\ Vtable byte offsets.
40 constant IDS-SLOT               \ IDispatch::GetIDsOfNames
48 constant INVOKE-SLOT            \ IDispatch::Invoke
48 constant GET-OBJECT-SLOT        \ IRunningObjectTable::GetObject
72 constant ENUM-RUNNING-SLOT      \ IRunningObjectTable::EnumRunning
24 constant NEXT-SLOT              \ IEnumMoniker::Next
160 constant DISPLAY-NAME-SLOT     \ IMoniker::GetDisplayName
40 constant SET-TEXT-SLOT          \ ICreateErrorInfo::SetDescription

GUID: IID-NULL {00000000-0000-0000-0000-000000000000}
GUID: IID-ERRORINFO {1cf2b120-547d-101b-8e65-08002b2bd119}

\ An x64 DISPPARAMS: cArgs in the low 32 bits of `counts`, cNamedArgs in
\ the high.
STRUCTURE params DERIVE addr
   FIELD args n
   FIELD named n
   FIELD counts n
;STRUCTURE

\ An x64 EXCEPINFO: wCode and wReserved in `code`, scode in the low 32 bits
\ of its cell.
STRUCTURE excepinfo DERIVE addr
   FIELD code n
   FIELD source n
   FIELD text n
   FIELD help n
   FIELD context n
   FIELD reserved n
   FIELD fill n
   FIELD scode n
;STRUCTURE

CAST: >PARAMS ( ^u8 -- ^params )
CAST: >EXCEPINFO ( ^u8 -- ^excepinfo )

: CLSID-IN ( str ^u8 ^ARENA:arena -- )
   {: name:str out:^ a:^ :}
   a name >BSTR {: b:n :}
   FRESH
   b out CLSID-FROM-PROGID CHECKED ;

: DISPATCH-ID-IN ( unknown str ^ARENA:arena -- n )
   {: u:unknown name:str a:^ :}
   a 2 cells ARENA:ALLOC drop CELL-VIEW {: slots:^ :}
   a name >BSTR slots !
   slots 1 cells + {: id:^ :}
   a u IDS-SLOT 5 METHOD
   IID-NULL FFI:>CELL PASS  slots FFI:>CELL PASS  1 PASS
   LOCALE-USER PASS  id FFI:>CELL PASS  DONE
   id BYTE-VIEW LE:S32@ ;

\ The arguments' VARIANTs, the first last as Invoke reads them: byte copies
\ the caller's variants keep owning.
: LAY ( ^ARENA:arena ^VEC:vector<^value> -- ^u8 )
   {: a:^ args:^ :}
   args VEC:COUNT {: k:n :}
   a k VALUE-BYTES * ARENA:ALLOC drop {: p:^ :}
   k 0 ?do
      args i VEC:AT @ BYTE-VIEW
      p k 1- i - VALUE-BYTES * +  VALUE-BYTES BYTE-COPY
   loop
   p ;

: PUT? ( n -- bool )
   DISPATCH-PROPERTYPUT and 0<> ;

\ A put names its value, the first VARIANT laid, as DISPID_PROPERTYPUT.
: NAME-PUT ( ^ARENA:arena ^params -- )
   {: a:^ p:^ :}
   a 1 cells ARENA:ALLOC drop CELL-VIEW {: named:^ :}
   DISPID-PROPERTYPUT LOW32 and named !
   named FFI:>CELL p PARAMS-NAMED !
   p PARAMS-COUNTS @ 1 32 lshift or p PARAMS-COUNTS ! ;

: PARAMS ( ^ARENA:arena ^VEC:vector<^value> n -- ^params )
   {: a:^ args:^ flags:n :}
   a PARAMS-BYTES ARENA:ALLOC drop >PARAMS {: p:^ :}
   a args LAY FFI:>CELL p PARAMS-ARGS !
   args VEC:COUNT p PARAMS-COUNTS !
   flags PUT? if a p NAME-PUT then
   p ;

: FREE-EXCEPINFO ( ^u8 -- )
   >EXCEPINFO {: e:^ :}
   e EXCEPINFO-SOURCE @ SYS-FREE
   e EXCEPINFO-TEXT @ SYS-FREE
   e EXCEPINFO-HELP @ SYS-FREE ;

: EXCEPTION ( ^ARENA:arena -- ^excepinfo )
   EXCEPINFO-BYTES [: FREE-EXCEPINFO ;] ARENA:ALLOC-DISPOSE drop
   >EXCEPINFO ;

\ DispCallFunc with a null instance calls the offset itself as the
\ address: here pfnDeferredFillIn.
: FILL-IN ( ^ARENA:arena ^excepinfo -- )
   {: a:^ e:^ :}
   e EXCEPINFO-FILL @ {: fill:n :}
   fill 0= if exit then
   a 0 >UNKNOWN fill 1 RAW-METHOD e FFI:>CELL PASS DONE-N drop ;

\ Makes the BSTR's text the thread's error description.
: SET-TEXT ( ^ARENA:arena n -- )
   {: a:^ text:n :}
   a OUT-SLOT {: made:^ :}
   FRESH
   made BYTE-VIEW NEW-ERROR-INFO CHECKED
   a made @ SET-TEXT-SLOT 1 METHOD text PASS DONE
   0 a made @ IID-ERRORINFO QUERY UNKNOWN>N SET-ERROR-INFO CHECKED ;

: FAIL-EXCEPTION ( ^ARENA:arena ^excepinfo -- )
   {: a:^ e:^ :}
   a e FILL-IN
   e EXCEPINFO-TEXT @ {: text:n :}
   text 0<> if a text SET-TEXT then
   e EXCEPINFO-SCODE @ LOW32 and
   dup FAILED? 0= if drop DISP-E-EXCEPTION then
   FAIL ;

: CALL-IN ( unknown n n ^VEC:vector<^value> ^value ^ARENA:arena -- )
   {: u:unknown id:n flags:n args:^ result:^ a:^ :}
   a args flags PARAMS {: p:^ :}
   a EXCEPTION {: e:^ :}
   a 1 cells ARENA:ALLOC drop {: bad:^ :}
   a u INVOKE-SLOT 8 METHOD
   id PASS  IID-NULL FFI:>CELL PASS  LOCALE-USER PASS  flags PASS
   p FFI:>CELL PASS  result FFI:>CELL PASS  e FFI:>CELL PASS
   bad FFI:>CELL PASS  DONE-N {: hr:n :}
   hr DISP-E-EXCEPTION = if a e FAIL-EXCEPTION then
   hr CHECKED ;

: FREE-HELD-NAME ( ^u8 -- ) CELL-VIEW @ TASK-MEM-FREE ;

\ Bytes before a wide text's terminating zero unit.
: WIDE-BYTES ( ^u8 -- n )
   {: p:^ :}
   0 begin p over + LE:U16@ 0<> while 2 + repeat ;

public

\ The steps of a walk of the Running Object Table, each on its own native
\ call. Every interface a step answers is released with the arena it is
\ given, newest first; a step releases nothing else.

\ The Running Object Table; E-COM when it cannot be had.
: RUNNING-TABLE ( ^ARENA:arena -- unknown )
   OUT-SLOT {: out:^ :}
   FRESH
   0 out BYTE-VIEW GET-ROT CHECKED
   out @ ;

\ A new bind context, as moniker calls take.
: BIND-CONTEXT ( ^ARENA:arena -- unknown )
   OUT-SLOT {: out:^ :}
   FRESH
   0 out BYTE-VIEW NEW-BIND-CTX CHECKED
   out @ ;

\ An enumeration of the monikers the table holds.
: RUNNING-MONIKERS ( ^ARENA:arena unknown -- unknown )
   {: a:^ table:unknown :}
   a OUT-SLOT {: out:^ :}
   a table ENUM-RUNNING-SLOT 1 METHOD out FFI:>CELL PASS DONE
   out @ ;

\ The enumeration's next moniker and true; null and false at its end.
: NEXT-MONIKER ( ^ARENA:arena unknown -- unknown bool )
   {: a:^ e:unknown :}
   a OUT-SLOT {: out:^ :}
   a e NEXT-SLOT 3 METHOD 1 PASS out FFI:>CELL PASS 0 PASS
   DONE-N {: hr:n :}
   hr CHECKED
   out @ hr 0= ;

\ Appends the display name of the moniker, the second interface, read
\ through the bind context, the first, to the empty vector as WTF-8, so an
\ unpaired surrogate is kept, and true; false when it cannot be read, so
\ another registrant's entry fails no walk. The name's native text is freed
\ with the arena; no interface is released.
: MONIKER-NAME ( ^ARENA:arena unknown unknown ^VEC:vector<u8> -- bool )
   {: a:^ ctx:unknown m:unknown v:^ :}
   a 1 cells [: FREE-HELD-NAME ;] ARENA:ALLOC-DISPOSE drop CELL-VIEW
   {: out:^ :}
   a m DISPLAY-NAME-SLOT 3 METHOD
   ctx UNKNOWN>N PASS  0 PASS  out FFI:>CELL PASS
   DONE-N FAILED? if false exit then
   out @ >BYTES dup WIDE-BYTES >str v UTF16:APPEND-LE>WTF8
   true ;

\ The object the table holds under the moniker; E-COM when it holds none.
: RUNNING-OBJECT ( ^ARENA:arena unknown unknown -- unknown )
   {: a:^ table:unknown m:unknown :}
   a OUT-SLOT {: out:^ :}
   a table GET-OBJECT-SLOT 2 METHOD
   m UNKNOWN>N PASS  out FFI:>CELL PASS  DONE
   out @ ;

private

\ MONIKER-NAME, false also for a name that is not UTF-8.
: UTF8-NAME? ( ^ARENA:arena unknown unknown ^VEC:vector<u8> -- bool )
   {: a:^ ctx:unknown m:unknown v:^ :}
   a ctx m v MONIKER-NAME 0= if false exit then
   v VEC:BYTES UTF8:VALID? ;

\ Whether the moniker's display name is the text, case ignored as .NET's
\ OrdinalIgnoreCase ignores it; a name unreadable or not UTF-8 is no match.
: NAMED? ( ^ARENA:arena unknown unknown str -- bool )
   {: a:^ ctx:unknown m:unknown want:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ctx m v UTF8-NAME? 0= if false exit then
   v VEC:BYTES want UNICODE:SIMPLE-CASE= ;

\ Runs the action on the enumeration's next entry; false at the end.
: STEP ( ^ARENA:arena unknown unknown unknown [ unknown unknown unknown -- bool ] -- bool )
   {: a:^ table:unknown ctx:unknown e:unknown act :}
   a e NEXT-MONIKER 0= if drop false exit then
   {: m:unknown :}
   table ctx m act execute ;

\ Runs the action on each entry's table, bind context and moniker until it
\ answers false.
: EACH-RUNNING ( ^ARENA:arena [ unknown unknown unknown -- bool ] -- )
   {: a:^ act :}
   a RUNNING-TABLE {: table:unknown :}
   a BIND-CONTEXT {: ctx:unknown :}
   a table RUNNING-MONIKERS {: e:unknown :}
   begin a table ctx e act STEP 0= until ;

\ Binds the entry's object in the first arena into the cell when the name
\ names it; false once bound.
: BIND-NAMED ( unknown unknown unknown ^ARENA:arena ^ARENA:arena str ^unknown -- bool )
   {: table:unknown ctx:unknown m:unknown to:^ a:^ want:str found:^unknown :}
   a ctx m want NAMED? 0= if true exit then
   to table m RUNNING-OBJECT found !
   false ;

: FIND-IN ( ^ARENA:arena str ^unknown ^ARENA:arena -- )
   {: to:^ name:str found:^unknown a:^ :}
   a [: to a name found BIND-NAMED ;] EACH-RUNNING ;

\ Pushes the entry's name when it reads as UTF-8, its bytes in the first
\ arena.
: KEEP-NAME ( unknown unknown unknown ^ARENA:arena ^VEC:vector<str> ^ARENA:arena -- bool )
   {: table:unknown ctx:unknown m:unknown to:^ names:^ a:^ :}
   to ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ctx m v UTF8-NAME? if v VEC:BYTES names VEC:PUSH ! then
   true ;

: NAMES-IN ( ^ARENA:arena ^VEC:vector<str> ^ARENA:arena -- )
   {: to:^ names:^ a:^ :}
   a [: to names a KEEP-NAME ;] EACH-RUNNING ;

public

\ The CLSID registered for the ProgID, into the 16 bytes.
: CLSID-OF ( str ^u8 -- ) [: CLSID-IN ;] ARENA:WITH ;

\ The IUnknown the Running Object Table holds under the display name, case
\ ignored, owned by the arena, and true; null and false when it holds none.
\ The walk's own interfaces are released before it answers.
: RUNNING ( ^ARENA:arena str -- unknown bool )
   {: a:^ name:str :}
   a 1 cells ARENA:ALLOC drop >UNKNOWN-CELL {: found:^ :}
   0 >UNKNOWN found !
   a name found [: FIND-IN ;] ARENA:WITH
   found @ dup UNKNOWN>N 0<> ;

\ Appends the display name of each Running Object Table entry whose name
\ reads as UTF-8, its bytes in the arena.
: RUNNING-NAMES ( ^ARENA:arena ^VEC:vector<str> -- )
   [: NAMES-IN ;] ARENA:WITH ;

\ The DISPID of the IDispatch's member the name names.
: DISPATCH-ID ( unknown str -- n ) [: DISPATCH-ID-IN ;] ARENA:WITH ;

\ Invoke of the IDispatch's member n with the DISPATCH- flags n and the
\ arguments in order, a put's value last; the result in a VARIANT of the
\ arena.
: DISPATCH-CALL ( ^ARENA:arena unknown n n ^VEC:vector<^value> -- ^value )
   {: a:^ u:unknown id:n flags:n args:^ :}
   a VARIANT {: result:^ :}
   u id flags args result [: CALL-IN ;] ARENA:WITH
   result ;

;package
