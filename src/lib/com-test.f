\ E2E of package COM against Windows' own servers: stdole2.tlb's ITypeLib, a
\ WIC imaging factory and bitmap, and a COM:OBJECT taking a single. A
\ windows-x86-64 program: build it and run its MAIN by hand; it needs COM, so
\ it runs in no suite. Fails on: a wrong argument or result through
\ DispCallFunc (integers, BSTR in and out, doubles in and out, a single in);
\ BSTR text in or out not WTF-8, an unpaired surrogate or a scalar
\ past U+FFFF included, or malformed text made a BSTR; a failed HRESULT not
\ E-COM, or FAILURE not its HRESULT; FAILURE answering an earlier call's
\ description, or none the failing call set; QUERY? answering true for an IID
\ the object does not answer; an owned interface released out of newest-first
\ order, twice or never; WITH-STA's apartment not left when its body throws;
\ VT-NAME misnaming a VARTYPE; GUID>TEXT not reading back TEXT>GUID's bytes
\ in upper case, or TEXT>GUID taking or writing non-registry text; RETAIN
\ adding no reference, or its arena not releasing it or releasing it past
\ RELEASE-IF's refusal; RELEASE-NOW not releasing at once, releasing twice,
\ or leaving its arena a reference to release; IDENTITY not a COM:OBJECT's
\ own pointer, differing between two pointers to one object, or changing the
\ count; NULL? answering false for NULL or true for a live interface; BSTR>?
\ answering some for a null BSTR, or other than some of its text for a
\ zero-length or non-empty one; a member called through NULL, or RETAIN of
\ it, not E-COM with E_POINTER and no description, or RELEASE-NOW of a null
\ cell not returning.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-object.f
require src/lib/adt/option.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/float32.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/task.f
require src/lib/test/assert.f
require src/lib/utf16.f

package COM-TEST
private

LIBRARY oleaut32.dll
FUNCTION: LOAD-TLB LoadTypeLibEx ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: CREATE-ERROR-INFO CreateErrorInfo ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-ERROR-INFO SetErrorInfo ( n n -- i32 ) ;FUNCTION
FUNCTION: SYS-ALLOC SysAllocStringLen ( n n -- n ) ;FUNCTION
FUNCTION: SYS-LEN SysStringLen ( n -- u32 ) ;FUNCTION
LIBRARY ole32.dll
FUNCTION: CO-INIT CoInitializeEx ( n n -- i32 ) ;FUNCTION
FUNCTION: CO-UNINIT CoUninitialize ( -- ) ;FUNCTION

2 constant REGKIND-NONE
2 constant CACHE-ON-LOAD           \ WICBitmapCacheOnLoad
2 constant COINIT-APARTMENT        \ COINIT_APARTMENTTHREADED
$8000FFFF constant E-UNEXPECTED
\ Vtable byte offsets.
8 constant ADDREF-SLOT
16 constant RELEASE-SLOT
24 constant TYPE-COUNT-SLOT        \ ITypeLib::GetTypeInfoCount
72 constant DOCUMENTATION-SLOT     \ ITypeLib::GetDocumentation
136 constant CREATE-BITMAP-SLOT    \ IWICImagingFactory::CreateBitmap
40 constant GET-RESOLUTION-SLOT    \ IWICBitmapSource::GetResolution
80 constant SET-RESOLUTION-SLOT    \ IWICBitmap::SetResolution
40 constant SET-DESCRIPTION-SLOT   \ ICreateErrorInfo::SetDescription
24 constant SINGLE-SLOT            \ the single-taking object's method

GUID: WIC-FACTORY {cacaf262-9370-4615-a13b-9f5539da4c0a}
GUID: IWIC-FACTORY {ec5ec8a9-c395-4314-9c77-54d7a935ff70}
GUID: BGRA32 {6fddc324-4e03-4bfe-b185-3d77768dc90f}
GUID: IUNKNOWN {00000000-0000-0000-c000-000000000046}
GUID: NOT-ANSWERED {0f1e2d3c-4b5a-6978-8796-a5b4c3d2e1f0}
GUID: IERRORINFO {1cf2b120-547d-101b-8e65-08002b2bd119}
GUID: UNREGISTERED {5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d}

CAST: UNKNOWN>N ( COM:unknown -- n )
CAST: BSTR>BYTES ( n -- ^u8 )

\ A test action's record: the object whose count it reads, the arena it
\ calls through and where it stores the count.
STRUCTURE probe DERIVE addr
   FIELD object COM:unknown
   FIELD arena ^ARENA:arena
   FIELD seen ^n
;STRUCTURE

CAST: >PROBE ( ^u8 -- ^probe )

: CELLS-IN ( ^ARENA:arena n -- ^n ) cells ARENA:ALLOC drop CELL-VIEW ;

\ The object's reference count: AddRef's answer less the one it added.
: REFS ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a u ADDREF-SLOT 0 COM:METHOD COM:DONE-N drop
   a u RELEASE-SLOT 0 COM:METHOD COM:DONE-N ;

: RECORD ( ^u8 -- )
   >PROBE {: p:^ :}
   p PROBE-ARENA @ p PROBE-OBJECT @ REFS p PROBE-SEEN @ ! ;

\ Registers an action in `in` that stores the object's count in `seen`.
: WATCH ( ^ARENA:arena ^ARENA:arena COM:unknown ^n -- )
   {: in:^ a:^ u:COM:unknown seen:^ :}
   in PROBE-BYTES [: RECORD ;] ARENA:ALLOC-DISPOSE drop >PROBE {: p:^ :}
   u p PROBE-OBJECT !
   a p PROBE-ARENA !
   seen p PROBE-SEEN ! ;

: TYPELIB ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   a COM:OUT-SLOT {: out:^ :}
   a s" stdole2.tlb" COM:>BSTR REGKIND-NONE out BYTE-VIEW LOAD-TLB
   s" LoadTypeLibEx loads stdole2.tlb by a >BSTR name" T-LABEL 0 T=
   out @ ;

: TEST-TYPELIB ( ^ARENA:arena -- )
   {: a:^ :}
   a TYPELIB {: lib:COM:unknown :}
   s" GetTypeInfoCount answers stdole2's types through DONE-N" T-LABEL
   a lib TYPE-COUNT-SLOT 0 COM:METHOD COM:DONE-N 0 > TTRUE
   a 4 CELLS-IN {: outs:^ :}
   a lib DOCUMENTATION-SLOT 5 COM:METHOD -1 COM:PASS
   outs FFI:>CELL COM:PASS  outs FFI:>CELL 1 cells + COM:PASS
   outs FFI:>CELL 2 cells + COM:PASS  outs FFI:>CELL 3 cells + COM:PASS
   COM:DONE
   s" GetDocumentation's name BSTR reads back" T-LABEL
   a outs @ COM:BSTR> s" stdole" T$=
   s" GetDocumentation's doc string BSTR reads back" T-LABEL
   a outs 1 cells + @ COM:BSTR> s" OLE Automation" T$=
   a outs 3 cells + @ COM:BSTR> drop ;

: BITMAP ( ^ARENA:arena COM:unknown -- COM:unknown )
   {: a:^ factory:COM:unknown :}
   a COM:OUT-SLOT {: out:^ :}
   a factory CREATE-BITMAP-SLOT 5 COM:METHOD 64 COM:PASS 32 COM:PASS
   BGRA32 FFI:>CELL COM:PASS CACHE-ON-LOAD COM:PASS out FFI:>CELL COM:PASS
   COM:DONE
   out @ ;

: TEST-DOUBLES ( ^ARENA:arena COM:unknown -- )
   {: a:^ bitmap:COM:unknown :}
   a bitmap SET-RESOLUTION-SLOT 2 COM:METHOD 72.5 COM:PASS-R 150.25 COM:PASS-R
   COM:DONE
   a 2 CELLS-IN {: outs:^ :}
   a bitmap GET-RESOLUTION-SLOT 2 COM:METHOD
   outs FFI:>CELL COM:PASS  outs FFI:>CELL 1 cells + COM:PASS  COM:DONE
   s" GetResolution reads back SetResolution's x" T-LABEL
   outs @ 72.5 IEEE754:F64>BITS T=
   s" GetResolution reads back SetResolution's y" T-LABEL
   outs 1 cells + @ 150.25 IEEE754:F64>BITS T= ;

create SINGLE-VTBL 4 cells allot

\ Win64 passes the VT_R4 in an xmm register whose low 32 bits hold the single.
: SINGLE-IMPL ( n r -- n )
   {: this:n x:r :}
   x IEEE754:F64>BITS this COM:OBJECT-DATA !
   0 ;

CALLBACK: ON-SINGLE ( n r -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK

' SINGLE-IMPL ON-SINGLE-BODY !

: TEST-SINGLE ( ^ARENA:arena -- )
   {: a:^ :}
   SINGLE-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   ON-SINGLE TASK:CALLER-CONTEXT FFI-CB:ENTRY SINGLE-VTBL 3 cells + !
   a SINGLE-VTBL BYTE-VIEW s" " STR:DATA 0 COM:OBJECT {: u:COM:unknown :}
   a u SINGLE-SLOT 1 COM:METHOD 2.5 COM:PASS-R4 COM:DONE
   s" PASS-R4 reaches a method as the single 2.5" T-LABEL
   u UNKNOWN>N COM:OBJECT-DATA @ F32:WIDEN IEEE754:F64>BITS
   2.5 IEEE754:F64>BITS T= ;

: TEST-FAILED ( ^ARENA:arena COM:unknown -- )
   {: a:^ bitmap:COM:unknown :}
   s" QUERY of an IID the bitmap does not answer throws E-COM" T-LABEL
   [: a bitmap NOT-ANSWERED COM:QUERY drop ;] COM:E-COM TTHROWSQ
   s" FAILURE answers E_NOINTERFACE" T-LABEL
   COM:FAILURE drop $80004002 T=
   s" QUERY? answers false for it" T-LABEL
   a bitmap NOT-ANSWERED COM:QUERY? TFALSE drop
   s" QUERY? answers true for an IID the object answers" T-LABEL
   a bitmap IUNKNOWN COM:QUERY? TTRUE drop ;

create PLAIN-VTBL 3 cells allot

\ A COM:OBJECT answering IUnknown alone; the arena holds its one reference.
: PLAIN ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   PLAIN-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   a PLAIN-VTBL BYTE-VIEW s" " STR:DATA 0 COM:OBJECT ;

\ Gives up one reference to u.
: LET-GO ( ^ARENA:arena COM:unknown -- )
   RELEASE-SLOT 0 COM:METHOD COM:DONE-N drop ;

\ A plain object with two more references held in `a`, so a test failing
\ by an extra release leaves it alive for the later cases.
: SHARED ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   a PLAIN {: u:COM:unknown :}
   a u COM:RETAIN drop
   a u COM:RETAIN drop
   u ;

: TEST-RETAIN ( ^ARENA:arena -- )
   {: a:^ :}
   a SHARED {: u:COM:unknown :}
   a u REFS {: base:n :}
   ARENA:NEW {: in:^ :}
   in u COM:RETAIN {: held:^ :}
   s" RETAIN adds a reference" T-LABEL
   a u REFS base 1+ T=
   s" RETAIN's cell holds the interface" T-LABEL
   held @ UNKNOWN>N u UNKNOWN>N T=
   in ARENA:RELEASE
   s" ending RETAIN's arena releases its reference" T-LABEL
   a u REFS base T= ;

: TEST-RELEASE-NOW ( ^ARENA:arena -- )
   {: a:^ :}
   a SHARED {: u:COM:unknown :}
   a u REFS {: base:n :}
   ARENA:NEW {: in:^ :}
   in u COM:RETAIN COM:RELEASE-NOW
   s" RELEASE-NOW releases the reference at once" T-LABEL
   a u REFS base T=
   in ARENA:RELEASE
   s" an arena ended after RELEASE-NOW releases nothing for it" T-LABEL
   a u REFS base T=
   ARENA:NEW {: twice:^ :}
   twice u COM:RETAIN {: held:^ :}
   held COM:RELEASE-NOW
   held COM:RELEASE-NOW
   s" RELEASE-NOW twice releases once" T-LABEL
   a u REFS base T=
   twice ARENA:RELEASE ;

: REFUSE ( ^n -- bool ) drop false ;

: TEST-RETAIN-GATE ( ^ARENA:arena -- )
   {: a:^ :}
   a SHARED {: u:COM:unknown :}
   a u REFS {: base:n :}
   ARENA:NEW {: g:^ :}
   g u COM:RETAIN drop
   g  a 1 CELLS-IN  ['] REFUSE COM:RELEASE-IF
   s" an arena ended through RELEASE-IF keeps a RETAIN its gate refuses" T-LABEL
   a u REFS base 1+ T=
   a u LET-GO ;

: TEST-IDENTITY ( ^ARENA:arena -- )
   {: a:^ :}
   a PLAIN {: u:COM:unknown :}
   a u REFS {: base:n :}
   s" IDENTITY of a COM:OBJECT is its own pointer, its IUnknown" T-LABEL
   u COM:IDENTITY u UNKNOWN>N T=
   s" IDENTITY leaves the count as it was" T-LABEL
   a u REFS base T=
   a COM:OUT-SLOT {: made:^ :}
   made BYTE-VIEW CREATE-ERROR-INFO
   s" CreateErrorInfo makes an error object" T-LABEL 0 T=
   a made @ IERRORINFO COM:QUERY {: info:COM:unknown :}
   s" the error object's IErrorInfo is another pointer than its ICreateErrorInfo" T-LABEL
   made @ UNKNOWN>N info UNKNOWN>N <> TTRUE
   s" IDENTITY of the error object's two interfaces agree" T-LABEL
   made @ COM:IDENTITY info COM:IDENTITY T= ;

\ The text through >BSTR, then BSTR> of a copy: the arena frees >BSTR's own.
: ROUND-TRIP ( ^ARENA:arena str -- str )
   {: a:^ s:str :}
   a s COM:>BSTR {: b:n :}
   a  b b SYS-LEN SYS-ALLOC  COM:BSTR> ;

: TEST-WTF8 ( ^ARENA:arena -- )
   {: a:^ :}
   s" U+D800's WTF-8 comes back through >BSTR and BSTR>" T-LABEL
   a s\" \xED\xA0\x80" ROUND-TRIP s\" \xED\xA0\x80" T$=
   a s\" \xED\xA0\x80" COM:>BSTR {: b:n :}
   s" >BSTR makes U+D800's WTF-8 one unit" T-LABEL
   b SYS-LEN 1 T=
   s" >BSTR makes U+D800's WTF-8 the unit $D800" T-LABEL
   b BSTR>BYTES LE:U16@ $D800 T=
   s" >BSTR of an overlong NUL throws E-UTF8" T-LABEL
   [: a s\" \xC0\x80" COM:>BSTR drop ;] UTF16:E-UTF8 TTHROWSQ
   s" e acute and U+1F600 come back through >BSTR and BSTR>" T-LABEL
   a s\" \xC3\xA9 \xF0\x9F\x98\x80" ROUND-TRIP s\" \xC3\xA9 \xF0\x9F\x98\x80" T$= ;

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

: TEST-NULL-BSTR ( ^ARENA:arena -- )
   {: a:^ :}
   s" BSTR>? of a null BSTR is none" T-LABEL
   a 0 COM:BSTR>? NONE?
   0 0 SYS-ALLOC {: e:n :}
   s" SysAllocStringLen(NULL, 0) answers a non-null BSTR" T-LABEL
   e 0<> TTRUE
   s" BSTR>? of a zero-length BSTR is some empty text" T-LABEL
   a e COM:BSTR>? s" " SOME$=
   a s" abc" COM:>BSTR {: b:n :}
   s" BSTR>? of abc is some abc" T-LABEL
   a  b b SYS-LEN SYS-ALLOC  COM:BSTR>? s" abc" SOME$= ;

\ A test GUID's text as given and as GUID>TEXT answers it.
: MIXED ( -- str ) s" {6fDDc324-4E03-4bfe-B185-3d77768dc90F}" ;
: UPPER ( -- str ) s" {6FDDC324-4E03-4BFE-B185-3D77768DC90F}" ;

: TEST-VT-NAME ( -- )
   s" VT-NAME names VT-I4" T-LABEL
   COM:VT-I4 COM:VT-NAME s" I4" T$=
   s" VT-NAME names VT-USERDEFINED" T-LABEL
   COM:VT-USERDEFINED COM:VT-NAME s" USERDEFINED" T$=
   s" VT-NAME of an unknown VARTYPE is empty" T-LABEL
   999 COM:VT-NAME s" " T$= ;

: TEST-GUID-TEXT ( ^ARENA:arena -- )
   {: a:^ :}
   a 16 ARENA:ALLOC drop {: g:^ :}
   s" TEXT>GUID takes mixed-case registry text" T-LABEL
   MIXED g COM:TEXT>GUID TTRUE
   s" GUID>TEXT reads it back in upper case" T-LABEL
   a g COM:GUID>TEXT UPPER T$=
   s" TEXT>GUID rejects 37 characters" T-LABEL
   s" {6fddc324-4e03-4bfe-b185-3d77768dc90}" g COM:TEXT>GUID TFALSE
   s" TEXT>GUID rejects a missing closing brace" T-LABEL
   s" {6fddc324-4e03-4bfe-b185-3d77768dc90f0" g COM:TEXT>GUID TFALSE
   s" TEXT>GUID rejects a non-hex digit" T-LABEL
   s" {6fddc324-4e03-4bfe-b185-3d77768dc9g0}" g COM:TEXT>GUID TFALSE
   s" a rejected text leaves the bytes untouched" T-LABEL
   a g COM:GUID>TEXT UPPER T$= ;

\ Two references owned by `in`, each followed by an action that reads the
\ factory's count: newest first, the second action sees both, the first one.
: OWN-TWO ( ^ARENA:arena COM:unknown ^n ^ARENA:arena -- )
   {: a:^ factory:COM:unknown seen:^ in:^ :}
   in factory IWIC-FACTORY COM:QUERY drop
   in a factory seen WATCH
   in factory IWIC-FACTORY COM:QUERY drop
   in a factory seen 1 cells + WATCH ;

: TEST-ORDER ( ^ARENA:arena COM:unknown -- )
   {: a:^ factory:COM:unknown :}
   a factory REFS {: base:n :}
   a 2 CELLS-IN {: seen:^ :}
   a factory seen [: OWN-TWO ;] ARENA:WITH
   s" the newest reference is released first" T-LABEL
   seen 1 cells + @ base 2 + T=
   s" the older reference is released next" T-LABEL
   seen @ base 1+ T=
   s" every owned reference is released once" T-LABEL
   a factory REFS base T= ;

: TEST-NULL ( COM:unknown -- )
   {: factory:COM:unknown :}
   s" NULL is null" T-LABEL
   COM:NULL COM:NULL? TTRUE
   s" a live interface is not null" T-LABEL
   factory COM:NULL? TFALSE ;

\ Leaves the thread an error object whose description no later call set.
: STALE ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:OUT-SLOT {: made:^ :}
   made BYTE-VIEW CREATE-ERROR-INFO
   s" CreateErrorInfo makes an error object" T-LABEL 0 T=
   a made @ SET-DESCRIPTION-SLOT 1 COM:METHOD
   a s" stale" COM:>BSTR COM:PASS COM:DONE
   0 a made @ IERRORINFO COM:QUERY UNKNOWN>N SET-ERROR-INFO
   s" SetErrorInfo sets the thread's error object" T-LABEL 0 T= ;

: TEST-STALE ( ^ARENA:arena -- )
   {: a:^ :}
   a STALE
   s" CREATE-INSTANCE for an IID the factory does not answer throws E-COM" T-LABEL
   [: a WIC-FACTORY NOT-ANSWERED COM:CREATE-INSTANCE drop ;] COM:E-COM TTHROWSQ
   s" FAILURE answers no description an earlier call set" T-LABEL
   COM:FAILURE nip STR:LEN 0 T=
   s" CREATE-INSTANCE of an unregistered class throws E-COM" T-LABEL
   [: a UNREGISTERED IUNKNOWN COM:CREATE-INSTANCE drop ;] COM:E-COM TTHROWSQ
   s" FAILURE answers the failing call's description" T-LABEL
   COM:FAILURE nip STR:LEN 0<> TTRUE ;

\ FAILURE after a call through NULL: E_POINTER, and no description although
\ STALE left the thread one.
: POINTER-FAILURE ( -- )
   COM:FAILURE {: hr:n text:str :}
   s" FAILURE answers E_POINTER" T-LABEL
   hr $80004003 T=
   s" FAILURE answers no description" T-LABEL
   text STR:LEN 0 T= ;

: TEST-NULL-CALL ( ^ARENA:arena -- )
   {: a:^ :}
   a STALE
   s" a member at slot 24 through NULL throws E-COM" T-LABEL
   [: a COM:NULL 24 0 COM:METHOD COM:DONE ;] COM:E-COM TTHROWSQ
   POINTER-FAILURE
   a STALE
   s" a member at slot 0 through NULL throws E-COM" T-LABEL
   [: a COM:NULL 0 0 COM:METHOD COM:DONE ;] COM:E-COM TTHROWSQ
   POINTER-FAILURE
   a STALE
   s" RETAIN of NULL throws E-COM" T-LABEL
   [: a COM:NULL COM:RETAIN drop ;] COM:E-COM TTHROWSQ
   POINTER-FAILURE
   a COM:OUT-SLOT COM:RELEASE-NOW
   s" RELEASE-NOW of a null cell returns" T-LABEL
   true TTRUE ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a TEST-TYPELIB
   a TEST-WTF8
   a TEST-NULL-BSTR
   TEST-VT-NAME
   a TEST-GUID-TEXT
   a WIC-FACTORY IWIC-FACTORY COM:CREATE-INSTANCE {: factory:COM:unknown :}
   a factory BITMAP {: bitmap:COM:unknown :}
   a bitmap TEST-DOUBLES
   a TEST-SINGLE
   a bitmap TEST-FAILED
   a factory TEST-ORDER
   factory TEST-NULL
   a TEST-NULL-CALL
   a TEST-STALE
   a TEST-RETAIN
   a TEST-RELEASE-NOW
   a TEST-RETAIN-GATE
   a TEST-IDENTITY ;

\ Run outside any apartment: CoInitializeEx answers S_OK (0) on a thread
\ outside one, S_FALSE (1) on one already in it.
: TEST-LEAVE ( -- )
   s" a throw out of WITH-STA's body passes out" T-LABEL
   [: [: drop E-DIV-ZERO throw ;] COM:WITH-STA ;] E-DIV-ZERO TTHROWSQ
   s" WITH-STA leaves the apartment when its body throws" T-LABEL
   0 COINIT-APARTMENT CO-INIT 0 T=
   CO-UNINIT ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   TEST-LEAVE
   T-REPORT ;
private
;package
