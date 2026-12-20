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
\ it, not E-COM with E_POINTER and no description; OWN of NULL into a full
\ arena not throwing E-LIMIT, or calling Release through NULL; OWN of a live
\ interface into a full arena keeping its reference; DONE-OF's DESCRIPTION
\ not some text when the object vouches for it through
\ ISupportErrorInfo, an empty one included, or not none when it answers
\ S_FALSE or a failed HRESULT (or FAILURE then not the member's HRESULT),
\ does not answer ISupportErrorInfo, set no error object or set one with no
\ description; DONE not taking the text from an object that does not vouch;
\ RAISE not throwing E-COM, or FAILURE or DESCRIPTION after it not its
\ HRESULT's low 32 bits and description (some text, an empty one included,
\ or none), on a task that already failed or one that never did, or not the
\ bytes when they were FAILURE's or DESCRIPTION's own, or still an earlier
\ failure's; a failed HRESULT writing to fd 2, or a caught E-COM, RAISE's
\ included, not stating `HRESULT 0x`, the eight hex digits and, for a
\ non-empty description, `: ` and its visible form, as a failed call does;
\ RESTATE not making its failure the latest without a throw.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-object.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/float32.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/task.f
require src/lib/test/assert.f
require src/lib/test/stderr.f
require src/lib/utf16.f
require src/lib/vector.f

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
32 constant RAISE-SLOT             \ the failing fake's method
$80004005 constant E-FAIL

\ FRESH-TASK, a task no COM call failed on, raises a failure; it leaves the
\ caught code, whether it stated the failure and what FAILURE and DESCRIPTION
\ then answered for the main task to check.
TASK:MIN-STACK TASK:TASK FRESH-TASK
TYPED-VARIABLE FRESH-CODE n
TYPED-VARIABLE FRESH-STATED? bool
TYPED-VARIABLE FRESH-HR n
TYPED-VARIABLE FRESH-TEXT? bool
TYPED-VARIABLE FRESH-SOME? bool

create CAPTURE-BUF PATH-CAP allot   \ the path fd 2 is captured to
TYPED-VARIABLE CAPTURE-U n

GUID: WIC-FACTORY {cacaf262-9370-4615-a13b-9f5539da4c0a}
GUID: IWIC-FACTORY {ec5ec8a9-c395-4314-9c77-54d7a935ff70}
GUID: BGRA32 {6fddc324-4e03-4bfe-b185-3d77768dc90f}
GUID: IUNKNOWN {00000000-0000-0000-c000-000000000046}
GUID: NOT-ANSWERED {0f1e2d3c-4b5a-6978-8796-a5b4c3d2e1f0}
GUID: IERRORINFO {1cf2b120-547d-101b-8e65-08002b2bd119}
GUID: UNREGISTERED {5a4b3c2d-1e0f-4a9b-8c7d-6e5f4a3b2c1d}
GUID: ISUPPORT-ERROR-INFO {df0b3d60-548f-101b-8e65-08002b2bd119}
GUID: FAKE-ITF {3c4d5e6f-7a8b-4c9d-8e0f-1a2b3c4d5e6f}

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

\ Takes one more reference to u, held by no arena.
: ADD-REF ( ^ARENA:arena COM:unknown -- )
   ADDREF-SLOT 0 COM:METHOD COM:DONE-N drop ;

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

\ An error object's IErrorInfo, its description the text, held by the arena.
: ERROR-OBJECT ( ^ARENA:arena str -- COM:unknown )
   {: a:^ text:str :}
   a COM:OUT-SLOT {: made:^ :}
   made BYTE-VIEW CREATE-ERROR-INFO
   s" CreateErrorInfo makes an error object" T-LABEL 0 T=
   a made @ SET-DESCRIPTION-SLOT 1 COM:METHOD
   a text COM:>BSTR COM:PASS COM:DONE
   a made @ IERRORINFO COM:QUERY ;

\ An error object no description was set on: GetDescription answers NULL.
: BARE-OBJECT ( ^ARENA:arena -- COM:unknown )
   {: a:^ :}
   a COM:OUT-SLOT {: made:^ :}
   made BYTE-VIEW CREATE-ERROR-INFO
   s" CreateErrorInfo makes an error object" T-LABEL 0 T=
   a made @ IERRORINFO COM:QUERY ;

\ Leaves the thread an error object whose description no later call set.
: STALE ( ^ARENA:arena -- )
   {: a:^ :}
   0 a s" stale" ERROR-OBJECT UNKNOWN>N SET-ERROR-INFO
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

\ A child of the arena with its one chunk full and its limit below what it
\ has mapped, so every request it gets throws E-LIMIT.
: FULL-ARENA ( ^ARENA:arena -- ^ARENA:arena )
   ARENA:NEW-IN {: c:^ :}
   c 1 ARENA:LIMIT!
   begin [: c 1 cells ARENA:ALLOC 2drop ;] catch dup 0= while drop repeat
   s" cells fill the limited arena until E-LIMIT" T-LABEL
   ARENA:E-LIMIT T=
   c ;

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
   a FULL-ARENA {: full:^ :}
   s" OWN of COM:NULL into a full arena throws E-LIMIT, releasing no null" T-LABEL
   [: full COM:NULL COM:OWN drop ;] ARENA:E-LIMIT TTHROWSQ ;

\ OWN given a reference a full arena cannot hold releases it before the throw.
: TEST-OWN-FULL ( ^ARENA:arena -- )
   {: a:^ :}
   a SHARED {: u:COM:unknown :}
   a u REFS {: base:n :}
   a u ADD-REF
   a FULL-ARENA {: full:^ :}
   s" OWN of a live interface into a full arena throws E-LIMIT" T-LABEL
   [: full u COM:OWN drop ;] ARENA:E-LIMIT TTHROWSQ
   s" OWN releases the live interface its full arena cannot hold" T-LABEL
   a u REFS base T= ;

\ Fakes: slot 3, InterfaceSupportsErrorInfo, answers S_OK (VOUCH), S_FALSE
\ (DECLINE) or E_NOTIMPL (REFUSE-ASK); slot 4 raises the object's data and E_FAIL.
create VOUCH-VTBL 5 cells allot
create DECLINE-VTBL 5 cells allot
create REFUSE-VTBL 5 cells allot

: VOUCH ( n ^u8 -- n ) 2drop 0 ;
: DECLINE ( n ^u8 -- n ) 2drop 1 ;
: REFUSE-ASK ( n ^u8 -- n ) 2drop $80004001 ;   \ E_NOTIMPL

: RAISE ( n -- n )
   COM:OBJECT-DATA @ {: info:n :}
   info 0<> if 0 info SET-ERROR-INFO drop then
   E-FAIL ;

CALLBACK: ON-VOUCH ( n ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK
CALLBACK: ON-DECLINE ( n ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK
CALLBACK: ON-REFUSE ( n ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK
CALLBACK: ON-RAISE ( n -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK

' VOUCH ON-VOUCH-BODY !
' DECLINE ON-DECLINE-BODY !
' REFUSE-ASK ON-REFUSE-BODY !
' RAISE ON-RAISE-BODY !

: BIND-FAKE ( ^u8 FFI-CB:callback -- )
   {: vtbl:^ slot3 :}
   vtbl COM:UNKNOWN-ENTRIES
   slot3 TASK:CALLER-CONTEXT FFI-CB:ENTRY vtbl 3 cells + CELL-VIEW !
   ON-RAISE TASK:CALLER-CONTEXT FFI-CB:ENTRY vtbl 4 cells + CELL-VIEW ! ;

\ A fake on the vtable, answering ISupportErrorInfo when `asks` is true, whose
\ slot 4 raises the error object `info`, NULL for none.
: FAKE ( ^ARENA:arena ^u8 bool COM:unknown -- COM:unknown )
   {: a:^ vtbl:^ asks:bool info:COM:unknown :}
   asks if 1 else 0 then {: k:n :}
   a vtbl ISUPPORT-ERROR-INFO k COM:OBJECT {: u:COM:unknown :}
   info UNKNOWN>N u UNKNOWN>N COM:OBJECT-DATA !
   u ;

\ DESCRIPTION after the fake's slot 4 fails through DONE-OF, naming FAKE-ITF.
: RAISED-OF ( ^ARENA:arena COM:unknown -- option<str> )
   {: a:^ u:COM:unknown :}
   [: a u RAISE-SLOT 0 COM:METHOD FAKE-ITF COM:DONE-OF ;] COM:E-COM TTHROWSQ
   COM:DESCRIPTION ;

\ DESCRIPTION after the fake's slot 4 fails through DONE.
: RAISED ( ^ARENA:arena COM:unknown -- option<str> )
   {: a:^ u:COM:unknown :}
   [: a u RAISE-SLOT 0 COM:METHOD COM:DONE ;] COM:E-COM TTHROWSQ
   COM:DESCRIPTION ;

: TEST-SUPPORT ( ^ARENA:arena -- )
   {: a:^ :}
   VOUCH-VTBL BYTE-VIEW ON-VOUCH BIND-FAKE
   DECLINE-VTBL BYTE-VIEW ON-DECLINE BIND-FAKE
   a s" vouched" ERROR-OBJECT {: info:COM:unknown :}
   a VOUCH-VTBL BYTE-VIEW true info FAKE {: vouch:COM:unknown :}
   a DECLINE-VTBL BYTE-VIEW true info FAKE {: decline:COM:unknown :}
   a VOUCH-VTBL BYTE-VIEW false info FAKE {: mute:COM:unknown :}
   s" DONE-OF through an object vouching S_OK: some description" T-LABEL
   a vouch RAISED-OF s" vouched" SOME$=
   s" FAILURE after it answers E_FAIL and the description" T-LABEL
   COM:FAILURE {: hr:n text:str :}
   hr E-FAIL T=  text s" vouched" T$=
   s" DONE-OF through an object answering S_FALSE: none" T-LABEL
   a decline RAISED-OF NONE?
   s" FAILURE after it answers no description" T-LABEL
   COM:FAILURE nip s" " T$=
   s" DONE-OF through an object not answering ISupportErrorInfo: none" T-LABEL
   a mute RAISED-OF NONE?
   s" DONE through the S_FALSE object takes the text" T-LABEL
   a decline RAISED s" vouched" SOME$=
   s" DONE through the object not answering ISupportErrorInfo takes the text" T-LABEL
   a mute RAISED s" vouched" SOME$=
   a VOUCH-VTBL BYTE-VIEW true a s" " ERROR-OBJECT FAKE {: empty:COM:unknown :}
   s" DONE-OF with a vouched empty description: some empty text" T-LABEL
   a empty RAISED-OF s" " SOME$=
   a VOUCH-VTBL BYTE-VIEW true COM:NULL FAKE {: unset:COM:unknown :}
   s" DONE-OF with no error object set: none" T-LABEL
   a unset RAISED-OF NONE?
   a VOUCH-VTBL BYTE-VIEW true a BARE-OBJECT FAKE {: bare:COM:unknown :}
   s" DONE-OF with a vouched error object of no description: none" T-LABEL
   a bare RAISED-OF NONE?
   REFUSE-VTBL BYTE-VIEW ON-REFUSE BIND-FAKE
   a REFUSE-VTBL BYTE-VIEW true info FAKE {: refuse:COM:unknown :}
   s" DONE-OF through an object whose InterfaceSupportsErrorInfo fails: none" T-LABEL
   a refuse RAISED-OF NONE?
   s" FAILURE after it answers the member's HRESULT, not the asking call's" T-LABEL
   COM:FAILURE drop E-FAIL T= ;

\ FAILURE answers the HRESULT and the text, and DESCRIPTION some of the text.
: SAID ( n str -- )
   {: want:n text:str :}
   COM:FAILURE {: hr:n got:str :}
   hr want T=  got text T$=
   COM:DESCRIPTION text SOME$= ;

\ The text copied into the arena, as a holder keeps a caught failure's.
: KEPT ( ^ARENA:arena str -- str )
   {: a:^ text:str :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   text v VEC:APPEND
   v VEC:BYTES ;

: RAISES ( n option<str> str -- )
   {: hr:n d:option<str> want:str :}
   [: hr d COM:RAISE ;] catch {: code:n :}
   code REASON:TEXT$ {: said:str :}
   code COM:E-COM T=  said want T$= ;

: TEST-RAISE ( ^ARENA:arena -- )
   {: a:^ :}
   s" CREATE-INSTANCE of an unregistered class throws E-COM" T-LABEL
   [: a UNREGISTERED IUNKNOWN COM:CREATE-INSTANCE drop ;] COM:E-COM TTHROWSQ
   a COM:E-COM REASON:TEXT$ KEPT {: stated:str :}
   s" CREATE-INSTANCE's E-COM states its failure" T-LABEL
   stated STR:LEN 0<> TTRUE
   COM:FAILURE {: hr:n text:str :}
   hr {: was:n :}
   a text KEPT {: kept:str :}
   s" a member through NULL throws E-COM" T-LABEL
   [: a COM:NULL 24 0 COM:METHOD COM:DONE ;] COM:E-COM TTHROWSQ
   s" RAISE of a kept failure states it as its call did" T-LABEL
   was kept OPTION:SOME stated RAISES
   s" RAISE after another E-COM makes the kept failure the latest" T-LABEL
   was kept SAID
   s" RAISE of some text states it" T-LABEL
   E-FAIL s" first" OPTION:SOME s" HRESULT 0x80004005: first" RAISES
   s" RAISE replaces the latest with its HRESULT and text" T-LABEL
   E-FAIL s" first" SAID
   s" RAISE states some text's visible form" T-LABEL
   E-FAIL S\" two\r\nlines" OPTION:SOME
   s" HRESULT 0x80004005: twoU+000DU+000Alines" RAISES
   s" RAISE keeps the text's own bytes" T-LABEL
   E-FAIL S\" two\r\nlines" SAID
   s" RAISE of none states only the HRESULT" T-LABEL
   E-UNEXPECTED OPTION:NONE s" HRESULT 0x8000FFFF" RAISES
   s" RAISE of none: FAILURE answers empty text, DESCRIPTION none" T-LABEL
   COM:FAILURE {: none-hr:n none-text:str :}
   none-hr E-UNEXPECTED T=  none-text s" " T$=
   COM:DESCRIPTION NONE?
   s" RAISE of some empty text states only the HRESULT" T-LABEL
   E-FAIL s" " OPTION:SOME s" HRESULT 0x80004005" RAISES
   s" RAISE of some empty text: DESCRIPTION some empty text" T-LABEL
   E-FAIL s" " SAID
   s" RAISE of other text states it" T-LABEL
   E-FAIL s" kept text" OPTION:SOME s" HRESULT 0x80004005: kept text" RAISES
   COM:FAILURE {: own-hr:n own:str :}
   s" RAISE of FAILURE's own bytes states them" T-LABEL
   own-hr own OPTION:SOME s" HRESULT 0x80004005: kept text" RAISES
   s" RAISE of FAILURE's own bytes answers them" T-LABEL
   E-FAIL s" kept text" SAID
   COM:FAILURE nip 5 4 STR:SLICE {: tail:str :}
   s" RAISE of the tail of FAILURE's own bytes states it" T-LABEL
   E-UNEXPECTED tail OPTION:SOME s" HRESULT 0x8000FFFF: text" RAISES
   s" RAISE of the tail of FAILURE's own bytes answers it" T-LABEL
   E-UNEXPECTED s" text" SAID
   s" RAISE of DESCRIPTION's own bytes states them" T-LABEL
   E-FAIL COM:DESCRIPTION s" HRESULT 0x80004005: text" RAISES
   s" RAISE of DESCRIPTION's own bytes answers them" T-LABEL
   E-FAIL s" text" SAID
   s" RAISE states the HRESULT's low 32 bits" T-LABEL
   $FFFFFFFF80004005 OPTION:NONE s" HRESULT 0x80004005" RAISES
   s" RAISE stores the HRESULT's low 32 bits" T-LABEL
   COM:FAILURE drop E-FAIL T=
   s" RAISE states an HRESULT without bit 31 in eight digits" T-LABEL
   1 OPTION:NONE s" HRESULT 0x00000001" RAISES
   s" RAISE stores an HRESULT without bit 31 as given" T-LABEL
   COM:FAILURE drop 1 T=
   E-FAIL s" set" OPTION:SOME COM:RESTATE
   s" RESTATE makes a failure the latest without a throw" T-LABEL
   E-FAIL s" set" SAID ;

: ON-FRESH ( -- )
   [: E-FAIL s" first" OPTION:SOME COM:RAISE ;] catch {: code:n :}
   code FRESH-CODE !
   code REASON:TEXT$ s" HRESULT 0x80004005: first" STR:=
   FRESH-STATED? !
   COM:FAILURE {: hr:n text:str :}
   hr FRESH-HR !
   text s" first" STR:= FRESH-TEXT? !
   COM:DESCRIPTION MATCH option
      none OF false ENDOF
      some OF s" first" STR:= ENDOF
   ;MATCH FRESH-SOME? !
   0 TASK:RETURN ;

: TEST-RAISE-TASK ( -- )
   0 FRESH-CODE !  false FRESH-STATED? !
   0 FRESH-HR !  false FRESH-TEXT? !  false FRESH-SOME? !
   ['] ON-FRESH FRESH-TASK TASK:ACTIVATE
   FRESH-TASK TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH {: rc:n :}
   s" the task that raises on a task that never failed ends with 0" T-LABEL
   rc 0 T=
   s" RAISE on a task that never failed throws E-COM" T-LABEL
   FRESH-CODE @ COM:E-COM T=
   s" RAISE on a task that never failed states its failure" T-LABEL
   FRESH-STATED? @ TTRUE
   s" RAISE on a task that never failed: FAILURE answers its HRESULT" T-LABEL
   FRESH-HR @ E-FAIL T=
   s" RAISE on a task that never failed: FAILURE answers its text" T-LABEL
   FRESH-TEXT? @ TTRUE
   s" RAISE on a task that never failed: DESCRIPTION answers some text" T-LABEL
   FRESH-SOME? @ TTRUE ;

\ A capture file in a private temp directory, removed at exit.
: CAPTURE-MAKE ( -- )
   s" com-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" CAPTURE-BUF FS:JOIN-PATH CAPTURE-U ! ;

: CAPTURE$ ( -- str ) CAPTURE-BUF CAPTURE-U @ >str ;

\ The fake's slot 4 failing through DONE-OF, caught: its code into `at` and
\ the text it stated appended to `seen`.
: STATED-RAISE ( ^ARENA:arena COM:unknown ^VEC:vector<u8> ^n -- )
   {: a:^ u:COM:unknown seen:^ at:^ :}
   [: a u RAISE-SLOT 0 COM:METHOD FAKE-ITF COM:DONE-OF ;] catch {: code:n :}
   code REASON:TEXT$ seen VEC:APPEND
   code at ! ;

\ STATED-RAISE for a member called through NULL.
: STATED-NULL ( ^ARENA:arena ^VEC:vector<u8> ^n -- )
   {: a:^ seen:^ at:^ :}
   [: a COM:NULL 24 0 COM:METHOD COM:DONE ;] catch {: code:n :}
   code REASON:TEXT$ seen VEC:APPEND
   code at ! ;

\ A capture returned 0 having written nothing to fd 2, its caught code E-COM
\ and its stated text the wanted one.
: STATED= ( n str ^n ^VEC:vector<u8> str -- )
   {: rc:n err:str at:^ seen:^ want:str :}
   s" the capture of a caught failure returns" T-LABEL
   rc 0 T=
   s" a failed call writes nothing to fd 2" T-LABEL
   err s" " T$=
   s" the caught code is E-COM" T-LABEL
   at @ COM:E-COM T=
   s" E-COM states the HRESULT and the description's visible form" T-LABEL
   seen VEC:BYTES want T$= ;

: NEW-TEXT ( ^ARENA:arena -- ^VEC:vector<u8> )
   ARENA:ALLOCATOR 0 [type] u8 VEC:NEW ;

: TEST-STATED ( ^ARENA:arena -- )
   {: a:^ :}
   CAPTURE-MAKE
   VOUCH-VTBL BYTE-VIEW ON-VOUCH BIND-FAKE
   a VOUCH-VTBL BYTE-VIEW true a s" vouched" ERROR-OBJECT FAKE {: vouch:COM:unknown :}
   a VOUCH-VTBL BYTE-VIEW true a S\" two\r\nlines" ERROR-OBJECT FAKE
   {: lines:COM:unknown :}
   a 1 CELLS-IN {: at:^ :}
   a NEW-TEXT {: one:^ :}
   [: a vouch one at STATED-RAISE ;] CAPTURE$ a STDERR:CAPTURING
   at one s" HRESULT 0x80004005: vouched" STATED=
   a NEW-TEXT {: two:^ :}
   [: a lines two at STATED-RAISE ;] CAPTURE$ a STDERR:CAPTURING
   at two s" HRESULT 0x80004005: twoU+000DU+000Alines" STATED=
   a NEW-TEXT {: bare:^ :}
   [: a bare at STATED-NULL ;] CAPTURE$ a STDERR:CAPTURING
   at bare s" HRESULT 0x80004003" STATED= ;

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
   a TEST-OWN-FULL
   a TEST-STALE
   a TEST-SUPPORT
   a TEST-RAISE
   a TEST-STATED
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
   TEST-RAISE-TASK
   T-REPORT ;
private
;package
