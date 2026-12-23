\ E2E of tools/com-bind.f and its bindings: test/fixtures/com-bind-scripting.f,
\ written from scrrun.dll and com-bind-scripting.members beside it, called on
\ a Scripting.FileSystemObject, then the tool spawned on manifests under
\ TMPDIR naming members of scrrun.dll, ieframe.dll and a type library made
\ there, IWebBrowser2.ClientToWindow's word called on a WebBrowser control
\ and IProbeStep's Next and Bump, IProbeCell's Text, IProbeRecords'
\ Records and Update and IProbeBody's, IProbeFace's and IProbeSurface's words
\ on com-object.f objects, Text's, Records' and Update's under
\ tools/com-bind-spy.f's count and IProbeFace's and IProbeSurface's through
\ oleaut32's DispInvoke. Windows only:
\ run it with the Windows hb's --load from the tree's root with TMPDIR set;
\ it needs COM, so it runs in no suite. Fails on: a vtable slot read
\ from the wrong interface of the chain; a BSTR, bool or integer argument or
\ answer staged or read wrong; an [in, out] integer not taken and answered
\ through its cell; an [in, out] long or double answered as taken, not as
\ the member wrote it; an [in] long* not taken as the caller's bytes, which
\ the member writes, or the [retval] beside it not answered; an interface
\ answered as another; a property put not reaching its slot; a cast through
\ QUERY with a wrong IID; an upcast to COM:unknown not
\ public or not the object's; an interface's typed null not written or not
\ null; the fixture not what the tool writes below its header; a --cast word
\ not called in place of QUERY with the interface's name by each cast, or its
\ file not required; the header not
\ each fact once, exactly: the tool, the library's name, its path as given,
\ LIBID, version and SHA-256, the manifest, the command line with an argument
\ holding a space quoted, and the generated line; a bare --typelib file name
\ searched for, not made full against the working directory; a written file
\ that does not load, as when a type and a constant share a name or an enum
\ member named And shadows the `and` a body calls; a coclass line's CLSID not
\ its coclass's GUID, named stripped or not written after the IIDs; a manifest
\ line with no dot naming an interface or no type, a line ending in a dot, a
\ coclass's member, a library COM cannot open, a member with an unmapped type,
\ an enum of another library, two words Habu reads as one, a record field
\ of a name STRUCTURE reserves, in any case,
\ a name --strip leaves that Habu cannot declare, an enum member's constant
\ no definition can take or an argument holding a carriage return or line
\ feed or a --cast file or --package holding a blank or a vertical tab, which
\ Habu's reader also ends a token on, not rejected before the file is
\ written; a
\ missing library file not named as missing; a cast of a null COM:unknown
\ calling QUERY or the --cast word, or not answering the typed null; a
\ member called through the null a cast answers not throwing E-COM with
\ E_POINTER; a member failing E_FAIL taking the error object's description
\ though the object does not answer ISupportErrorInfo, or not taking it
\ though the object vouches for the manifest interface's IID; --bstr-option
\ not answering an [out] BSTR as option<str>, or answering a BSTR
\ in-parameter as other than str; the output without it changed; an
\ [in, out] BSTR not taken as str, passed as a cell holding a new BSTR of
\ the text and answered as the text the member left there, some, or none
\ for a null BSTR, or not throwing E-COM when the member fails; a BSTR the
\ member left in that cell, replacing the one it was given, not freed once
\ the caller's arena is released, whether or not the member failed; an
\ [out] array of records not answered none for a null array, or not as a
\ vector of the records' structures holding each field as the native record
\ held it, an integer of each width, enum, bool, R4, R8, DATE, BSTR, VARIANT,
\ interface of a manifest interface or none and nested record each, a null
\ BSTR none and a null interface null; an [in, out] record not taken from
\ the caller's structure and copied back into it after a successful call,
\ or copied back after a failed one; a BSTR, reference or VARIANT a record
\ copy took not given back once its arena is released; a record's BSTR
\ field not str without --bstr-option; an [in] array of records not taken
\ as a nullable vector and passed as the array its slot holds, or an
\ [in, out] one not passed as its slot and answered as an [out] one is, or
\ their file not holding the library's LIBID and the record's GUID, not
\ requiring com-typelib.f or not loading, or holding a `-CLEAR!` of a
\ record the array holds; an array going in of a record with no GUID not
\ rejected naming the member and the record; a member whose manifest line
\ states its answer not answering the interface's type, a vector of it for a
\ VARIANT, its null for a null pointer or VT_EMPTY and an empty vector for
\ VT_EMPTY, asking QueryInterface for it, or not throwing E-VARIANT for a
\ VARIANT of no array or an object of VT_UNKNOWN; a member of a stated
\ interface not called by its number, an [in, out] number of it not taken and
\ answered, an object, null or not, a bool or a real it answers together lost
\ or out of order, its null not throwing E_POINTER or its failure's HRESULT
\ lost; an object of a stated interface passed to a vtable word, held by a
\ record going in, or answered by number of an interface called through its
\ vtable, not cast; a put by number not written as a put, or an enum member
\ named Drop shadowing a word its body calls; a line stating an answer whose
\ twin the library lacks or types otherwise, or that the library types
\ itself, an interface not deriving from IDispatch, two lines alike up to
\ the blank, a line with two blanks, or a member of a stated interface that
\ takes a pointer to raw numbers, a record or an array of records, answers
\ an [out] array of VARIANTs or is a putref, not rejected.
\ COM's record words, on the probe library's ProbeRecord, fail it on: a
\ record's BSTR, VARIANT, interface or nested record changed by >RECORDS
\ then RECORDS>; a null array not answered none; an array of another
\ element type, a lower bound but 0 or another element size not throwing
\ E-VARIANT; an interface a record's VARIANT and interface field hold not
\ counted while held, or its reference count not back at its start once
\ the arena of its record copies is released; the task allocator's live
\ blocks, counted by an IMallocSpy with the BSTR cache off, not back at
\ their start once a record array, its copies or a field's BSTR are
\ released; FIELD>STR? not answering none for a null BSTR and some for an
\ empty one; FREE-STR-FIELD not freeing one BSTR and zeroing the field;
\ RELEASE-UNKNOWN-FIELD releasing an interface RELEASE-IF's gate refuses;
\ REGISTERED-RECORD-INFO of an unregistered LIBID not failing with
\ TYPE_E_LIBNOTREGISTERED; REGISTERED-RECORD-INFO not finding a registered
\ record at its version or, at a version not registered, at the highest.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-typelib.f
require src/lib/com-variant.f
require src/lib/adt/nullable.f
require src/lib/arena.f
require src/lib/crypto/sha256.f
require src/lib/engine-candidate.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/le.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/test/assert.f
require test/fixtures/com-bind-scripting.f
require tools/com-bind-spy.f
require src/lib/time.f

package COM-BIND-TEST
private

using SCRIPTING

GUID: FSO-CLSID {0D43FE01-F093-11CF-8940-00A0C9054228}
GUID: UNKNOWN-IID {00000000-0000-0000-C000-000000000046}

: FSO ( ^ARENA:arena -- COM:unknown )
   FSO-CLSID UNKNOWN-IID COM:CREATE-INSTANCE ;

: WINDOWS ( -- str ) s" C:\Windows" ;

: TEST-PATHS ( ^ARENA:arena file-system3 -- )
   {: a:^ fs:file-system3 :}
   s" BuildPath of a and b answers a\b" T-LABEL
   a fs s" a" s" b" FILE-SYSTEM3-BUILD-PATH s" a\b" T$=
   s" FolderExists of C:\Windows answers true" T-LABEL
   a fs WINDOWS FILE-SYSTEM3-FOLDER-EXISTS TTRUE
   s" FolderExists of a missing folder answers false" T-LABEL
   a fs s" C:\Windows\com-bind-missing" FILE-SYSTEM3-FOLDER-EXISTS TFALSE
   s" GetTempName answers a name ending .tmp" T-LABEL
   a fs FILE-SYSTEM3-GET-TEMP-NAME s" .tmp" STR:ENDS-WITH? TTRUE ;

: TEST-FOLDER ( ^ARENA:arena file-system3 -- )
   {: a:^ fs:file-system3 :}
   a fs WINDOWS FILE-SYSTEM3-GET-FOLDER {: f:folder :}
   s" GetFolder of C:\Windows answers a folder named Windows" T-LABEL
   a f FOLDER-GET-NAME s" Windows" T$= ;

\ A folder made under TMPDIR, renamed through the Name put.
: TEST-RENAME ( ^ARENA:arena file-system3 -- )
   {: a:^ fs:file-system3 :}
   s" TMPDIR" GETENV drop {: tmp:str :}
   a fs FILE-SYSTEM3-GET-TEMP-NAME {: old:str :}
   a fs FILE-SYSTEM3-GET-TEMP-NAME {: new:str :}
   a fs tmp old FILE-SYSTEM3-BUILD-PATH {: from:str :}
   a fs tmp new FILE-SYSTEM3-BUILD-PATH {: to:str :}
   from FS:MAKE-DIR
   a a fs from FILE-SYSTEM3-GET-FOLDER new FOLDER-SET-NAME
   s" Name put renames the folder" T-LABEL
   a fs to FILE-SYSTEM3-FOLDER-EXISTS
   a fs from FILE-SYSTEM3-FOLDER-EXISTS 0= and TTRUE
   to FS:REMOVE-DIR ;

: TEST-CASTS ( ^ARENA:arena COM:unknown file-system3 -- )
   {: a:^ u:COM:unknown fs:file-system3 :}
   s" FILE-SYSTEM3>UNKNOWN answers the FileSystemObject" T-LABEL
   fs FILE-SYSTEM3>UNKNOWN COM:IDENTITY u COM:IDENTITY T=
   s" NULL-FOLDER is the null pointer" T-LABEL
   NULL-FOLDER FOLDER>UNKNOWN COM:NULL? TTRUE
   s" >FOLDER of a FileSystemObject throws E-COM" T-LABEL
   [: a u >FOLDER drop ;] COM:E-COM TTHROWSQ
   s" >FILE-COLLECTION of a FileSystemObject throws E-COM" T-LABEL
   [: a u >FILE-COLLECTION drop ;] COM:E-COM TTHROWSQ
   s" >DRIVE-COLLECTION of a FileSystemObject throws E-COM" T-LABEL
   [: a u >DRIVE-COLLECTION drop ;] COM:E-COM TTHROWSQ ;

\ A cast of COM:NULL answers the typed null and calls nothing; a member
\ called through it throws E-COM with E_POINTER.
: TEST-NULL-CAST ( ^ARENA:arena -- )
   {: a:^ :}
   s" >FOLDER of COM:NULL is NULL-FOLDER" T-LABEL
   [: a COM:NULL >FOLDER FOLDER>UNKNOWN COM:NULL? TTRUE ;] catch
   s" >FOLDER of COM:NULL throws nothing" T-LABEL 0 T=
   s" a member through what >FOLDER answers for COM:NULL throws E-COM" T-LABEL
   [: a a COM:NULL >FOLDER FOLDER-GET-NAME drop ;] COM:E-COM TTHROWSQ
   s" FAILURE after it answers E_POINTER" T-LABEL
   COM:FAILURE drop $80004003 T= ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   a FSO {: u:COM:unknown :}
   a u >FILE-SYSTEM3 {: fs:file-system3 :}
   a fs TEST-PATHS
   a fs TEST-FOLDER
   a fs TEST-RENAME
   a u fs TEST-CASTS
   a TEST-NULL-CAST ;

;using

: SCRRUN ( -- str ) s" C:\Windows\System32\scrrun.dll" ;

\ scrrun.dll's path with /, which GetFullPathNameW makes \: the header shows
\ the path as given.
: SCRRUN-GIVEN ( -- str ) s" C:/Windows/System32/scrrun.dll" ;

: IEFRAME ( -- str ) s" C:\Windows\System32\ieframe.dll" ;

\ The path of the name under TMPDIR, in the arena.
: TMP-PATH ( ^ARENA:arena str -- str )
   {: a:^ name:str :}
   a PATH-CAP ARENA:ALLOC drop {: buf:^ :}
   s" TMPDIR" GETENV drop name buf FS:JOIN-PATH {: n:n :}
   buf n >str ;

\ The tool's command line from the tree's root on the manifest, the library,
\ the package and the strip prefix, writing OUT.
: PACKAGE-ARGS ( CMD:command str str str str str -- CMD:command )
   {: lib:str manifest:str package:str strip:str out:str :}
   CMD:RESET
   s" --load" CMD:ARG+ s" tools/com-bind.f" CMD:ARG+ s" --" CMD:ARG+
   s" --typelib" CMD:ARG+ lib CMD:ARG+
   s" --manifest" CMD:ARG+ manifest CMD:ARG+
   s" --package" CMD:ARG+ package CMD:ARG+
   s" --strip" CMD:ARG+ strip CMD:ARG+
   s" -o" CMD:ARG+ out CMD:ARG+ ;

\ PACKAGE-ARGS for package SCRIPTING.
: BIND-ARGS ( CMD:command str str str str -- CMD:command )
   {: lib:str manifest:str strip:str out:str :}
   lib manifest s" SCRIPTING" strip out PACKAGE-ARGS ;

\ Runs the command line; answers its exit code.
: BIND-END ( CMD:command -- CMD:command n )
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ Runs the tool on the manifest, the library and the strip prefix, writing
\ OUT; answers its exit code.
: BIND-RUN ( CMD:command str str str str -- CMD:command n ) BIND-ARGS BIND-END ;

\ BIND-RUN with --cast naming the word and the file defining it.
: CAST-RUN ( CMD:command str str str str str str -- CMD:command n )
   {: lib:str manifest:str strip:str out:str word:str file:str :}
   lib manifest strip out BIND-ARGS
   s" --cast" CMD:ARG+ word CMD:ARG+ file CMD:ARG+
   BIND-END ;

\ BIND-RUN with --bstr-option.
: OPTION-RUN ( CMD:command str str str str -- CMD:command n )
   BIND-ARGS s" --bstr-option" CMD:ARG+ BIND-END ;

\ Loads the file in a fresh hb from the tree's root; answers its exit code.
: LOAD-RUN ( CMD:command str -- CMD:command n )
   {: path:str :}
   CMD:RESET
   s" --load" CMD:ARG+ path CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ The file's bytes, in the arena.
: FILE$ ( ^ARENA:arena str -- str )
   {: a:^ path:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   path v FS:READ-FILE+ drop
   v VEC:BYTES ;

LIBRARY oleaut32.dll
FUNCTION: NEW-TYPELIB CreateTypeLib2 ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: NEW-VECTOR-EX SafeArrayCreateVectorEx ( n n n n -- n ) ;FUNCTION

CAST: UNKNOWN>N ( COM:unknown -- n )

GUID: PROBE-LIBID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F40}
GUID: PROBE-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F41}
GUID: STEP-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F42}
GUID: PROBE-CLSID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F43}
GUID: RECORDS-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F44}
GUID: SURFACE-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F45}
GUID: FACE-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F46}
GUID: BODY-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F47}
GUID: INNER-GUID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F50}
GUID: RECORD-GUID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F51}
GUID: SIZED-GUID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F52}
GUID: TAGGED-GUID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F53}
GUID: HOLDER-GUID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F54}
GUID: PART-GUID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F55}
GUID: TYPE-INFO-IID {00020401-0000-0000-C000-000000000046}
GUID: MSCORLIB {BED7F4EA-1A96-11D2-8F08-00A0C9A6186D}

3 constant SYS-WIN64
\ FUNCDESC, VARDESC and ELEMDESC numbers COM does not publish.
1 constant FUNC-PURE-VIRTUAL
1 constant INVOKE-FUNC
4 constant INVOKE-PUT
8 constant INVOKE-PUTREF
4 constant CC-STDCALL
2 constant VAR-CONST
1 constant FLAG-IN
2 constant FLAG-OUT
8 constant FLAG-RETVAL
\ ICreateTypeLib's vtable byte offsets.
24 constant NEW-INFO-SLOT
32 constant LIB-NAME-SLOT
48 constant LIB-GUID-SLOT
96 constant SAVE-SLOT
\ ICreateTypeInfo's.
24 constant GUID-SLOT
64 constant ADD-REF-SLOT
\ IUnknown's.
8 constant UNKNOWN-ADDREF-SLOT
16 constant UNKNOWN-RELEASE-SLOT
72 constant ADD-FUNC-SLOT
80 constant ADD-IMPL-SLOT
112 constant ADD-VAR-SLOT
120 constant FUNC-NAMES-SLOT
128 constant VAR-NAME-SLOT
200 constant LAY-OUT-SLOT

: PROBE-PATH ( ^ARENA:arena -- str ) s" com-bind-probe.tlb" TMP-PATH ;

\ n zeroed bytes, n a whole number of cells.
: ZEROS ( ^ARENA:arena n -- ^u8 )
   {: a:^ n:n :}
   a n ARENA:ALLOC drop {: p:^ :}
   n 0 ?do 0 p i + CELL-VIEW ! 1 cells +loop
   p ;

\ A new ICreateTypeInfo of the library for a type of the name and TYPEKIND.
: NEW-INFO ( ^ARENA:arena COM:unknown str n -- COM:unknown )
   {: a:^ lib:COM:unknown name:str kind:n :}
   a COM:OUT-SLOT {: out:^ :}
   a lib NEW-INFO-SLOT 3 COM:METHOD a name COM:>BSTR COM:PASS
   kind COM:PASS out FFI:>CELL COM:PASS COM:DONE
   out @ ;

: LAY-OUT ( ^ARENA:arena COM:unknown -- )
   LAY-OUT-SLOT 0 COM:METHOD COM:DONE ;

\ The HREFTYPE by which the new type refers to the type `ti`.
: REF ( ^ARENA:arena COM:unknown COM:unknown -- n )
   {: a:^ info:COM:unknown ti:COM:unknown :}
   a 8 ZEROS {: out:^ :}
   a info ADD-REF-SLOT 2 COM:METHOD ti UNKNOWN>N COM:PASS
   out FFI:>CELL COM:PASS COM:DONE
   out LE:U32@ ;

\ The ITypeInfo of the type of the name in the library at the path.
: LIB-TYPE ( ^ARENA:arena str str -- COM:unknown )
   {: a:^ path:str name:str :}
   a a path COM:LOAD-TYPELIB name COM:FIND-TYPE drop ;

\ The ELEMDESC at p: its TYPEDESC's union cell and VARTYPE, then its
\ PARAMFLAGs.
: ELEM! ( n n n ^u8 -- )
   {: u:n vt:n flags:n p:^ :}
   u p CELL-VIEW !
   vt p 8 + LE:U16!
   flags p 24 + LE:U16! ;

\ The new type's i-th function of the INVOKEKIND, pure virtual and answering
\ an HRESULT, with n parameters whose ELEMDESCs are at ps, then its and their
\ names; a put's or putref's value has no name.
: ADD-KIND ( ^ARENA:arena COM:unknown n ^u8 n ^u8 n -- )
   {: a:^ info:COM:unknown i:n ps:^ n:n names:^ invoke:n :}
   a 88 ZEROS {: f:^ :}
   i 1+ f LE:U32!
   ps FFI:>CELL f 16 + CELL-VIEW !
   FUNC-PURE-VIRTUAL f 24 + LE:U32!
   invoke f 28 + LE:U32!
   CC-STDCALL f 32 + LE:U32!
   n f 36 + LE:U16!
   COM:VT-HRESULT f 56 + LE:U16!
   a info ADD-FUNC-SLOT 2 COM:METHOD i COM:PASS f FFI:>CELL COM:PASS COM:DONE
   a info FUNC-NAMES-SLOT 3 COM:METHOD i COM:PASS names FFI:>CELL COM:PASS
   invoke INVOKE-FUNC = if n 1+ else n then COM:PASS COM:DONE ;

\ ADD-KIND of a method.
: ADD-FUNC ( ^ARENA:arena COM:unknown n ^u8 n ^u8 -- ) INVOKE-FUNC ADD-KIND ;

\ The names' BSTRs, in order.
: NAMES ( ^ARENA:arena str str str -- ^u8 )
   {: a:^ x:str y:str z:str :}
   a 24 ZEROS {: p:^ :}
   a x COM:>BSTR p CELL-VIEW !
   a y COM:>BSTR p 8 + CELL-VIEW !
   a z COM:>BSTR p 16 + CELL-VIEW !
   p ;

\ enum `name` { `member` = 1 }.
: PROBE-ENUM ( ^ARENA:arena COM:unknown str str -- COM:unknown )
   {: a:^ lib:COM:unknown name:str member:str :}
   a lib name COM:TKIND-ENUM NEW-INFO {: info:COM:unknown :}
   a 24 ZEROS {: v:^ :}
   COM:VT-I4 v LE:U16!  1 v 8 + LE:U32!
   a 64 ZEROS {: d:^ :}
   v FFI:>CELL d 16 + CELL-VIEW !
   COM:VT-I4 d 32 + LE:U16!
   VAR-CONST d 60 + LE:U32!
   a info ADD-VAR-SLOT 2 COM:METHOD 0 COM:PASS d FFI:>CELL COM:PASS COM:DONE
   a info VAR-NAME-SLOT 2 COM:METHOD 0 COM:PASS a member COM:>BSTR COM:PASS
   COM:DONE
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ HRESULT Get([in] ProbeMode mode, [out, retval] short* value).
: PROBE-GET ( ^ARENA:arena COM:unknown n -- )
   {: a:^ info:COM:unknown mode:n :}
   a 16 ZEROS {: short:^ :}
   COM:VT-I2 short 8 + LE:U16!
   a 64 ZEROS {: ps:^ :}
   mode COM:VT-USERDEFINED FLAG-IN ps ELEM!
   short FFI:>CELL COM:VT-PTR FLAG-OUT FLAG-RETVAL or ps 32 + ELEM!
   a info 0 ps 2 a s" Get" s" mode" s" value" NAMES ADD-FUNC ;

\ HRESULT `name`([in] value) as the i-th function, value of the type `ref`
\ refers to.
: PROBE-TAKES ( ^ARENA:arena COM:unknown n str n -- )
   {: a:^ info:COM:unknown i:n name:str ref:n :}
   a 32 ZEROS {: ps:^ :}
   ref COM:VT-USERDEFINED FLAG-IN ps ELEM!
   a info i ps 1 a name s" value" s" " NAMES ADD-FUNC ;

\ HRESULT Text([in, out] BSTR* value) as the i-th function.
: PROBE-TEXT ( ^ARENA:arena COM:unknown n -- )
   {: a:^ info:COM:unknown i:n :}
   a 16 ZEROS {: bstr:^ :}
   COM:VT-BSTR bstr 8 + LE:U16!
   a 32 ZEROS {: ps:^ :}
   bstr FFI:>CELL COM:VT-PTR FLAG-IN FLAG-OUT or ps ELEM!
   a info i ps 1 a s" Text" s" value" s" " NAMES ADD-FUNC ;

\ The HREFTYPE by which `info` refers to a new enum of the library, of
\ the one member.
: ENUM-REF ( ^ARENA:arena COM:unknown COM:unknown str str -- n )
   {: a:^ info:COM:unknown lib:COM:unknown name:str member:str :}
   a info  a lib name member PROBE-ENUM  REF ;

\ A new interface of the library of the name and IID, deriving from stdole2's
\ interface of the name `root`.
: NEW-DERIVED ( ^ARENA:arena COM:unknown str ^u8 str -- COM:unknown )
   {: a:^ lib:COM:unknown name:str iid:^ root:str :}
   a lib name COM:TKIND-INTERFACE NEW-INFO {: info:COM:unknown :}
   a info GUID-SLOT 1 COM:METHOD iid FFI:>CELL COM:PASS COM:DONE
   a info a s" C:\Windows\System32\stdole2.tlb" root LIB-TYPE REF {: base:n :}
   a info ADD-IMPL-SLOT 2 COM:METHOD 0 COM:PASS base COM:PASS COM:DONE
   info ;

\ NEW-DERIVED from IUnknown.
: NEW-IFACE ( ^ARENA:arena COM:unknown str ^u8 -- COM:unknown ) s" IUnknown" NEW-DERIVED ;

\ interface IProbeCell : IUnknown. Get takes ProbeMode, whose And is
\ written before the helpers' `and`; Compare scrrun's CompareMethod; Loop
\ and Digit enums whose members Do and _1 no constant name can take; Text
\ an [in, out] BSTR. Answers its ITypeInfo.
: PROBE-IFACE ( ^ARENA:arena COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown :}
   a lib s" IProbeCell" PROBE-IID NEW-IFACE {: info:COM:unknown :}
   a info  a info lib s" ProbeMode" s" And" ENUM-REF  PROBE-GET
   a info 1 s" Compare"  a info a SCRRUN s" CompareMethod" LIB-TYPE REF
   PROBE-TAKES
   a info 2 s" Loop"  a info lib s" ProbeLoop" s" Do" ENUM-REF  PROBE-TAKES
   a info 3 s" Digit"  a info lib s" ProbeDigit" s" _1" ENUM-REF  PROBE-TAKES
   a info 4 PROBE-TEXT
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ A TYPEDESC of the VARTYPE, which a VT_PTR's points to.
: POINTEE ( ^ARENA:arena n -- ^u8 )
   {: a:^ vt:n :}
   a 16 ZEROS {: d:^ :}
   vt d 8 + LE:U16!
   d ;

\ HRESULT Bump([in] long* count, [out, retval] long* total) as the second
\ function.
: STEP-BUMP ( ^ARENA:arena COM:unknown -- )
   {: a:^ info:COM:unknown :}
   a 64 ZEROS {: ps:^ :}
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR FLAG-IN ps ELEM!
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR
   FLAG-OUT FLAG-RETVAL or ps 32 + ELEM!
   a info 1 ps 2 a s" Bump" s" count" s" total" NAMES ADD-FUNC ;

\ interface IProbeStep : IUnknown {
\ HRESULT Next([in, out] long* count, [in, out] double* size); Bump }.
: STEP-IFACE ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   a lib s" IProbeStep" STEP-IID NEW-IFACE {: info:COM:unknown :}
   FLAG-IN FLAG-OUT or {: io:n :}
   a 64 ZEROS {: ps:^ :}
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR io ps ELEM!
   a COM:VT-R8 POINTEE FFI:>CELL COM:VT-PTR io ps 32 + ELEM!
   a info 0 ps 2 a s" Next" s" count" s" size" NAMES ADD-FUNC
   a info STEP-BUMP
   a info LAY-OUT ;

\ coclass ProbeCell, of the GUID PROBE-CLSID and implementing no interface:
\ the tool uses only its name, kind and GUID.
: PROBE-COCLASS ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   a lib s" ProbeCell" COM:TKIND-COCLASS NEW-INFO {: info:COM:unknown :}
   a info GUID-SLOT 1 COM:METHOD PROBE-CLSID FFI:>CELL COM:PASS COM:DONE
   a info LAY-OUT ;

\ The new record's i-th field, of the name, its TYPEDESC's union cell and
\ VARTYPE; record fields' MEMBERIDs count from 0x40000000, as MIDL's do.
: PROBE-FIELD ( ^ARENA:arena COM:unknown n str n n -- )
   {: a:^ info:COM:unknown i:n name:str u:n vt:n :}
   a 64 ZEROS {: d:^ :}
   $40000000 i + d LE:U32!
   u vt 0 d 24 + ELEM!
   a info ADD-VAR-SLOT 2 COM:METHOD i COM:PASS d FFI:>CELL COM:PASS COM:DONE
   a info VAR-NAME-SLOT 2 COM:METHOD i COM:PASS a name COM:>BSTR COM:PASS
   COM:DONE ;

\ A new record of the library of the name and GUID.
: NEW-RECORD ( ^ARENA:arena COM:unknown str ^u8 -- COM:unknown )
   {: a:^ lib:COM:unknown name:str guid:^ :}
   a lib name COM:TKIND-RECORD NEW-INFO {: info:COM:unknown :}
   a info GUID-SLOT 1 COM:METHOD guid FFI:>CELL COM:PASS COM:DONE
   info ;

\ struct ProbeInner { long Number; BSTR Note; }, laid out.
: INNER-TYPE ( ^ARENA:arena COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown :}
   a lib s" ProbeInner" INNER-GUID NEW-RECORD {: info:COM:unknown :}
   a info 0 s" Number" 0 COM:VT-I4 PROBE-FIELD
   a info 1 s" Note" 0 COM:VT-BSTR PROBE-FIELD
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ A TYPEDESC of the type `href` refers to, which a VT_PTR's points to.
: REF-DESC ( ^ARENA:arena n -- ^u8 )
   {: a:^ href:n :}
   a 16 ZEROS {: d:^ :}
   href d LE:U32!
   COM:VT-USERDEFINED d 8 + LE:U16!
   d ;

\ struct ProbeRecord { BSTR Text; VARIANT Held; IUnknown* Object;
\ ProbeInner Inner; char Tiny; short Small; long Whole; ProbeTone Tone;
\ VARIANT_BOOL Flag; float Ratio; double Scale; DATE Stamp;
\ IProbeCell* Peer; }, a field of each kind a binding maps; `cell` is
\ IProbeCell's ITypeInfo. A library keeps one spelling of a name, its
\ first: a field named Value would read back as IProbeCell's parameter
\ `value`. Answers its ITypeInfo.
: RECORD-TYPE ( ^ARENA:arena COM:unknown COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown cell:COM:unknown :}
   a lib s" ProbeRecord" RECORD-GUID NEW-RECORD {: info:COM:unknown :}
   a info 0 s" Text" 0 COM:VT-BSTR PROBE-FIELD
   a info 1 s" Held" 0 COM:VT-VARIANT PROBE-FIELD
   a info 2 s" Object" 0 COM:VT-UNKNOWN PROBE-FIELD
   a info  a lib INNER-TYPE REF {: inner:n :}
   a info 3 s" Inner" inner COM:VT-USERDEFINED PROBE-FIELD
   a info 4 s" Tiny" 0 COM:VT-I1 PROBE-FIELD
   a info 5 s" Small" 0 COM:VT-I2 PROBE-FIELD
   a info 6 s" Whole" 0 COM:VT-I4 PROBE-FIELD
   a info lib s" ProbeTone" s" Dark" ENUM-REF {: tone:n :}
   a info 7 s" Tone" tone COM:VT-USERDEFINED PROBE-FIELD
   a info 8 s" Flag" 0 COM:VT-BOOL PROBE-FIELD
   a info 9 s" Ratio" 0 COM:VT-R4 PROBE-FIELD
   a info 10 s" Scale" 0 COM:VT-R8 PROBE-FIELD
   a info 11 s" Stamp" 0 COM:VT-DATE PROBE-FIELD
   a  a info cell REF REF-DESC {: peer:^ :}
   a info 12 s" Peer" peer FFI:>CELL COM:VT-PTR PROBE-FIELD
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ struct ProbeBare { long Number; }, laid out with no GUID, as EPDM's
\ EdmGetVarData has none.
: BARE-TYPE ( ^ARENA:arena COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown :}
   a lib s" ProbeBare" COM:TKIND-RECORD NEW-INFO {: info:COM:unknown :}
   a info 0 s" Number" 0 COM:VT-I4 PROBE-FIELD
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ struct `name` { long `field`; }, of the GUID, laid out.
: ONE-FIELD-TYPE ( ^ARENA:arena COM:unknown str ^u8 str -- COM:unknown )
   {: a:^ lib:COM:unknown name:str guid:^ field:str :}
   a lib name guid NEW-RECORD {: info:COM:unknown :}
   a info 0 field 0 COM:VT-I4 PROBE-FIELD
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ HRESULT `name`([in, out] `rec`* item) as `info`'s i-th function.
: RECORD-FUNC ( ^ARENA:arena COM:unknown n COM:unknown str -- )
   {: a:^ info:COM:unknown i:n rec:COM:unknown name:str :}
   a info rec REF {: href:n :}
   a 32 ZEROS {: ps:^ :}
   a href REF-DESC FFI:>CELL COM:VT-PTR FLAG-IN FLAG-OUT or ps ELEM!
   a info i ps 1 a name s" item" s" " NAMES ADD-FUNC ;

\ HRESULT Sized([in, out] ProbeSized* item); HRESULT Tagged([in, out]
\ ProbeTagged* item), records whose one field, Bytes and Tag, is a name
\ STRUCTURE reserves in any case, as the i-th and next functions.
: RESERVED-FUNCS ( ^ARENA:arena COM:unknown COM:unknown n -- )
   {: a:^ lib:COM:unknown info:COM:unknown i:n :}
   a lib s" ProbeSized" SIZED-GUID s" Bytes" ONE-FIELD-TYPE {: z:COM:unknown :}
   a info i z s" Sized" RECORD-FUNC
   a lib s" ProbeTagged" TAGGED-GUID s" Tag" ONE-FIELD-TYPE {: g:COM:unknown :}
   a info i 1+ g s" Tagged" RECORD-FUNC ;

\ interface IProbeRecords : IUnknown { HRESULT Records([out]
\ SAFEARRAY(ProbeRecord)* list); HRESULT Update([in, out] ProbeRecord*
\ item); HRESULT Take([in] SAFEARRAY(ProbeRecord) list); HRESULT
\ Swap([in, out] SAFEARRAY(ProbeRecord)* list); HRESULT Bare([in]
\ SAFEARRAY(ProbeBare) list); then RESERVED-FUNCS' Sized and Tagged },
\ `rec` ProbeRecord's ITypeInfo.
: RECORDS-IFACE ( ^ARENA:arena COM:unknown COM:unknown -- )
   {: a:^ lib:COM:unknown rec:COM:unknown :}
   a lib s" IProbeRecords" RECORDS-IID NEW-IFACE {: info:COM:unknown :}
   a info rec REF {: href:n :}
   a 16 ZEROS {: arr:^ :}
   a href REF-DESC FFI:>CELL arr CELL-VIEW !
   COM:VT-SAFEARRAY arr 8 + LE:U16!
   a 32 ZEROS {: ps:^ :}
   arr FFI:>CELL COM:VT-PTR FLAG-OUT ps ELEM!
   a info 0 ps 1 a s" Records" s" list" s" " NAMES ADD-FUNC
   a 32 ZEROS {: qs:^ :}
   a href REF-DESC FFI:>CELL COM:VT-PTR FLAG-IN FLAG-OUT or qs ELEM!
   a info 1 qs 1 a s" Update" s" item" s" " NAMES ADD-FUNC
   a 32 ZEROS {: ts:^ :}
   a href REF-DESC FFI:>CELL COM:VT-SAFEARRAY FLAG-IN ts ELEM!
   a info 2 ts 1 a s" Take" s" list" s" " NAMES ADD-FUNC
   a 32 ZEROS {: ss:^ :}
   arr FFI:>CELL COM:VT-PTR FLAG-IN FLAG-OUT or ss ELEM!
   a info 3 ss 1 a s" Swap" s" list" s" " NAMES ADD-FUNC
   a info  a lib BARE-TYPE REF {: bare:n :}
   a 32 ZEROS {: bs:^ :}
   a bare REF-DESC FFI:>CELL COM:VT-SAFEARRAY FLAG-IN bs ELEM!
   a info 4 bs 1 a s" Bare" s" list" s" " NAMES ADD-FUNC
   a lib info 5 RESERVED-FUNCS
   a info LAY-OUT ;

\ A TYPEDESC of a VT_PTR or VT_SAFEARRAY of the TYPEDESC at `of`.
: OUTER-DESC ( ^ARENA:arena ^u8 n -- ^u8 )
   {: a:^ of:^ vt:n :}
   a 16 ZEROS {: d:^ :}
   of FFI:>CELL d CELL-VIEW !
   vt d 8 + LE:U16!
   d ;

\ HRESULT `name`([out] value*) as `info`'s i-th function, `value` of the
\ TYPEDESC at `d`, with the PARAMFLAGs `flags` too.
: OUT-FUNC ( ^ARENA:arena COM:unknown n str ^u8 n -- )
   {: a:^ info:COM:unknown i:n name:str d:^ flags:n :}
   a 32 ZEROS {: ps:^ :}
   d FFI:>CELL COM:VT-PTR FLAG-OUT flags or ps ELEM!
   a info i ps 1 a name s" value" s" " NAMES ADD-FUNC ;

\ HRESULT `name`([out, retval] value*), `value` of the VARTYPE.
: ANSWERS-VT ( ^ARENA:arena COM:unknown n str n -- )
   {: a:^ info:COM:unknown i:n name:str vt:n :}
   a info i name a vt POINTEE FLAG-RETVAL OUT-FUNC ;

\ HRESULT `name`([out, retval] value*), `value` a pointer to the interface
\ of the ITypeInfo.
: ANSWERS-IFACE ( ^ARENA:arena COM:unknown n str COM:unknown -- )
   {: a:^ info:COM:unknown i:n name:str ti:COM:unknown :}
   a  a a info ti REF REF-DESC  COM:VT-PTR OUTER-DESC {: d:^ :}
   a info i name d FLAG-RETVAL OUT-FUNC ;

\ HRESULT Offset([out] IDispatch** base, [out] VARIANT_BOOL* sense, [out,
\ retval] double* size) as the i-th function.
: OFFSET-FUNC ( ^ARENA:arena COM:unknown n -- )
   {: a:^ info:COM:unknown i:n :}
   a 96 ZEROS {: ps:^ :}
   a COM:VT-DISPATCH POINTEE FFI:>CELL COM:VT-PTR FLAG-OUT ps ELEM!
   a COM:VT-BOOL POINTEE FFI:>CELL COM:VT-PTR FLAG-OUT ps 32 + ELEM!
   a COM:VT-R8 POINTEE FFI:>CELL COM:VT-PTR FLAG-OUT FLAG-RETVAL or ps 64 + ELEM!
   a 32 ZEROS {: names:^ :}
   a s" Offset" s" base" s" sense" NAMES names 24 BYTE-COPY
   a s" size" COM:>BSTR names 24 + CELL-VIEW !
   a info i ps 3 names ADD-FUNC ;

\ interface IProbeSurface : IDispatch { HRESULT Grow([in, out] long* count,
\ [out, retval] double* size); HRESULT Raw([in] long* count, [out, retval]
\ long* total); HRESULT Edit([in, out] ProbePart* item); HRESULT Edits([out]
\ SAFEARRAY(ProbePart)* value); HRESULT Fill([out] SAFEARRAY(VARIANT)*
\ value); [propputref] HRESULT Mark([in] IUnknown*); HRESULT Owner([out,
\ retval] IProbeCell** value); Offset; [propput] HRESULT Fate([in]
\ ProbeFate), an enum whose member is Drop }, `cell` IProbeCell's and `part`
\ ProbePart's, struct { long Number; }, ITypeInfo. Answers its ITypeInfo.
: SURFACE-IFACE ( ^ARENA:arena COM:unknown COM:unknown COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown cell:COM:unknown part:COM:unknown :}
   a lib s" IProbeSurface" SURFACE-IID s" IDispatch" NEW-DERIVED {: info:COM:unknown :}
   a 64 ZEROS {: ps:^ :}
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR FLAG-IN FLAG-OUT or ps ELEM!
   a COM:VT-R8 POINTEE FFI:>CELL COM:VT-PTR FLAG-OUT FLAG-RETVAL or ps 32 + ELEM!
   a info 0 ps 2 a s" Grow" s" count" s" size" NAMES ADD-FUNC
   a 64 ZEROS {: qs:^ :}
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR FLAG-IN qs ELEM!
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR FLAG-OUT FLAG-RETVAL or qs 32 + ELEM!
   a info 1 qs 2 a s" Raw" s" count" s" total" NAMES ADD-FUNC
   a info 2 part s" Edit" RECORD-FUNC
   a info 3 s" Edits"  a  a a info part REF REF-DESC  COM:VT-SAFEARRAY OUTER-DESC
   0 OUT-FUNC
   a info 4 s" Fill"  a  a COM:VT-VARIANT POINTEE  COM:VT-SAFEARRAY OUTER-DESC
   0 OUT-FUNC
   a 32 ZEROS {: ms:^ :}
   0 COM:VT-UNKNOWN FLAG-IN ms ELEM!
   a info 5 ms 1 a s" Mark" s" " s" " NAMES INVOKE-PUTREF ADD-KIND
   a info 6 s" Owner" cell ANSWERS-IFACE
   a info 7 OFFSET-FUNC
   a 32 ZEROS {: ks:^ :}
   a info lib s" ProbeFate" s" Drop" ENUM-REF COM:VT-USERDEFINED FLAG-IN ks ELEM!
   a info 8 ks 1 a s" Fate" s" " s" " NAMES INVOKE-PUT ADD-KIND
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ interface IProbeFace : IDispatch { HRESULT GetSurface([out, retval]
\ IDispatch** value); HRESULT IGetSurface([out, retval] IProbeSurface**
\ value) }, `surface` IProbeSurface's ITypeInfo. Answers its ITypeInfo.
: FACE-IFACE ( ^ARENA:arena COM:unknown COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown surface:COM:unknown :}
   a lib s" IProbeFace" FACE-IID s" IDispatch" NEW-DERIVED {: info:COM:unknown :}
   a info 0 s" GetSurface" COM:VT-DISPATCH ANSWERS-VT
   a info 1 s" IGetSurface" surface ANSWERS-IFACE
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ struct ProbeHolder { IProbeFace* Piece; }, `face` its ITypeInfo.
: HOLDER-TYPE ( ^ARENA:arena COM:unknown COM:unknown -- COM:unknown )
   {: a:^ lib:COM:unknown face:COM:unknown :}
   a lib s" ProbeHolder" HOLDER-GUID NEW-RECORD {: info:COM:unknown :}
   a info 0 s" Piece"  a a info face REF REF-DESC FFI:>CELL  COM:VT-PTR PROBE-FIELD
   a info LAY-OUT
   a info TYPE-INFO-IID COM:QUERY ;

\ interface IProbeBody : IUnknown { HRESULT GetFaces([out, retval] VARIANT*
\ value); HRESULT IGetFaces([out, retval] IProbeFace** value); HRESULT
\ Touch([in] IProbeFace* facet, [out, retval] long* total); HRESULT
\ GetOther([out, retval] IDispatch** value); HRESULT GetCell([out, retval]
\ IDispatch** value); HRESULT IGetCell([out, retval] IProbeCell** value);
\ HRESULT Tally([out, retval] long* value); HRESULT ITally([out, retval]
\ IProbeFace** value); HRESULT Keep([in, out] ProbeHolder* item) }.
: BODY-IFACE ( ^ARENA:arena COM:unknown COM:unknown COM:unknown -- )
   {: a:^ lib:COM:unknown cell:COM:unknown face:COM:unknown :}
   a lib s" IProbeBody" BODY-IID NEW-IFACE {: info:COM:unknown :}
   a info 0 s" GetFaces" COM:VT-VARIANT ANSWERS-VT
   a info 1 s" IGetFaces" face ANSWERS-IFACE
   a 64 ZEROS {: ps:^ :}
   a a info face REF REF-DESC FFI:>CELL COM:VT-PTR FLAG-IN ps ELEM!
   a COM:VT-I4 POINTEE FFI:>CELL COM:VT-PTR FLAG-OUT FLAG-RETVAL or ps 32 + ELEM!
   a info 2 ps 2 a s" Touch" s" facet" s" total" NAMES ADD-FUNC
   a info 3 s" GetOther" COM:VT-DISPATCH ANSWERS-VT
   a info 4 s" GetCell" COM:VT-DISPATCH ANSWERS-VT
   a info 5 s" IGetCell" cell ANSWERS-IFACE
   a info 6 s" Tally" COM:VT-I4 ANSWERS-VT
   a info 7 s" ITally" face ANSWERS-IFACE
   a info 8  a lib face HOLDER-TYPE  s" Keep" RECORD-FUNC
   a info LAY-OUT ;

\ Names the library ComBindProbe, makes its types and saves it.
: PROBE-TYPES ( ^ARENA:arena COM:unknown -- )
   {: a:^ lib:COM:unknown :}
   a lib LIB-NAME-SLOT 1 COM:METHOD a s" ComBindProbe" COM:>BSTR COM:PASS
   COM:DONE
   a lib LIB-GUID-SLOT 1 COM:METHOD PROBE-LIBID FFI:>CELL COM:PASS COM:DONE
   a lib PROBE-IFACE {: cell:COM:unknown :}
   a lib STEP-IFACE
   a lib PROBE-COCLASS
   a lib  a lib cell RECORD-TYPE  RECORDS-IFACE
   a lib s" ProbePart" PART-GUID s" Number" ONE-FIELD-TYPE {: part:COM:unknown :}
   a lib  a lib cell part SURFACE-IFACE  FACE-IFACE {: face:COM:unknown :}
   a lib cell face BODY-IFACE
   a lib SAVE-SLOT 0 COM:METHOD COM:DONE ;

\ Writes the probe type library under TMPDIR; a failing HRESULT fails the
\ case and stops it.
: PROBE-LIB ( ^ARENA:arena -- )
   {: a:^ :}
   a COM:OUT-SLOT {: out:^ :}
   s" CreateTypeLib2 makes the probe type library" T-LABEL
   SYS-WIN64 a a PROBE-PATH COM:>BSTR out BYTE-VIEW NEW-TYPELIB {: hr:n :}
   hr 0 T=
   hr 0<> if exit then
   s" the probe type library's types are made and saved" T-LABEL
   [: a out @ PROBE-TYPES ;] catch 0 T= ;

STRUCTURE probe-inner DERIVE addr
   FIELD number n
   FIELD note str
;STRUCTURE

\ ProbeRecord as a converter copies it.
STRUCTURE probe-record DERIVE addr
   FIELD text str
   FIELD held nullable<COM:value>
   FIELD object COM:unknown
   FIELD inner probe-inner
;STRUCTURE

\ ProbeRecord's size and its fields' byte offsets, as the probe library
\ lays them out; number and note are offsets into Inner.
STRUCTURE probe-layout DERIVE addr
   FIELD size n
   FIELD text n
   FIELD held n
   FIELD object n
   FIELD inner n
   FIELD number n
   FIELD note n
;STRUCTURE

ARENA LAYOUTS probe-layout

CAST: N>ARRAY ( n -- COM:array )

\ The offset of the type's field of the name; -1 for none.
: OFFSET-OF ( ^COM:type str -- n )
   {: t:^ name:str :}
   t COM-TYPE:VARS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: f:^ :}
      f COM-VAR:NAME @ name STR:= if f COM-VAR:OFFSET @ unloop exit then
   loop -1 ;

\ The layout, and whether a field is missing from it.
: READ-LAYOUT ( ^ARENA:arena COM:unknown COM:unknown -- ^probe-layout bool )
   {: a:^ ti:COM:unknown inner-ti:COM:unknown :}
   a ti COM:READ-TYPE {: t:^ :}
   a inner-ti COM:READ-TYPE {: u:^ :}
   a LAYOUTS-NEW {: o:^ :}
   t COM-TYPE:SIZE @ o PROBE-LAYOUT-SIZE !
   t s" Text" OFFSET-OF o PROBE-LAYOUT-TEXT !
   t s" Held" OFFSET-OF o PROBE-LAYOUT-HELD !
   t s" Object" OFFSET-OF o PROBE-LAYOUT-OBJECT !
   t s" Inner" OFFSET-OF o PROBE-LAYOUT-INNER !
   u s" Number" OFFSET-OF o PROBE-LAYOUT-NUMBER !
   u s" Note" OFFSET-OF o PROBE-LAYOUT-NOTE !
   o PROBE-LAYOUT-TEXT @ o PROBE-LAYOUT-HELD @ min
   o PROBE-LAYOUT-OBJECT @ min o PROBE-LAYOUT-INNER @ min
   o PROBE-LAYOUT-NUMBER @ min o PROBE-LAYOUT-NOTE @ min 0< {: missing:bool :}
   s" READ-TYPE finds each of ProbeRecord's and ProbeInner's fields" T-LABEL
   missing TFALSE
   o missing ;

\ A converter into a zeroed native ProbeRecord.
: WRITE-PROBE ( ^probe-record ^u8 ^probe-layout -- )
   {: r:^ p:^ o:^ :}
   r PROBE-RECORD-TEXT @  p o PROBE-LAYOUT-TEXT @ +  COM:STR>FIELD
   r PROBE-RECORD-HELD @  p o PROBE-LAYOUT-HELD @ +  COM:VARIANT>FIELD
   r PROBE-RECORD-OBJECT @  p o PROBE-LAYOUT-OBJECT @ +  COM:UNKNOWN>FIELD
   r PROBE-RECORD-INNER {: in:^ :}
   p o PROBE-LAYOUT-INNER @ + {: q:^ :}
   in PROBE-INNER-NUMBER @  q o PROBE-LAYOUT-NUMBER @ +  LE:U32!
   in PROBE-INNER-NOTE @  q o PROBE-LAYOUT-NOTE @ +  COM:STR>FIELD ;

\ A converter out of a native ProbeRecord.
: READ-PROBE ( ^ARENA:arena ^u8 ^probe-record ^probe-layout -- )
   {: a:^ p:^ r:^ o:^ :}
   a  p o PROBE-LAYOUT-TEXT @ +  COM:FIELD>STR  r PROBE-RECORD-TEXT !
   a  p o PROBE-LAYOUT-HELD @ +  COM:FIELD>VARIANT  r PROBE-RECORD-HELD !
   a  p o PROBE-LAYOUT-OBJECT @ +  COM:FIELD>UNKNOWN  r PROBE-RECORD-OBJECT !
   r PROBE-RECORD-INNER {: in:^ :}
   p o PROBE-LAYOUT-INNER @ + {: q:^ :}
   q o PROBE-LAYOUT-NUMBER @ + LE:S32@  in PROBE-INNER-NUMBER !
   a  q o PROBE-LAYOUT-NOTE @ +  COM:FIELD>STR  in PROBE-INNER-NOTE ! ;

\ Gives back what WRITE-PROBE gave a native ProbeRecord.
: CLEAR-PROBE ( ^u8 ^probe-layout -- )
   {: p:^ o:^ :}
   p o PROBE-LAYOUT-TEXT @ + COM:FREE-STR-FIELD
   p o PROBE-LAYOUT-HELD @ + COM:CLEAR-VARIANT-FIELD
   p o PROBE-LAYOUT-OBJECT @ + COM:RELEASE-UNKNOWN-FIELD
   p o PROBE-LAYOUT-INNER @ + o PROBE-LAYOUT-NOTE @ + COM:FREE-STR-FIELD ;

\ The interface's reference count, as its Release answers it.
: REFS ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a u UNKNOWN-ADDREF-SLOT 0 COM:METHOD COM:DONE-N drop
   a u UNKNOWN-RELEASE-SLOT 0 COM:METHOD COM:DONE-N ;

\ Gives up one reference to the object while it has more than n.
: LET-GO ( ^ARENA:arena COM:unknown n -- )
   {: a:^ u:COM:unknown n:n :}
   a u REFS n > if a u UNKNOWN-RELEASE-SLOT 0 COM:METHOD COM:DONE-N drop then ;

\ Registers the task allocator's spy, counting COM-BIND-SPY:LIVE from 0.
: SPY-ON ( ^ARENA:arena -- )
   s" CoRegisterMallocSpy registers the spy" T-LABEL
   COM-BIND-SPY:REGISTER 0 T= ;

: SPY-OFF ( -- )
   s" no block made while the spy was registered is left live" T-LABEL
   COM-BIND-SPY:LIVE @ 0 T=
   s" CoRevokeMallocSpy revokes the spy" T-LABEL
   COM-BIND-SPY:REVOKE 0 T= ;

: PROBES ( ^ARENA:arena n -- ^VEC:vector<probe-record> )
   swap ARENA:ALLOCATOR swap [type] probe-record VEC:NEW-N ;

\ Record 0 holds text, a VARIANT of the object, the object and a nested
\ record; record 1 empty text, no VARIANT, the null interface and a
\ negative number.
: FILL-PROBES ( ^ARENA:arena ^VEC:vector<probe-record> COM:unknown -- )
   {: a:^ v:^ u:COM:unknown :}
   v 0 VEC:AT {: r:^ :}
   s" Grüße" r PROBE-RECORD-TEXT !
   a COM:VARIANT {: x:^ :}
   u COM:VT-UNKNOWN x COM:UNKNOWN>VARIANT
   x NULLABLE:SOME r PROBE-RECORD-HELD !
   u r PROBE-RECORD-OBJECT !
   5 r PROBE-RECORD-INNER PROBE-INNER-NUMBER !
   s" inner" r PROBE-RECORD-INNER PROBE-INNER-NOTE !
   v 1 VEC:AT {: z:^ :}
   s" " z PROBE-RECORD-TEXT !
   NULLABLE:NONE z PROBE-RECORD-HELD !
   COM:NULL z PROBE-RECORD-OBJECT !
   -3 z PROBE-RECORD-INNER PROBE-INNER-NUMBER !
   s" last" z PROBE-RECORD-INNER PROBE-INNER-NOTE ! ;

\ Whether the copies hold what FILL-PROBES wrote, field by field.
: SAME-PROBES ( ^ARENA:arena ^VEC:vector<probe-record> COM:unknown -- )
   {: a:^ v:^ u:COM:unknown :}
   v 0 VEC:AT {: r:^ :}
   v 1 VEC:AT {: z:^ :}
   s" RECORDS> answers both records" T-LABEL v VEC:COUNT 2 T=
   s" a record's BSTR comes back" T-LABEL
   r PROBE-RECORD-TEXT @ s" Grüße" T$=
   s" an empty BSTR comes back empty" T-LABEL
   z PROBE-RECORD-TEXT @ s" " T$=
   s" a record's VARIANT comes back holding the same object" T-LABEL
   r PROBE-RECORD-HELD @ MATCH nullable
      none OF T-FAIL ENDOF
      some OF {: x:^ :}
         a x COM:VARIANT>UNKNOWN COM:IDENTITY u COM:IDENTITY T=
      ENDOF
   ;MATCH
   s" a VT_EMPTY VARIANT comes back none" T-LABEL
   z PROBE-RECORD-HELD @ NULLABLE:SOME? TFALSE
   s" a record's interface comes back the same object" T-LABEL
   r PROBE-RECORD-OBJECT @ COM:IDENTITY u COM:IDENTITY T=
   s" a null interface comes back null" T-LABEL
   z PROBE-RECORD-OBJECT @ COM:NULL? TTRUE
   s" a nested record's number comes back" T-LABEL
   r PROBE-RECORD-INNER PROBE-INNER-NUMBER @ 5 T=
   z PROBE-RECORD-INNER PROBE-INNER-NUMBER @ -3 T=
   s" a nested record's BSTR comes back" T-LABEL
   r PROBE-RECORD-INNER PROBE-INNER-NOTE @ s" inner" T$=
   z PROBE-RECORD-INNER PROBE-INNER-NOTE @ s" last" T$= ;

\ The records of the array, through READ-PROBE.
: READ-PROBES ( ^ARENA:arena COM:array ^probe-layout -- nullable<VEC:vector<probe-record>> )
   {: a:^ arr:COM:array o:^ :}
   a arr o PROBE-LAYOUT-SIZE @ [type] probe-record
   [: o READ-PROBE ;] COM:RECORDS> ;

\ An array of FILL-PROBES' records through WRITE-PROBE, in a slot of the
\ arena.
: WRITE-PROBES ( ^ARENA:arena COM:unknown COM:unknown ^probe-layout -- COM:array )
   {: a:^ ri:COM:unknown u:COM:unknown o:^ :}
   a 2 PROBES {: v:^ :}
   a v u FILL-PROBES
   a COM:ARRAY-SLOT {: slot:^ :}
   ri v o PROBE-LAYOUT-SIZE @ [: o WRITE-PROBE ;] slot COM:>RECORDS
   slot @ ;

\ The array's four BSTRs are live blocks while the arena holds it.
: ROUND-TRIP ( COM:unknown COM:unknown ^probe-layout n ^ARENA:arena -- )
   {: ri:COM:unknown u:COM:unknown o:^ start:n a:^ :}
   a ri u o WRITE-PROBES {: arr:COM:array :}
   s" >RECORDS makes an array of VT_RECORD" T-LABEL
   arr COM:ARRAY-TYPE COM:VT-RECORD T=
   s" the spy counts the array's BSTRs live" T-LABEL
   COM-BIND-SPY:LIVE @ start 4 + >= TTRUE
   a arr o READ-PROBES MATCH nullable
      none OF s" RECORDS> of a non-null array answers some" T-LABEL T-FAIL ENDOF
      some OF a swap u SAME-PROBES ENDOF
   ;MATCH ;

: TEST-ROUND-TRIP ( ^ARENA:arena COM:unknown COM:unknown ^probe-layout -- )
   {: a:^ ri:COM:unknown u:COM:unknown o:^ :}
   COM-BIND-SPY:LIVE @ {: start:n :}
   ri u o start [: ROUND-TRIP ;] ARENA:WITH
   s" the live blocks are back at their start once the arena is released" T-LABEL
   COM-BIND-SPY:LIVE @ start T= ;

\ A null BSTR field reads none, an empty one some empty text;
\ FREE-STR-FIELD frees the one BSTR and leaves the field null.
: STR-FIELD ( ^ARENA:arena -- )
   {: a:^ :}
   a 8 ZEROS {: p:^ :}
   s" FIELD>STR? of a null BSTR answers none" T-LABEL
   a p COM:FIELD>STR? MATCH option
      none OF ENDOF
      some OF drop T-FAIL ENDOF
   ;MATCH
   s" " p COM:STR>FIELD
   s" FIELD>STR? of an empty BSTR answers some empty text" T-LABEL
   a p COM:FIELD>STR? MATCH option
      none OF T-FAIL ENDOF
      some OF s" " T$= ENDOF
   ;MATCH
   COM-BIND-SPY:LIVE @ {: before:n :}
   p COM:FREE-STR-FIELD
   s" FREE-STR-FIELD frees one block" T-LABEL
   COM-BIND-SPY:LIVE @ before 1- T=
   s" FREE-STR-FIELD leaves the field null" T-LABEL
   p LE:U64@ 0 T= ;

: TEST-STR-FIELD ( -- )
   COM-BIND-SPY:LIVE @ {: start:n :}
   [: STR-FIELD ;] ARENA:WITH
   s" the live blocks are back at their start once the arena is released" T-LABEL
   COM-BIND-SPY:LIVE @ start T= ;

: TEST-NULL-RECORDS ( ^ARENA:arena ^probe-layout -- )
   {: a:^ o:^ :}
   s" RECORDS> of a null array answers none" T-LABEL
   a  a COM:ARRAY-SLOT @  o READ-PROBES NULLABLE:SOME? TFALSE ;

\ RECORDS> of the array with records of n bytes and a body that copies
\ nothing.
: RECORDS-OF ( ^ARENA:arena COM:array n -- )
   [type] probe-record [: drop drop drop ;] COM:RECORDS> drop ;

\ Each array differs from what RECORDS> reads in one way alone.
: TEST-MISMATCHES ( ^ARENA:arena COM:unknown COM:array ^probe-layout -- )
   {: a:^ ri:COM:unknown good:COM:array o:^ :}
   o PROBE-LAYOUT-SIZE @ {: size:n :}
   a COM:VT-I4 2 COM:NEW-ARRAY {: ints:COM:array :}
   s" RECORDS> of an I4 array throws E-VARIANT" T-LABEL
   [: a ints 4 RECORDS-OF ;] COM:E-VARIANT TTHROWSQ
   a COM:ARRAY-SLOT {: slot:^ :}
   COM:VT-RECORD 1 2 ri UNKNOWN>N NEW-VECTOR-EX N>ARRAY slot !
   s" RECORDS> of a record array from 1 throws E-VARIANT" T-LABEL
   [: a slot @ size RECORDS-OF ;] COM:E-VARIANT TTHROWSQ
   s" RECORDS> of records of another size throws E-VARIANT" T-LABEL
   [: a good size 8 - RECORDS-OF ;] COM:E-VARIANT TTHROWSQ
   a 1 PROBES {: v:^ :}
   s" >RECORDS for records of another size throws E-VARIANT" T-LABEL
   [: ri v size 8 - [: drop drop ;] a COM:ARRAY-SLOT COM:>RECORDS ;]
   COM:E-VARIANT TTHROWSQ ;

\ The object's references while an arena holds an array of FILL-PROBES'
\ records, their copies RECORDS> made, and a native ProbeRecord WRITE-PROBE
\ filled and CLEAR-PROBE cleared.
: HOLDING ( ^ARENA:arena COM:unknown COM:unknown ^probe-layout ^ARENA:arena -- n )
   {: a:^ ri:COM:unknown u:COM:unknown o:^ in:^ :}
   in ri u o WRITE-PROBES {: arr:COM:array :}
   in arr o READ-PROBES drop
   in 2 PROBES {: v:^ :}
   in v u FILL-PROBES
   in o PROBE-LAYOUT-SIZE @ 7 + -8 and ZEROS {: p:^ :}
   v 0 VEC:AT p o WRITE-PROBE
   p o CLEAR-PROBE
   a u REFS ;

\ Each reference a record copy takes is given back with its arena.
: TEST-REFS ( ^ARENA:arena COM:unknown COM:unknown ^probe-layout -- )
   {: a:^ ri:COM:unknown u:COM:unknown o:^ :}
   a u REFS {: base:n :}
   a ri u o [: HOLDING ;] ARENA:WITH {: held:n :}
   s" FILL-PROBES' VARIANTs, the array and RECORDS>' copy hold the object"
   T-LABEL
   held base 6 + T=
   s" the object's count is back at its start once the arena is released" T-LABEL
   a u REFS base T= ;

: REFUSE ( ^n -- bool ) drop false ;

\ An interface field given back by RELEASE-UNKNOWN-FIELD as its arena ends
\ through RELEASE-IF, whose gate refuses.
: TEST-FIELD-GATE ( ^ARENA:arena COM:unknown -- )
   {: a:^ u:COM:unknown :}
   a u REFS {: base:n :}
   ARENA:NEW {: g:^ :}
   g 1 cells [: COM:RELEASE-UNKNOWN-FIELD ;] ARENA:ALLOC-DISPOSE drop {: p:^ :}
   0 p LE:U64!
   u p COM:UNKNOWN>FIELD
   g  a 1 cells ARENA:ALLOC drop CELL-VIEW  ['] REFUSE COM:RELEASE-IF
   s" RELEASE-UNKNOWN-FIELD keeps an interface RELEASE-IF's gate refuses" T-LABEL
   a u REFS base 1+ T=
   a u base LET-GO ;

\ The probe library is saved, never registered.
: TEST-UNREGISTERED ( ^ARENA:arena -- )
   {: a:^ :}
   s" REGISTERED-RECORD-INFO of an unregistered LIBID throws E-COM" T-LABEL
   [: a PROBE-LIBID 1 0 RECORD-GUID COM:REGISTERED-RECORD-INFO drop ;]
   COM:E-COM TTHROWSQ
   s" its HRESULT is TYPE_E_LIBNOTREGISTERED" T-LABEL
   COM:FAILURE drop $8002801D T= ;

\ IRecordInfo::GetName's answer.
: RECORD-NAME ( ^ARENA:arena COM:unknown -- str )
   {: a:^ ri:COM:unknown :}
   a 8 ZEROS {: out:^ :}
   a ri 56 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   a out LE:U64@ COM:BSTR> ;

\ mscorlib's Decimal by its GUID, at the registered 2.4 and at 2.99,
\ which no library is registered at, through the highest version.
: TEST-REGISTERED ( ^ARENA:arena -- )
   {: a:^ :}
   a MSCORLIB 2 4 COM:REGISTERED-TYPELIB {: lib:COM:unknown :}
   a lib s" Decimal" COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   s" mscorlib 2.4 has a record named Decimal" T-LABEL found TTRUE
   found 0= if exit then
   a ti COM:READ-TYPE COM-TYPE:GUID @ {: guid:^ :}
   [: s" REGISTERED-RECORD-INFO finds Decimal at its version" T-LABEL
      a  a MSCORLIB 2 4 guid COM:REGISTERED-RECORD-INFO  RECORD-NAME
      s" Decimal" T$= ;] T-CASE
   [: s" REGISTERED-RECORD-INFO falls back to the highest version registered"
      T-LABEL
      a  a MSCORLIB 2 99 guid COM:REGISTERED-RECORD-INFO  RECORD-NAME
      s" Decimal" T$= ;] T-CASE ;

\ COM's record words on the saved probe library's ProbeRecord, its
\ IRecordInfo from FIND-TYPE and RECORD-INFO; the spy counts blocks for the
\ round trip and the BSTR field alone.
: TEST-RECORDS ( ^ARENA:arena -- )
   {: a:^ :}
   a a PROBE-PATH COM:LOAD-TYPELIB {: lib:COM:unknown :}
   a lib s" ProbeRecord" COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   s" the probe library holds ProbeRecord" T-LABEL found TTRUE
   a lib s" ProbeInner" COM:FIND-TYPE drop {: inner-ti:COM:unknown :}
   a ti COM:RECORD-INFO {: ri:COM:unknown :}
   a ti inner-ti READ-LAYOUT {: o:^ missing:bool :}
   missing if exit then
   a FSO {: u:COM:unknown :}
   a SPY-ON
   a ri u o TEST-ROUND-TRIP
   TEST-STR-FIELD
   SPY-OFF
   a o TEST-NULL-RECORDS
   a ri u o WRITE-PROBES {: good:COM:array :}
   a ri good o TEST-MISMATCHES
   a ri u o TEST-REFS
   a u TEST-FIELD-GATE
   a TEST-UNREGISTERED
   a TEST-REGISTERED ;

: LINE+ ( ^VEC:vector<u8> str -- )
   {: v:^ s:str :}
   s v VEC:APPEND  s\" \n" v VEC:APPEND ;

: FIXTURE-MANIFEST ( -- str ) s" test/fixtures/com-bind-scripting.members" ;

\ The text with each / made \, in place.
: BACKSLASHED ( str -- str )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ [char] / = if [char] \ s STR:DATA i + c! then
   loop
   s ;

\ The engine's path as the tool's command line shows the program's name:
\ each / a \, as the spawn writes it, and quoted when it holds a space or a
\ tab.
: PROGRAM-NAME ( ^ARENA:arena -- str )
   {: a:^ :}
   ENGINE-CANDIDATE:PATH$ {: p:str :}
   p 32 STR:COUNT-CHAR  p 9 STR:COUNT-CHAR +  0<> {: q:bool :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   q if s\" \"" v VEC:APPEND then
   p v VEC:APPEND
   q if s\" \"" v VEC:APPEND then
   v VEC:BYTES BACKSLASHED ;

\ The header the tool writes for the fixture's manifest to `out`, the library
\ given with /, each fact once; `out` holds a space, so it is quoted.
: FIXTURE-HEAD ( ^ARENA:arena str -- str )
   {: a:^ out:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   v s" \ COM bindings written by tools/com-bind.f." LINE+
   v s" \ Library: Scripting" LINE+
   s" \ Type library: " v VEC:APPEND  v SCRRUN-GIVEN LINE+
   v s" \ LIBID: {420B2830-E718-11CF-893D-00A0C9054228} 1.0" LINE+
   s" \ SHA-256: " v VEC:APPEND  a SCRRUN FILE$ v SHA256:HEX+  v s" " LINE+
   s" \ Manifest: " v VEC:APPEND  v FIXTURE-MANIFEST LINE+
   s" \ Command: " v VEC:APPEND  a PROGRAM-NAME v VEC:APPEND
   s"  --load tools/com-bind.f -- --typelib " v VEC:APPEND  SCRRUN-GIVEN v VEC:APPEND
   s"  --manifest " v VEC:APPEND  FIXTURE-MANIFEST v VEC:APPEND
   s"  --package SCRIPTING --strip I -o " v VEC:APPEND
   s\" \"" v VEC:APPEND  out v VEC:APPEND  v s\" \"" LINE+
   v s" \ Generated by the command above; never edit it by hand." LINE+
   v VEC:BYTES ;

\ The lines of a header naming a library by --typelib.
8 constant HEAD-LINES

\ The text after its first `n` bytes, or none when it is shorter.
: AFTER ( str n -- str )
   {: s:str n:n :}
   n s STR:LEN min {: k:n :}
   s k s STR:LEN k - STR:SLICE ;

\ The text after its first `n` lines.
: AFTER-LINES ( str n -- str )
   {: s:str n:n :}
   s n 0 ?do 10 STR:CUT drop nip loop ;

: TEST-FIXTURE ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com bind fixture.f" TMP-PATH {: out:str :}
   SCRRUN-GIVEN FIXTURE-MANIFEST s" I" out BIND-RUN
   s" the tool writes the fixture's manifest" T-LABEL 0 T=
   a out FILE$ {: text:str :}
   a out FIXTURE-HEAD {: head:str :}
   s" the header holds each fact once: the tool, the library's name, its path as given, LIBID, version and SHA-256, the manifest, the command line, the generated line" T-LABEL
   text 0 head STR:LEN text STR:LEN min STR:SLICE head T$=
   s" the tool writes each interface's typed null" T-LABEL
   text s" : NULL-FOLDER ( -- folder ) COM:NULL UNKNOWN>FOLDER ;"
   STR:CONTAINS? TTRUE
   s" the tool writes the committed fixture's bytes below its header" T-LABEL
   text head STR:LEN AFTER
   a s" test/fixtures/com-bind-scripting.f" FILE$ HEAD-LINES AFTER-LINES T$=
   out FS:REMOVE-FILE ;

\ The tool run with --strip `strip` writing `out` is rejected for an
\ argument holding a line break, with the usage status, and writes no file.
: BREAK-REJECTED ( CMD:command str str -- CMD:command )
   {: strip:str out:str :}
   SCRRUN FIXTURE-MANIFEST strip out BIND-RUN {: got:n :}
   CMD:ERR$ s" of the command line holds a carriage return or line feed"
   STR:CONTAINS? TTRUE
   got EXIT-STATUS:USAGE T=
   out FS:EXISTS? {: wrote:bool :}
   wrote TFALSE
   wrote if out FS:REMOVE-FILE then ;

: TEST-BREAKS ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   s" a --strip holding a line feed is rejected before the file is written" T-LABEL
   s\" I\nX" a s" com-bind-case.f" TMP-PATH BREAK-REJECTED
   s" a --strip holding a carriage return is rejected before the file is written" T-LABEL
   s\" I\rX" a s" com-bind-case.f" TMP-PATH BREAK-REJECTED ;

\ The note a bare scrrun.dll's rejection gives: the file of that name in the
\ working directory, where the tool makes the path full, does not exist.
: CWD-SCRRUN ( ^ARENA:arena -- str )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" file: " v VEC:APPEND  FS:CURRENT-DIR v VEC:APPEND
   s" \scrrun.dll does not exist" v VEC:APPEND
   v VEC:BYTES BACKSLASHED ;

\ Runs the tool on the manifest's text with the strip prefix and checks it is
\ rejected with `rc`, printing `want`, and writes no file.
: REJECTS ( CMD:command ^ARENA:arena str str str n str -- CMD:command )
   {: a:^ lib:str text:str strip:str rc:n want:str :}
   a s" com-bind-case.members" TMP-PATH {: manifest:str :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   manifest text FS:WRITE-ALL
   lib manifest strip out BIND-RUN {: got:n :}
   CMD:ERR$ want STR:CONTAINS? TTRUE
   got rc T=
   out FS:EXISTS? {: wrote:bool :}
   wrote TFALSE
   wrote if out FS:REMOVE-FILE then
   manifest FS:REMOVE-FILE ;

\ Checks the written file holds `want` and loads, showing why it does not;
\ then removes it.
: LOADS ( CMD:command ^ARENA:arena str str -- CMD:command )
   {: a:^ out:str want:str :}
   a out FILE$ want STR:CONTAINS? TTRUE
   out LOAD-RUN {: rc:n :}
   rc 0 T=
   rc 0<> if CMD:ERR$ type cr then
   out FS:REMOVE-FILE ;

\ Runs the tool on the manifest's text with the strip prefix and checks it
\ writes a file holding `want`, which loads.
: WRITES ( CMD:command ^ARENA:arena str str str str -- CMD:command )
   {: a:^ lib:str text:str strip:str want:str :}
   a s" com-bind-case.members" TMP-PATH {: manifest:str :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   manifest text FS:WRITE-ALL
   lib manifest strip out BIND-RUN {: got:n :}
   out FS:EXISTS? {: wrote:bool :}
   wrote TTRUE
   wrote if a out want LOADS then
   got 0 T=
   manifest FS:REMOVE-FILE ;

\ A program's start: it includes the file at `out`.
: PROGRAM ( ^ARENA:arena str -- ^VEC:vector<u8> )
   {: a:^ out:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s\" s\" " v VEC:APPEND  out v VEC:APPEND  v s\" \" included" LINE+
   v s" require src/lib/com.f" LINE+
   v s" require src/lib/arena.f" LINE+
   v s" require src/lib/fmt.f" LINE+
   v ;

\ The program's end: it runs its CALL-MEMBER ( ^ARENA:arena -- ) in a
\ single-threaded apartment.
: PROGRAM-END ( ^VEC:vector<u8> -- str )
   {: v:^ :}
   v s" : CALL-MAIN ( -- ) [: CALL-MEMBER ;] COM:WITH-STA ;" LINE+
   v s" CALL-MAIN" LINE+
   v VEC:BYTES ;

\ A program that prints what the ClientToWindow word of the file at `out`
\ answers for 10 and -20 on a WebBrowser control.
: CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v s" GUID: CALL-CLSID {8856F961-340A-11D0-A96B-00C04FD705A2}" LINE+
   v s" GUID: CALL-IID {00000000-0000-0000-C000-000000000046}" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a a CALL-CLSID CALL-IID COM:CREATE-INSTANCE" LINE+
   v s"    SCRIPTING:>WEB-BROWSER2 {: w:SCRIPTING:web-browser2 :}" LINE+
   v s"    a w 10 -20 SCRIPTING:WEB-BROWSER2-CLIENT-TO-WINDOW {: x:n y:n :}" LINE+
   v s\"    s\" answers \" type x FMT:INT$ type" LINE+
   v s\"    s\"  \" type y FMT:INT$ type cr ;" LINE+
   v PROGRAM-END ;

\ The IProbeStep object's lines: its Next writes count + 1 and size * 2,
\ its Bump count + 100 and answers count + 7.
: STEP-OBJECT ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v s" require src/lib/com-object.f" LINE+
   v s" require src/lib/ffi-callback.f" LINE+
   v s" require src/lib/ieee754.f" LINE+
   v s" require src/lib/le.f" LINE+
   v s" require src/lib/task.f" LINE+
   v s" create STEP-VTBL 5 cells allot" LINE+
   v s" : NEXT-IMPL ( n ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n count:^ size:^ :}" LINE+
   v s"    count LE:S32@ 1+ count LE:U32!" LINE+
   v s"    size CELL-VIEW @ IEEE754:BITS>F64 2.0 f*" LINE+
   v s"    IEEE754:F64>BITS size CELL-VIEW !" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-NEXT ( n ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' NEXT-IMPL ON-NEXT-BODY !" LINE+
   v s" : BUMP-IMPL ( n ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n count:^ total:^ :}" LINE+
   v s"    count LE:S32@ 7 + total LE:U32!" LINE+
   v s"    count LE:S32@ 100 + count LE:U32!" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-BUMP ( n ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' BUMP-IMPL ON-BUMP-BODY !" LINE+
   v s" : STEP ( ^ARENA:arena -- SCRIPTING:probe-step )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    STEP-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-NEXT TASK:CALLER-CONTEXT FFI-CB:ENTRY STEP-VTBL 3 cells + !" LINE+
   v s"    ON-BUMP TASK:CALLER-CONTEXT FFI-CB:ENTRY STEP-VTBL 4 cells + !" LINE+
   v s"    a a STEP-VTBL BYTE-VIEW SCRIPTING:PROBE-STEP-IID 1 COM:OBJECT" LINE+
   v s"    SCRIPTING:>PROBE-STEP ;" LINE+ ;

\ A program that prints what the Next word of the file at `out` answers for
\ 41 and 1.5 on the IProbeStep object.
: STEP-CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v STEP-OBJECT
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a a STEP 41 1.5 SCRIPTING:PROBE-STEP-NEXT {: count:n size:r :}" LINE+
   v s\"    s\" answers \" type count FMT:INT$ type" LINE+
   v s\"    s\"  \" type size 2 FMT:F.N cr ;" LINE+
   v PROGRAM-END ;

\ A program that prints what the Bump word of the file at `out` answers on
\ the IProbeStep object for bytes holding 41, and what they then hold.
: REF-CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v STEP-OBJECT
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a STEP {: st:SCRIPTING:probe-step :}" LINE+
   v s"    a 4 ARENA:ALLOC drop {: count:^u8 :}" LINE+
   v s"    41 count LE:U32!" LINE+
   v s"    a st count SCRIPTING:PROBE-STEP-BUMP {: total:n :}" LINE+
   v s\"    s\" answers \" type total FMT:INT$ type" LINE+
   v s\"    s\"  \" type count LE:S32@ FMT:INT$ type cr ;" LINE+
   v PROGRAM-END ;

\ The lines of IProbeStep objects whose Bump raises an error object described
\ `vouched` and E_FAIL; slot 3 answers S_OK only for IProbeStep's IID.
: RAISE-OBJECT ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v s" require src/lib/com-object.f" LINE+
   v s" require src/lib/ffi-callback.f" LINE+
   v s" require src/lib/string.f" LINE+
   v s" require src/lib/task.f" LINE+
   v s" LIBRARY oleaut32.dll" LINE+
   v s" FUNCTION: CREATE-ERROR-INFO CreateErrorInfo ( ^u8 -- i32 ) ;FUNCTION" LINE+
   v s" FUNCTION: SET-ERROR-INFO SetErrorInfo ( n n -- i32 ) ;FUNCTION" LINE+
   v s" GUID: IERRORINFO {1CF2B120-547D-101B-8E65-08002B2BD119}" LINE+
   v s" GUID: ISUPPORT-ERROR-INFO {DF0B3D60-548F-101B-8E65-08002B2BD119}" LINE+
   v s" CAST: UNKNOWN>N ( COM:unknown -- n )" LINE+
   v s" create RAISE-VTBL 5 cells allot" LINE+
   v s" create RAISE-IIDS 32 allot" LINE+
   v s" : VOUCH-IMPL ( n ^u8 -- n )" LINE+
   v s"    {: this:n riid:^ :}" LINE+
   v s"    riid 16 >str SCRIPTING:PROBE-STEP-IID 16 >str STR:= if 0 else 1 then ;" LINE+
   v s" CALLBACK: ON-VOUCH ( n ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' VOUCH-IMPL ON-VOUCH-BODY !" LINE+
   v s" : RAISE-IMPL ( n ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n count:^ total:^ :}" LINE+
   v s"    0 this COM:OBJECT-DATA @ SET-ERROR-INFO drop" LINE+
   v s"    $80004005 ;" LINE+
   v s" CALLBACK: ON-RAISE ( n ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' RAISE-IMPL ON-RAISE-BODY !" LINE+
   v s" : ERROR-OBJECT ( ^ARENA:arena -- COM:unknown )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a COM:OUT-SLOT {: made:^ :}" LINE+
   v s"    made BYTE-VIEW CREATE-ERROR-INFO drop" LINE+
   v s\"    a made @ 40 1 COM:METHOD a s\" vouched\" COM:>BSTR COM:PASS COM:DONE" LINE+
   v s"    a made @ IERRORINFO COM:QUERY ;" LINE+
   v s" : RAISER ( ^ARENA:arena COM:unknown n -- SCRIPTING:probe-step )" LINE+
   v s"    {: a:^ info:COM:unknown k:n :}" LINE+
   v s"    a RAISE-VTBL BYTE-VIEW RAISE-IIDS BYTE-VIEW k COM:OBJECT {: u:COM:unknown :}" LINE+
   v s"    info UNKNOWN>N u UNKNOWN>N COM:OBJECT-DATA !" LINE+
   v s"    a u SCRIPTING:>PROBE-STEP ;" LINE+ ;

\ A program printing, for a vouching and a mute IProbeStep object, whether
\ the Bump word of the file at `out` throws E-COM, its HRESULT and description.
: RAISE-CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v RAISE-OBJECT
   v s" : RAISED ( ^ARENA:arena SCRIPTING:probe-step str -- )" LINE+
   v s"    {: a:^ st:SCRIPTING:probe-step name:str :}" LINE+
   v s"    a 4 ARENA:ALLOC drop {: count:^u8 :}" LINE+
   v s"    [: a st count SCRIPTING:PROBE-STEP-BUMP drop ;] catch {: code:n :}" LINE+
   v s"    name type" LINE+
   v s\"    code COM:E-COM = if s\"  E-COM \" else s\"  no E-COM \" then type" LINE+
   v s"    COM:FAILURE drop 8 FMT:HEX-WIDTH$ type" LINE+
   v s"    COM:DESCRIPTION MATCH option" LINE+
   v s\"       none OF s\"  none\" type ENDOF" LINE+
   v s\"       some OF s\"  some \" type type ENDOF" LINE+
   v s\"    ;MATCH s\" ; \" type ;" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    RAISE-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-VOUCH TASK:CALLER-CONTEXT FFI-CB:ENTRY RAISE-VTBL 3 cells + !" LINE+
   v s"    ON-RAISE TASK:CALLER-CONTEXT FFI-CB:ENTRY RAISE-VTBL 4 cells + !" LINE+
   v s"    SCRIPTING:PROBE-STEP-IID RAISE-IIDS BYTE-VIEW 16 BYTE-COPY" LINE+
   v s"    ISUPPORT-ERROR-INFO RAISE-IIDS BYTE-VIEW 16 + 16 BYTE-COPY" LINE+
   v s"    a ERROR-OBJECT {: info:COM:unknown :}" LINE+
   v s\"    a a info 2 RAISER s\" vouching\" RAISED" LINE+
   v s\"    a a info 1 RAISER s\" mute\" RAISED cr ;" LINE+
   v PROGRAM-END ;

\ A program that prints what the BuildPath word of the file at `out`
\ answers for a and b on a FileSystemObject, some text or none.
: OPTION-CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v s" GUID: CALL-CLSID {0D43FE01-F093-11CF-8940-00A0C9054228}" LINE+
   v s" GUID: CALL-IID {00000000-0000-0000-C000-000000000046}" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a a CALL-CLSID CALL-IID COM:CREATE-INSTANCE" LINE+
   v s"    SCRIPTING:>FILE-SYSTEM3 {: fs:SCRIPTING:file-system3 :}" LINE+
   v s\"    a fs s\" a\" s\" b\" SCRIPTING:FILE-SYSTEM3-BUILD-PATH MATCH option" LINE+
   v s\"       none OF s\" answers none\" type ENDOF" LINE+
   v s\"       some OF s\" answers some \" type type ENDOF" LINE+
   v s"    ;MATCH cr ;" LINE+
   v PROGRAM-END ;

\ The IProbeCell objects' lines: Text, by the object's data, frees the text
\ it is given and leaves in its place a new BSTR of it and "+" (0), or null
\ (1), or that new BSTR and fails E_FAIL (2).
: CELL-OBJECT ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v s" require src/lib/com-object.f" LINE+
   v s" require src/lib/com-variant.f" LINE+
   v s" require src/lib/ffi-callback.f" LINE+
   v s" require src/lib/task.f" LINE+
   v s" require src/lib/vector.f" LINE+
   v s" require tools/com-bind-spy.f" LINE+
   v s" CAST: UNKNOWN>N ( COM:unknown -- n )" LINE+
   v s" create CELL-VTBL 8 cells allot" LINE+
   v s" : PLUS ( ^ARENA:arena ^u8 -- )" LINE+
   v s"    {: w:^ p:^ :}" LINE+
   v s"    w ARENA:ALLOCATOR VEC:NEW-BYTES {: t:^ :}" LINE+
   v s\"    w p COM:FIELD>STR t VEC:APPEND  s\" +\" t VEC:APPEND" LINE+
   v s"    p COM:FREE-STR-FIELD" LINE+
   v s"    t VEC:BYTES p COM:STR>FIELD ;" LINE+
   v s" : TEXT-IMPL ( n ^u8 -- n )" LINE+
   v s"    {: this:n p:^ :}" LINE+
   v s"    this COM:OBJECT-DATA @ {: mode:n :}" LINE+
   v s"    mode 1 = if p COM:FREE-STR-FIELD 0 exit then" LINE+
   v s"    [: p PLUS ;] ARENA:WITH" LINE+
   v s"    mode 2 = if $80004005 else 0 then ;" LINE+
   v s" CALLBACK: ON-TEXT ( n ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' TEXT-IMPL ON-TEXT-BODY !" LINE+
   v s" : CELL-OBJ ( ^ARENA:arena n -- SCRIPTING:probe-cell )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    a CELL-VTBL BYTE-VIEW SCRIPTING:PROBE-CELL-IID 1 COM:OBJECT {: u:COM:unknown :}" LINE+
   v s"    mode u UNKNOWN>N COM:OBJECT-DATA !" LINE+
   v s"    a u SCRIPTING:>PROBE-CELL ;" LINE+ ;

\ A program that prints, after the spy's registration's HRESULT, what the
\ Text word of the file at `out` answers for "in" on each IProbeCell object,
\ called in an arena of its own, and the spy's live blocks against their
\ start once that arena is released; then the spy's revocation's HRESULT.
: CELL-CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v CELL-OBJECT
   v s" : SHOW ( option<str> -- )" LINE+
   v s"    MATCH option" LINE+
   v s\"       none OF s\" none\" type ENDOF" LINE+
   v s\"       some OF s\" some \" type type ENDOF" LINE+
   v s"    ;MATCH ;" LINE+
   v s" : TEXT ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    a mode CELL-OBJ {: c:SCRIPTING:probe-cell :}" LINE+
   v s\"    [: a c s\" in\" SCRIPTING:PROBE-CELL-TEXT SHOW ;] catch {: code:n :}" LINE+
   v s"    code 0= if exit then" LINE+
   v s\"    code COM:E-COM = if s\" E-COM \" else s\" no E-COM \" then type" LINE+
   v s"    COM:FAILURE drop 8 FMT:HEX-WIDTH$ type ;" LINE+
   v s" : COUNTED ( n -- )" LINE+
   v s"    {: mode:n :}" LINE+
   v s"    COM-BIND-SPY:LIVE @ {: start:n :}" LINE+
   v s"    [: mode TEXT ;] ARENA:WITH" LINE+
   v s\"    s\" , live \" type COM-BIND-SPY:LIVE @ start - FMT:INT$ type s\" ; \" type ;" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    CELL-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-TEXT TASK:CALLER-CONTEXT FFI-CB:ENTRY CELL-VTBL 7 cells + !" LINE+
   v s\"    s\" spy \" type a COM-BIND-SPY:REGISTER FMT:INT$ type s\" ; \" type" LINE+
   v s"    0 COUNTED 1 COUNTED 2 COUNTED" LINE+
   v s\"    s\" revoke \" type COM-BIND-SPY:REVOKE FMT:INT$ type cr ;" LINE+
   v PROGRAM-END ;

\ A line of the program: the offset of the type's field of the name as the
\ constant AT-NAME.
: OFFSET-LINE ( ^VEC:vector<u8> ^COM:type str -- )
   {: v:^ t:^ name:str :}
   t name OFFSET-OF FMT:INT$ v VEC:APPEND
   s"  constant AT-" v VEC:APPEND  v name LINE+ ;

\ The program's line naming the probe library's path, PROBE$.
: PROBE-LINE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: a:^ v:^ :}
   s\" : PROBE$ ( -- str ) s\" " v VEC:APPEND  a PROBE-PATH v VEC:APPEND
   v s\" \" ;" LINE+ ;

\ The program's lines naming ProbeRecord's size, RECORD-SIZE, its and
\ ProbeInner's fields' offsets, and the probe library's path, PROBE$.
: LAYOUT-LINES ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: a:^ v:^ :}
   a a PROBE-PATH COM:LOAD-TYPELIB {: lib:COM:unknown :}
   a  a lib s" ProbeRecord" COM:FIND-TYPE drop  COM:READ-TYPE {: t:^ :}
   a  a lib s" ProbeInner" COM:FIND-TYPE drop  COM:READ-TYPE {: u:^ :}
   t COM-TYPE:SIZE @ FMT:INT$ v VEC:APPEND  v s"  constant RECORD-SIZE" LINE+
   v t s" Text" OFFSET-LINE  v t s" Held" OFFSET-LINE
   v t s" Object" OFFSET-LINE  v t s" Inner" OFFSET-LINE
   v t s" Tiny" OFFSET-LINE  v t s" Small" OFFSET-LINE
   v t s" Whole" OFFSET-LINE  v t s" Tone" OFFSET-LINE
   v t s" Flag" OFFSET-LINE  v t s" Ratio" OFFSET-LINE
   v t s" Scale" OFFSET-LINE  v t s" Stamp" OFFSET-LINE
   v t s" Peer" OFFSET-LINE
   v u s" Number" OFFSET-LINE  v u s" Note" OFFSET-LINE
   a v PROBE-LINE ;

\ The IProbeRecords objects' lines, after CELL-OBJECT's and LAYOUT-LINES':
\ Records, by the object's data, answers a null array (0) or one of a record
\ holding text, a VARIANT of PEER, PEER as its interfaces, a nested record
\ and a number of each kind, and a zeroed record (1); Update adds one to
\ Whole, "+" to Text and Inner's Note, empties Held and nulls Object, then
\ succeeds (1) or fails E_FAIL (2).
: RECORDS-OBJECT ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v s" require src/lib/adt/nullable.f" LINE+
   v s" require src/lib/adt/option.f" LINE+
   v s" require src/lib/com-typelib.f" LINE+
   v s" require src/lib/float32.f" LINE+
   v s" CAST: ARRAY>N ( COM:array -- n )" LINE+
   v s" CAST: N>ARRAY ( n -- COM:array )" LINE+
   v s" CAST: N>UNKNOWN ( n -- COM:unknown )" LINE+
   v s" variable PEER" LINE+
   v s" variable RI" LINE+
   v s" create RECS-VTBL 5 cells allot" LINE+
   v s" : PEER@ ( -- COM:unknown ) PEER @ N>UNKNOWN ;" LINE+
   v s" : FILL-NATIVE ( ^n ^u8 ^COM:value -- )" LINE+
   v s"    {: k:^ p:^ x:^ :}" LINE+
   v s"    k @ 0<> if exit then" LINE+
   v s\"    s\" text\" p AT-TEXT + COM:STR>FIELD" LINE+
   v s"    x NULLABLE:SOME p AT-HELD + COM:VARIANT>FIELD" LINE+
   v s"    PEER@ p AT-OBJECT + COM:UNKNOWN>FIELD" LINE+
   v s"    5 p AT-INNER + AT-NUMBER + LE:U32!" LINE+
   v s\"    s\" inner\" p AT-INNER + AT-NOTE + COM:STR>FIELD" LINE+
   v s"    -5 >U8 p AT-TINY + c!" LINE+
   v s"    -300 p AT-SMALL + LE:U16!" LINE+
   v s"    70000 p AT-WHOLE + LE:U32!" LINE+
   v s"    1 p AT-TONE + LE:U32!" LINE+
   v s"    -1 p AT-FLAG + LE:U16!" LINE+
   v s"    0.5 F32:NARROW p AT-RATIO + LE:U32!" LINE+
   v s"    2.25 IEEE754:F64>BITS p AT-SCALE + LE:U64!" LINE+
   v s"    45000.5 IEEE754:F64>BITS p AT-STAMP + LE:U64!" LINE+
   v s"    PEER@ p AT-PEER + COM:UNKNOWN>FIELD ;" LINE+
   v s" : MAKE-RECORDS ( ^ARENA:arena ^u8 -- )" LINE+
   v s"    {: a:^ out:^ :}" LINE+
   v s"    a COM:VARIANT {: x:^ :}" LINE+
   v s"    PEER@ COM:VT-UNKNOWN x COM:UNKNOWN>VARIANT" LINE+
   v s"    a ARENA:ALLOCATOR 2 [type] n VEC:NEW-N {: v:^ :}" LINE+
   v s"    1 v 1 VEC:AT !" LINE+
   v s"    a COM:ARRAY-SLOT {: slot:^ :}" LINE+
   v s"    RI @ N>UNKNOWN v RECORD-SIZE [: x FILL-NATIVE ;] slot COM:>RECORDS" LINE+
   v s"    slot @ ARRAY>N out LE:U64!" LINE+
   v s"    0 N>ARRAY slot ! ;" LINE+
   v s" : RECORDS-IMPL ( n ^u8 -- n )" LINE+
   v s"    {: this:n out:^ :}" LINE+
   v s"    0 out LE:U64!" LINE+
   v s"    this COM:OBJECT-DATA @ 0= if 0 exit then" LINE+
   v s"    [: out MAKE-RECORDS ;] ARENA:WITH" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-RECORDS ( n ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' RECORDS-IMPL ON-RECORDS-BODY !" LINE+
   v s" : BUMP-RECORD ( ^ARENA:arena ^u8 -- )" LINE+
   v s"    {: w:^ p:^ :}" LINE+
   v s"    p AT-WHOLE + LE:S32@ 1+ p AT-WHOLE + LE:U32!" LINE+
   v s"    w p AT-TEXT + PLUS" LINE+
   v s"    w p AT-INNER + AT-NOTE + PLUS" LINE+
   v s"    p AT-HELD + COM:CLEAR-VARIANT-FIELD" LINE+
   v s"    p AT-OBJECT + COM:RELEASE-UNKNOWN-FIELD ;" LINE+
   v s" : UPDATE-IMPL ( n ^u8 -- n )" LINE+
   v s"    {: this:n p:^ :}" LINE+
   v s"    [: p BUMP-RECORD ;] ARENA:WITH" LINE+
   v s"    this COM:OBJECT-DATA @ 2 = if $80004005 else 0 then ;" LINE+
   v s" CALLBACK: ON-UPDATE ( n ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' UPDATE-IMPL ON-UPDATE-BODY !" LINE+
   v s" : RECS-OBJ ( ^ARENA:arena n -- SCRIPTING:probe-records )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    a RECS-VTBL BYTE-VIEW SCRIPTING:PROBE-RECORDS-IID 1 COM:OBJECT {: u:COM:unknown :}" LINE+
   v s"    mode u UNKNOWN>N COM:OBJECT-DATA !" LINE+
   v s"    a u SCRIPTING:>PROBE-RECORDS ;" LINE+ ;

\ The lines calling the Records and Update words of the file the program
\ includes, each in an arena of its own: printing the records Records
\ answers, or none, and the record Update was given, after E-COM and its
\ HRESULT for a failure; then the spy's live blocks and PEER's references
\ against their start once that arena is released.
: RECORDS-CALLER ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v s" : PEER-REFS ( ^ARENA:arena -- n )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a PEER@ 8 0 COM:METHOD COM:DONE-N drop" LINE+
   v s"    a PEER@ 16 0 COM:METHOD COM:DONE-N ;" LINE+
   v s" : INT. ( n -- ) FMT:INT$ type space ;" LINE+
   v s" : REAL. ( r -- ) 2 FMT:F.N space ;" LINE+
   v s" : OPT. ( option<str> -- )" LINE+
   v s"    MATCH option" LINE+
   v s\"       none OF s\" none \" type ENDOF" LINE+
   v s"       some OF type space ENDOF" LINE+
   v s"    ;MATCH ;" LINE+
   v s" : OBJ. ( COM:unknown -- )" LINE+
   v s"    {: u:COM:unknown :}" LINE+
   v s\"    u COM:NULL? if s\" null \" type exit then" LINE+
   v s\"    u COM:IDENTITY PEER@ COM:IDENTITY = if s\" peer \" else s\" other \" then type ;" LINE+
   v s" : HELD. ( ^ARENA:arena nullable<COM:value> -- )" LINE+
   v s"    {: a:^ h:nullable<COM:value> :}" LINE+
   v s"    h MATCH nullable" LINE+
   v s\"       none OF s\" none \" type ENDOF" LINE+
   v s"       some OF {: x:^ :} a x COM:VARIANT>UNKNOWN OBJ. ENDOF" LINE+
   v s"    ;MATCH ;" LINE+
   v s" : SHOW-RECORD ( ^ARENA:arena ^SCRIPTING:probe-record -- )" LINE+
   v s"    {: a:^ r:^ :}" LINE+
   v s"    r SCRIPTING-PROBE--RECORD:TINY @ INT." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:SMALL @ INT." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:WHOLE @ INT." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:TONE @ INT." LINE+
   v s\"    r SCRIPTING-PROBE--RECORD:FLAG @ if s\" T \" else s\" F \" then type" LINE+
   v s"    r SCRIPTING-PROBE--RECORD:RATIO @ REAL." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:SCALE @ REAL." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:STAMP @ REAL." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:TEXT @ OPT." LINE+
   v s"    a r SCRIPTING-PROBE--RECORD:HELD @ HELD." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:OBJECT @ OBJ." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:PEER @ SCRIPTING:PROBE-CELL>UNKNOWN OBJ." LINE+
   v s"    r SCRIPTING-PROBE--RECORD:INNER {: in:^ :}" LINE+
   v s"    in SCRIPTING-PROBE--INNER:NUMBER @ INT." LINE+
   v s"    in SCRIPTING-PROBE--INNER:NOTE @ OPT. ;" LINE+
   v s" ARENA RECS SCRIPTING:probe-record" LINE+
   v s" : FILL-RECORD ( ^ARENA:arena ^SCRIPTING:probe-record -- )" LINE+
   v s"    {: a:^ r:^ :}" LINE+
   v s"    -7 r SCRIPTING-PROBE--RECORD:TINY !" LINE+
   v s"    1234 r SCRIPTING-PROBE--RECORD:SMALL !" LINE+
   v s"    41 r SCRIPTING-PROBE--RECORD:WHOLE !" LINE+
   v s"    1 r SCRIPTING-PROBE--RECORD:TONE !" LINE+
   v s"    true r SCRIPTING-PROBE--RECORD:FLAG !" LINE+
   v s"    1.5 r SCRIPTING-PROBE--RECORD:RATIO !" LINE+
   v s"    -2.5 r SCRIPTING-PROBE--RECORD:SCALE !" LINE+
   v s"    45001.25 r SCRIPTING-PROBE--RECORD:STAMP !" LINE+
   v s\"    s\" in\" OPTION:SOME r SCRIPTING-PROBE--RECORD:TEXT !" LINE+
   v s"    a COM:VARIANT {: x:^ :}" LINE+
   v s"    PEER@ COM:VT-UNKNOWN x COM:UNKNOWN>VARIANT" LINE+
   v s"    x NULLABLE:SOME r SCRIPTING-PROBE--RECORD:HELD !" LINE+
   v s"    PEER@ r SCRIPTING-PROBE--RECORD:OBJECT !" LINE+
   v s"    a PEER@ SCRIPTING:>PROBE-CELL r SCRIPTING-PROBE--RECORD:PEER !" LINE+
   v s"    r SCRIPTING-PROBE--RECORD:INNER {: in:^ :}" LINE+
   v s"    3 in SCRIPTING-PROBE--INNER:NUMBER !" LINE+
   v s\"    s\" note\" OPTION:SOME in SCRIPTING-PROBE--INNER:NOTE ! ;" LINE+
   v s" : RECORDS-SCENE ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    a  a mode RECS-OBJ SCRIPTING:PROBE-RECORDS-RECORDS MATCH nullable" LINE+
   v s\"       none OF s\" none \" type ENDOF" LINE+
   v s"       some OF {: v:^ :}" LINE+
   v s"          v VEC:COUNT INT." LINE+
   v s\"          v VEC:COUNT 0 ?do a v i VEC:AT SHOW-RECORD s\" | \" type loop" LINE+
   v s"       ENDOF" LINE+
   v s"    ;MATCH ;" LINE+
   v s" : UPDATE-SCENE ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    a RECS-NEW {: r:^ :}" LINE+
   v s"    a r FILL-RECORD" LINE+
   v s"    [: a  a mode RECS-OBJ  r SCRIPTING:PROBE-RECORDS-UPDATE ;] catch {: code:n :}" LINE+
   v s"    code 0<> if" LINE+
   v s\"       code COM:E-COM = if s\" E-COM \" else s\" no E-COM \" then type" LINE+
   v s"       COM:FAILURE drop 8 FMT:HEX-WIDTH$ type space" LINE+
   v s"    then" LINE+
   v s"    a r SHOW-RECORD ;" LINE+
   v s" : SCENE ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ k:n :}" LINE+
   v s"    k 2 < if a k RECORDS-SCENE else a k 1- UPDATE-SCENE then ;" LINE+
   v s" : COUNTED ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ k:n :}" LINE+
   v s"    COM-BIND-SPY:LIVE @ {: start:n :}" LINE+
   v s"    a PEER-REFS {: refs:n :}" LINE+
   v s"    [: k SCENE ;] ARENA:WITH" LINE+
   v s\"    s\" live \" type COM-BIND-SPY:LIVE @ start - FMT:INT$ type" LINE+
   v s\"    s\" , refs \" type a PEER-REFS refs - FMT:INT$ type s\" ; \" type ;" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    CELL-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-TEXT TASK:CALLER-CONTEXT FFI-CB:ENTRY CELL-VTBL 7 cells + !" LINE+
   v s"    RECS-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-RECORDS TASK:CALLER-CONTEXT FFI-CB:ENTRY RECS-VTBL 3 cells + !" LINE+
   v s"    ON-UPDATE TASK:CALLER-CONTEXT FFI-CB:ENTRY RECS-VTBL 4 cells + !" LINE+
   v s"    a 0 CELL-OBJ SCRIPTING:PROBE-CELL>UNKNOWN UNKNOWN>N PEER !" LINE+
   v s"    8 0 ?do a PEER@ COM:RETAIN drop loop" LINE+
   v s"    a PROBE$ COM:LOAD-TYPELIB {: lib:COM:unknown :}" LINE+
   v s\"    a lib s\" ProbeRecord\" COM:FIND-TYPE drop {: ti:COM:unknown :}" LINE+
   v s"    a ti COM:RECORD-INFO UNKNOWN>N RI !" LINE+
   v s\"    s\" spy \" type a COM-BIND-SPY:REGISTER FMT:INT$ type s\" ; \" type" LINE+
   v s"    a 0 COUNTED a 1 COUNTED a 2 COUNTED a 3 COUNTED" LINE+
   v s\"    s\" revoke \" type COM-BIND-SPY:REVOKE FMT:INT$ type cr ;" LINE+ ;

\ A program printing, after the spy's registration's HRESULT, what
\ RECORDS-CALLER prints for a null array, the records, an Update that
\ succeeds and one that fails; then the spy's revocation's HRESULT.
: RECORDS-CALLER$ ( ^ARENA:arena str -- str )
   {: a:^ out:str :}
   a out PROGRAM {: v:^ :}
   v CELL-OBJECT
   v s" require src/lib/ieee754.f" LINE+
   v s" require src/lib/le.f" LINE+
   a v LAYOUT-LINES
   v RECORDS-OBJECT
   v RECORDS-CALLER
   v PROGRAM-END ;

\ Binds the manifest's text from the library to `out`, stripping I, and
\ checks the file holds `sig`.
: BOUND ( CMD:command ^ARENA:arena str str str str -- CMD:command )
   {: a:^ lib:str text:str out:str sig:str :}
   a s" com-bind-case.members" TMP-PATH {: manifest:str :}
   manifest text FS:WRITE-ALL
   lib manifest s" I" out BIND-RUN 0 T=
   a out FILE$ sig STR:CONTAINS? TTRUE
   manifest FS:REMOVE-FILE ;

\ Loads the program text from the tree's root and checks it prints `want`,
\ showing what it printed beside `want` when it does not; then removes it
\ and the file at `out` it includes.
: PRINTS ( CMD:command ^ARENA:arena str str str -- CMD:command )
   {: a:^ out:str text:str want:str :}
   a s" com-bind-call.f" TMP-PATH {: prog:str :}
   prog text FS:WRITE-ALL
   prog LOAD-RUN {: rc:n :}
   CMD:OUT$ want STR:CONTAINS? {: printed:bool :}
   printed TTRUE
   printed 0= if
      s" expected: " type want type cr
      s" printed:  " type CMD:OUT$ type cr
   then
   rc 0 T=
   rc 0<> if CMD:ERR$ type cr then
   out FS:EXISTS? if out FS:REMOVE-FILE then
   prog FS:REMOVE-FILE ;

\ ClientToWindow's [in, out] int* x and y: a WebBrowser control no window
\ holds answers the point it takes.
: TEST-CALL ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" an [in, out] int is taken and answered" T-LABEL
   a IEFRAME s\" IWebBrowser2.ClientToWindow\n" out
   s" WEB-BROWSER2-CLIENT-TO-WINDOW ( ^ARENA:arena web-browser2 n n -- n n )"
   BOUND
   s" the word called answers the numbers it took" T-LABEL
   a out  a out CALLER$  s" answers 10 -20" PRINTS ;

\ IProbeStep.Next's [in, out] long* and double*, on an object whose Next
\ writes values other than those it takes.
: TEST-WRITTEN ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" an [in, out] long and double are taken and answered" T-LABEL
   a a PROBE-PATH s\" IProbeStep.Next\n" out
   s" PROBE-STEP-NEXT ( ^ARENA:arena probe-step n r -- n r )" BOUND
   s" the word called answers the numbers the member wrote" T-LABEL
   a out  a out STEP-CALLER$  s" answers 42 3.00" PRINTS ;

\ IProbeStep.Bump's [in] long* beside an [out, retval] long*, on an object
\ whose Bump writes a number other than the one it reads, and answers a third.
: TEST-BY-REF ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" an [in] long* is taken as the caller's bytes" T-LABEL
   a a PROBE-PATH s\" IProbeStep.Bump\n" out
   s" PROBE-STEP-BUMP ( ^ARENA:arena probe-step ^u8 -- n )" BOUND
   s" the word answers the [retval]; the member writes the caller's bytes" T-LABEL
   a out  a out REF-CALLER$  s" answers 48 141" PRINTS ;

\ IProbeStep.Bump failing E_FAIL with an error object set: the word takes the
\ description only from the object that vouches for IProbeStep's IID.
: TEST-VOUCHED ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" the probe's member ends with IProbeStep's IID and COM:DONE-OF" T-LABEL
   a a PROBE-PATH s\" IProbeStep.Bump\n" out
   s" PROBE-STEP-IID COM:DONE-OF" BOUND
   s" a member failing E_FAIL through an object vouching for its interface takes the description" T-LABEL
   a out  a out RAISE-CALLER$  s" vouching E-COM 80004005 some vouched;" PRINTS
   s" a member failing E_FAIL through an object not answering ISupportErrorInfo takes none" T-LABEL
   CMD:OUT$ s" mute E-COM 80004005 none;" STR:CONTAINS? TTRUE ;

\ IFileSystem3.BuildPath bound with --bstr-option: its [retval] BSTR is
\ option<str>, its BSTR in-parameters str, and the file requires option.f.
: TEST-BSTR-OPTION ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.members" TMP-PATH {: manifest:str :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   manifest s\" IFileSystem3.BuildPath\n" FS:WRITE-ALL
   SCRRUN manifest s" I" out OPTION-RUN
   s" the tool writes a manifest with --bstr-option" T-LABEL 0 T=
   a out FILE$ {: text:str :}
   manifest FS:REMOVE-FILE
   s" with --bstr-option an [out] BSTR is option<str>, an in-parameter str" T-LABEL
   text s" FILE-SYSTEM3-BUILD-PATH ( ^ARENA:arena file-system3 str str -- option<str> )"
   STR:CONTAINS? TTRUE
   s" with --bstr-option BSTR@ reads through COM:BSTR>?" T-LABEL
   text s" : BSTR@ ( ^ARENA:arena ^n -- option<str> ) @ COM:BSTR>? ;" STR:CONTAINS? TTRUE
   s" with --bstr-option the file requires option.f after its other requires" T-LABEL
   text s\" require src/lib/le.f\nrequire src/lib/adt/option.f\n\npackage SCRIPTING"
   STR:CONTAINS? TTRUE
   s" the BuildPath word with --bstr-option answers some text" T-LABEL
   a out  a out OPTION-CALLER$  s" answers some a\b" PRINTS ;

\ IProbeCell.Text's [in, out] BSTR*, bound with --bstr-option, called on
\ objects whose Text replaces the text, nulls it, and replaces it and fails.
: TEST-CELL-TEXT ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.members" TMP-PATH {: manifest:str :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   manifest s\" IProbeCell.Text\n" FS:WRITE-ALL
   a PROBE-PATH manifest s" I" out OPTION-RUN
   s" the tool binds an [in, out] BSTR with --bstr-option" T-LABEL 0 T=
   manifest FS:REMOVE-FILE
   s" with --bstr-option an [in, out] BSTR is taken as str, answered as option<str>" T-LABEL
   a out FILE$
   s" PROBE-CELL-TEXT ( ^ARENA:arena probe-cell str -- option<str> )" STR:CONTAINS? TTRUE
   s" Text answers some for a replaced BSTR, none for a null one, E-COM for E_FAIL; each BSTR is freed" T-LABEL
   a out  a out CELL-CALLER$
   s" spy 0; some in+, live 0; none, live 0; E-COM 80004005, live 0; revoke 0" PRINTS ;

\ IWebBrowser2.ExecWB's last parameter is an [in, out, optional] VARIANT*.
: TEST-IN-OUT ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   s" an [in, out] VARIANT is taken as the caller's value, not answered" T-LABEL
   a IEFRAME s\" IWebBrowser2.ExecWB\n" s" I"
   s" WEB-BROWSER2-EXEC-WB ( ^ARENA:arena web-browser2 n n ^COM:value ^COM:value -- )"
   WRITES
   a TEST-CALL
   a TEST-WRITTEN
   a TEST-BY-REF
   s" an [in, out] BSTR is taken as str and answered from its cell, and the file loads" T-LABEL
   a a PROBE-PATH s\" IProbeCell.Text\n" s" I"
   s\" : PROBE-CELL-TEXT ( ^ARENA:arena probe-cell str -- str )\n   {: a:^ obj:probe-cell p1:str :}\n   a p1 BSTR-CELL {: c1:^ :}\n   a obj PROBE-CELL>UNKNOWN 56 1 COM:METHOD\n   c1 FFI:>CELL COM:PASS\n   PROBE-CELL-IID COM:DONE-OF\n   a c1 COM:FIELD>STR ;\n"
   WRITES
   a TEST-CELL-TEXT ;

\ IProbeRecords' Records, an [out] array of ProbeRecord, and Update, an
\ [in, out] ProbeRecord, bound with --bstr-option and called through
\ RECORDS-CALLER$; without --bstr-option a record's BSTR field is str.
: TEST-RECORD-MEMBERS ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.members" TMP-PATH {: manifest:str :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" without --bstr-option a record's BSTR field is str, and the file loads" T-LABEL
   a a PROBE-PATH s\" IProbeRecords.Update\n" s" I"
   s\" STRUCTURE probe-record DERIVE addr\n   FIELD text str\n" WRITES
   manifest s\" IProbeCell.Text\nIProbeRecords.Records\nIProbeRecords.Update\n" FS:WRITE-ALL
   a PROBE-PATH manifest s" I" out OPTION-RUN
   s" the tool binds an [out] array of records and an [in, out] record" T-LABEL 0 T=
   manifest FS:REMOVE-FILE
   s" an [out] array of records is answered as a nullable vector of its structure" T-LABEL
   a out FILE$
   s" PROBE-RECORDS-RECORDS ( ^ARENA:arena probe-records -- nullable<VEC:vector<probe-record>> )"
   STR:CONTAINS? TTRUE
   s" an [in, out] record is taken as the caller's structure and not answered" T-LABEL
   a out FILE$
   s" PROBE-RECORDS-UPDATE ( ^ARENA:arena probe-records ^probe-record -- )"
   STR:CONTAINS? TTRUE
   s" Records answers none and each field of each record; Update writes the record back on success only; each BSTR and reference is given back" T-LABEL
   a out  a out RECORDS-CALLER$
   s" spy 0; none live 0, refs 0; 2 -5 -300 70000 1 T 0.50 2.25 45000.50 text peer peer peer 5 inner | 0 0 0 0 F 0.00 0.00 0.00 none none null null 0 none | live 0, refs 0; -7 1234 42 1 T 1.50 -2.50 45001.25 in+ none null peer 3 note+ live 0, refs 0; E-COM 80004005 -7 1234 41 1 T 1.50 -2.50 45001.25 in peer peer peer 3 note live 0, refs 0; revoke 0"
   PRINTS ;

\ IProbeRecords' Take, an [in] array of ProbeRecord, and Swap, an [in, out]
\ one: each written taking a nullable vector into an array slot through
\ ProbeRecord's `S!`, which finds its IRecordInfo by the probe library's
\ LIBID and ProbeRecord's GUID, Swap answering the array the member left;
\ Swap's file has no `-CLEAR!` of ProbeRecord or ProbeInner, whose records
\ SafeArrayDestroy gives back; each file loads. Bare, an [in] array of
\ ProbeBare, which has no GUID, is rejected; so are Sized and Tagged, whose
\ record's field STRUCTURE reserves.
: TEST-RECORDS-IN ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" an [in] array of records is taken as a nullable vector and passed as the array its slot holds, and the file loads" T-LABEL
   a a PROBE-PATH s\" IProbeRecords.Take\n" s" I"
   s\" : PROBE-RECORDS-TAKE ( ^ARENA:arena probe-records nullable<VEC:vector<probe-record>> -- )\n   {: a:^ obj:probe-records p1:nullable<VEC:vector<probe-record>> :}\n   a COM:ARRAY-SLOT {: c1:^ :}\n   a p1 c1 PROBE-RECORD-RECORDS!\n   a obj PROBE-RECORDS>UNKNOWN 40 1 COM:METHOD\n   c1 ARRAY@ ARRAY>N COM:PASS\n   PROBE-RECORDS-IID COM:DONE-OF ;\n"
   WRITES
   s" an [in, out] array of records is taken and answered as a nullable vector" T-LABEL
   a a PROBE-PATH s\" IProbeRecords.Swap\n" out
   s\" : PROBE-RECORDS-SWAP ( ^ARENA:arena probe-records nullable<VEC:vector<probe-record>> -- nullable<VEC:vector<probe-record>> )\n   {: a:^ obj:probe-records p1:nullable<VEC:vector<probe-record>> :}\n   a COM:ARRAY-SLOT {: c1:^ :}\n   a p1 c1 PROBE-RECORD-RECORDS!\n   a obj PROBE-RECORDS>UNKNOWN 48 1 COM:METHOD\n   c1 FFI:>CELL COM:PASS\n   PROBE-RECORDS-IID COM:DONE-OF\n   a c1 ARRAY@ "
   BOUND
   a out FILE$ {: text:str :}
   s" Swap answers the array its slot holds through RECORDS>" T-LABEL
   text s\" [type] probe-record [: PROBE-RECORD-RECORD@ ;] COM:RECORDS> ;\n" STR:CONTAINS? TTRUE
   s" the file requires com-typelib.f and holds the library's LIBID and ProbeRecord's GUID" T-LABEL
   text s\" require src/lib/com-variant.f\nrequire src/lib/com-typelib.f\n" STR:CONTAINS?
   text s\" GUID: LIBID# {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F40}\nGUID: PROBE-RECORD-RECORD# {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F51}\n" STR:CONTAINS? and
   TTRUE
   s" ProbeRecord's S! finds its IRecordInfo by them and fills the slot through >RECORDS" T-LABEL
   text s\" PROBE-RECORD-RECORD# COM:REGISTERED-RECORD-INFO swap\n" STR:CONTAINS?
   text s\" [: PROBE-RECORD-RECORD! ;] out COM:>RECORDS\n" STR:CONTAINS? and TTRUE
   s" no record an array going in holds gets a -CLEAR!, as SafeArrayDestroy gives back its records" T-LABEL
   text s" -RECORD-CLEAR!" STR:CONTAINS? TFALSE
   s" the file with an [in, out] array of records loads" T-LABEL
   a out s" PROBE-RECORDS-SWAP" LOADS
   s" an array going in of a record with no GUID is rejected naming the member and the record" T-LABEL
   a a PROBE-PATH s\" IProbeRecords.Bare\n" s" I" 65
   s" :1: `IProbeRecords.Bare` takes an array of record ProbeBare, which has no GUID" REJECTS
   s" a record field named Bytes, a tail DERIVE addr makes, is rejected naming it" T-LABEL
   a a PROBE-PATH s\" IProbeRecords.Sized\n" s" I" 65
   s" :1: `IProbeRecords.Sized` writes record field `ProbeSized.Bytes` as `bytes`, a field name STRUCTURE reserves" REJECTS
   s" a record field named Tag, a word a declaration makes, is rejected naming it" T-LABEL
   a a PROBE-PATH s\" IProbeRecords.Tagged\n" s" I" 65
   s" :1: `IProbeRecords.Tagged` writes record field `ProbeTagged.Tag` as `tag`, a field name STRUCTURE reserves" REJECTS ;

\ The lines of IProbeBody, IProbeFace and IProbeSurface objects, after
\ PROBE-LINE's. A body's GetFaces, by its data, leaves VT_EMPTY (0), a long
\ (1) or, for the VARTYPE its data is, an array of that VARTYPE holding FACE
\ and a null; its Touch answers 7. A face answers QueryInterface for IDispatch
\ alone, and for IProbeFace too when made with 2 IIDs; its GetSurface, by its
\ data, answers SURF (0) or null (1) or fails E_FAIL (3), and its Invoke
\ leaves the result VT_EMPTY (2). A surface answers IDispatch alone; its Grow
\ adds one to count and answers 2.5, and its Offset answers 1.5 with, by its
\ data, a null and false (0) or FACE and true (-1). Both Invokes are
\ DispInvoke with the probe library's interface.
: ANSWER-OBJECTS ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v s" require src/lib/adt/nullable.f" LINE+
   v s" require src/lib/com-object.f" LINE+
   v s" require src/lib/com-typelib.f" LINE+
   v s" require src/lib/com-variant.f" LINE+
   v s" require src/lib/ffi-abi.f" LINE+
   v s" require src/lib/ffi-callback.f" LINE+
   v s" require src/lib/ieee754.f" LINE+
   v s" require src/lib/le.f" LINE+
   v s" require src/lib/task.f" LINE+
   v s" require src/lib/vector.f" LINE+
   v s" LIBRARY oleaut32.dll" LINE+
   v s" FUNCTION: DISP-INVOKE DispInvoke ( n n n n ^u8 ^u8 ^u8 ^u8 -- i32 ) ;FUNCTION" LINE+
   v s" GUID: IDISPATCH# {00020400-0000-0000-C000-000000000046}" LINE+
   v s" CAST: UNKNOWN>N ( COM:unknown -- n )" LINE+
   v s" CAST: N>UNKNOWN ( n -- COM:unknown )" LINE+
   v s" create BODY-VTBL 6 cells allot" LINE+
   v s" create FACE-VTBL 9 cells allot" LINE+
   v s" create SURF-VTBL 15 cells allot" LINE+
   v s" create FACE-IIDS 32 allot" LINE+
   v s" variable FACE" LINE+
   v s" variable SURF" LINE+
   v s" variable FACE-INFO" LINE+
   v s" variable SURF-INFO" LINE+
   v s" : GROW-IMPL ( n ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n count:^ size:^ :}" LINE+
   v s"    count LE:S32@ 1+ count LE:U32!" LINE+
   v s"    2.5 IEEE754:F64>BITS size LE:U64!" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-GROW ( n ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' GROW-IMPL ON-GROW-BODY !" LINE+
   v s" : OFFSET-IMPL ( n ^u8 ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n base:^ sense:^ size:^ :}" LINE+
   v s"    0 base LE:U64!" LINE+
   v s"    this COM:OBJECT-DATA @ {: held:n :}" LINE+
   v s"    held 0<> if FACE @ N>UNKNOWN base COM:UNKNOWN>FIELD then" LINE+
   v s"    held sense LE:U16!" LINE+
   v s"    1.5 IEEE754:F64>BITS size LE:U64!" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-OFFSET ( n ^u8 ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' OFFSET-IMPL ON-OFFSET-BODY !" LINE+
   v s" : SURFACE-IMPL ( n ^u8 -- n )" LINE+
   v s"    {: this:n out:^ :}" LINE+
   v s"    0 out LE:U64!" LINE+
   v s"    this COM:OBJECT-DATA @ {: mode:n :}" LINE+
   v s"    mode 3 = if $80004005 exit then" LINE+
   v s"    mode 0= if SURF @ N>UNKNOWN out COM:UNKNOWN>FIELD then" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-SURFACE ( n ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' SURFACE-IMPL ON-SURFACE-BODY !" LINE+
   v s" : SURF-INVOKE ( n n ^u8 n n ^u8 ^u8 ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n id:n riid:^ lcid:n flags:n args:^ result:^ info:^ bad:^ :}" LINE+
   v s"    this SURF-INFO @ id flags args result info bad DISP-INVOKE ;" LINE+
   v s" CALLBACK: ON-SURF-INVOKE ( n n ^u8 n n ^u8 ^u8 ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' SURF-INVOKE ON-SURF-INVOKE-BODY !" LINE+
   v s" : FACE-INVOKE ( n n ^u8 n n ^u8 ^u8 ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n id:n riid:^ lcid:n flags:n args:^ result:^ info:^ bad:^ :}" LINE+
   v s"    this COM:OBJECT-DATA @ 2 = if 0 exit then" LINE+
   v s"    this FACE-INFO @ id flags args result info bad DISP-INVOKE ;" LINE+
   v s" CALLBACK: ON-FACE-INVOKE ( n n ^u8 n n ^u8 ^u8 ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' FACE-INVOKE ON-FACE-INVOKE-BODY !" LINE+
   v s" : FACES ( ^ARENA:arena ^u8 n -- )" LINE+
   v s"    {: a:^ out:^ vt:n :}" LINE+
   v s"    a COM:VARIANT {: x:^ :}" LINE+
   v s"    FACE @ N>UNKNOWN vt x COM:UNKNOWN>VARIANT" LINE+
   v s"    a vt 2 COM:NEW-ARRAY {: arr:COM:array :}" LINE+
   v s"    x arr 0 COM:VARIANT>ELEMENT" LINE+
   v s"    a COM:VARIANT {: y:^ :}" LINE+
   v s"    arr y COM:ARRAY>VARIANT" LINE+
   v s"    y NULLABLE:SOME out COM:VARIANT>FIELD ;" LINE+
   v s" : FACES-IMPL ( n ^u8 -- n )" LINE+
   v s"    {: this:n out:^ :}" LINE+
   v s"    this COM:OBJECT-DATA @ {: mode:n :}" LINE+
   v s"    mode 0= if 0 exit then" LINE+
   v s"    mode 1 = if COM:VT-I4 out LE:U16! 0 exit then" LINE+
   v s"    [: out mode FACES ;] ARENA:WITH" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-FACES ( n ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' FACES-IMPL ON-FACES-BODY !" LINE+
   v s" : TOUCH-IMPL ( n ^u8 ^u8 -- n )" LINE+
   v s"    {: this:n facet:^ total:^ :}" LINE+
   v s"    7 total LE:U32!" LINE+
   v s"    0 ;" LINE+
   v s" CALLBACK: ON-TOUCH ( n ^u8 ^u8 -- u32 ) $8000FFFF FALLBACK ;CALLBACK" LINE+
   v s" ' TOUCH-IMPL ON-TOUCH-BODY !" LINE+
   v s" : BODY-OF ( ^ARENA:arena n -- SCRIPTING:probe-body )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    a BODY-VTBL BYTE-VIEW SCRIPTING:PROBE-BODY-IID 1 COM:OBJECT {: u:COM:unknown :}" LINE+
   v s"    mode u UNKNOWN>N COM:OBJECT-DATA !" LINE+
   v s"    a u SCRIPTING:>PROBE-BODY ;" LINE+
   v s" : FACE-OF ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ iids:n :}" LINE+
   v s"    a FACE-VTBL BYTE-VIEW FACE-IIDS BYTE-VIEW iids COM:OBJECT UNKNOWN>N {: obj:n :}" LINE+
   v s"    0 obj COM:OBJECT-DATA !" LINE+
   v s"    obj FACE ! ;" LINE+
   v s" : INFO-OF ( ^ARENA:arena str -- n )" LINE+
   v s"    {: a:^ name:str :}" LINE+
   v s"    a a PROBE$ COM:LOAD-TYPELIB name COM:FIND-TYPE drop UNKNOWN>N ;" LINE+
   v s" : OBJECTS ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    BODY-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-FACES TASK:CALLER-CONTEXT FFI-CB:ENTRY BODY-VTBL 3 cells + !" LINE+
   v s"    ON-TOUCH TASK:CALLER-CONTEXT FFI-CB:ENTRY BODY-VTBL 5 cells + !" LINE+
   v s"    FACE-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-FACE-INVOKE TASK:CALLER-CONTEXT FFI-CB:ENTRY FACE-VTBL 6 cells + !" LINE+
   v s"    ON-SURFACE TASK:CALLER-CONTEXT FFI-CB:ENTRY FACE-VTBL 7 cells + !" LINE+
   v s"    SURF-VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES" LINE+
   v s"    ON-SURF-INVOKE TASK:CALLER-CONTEXT FFI-CB:ENTRY SURF-VTBL 6 cells + !" LINE+
   v s"    ON-GROW TASK:CALLER-CONTEXT FFI-CB:ENTRY SURF-VTBL 7 cells + !" LINE+
   v s"    ON-OFFSET TASK:CALLER-CONTEXT FFI-CB:ENTRY SURF-VTBL 14 cells + !" LINE+
   v s"    IDISPATCH# FACE-IIDS BYTE-VIEW 16 BYTE-COPY" LINE+
   v s"    SCRIPTING:PROBE-FACE-IID FACE-IIDS BYTE-VIEW 16 + 16 BYTE-COPY" LINE+
   v s\"    a s\" IProbeFace\" INFO-OF FACE-INFO !" LINE+
   v s\"    a s\" IProbeSurface\" INFO-OF SURF-INFO !" LINE+
   v s"    a 1 FACE-OF" LINE+
   v s"    a SURF-VTBL BYTE-VIEW IDISPATCH# 1 COM:OBJECT UNKNOWN>N SURF ! ;" LINE+ ;

\ A program printing what the file at `out` answers: GetFaces' count or
\ error for VT_EMPTY, an array of objects, a long and an array of VT_UNKNOWN;
\ then through the first face GetFaces answers, by FACE's data 0 to 3, its
\ surface's Grow of 41, or null or the error, and through the null face the
\ error; then Touch of the first face, answering IDispatch alone, then
\ IProbeFace too; then its surface's Offset with a null and with FACE.
: ANSWER-CALLER$ ( ^ARENA:arena str -- str )
   {: a:^ out:str :}
   a out PROGRAM {: v:^ :}
   a v PROBE-LINE
   v ANSWER-OBJECTS
   v s\" : INT. ( n -- ) FMT:INT$ type s\" ; \" type ;" LINE+
   v s" : ENDED ( n -- )" LINE+
   v s"    {: code:n :}" LINE+
   v s"    code 0= if exit then" LINE+
   v s\"    code COM:E-VARIANT = if s\" E-VARIANT; \" type exit then" LINE+
   v s\"    code COM:E-COM = if COM:FAILURE drop 8 FMT:HEX-WIDTH$ type s\" ; \" type exit then" LINE+
   v s\"    s\" other code; \" type ;" LINE+
   v s" : FACES-SCENE ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ mode:n :}" LINE+
   v s"    [: a a mode BODY-OF SCRIPTING:PROBE-BODY-GET-FACES VEC:COUNT INT. ;] catch ENDED ;" LINE+
   v s" : ANSWERED ( ^ARENA:arena n -- SCRIPTING:probe-face )" LINE+
   v s"    {: a:^ i:n :}" LINE+
   v s"    a a COM:VT-DISPATCH BODY-OF SCRIPTING:PROBE-BODY-GET-FACES i VEC:AT @ ;" LINE+
   v s" : GROWN ( ^ARENA:arena SCRIPTING:probe-face -- )" LINE+
   v s"    {: a:^ f:SCRIPTING:probe-face :}" LINE+
   v s"    a f SCRIPTING:PROBE-FACE-GET-SURFACE {: s:SCRIPTING:probe-surface :}" LINE+
   v s\"    s SCRIPTING:PROBE-SURFACE>UNKNOWN COM:NULL? if s\" null; \" type exit then" LINE+
   v s"    a s 41 SCRIPTING:PROBE-SURFACE-GROW {: size:r count:n :}" LINE+
   v s"    size 2 FMT:F.N space count INT. ;" LINE+
   v s" : FACE-SCENE ( ^ARENA:arena n n -- )" LINE+
   v s"    {: a:^ i:n mode:n :}" LINE+
   v s"    mode FACE @ COM:OBJECT-DATA !" LINE+
   v s"    [: a a i ANSWERED GROWN ;] catch ENDED ;" LINE+
   v s" : TOUCH-SCENE ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    [: a a 0 BODY-OF a 0 ANSWERED SCRIPTING:PROBE-BODY-TOUCH INT. ;] catch ENDED ;" LINE+
   v s" : OFFSET-SCENE ( ^ARENA:arena n -- )" LINE+
   v s"    {: a:^ held:n :}" LINE+
   v s"    held SURF @ COM:OBJECT-DATA !" LINE+
   v s"    a  a a 0 ANSWERED SCRIPTING:PROBE-FACE-GET-SURFACE" LINE+
   v s"    SCRIPTING:PROBE-SURFACE-OFFSET {: size:r base:COM:unknown sense:bool :}" LINE+
   v s"    size 2 FMT:F.N space" LINE+
   v s\"    base COM:NULL? if s\" null\" else" LINE+
   v s\"       base COM:IDENTITY FACE @ N>UNKNOWN COM:IDENTITY = if s\" face\" else s\" other\" then" LINE+
   v s"    then type" LINE+
   v s\"    sense if s\"  true; \" else s\"  false; \" then type ;" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a OBJECTS" LINE+
   v s\"    s\" faces \" type" LINE+
   v s"    a 0 FACES-SCENE a COM:VT-DISPATCH FACES-SCENE" LINE+
   v s"    a 1 FACES-SCENE a COM:VT-UNKNOWN FACES-SCENE" LINE+
   v s\"    s\" surface \" type" LINE+
   v s"    a 0 0 FACE-SCENE a 0 1 FACE-SCENE a 0 2 FACE-SCENE a 0 3 FACE-SCENE a 1 0 FACE-SCENE" LINE+
   v s\"    s\" touch \" type" LINE+
   v s"    a TOUCH-SCENE" LINE+
   v s"    a 2 FACE-OF" LINE+
   v s"    a TOUCH-SCENE" LINE+
   v s\"    s\" offset \" type" LINE+
   v s"    a 0 OFFSET-SCENE a -1 OFFSET-SCENE cr ;" LINE+
   v PROGRAM-END ;

\ IProbeBody.GetFaces, a VARIANT the library's IGetFaces types as IProbeFace,
\ and IProbeFace.GetSurface, an IDispatch its IGetSurface types as
\ IProbeSurface, stated by their lines and called.
: TEST-ANSWERS ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" a stated VARIANT is answered as a vector of the interface's type" T-LABEL
   a a PROBE-PATH
   s\" IProbeBody.GetFaces IProbeFace\nIProbeBody.Touch\nIProbeFace.GetSurface IProbeSurface\nIProbeSurface.Grow\nIProbeSurface.Offset\n"
   out s" PROBE-BODY-GET-FACES ( ^ARENA:arena probe-body -- ^VEC:vector<probe-face> )" BOUND
   a out FILE$ {: text:str :}
   s" a stated IDispatch is answered as the interface's type, its member called by number" T-LABEL
   text s\" : PROBE-FACE-GET-SURFACE ( ^ARENA:arena probe-face -- probe-surface )\n   {: a:^ obj:probe-face :}\n   a NEW-ARGS {: args:^ :}\n   a obj PROBE-FACE>UNKNOWN 1 READ# args COM:DISPATCH-CALL {: p1:^ :}\n   a p1 DISPATCH@ UNKNOWN>PROBE-SURFACE ;\n"
   STR:CONTAINS? TTRUE
   s" stated answers, their nulls and errors, the cast for a vtable word, and an [in, out] number and an [out] object, bool and real by number" T-LABEL
   a out  a out ANSWER-CALLER$
   s" faces 0; 2; E-VARIANT; E-VARIANT; surface 2.50 42; null; null; 80004005; 80004003; touch 80004002; 7; offset 1.50 null false; 1.50 face true;"
   PRINTS
   s" a record going in holds a stated interface's object cast, and the file loads" T-LABEL
   a a PROBE-PATH s\" IProbeBody.GetFaces IProbeFace\nIProbeBody.Keep\n" s" I"
   s\"   [: x SCRIPTING-PROBE--HOLDER:PIECE @ PROBE-FACE>UNKNOWN >PROBE-FACE\n      PROBE-FACE>UNKNOWN p COM:UNKNOWN>FIELD ;] ARENA:WITH ;\n"
   WRITES
   s" a put is called by number as a put, an enum member named Drop leaves its body alone, and the file loads" T-LABEL
   a a PROBE-PATH s\" IProbeFace.GetSurface IProbeSurface\nIProbeSurface.Fate\n" s" I"
   s\"   p1 COM:VT-I4 a args +ARG COM:N>VARIANT\n   a obj PROBE-SURFACE>UNKNOWN 9 COM:DISPATCH-PROPERTYPUT args COM:DISPATCH-CALL {: result:^ :} ;\n"
   WRITES
   s" an object answered by number of an interface called through its vtable is cast, and the file loads" T-LABEL
   a a PROBE-PATH s\" IProbeCell.Text\nIProbeFace.GetSurface IProbeSurface\nIProbeSurface.Owner\n" s" I"
   s\"  {: p1:^ :}\n   a a p1 OBJECT@ >PROBE-CELL ;\n" WRITES ;

\ The manifest's text from the probe library is rejected printing `want`.
: ANSWER-REJECTED ( CMD:command ^ARENA:arena str str -- CMD:command )
   {: a:^ text:str want:str :}
   a a PROBE-PATH text s" I" 65 want REJECTS ;

: TEST-ANSWER-REJECTIONS ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   s" a stated answer the library has no twin for is rejected" T-LABEL
   a s\" IProbeBody.GetOther IProbeFace\n"
   s" :1: `IProbeBody.GetOther IProbeFace` states an answer the library does not: IProbeBody has no member IGetOther"
   ANSWER-REJECTED
   s" a stated answer the twin types otherwise is rejected with the twin's type" T-LABEL
   a s\" IProbeBody.GetFaces IProbeSurface\n"
   s" :1: `IProbeBody.GetFaces IProbeSurface` states an answer the library does not: IProbeBody.IGetFaces answers VT_PTR to VT_USERDEFINED interface IProbeFace"
   ANSWER-REJECTED
   s" an answer stated of a member the library types is rejected" T-LABEL
   a s\" IProbeBody.Tally IProbeFace\n"
   s" :1: `IProbeBody.Tally IProbeFace` states an answer that is not an IDispatch or a VARIANT: IProbeBody.Tally answers VT_I4"
   ANSWER-REJECTED
   s" a stated interface not deriving from IDispatch is rejected" T-LABEL
   a s\" IProbeBody.GetCell IProbeCell\n"
   s" :1: `IProbeBody.GetCell IProbeCell` states an answer no member can be called on by its number: IProbeCell does not derive from IDispatch"
   ANSWER-REJECTED
   s" a line alike up to the blank with the one before it is rejected" T-LABEL
   a s\" IProbeBody.GetFaces\nIProbeBody.GetFaces IProbeFace\n"
   s" :2: `IProbeBody.GetFaces IProbeFace` does not follow the line before it in byte order"
   ANSWER-REJECTED
   s" a line with two blanks is rejected" T-LABEL
   a s\" IProbeBody.GetFaces  IProbeFace\n"
   s" :1: `IProbeBody.GetFaces  IProbeFace` is not Interface.Member" ANSWER-REJECTED
   s" a member of a stated interface taking a pointer to raw numbers is rejected" T-LABEL
   a s\" IProbeFace.GetSurface IProbeSurface\nIProbeSurface.Raw\n"
   s" :2: `IProbeSurface.Raw` cannot be called by its number, as a member of IProbeSurface, which a line names as an answer, is: it has a pointer to raw numbers"
   ANSWER-REJECTED
   s" a member of a stated interface taking a record is rejected" T-LABEL
   a s\" IProbeFace.GetSurface IProbeSurface\nIProbeSurface.Edit\n" s"  is: it has a record" ANSWER-REJECTED
   s" a member of a stated interface answering an array of records is rejected" T-LABEL
   a s\" IProbeFace.GetSurface IProbeSurface\nIProbeSurface.Edits\n" s"  is: it has an array of records" ANSWER-REJECTED
   s" a member of a stated interface answering an [out] array of VARIANTs is rejected" T-LABEL
   a s\" IProbeFace.GetSurface IProbeSurface\nIProbeSurface.Fill\n"
   s"  is: it has an [out] array of a type COM:REF>VARIANT does not take" ANSWER-REJECTED
   s" a putref of a stated interface is rejected" T-LABEL
   a s\" IProbeFace.GetSurface IProbeSurface\nIProbeSurface.Mark\n" s"  is: it is a putref" ANSWER-REJECTED ;

\ IFileSystem stripped of IFile is the type `system`, and FileAttribute's
\ System the constant SYSTEM.
: TEST-REPEATS ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   s" a type name and a word spelled alike are written, and the file loads" T-LABEL
   a SCRRUN s\" IFileSystem.BuildPath\nIFolder.Attributes\n" s" IFile"
   s" 4 constant SYSTEM" WRITES
   s" two words Habu reads as one are rejected naming both lines" T-LABEL
   a IEFRAME s\" IShellNameSpace.Root\nIShellNameSpace.SetRoot\n" s" I" 65
   s" :2: `IShellNameSpace.SetRoot` writes `SHELL-NAME-SPACE-SET-ROOT`" REJECTS
   s" the repeat's note names the first line" T-LABEL
   CMD:ERR$ s" as `SHELL-NAME-SPACE-SET-ROOT` for line 1: `IShellNameSpace.Root`"
   STR:CONTAINS? TTRUE ;

\ IProbeCell.Get reads a short with `and` and `xor`; ProbeMode's And is a
\ public AND written before it. Probe prefixes the coclass ProbeCell only.
: TEST-PROBE ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a PROBE-PATH {: lib:str :}
   s" an enum member named And leaves the bodies' words alone: the file loads" T-LABEL
   a lib s\" IProbeCell.Get\n" s" I" s" 1 constant AND" WRITES
   s" a coclass line writes the coclass's GUID as its CLSID, unstripped, after the IIDs, and the file loads" T-LABEL
   a lib s\" IProbeCell.Get\nProbeCell\n" s" Probe"
   s\" GUID: I-PROBE-CELL-IID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F41}\n\n\\ coclass ProbeCell\nGUID: PROBE-CELL-CLSID {5C4E2A10-8B3D-4F6E-9A21-7D0C3B5E1F43}\n"
   WRITES
   s" an enum of another library is rejected naming it" T-LABEL
   a lib s\" IProbeCell.Compare\n" s" I" 65
   s" :1: `IProbeCell.Compare` has a parameter of a type the library does not declare: enum CompareMethod"
   REJECTS
   s" an enum member whose constant is a keyword is rejected at its line" T-LABEL
   a lib s\" IProbeCell.Loop\n" s" I" 65
   s" :1: `IProbeCell.Loop` writes the constant for `Do` as `DO`, a keyword or a number" REJECTS
   s" an enum member whose constant reads as a number is rejected at its line" T-LABEL
   a lib s\" IProbeCell.Digit\n" s" I" 65
   s" :1: `IProbeCell.Digit` writes the constant for `_1` as `1`, a keyword or a number" REJECTS
   s" a --strip leaving a name Habu reserves is rejected at its line" T-LABEL
   a lib s\" IProbeCell.Get\n" s" IProbe" 65
   s" :1: `IProbeCell.Get` names interface `IProbeCell`, which strips to `cell`, a name Habu reserves" REJECTS
   lib FS:EXISTS? if lib FS:REMOVE-FILE then ;

\ The --cast word the hook file defines.
: HOOK ( -- str ) s" COM-BIND-HOOK:QUERY" ;

\ Writes at `path` a file defining HOOK, which prints the name it is given,
\ then casts through COM:QUERY.
: HOOK-FILE ( ^ARENA:arena str -- )
   {: a:^ path:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   v s" HB-TARGET-WINDOWS? ?TARGET" LINE+
   v s" require src/lib/com.f" LINE+
   v s" require src/lib/arena.f" LINE+
   v s" package COM-BIND-HOOK" LINE+
   v s" public" LINE+
   v s" : QUERY ( ^ARENA:arena COM:unknown ^u8 str -- COM:unknown )" LINE+
   v s"    {: a:^ u:COM:unknown iid:^ name:str :}" LINE+
   v s\"    s\" cast \" type name type cr" LINE+
   v s"    a u iid COM:QUERY ;" LINE+
   v s" ;package" LINE+
   path v VEC:BYTES FS:WRITE-ALL ;

\ The lines ending the head of a file the tool writes with the hook file at
\ `hook`: it is required after the other requires.
: HOOK-REQUIRE ( ^ARENA:arena str -- str )
   {: a:^ hook:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   v s" require src/lib/le.f" LINE+
   s" require " v VEC:APPEND  v hook LINE+
   v s" " LINE+
   v s" package SCRIPTING" LINE+
   v VEC:BYTES ;

\ A program that casts a FileSystemObject through the >FILE-SYSTEM3 of the
\ file at `out`.
: HOOK-CALLER$ ( ^ARENA:arena str -- str )
   PROGRAM {: v:^ :}
   v s" GUID: CALL-CLSID {0D43FE01-F093-11CF-8940-00A0C9054228}" LINE+
   v s" GUID: CALL-IID {00000000-0000-0000-C000-000000000046}" LINE+
   v s" : CALL-MEMBER ( ^ARENA:arena -- )" LINE+
   v s"    {: a:^ :}" LINE+
   v s"    a a CALL-CLSID CALL-IID COM:CREATE-INSTANCE" LINE+
   v s"    SCRIPTING:>FILE-SYSTEM3 drop" LINE+
   v s"    a COM:NULL SCRIPTING:>FOLDER SCRIPTING:FOLDER>UNKNOWN COM:NULL?" LINE+
   v s\"    if s\" null folder\" type cr then ;" LINE+
   v PROGRAM-END ;

\ The fixture's manifest bound with --cast: each cast calls the hook with
\ the interface's name in place of COM:QUERY, the file requires the hook's
\ file, and a cast reaches the hook.
: TEST-CAST ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-hook.f" TMP-PATH {: hook:str :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   a hook HOOK-FILE
   SCRRUN FIXTURE-MANIFEST s" I" out HOOK hook CAST-RUN
   s" the tool writes the fixture's manifest with a --cast word" T-LABEL 0 T=
   a out FILE$ {: text:str :}
   s" the file requires the --cast file after its other requires" T-LABEL
   text a hook HOOK-REQUIRE STR:CONTAINS? TTRUE
   s" each cast calls the --cast word with the interface's name" T-LABEL
   text s\"    DRIVE-COLLECTION-IID s\" IDriveCollection\" COM-BIND-HOOK:QUERY UNKNOWN>DRIVE-COLLECTION ;"
   STR:CONTAINS?
   text s\"    FILE-COLLECTION-IID s\" IFileCollection\" COM-BIND-HOOK:QUERY UNKNOWN>FILE-COLLECTION ;"
   STR:CONTAINS? and
   text s\"    FILE-SYSTEM3-IID s\" IFileSystem3\" COM-BIND-HOOK:QUERY UNKNOWN>FILE-SYSTEM3 ;"
   STR:CONTAINS? and
   text s\"    FOLDER-IID s\" IFolder\" COM-BIND-HOOK:QUERY UNKNOWN>FOLDER ;"
   STR:CONTAINS? and TTRUE
   s" no cast calls COM:QUERY" T-LABEL
   text s" COM:QUERY" STR:CONTAINS? TFALSE
   s" a cast answers the typed null for null before it calls the --cast word" T-LABEL
   text s\" dup COM:NULL? if 2drop NULL-FOLDER exit then\n   FOLDER-IID s\" IFolder\" COM-BIND-HOOK:QUERY"
   STR:CONTAINS? TTRUE
   s" a cast of the file calls the --cast word with the interface's name" T-LABEL
   a out  a out HOOK-CALLER$  s" cast IFileSystem3" PRINTS
   s" a cast of COM:NULL calls no --cast word and answers the typed null" T-LABEL
   CMD:OUT$ {: seen:str :}
   seen s" null folder" STR:CONTAINS?
   seen s" cast IFolder" STR:CONTAINS? 0= and TTRUE
   hook FS:REMOVE-FILE
   s" a --cast file holding a blank is rejected before the file is written" T-LABEL
   SCRRUN FIXTURE-MANIFEST s" I" out HOOK s" com bind hook.f" CAST-RUN {: got:n :}
   CMD:ERR$ s" --cast takes a file with no space or C0 control: `com bind hook.f`" STR:CONTAINS? TTRUE
   got EXIT-STATUS:USAGE T=
   out FS:EXISTS? {: wrote:bool :}
   wrote TFALSE
   wrote if out FS:REMOVE-FILE then ;

\ A --package holding a blank, which the file's package line would write as
\ two tokens, is rejected with the usage status and writes no file; so is one
\ holding a vertical tab, a byte Habu's reader also ends a token on.
: TEST-PACKAGE ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   a s" com-bind-case.f" TMP-PATH {: out:str :}
   s" a --package holding a blank is rejected before the file is written" T-LABEL
   SCRRUN FIXTURE-MANIFEST s" COM BIND" s" I" out PACKAGE-ARGS BIND-END {: got:n :}
   CMD:ERR$ s" --package takes a name with no space or C0 control: `COM BIND`" STR:CONTAINS? TTRUE
   got EXIT-STATUS:USAGE T=
   out FS:EXISTS? {: wrote:bool :}
   wrote TFALSE
   wrote if out FS:REMOVE-FILE then
   s" a --package holding a vertical tab is rejected before the file is written" T-LABEL
   SCRRUN FIXTURE-MANIFEST s\" COM\vBIND" s" I" out PACKAGE-ARGS BIND-END {: vt-got:n :}
   CMD:ERR$ s\" --package takes a name with no space or C0 control: `COM\vBIND`" STR:CONTAINS? TTRUE
   vt-got EXIT-STATUS:USAGE T=
   out FS:EXISTS? {: vt-wrote:bool :}
   vt-wrote TFALSE
   vt-wrote if out FS:REMOVE-FILE then ;

: TEST-REJECTIONS ( CMD:command ^ARENA:arena -- CMD:command )
   {: a:^ :}
   s" a manifest line with no dot naming an interface is rejected as no coclass" T-LABEL
   a SCRRUN s\" IFolder\n" s" I" 65
   s" :1: `IFolder` names a type that is not a coclass: IFolder is a dispinterface" REJECTS
   s" a coclass's member is rejected as a type with no vtable" T-LABEL
   a SCRRUN s\" FileSystemObject.BuildPath\n" s" I" 65
   s" :1: `FileSystemObject.BuildPath` names a type with no vtable: FileSystemObject is a coclass" REJECTS
   s" a manifest line ending in a dot is rejected as not Interface.Member" T-LABEL
   a SCRRUN s\" FileSystemObject.\n" s" I" 65
   s" :1: `FileSystemObject.` is not Interface.Member" REJECTS
   s" a manifest line with no dot naming no type is rejected naming it" T-LABEL
   a SCRRUN s\" IFolderName\n" s" I" 65
   s" :1: `IFolderName` names no type of the library: IFolderName" REJECTS
   s" a typelib path COM cannot open is rejected naming it" T-LABEL
   a s" C:\Windows\com-bind-missing.tlb" s\" IFolder.Name\n" s" I" 66
   s" cannot open the type library C:\Windows\com-bind-missing.tlb" REJECTS
   s" the rejection says the library file does not exist" T-LABEL
   CMD:ERR$ s" file: C:\Windows\com-bind-missing.tlb does not exist" STR:CONTAINS? TTRUE
   s" a bare --typelib file name is made full against the working directory, not searched for" T-LABEL
   a s" scrrun.dll" s\" IFolder.Name\n" s" I" 66
   s" cannot open the type library scrrun.dll" REJECTS
   s" the rejection names the working directory's scrrun.dll as missing" T-LABEL
   CMD:ERR$ a CWD-SCRRUN STR:CONTAINS? TTRUE
   s" a member with an unmapped type is rejected at its manifest line" T-LABEL
   a SCRRUN s\" IFile.DateCreated\n" s" I" 65
   s" :1: `IFile.DateCreated` has a parameter of a type no binding maps" REJECTS
   s" a --strip of a whole interface name is rejected at its line" T-LABEL
   a SCRRUN s\" IFile.Name\n" s" IFile" 65
   s" :1: `IFile.Name` names interface `IFile`, which strips to an empty name" REJECTS
   s" a --strip leaving a name with no first letter is rejected at its line" T-LABEL
   a SCRRUN s\" IFileSystem3.GetTempName\n" s" IFileSystem" 65
   s" :1: `IFileSystem3.GetTempName` names interface `IFileSystem3`, which strips to `3`" REJECTS ;

: TOOL ( ^ARENA:arena -- )
   {: a:^ :}
   [: a TEST-FIXTURE a TEST-IN-OUT a TEST-RECORD-MEMBERS a TEST-RECORDS-IN
      a TEST-VOUCHED
      a TEST-ANSWERS a TEST-ANSWER-REJECTIONS
      a TEST-BSTR-OPTION
      a TEST-REPEATS a TEST-PROBE
      a TEST-REJECTIONS a TEST-BREAKS a TEST-CAST a TEST-PACKAGE ;] CMD:WITH-COMMAND ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   [: PROBE-LIB ;] COM:WITH-STA
   [: TEST-RECORDS ;] COM:WITH-STA
   [: TOOL ;] ARENA:WITH
   T-REPORT ;
private
;package

MAIN
