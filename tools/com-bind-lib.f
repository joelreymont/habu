\ com-bind-lib.f - package COM-BIND, the command tools/com-bind.f runs: typed
\ Habu bindings to the members a manifest names in a COM type library.
\ The manifest holds distinct lines, sorted by their text up to a blank, each
\ `Interface.Member`, `Interface.Member Interface` or, with no dot, the name
\ of a coclass of the library. Each interface it names gets
\ a NEWTYPE, its IID, a cast through QUERY, a public upcast
\ to COM:unknown, STEM>UNKNOWN, and a public null pointer of its type,
\ NULL-STEM, for an argument that names no object; each member a word per
\ accessor, calling the vtable slot its FUNCDESC's oVft gives in the
\ interface or the nearest base that declares it, or its number where a line
\ states the interface as an answer; the enums the signatures name get
\ constants, and the records they name, or a record's field does,
\ structures; each coclass its class ID, after the IIDs,
\ `GUID: NAME-CLSID` with the GUID of its own TYPEATTR, which
\ COM:CREATE-INSTANCE takes with IUnknown's IID to create it as .NET's
\ `new NameClass()` does. A line with no dot naming a type other than a
\ coclass, or none, is rejected, and so is a coclass's member, as a type with
\ no vtable. As .NET interop does: a cast >STEM of a
\ null COM:unknown answers NULL-STEM and calls nothing, as `:?>` of null
\ answers null; a member's call through a null interface throws E-COM with
\ E_POINTER (COM:METHOD); and a member called through its slot ends with
\ COM:DONE-OF naming the manifest interface's IID, the declaring interface
\ .NET asks ISupportErrorInfo about, so a failure's description is taken
\ only when the called object vouches for it. A name is the library's in
\ kebab case, a digit kept with the word before it, PREFIX stripped from
\ interface names only: NAME is the coclass's, unstripped, as an enum's or a
\ record's is.
\ An in-parameter is taken in order and the [retval] answered first, then the
\ other out-parameters in order; a parameter flagged neither in nor out is an
\ in-parameter. An [out] or [in, out] pointer to a number crosses in a cell,
\ holding 0 or the number taken, and the word answers the number the member
\ left there. An [in] pointer to a number is taken as the caller's bytes, as
\ many as the member reads, and is not answered: a proxy copies nothing back
\ through it. The library does not say how many numbers a pointer reaches, so
\ a member that writes more than one through an [out] or [in, out] one
\ overruns its cell; leave it out of the manifest. An [in] or [in, out]
\ pointer to a VARIANT is taken as the caller's VARIANT. An [out] or
\ [retval] BSTR is answered as str, a null BSTR as the empty text; given
\ --bstr-option, as option<str> (COM:BSTR>?), none for a null BSTR as .NET
\ reads a null string, and the file requires src/lib/adt/option.f. A BSTR
\ in-parameter is str either way. An [in, out] pointer to a BSTR is taken as
\ str and answered as an [out] BSTR is: a new BSTR of the text crosses in a
\ cell, and the word answers a copy of the text of the BSTR the member left
\ there; the cell frees that BSTR, kept, replaced or null, when the arena is
\ released, whether or not the call failed. A record is a public STRUCTURE
\ of its name, unstripped, with a FIELD per field of the library's: an
\ integer or enum n, a VARIANT_BOOL bool, an R4, R8 or DATE r (a DATE the OLE
\ date number), a BSTR as an answered BSTR is, a VARIANT nullable<COM:value>,
\ none for VT_EMPTY, an interface pointer the manifest interface's type or
\ else COM:unknown, a record that record's structure, embedded; any other
\ field rejects the member. Private converters copy the fields between a
\ native record, at the library's offsets, and its structure as .NET
\ marshals them: a copy out takes no field's own BSTR, reference or VARIANT,
\ a copy in gives the native record its own. An [out] SAFEARRAY of records is
\ answered as nullable<VEC:vector<record>>, none for a null array, through
\ COM:RECORDS>, and the file requires src/lib/vector.f. An [in, out] pointer
\ to a record is taken as the caller's ^record and not answered: a zeroed
\ native record, its fields given back when the arena is released, takes the
\ caller's fields, and after a successful call the caller's record takes
\ the native one's; a failed call leaves it untouched. An [in] SAFEARRAY of
\ records, or an [in, out] pointer to one, is taken as
\ nullable<VEC:vector<record>>: none crosses as a null array, a vector as a
\ new VT_RECORD array of one dimension from 0 through COM:>RECORDS, made with
\ the IRecordInfo COM:REGISTERED-RECORD-INFO finds by the library's LIBID and
\ version and the record's GUID, which the file holds, and the file requires
\ src/lib/com-typelib.f; a member taking an array of a record with no GUID
\ is rejected, naming the record. An [in, out] one is answered as an [out]
\ one is, from the array the member left; the arena destroys that array,
\ whether the member kept or replaced the one it was given. The caller's
\ vector is never written, so a failed call leaves it as it was. A member
\ whose signature holds a type no binding maps is rejected, and no file is
\ written. A line `Interface.Member Interface` states which interface of the
\ library a member answers that the library types as an IDispatch or a
\ VARIANT. The library must say so itself: the member named I and the
\ member's name, IGetFaces for GetFaces, answers exactly that interface as
\ its [retval]; else the line is rejected with what the library says of that
\ member. The word then answers the interface's type with no QueryInterface:
\ for an IDispatch the object, NULL-STEM for a null one or VT_EMPTY, and for
\ a VARIANT the objects of the array it holds, ^VEC:vector<type>, empty for
\ VT_EMPTY or a null array. An object must arrive as VT_DISPATCH: any other
\ type, or a VARIANT that holds no array, throws COM:E-VARIANT. Such a
\ pointer is an IDispatch and maybe not the interface's vtable, so each word
\ of an interface a line names as an answer calls its member by its number,
\ through COM:DISPATCH-CALL. A number names another member in another class
\ of objects, so the type comes only from its cast, >STEM, or from a member
\ the library types. Called by number, a word keeps its effect: an
\ in-parameter crosses in a VARIANT of its type, a VARIANT itself, and an
\ out- or [in, out] parameter by reference to one. A failure throws the
\ HRESULT and description the called object gives for this call in its
\ EXCEPINFO, asking no ISupportErrorInfo, and one of Invoke itself its
\ HRESULT and the error object's description, as COM:DONE does. A null
\ COM:array taken throws E-COM. A member that takes a pointer to raw
\ numbers, a record or an array of records, answers through an [out] array
\ of a type COM:REF>VARIANT does not take, or is a putref cannot be called
\ by number and is rejected, as is a stated interface that does not derive
\ from IDispatch. Where a vtable word, or a record going in, takes an
\ interface called by number, the word casts it through >STEM first, as it
\ does what a member called by number answers of an interface called through
\ its vtable. Given --cast
\ WORD FILE, each cast calls WORD in place of QUERY, with QUERY's arguments
\ and then the interface's name in the library,
\ ( ^ARENA:arena COM:unknown ^u8 str -- COM:unknown ), and the file requires
\ FILE after its other requires. WORD, FILE and the --package NAME are each
\ written as one token, so one empty or holding a byte Habu's reader ends a
\ token on, a space or a C0 control, is rejected before the file is written. The file opens with one header, each fact once: that tools/com-bind.f
\ wrote its COM bindings, the library's name, the --typelib path as given, the
\ library's LIBID and version, the SHA-256 of the library file's bytes, the
\ manifest's path, the command line the tool ran with, each argument quoted as
\ CommandLineToArgvW reads it, and a line saying the file is generated and
\ never edited. A library named by --libid has no path or digest line. The
\ --typelib path is made full against the working directory, as
\ GetFullPathNameW makes it, and the library is loaded and hashed at that
\ path, so LoadTypeLibEx searches no other directory. An argument or the
\ library's name holding a carriage return or line feed, which would end a
\ header line, is rejected.
\ The output depends only on the library, the manifest and the command line.
\ STORAGE CLASS. PROCESS-WIDE: the job being written and its output.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-typelib.f
require src/lib/arena.f
require src/lib/crypto/sha256.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/source-lex.f
require src/lib/string.f
require src/lib/utf16.f
require src/lib/vector.f
require src/lib/adt/nullable.f

package COM-BIND
private

\ PARAMFLAGs and INVOKEKINDs.
1 constant FLAG-IN
2 constant FLAG-OUT
8 constant FLAG-RETVAL
2 constant INVOKE-GET
4 constant INVOKE-PUT
8 constant INVOKE-PUTREF

\ How a parameter's value crosses the call.
0 constant C-NONE
1 constant C-STR
2 constant C-INT
3 constant C-BOOL
4 constant C-R8
5 constant C-R4
6 constant C-UNKNOWN
7 constant C-TYPED
8 constant C-VARIANT
9 constant C-ARRAY
10 constant C-ENUM
11 constant C-VARIANT-REF
12 constant C-BYTES
\ A SAFEARRAY of records; an [in, out] pointer to a record; a record field.
13 constant C-RECORDS
14 constant C-RECORD-REF
15 constant C-RECORD

\ The generated file's private helpers a member's or converter's code calls,
\ in the order they are written; up to USE-I2-FIELD each is one line.
1 constant USE-UNKNOWN-N
2 constant USE-ARRAY-N
4 constant USE-PASS-BOOL
8 constant USE-BSTR-AT
16 constant USE-I1-AT
32 constant USE-I2-AT
64 constant USE-I4-AT
128 constant USE-U1-AT
256 constant USE-U2-AT
512 constant USE-U4-AT
1024 constant USE-I8-AT
2048 constant USE-BOOL-AT
4096 constant USE-R8-AT
8192 constant USE-R4-AT
16384 constant USE-UNKNOWN-AT
32768 constant USE-ARRAY-AT
65536 constant USE-I1-FIELD
131072 constant USE-I2-FIELD
262144 constant USE-OUT-CELL
524288 constant USE-COPY
1048576 constant USE-BSTR-CELL
2097152 constant USE-OPTION-FIELD
4194304 constant USE-NATIVE-RECORD
\ Not a helper: the file names VEC:vector, so requires src/lib/vector.f.
8388608 constant USE-VECTOR
\ Not a helper: the file calls COM:REGISTERED-RECORD-INFO, so requires
\ src/lib/com-typelib.f.
16777216 constant USE-RECORDS-IN
\ A call by member number, which requires src/lib/com-dispatch.f; then the
\ readers of the object a VARIANT holds, of one that must be VT_DISPATCH, and
\ of an array of those.
33554432 constant USE-NUMBER
67108864 constant USE-OBJECT-AT
134217728 constant USE-DISPATCH-AT
268435456 constant USE-DISPATCHES-AT

\ The options given, a bit each.
1 constant GIVEN-TYPELIB
2 constant GIVEN-LIBID
4 constant GIVEN-MANIFEST
8 constant GIVEN-PACKAGE
16 constant GIVEN-STRIP
32 constant GIVEN-OUT
64 constant GIVEN-CAST
128 constant GIVEN-BSTR-OPTION

\ A manifest line, its names slices of it; its member is empty, at the line's
\ end, only on a line naming a coclass, and so is its answer on a line stating
\ none.
STRUCTURE entry DERIVE addr
   FIELD iface str
   FIELD member str
   FIELD answer str
   FIELD line n
;STRUCTURE

\ A manifest interface, its vtable type, the first line naming it and whether
\ a line names it as an answer, so its members are called by number.
STRUCTURE iface DERIVE addr
   FIELD name str
   FIELD type ^COM:type
   FIELD from ^entry
   FIELD numbered bool
;STRUCTURE

\ A manifest coclass, its type and the line naming it.
STRUCTURE coclass DERIVE addr
   FIELD name str
   FIELD type ^COM:type
   FIELD from ^entry
;STRUCTURE

\ A word to write: the manifest interface, the function it calls and the
\ line naming it.
STRUCTURE bind DERIVE addr
   FIELD iface str
   FIELD func ^COM:func
   FIELD from ^entry
;STRUCTURE

\ An enum or record to write and the first line whose member names it; a
\ record's `into` is set when a member writes into it, which then gets
\ converters into the native record, `cleared` when a member gives back a
\ native record it wrote, which then gets the converter that gives back its
\ fields, `taken` when a member takes an array of it, which then gets its
\ GUID and a converter of a vector into an array, and `done` once it is
\ ordered.
STRUCTURE noted DERIVE addr
   FIELD name str
   FIELD from ^entry
   FIELD into bool
   FIELD cleared bool
   FIELD taken bool
   FIELD done bool
;STRUCTURE

\ A public name written: its bytes in the text and the line it is written for.
STRUCTURE named DERIVE addr
   FIELD start n
   FIELD len n
   FIELD from ^entry
;STRUCTURE

STRUCTURE job DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD given n
   FIELD typelib str
   FIELD full str
   FIELD libid str
   FIELD major str
   FIELD minor str
   FIELD manifest str
   FIELD package str
   FIELD strip str
   FIELD out str
   FIELD cast-word str
   FIELD cast-file str
   FIELD lib COM:unknown
   FIELD entries ^VEC:vector<entry>
   FIELD ifaces ^VEC:vector<iface>
   FIELD coclasses ^VEC:vector<coclass>
   FIELD binds ^VEC:vector<bind>
   FIELD enums ^VEC:vector<noted>
   FIELD records ^VEC:vector<noted>
   FIELD ordered ^VEC:vector<n>
   FIELD names ^VEC:vector<named>
   FIELD types ^VEC:vector<named>
   FIELD uses n
   FIELD text ^VEC:vector<u8>
;STRUCTURE

ARENA JOBS job

TYPED-VARIABLE JOB ^job

: ARENA@ ( -- ^ARENA:arena ) JOB @ JOB-ARENA @ ;

: +$ ( str -- ) JOB @ JOB-TEXT @ VEC:APPEND ;

: +N ( n -- ) FMT:INT$ +$ ;

: +LINE ( str -- ) +$ s\" \n" +$ ;

\ A new body line, indented.
: +IN ( -- ) s\" \n   " +$ ;

: TEXT-COUNT ( -- n ) JOB @ JOB-TEXT @ VEC:COUNT ;

: LAST-BYTE ( -- n )
   JOB @ JOB-TEXT @ {: v:^ :}
   v v VEC:COUNT 1- VEC:AT c@ ;

: +BYTE ( n -- )
   {: c:n :}
   JOB @ JOB-TEXT @ VEC:PUSH {: p:^ :}
   c >U8 p c! ;

: LOWER? ( n -- bool ) dup [char] a < 0= swap [char] z > 0= and ;

: UPPER? ( n -- bool ) dup [char] A < 0= swap [char] Z > 0= and ;

: BYTE-AT ( str n -- u8 ) swap STR:DATA + c@ ;

\ Whether a word starts at the name's byte i: a capital after a lower-case
\ letter or a digit, or a capital before a lower-case letter after a capital.
: BREAK? ( str n -- bool )
   {: s:str i:n :}
   i 0= if false exit then
   s i BYTE-AT UPPER? 0= if false exit then
   s i 1- BYTE-AT {: prev:n :}
   prev LOWER? prev STR:DIGIT? or if true exit then
   prev UPPER? 0= if false exit then
   i 1+ s STR:LEN < 0= if false exit then
   s i 1+ BYTE-AT LOWER? ;

\ A hyphen, unless the name written from `start` is empty or ends in one.
: DASH ( n -- )
   {: start:n :}
   TEXT-COUNT start = if exit then
   LAST-BYTE [char] - = if exit then
   [char] - +BYTE ;

: KEBAB-BYTE ( str n bool n -- )
   {: s:str i:n up:bool start:n :}
   s i BYTE-AT {: c:u8 :}
   c [char] _ = if start DASH exit then
   s i BREAK? if start DASH then
   up if c STR:ASCII-UPPER else c STR:ASCII-LOWER then +BYTE ;

\ The name in kebab case, upper-case when `up` is true.
: +KEBAB ( str bool -- )
   {: s:str up:bool :}
   TEXT-COUNT {: start:n :}
   s STR:LEN 0 ?do s i up start KEBAB-BYTE loop
   TEXT-COUNT start >  LAST-BYTE [char] - = and if
      JOB @ JOB-TEXT @ TEXT-COUNT 1- VEC:RESIZE-N
   then ;

\ The name in kebab case, as +KEBAB writes it, copied into the arena.
: KEBAB$ ( str bool -- str )
   {: s:str up:bool :}
   TEXT-COUNT {: at:n :}
   s up +KEBAB
   JOB @ JOB-TEXT @ VEC:BYTES at TEXT-COUNT at - STR:SLICE ARENA@ ARENA:COPY
   JOB @ JOB-TEXT @ at VEC:RESIZE-N ;

\ The text with each hyphen doubled, as a public family's words spell its
\ package's and family's names.
: +DOUBLED ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do
      s i BYTE-AT {: c:u8 :}
      c +BYTE
      c [char] - = if c +BYTE then
   loop ;

: STRIPPED ( str -- str )
   {: s:str :}
   JOB @ JOB-STRIP @ {: p:str :}
   s p STR:STARTS-WITH? 0= if s exit then
   s p STR:LEN s STR:LEN p STR:LEN - STR:SLICE ;

\ An interface's name, stripped and in kebab case: lower case as its type, upper
\ case as its words' stem.
: +TYPE-NAME ( str -- ) STRIPPED false +KEBAB ;

: +STEM ( str -- ) STRIPPED true +KEBAB ;

\ Runs q, which writes a name, and records the name for the entry in v.
: +NAMED-IN ( ^entry [ -- ] ^VEC:vector<named> -- )
   {: e:^ q v:^ :}
   TEXT-COUNT {: at:n :}
   q execute
   v VEC:PUSH {: r:^ :}
   at r NAMED-START !
   TEXT-COUNT at - r NAMED-LEN !
   e r NAMED-FROM ! ;

\ Runs q, which writes a public word's name, and records the name for the
\ entry.
: +NAMED ( ^entry [ -- ] -- ) JOB @ JOB-NAMES @ +NAMED-IN ;

\ As +NAMED, for a type's name: Habu reads types apart from words.
: +TYPE-NAMED ( ^entry [ -- ] -- ) JOB @ JOB-TYPES @ +NAMED-IN ;

: USAGE ( -- )
   REJECTION:HELP
   s" usage: tools/com-bind.f (--typelib PATH | --libid GUID MAJOR MINOR) --manifest FILE --package NAME --strip PREFIX -o OUT.f [--cast WORD FILE] [--bstr-option]"
   REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

\ Rejects the command line: the message, then the argument it names.
: REJECT-ARG ( str str -- )
   {: msg:str arg:str :}
   s" E-COM-BIND-USAGE" REJECTION:OPEN
   msg REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   arg REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   USAGE ;

: REJECT-MISSING ( str -- ) s" missing option " swap REJECT-ARG ;

\ Opens a rejection of the manifest's line `n`, quoting the line.
: LINE-OPEN ( n str -- )
   {: n:n s:str :}
   s" E-COM-BIND" REJECTION:OPEN
   JOB @ JOB-MANIFEST @ REJECTION:EMIT-STR
   s" :" REJECTION:EMIT-STR  n REJECTION:EMIT-U
   s" : `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` " REJECTION:EMIT-STR ;

\ The entry's line up to the end of its name `last`.
: ENTRY-TO ( ^entry str -- str )
   {: e:^ last:str :}
   e ENTRY-IFACE @ STR:DATA
   last STR:DATA last STR:LEN + over - >str ;

\ The entry's line.
: ENTRY-TEXT ( ^entry -- str ) dup ENTRY-ANSWER @ ENTRY-TO ;

\ The entry's line up to its blank, which orders the lines.
: ENTRY-KEY ( ^entry -- str ) dup ENTRY-MEMBER @ ENTRY-TO ;

: ENTRY-OPEN ( ^entry -- )
   {: e:^ :}
   e ENTRY-LINE @ e ENTRY-TEXT LINE-OPEN ;

: STOP-DATA ( str -- )
   REJECTION:HELP REJECTION:EMIT-STR
   EXIT-STATUS:DATAERR REJECTION:STOP ;

: KIND-NAME ( n -- str )
   case
      COM:TKIND-ENUM of s" enum" endof
      COM:TKIND-RECORD of s" record" endof
      COM:TKIND-MODULE of s" module" endof
      COM:TKIND-INTERFACE of s" interface" endof
      COM:TKIND-DISPATCH of s" dispinterface" endof
      COM:TKIND-COCLASS of s" coclass" endof
      COM:TKIND-ALIAS of s" alias" endof
      COM:TKIND-UNION of s" union" endof
      s" " swap
   endcase ;

: VT-TEXT ( n -- )
   {: vt:n :}
   s" VT_" REJECTION:EMIT-STR
   vt COM:VT-NAME {: s:str :}
   s STR:LEN 0<> if s REJECTION:EMIT-STR exit then
   vt REJECTION:EMIT-U ;

\ The type: its VARTYPE, a user-defined type's kind and name, and what a
\ pointer or array holds.
: DESC-TEXT ( ^COM:desc -- )
   {: d:^ :}
   d COM-DESC:VT @ VT-TEXT
   d COM-DESC:NAME @ STR:LEN 0<> if
      s"  " REJECTION:EMIT-STR
      d COM-DESC:KIND @ KIND-NAME REJECTION:EMIT-STR
      s"  " REJECTION:EMIT-STR  d COM-DESC:NAME @ REJECTION:EMIT-STR
   then
   d COM-DESC:INNER @ MATCH nullable
      none OF ENDOF
      some OF s"  to " REJECTION:EMIT-STR  RECURSE ENDOF
   ;MATCH ;

: MAPPED-HELP ( -- )
   s" the bindings map BSTR, the integer types, ERROR, BOOL, R8, R4, enums, interfaces, VARIANT and SAFEARRAY, and by reference, [in] or [in, out], only those but BSTR, interfaces and SAFEARRAY, and [in, out] BSTR, records and SAFEARRAYs of records; drop the member from the manifest"
   STOP-DATA ;

: DIRECTION ( ^COM:param -- n ) COM-PARAM:FLAGS @ FLAG-IN FLAG-OUT or and ;

\ Out and not in: any other parameter is taken as an in-parameter, and
\ answered too when CELLED?.
: OUT? ( ^COM:param -- bool ) DIRECTION FLAG-OUT = ;

: IN-OUT? ( ^COM:param -- bool ) DIRECTION FLAG-IN FLAG-OUT or = ;

: DIRECTION$ ( ^COM:param -- str )
   {: p:^ :}
   p IN-OUT? if s" , in, out" exit then
   p OUT? if s" , out" exit then
   s" , in" ;

\ Notes parameter i of the member: its place, name and direction.
: PARAM-NOTE ( ^COM:func n -- )
   {: f:^ i:n :}
   f COM-FUNC:PARAMS @ i VEC:AT {: p:^ :}
   s" parameter" REJECTION:NOTE  i 1+ REJECTION:EMIT-U
   p COM-PARAM:NAME @ STR:LEN 0<> if
      s"  (" REJECTION:EMIT-STR  p COM-PARAM:NAME @ REJECTION:EMIT-STR
      s" )" REJECTION:EMIT-STR
   then
   p DIRECTION$ REJECTION:EMIT-STR ;

\ Rejects parameter i of the member, whose type no binding maps.
: REJECT-PARAM ( ^entry ^COM:func n -- )
   {: e:^ f:^ i:n :}
   e ENTRY-OPEN
   s" has a parameter of a type no binding maps" REJECTION:EMIT-STR
   f i PARAM-NOTE
   s" type" REJECTION:NOTE
   f COM-FUNC:PARAMS @ i VEC:AT COM-PARAM:DESC @ DESC-TEXT
   MAPPED-HELP ;

\ Rejects parameter i of the member, whose enum or record `d` names a type the
\ library does not declare as that kind.
: REJECT-FOREIGN ( ^entry ^COM:func n ^COM:desc -- )
   {: e:^ f:^ i:n d:^ :}
   e ENTRY-OPEN
   s" has a parameter of a type the library does not declare: " REJECTION:EMIT-STR
   d COM-DESC:KIND @ KIND-NAME REJECTION:EMIT-STR  s"  " REJECTION:EMIT-STR
   d COM-DESC:NAME @ REJECTION:EMIT-STR
   f i PARAM-NOTE
   s" the bindings write the enums and records of the member's own library; drop the member from the manifest"
   STOP-DATA ;

: REJECT-RESULT ( ^entry ^COM:func -- )
   {: e:^ f:^ :}
   e ENTRY-OPEN
   s" answers a result other than an HRESULT" REJECTION:EMIT-STR
   s" type" REJECTION:NOTE  f COM-FUNC:RESULT @ DESC-TEXT
   s" the bindings call members that answer an HRESULT; drop the member from the manifest"
   STOP-DATA ;

: ARG ( n -- str ) SCRIPT-ARGV$ ;

\ The value after the option at i, and the index after it.
: VALUE ( n -- str n )
   {: i:n :}
   i 1+ SCRIPT-ARGC < 0= if s" no value follows " i ARG REJECT-ARG then
   i 1+ ARG  i 2 + ;

\ Marks the option at i given; a second time is rejected.
: GIVE ( n n -- )
   {: i:n bit:n :}
   JOB @ JOB-GIVEN {: g:^ :}
   g @ bit and 0<> if s" given twice: " i ARG REJECT-ARG then
   g @ bit or g ! ;

: GIVEN? ( n -- bool ) JOB @ JOB-GIVEN @ and 0<> ;

\ The value of the option at i stored in the field, and the index after it.
: SET ( n n ^str -- n )
   {: i:n bit:n field:^ :}
   i bit GIVE
   i VALUE swap field ! ;

: LIBID-OPTION ( n -- n )
   {: i:n :}
   i 3 + SCRIPT-ARGC < 0= if s" --libid takes GUID, MAJOR and MINOR after " i ARG REJECT-ARG then
   i GIVEN-LIBID GIVE
   i 1+ ARG JOB @ JOB-LIBID !
   i 2 + ARG JOB @ JOB-MAJOR !
   i 3 + ARG JOB @ JOB-MINOR !
   i 4 + ;

\ Whether the text is one token as Habu's reader reads it: not empty, and no
\ byte in it that ends a token (LINT-LEX:ENGINE-DELIM?, a space or a C0
\ control).
: TOKEN? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:LEN 0 ?do
      s STR:DATA i + c@ LINT-LEX:ENGINE-DELIM? if false unloop exit then
   loop
   true ;

\ The cast hook's word and the file defining it; each is written as one
\ token, so one that is not a TOKEN? is rejected.
: CAST-OPTION ( n -- n )
   {: i:n :}
   i 2 + SCRIPT-ARGC < 0= if s" --cast takes WORD and FILE after " i ARG REJECT-ARG then
   i GIVEN-CAST GIVE
   i 1+ ARG {: word:str :}
   i 2 + ARG {: file:str :}
   word TOKEN? 0= if s" --cast takes a word with no space or C0 control: " word REJECT-ARG then
   file TOKEN? 0= if s" --cast takes a file with no space or C0 control: " file REJECT-ARG then
   word JOB @ JOB-CAST-WORD !
   file JOB @ JOB-CAST-FILE !
   i 3 + ;

\ The package the file opens, written as one token, so one that is not a
\ TOKEN? is rejected.
: PACKAGE-OPTION ( n -- n )
   {: i:n :}
   i GIVEN-PACKAGE JOB @ JOB-PACKAGE SET {: next:n :}
   JOB @ JOB-PACKAGE @ {: name:str :}
   name TOKEN? 0= if s" --package takes a name with no space or C0 control: " name REJECT-ARG then
   next ;

\ Reads the option at i; answers the index after it.
: OPTION ( n -- n )
   {: i:n :}
   JOB @ {: j:^ :}
   i ARG {: o:str :}
   o s" --typelib" STR:= if i GIVEN-TYPELIB j JOB-TYPELIB SET exit then
   o s" --libid" STR:= if i LIBID-OPTION exit then
   o s" --manifest" STR:= if i GIVEN-MANIFEST j JOB-MANIFEST SET exit then
   o s" --package" STR:= if i PACKAGE-OPTION exit then
   o s" --strip" STR:= if i GIVEN-STRIP j JOB-STRIP SET exit then
   o s" -o" STR:= if i GIVEN-OUT j JOB-OUT SET exit then
   o s" --cast" STR:= if i CAST-OPTION exit then
   o s" --bstr-option" STR:= if i GIVEN-BSTR-OPTION GIVE i 1+ exit then
   s" unknown argument " o REJECT-ARG ;

: REQUIRE-GIVEN ( n str -- )
   {: bit:n name:str :}
   bit GIVEN? 0= if name REJECT-MISSING then ;

\ Whether the text holds a carriage return or a line feed.
: SPANS-LINES? ( str -- bool )
   {: s:str :}
   s 13 STR:COUNT-CHAR  s 10 STR:COUNT-CHAR +  0<> ;

\ Rejects the command line's argument i, the program's name 0: the header
\ writes every argument on a comment line, which a line break would end.
: REJECT-BREAK ( n -- )
   {: i:n :}
   s" E-COM-BIND" REJECTION:OPEN
   s" argument " REJECTION:EMIT-STR  i REJECTION:EMIT-U
   s"  of the command line holds a carriage return or line feed" REJECTION:EMIT-STR
   REJECTION:HELP
   s" give each argument on one line; the file's header writes it on a comment line"
   REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

: ONE-LINE ( -- )
   ARGC 0 ?do i ARGV$ SPANS-LINES? if i REJECT-BREAK then loop ;

: OPTIONS ( -- )
   ONE-LINE
   0 begin dup SCRIPT-ARGC < while OPTION repeat drop
   GIVEN-TYPELIB GIVEN? bool>n GIVEN-LIBID GIVEN? bool>n = if
      s" give one library, by path or by LIBID: " s" --typelib or --libid" REJECT-ARG
   then
   GIVEN-MANIFEST s" --manifest" REQUIRE-GIVEN
   GIVEN-PACKAGE s" --package" REQUIRE-GIVEN
   GIVEN-STRIP s" --strip" REQUIRE-GIVEN
   GIVEN-OUT s" -o" REQUIRE-GIVEN ;

: VERSION ( str -- n )
   {: s:str :}
   s STR:DIGITS? 0= if s" not a version number: " s REJECT-ARG then
   0 s STR:LEN 0 ?do 10 * s i BYTE-AT STR:DIGIT-VALUE + loop ;

: LOAD-LIB ( -- )
   JOB @ {: j:^ :}
   GIVEN-TYPELIB GIVEN? if
      ARENA@ j JOB-FULL @ COM:LOAD-TYPELIB j JOB-LIB ! exit
   then
   ARENA@ 16 ARENA:ALLOC drop {: g:^ :}
   j JOB-LIBID @ g COM:TEXT>GUID 0= if
      s" not a GUID in registry format: " j JOB-LIBID @ REJECT-ARG
   then
   ARENA@ g j JOB-MAJOR @ VERSION j JOB-MINOR @ VERSION
   COM:REGISTERED-TYPELIB j JOB-LIB ! ;

\ The library named on the command line: its path, or LIBID and version.
: LIB-ARG ( -- )
   JOB @ {: j:^ :}
   GIVEN-TYPELIB GIVEN? if j JOB-TYPELIB @ REJECTION:EMIT-STR exit then
   s" LIBID " REJECTION:EMIT-STR  j JOB-LIBID @ REJECTION:EMIT-STR
   s"  " REJECTION:EMIT-STR  j JOB-MAJOR @ REJECTION:EMIT-STR
   s" ." REJECTION:EMIT-STR  j JOB-MINOR @ REJECTION:EMIT-STR ;

\ The index of the path's last backslash, -1 for none.
: LAST-BACKSLASH ( str -- n )
   {: s:str :}
   s STR:LEN begin 1- dup 0< 0= while
      s over BYTE-AT [char] \ = if exit then
   repeat ;

\ The library's file: the path less a trailing `\N`, which numbers a type
\ library resource in the file.
: LIB-FILE ( str -- str )
   {: s:str :}
   s LAST-BACKSLASH {: k:n :}
   k 0< if s exit then
   s k 1+ s STR:LEN k - 1- STR:SLICE STR:DIGITS? 0= if s exit then
   s 0 k STR:SLICE ;

LIBRARY kernel32.dll
FUNCTION: FULL-PATH GetFullPathNameW ( n n ^u8 n -- i32 ) READ-ONLY ;FUNCTION

\ The UTF-16 units of the longest path Windows takes, with its NUL.
32768 constant PATH-UNITS

: REJECT-FULL ( -- )
   s" E-COM-BIND" REJECTION:OPEN
   s" cannot make the type library path " REJECTION:EMIT-STR
   JOB @ JOB-TYPELIB @ REJECTION:EMIT-STR  s"  full" REJECTION:EMIT-STR
   REJECTION:HELP
   s" give --typelib the library file's path" REJECTION:EMIT-STR
   EXIT-STATUS:NOINPUT REJECTION:STOP ;

\ The --typelib path made full against the working directory, as
\ GetFullPathNameW makes it: the library is loaded and hashed there, so
\ LoadTypeLibEx searches no other directory for a relative path.
: FULL-LIB ( -- )
   GIVEN-TYPELIB GIVEN? 0= if exit then
   JOB @ {: j:^ :}
   ARENA@ PATH-UNITS 2 * ARENA:ALLOC drop BYTE-VIEW {: buf:^ :}
   ARENA@ j JOB-TYPELIB @ COM:>BSTR PATH-UNITS buf 0 FULL-PATH {: n:n :}
   n 0=  n PATH-UNITS >= or if REJECT-FULL then
   ARENA@ ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   buf n 2 * >str v UTF16:APPEND-LE>WTF8
   v VEC:BYTES j JOB-FULL ! ;

\ Notes a library path whose file does not exist.
: NOTE-NO-FILE ( -- )
   GIVEN-TYPELIB GIVEN? 0= if exit then
   JOB @ JOB-FULL @ LIB-FILE {: f:str :}
   f FS:EXISTS? if exit then
   s" file" REJECTION:NOTE  f REJECTION:EMIT-STR
   s"  does not exist" REJECTION:EMIT-STR ;

\ Rejects the library COM would not open, with the HRESULT it answered.
: REJECT-LIB ( -- )
   COM:FAILURE {: hr:n text:str :}
   s" E-COM-BIND" REJECTION:OPEN
   s" cannot open the type library " REJECTION:EMIT-STR  LIB-ARG
   s" HRESULT" REJECTION:NOTE
   s" 0x" REJECTION:EMIT-STR  hr 8 FMT:HEX-WIDTH$ REJECTION:EMIT-STR
   text STR:LEN 0<> if s" : " REJECTION:EMIT-STR  text REJECTION:EMIT-STR then
   NOTE-NO-FILE
   REJECTION:HELP
   s" name a type library file, or the LIBID and version of a registered one"
   REJECTION:EMIT-STR
   EXIT-STATUS:NOINPUT REJECTION:STOP ;

: OPEN-LIB ( -- )
   [: LOAD-LIB ;] catch {: code:n :}
   code 0= if exit then
   code COM:E-COM = if REJECT-LIB then
   code throw ;

: +GUID ( ^u8 -- ) ARENA@ swap COM:GUID>TEXT +$ ;

\ The library's LIBID's 16 bytes and its major and minor version.
: LIB-ID ( -- ^u8 n n )
   ARENA@ 16 ARENA:ALLOC drop {: g:^ :}
   g  JOB @ JOB-LIB @ g COM:TYPELIB-ID ;

\ The library's LIBID and version.
: +LIB-ID ( -- )
   LIB-ID {: g:^ major:n minor:n :}
   g +GUID s"  " +$ major +N s" ." +$ minor +N ;

: NEW-ENTRY ( str str str n -- )
   {: iname:str mname:str answer:str n:n :}
   JOB @ JOB-ENTRIES @ VEC:PUSH {: e:^ :}
   iname e ENTRY-IFACE !
   mname e ENTRY-MEMBER !
   answer e ENTRY-ANSWER !
   n e ENTRY-LINE ! ;

: LAST-KEY ( -- str )
   JOB @ JOB-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0= if s" " exit then
   v v VEC:COUNT 1- VEC:AT ENTRY-KEY ;

: NOT-MEMBER ( n str -- )
   LINE-OPEN s" is not Interface.Member" REJECTION:EMIT-STR
   s" write one `Interface.Member`, `Interface.Member Interface` or a coclass's name a line" STOP-DATA ;

\ The text before its first `c` and after it, and whether it holds one; the
\ text after none is empty, at the text's end.
: HALVES ( str n -- str str bool )
   {: s:str c:n :}
   s c 0 STR:SPLIT-NEXT drop {: before:str next:n :}
   next s STR:LEN min {: at:n :}
   before  s at s STR:LEN at - STR:SLICE  next s STR:LEN > 0= ;

\ An `Interface.Member` line, which may state its answer after a blank, or a
\ coclass's name with no dot, after the line before it in byte order.
: ENTRY ( str n -- )
   {: s:str n:n :}
   s 32 HALVES {: key:str answer:str stated:bool :}
   key [char] . HALVES {: iname:str mname:str dotted:bool :}
   iname STR:LEN 0=  mname STR:LEN 0= or
   mname [char] . STR:COUNT-CHAR 0<> or  dotted and
   dotted 0=  answer 32 STR:COUNT-CHAR 0<> or  stated and  or
   if n s NOT-MEMBER then
   LAST-KEY key STR:< 0= JOB @ JOB-ENTRIES @ VEC:COUNT 0<> and if
      n s LINE-OPEN s" does not follow the line before it in byte order" REJECTION:EMIT-STR
      s" sort the manifest's lines by their bytes, each once" STOP-DATA
   then
   iname mname answer n NEW-ENTRY ;

: READ-LINE ( str ^n -- )
   {: s:str count:^ :}
   count @ 1+ count !
   s STR:TRIM {: t:str :}
   t STR:LEN 0= if exit then
   t count @ ENTRY ;

: READ-MANIFEST ( -- )
   JOB @ {: j:^ :}
   ARENA@ ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   j JOB-MANIFEST @ v FS:READ-FILE+ 0= if
      s" E-COM-BIND" REJECTION:OPEN
      s" no manifest at " REJECTION:EMIT-STR j JOB-MANIFEST @ REJECTION:EMIT-STR
      REJECTION:HELP s" name an existing manifest file" REJECTION:EMIT-STR
      EXIT-STATUS:NOINPUT REJECTION:STOP
   then
   ARENA@ 1 cells ARENA:ALLOC drop CELL-VIEW {: count:^ :}
   0 count !
   v VEC:BYTES 10 [: count READ-LINE ;] STR:EACH-SPLIT ;

\ The type's vtable interface and true; else the type itself and false.
: VTABLE-OF ( COM:unknown -- ^COM:type bool )
   {: ti:COM:unknown :}
   ARENA@ {: a:^ :}
   a ti COM:VTABLE-TYPE if a swap COM:READ-TYPE true exit then drop
   a ti COM:READ-TYPE {: t:^ :}
   t t COM-TYPE:KIND @ COM:TKIND-INTERFACE = ;

\ The ITypeInfo of the type `s` the line names; a name the library does not
\ declare is rejected with `help`.
: FOUND-TYPE ( ^entry str str -- COM:unknown )
   {: e:^ s:str help:str :}
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   found 0= if
      e ENTRY-OPEN
      s" names no type of the library: " REJECTION:EMIT-STR s REJECTION:EMIT-STR
      help STOP-DATA
   then
   ti ;

: IFACE? ( str -- bool )
   {: s:str :}
   JOB @ JOB-IFACES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT IFACE-NAME @ s STR:= if true unloop exit then
   loop false ;

\ Adds the interface of the name the line holds, once.
: ADD-IFACE ( ^entry str -- )
   {: e:^ s:str :}
   s IFACE? if exit then
   e s s" name an interface the type library declares" FOUND-TYPE VTABLE-OF {: t:^ ok:bool :}
   ok 0= if
      e ENTRY-OPEN
      s" names a type with no vtable: " REJECTION:EMIT-STR s REJECTION:EMIT-STR
      s"  is a " REJECTION:EMIT-STR
      t COM-TYPE:KIND @ KIND-NAME REJECTION:EMIT-STR
      s" name an interface or a dual dispinterface" STOP-DATA
   then
   JOB @ JOB-IFACES @ VEC:PUSH {: f:^ :}
   s f IFACE-NAME !
   t f IFACE-TYPE !
   e f IFACE-FROM ! ;

: COCLASS-LINE? ( ^entry -- bool ) ENTRY-MEMBER @ STR:LEN 0= ;

: COCLASS-HELP ( -- str )
   s" name a coclass the type library declares, or write `Interface.Member`" ;

: ADD-COCLASS ( ^entry -- )
   {: e:^ :}
   e ENTRY-IFACE @ {: s:str :}
   ARENA@ e s COCLASS-HELP FOUND-TYPE COM:READ-TYPE {: t:^ :}
   t COM-TYPE:KIND @ COM:TKIND-COCLASS <> if
      e ENTRY-OPEN
      s" names a type that is not a coclass: " REJECTION:EMIT-STR
      s REJECTION:EMIT-STR  s"  is a " REJECTION:EMIT-STR
      t COM-TYPE:KIND @ KIND-NAME REJECTION:EMIT-STR
      COCLASS-HELP STOP-DATA
   then
   JOB @ JOB-COCLASSES @ VEC:PUSH {: c:^ :}
   s c COCLASS-NAME !
   t c COCLASS-TYPE !
   e c COCLASS-FROM ! ;

\ The manifest interface of the name.
: IFACE-NAMED ( str -- ^iface )
   {: s:str :}
   JOB @ JOB-IFACES @ {: v:^ :}
   v 0 VEC:AT
   v VEC:COUNT 0 ?do
      v i VEC:AT {: f:^ :}
      f IFACE-NAME @ s STR:= if drop f then
   loop ;

: IFACE-TYPE-OF ( str -- ^COM:type ) IFACE-NAMED IFACE-TYPE @ ;

\ Whether the name is an interface whose members are called by number.
: NUMBERED? ( str -- bool )
   {: s:str :}
   s IFACE? 0= if false exit then
   s IFACE-NAMED IFACE-NUMBERED @ ;

: STATES? ( ^entry -- bool ) ENTRY-ANSWER @ STR:LEN 0<> ;

\ Adds the interface the line states as an answer, called by number.
: ADD-ANSWER ( ^entry -- )
   {: e:^ :}
   e STATES? 0= if exit then
   e e ENTRY-ANSWER @ ADD-IFACE
   true e ENTRY-ANSWER @ IFACE-NAMED IFACE-NUMBERED ! ;

\ Adds the types the lines name, the interfaces only an answer names last.
: ADD-TYPES ( -- )
   JOB @ JOB-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: e:^ :}
      e COCLASS-LINE? if e ADD-COCLASS else e e ENTRY-IFACE @ ADD-IFACE then
   loop
   v VEC:COUNT 0 ?do v i VEC:AT ADD-ANSWER loop ;

: INT-VT? ( n -- bool )
   {: vt:n :}
   vt COM:VT-I2 =  vt COM:VT-I4 = or  vt COM:VT-ERROR = or
   vt COM:VT-I1 < 0=  vt COM:VT-UINT > 0= and  or ;

: USER-KIND? ( ^COM:desc n -- bool )
   {: d:^ kind:n :}
   d COM-DESC:VT @ COM:VT-USERDEFINED =  d COM-DESC:KIND @ kind = and ;

\ The type a pointer points at, an array holds or an alias names, which
\ COM:READ-TYPE sets for each of these; each caller has read the kind.
: INNER-DESC ( ^COM:desc -- ^COM:desc )
   COM-DESC:INNER @ MATCH nullable
      none OF s" com-bind-lib.f: a pointer, array or alias type has no inner type" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

\ The type an alias names, followed until it is not an alias.
: UNALIASED ( ^COM:desc -- ^COM:desc )
   {: d:^ :}
   d COM:TKIND-ALIAS USER-KIND? 0= if d exit then
   d INNER-DESC RECURSE ;

\ The type a pointer points at or an array holds.
: INNER-TYPE ( ^COM:desc -- ^COM:desc ) INNER-DESC UNALIASED ;

: IFACE-KIND? ( ^COM:desc -- bool )
   {: d:^ :}
   d COM:TKIND-INTERFACE USER-KIND?  d COM:TKIND-DISPATCH USER-KIND? or ;

: POINTER? ( ^COM:desc -- bool ) COM-DESC:VT @ COM:VT-PTR = ;

\ An interface pointer: a manifest interface's or another.
: IFACE-CLASS ( ^COM:desc -- n )
   {: d:^ :}
   d INNER-TYPE {: in:^ :}
   in IFACE-KIND? 0= if C-NONE exit then
   in COM-DESC:NAME @ IFACE? if C-TYPED exit then
   C-UNKNOWN ;

: RECORD? ( ^COM:desc -- bool ) COM:TKIND-RECORD USER-KIND? ;

\ A SAFEARRAY whose elements are records.
: RECORDS? ( ^COM:desc -- bool )
   {: d:^ :}
   d COM-DESC:VT @ COM:VT-SAFEARRAY <> if false exit then
   d INNER-TYPE RECORD? ;

\ How a value of the type crosses a call, C-NONE when no binding maps it.
: CLASS ( ^COM:desc -- n )
   {: d:^ :}
   d COM-DESC:VT @ {: vt:n :}
   d POINTER? if d IFACE-CLASS exit then
   d RECORDS? if C-RECORDS exit then
   d COM:TKIND-ENUM USER-KIND? if C-ENUM exit then
   vt INT-VT? if C-INT exit then
   vt case
      COM:VT-BSTR of C-STR endof
      COM:VT-BOOL of C-BOOL endof
      COM:VT-R8 of C-R8 endof
      COM:VT-R4 of C-R4 endof
      COM:VT-UNKNOWN of C-UNKNOWN endof
      COM:VT-DISPATCH of C-UNKNOWN endof
      COM:VT-VARIANT of C-VARIANT endof
      COM:VT-SAFEARRAY of C-ARRAY endof
      C-NONE swap
   endcase ;

\ The classes of the numbers a cell holds.
: CELL-CLASS? ( n -- bool )
   {: c:n :}
   c C-INT = c C-ENUM = or c C-BOOL = or c C-R8 = or c C-R4 = or ;

\ An [in, out] pointer to a number or a BSTR, which crosses in a cell the
\ member reads and writes.
: CELLED? ( ^COM:param -- bool )
   {: p:^ :}
   p IN-OUT? 0= if false exit then
   p COM-PARAM:DESC @ UNALIASED {: d:^ :}
   d POINTER? 0= if false exit then
   d INNER-TYPE CLASS {: c:n :}
   c CELL-CLASS? c C-STR = or ;

\ An [in, out] pointer to a BSTR, whose cell owns the BSTR it holds.
: BSTR-CELLED? ( ^COM:param -- bool )
   {: p:^ :}
   p CELLED? 0= if false exit then
   p COM-PARAM:DESC @ UNALIASED INNER-TYPE CLASS C-STR = ;

\ An [in, out] pointer to a SAFEARRAY of records, whose slot the member
\ reads and may replace.
: RECORDS-REF? ( ^COM:param -- bool )
   {: p:^ :}
   p IN-OUT? 0= if false exit then
   p COM-PARAM:DESC @ UNALIASED {: d:^ :}
   d POINTER? 0= if false exit then
   d INNER-TYPE RECORDS? ;

\ A pointer taken crosses as CELLED?, as the caller's VARIANT or, [in, out],
\ record, updated in place, or SAFEARRAY of records, or, [in] only, as the
\ caller's bytes or an interface.
: IN-CLASS ( ^COM:param -- n )
   {: p:^ :}
   p COM-PARAM:DESC @ UNALIASED {: d:^ :}
   p CELLED? if d INNER-TYPE CLASS exit then
   p RECORDS-REF? if C-RECORDS exit then
   d POINTER? if
      d INNER-TYPE COM-DESC:VT @ COM:VT-VARIANT = if C-VARIANT-REF exit then
      p IN-OUT? d INNER-TYPE RECORD? and if C-RECORD-REF exit then
      p IN-OUT? if C-NONE exit then
      d INNER-TYPE CLASS CELL-CLASS? if C-BYTES exit then
   then
   d CLASS ;

: OUT-CLASS ( ^COM:desc -- n )
   UNALIASED {: d:^ :}
   d POINTER? 0= if C-NONE exit then
   d INNER-TYPE CLASS ;

: RETVAL? ( ^COM:param -- bool ) COM-PARAM:FLAGS @ FLAG-RETVAL and 0<> ;

: PARAM-CLASS ( ^COM:param -- n )
   {: p:^ :}
   p OUT? if p COM-PARAM:DESC @ OUT-CLASS exit then
   p IN-CLASS ;

\ An out-parameter, or an [in, out] number, BSTR or SAFEARRAY of records,
\ which is also taken.
: ANSWERED? ( ^COM:param -- bool )
   {: p:^ :}
   p OUT?  p CELLED? or  p RECORDS-REF? or ;

: RECORD-REF? ( ^COM:param -- bool ) PARAM-CLASS C-RECORD-REF = ;

\ A SAFEARRAY of records taken, [in] or [in, out].
: RECORDS-IN? ( ^COM:param -- bool )
   {: p:^ :}
   p OUT? 0=  p PARAM-CLASS C-RECORDS = and ;

\ The type a value crosses as: the parameter's own, or an answered
\ parameter's or an [in, out] record's pointee.
: VALUE-DESC ( ^COM:param -- ^COM:desc )
   {: p:^ :}
   p COM-PARAM:DESC @ UNALIASED {: d:^ :}
   p ANSWERED?  p RECORD-REF? or if d INNER-TYPE exit then
   d ;

: SINK ( ^VEC:vector<noted> n -- )
   {: v:^ i:n :}
   i 0= if exit then
   v i VEC:AT {: s:^ :}
   v i 1- VEC:AT {: t:^ :}
   s NOTED-NAME @ {: name:str :}
   s NOTED-FROM @ {: from:^ :}
   name t NOTED-NAME @ STR:< 0= if exit then
   t NOTED-NAME @ s NOTED-NAME !
   t NOTED-FROM @ s NOTED-FROM !
   name t NOTED-NAME !
   from t NOTED-FROM !
   v i 1- RECURSE ;

: NOTED? ( str ^VEC:vector<noted> -- bool )
   {: s:str v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT NOTED-NAME @ s STR:= if true unloop exit then
   loop false ;

\ Adds the name for the entry, keeping the vector sorted.
: ADD-NOTED ( str ^entry ^VEC:vector<noted> -- )
   {: s:str e:^ v:^ :}
   v VEC:PUSH {: n:^ :}
   s n NOTED-NAME !
   e n NOTED-FROM !
   v v VEC:COUNT 1- SINK ;

\ The kind of the library's type of the name, -1 when it declares none.
: KIND-IN-LIB ( str -- n )
   {: s:str :}
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   found 0= if -1 exit then
   ARENA@ ti COM:READ-TYPE COM-TYPE:KIND @ ;

\ Notes the enum or record `d` of parameter i once, after checking the library
\ declares it: its words are written from the library's own type.
: NOTE-TYPE ( ^entry ^COM:func n ^COM:desc ^VEC:vector<noted> -- )
   {: e:^ f:^ i:n d:^ v:^ :}
   d COM-DESC:NAME @ {: s:str :}
   s v NOTED? if exit then
   s KIND-IN-LIB d COM-DESC:KIND @ <> if e f i d REJECT-FOREIGN then
   s e v ADD-NOTED ;

: USE ( n -- )
   JOB @ JOB-USES {: u:^ :}
   u @ or u ! ;

: USES? ( n -- bool ) JOB @ JOB-USES @ and 0<> ;

\ The library's type of the name, which the library declares.
: TYPE-NAMED ( str -- ^COM:type )
   {: s:str :}
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE drop {: ti:COM:unknown :}
   ARENA@ ti COM:READ-TYPE ;

\ How a record's field of the type is copied, C-NONE when no binding maps
\ it: a DATE as an R8, the OLE date number.
: FIELD-CLASS ( ^COM:desc -- n )
   UNALIASED {: d:^ :}
   d RECORD? if C-RECORD exit then
   d COM-DESC:VT @ COM:VT-DATE = if C-R8 exit then
   d CLASS {: c:n :}
   c C-ARRAY =  c C-RECORDS = or if C-NONE exit then
   c ;

: FIELD-HELP ( -- )
   s" the bindings map a record's integer, enum, BOOL, R4, R8, DATE, BSTR, VARIANT, interface and record fields; drop the member from the manifest"
   STOP-DATA ;

\ Rejects the member, whose parameter reaches record `r`'s field `x`, of a
\ type no binding maps.
: REJECT-FIELD ( ^entry str ^COM:var -- )
   {: e:^ r:str x:^ :}
   e ENTRY-OPEN
   s" has a record field of a type no binding maps" REJECTION:EMIT-STR
   s" field" REJECTION:NOTE
   r REJECTION:EMIT-STR  s" ." REJECTION:EMIT-STR
   x COM-VAR:NAME @ REJECTION:EMIT-STR
   s" type" REJECTION:NOTE  x COM-VAR:DESC @ DESC-TEXT
   FIELD-HELP ;

\ The helper a field's reader calls, 0 for none.
: FIELD-READER ( ^COM:desc -- n )
   UNALIASED COM-DESC:VT @ case
      COM:VT-I1 of USE-I1-FIELD endof
      COM:VT-I2 of USE-I2-FIELD endof
      0 swap
   endcase ;

\ Notes the record `d` parameter k reaches, then each record its fields
\ hold; a field no binding maps rejects the member.
: NOTE-RECORD ( ^entry ^COM:func n ^COM:desc -- )
   {: e:^ f:^ k:n d:^ :}
   JOB @ JOB-RECORDS @ {: v:^ :}
   d COM-DESC:NAME @ {: s:str :}
   s v NOTED? if exit then
   e f k d v NOTE-TYPE
   s TYPE-NAMED COM-TYPE:VARS @ {: vars:^ :}
   vars VEC:COUNT 0 ?do
      vars i VEC:AT {: x:^ :}
      x COM-VAR:DESC @ {: t:^ :}
      t FIELD-CLASS {: c:n :}
      c C-NONE = if e s x REJECT-FIELD then
      t FIELD-READER USE
      c C-RECORD = if e f k t UNALIASED RECURSE then
   loop ;

\ The enum or record parameter i's value names, or its array's elements do.
: NOTE-TYPES ( ^entry ^COM:func n ^COM:desc -- )
   {: e:^ f:^ i:n d:^ :}
   d UNALIASED {: t:^ :}
   t COM:TKIND-ENUM USER-KIND? if e f i t JOB @ JOB-ENUMS @ NOTE-TYPE then
   t RECORD? if e f i t NOTE-RECORD then
   t COM-DESC:VT @ COM:VT-SAFEARRAY = if e f i t INNER-DESC RECURSE then ;

\ The helper reading an integer out-parameter's zeroed cell at its VARTYPE's
\ width and sign.
: INT-READER ( n -- n )
   case
      COM:VT-I1 of USE-I1-AT endof
      COM:VT-I2 of USE-I2-AT endof
      COM:VT-I4 of USE-I4-AT endof
      COM:VT-INT of USE-I4-AT endof
      COM:VT-UI1 of USE-U1-AT endof
      COM:VT-UI2 of USE-U2-AT endof
      COM:VT-I8 of USE-I8-AT endof
      COM:VT-UI8 of USE-I8-AT endof
      USE-U4-AT swap
   endcase ;

\ The helper reading an out-parameter of class c; 0 for a VARIANT, answered
\ as its slot.
: READER ( ^COM:param n -- n )
   {: p:^ c:n :}
   c case
      C-STR of USE-BSTR-AT endof
      C-INT of p VALUE-DESC COM-DESC:VT @ INT-READER endof
      C-ENUM of USE-I4-AT endof
      C-BOOL of USE-BOOL-AT endof
      C-R8 of USE-R8-AT endof
      C-R4 of USE-R4-AT endof
      C-UNKNOWN of USE-UNKNOWN-AT endof
      C-TYPED of USE-UNKNOWN-AT endof
      C-ARRAY of USE-ARRAY-AT endof
      C-RECORDS of USE-ARRAY-AT endof
      0 swap
   endcase ;

: NOTE-USES ( ^COM:param n -- )
   {: p:^ c:n :}
   p RECORDS-IN? if
      USE-RECORDS-IN USE  USE-VECTOR USE  USE-ARRAY-AT USE
   then
   p ANSWERED? if
      p BSTR-CELLED? if USE-BSTR-CELL USE exit then
      c C-STR = c CELL-CLASS? or if USE-OUT-CELL USE then
      c C-RECORDS = if USE-VECTOR USE then
      p c READER USE
      exit
   then
   c C-BOOL = if USE-PASS-BOOL USE then
   c C-UNKNOWN = c C-TYPED = or if USE-UNKNOWN-N USE then
   c C-ARRAY =  c C-RECORDS = or if USE-ARRAY-N USE then
   c C-VARIANT = if USE-COPY USE then
   c C-RECORD-REF = if USE-NATIVE-RECORD USE then ;

\ The reader of an object that must be VT_DISPATCH, and of an array of them.
: USE-DISPATCH ( -- ) USE-OBJECT-AT USE  USE-DISPATCH-AT USE ;

: USE-DISPATCHES ( -- ) USE-DISPATCH  USE-DISPATCHES-AT USE  USE-VECTOR USE ;

\ As NOTE-USES, for a member called by number.
: NOTE-NUMBERED ( ^COM:param n -- )
   {: p:^ c:n :}
   p ANSWERED? 0= if exit then
   c C-UNKNOWN = c C-TYPED = or if USE-OBJECT-AT USE then
   c C-TYPED = if
      p VALUE-DESC INNER-TYPE COM-DESC:NAME @ NUMBERED? if USE-DISPATCH then
   then ;

\ Notes the readers of the member's parameter, of class c.
: NOTE-READERS ( ^entry ^COM:param n -- )
   {: e:^ p:^ c:n :}
   e ENTRY-IFACE @ NUMBERED? {: numbered:bool :}
   e STATES? p RETVAL? and if
      c C-VARIANT = if USE-DISPATCHES exit then
      numbered if USE-DISPATCH exit then
   then
   p c numbered if NOTE-NUMBERED else NOTE-USES then ;

\ What COM:DISPATCH-CALL cannot pass that the parameter is, empty for none.
: UNPASSED ( ^COM:param -- str )
   {: p:^ :}
   p PARAM-CLASS {: c:n :}
   c C-BYTES = if s" a pointer to raw numbers" exit then
   c C-RECORD-REF = if s" a record" exit then
   c C-RECORDS = if s" an array of records" exit then
   c C-ARRAY =  p OUT? and  p RETVAL? 0= and if
      p VALUE-DESC INNER-TYPE {: d:^ :}
      d CLASS {: in:n :}
      in CELL-CLASS?  in C-STR = or  in C-UNKNOWN = or  in C-TYPED = or
      d COM-DESC:VT @ COM:VT-DATE = or 0= if
         s" an [out] array of a type COM:REF>VARIANT does not take" exit
      then
   then
   s" " ;

\ Opens the rejection of a member of an interface called by number.
: UNNUMBERED-OPEN ( ^entry -- )
   {: e:^ :}
   e ENTRY-OPEN
   s" cannot be called by its number, as a member of " REJECTION:EMIT-STR
   e ENTRY-IFACE @ REJECTION:EMIT-STR
   s" , which a line names as an answer, is: " REJECTION:EMIT-STR ;

: UNNUMBERED-HELP ( -- )
   s" drop the member from the manifest, or the interface as an answer"
   STOP-DATA ;

: CHECK-PASSED ( ^entry ^COM:func n -- )
   {: e:^ f:^ i:n :}
   f COM-FUNC:PARAMS @ i VEC:AT UNPASSED {: s:str :}
   s STR:LEN 0= if exit then
   e UNNUMBERED-OPEN
   s" it has " REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   f i PARAM-NOTE
   UNNUMBERED-HELP ;

\ A putref: COM:DISPATCH-CALL names the value of a put alone.
: CHECK-PUTREF ( ^entry ^COM:func -- )
   {: e:^ f:^ :}
   f COM-FUNC:INVOKE @ INVOKE-PUTREF <> if exit then
   e UNNUMBERED-OPEN
   s" it is a putref" REJECTION:EMIT-STR
   UNNUMBERED-HELP ;

\ Whether the GUID's 16 bytes are all 0, GUID_NULL, the GUID of a record
\ the library gives none.
: NULL-GUID? ( ^u8 -- bool )
   {: g:^ :}
   16 0 ?do g i + c@ 0<> if false unloop exit then loop
   true ;

\ Rejects parameter i of the member, an array going in of record `r`, which
\ has no GUID to find its IRecordInfo by.
: CHECK-GUID ( ^entry ^COM:func n str -- )
   {: e:^ f:^ i:n r:str :}
   r TYPE-NAMED COM-TYPE:GUID @ NULL-GUID? 0= if exit then
   e ENTRY-OPEN
   s" takes an array of record " REJECTION:EMIT-STR  r REJECTION:EMIT-STR
   s" , which has no GUID" REJECTION:EMIT-STR
   f i PARAM-NOTE
   s" an array going in is made with its record's IRecordInfo, which COM finds by the record's GUID; drop the member from the manifest"
   STOP-DATA ;

: CHECK-PARAM ( ^entry ^COM:func n -- )
   {: e:^ f:^ i:n :}
   f COM-FUNC:PARAMS @ i VEC:AT {: p:^ :}
   p PARAM-CLASS {: c:n :}
   c C-NONE = if e f i REJECT-PARAM then
   e ENTRY-IFACE @ NUMBERED? if e f i CHECK-PASSED then
   e p c NOTE-READERS
   e f i p VALUE-DESC NOTE-TYPES
   p RECORDS-IN? if e f i p VALUE-DESC INNER-TYPE COM-DESC:NAME @ CHECK-GUID then ;

: CHECK-FUNC ( ^entry ^COM:func -- )
   {: e:^ f:^ :}
   f COM-FUNC:RESULT @ COM-DESC:VT @ COM:VT-HRESULT <> if e f REJECT-RESULT then
   e ENTRY-IFACE @ NUMBERED? if
      e f CHECK-PUTREF  USE-NUMBER USE  USE-VECTOR USE
   then
   f COM-FUNC:PARAMS @ VEC:COUNT 0 ?do e f i CHECK-PARAM loop ;

: BIND ( ^entry ^COM:func -- )
   {: e:^ f:^ :}
   e f CHECK-FUNC
   JOB @ JOB-BINDS @ VEC:PUSH {: b:^ :}
   e ENTRY-IFACE @ b BIND-IFACE !
   f b BIND-FUNC !
   e b BIND-FROM ! ;

\ Binds each of the type's own functions of the entry's member; answers how
\ many.
: BIND-OWN ( ^entry ^COM:type -- n )
   {: e:^ t:^ :}
   t COM-TYPE:FUNCS @ {: v:^ :}
   0 v VEC:COUNT 0 ?do
      v i VEC:AT {: f:^ :}
      f COM-FUNC:NAME @ e ENTRY-MEMBER @ STR:= if e f BIND 1+ then
   loop ;

\ The type's base's vtable interface, and true; false when the base is not in
\ the library or has no vtable.
: BASE ( ^COM:type -- ^COM:type bool )
   {: t:^ :}
   t COM-TYPE:BASES @ {: v:^ :}
   v VEC:COUNT 0= if t false exit then
   ARENA@ JOB @ JOB-LIB @ v 0 VEC:AT @ COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   found 0= if t false exit then
   ti VTABLE-OF ;

\ Binds the functions of the entry's member in the type or its nearest base
\ that declares any; answers how many.
: BIND-IN ( ^entry ^COM:type -- n )
   {: e:^ t:^ :}
   e t BIND-OWN {: n:n :}
   n 0<> if n exit then
   t BASE {: b:^ found:bool :}
   found 0= if 0 exit then
   e b RECURSE ;

\ Whether the type derives from IDispatch, whose Invoke takes a member's
\ number.
: DISPATCHES? ( ^COM:type -- bool )
   {: t:^ :}
   t COM-TYPE:BASES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT @ s" IDispatch" STR:= if true unloop exit then
   loop
   t BASE {: b:^ found:bool :}
   found 0= if false exit then
   b RECURSE ;

\ The type the function answers as its [retval], none for no [retval].
: RETVAL-DESC ( ^COM:func -- nullable<COM:desc> )
   COM-FUNC:PARAMS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: p:^ :}
      p COM-PARAM:DESC @ UNALIASED {: d:^ :}
      p RETVAL? d POINTER? and if d INNER-TYPE NULLABLE:SOME unloop exit then
   loop
   NULLABLE:NONE ;

\ What the member of the name answers in the type or its nearest base that
\ declares one, none for nothing, and whether any declares it.
: MEMBER-ANSWER ( ^COM:type str -- nullable<COM:desc> bool )
   {: t:^ s:str :}
   t COM-TYPE:FUNCS @ {: v:^ :}
   false v VEC:COUNT 0 ?do
      v i VEC:AT {: f:^ :}
      f COM-FUNC:NAME @ s STR:= if
         drop true
         f RETVAL-DESC {: d:nullable<COM:desc> :}
         d NULLABLE:SOME? if drop d true unloop exit then
      then
   loop
   if NULLABLE:NONE true exit then
   t BASE {: b:^ found:bool :}
   found 0= if NULLABLE:NONE false exit then
   b s RECURSE ;

\ Whether the type is a pointer to the interface of the name.
: POINTS-TO? ( ^COM:desc str -- bool )
   {: d:^ s:str :}
   d POINTER? 0= if false exit then
   d INNER-TYPE {: in:^ :}
   in IFACE-KIND?  in COM-DESC:NAME @ s STR:= and ;

\ The name of the member that must type the entry's stated answer.
: TWIN$ ( ^entry -- str )
   {: e:^ :}
   ARENA@ ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" I" v VEC:APPEND  e ENTRY-MEMBER @ v VEC:APPEND
   v VEC:BYTES ;

\ Writes what the library says of the entry's interface's member `m`.
: SAID ( ^entry str nullable<COM:desc> bool -- )
   {: e:^ m:str d:nullable<COM:desc> found:bool :}
   e ENTRY-IFACE @ REJECTION:EMIT-STR
   found 0= if
      s"  has no member " REJECTION:EMIT-STR m REJECTION:EMIT-STR exit
   then
   s" ." REJECTION:EMIT-STR  m REJECTION:EMIT-STR
   s"  answers " REJECTION:EMIT-STR
   d MATCH nullable
      none OF s" nothing" REJECTION:EMIT-STR ENDOF
      some OF DESC-TEXT ENDOF
   ;MATCH ;

: STATED-HELP ( -- )
   s" state an answer only of a member the library types as an IDispatch or a VARIANT, and as the interface its member I and that name answers"
   STOP-DATA ;

\ Rejects the entry unless the library types its answer, in the member named I
\ and the entry's member's name, as the interface it states.
: CHECK-TWIN ( ^entry -- )
   {: e:^ :}
   e TWIN$ {: m:str :}
   e ENTRY-IFACE @ IFACE-TYPE-OF m MEMBER-ANSWER {: d:nullable<COM:desc> found:bool :}
   d MATCH nullable
      none OF ENDOF
      some OF e ENTRY-ANSWER @ POINTS-TO? if exit then ENDOF
   ;MATCH
   e ENTRY-OPEN
   s" states an answer the library does not: " REJECTION:EMIT-STR
   e m d found SAID
   STATED-HELP ;

\ Whether the library types the answer as an IDispatch or a VARIANT.
: UNTYPED? ( ^COM:desc -- bool )
   {: d:^ :}
   d COM-DESC:VT @ {: vt:n :}
   vt COM:VT-DISPATCH =  vt COM:VT-VARIANT = or  d s" IDispatch" POINTS-TO? or ;

\ Rejects the entry when the library types what its member answers.
: CHECK-UNTYPED ( ^entry -- )
   {: e:^ :}
   e ENTRY-MEMBER @ {: m:str :}
   e ENTRY-IFACE @ IFACE-TYPE-OF m MEMBER-ANSWER {: d:nullable<COM:desc> found:bool :}
   d MATCH nullable
      none OF ENDOF
      some OF UNTYPED? if exit then ENDOF
   ;MATCH
   e ENTRY-OPEN
   s" states an answer that is not an IDispatch or a VARIANT: " REJECTION:EMIT-STR
   e m d found SAID
   STATED-HELP ;

\ Rejects a stated answer that is wrong, or that no call by number reaches.
: CHECK-ANSWER ( ^entry -- )
   {: e:^ :}
   e STATES? 0= if exit then
   e CHECK-TWIN
   e CHECK-UNTYPED
   e ENTRY-ANSWER @ {: s:str :}
   s IFACE-TYPE-OF DISPATCHES? if exit then
   e ENTRY-OPEN
   s" states an answer no member can be called on by its number: " REJECTION:EMIT-STR
   s REJECTION:EMIT-STR s"  does not derive from IDispatch" REJECTION:EMIT-STR
   s" drop the interface from the line and cast the answer to it with its >STEM word" STOP-DATA ;

: BIND-ENTRY ( ^entry -- )
   {: e:^ :}
   e ENTRY-IFACE @ {: iname:str :}
   e iname IFACE-TYPE-OF BIND-IN 0<> if e CHECK-ANSWER exit then
   e ENTRY-OPEN
   s" names no member of " REJECTION:EMIT-STR  iname REJECTION:EMIT-STR
   s"  or its bases" REJECTION:EMIT-STR
   s" name a member the type library declares" STOP-DATA ;

: BIND-ENTRIES ( -- )
   JOB @ JOB-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: e:^ :}
      e COCLASS-LINE? 0= if e BIND-ENTRY then
   loop ;

\ Whether CommandLineToArgvW reads the argument back from its bytes alone:
\ it is not empty and holds no space, tab, newline, vertical tab or quote.
: PLAIN? ( str -- bool )
   {: s:str :}
   s STR:LEN 0<>
   s 32 STR:COUNT-CHAR  s 9 STR:COUNT-CHAR +  s 10 STR:COUNT-CHAR +
   s 11 STR:COUNT-CHAR +  s [char] " STR:COUNT-CHAR +  0= and ;

: +BACKSLASHES ( n -- ) 0 ?do [char] \ +BYTE loop ;

\ One byte of a quoted argument after `run` backslashes not yet written;
\ answers the backslashes still held. Those before a quote are doubled and
\ the quote escaped.
: +QUOTED-BYTE ( n n -- n )
   {: run:n c:n :}
   c [char] \ = if run 1+ exit then
   c [char] " = if run 2 * 1+ +BACKSLASHES c +BYTE 0 exit then
   run +BACKSLASHES c +BYTE 0 ;

\ The argument between quotes, the backslashes before the closing quote
\ doubled.
: +QUOTED ( str -- )
   {: s:str :}
   [char] " +BYTE
   0 s STR:LEN 0 ?do s i BYTE-AT +QUOTED-BYTE loop
   2 * +BACKSLASHES [char] " +BYTE ;

: +ARG ( str -- ) dup PLAIN? if +$ exit then +QUOTED ;

\ The SHA-256 of the library file's bytes, read at its full path.
: +DIGEST ( -- )
   JOB @ JOB-FULL @ LIB-FILE {: f:str :}
   ARENA@ ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   f v FS:READ-FILE+ 0= if
      s" E-COM-BIND" REJECTION:OPEN
      s" cannot read the type library file " REJECTION:EMIT-STR
      f REJECTION:EMIT-STR
      REJECTION:HELP
      s" give --typelib the library file's path, whose SHA-256 the header records"
      REJECTION:EMIT-STR
      EXIT-STATUS:NOINPUT REJECTION:STOP
   then
   s" \ SHA-256: " +$ v VEC:BYTES JOB @ JOB-TEXT @ SHA256:HEX+ s" " +LINE ;

\ The command line the tool runs with, the program's name first.
: +COMMAND ( -- )
   s" \ Command:" +$
   ARGC 0 ?do s"  " +$ i ARGV$ +ARG loop
   s" " +LINE ;

\ Rejects the library whose name holds a carriage return or line feed, which
\ would end the header's Library line.
: REJECT-NAME-BREAK ( -- )
   s" E-COM-BIND" REJECTION:OPEN
   s" the type library " REJECTION:EMIT-STR  LIB-ARG
   s"  has a name holding a carriage return or line feed" REJECTION:EMIT-STR
   s" the file's header writes the library's name on a comment line; name another library"
   STOP-DATA ;

\ The header, each fact once.
: +PROVENANCE ( -- )
   JOB @ {: j:^ :}
   ARENA@ j JOB-LIB @ COM:TYPELIB-NAME {: name:str :}
   name SPANS-LINES? if REJECT-NAME-BREAK then
   s" \ COM bindings written by tools/com-bind.f." +LINE
   s" \ Library: " +$ name +LINE
   GIVEN-TYPELIB GIVEN? if s" \ Type library: " +$ j JOB-TYPELIB @ +LINE then
   s" \ LIBID: " +$ +LIB-ID s" " +LINE
   GIVEN-TYPELIB GIVEN? if +DIGEST then
   s" \ Manifest: " +$ j JOB-MANIFEST @ +LINE
   +COMMAND
   s" \ Generated by the command above; never edit it by hand." +LINE ;

: +HEAD ( -- )
   +PROVENANCE
   s" HB-TARGET-WINDOWS? ?TARGET" +LINE
   s" require src/lib/com.f" +LINE
   s" require src/lib/com-variant.f" +LINE
   USE-NUMBER USES? if s" require src/lib/com-dispatch.f" +LINE then
   USE-RECORDS-IN USES? if s" require src/lib/com-typelib.f" +LINE then
   s" require src/lib/arena.f" +LINE
   s" require src/lib/ffi-abi.f" +LINE
   s" require src/lib/float32.f" +LINE
   s" require src/lib/ieee754.f" +LINE
   s" require src/lib/le.f" +LINE
   USE-DISPATCH-AT USES? if s" require src/lib/reason.f" +LINE then
   USE-VECTOR USES? if s" require src/lib/vector.f" +LINE then
   GIVEN-BSTR-OPTION GIVEN? if s" require src/lib/adt/option.f" +LINE then
   GIVEN-CAST GIVEN? if s" require " +$ JOB @ JOB-CAST-FILE @ +LINE then
   s" " +LINE
   s" package " +$ JOB @ JOB-PACKAGE @ +LINE ;

\ False for the type names --strip can leave that NEWTYPE rejects: empty,
\ starting with no letter, or one letter, a type variable.
: DECLARABLE? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s 0 BYTE-AT LOWER? 0= if false exit then
   s TYPE-NAME:FAMILY-RESERVED? 0= ;

: STRIPS-TO ( str -- )
   {: s:str :}
   s STR:LEN 0= if s" an empty name" REJECTION:EMIT-STR exit then
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR  s" `, a" REJECTION:EMIT-STR
   s 0 BYTE-AT LOWER? 0= if s"  name with no first letter" REJECTION:EMIT-STR exit then
   s STR:LEN 1 = if
      s"  one-letter name, which Habu reads as a type variable" REJECTION:EMIT-STR exit
   then
   s"  name Habu reserves" REJECTION:EMIT-STR ;

\ The text written from `at`.
: WRITTEN ( n -- str )
   {: at:n :}
   JOB @ JOB-TEXT @ VEC:BYTES at TEXT-COUNT at - STR:SLICE ;

\ Rejects the interface's type name, written from `at`, when Habu cannot
\ declare it.
: REJECT-TYPE-NAME ( ^iface n -- )
   {: f:^ at:n :}
   at WRITTEN {: s:str :}
   s DECLARABLE? if exit then
   f IFACE-FROM @ ENTRY-OPEN
   s" names interface `" REJECTION:EMIT-STR  f IFACE-NAME @ REJECTION:EMIT-STR
   s" `, which strips to " REJECTION:EMIT-STR  s STRIPS-TO
   s" give a shorter --strip" STOP-DATA ;

: +IFACE ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   f IFACE-FROM @ {: e:^ :}
   s" " +LINE
   s" NEWTYPE " +$ TEXT-COUNT {: at:n :}
   e [: s +TYPE-NAME ;] +TYPE-NAMED f at REJECT-TYPE-NAME s" " +LINE
   s" GUID: " +$ e [: s +STEM s" -IID" +$ ;] +NAMED s"  " +$
   f IFACE-TYPE @ COM-TYPE:GUID @ +GUID s" " +LINE ;

: +COCLASS ( ^coclass -- )
   {: c:^ :}
   c COCLASS-NAME @ {: s:str :}
   s" " +LINE
   s" \ coclass " +$ s +LINE
   s" GUID: " +$ c COCLASS-FROM @ [: s true +KEBAB s" -CLSID" +$ ;] +NAMED
   s"  " +$ c COCLASS-TYPE @ COM-TYPE:GUID @ +GUID s" " +LINE ;

\ The unchecked downcast, private: a caller's route is the checked cast.
: +DOWNCAST ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   s" CAST: UNKNOWN>" +$ s +STEM s"  ( COM:unknown -- " +$ s +TYPE-NAME s"  )" +LINE ;

\ The upcast, public: a caller passes the interface as COM:unknown with it.
: +UPCAST ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   s" CAST: " +$ f IFACE-FROM @ [: s +STEM s" >UNKNOWN" +$ ;] +NAMED
   s"  ( " +$ s +TYPE-NAME s"  -- COM:unknown )" +LINE ;

\ The null pointer of the interface's type, public: a caller passes it, as
\ COM:NULL for a COM:unknown, for an argument that names no object.
: +NULL ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   s" : " +$ f IFACE-FROM @ [: s" NULL-" +$ s +STEM ;] +NAMED
   s"  ( -- " +$ s +TYPE-NAME s"  ) COM:NULL UNKNOWN>" +$ s +STEM s"  ;" +LINE ;

\ What a cast calls with the interface's IID, followed by a blank: COM:QUERY,
\ or the --cast word given the interface's name in the library.
: +CASTER ( str -- )
   {: s:str :}
   GIVEN-CAST GIVEN? 0= if s" COM:QUERY " +$ exit then
   s\" s\" " +$ s +$ s\" \" " +$ JOB @ JOB-CAST-WORD @ +$ s"  " +$ ;

\ The checked cast: NULL-STEM for a null COM:unknown, calling nothing, as
\ .NET's `:?>` answers null for null; else QUERY, or the --cast word.
: +QUERY ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   s" " +LINE
   s" : " +$ f IFACE-FROM @ [: s" >" +$ s +STEM ;] +NAMED
   s"  ( ^ARENA:arena COM:unknown -- " +$ s +TYPE-NAME s"  )" +LINE
   s"    dup COM:NULL? if 2drop NULL-" +$ s +STEM s"  exit then" +LINE
   s"    " +$ s +STEM s" -IID " +$ s +CASTER s" UNKNOWN>" +$ s +STEM s"  ;" +LINE ;

: HELPER-LINE ( n -- str )
   case
      USE-UNKNOWN-N of s" CAST: UNKNOWN>N ( COM:unknown -- n )" endof
      USE-ARRAY-N of s" CAST: ARRAY>N ( COM:array -- n )" endof
      USE-PASS-BOOL of s" : PASS-BOOL ( COM:call bool -- COM:call ) bool>n COM:PASS ;" endof
      USE-BSTR-AT of
         GIVEN-BSTR-OPTION GIVEN? if
            s" : BSTR@ ( ^ARENA:arena ^n -- option<str> ) @ COM:BSTR>? ;"
         else
            s" : BSTR@ ( ^ARENA:arena ^n -- str ) @ COM:BSTR> ;"
         then
      endof
      USE-I1-AT of s" : I1@ ( ^n -- n ) @ $FF and $80 xor $80 - ;" endof
      USE-I2-AT of s" : I2@ ( ^n -- n ) @ $FFFF and $8000 xor $8000 - ;" endof
      USE-I4-AT of s" : I4@ ( ^n -- n ) BYTE-VIEW LE:S32@ ;" endof
      USE-U1-AT of s" : U1@ ( ^n -- n ) @ $FF and ;" endof
      USE-U2-AT of s" : U2@ ( ^n -- n ) @ $FFFF and ;" endof
      USE-U4-AT of s" : U4@ ( ^n -- n ) BYTE-VIEW LE:U32@ ;" endof
      USE-I8-AT of s" : I8@ ( ^n -- n ) @ ;" endof
      USE-BOOL-AT of s" : BOOL@ ( ^n -- bool ) @ $FFFF and 0<> ;" endof
      USE-R8-AT of s" : R8@ ( ^n -- r ) @ IEEE754:BITS>F64 ;" endof
      USE-R4-AT of s" : R4@ ( ^n -- r ) BYTE-VIEW LE:U32@ F32:WIDEN ;" endof
      USE-UNKNOWN-AT of s" : UNKNOWN@ ( ^COM:unknown -- COM:unknown ) @ ;" endof
      USE-ARRAY-AT of s" : ARRAY@ ( ^COM:array -- COM:array ) @ ;" endof
      USE-I1-FIELD of s" : I1-FIELD@ ( ^u8 -- n ) c@ $80 xor $80 - ;" endof
      USE-I2-FIELD of s" : I2-FIELD@ ( ^u8 -- n ) LE:U16@ $8000 xor $8000 - ;" endof
      s" " swap
   endcase ;

: HELPER-NAME ( n -- str )
   HELPER-LINE [char] ( 2 STR:SPLIT-NEXT drop drop STR:TRIM ;

: +LINES ( -- )
   USE-I2-FIELD 2 * 1 ?do
      i USES? if i HELPER-LINE +LINE then
   i +loop ;

: +OUT-CELL ( -- )
   USE-OUT-CELL USES? 0= if exit then
   s" " +LINE
   s" \ A zeroed cell an out-parameter's value is written into; an [in, out]" +LINE
   s" \ number is stored in it first and read back from it after the call." +LINE
   s" : OUT-CELL ( ^ARENA:arena -- ^n )" +LINE
   s"    1 cells ARENA:ALLOC drop CELL-VIEW 0 over ! ;" +LINE ;

: +COPY ( -- )
   USE-COPY USES? 0= if exit then
   s" " +LINE
   s" \ A VARIANT passed by value: a copy in the arena, the x64 VARIANT's 24" +LINE
   s" \ bytes, which the caller still owns." +LINE
   s" : VALUE-COPY ( ^ARENA:arena ^COM:value -- n )" +LINE
   s"    {: a:^ v:^ :}" +LINE
   s"    a 24 ARENA:ALLOC drop {: c:^ :}" +LINE
   s"    v BYTE-VIEW c 24 BYTE-COPY" +LINE
   s"    c FFI:>CELL ;" +LINE ;

: +BSTR-CELL ( -- )
   USE-BSTR-CELL USES? 0= if exit then
   s" " +LINE
   s" \ A cell holding a new BSTR of the text, for an [in, out] BSTR; it frees" +LINE
   s" \ whatever BSTR the member left in it when the arena is released." +LINE
   s" : BSTR-CELL ( ^ARENA:arena str -- ^u8 )" +LINE
   s"    {: a:^ s:str :}" +LINE
   s"    a 1 cells [: COM:FREE-STR-FIELD ;] ARENA:ALLOC-DISPOSE drop {: c:^ :}" +LINE
   s"    0 c LE:U64!" +LINE
   s"    s c COM:STR>FIELD" +LINE
   s"    c ;" +LINE ;

: +OPTION-FIELD ( -- )
   USE-OPTION-FIELD USES? 0= if exit then
   s" " +LINE
   s" \ A new BSTR of the text into a zero field of a native record; none leaves" +LINE
   s" \ it null." +LINE
   s" : STR?>FIELD ( option<str> ^u8 -- )" +LINE
   s"    {: s:option<str> p:^ :}" +LINE
   s"    s MATCH option" +LINE
   s"       none OF ENDOF" +LINE
   s"       some OF p COM:STR>FIELD ENDOF" +LINE
   s"    ;MATCH ;" +LINE ;

: +NATIVE-RECORD ( -- )
   USE-NATIVE-RECORD USES? 0= if exit then
   s" " +LINE
   s" \ A zeroed native record of n bytes for an [in, out] record, whose fields" +LINE
   s" \ the quotation gives back when the arena is released." +LINE
   s" : NATIVE-RECORD ( ^ARENA:arena n [ ^u8 -- ] -- ^u8 )" +LINE
   s"    ARENA:ALLOC-DISPOSE {: p:^ len:n :}" +LINE
   s"    0 >U8 p len SPAN:MAKE SPAN:FILL" +LINE
   s"    p ;" +LINE ;

: +NUMBER ( -- )
   USE-NUMBER USES? 0= if exit then
   s" " +LINE
   s" \ A member called by its number, IDispatch's Invoke: READ# is its flags for a" +LINE
   s" \ method or a property read, NEW-ARGS its arguments, in order, and +ARG an" +LINE
   s" \ empty VARIANT added to them." +LINE
   s" COM:DISPATCH-METHOD COM:DISPATCH-PROPERTYGET or constant READ#" +LINE
   s" : NEW-ARGS ( ^ARENA:arena -- ^VEC:vector<^COM:value> )" +LINE
   s"    ARENA:ALLOCATOR 0 [type] ^COM:value VEC:NEW ;" +LINE
   s" : +ARG ( ^ARENA:arena ^VEC:vector<^COM:value> -- ^COM:value )" +LINE
   s"    {: a:^ args:^ :}" +LINE
   s"    a COM:VARIANT {: v:^ :}" +LINE
   s"    v args VEC:PUSH !" +LINE
   s"    v ;" +LINE ;

: +OBJECT-AT ( -- )
   USE-OBJECT-AT USES? 0= if exit then
   s" " +LINE
   s" \ The object a VARIANT holds, null for VT_EMPTY." +LINE
   s" : OBJECT@ ( ^ARENA:arena ^COM:value -- COM:unknown )" +LINE
   s"    dup COM:VARIANT-TYPE COM:VT-EMPTY = if 2drop COM:NULL exit then" +LINE
   s"    COM:VARIANT>UNKNOWN ;" +LINE ;

: +DISPATCH-AT ( -- )
   USE-DISPATCH-AT USES? 0= if exit then
   s" " +LINE
   s" \ As OBJECT@, for an object called by member number: one held as VT_UNKNOWN," +LINE
   s" \ which may not be its IDispatch, throws E-VARIANT too." +LINE
   s" : DISPATCH@ ( ^ARENA:arena ^COM:value -- COM:unknown )" +LINE
   s"    dup COM:VARIANT-TYPE COM:VT-UNKNOWN = if" +LINE
   s\"       s\" expected DISPATCH, found UNKNOWN; a call by member number needs the object's IDispatch\"" +LINE
   s"       COM:E-VARIANT REASON:THROW" +LINE
   s"    then" +LINE
   s"    OBJECT@ ;" +LINE ;

: +DISPATCHES-AT ( -- )
   USE-DISPATCHES-AT USES? 0= if exit then
   s" " +LINE
   s" \ The objects of the array a VARIANT holds, each read as DISPATCH@ reads one" +LINE
   s" \ and made its type by the quotation; none for VT_EMPTY." +LINE
   s" : DISPATCHES@ ( ^ARENA:arena ^COM:value width<t> [ COM:unknown -- t ] -- ^VEC:vector<t> )" +LINE
   s"    {: a:^ v:^ w typed :}" +LINE
   s"    a ARENA:ALLOCATOR 0 w VEC:NEW {: out:^ :}" +LINE
   s"    v COM:VARIANT-TYPE COM:VT-EMPTY = if out exit then" +LINE
   s"    v COM:VARIANT>ARRAY {: arr:COM:array :}" +LINE
   s"    a COM:VARIANT {: x:^ :}" +LINE
   s"    arr COM:ARRAY-COUNT 0 ?do" +LINE
   s"       arr i x COM:ELEMENT>VARIANT" +LINE
   s"       a x DISPATCH@ typed execute  out VEC:PUSH !" +LINE
   s"    loop" +LINE
   s"    out ;" +LINE ;

\ The constant name no definition can take, and why.
: UNDEFINABLE ( str -- )
   {: s:str :}
   s STR:LEN 0= if s" an empty name" REJECTION:EMIT-STR exit then
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" `, a keyword or a number, which no definition can take" REJECTION:EMIT-STR ;

\ Rejects the constant for `stem` and `tail`, written from `at`, when no
\ definition can take its name.
: REJECT-CONSTANT ( ^entry str str n -- )
   {: e:^ stem:str tail:str at:n :}
   at WRITTEN {: s:str :}
   s STR:LEN 0<>  s CHECKER-RESOLVE:DEF-NAME-BAD? 0=  and if exit then
   e ENTRY-OPEN
   s" writes the constant for `" REJECTION:EMIT-STR  stem REJECTION:EMIT-STR
   tail STR:LEN 0<> if s" ." REJECTION:EMIT-STR  tail REJECTION:EMIT-STR then
   s" ` as " REJECTION:EMIT-STR  s UNDEFINABLE
   s" the bindings name a constant after its enum member or record field; drop the member from the manifest"
   STOP-DATA ;

: +CONSTANT ( n str str ^entry -- )
   {: v:n stem:str tail:str e:^ :}
   v +N s"  constant " +$ TEXT-COUNT {: at:n :}
   e [: stem true +KEBAB
      tail STR:LEN 0<> if s" -" +$ tail true +KEBAB then ;] +NAMED
   e stem tail at REJECT-CONSTANT
   s" " +LINE ;

: +ENUM ( ^noted -- )
   {: n:^ :}
   n NOTED-NAME @ {: s:str :}
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE drop {: ti:COM:unknown :}
   ARENA@ ti COM:READ-TYPE COM-TYPE:VARS @ {: v:^ :}
   s" " +LINE
   s" \ enum " +$ s +LINE
   v VEC:COUNT 0 ?do
      v i VEC:AT {: x:^ :}
      x COM-VAR:VALUE @ x COM-VAR:NAME @ s" " n NOTED-FROM @ +CONSTANT
   loop ;

\ A record's name as its structure's type: unstripped, lower case.
: +RECORD-TYPE ( str -- ) false +KEBAB ;

\ The name of the record's converter of the tail: `@` copies a native
\ record's fields out, `!` into a zeroed one, `-CLEAR!` gives back what `!`
\ gave, `S!` puts a vector of the records in a new array, and `#` is the
\ record's GUID. The tails hold bytes no enum constant or interface word
\ does.
: +CONVERTER ( str str -- ) swap true +KEBAB s" -RECORD" +$ +$ ;

\ The accessor of the record's field: the package's and the record's names
\ with each hyphen doubled, then the field's.
: +ACCESSOR ( str ^COM:var -- )
   {: r:str x:^ :}
   JOB @ JOB-PACKAGE @ +DOUBLED s" -" +$
   r true KEBAB$ +DOUBLED s" :" +$
   x COM-VAR:NAME @ true +KEBAB ;

\ The address of a field `off` bytes into the native record at `p`.
: +AT ( n -- )
   {: off:n :}
   s" p" +$
   off 0<> if s"  " +$ off +N s"  +" +$ then ;

: FIELD-DESC ( ^COM:var -- ^COM:desc ) COM-VAR:DESC @ UNALIASED ;

\ The FIELD's type, as the field class maps it.
: +FIELD-TYPE ( ^COM:desc n -- )
   {: d:^ c:n :}
   c case
      C-INT of s" n" +$ endof
      C-ENUM of s" n" +$ endof
      C-BOOL of s" bool" +$ endof
      C-R8 of s" r" +$ endof
      C-R4 of s" r" +$ endof
      C-STR of GIVEN-BSTR-OPTION GIVEN? if s" option<str>" else s" str" then +$ endof
      C-VARIANT of s" nullable<COM:value>" +$ endof
      C-UNKNOWN of s" COM:unknown" +$ endof
      C-TYPED of d INNER-TYPE COM-DESC:NAME @ +TYPE-NAME endof
      C-RECORD of d COM-DESC:NAME @ +RECORD-TYPE endof
   endcase ;

: FIELD-NAME-HELP ( -- )
   s" the bindings name a structure and its fields after the record's; drop the member from the manifest"
   STOP-DATA ;

\ Rejects record `r`'s field `x`, whose name `s` no FIELD can take.
: REJECT-FIELD-NAME ( ^entry str ^COM:var str -- )
   {: e:^ r:str x:^ s:str :}
   e ENTRY-OPEN
   s" writes record field `" REJECTION:EMIT-STR  r REJECTION:EMIT-STR
   s" ." REJECTION:EMIT-STR  x COM-VAR:NAME @ REJECTION:EMIT-STR
   s" ` as " REJECTION:EMIT-STR
   s TFAM:RESERVED-FIELD? if
      s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
      s" `, a field name STRUCTURE reserves" REJECTION:EMIT-STR
   else
      s UNDEFINABLE
   then
   FIELD-NAME-HELP ;

\ Rejects record `r`'s field `at`, whose name Habu reads as field
\ `first`'s.
: REJECT-FIELD-REPEAT ( ^entry str ^VEC:vector<COM:var> n n -- )
   {: e:^ r:str v:^ at:n first:n :}
   e ENTRY-OPEN
   s" writes record field `" REJECTION:EMIT-STR  r REJECTION:EMIT-STR
   s" ." REJECTION:EMIT-STR  v at VEC:AT COM-VAR:NAME @ REJECTION:EMIT-STR
   s" `, a name Habu reads as field `" REJECTION:EMIT-STR
   v first VEC:AT COM-VAR:NAME @ REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   FIELD-NAME-HELP ;

\ Rejects record `r`'s field k when no FIELD can take its name, or Habu
\ reads it as an earlier field's.
: CHECK-FIELD-NAME ( ^entry str ^VEC:vector<COM:var> n -- )
   {: e:^ r:str v:^ k:n :}
   v k VEC:AT {: x:^ :}
   x COM-VAR:NAME @ false KEBAB$ {: s:str :}
   s STR:LEN 0=  s CHECKER-RESOLVE:DEF-NAME-BAD? or
   s TFAM:RESERVED-FIELD? or if
      e r x s REJECT-FIELD-NAME
   then
   k 0 ?do
      v i VEC:AT COM-VAR:NAME @ false KEBAB$ s STR:=CI if
         e r v k i REJECT-FIELD-REPEAT
      then
   loop ;

\ Rejects record `r`, written as a type from `at`, when Habu cannot declare
\ it.
: REJECT-RECORD-NAME ( ^entry str n -- )
   {: e:^ r:str at:n :}
   at WRITTEN {: s:str :}
   s DECLARABLE? if exit then
   e ENTRY-OPEN
   s" writes record `" REJECTION:EMIT-STR  r REJECTION:EMIT-STR
   s" ` as " REJECTION:EMIT-STR  s STRIPS-TO
   FIELD-NAME-HELP ;

: RECORD-FIELDS ( ^noted -- ^VEC:vector<COM:var> )
   NOTED-NAME @ TYPE-NAMED COM-TYPE:VARS @ ;

\ The record's public structure.
: +STRUCT ( ^noted -- )
   {: n:^ :}
   n NOTED-NAME @ {: s:str :}
   n NOTED-FROM @ {: e:^ :}
   n RECORD-FIELDS {: v:^ :}
   s" " +LINE
   s" \ record " +$ s +LINE
   s" STRUCTURE " +$ TEXT-COUNT {: at:n :}
   e [: s +RECORD-TYPE ;] +TYPE-NAMED
   e s at REJECT-RECORD-NAME
   s"  DERIVE addr" +LINE
   v VEC:COUNT 0 ?do
      e s v i CHECK-FIELD-NAME
      v i VEC:AT {: x:^ :}
      x FIELD-DESC {: d:^ :}
      s"    FIELD " +$ x COM-VAR:NAME @ false +KEBAB s"  " +$
      d d FIELD-CLASS +FIELD-TYPE s" " +LINE
   loop
   s" ;STRUCTURE" +LINE ;

\ The bytes an integer field of the VARTYPE takes.
: INT-WIDTH ( n -- n )
   case
      COM:VT-I1 of 1 endof
      COM:VT-UI1 of 1 endof
      COM:VT-I2 of 2 endof
      COM:VT-UI2 of 2 endof
      COM:VT-I8 of 8 endof
      COM:VT-UI8 of 8 endof
      4 swap
   endcase ;

\ The word reading an integer field of the VARTYPE at its width and sign.
: INT-FIELD@ ( n -- str )
   case
      COM:VT-I1 of s" I1-FIELD@" endof
      COM:VT-UI1 of s" c@" endof
      COM:VT-I2 of s" I2-FIELD@" endof
      COM:VT-UI2 of s" LE:U16@" endof
      COM:VT-I4 of s" LE:S32@" endof
      COM:VT-INT of s" LE:S32@" endof
      COM:VT-I8 of s" LE:U64@" endof
      COM:VT-UI8 of s" LE:U64@" endof
      s" LE:U32@" swap
   endcase ;

\ The word writing an integer field of the VARTYPE, preceded by a blank.
: +INT-FIELD! ( n -- )
   INT-WIDTH case
      1 of s"  c!" endof
      2 of s"  LE:U16!" endof
      8 of s"  LE:U64!" endof
      s"  LE:U32!" swap
   endcase +$ ;

\ The copy of record `r`'s field `x` out of the native record into the
\ structure: text, a reference and a VARIANT are the arena's own.
: +READ-FIELD ( str ^COM:var -- )
   {: r:str x:^ :}
   x FIELD-DESC {: d:^ :}
   x COM-VAR:OFFSET @ {: off:n :}
   d FIELD-CLASS {: c:n :}
   +IN
   c C-RECORD = if
      s" a " +$ off +AT s"  x " +$ r x +ACCESSOR s"  " +$
      d COM-DESC:NAME @ s" @" +CONVERTER exit
   then
   c case
      C-STR of
         s" a " +$ off +AT
         GIVEN-BSTR-OPTION GIVEN? if s"  COM:FIELD>STR?" else s"  COM:FIELD>STR" then +$
      endof
      C-VARIANT of s" a " +$ off +AT s"  COM:FIELD>VARIANT" +$ endof
      C-UNKNOWN of s" a " +$ off +AT s"  COM:FIELD>UNKNOWN" +$ endof
      C-TYPED of
         s" a " +$ off +AT s"  COM:FIELD>UNKNOWN UNKNOWN>" +$
         d INNER-TYPE COM-DESC:NAME @ +STEM
      endof
      C-BOOL of off +AT s"  LE:U16@ 0<>" +$ endof
      C-R8 of off +AT s"  LE:U64@ IEEE754:BITS>F64" +$ endof
      C-R4 of off +AT s"  LE:U32@ F32:WIDEN" +$ endof
      C-ENUM of off +AT s"  LE:S32@" +$ endof
      C-INT of off +AT s"  " +$ d COM-DESC:VT @ INT-FIELD@ +$ endof
   endcase
   s"  x " +$ r x +ACCESSOR s"  !" +$ ;

\ The copy into the native record's field `off` bytes in of the object, whose
\ interface `s` is called by number: its vtable, which the cast gives.
: +CAST-FIELD ( str ^COM:var str n -- )
   {: r:str x:^ s:str off:n :}
   +IN s" [: x " +$ r x +ACCESSOR s"  @ " +$ s +STEM s" >UNKNOWN >" +$ s +STEM
   +IN s"    " +$ s +STEM s" >UNKNOWN " +$ off +AT
   s"  COM:UNKNOWN>FIELD ;] ARENA:WITH" +$ ;

\ The copy of record `r`'s field `x` out of the structure into the zeroed
\ native record, which gets its own BSTR, reference and VARIANT.
: +WRITE-FIELD ( str ^COM:var -- )
   {: r:str x:^ :}
   x FIELD-DESC {: d:^ :}
   x COM-VAR:OFFSET @ {: off:n :}
   d FIELD-CLASS {: c:n :}
   c C-TYPED = if
      d INNER-TYPE COM-DESC:NAME @ {: s:str :}
      s NUMBERED? if r x s off +CAST-FIELD exit then
   then
   +IN s" x " +$ r x +ACCESSOR s"  " +$
   c C-RECORD = if off +AT s"  " +$ d COM-DESC:NAME @ s" !" +CONVERTER exit then
   s" @ " +$
   c case
      C-STR of
         off +AT
         GIVEN-BSTR-OPTION GIVEN? if s"  STR?>FIELD" else s"  COM:STR>FIELD" then +$
      endof
      C-VARIANT of off +AT s"  COM:VARIANT>FIELD" +$ endof
      C-UNKNOWN of off +AT s"  COM:UNKNOWN>FIELD" +$ endof
      C-TYPED of
         d INNER-TYPE COM-DESC:NAME @ +STEM s" >UNKNOWN " +$
         off +AT s"  COM:UNKNOWN>FIELD" +$
      endof
      C-BOOL of s" bool>n " +$ off +AT s"  LE:U16!" +$ endof
      C-R8 of s" IEEE754:F64>BITS " +$ off +AT s"  LE:U64!" +$ endof
      C-R4 of s" F32:NARROW " +$ off +AT s"  LE:U32!" +$ endof
      C-ENUM of off +AT s"  LE:U32!" +$ endof
      C-INT of
         d COM-DESC:VT @ INT-WIDTH 1 = if s" >U8 " +$ then
         off +AT d COM-DESC:VT @ +INT-FIELD!
      endof
   endcase ;

\ The giving back of the BSTR, reference or VARIANT +WRITE-FIELD gave a
\ field, or of a nested record's.
: +CLEAR-FIELD ( ^COM:var -- )
   {: x:^ :}
   x FIELD-DESC {: d:^ :}
   x COM-VAR:OFFSET @ {: off:n :}
   d FIELD-CLASS case
      C-STR of +IN off +AT s"  COM:FREE-STR-FIELD" +$ endof
      C-VARIANT of +IN off +AT s"  COM:CLEAR-VARIANT-FIELD" +$ endof
      C-UNKNOWN of +IN off +AT s"  COM:RELEASE-UNKNOWN-FIELD" +$ endof
      C-TYPED of +IN off +AT s"  COM:RELEASE-UNKNOWN-FIELD" +$ endof
      C-RECORD of
         +IN off +AT s"  " +$ d COM-DESC:NAME @ s" -CLEAR!" +CONVERTER
      endof
   endcase ;

\ The record's `S!`: none leaves the slot null; a vector becomes a new array
\ in the slot, made with the IRecordInfo of the record's GUID in the library
\ registered at its LIBID and version, each element copied in by `!`.
: +ARRAY-WRITER ( ^noted -- )
   {: n:^ :}
   n NOTED-NAME @ {: s:str :}
   LIB-ID rot drop {: major:n minor:n :}
   s" " +LINE
   s" : " +$ s s" S!" +CONVERTER
   s"  ( ^ARENA:arena nullable<VEC:vector<" +$ s +RECORD-TYPE
   s" >> ^COM:array -- )" +$
   +IN s" {: a:^ v:nullable<VEC:vector<" +$ s +RECORD-TYPE s" >> out:^COM:array :}" +$
   +IN s" v MATCH nullable" +$
   +IN s"    none OF ENDOF" +$
   +IN s"    some OF" +$
   +IN s"       a LIBID# " +$ major +N s"  " +$ minor +N s"  " +$
   s s" #" +CONVERTER s"  COM:REGISTERED-RECORD-INFO swap" +$
   +IN s"       " +$ s TYPE-NAMED COM-TYPE:SIZE @ +N
   s"  [: " +$ s s" !" +CONVERTER s"  ;] out COM:>RECORDS" +$
   +IN s"    ENDOF" +$
   +IN s" ;MATCH ;" +LINE ;

\ The record's converters: `@` always, `!` when a member writes into it,
\ `-CLEAR!` when a member gives back a native record it wrote, and `S!`
\ when a member takes an array of it.
: +CONVERTERS ( ^noted -- )
   {: n:^ :}
   n NOTED-NAME @ {: s:str :}
   n RECORD-FIELDS {: v:^ :}
   s" " +LINE
   s" : " +$ s s" @" +CONVERTER
   s"  ( ^ARENA:arena ^u8 ^" +$ s +RECORD-TYPE s"  -- )" +$
   +IN s" {: a:^ p:^ x:^ :}" +$
   v VEC:COUNT 0 ?do s v i VEC:AT +READ-FIELD loop
   s"  ;" +LINE
   n NOTED-INTO @ 0= if exit then
   s" " +LINE
   s" : " +$ s s" !" +CONVERTER
   s"  ( ^" +$ s +RECORD-TYPE s"  ^u8 -- )" +$
   +IN s" {: x:^ p:^ :}" +$
   v VEC:COUNT 0 ?do s v i VEC:AT +WRITE-FIELD loop
   s"  ;" +LINE
   n NOTED-CLEARED @ if
      s" " +LINE
      s" : " +$ s s" -CLEAR!" +CONVERTER s"  ( ^u8 -- )" +$
      +IN s" {: p:^ :}" +$
      v VEC:COUNT 0 ?do v i VEC:AT +CLEAR-FIELD loop
      s"  ;" +LINE
   then
   n NOTED-TAKEN @ if n +ARRAY-WRITER then ;

: EACH-ORDERED ( [ ^noted -- ] -- )
   {: q :}
   JOB @ JOB-ORDERED @ {: o:^ :}
   JOB @ JOB-RECORDS @ {: v:^ :}
   o VEC:COUNT 0 ?do v o i VEC:AT @ VEC:AT q execute loop ;

\ The library's LIBID and the GUID of each record a member takes an array
\ of, when one does.
: +RECORD-GUIDS ( -- )
   JOB @ JOB-RECORDS @ {: v:^ :}
   false v VEC:COUNT 0 ?do v i VEC:AT NOTED-TAKEN @ or loop
   0= if exit then
   s" \ The library's LIBID and the GUIDs of the records whose arrays members" +LINE
   s" \ take, by which COM:REGISTERED-RECORD-INFO finds a record's IRecordInfo." +LINE
   s" GUID: LIBID# " +$ LIB-ID 2drop +GUID s" " +LINE
   v VEC:COUNT 0 ?do
      v i VEC:AT {: n:^ :}
      n NOTED-NAME @ {: s:str :}
      n NOTED-TAKEN @ if
         s" GUID: " +$ s s" #" +CONVERTER s"  " +$
         s TYPE-NAMED COM-TYPE:GUID @ +GUID s" " +LINE
      then
   loop
   s" " +LINE ;

\ The records' structures, each after those it holds, then their private
\ GUIDs and converters.
: +RECORDS ( -- )
   JOB @ JOB-RECORDS @ VEC:COUNT 0= if exit then
   [: +STRUCT ;] EACH-ORDERED
   s" " +LINE s" private" +LINE s" " +LINE
   +RECORD-GUIDS
   s" \ A record's `@` copies a native record's fields into its structure, taking" +LINE
   s" \ none of the native record's own BSTRs, references or VARIANTs; `!` gives" +LINE
   s" \ a zeroed native record its own copies, which `-CLEAR!` gives back." +LINE
   [: +CONVERTERS ;] EACH-ORDERED
   s" " +LINE s" public" +LINE ;

: PARAM ( ^bind n -- ^COM:param ) swap BIND-FUNC @ COM-FUNC:PARAMS @ swap VEC:AT ;

: PARAM-COUNT ( ^bind -- n ) BIND-FUNC @ COM-FUNC:PARAMS @ VEC:COUNT ;

\ The index of the noted record of the name.
: RECORD-AT ( str -- n )
   {: s:str :}
   JOB @ JOB-RECORDS @ {: v:^ :}
   0 v VEC:COUNT 0 ?do
      v i VEC:AT NOTED-NAME @ s STR:= if drop i then
   loop ;

\ Marks the record of the name, and each it holds, written into.
: MARK-INTO ( str -- )
   {: s:str :}
   JOB @ JOB-RECORDS @ s RECORD-AT VEC:AT {: n:^ :}
   n NOTED-INTO @ if exit then
   true n NOTED-INTO !
   n RECORD-FIELDS {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT FIELD-DESC {: d:^ :}
      d FIELD-CLASS {: c:n :}
      c C-STR =  GIVEN-BSTR-OPTION GIVEN? and if USE-OPTION-FIELD USE then
      c C-RECORD = if d COM-DESC:NAME @ RECURSE then
   loop ;

\ Marks the record of the name, whose array a member takes, and each it
\ holds, written into.
: MARK-TAKEN ( str -- )
   {: s:str :}
   s MARK-INTO
   true  JOB @ JOB-RECORDS @ s RECORD-AT VEC:AT  NOTED-TAKEN ! ;

\ Marks the record of the name, whose native record a member writes and
\ gives back, and each it holds, written into and given back; SafeArrayDestroy
\ gives back the records of an array a member takes.
: MARK-CLEARED ( str -- )
   {: s:str :}
   s MARK-INTO
   JOB @ JOB-RECORDS @ s RECORD-AT VEC:AT {: n:^ :}
   n NOTED-CLEARED @ if exit then
   true n NOTED-CLEARED !
   n RECORD-FIELDS {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT FIELD-DESC {: d:^ :}
      d RECORD? if d COM-DESC:NAME @ RECURSE then
   loop ;

\ Puts record k in the order after each record it holds.
: ORDER-RECORD ( n -- )
   {: k:n :}
   JOB @ JOB-RECORDS @ k VEC:AT {: n:^ :}
   n NOTED-DONE @ if exit then
   true n NOTED-DONE !
   n RECORD-FIELDS {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT FIELD-DESC {: d:^ :}
      d RECORD? if d COM-DESC:NAME @ RECORD-AT RECURSE then
   loop
   k JOB @ JOB-ORDERED @ VEC:PUSH ! ;

\ Marks the records the members write into, give back or take arrays of,
\ and orders the records.
: PLAN-RECORDS ( -- )
   JOB @ JOB-BINDS @ {: bv:^ :}
   bv VEC:COUNT 0 ?do
      bv i VEC:AT {: b:^ :}
      b PARAM-COUNT 0 ?do
         b i PARAM {: p:^ :}
         p RECORD-REF? if p VALUE-DESC COM-DESC:NAME @ MARK-CLEARED then
         p RECORDS-IN? if p VALUE-DESC INNER-TYPE COM-DESC:NAME @ MARK-TAKEN then
      loop
   loop
   JOB @ JOB-RECORDS @ VEC:COUNT 0 ?do i ORDER-RECORD loop ;

: +LOCAL ( n -- ) s" p" +$ 1+ +N ;

\ The type a value of the class crosses as, answered when `out` is true; an
\ answered BSTR's is option<str> given --bstr-option, a taken one's str.
: +TOKEN ( ^COM:param n bool -- )
   {: p:^ c:n out:bool :}
   c case
      C-STR of
         out GIVEN-BSTR-OPTION GIVEN? and
         if s" option<str>" else s" str" then +$
      endof
      C-INT of s" n" +$ endof
      C-ENUM of s" n" +$ endof
      C-BOOL of s" bool" +$ endof
      C-R8 of s" r" +$ endof
      C-R4 of s" r" +$ endof
      C-UNKNOWN of s" COM:unknown" +$ endof
      C-TYPED of p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +TYPE-NAME endof
      C-VARIANT of s" ^COM:value" +$ endof
      C-VARIANT-REF of s" ^COM:value" +$ endof
      C-BYTES of s" ^u8" +$ endof
      C-ARRAY of s" COM:array" +$ endof
      C-RECORDS of
         s" nullable<VEC:vector<" +$
         p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +RECORD-TYPE s" >>" +$
      endof
      C-RECORD-REF of s" ^" +$ p VALUE-DESC COM-DESC:NAME @ +RECORD-TYPE endof
   endcase ;

: PARAM-TOKEN ( ^COM:param bool -- )
   {: p:^ out:bool :}
   p p PARAM-CLASS out +TOKEN ;

: +INS ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? 0= if s"  " +$ p false PARAM-TOKEN then
   loop ;

\ Whether the member's line states what its parameter, the [retval], answers.
: STATED? ( ^bind ^COM:param -- bool )
   {: b:^ p:^ :}
   p RETVAL?  b BIND-FROM @ STATES? and ;

\ The type a stated answer has: a VARIANT's is an array.
: +STATED-TYPE ( ^bind ^COM:param -- )
   {: b:^ p:^ :}
   b BIND-FROM @ ENTRY-ANSWER @ {: s:str :}
   p PARAM-CLASS C-VARIANT = if
      s" ^VEC:vector<" +$ s +TYPE-NAME s" >" +$ exit
   then
   s +TYPE-NAME ;

\ The [retval]'s type when `ret` is true, else the other answered
\ parameters' in order.
: +OUTS ( ^bind bool -- )
   {: b:^ ret:bool :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p ANSWERED?  p RETVAL? bool>n ret bool>n = and if
         s"  " +$
         b p STATED? if b p +STATED-TYPE else p true PARAM-TOKEN then
      then
   loop ;

: +WORD-NAME ( ^bind -- )
   {: b:^ :}
   b BIND-FUNC @ {: f:^ :}
   b BIND-IFACE @ +STEM s" -" +$
   f COM-FUNC:INVOKE @ case
      INVOKE-GET of s" GET-" +$ endof
      INVOKE-PUT of s" SET-" +$ endof
      INVOKE-PUTREF of s" SETREF-" +$ endof
   endcase
   f COM-FUNC:NAME @ true +KEBAB ;

: +SIGNATURE ( ^bind -- )
   {: b:^ :}
   s" ( ^ARENA:arena " +$ b BIND-IFACE @ +TYPE-NAME
   b +INS s"  --" +$ b true +OUTS b false +OUTS s"  )" +$ ;

\ The local group of the arena, the interface and the in-parameters.
: +GROUP ( ^bind -- )
   {: b:^ :}
   +IN s" {: a:^ obj:" +$ b BIND-IFACE @ +TYPE-NAME
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? 0= if
         s"  " +$ i +LOCAL s" :" +$
         p PARAM-CLASS {: c:n :}
         c C-VARIANT = c C-VARIANT-REF = or c C-RECORD-REF = or if
            s" ^" +$
         else
            p c false +TOKEN
         then
      then
   loop
   s"  :}" +$ ;

\ The local of an [in, out] number's cell.
: +CELL-LOCAL ( n -- ) s" c" +$ 1+ +N ;

\ The number or text parameter i takes, stored in its cell.
: +CELL ( ^COM:param n -- )
   {: p:^ i:n :}
   p BSTR-CELLED? if
      +IN s" a " +$ i +LOCAL s"  BSTR-CELL {: " +$ i +CELL-LOCAL s" :^ :}" +$
      exit
   then
   +IN s" a OUT-CELL {: " +$ i +CELL-LOCAL s" :^ :} " +$ i +LOCAL
   p PARAM-CLASS case
      C-BOOL of s"  bool>n" endof
      C-R8 of s"  IEEE754:F64>BITS" endof
      C-R4 of s"  F32:NARROW" endof
      s" " swap
   endcase +$
   s"  " +$ i +CELL-LOCAL s"  !" +$ ;

\ The out-parameter's cell, slot or VARIANT, bound to its local.
: +OUT-SLOT ( ^COM:param n -- )
   {: p:^ i:n :}
   +IN s" a " +$
   p PARAM-CLASS case
      C-UNKNOWN of s" COM:OUT-SLOT" endof
      C-TYPED of s" COM:OUT-SLOT" endof
      C-VARIANT of s" COM:VARIANT" endof
      C-ARRAY of s" COM:ARRAY-SLOT" endof
      C-RECORDS of s" COM:ARRAY-SLOT" endof
      s" OUT-CELL" swap
   endcase +$
   s"  {: " +$ i +LOCAL s" :^ :}" +$ ;

\ The zeroed native record an [in, out] record crosses in, its fields given
\ back with the arena, then the caller's fields copied into it.
: +RECORD-COPY ( ^COM:param n -- )
   {: p:^ i:n :}
   p VALUE-DESC COM-DESC:NAME @ {: s:str :}
   +IN s" a " +$ s TYPE-NAMED COM-TYPE:SIZE @ +N
   s"  [: " +$ s s" -CLEAR!" +CONVERTER s"  ;] NATIVE-RECORD {: " +$
   i +CELL-LOCAL s" :^ :}" +$
   +IN i +LOCAL s"  " +$ i +CELL-LOCAL s"  " +$ s s" !" +CONVERTER ;

\ The slot an array of records taken crosses in, destroying the array it
\ holds with the arena, given a new array of the caller's vector unless
\ none.
: +ARRAY-IN ( ^COM:param n -- )
   {: p:^ i:n :}
   p VALUE-DESC INNER-TYPE COM-DESC:NAME @ {: s:str :}
   +IN s" a COM:ARRAY-SLOT {: " +$ i +CELL-LOCAL s" :^ :}" +$
   +IN s" a " +$ i +LOCAL s"  " +$ i +CELL-LOCAL s"  " +$ s s" S!" +CONVERTER ;

: +OUT-SLOTS ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? if p i +OUT-SLOT then
      p CELLED? if p i +CELL then
      p RECORD-REF? if p i +RECORD-COPY then
      p RECORDS-IN? if p i +ARRAY-IN then
   loop ;

: +METHOD ( ^bind -- )
   {: b:^ :}
   +IN s" a obj " +$ b BIND-IFACE @ +STEM s" >UNKNOWN " +$
   b BIND-FUNC @ COM-FUNC:OFFSET @ +N s"  " +$
   b PARAM-COUNT +N s"  COM:METHOD" +$ ;

: +PASS-IN ( ^COM:param n -- )
   {: p:^ i:n :}
   +IN
   p PARAM-CLASS {: c:n :}
   c C-RECORD-REF = if i +CELL-LOCAL s"  FFI:>CELL COM:PASS" +$ exit then
   c C-RECORDS = if i +CELL-LOCAL s"  ARRAY@ ARRAY>N COM:PASS" +$ exit then
   c C-STR = if s" a " +$ i +LOCAL s"  COM:>BSTR COM:PASS" +$ exit then
   c C-VARIANT = if s" a " +$ i +LOCAL s"  VALUE-COPY COM:PASS" +$ exit then
   c C-TYPED = if
      p VALUE-DESC INNER-TYPE COM-DESC:NAME @ {: s:str :}
      s NUMBERED? {: cast:bool :}
      cast if s" a " +$ then
      i +LOCAL
      cast if s"  " +$ s +STEM s" >UNKNOWN >" +$ s +STEM then
      s"  " +$ s +STEM s" >UNKNOWN UNKNOWN>N COM:PASS" +$ exit
   then
   i +LOCAL
   c case
      C-BOOL of s"  PASS-BOOL" endof
      C-R8 of s"  COM:PASS-R" endof
      C-R4 of s"  COM:PASS-R4" endof
      C-UNKNOWN of s"  UNKNOWN>N COM:PASS" endof
      C-VARIANT-REF of s"  FFI:>CELL COM:PASS" endof
      C-BYTES of s"  FFI:>CELL COM:PASS" endof
      C-ARRAY of s"  ARRAY>N COM:PASS" endof
      s"  COM:PASS" swap
   endcase +$ ;

: +PASSES ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? if +IN i +LOCAL s"  FFI:>CELL COM:PASS" +$ then
      p CELLED?  p RECORDS-REF? or if +IN i +CELL-LOCAL s"  FFI:>CELL COM:PASS" +$ then
      p ANSWERED? 0= if p i +PASS-IN then
   loop ;

: +ANSWER ( ^COM:param n -- )
   {: p:^ i:n :}
   +IN
   p BSTR-CELLED? if
      s" a " +$ i +CELL-LOCAL
      GIVEN-BSTR-OPTION GIVEN? if s"  COM:FIELD>STR?" else s"  COM:FIELD>STR" then +$
      exit
   then
   p PARAM-CLASS {: c:n :}
   c C-RECORDS = if
      p VALUE-DESC INNER-TYPE COM-DESC:NAME @ {: s:str :}
      s" a " +$ p RECORDS-REF? if i +CELL-LOCAL else i +LOCAL then
      s"  ARRAY@ " +$ s TYPE-NAMED COM-TYPE:SIZE @ +N
      s"  [type] " +$ s +RECORD-TYPE
      s"  [: " +$ s s" @" +CONVERTER s"  ;] COM:RECORDS>" +$
      exit
   then
   c C-STR = if s" a " +$ then
   p CELLED? if i +CELL-LOCAL else i +LOCAL then
   p c READER {: r:n :}
   r 0<> if s"  " +$ r HELPER-NAME +$ then
   c C-TYPED = if
      s"  UNKNOWN>" +$ p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +STEM
   then ;

\ A stated answer: an array's objects, or the one object, which only a call
\ by number leaves in a VARIANT.
: +STATED ( ^bind ^COM:param n -- )
   {: b:^ p:^ i:n :}
   b BIND-FROM @ ENTRY-ANSWER @ {: s:str :}
   +IN
   p PARAM-CLASS C-VARIANT = if
      s" a " +$ i +LOCAL s"  [type] " +$ s +TYPE-NAME
      s"  [: UNKNOWN>" +$ s +STEM s"  ;] DISPATCHES@" +$ exit
   then
   b BIND-IFACE @ NUMBERED? if
      s" a " +$ i +LOCAL s"  DISPATCH@" +$
   else
      i +LOCAL s"  UNKNOWN@" +$
   then
   s"  UNKNOWN>" +$ s +STEM ;

\ The object of interface `s` the VARIANT of parameter i holds, as a member
\ called by number left it: an IDispatch, cast to a vtable `s` is called by.
: +HELD-OBJECT ( str n -- )
   {: s:str i:n :}
   s NUMBERED? if
      s" a " +$ i +LOCAL s"  DISPATCH@ UNKNOWN>" +$ s +STEM exit
   then
   s" a a " +$ i +LOCAL s"  OBJECT@ >" +$ s +STEM ;

\ The value the VARIANT of an answered parameter of a member called by number
\ holds.
: +HELD ( ^COM:param n -- )
   {: p:^ i:n :}
   +IN
   p PARAM-CLASS {: c:n :}
   c C-TYPED = if p VALUE-DESC INNER-TYPE COM-DESC:NAME @ i +HELD-OBJECT exit then
   c C-STR =  c C-UNKNOWN = or if s" a " +$ then
   p CELLED? if i +CELL-LOCAL else i +LOCAL then
   c case
      C-STR of
         GIVEN-BSTR-OPTION GIVEN? if s"  COM:VARIANT>STR?" else s"  COM:VARIANT>STR" then
      endof
      C-INT of s"  COM:VARIANT>N" endof
      C-ENUM of s"  COM:VARIANT>N" endof
      C-BOOL of s"  COM:VARIANT>N 0<>" endof
      C-R8 of s"  COM:VARIANT>R" endof
      C-R4 of s"  COM:VARIANT>R" endof
      C-UNKNOWN of s"  OBJECT@" endof
      C-ARRAY of s"  COM:VARIANT>ARRAY" endof
      s" " swap
   endcase +$ ;

\ The [retval]'s value when `ret` is true, else the other answered
\ parameters' in order.
: +ANSWERS ( ^bind bool -- )
   {: b:^ ret:bool :}
   b BIND-IFACE @ NUMBERED? {: numbered:bool :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p ANSWERED?  p RETVAL? bool>n ret bool>n = and if
         b p STATED? if b p i +STATED else
            p i numbered if +HELD else +ANSWER then
         then
      then
   loop ;

\ The caller's [in, out] records take the native records' fields once the
\ call succeeded.
: +UPDATES ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p RECORD-REF? if
         +IN s" a " +$ i +CELL-LOCAL s"  " +$ i +LOCAL s"  " +$
         p VALUE-DESC COM-DESC:NAME @ s" @" +CONVERTER
      then
   loop ;

\ The VARTYPE of an interface pointer of the library's type of the name:
\ VT_DISPATCH when it derives from IDispatch.
: OBJECT-VT ( str -- n )
   {: s:str :}
   s s" IDispatch" STR:= if COM:VT-DISPATCH exit then
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   found 0= if COM:VT-UNKNOWN exit then
   ti VTABLE-OF drop DISPATCHES? if COM:VT-DISPATCH exit then
   COM:VT-UNKNOWN ;

\ The VARTYPE a VARIANT holds a value of the type as; an enum's is a long's.
: HELD-VT ( ^COM:desc -- n )
   {: d:^ :}
   d POINTER? if d INNER-TYPE COM-DESC:NAME @ OBJECT-VT exit then
   d COM:TKIND-ENUM USER-KIND? if COM:VT-I4 exit then
   d COM-DESC:VT @ COM:VT-SAFEARRAY = if
      d INNER-TYPE RECURSE COM:VT-ARRAY or exit
   then
   d COM-DESC:VT @ ;

\ The VARTYPE of the parameter's value, by COM's names, and a blank. `+` adds
\ VT_ARRAY: an `or` there could be an enum's constant OR.
: +HELD-VT ( ^COM:param -- )
   VALUE-DESC HELD-VT {: vt:n :}
   vt COM:VT-ARRAY and 0<> {: array:bool :}
   array if s" COM:VT-ARRAY " +$ then
   s" COM:VT-" +$  vt COM:VT-ARRAY invert and COM:VT-NAME +$
   array if s"  +" +$ then
   s"  " +$ ;

\ The taken value of parameter i stored in the VARIANT q writes.
: +HOLD ( ^COM:param n [ -- ] -- )
   {: p:^ i:n q :}
   p PARAM-CLASS {: c:n :}
   +IN i +LOCAL s"  " +$
   c C-STR = if q execute s"  COM:STR>VARIANT" +$ exit then
   c C-ARRAY = if q execute s"  COM:ARRAY>VARIANT" +$ exit then
   c C-BOOL = if s" bool>n " +$ then
   c C-TYPED = if p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +STEM s" >UNKNOWN " +$ then
   p +HELD-VT q execute
   c C-R8 =  c C-R4 = or if s"  COM:R>VARIANT" +$ exit then
   c C-UNKNOWN =  c C-TYPED = or if s"  COM:UNKNOWN>VARIANT" +$ exit then
   s"  COM:N>VARIANT" +$ ;

: +NEW-ARG ( -- ) s" a args +ARG" +$ ;

\ The argument parameter i of a member called by number crosses in.
: +ARGUMENT ( ^COM:param n -- )
   {: p:^ i:n :}
   p RETVAL? if exit then
   p PARAM-CLASS {: c:n :}
   c C-VARIANT-REF = if
      +IN i +LOCAL s"  COM:VT-VARIANT " +$ +NEW-ARG s"  COM:REF>VARIANT" +$ exit
   then
   p OUT? if
      +IN s" a COM:VARIANT {: " +$ i +LOCAL s" :^ :}" +$
      +IN i +LOCAL s"  " +$ p +HELD-VT +NEW-ARG s"  COM:REF>VARIANT" +$ exit
   then
   p CELLED? if
      +IN s" a COM:VARIANT {: " +$ i +CELL-LOCAL s" :^ :}" +$
      p i [: i +CELL-LOCAL ;] +HOLD
      +IN i +CELL-LOCAL s"  " +$ p +HELD-VT +NEW-ARG s"  COM:REF>VARIANT" +$ exit
   then
   c C-VARIANT = if +IN i +LOCAL s"  args VEC:PUSH !" +$ exit then
   p i [: +NEW-ARG ;] +HOLD ;

\ The local taking the VARIANT the call by number answers: the [retval]'s, or
\ `result`, which nothing reads, for no [retval]. A `drop` there could be an
\ enum's constant DROP.
: +RESULT ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM RETVAL? if s"  {: " +$ i +LOCAL s" :^ :}" +$ unloop exit then
   loop
   s"  {: result:^ :}" +$ ;

\ The body of a member called by its number.
: +NUMBERED-CALL ( ^bind -- )
   {: b:^ :}
   +IN s" a NEW-ARGS {: args:^ :}" +$
   b PARAM-COUNT 0 ?do b i PARAM i +ARGUMENT loop
   +IN s" a obj " +$ b BIND-IFACE @ +STEM s" >UNKNOWN " +$
   b BIND-FUNC @ COM-FUNC:ID @ +N
   b BIND-FUNC @ COM-FUNC:INVOKE @ INVOKE-PUT =
   if s"  COM:DISPATCH-PROPERTYPUT" else s"  READ#" then +$
   s"  args COM:DISPATCH-CALL" +$
   b +RESULT ;

\ The body of a member called through its vtable slot.
: +VTABLE-CALL ( ^bind -- )
   {: b:^ :}
   b +OUT-SLOTS b +METHOD b +PASSES
   +IN b BIND-IFACE @ +STEM s" -IID COM:DONE-OF" +$
   b +UPDATES ;

: +COMMENT ( ^bind -- )
   {: b:^ :}
   s" \ " +$ b BIND-IFACE @ +$ s" ." +$ b BIND-FUNC @ COM-FUNC:NAME @ +$
   b BIND-FUNC @ COM-FUNC:INVOKE @ case
      INVOKE-GET of s" , get" endof
      INVOKE-PUT of s" , put" endof
      INVOKE-PUTREF of s" , putref" endof
      s" " swap
   endcase +LINE ;

: +BIND ( ^bind -- )
   {: b:^ :}
   s" " +LINE
   b +COMMENT
   s" : " +$ b BIND-FROM @ [: b +WORD-NAME ;] +NAMED
   s"  " +$ b +SIGNATURE
   b +GROUP
   b BIND-IFACE @ NUMBERED? if b +NUMBERED-CALL else b +VTABLE-CALL then
   b true +ANSWERS b false +ANSWERS
   s"  ;" +LINE ;

: EACH-IFACE ( [ ^iface -- ] -- )
   {: q :}
   JOB @ JOB-IFACES @ {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT q execute loop ;

\ The helpers the members call, written before any public name, which then
\ cannot shadow a word the helpers call.
: +HELPERS ( -- )
   JOB @ JOB-USES @ 0= if exit then
   s" private" +LINE
   USE-I2-FIELD 2 * 1- USES? if s" " +LINE +LINES then
   +OUT-CELL +COPY +BSTR-CELL +OPTION-FIELD +NATIVE-RECORD
   +NUMBER +OBJECT-AT +DISPATCH-AT +DISPATCHES-AT
   s" " +LINE ;

: +BODY ( -- )
   JOB @ {: j:^ :}
   +HEAD +HELPERS
   s" public" +LINE
   [: +IFACE ;] EACH-IFACE
   j JOB-COCLASSES @ {: cv:^ :}
   cv VEC:COUNT 0 ?do cv i VEC:AT +COCLASS loop
   s" " +LINE s" private" +LINE s" " +LINE
   [: +DOWNCAST ;] EACH-IFACE
   s" " +LINE s" public" +LINE s" " +LINE
   [: +UPCAST ;] EACH-IFACE
   s" " +LINE
   s" \ The null interface pointer as each type, passed for an interface argument" +LINE
   s" \ that names no object; no method is called through it." +LINE
   [: +NULL ;] EACH-IFACE
   [: +QUERY ;] EACH-IFACE
   j JOB-ENUMS @ {: ev:^ :}
   ev VEC:COUNT 0 ?do ev i VEC:AT +ENUM loop
   +RECORDS
   j JOB-BINDS @ {: bv:^ :}
   bv VEC:COUNT 0 ?do bv i VEC:AT +BIND loop
   s" " +LINE s" ;package" +LINE ;

: NEW-JOB ( ^ARENA:arena -- )
   {: a:^ :}
   a JOBS-NEW {: j:^ :}
   a j JOB-ARENA !
   0 j JOB-GIVEN !
   0 j JOB-USES !
   a ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] entry VEC:NEW j JOB-ENTRIES !
   al 0 [type] iface VEC:NEW j JOB-IFACES !
   al 0 [type] coclass VEC:NEW j JOB-COCLASSES !
   al 0 [type] bind VEC:NEW j JOB-BINDS !
   al 0 [type] noted VEC:NEW j JOB-ENUMS !
   al 0 [type] noted VEC:NEW j JOB-RECORDS !
   al 0 [type] n VEC:NEW j JOB-ORDERED !
   al 0 [type] named VEC:NEW j JOB-NAMES !
   al 0 [type] named VEC:NEW j JOB-TYPES !
   al VEC:NEW-BYTES j JOB-TEXT !
   j JOB ! ;

\ The public name's text.
: NAMED$ ( ^named -- str )
   {: r:^ :}
   JOB @ JOB-TEXT @ VEC:BYTES r NAMED-START @ r NAMED-LEN @ STR:SLICE ;

\ Rejects the name `again` writes, which `first` wrote before it in any case.
: REJECT-REPEAT ( ^named ^named -- )
   {: first:^ again:^ :}
   first NAMED-FROM @ {: e:^ :}
   again NAMED-FROM @ ENTRY-OPEN
   s" writes `" REJECTION:EMIT-STR  again NAMED$ REJECTION:EMIT-STR
   s" `, a name Habu reads as one written before it" REJECTION:EMIT-STR
   s" first written" REJECTION:NOTE
   s" as `" REJECTION:EMIT-STR  first NAMED$ REJECTION:EMIT-STR
   s" ` for line " REJECTION:EMIT-STR  e ENTRY-LINE @ REJECTION:EMIT-U
   s" : `" REJECTION:EMIT-STR  e ENTRY-TEXT REJECTION:EMIT-STR
   s" `" REJECTION:EMIT-STR
   s" Habu names ignore case; drop one of the lines from the manifest or give another --strip"
   STOP-DATA ;

\ Rejects the k-th name of v when an earlier one is the same in any case.
: REPEAT-OF ( ^VEC:vector<named> n -- )
   {: v:^ k:n :}
   v k VEC:AT {: r:^ :}
   k 0 ?do
      v i VEC:AT {: q:^ :}
      q NAMED$ r NAMED$ STR:=CI if q r REJECT-REPEAT then
   loop ;

: REPEATS ( ^VEC:vector<named> -- )
   {: v:^ :}
   v VEC:COUNT 0 ?do v i REPEAT-OF loop ;

: CHECK-NAMES ( -- )
   JOB @ JOB-NAMES @ REPEATS
   JOB @ JOB-TYPES @ REPEATS ;

: RUN ( ^ARENA:arena -- )
   NEW-JOB
   OPTIONS
   FULL-LIB
   READ-MANIFEST
   OPEN-LIB
   ADD-TYPES
   BIND-ENTRIES
   PLAN-RECORDS
   +BODY
   CHECK-NAMES
   JOB @ {: j:^ :}
   j JOB-OUT @ j JOB-TEXT @ VEC:BYTES FS:ATOMIC-WRITE-FILE
   s" com-bind: " type j JOB-BINDS @ VEC:COUNT FMT:INT$ type
   s"  words written to " type j JOB-OUT @ type cr ;

public

: MAIN ( -- ) [: RUN ;] COM:WITH-STA ;

;package
