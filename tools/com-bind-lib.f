\ com-bind-lib.f - package COM-BIND, the command tools/com-bind.f runs: typed
\ Habu bindings to the members a manifest names in a COM type library.
\ The manifest holds sorted, distinct `Interface.Member` lines. Each interface
\ it names gets a NEWTYPE, its IID and a cast through QUERY; each member a word
\ per accessor, calling the vtable slot its FUNCDESC's oVft gives in the
\ interface or the nearest base that declares it; the enums and records the
\ signatures name get constants. A name is the library's in kebab case, a
\ digit kept with the word before it, PREFIX stripped from interface names.
\ An in-parameter is taken in order and the [retval] answered first, then the
\ other out-parameters in order. A member whose signature holds a type no
\ binding maps is rejected, and no file is written. The output depends only
\ on the library, the manifest and the options.
\ STORAGE CLASS. PROCESS-WIDE: the job being written and its output.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-typelib.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/le.f
require src/lib/string.f
require src/lib/uuid.f
require src/lib/vector.f

package COM-BIND
private

\ VARTYPEs COM names no constant for.
6 constant VT-CY
14 constant VT-DECIMAL
24 constant VT-VOID
25 constant VT-HRESULT
26 constant VT-PTR
27 constant VT-SAFEARRAY
28 constant VT-CARRAY
29 constant VT-USERDEFINED
30 constant VT-LPSTR
31 constant VT-LPWSTR

\ PARAMFLAGs and INVOKEKINDs.
1 constant FLAG-IN
2 constant FLAG-OUT
8 constant FLAG-RETVAL
2 constant INVOKE-GET
4 constant INVOKE-PUT
8 constant INVOKE-PUTREF

\ ITypeLib's vtable byte offsets.
56 constant LIB-ATTR-SLOT
72 constant LIB-DOC-SLOT
96 constant LIB-ATTR-FREE-SLOT
-1 constant MEMBER-NIL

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

\ The generated file's private helpers a member's code calls, in the order
\ they are written; up to USE-ARRAY-AT each is one line.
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
65536 constant USE-OUT-CELL
131072 constant USE-COPY

\ The options given, a bit each.
1 constant GIVEN-TYPELIB
2 constant GIVEN-LIBID
4 constant GIVEN-MANIFEST
8 constant GIVEN-PACKAGE
16 constant GIVEN-STRIP
32 constant GIVEN-OUT

\ A manifest line.
STRUCTURE entry DERIVE addr
   FIELD iface str
   FIELD member str
   FIELD line n
;STRUCTURE

\ A manifest interface, its vtable type and the first line naming it.
STRUCTURE iface DERIVE addr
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

\ An enum or record to write and the first line whose member names it.
STRUCTURE noted DERIVE addr
   FIELD name str
   FIELD from ^entry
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
   FIELD libid str
   FIELD major str
   FIELD minor str
   FIELD manifest str
   FIELD package str
   FIELD strip str
   FIELD out str
   FIELD lib COM:unknown
   FIELD entries ^VEC:vector<entry>
   FIELD ifaces ^VEC:vector<iface>
   FIELD binds ^VEC:vector<bind>
   FIELD enums ^VEC:vector<noted>
   FIELD records ^VEC:vector<noted>
   FIELD names ^VEC:vector<named>
   FIELD uses n
   FIELD text ^VEC:vector<u8>
;STRUCTURE

ARENA JOBS job

\ A TLIBATTR the library owns.
CAST: >FOREIGN ( n -- ^u8 )

TYPED-VARIABLE JOB ^job

: ARENA@ ( -- ^ARENA:arena ) JOB @ JOB-ARENA @ ;

: +$ ( str -- ) JOB @ JOB-TEXT @ VEC:APPEND ;

: +N ( n -- ) FMT:INT$ +$ ;

: +HEX ( n n -- ) FMT:HEX-WIDTH$ +$ ;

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
   c p c! ;

: LOWER? ( n -- bool ) dup [char] a < 0= swap [char] z > 0= and ;

: UPPER? ( n -- bool ) dup [char] A < 0= swap [char] Z > 0= and ;

: BYTE-AT ( str n -- n ) swap STR:DATA + c@ ;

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
   s i BYTE-AT {: c:n :}
   c [char] _ = if start DASH exit then
   s i BREAK? if start DASH then
   up if c STR:ASCII-UPPER else c STR:ASCII-LOWER then +BYTE ;

\ The name in kebab case, upper-case when `up` is true.
: +KEBAB ( str bool -- )
   {: s:str up:bool :}
   TEXT-COUNT {: start:n :}
   s STR:LEN 0 ?do s i up start KEBAB-BYTE loop
   TEXT-COUNT start >  LAST-BYTE [char] - = and if
      JOB @ JOB-TEXT @ TEXT-COUNT 1- VEC:RESIZE
   then ;

: STRIPPED ( str -- str )
   {: s:str :}
   JOB @ JOB-STRIP @ {: p:str :}
   s p STR:STARTS-WITH? 0= if s exit then
   s p STR:LEN s STR:LEN p STR:LEN - STR:SLICE ;

\ An interface's name, stripped and in kebab case: lower case as its type, upper
\ case as its words' stem.
: +TYPE-NAME ( str -- ) STRIPPED false +KEBAB ;

: +STEM ( str -- ) STRIPPED true +KEBAB ;

\ Runs q, which writes a public name, and records the name for the entry.
: +NAMED ( ^entry [ -- ] -- )
   {: e:^ q :}
   TEXT-COUNT {: at:n :}
   q execute
   JOB @ JOB-NAMES @ VEC:PUSH {: r:^ :}
   at r NAMED-START !
   TEXT-COUNT at - r NAMED-LEN !
   e r NAMED-FROM ! ;

: USAGE ( -- )
   REJECTION:HELP
   s" usage: tools/com-bind.f (--typelib PATH | --libid GUID MAJOR MINOR) --manifest FILE --package NAME --strip PREFIX -o OUT.f"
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

\ The entry's line: both names are slices of it.
: ENTRY-TEXT ( ^entry -- str )
   {: e:^ :}
   e ENTRY-IFACE @ STR:DATA
   e ENTRY-MEMBER @ STR:DATA e ENTRY-MEMBER @ STR:LEN + over - >str ;

: ENTRY-OPEN ( ^entry -- )
   {: e:^ :}
   e ENTRY-LINE @ e ENTRY-TEXT LINE-OPEN ;

: STOP-DATA ( str -- )
   REJECTION:HELP REJECTION:EMIT-STR
   EXIT-STATUS:DATAERR REJECTION:STOP ;

\ The name of a VARTYPE, else empty.
: VT-NAME ( n -- str )
   case
      COM:VT-I2 of s" I2" endof
      COM:VT-I4 of s" I4" endof
      COM:VT-R4 of s" R4" endof
      COM:VT-R8 of s" R8" endof
      VT-CY of s" CY" endof
      COM:VT-DATE of s" DATE" endof
      COM:VT-BSTR of s" BSTR" endof
      COM:VT-DISPATCH of s" DISPATCH" endof
      COM:VT-ERROR of s" ERROR" endof
      COM:VT-BOOL of s" BOOL" endof
      COM:VT-VARIANT of s" VARIANT" endof
      COM:VT-UNKNOWN of s" UNKNOWN" endof
      VT-DECIMAL of s" DECIMAL" endof
      COM:VT-I1 of s" I1" endof
      COM:VT-UI1 of s" UI1" endof
      COM:VT-UI2 of s" UI2" endof
      COM:VT-UI4 of s" UI4" endof
      COM:VT-I8 of s" I8" endof
      COM:VT-UI8 of s" UI8" endof
      COM:VT-INT of s" INT" endof
      COM:VT-UINT of s" UINT" endof
      VT-VOID of s" VOID" endof
      VT-HRESULT of s" HRESULT" endof
      VT-PTR of s" PTR" endof
      VT-SAFEARRAY of s" SAFEARRAY" endof
      VT-CARRAY of s" CARRAY" endof
      VT-USERDEFINED of s" USERDEFINED" endof
      VT-LPSTR of s" LPSTR" endof
      VT-LPWSTR of s" LPWSTR" endof
      s" " swap
   endcase ;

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
   vt VT-NAME {: s:str :}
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
   d COM-DESC:INNER @ NULL-PTR = if exit then
   s"  to " REJECTION:EMIT-STR
   d COM-DESC:INNER @ RECURSE ;

: MAPPED-HELP ( -- )
   s" the bindings map BSTR, the integer types, ERROR, BOOL, R8, R4, enums, interfaces, VARIANT and SAFEARRAY, and VARIANT alone [in, out]; drop the member from the manifest"
   STOP-DATA ;

: DIRECTION ( ^COM:param -- n ) COM-PARAM:FLAGS @ FLAG-IN FLAG-OUT or and ;

\ Out and not in: an [in, out] parameter is taken as an in-parameter.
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

\ Reads the option at i; answers the index after it.
: OPTION ( n -- n )
   {: i:n :}
   JOB @ {: j:^ :}
   i ARG {: o:str :}
   o s" --typelib" STR:= if i GIVEN-TYPELIB j JOB-TYPELIB SET exit then
   o s" --libid" STR:= if i LIBID-OPTION exit then
   o s" --manifest" STR:= if i GIVEN-MANIFEST j JOB-MANIFEST SET exit then
   o s" --package" STR:= if i GIVEN-PACKAGE j JOB-PACKAGE SET exit then
   o s" --strip" STR:= if i GIVEN-STRIP j JOB-STRIP SET exit then
   o s" -o" STR:= if i GIVEN-OUT j JOB-OUT SET exit then
   s" unknown argument " o REJECT-ARG ;

: REQUIRE-GIVEN ( n str -- )
   {: bit:n name:str :}
   bit GIVEN? 0= if name REJECT-MISSING then ;

: OPTIONS ( -- )
   0 begin dup SCRIPT-ARGC < while OPTION repeat drop
   GIVEN-TYPELIB GIVEN? bool>n GIVEN-LIBID GIVEN? bool>n = if
      s" give one library, by path or by LIBID: " s" --typelib or --libid" REJECT-ARG
   then
   GIVEN-MANIFEST s" --manifest" REQUIRE-GIVEN
   GIVEN-PACKAGE s" --package" REQUIRE-GIVEN
   GIVEN-STRIP s" --strip" REQUIRE-GIVEN
   GIVEN-OUT s" -o" REQUIRE-GIVEN ;

\ Registry-format GUID text: {xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx}.
: REGISTRY? ( str -- bool )
   {: s:str :}
   s STR:LEN 38 <> if false exit then
   s 0 BYTE-AT [char] { <> if false exit then
   s 37 BYTE-AT [char] } <> if false exit then
   s 1 36 STR:SLICE UUID:TEXT? ;

: HEX-AT ( str n n -- n )
   {: s:str at:n len:n :}
   0 len 0 ?do 4 lshift s at i + BYTE-AT STR:HEX-DIGIT-VALUE or loop ;

\ The GUID's 16 bytes: Data1, Data2 and Data3 little-endian, then Data4's
\ eight bytes in order.
: GUID-BYTES ( str -- ^u8 )
   {: s:str :}
   s REGISTRY? 0= if s" not a GUID in registry format: " s REJECT-ARG then
   ARENA@ 16 ARENA:ALLOC drop {: g:^ :}
   s 1 8 HEX-AT g LE:U32!
   s 10 4 HEX-AT g 4 + LE:U16!
   s 15 4 HEX-AT g 6 + LE:U16!
   2 0 ?do s 20 i 2 * + 2 HEX-AT g 8 + i + c! loop
   6 0 ?do s 25 i 2 * + 2 HEX-AT g 10 + i + c! loop
   g ;

: VERSION ( str -- n )
   {: s:str :}
   s STR:DIGITS? 0= if s" not a version number: " s REJECT-ARG then
   0 s STR:LEN 0 ?do 10 * s i BYTE-AT STR:DIGIT-VALUE + loop ;

: LOAD-LIB ( -- )
   JOB @ {: j:^ :}
   GIVEN-TYPELIB GIVEN? if
      ARENA@ j JOB-TYPELIB @ COM:LOAD-TYPELIB j JOB-LIB ! exit
   then
   j JOB-LIBID @ GUID-BYTES {: g:^ :}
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

\ Notes a library path whose file does not exist.
: NOTE-NO-FILE ( -- )
   GIVEN-TYPELIB GIVEN? 0= if exit then
   JOB @ JOB-TYPELIB @ LIB-FILE {: f:str :}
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

: +GUID ( ^u8 -- )
   {: g:^ :}
   s" {" +$ g LE:U32@ 8 +HEX
   s" -" +$ g 4 + LE:U16@ 4 +HEX
   s" -" +$ g 6 + LE:U16@ 4 +HEX
   s" -" +$ 2 0 ?do g 8 + i + c@ 2 +HEX loop
   s" -" +$ 8 2 ?do g 8 + i + c@ 2 +HEX loop
   s" }" +$ ;

: LIB-NAME ( -- str )
   ARENA@ {: a:^ :}
   a 1 cells ARENA:ALLOC drop CELL-VIEW {: out:^ :}
   0 out !
   a JOB @ JOB-LIB @ LIB-DOC-SLOT 5 COM:METHOD MEMBER-NIL COM:PASS
   out FFI:>CELL COM:PASS 0 COM:PASS 0 COM:PASS 0 COM:PASS COM:DONE
   a out @ COM:BSTR> ;

\ The TLIBATTR's LIBID, then its major and minor version at 24 and 26.
: +ATTR ( ^u8 -- )
   {: p:^ :}
   p +GUID s"  " +$
   p 24 + LE:U16@ +N s" ." +$ p 26 + LE:U16@ +N ;

\ The library's LIBID and version, from GetLibAttr's TLIBATTR, released after.
: +LIB-ID ( -- )
   ARENA@ {: a:^ :}
   JOB @ JOB-LIB @ {: lib:COM:unknown :}
   a 1 cells ARENA:ALLOC drop CELL-VIEW {: out:^ :}
   0 out !
   a lib LIB-ATTR-SLOT 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   out @ >FOREIGN {: p:^ :}
   [: p +ATTR ;]
   [: a lib LIB-ATTR-FREE-SLOT 1 COM:METHOD p FFI:>CELL COM:PASS COM:DONE-N drop ;]
   finally ;

: NEW-ENTRY ( str str n -- )
   {: iname:str mname:str n:n :}
   JOB @ JOB-ENTRIES @ VEC:PUSH {: e:^ :}
   iname e ENTRY-IFACE !
   mname e ENTRY-MEMBER !
   n e ENTRY-LINE ! ;

: LAST-LINE ( -- str )
   JOB @ JOB-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0= if s" " exit then
   v v VEC:COUNT 1- VEC:AT ENTRY-TEXT ;

: NOT-MEMBER ( n str -- )
   LINE-OPEN s" is not Interface.Member" REJECTION:EMIT-STR
   s" write one `Interface.Member` a line" STOP-DATA ;

\ An `Interface.Member` line, after the line before it in byte order; a line
\ with no dot splits at an index past its end.
: ENTRY ( str n -- )
   {: s:str n:n :}
   s [char] . 0 STR:SPLIT-NEXT drop {: iname:str next:n :}
   next s STR:LEN > if n s NOT-MEMBER then
   s next s STR:LEN next - STR:SLICE {: mname:str :}
   iname STR:LEN 0=  mname STR:LEN 0= or
   mname [char] . STR:COUNT-CHAR 0<> or if n s NOT-MEMBER then
   LAST-LINE s STR:< 0= JOB @ JOB-ENTRIES @ VEC:COUNT 0<> and if
      n s LINE-OPEN s" does not follow the line before it in byte order" REJECTION:EMIT-STR
      s" sort the manifest's lines by their bytes, each once" STOP-DATA
   then
   iname mname n NEW-ENTRY ;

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

: IFACE? ( str -- bool )
   {: s:str :}
   JOB @ JOB-IFACES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT IFACE-NAME @ s STR:= if true unloop exit then
   loop false ;

: ADD-IFACE ( ^entry -- )
   {: e:^ :}
   e ENTRY-IFACE @ {: s:str :}
   s IFACE? if exit then
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE {: ti:COM:unknown found:bool :}
   found 0= if
      e ENTRY-OPEN
      s" names no type of the library: " REJECTION:EMIT-STR s REJECTION:EMIT-STR
      s" name an interface the type library declares" STOP-DATA
   then
   ti VTABLE-OF {: t:^ ok:bool :}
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

: ADD-IFACES ( -- )
   JOB @ JOB-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT ADD-IFACE loop ;

: IFACE-TYPE-OF ( str -- ^COM:type )
   {: s:str :}
   JOB @ JOB-IFACES @ {: v:^ :}
   v 0 VEC:AT IFACE-TYPE @
   v VEC:COUNT 0 ?do
      v i VEC:AT {: f:^ :}
      f IFACE-NAME @ s STR:= if drop f IFACE-TYPE @ then
   loop ;

: INT-VT? ( n -- bool )
   {: vt:n :}
   vt COM:VT-I2 =  vt COM:VT-I4 = or  vt COM:VT-ERROR = or
   vt COM:VT-I1 < 0=  vt COM:VT-UINT > 0= and  or ;

: USER-KIND? ( ^COM:desc n -- bool )
   {: d:^ kind:n :}
   d COM-DESC:VT @ VT-USERDEFINED =  d COM-DESC:KIND @ kind = and ;

\ The type an alias names, followed until it is not an alias.
: UNALIASED ( ^COM:desc -- ^COM:desc )
   {: d:^ :}
   d COM:TKIND-ALIAS USER-KIND? 0= if d exit then
   d COM-DESC:INNER @ RECURSE ;

\ The type a pointer points at or an array holds.
: INNER-TYPE ( ^COM:desc -- ^COM:desc ) COM-DESC:INNER @ UNALIASED ;

: IFACE-KIND? ( ^COM:desc -- bool )
   {: d:^ :}
   d COM:TKIND-INTERFACE USER-KIND?  d COM:TKIND-DISPATCH USER-KIND? or ;

: POINTER? ( ^COM:desc -- bool ) COM-DESC:VT @ VT-PTR = ;

\ An interface pointer: a manifest interface's or another.
: IFACE-CLASS ( ^COM:desc -- n )
   {: d:^ :}
   d INNER-TYPE {: in:^ :}
   in IFACE-KIND? 0= if C-NONE exit then
   in COM-DESC:NAME @ IFACE? if C-TYPED exit then
   C-UNKNOWN ;

\ How a value of the type crosses a call, C-NONE when no binding maps it.
: CLASS ( ^COM:desc -- n )
   {: d:^ :}
   d COM-DESC:VT @ {: vt:n :}
   d POINTER? if d IFACE-CLASS exit then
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
      VT-SAFEARRAY of C-ARRAY endof
      C-NONE swap
   endcase ;

\ An [in, out] pointer crosses only as the caller's VARIANT, updated in place.
: IN-CLASS ( ^COM:param -- n )
   {: p:^ :}
   p COM-PARAM:DESC @ UNALIASED {: d:^ :}
   d POINTER? if
      d INNER-TYPE COM-DESC:VT @ COM:VT-VARIANT = if C-VARIANT-REF exit then
      p IN-OUT? if C-NONE exit then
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

\ The type a value crosses as: the parameter's own, or an out-parameter's
\ pointee.
: VALUE-DESC ( ^COM:param -- ^COM:desc )
   {: p:^ :}
   p COM-PARAM:DESC @ UNALIASED {: d:^ :}
   p OUT? if d INNER-TYPE exit then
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

\ The enum or record parameter i's value names, or its array's elements do.
: NOTE-TYPES ( ^entry ^COM:func n ^COM:desc -- )
   {: e:^ f:^ i:n d:^ :}
   d UNALIASED {: t:^ :}
   t COM:TKIND-ENUM USER-KIND? if e f i t JOB @ JOB-ENUMS @ NOTE-TYPE then
   t COM:TKIND-RECORD USER-KIND? if e f i t JOB @ JOB-RECORDS @ NOTE-TYPE then
   t COM-DESC:VT @ VT-SAFEARRAY = if e f i t COM-DESC:INNER @ RECURSE then ;

: USE ( n -- )
   JOB @ JOB-USES {: u:^ :}
   u @ or u ! ;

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
      0 swap
   endcase ;

: NOTE-USES ( ^COM:param n -- )
   {: p:^ c:n :}
   p OUT? if
      c C-STR = c C-INT = or c C-BOOL = or c C-R8 = or c C-R4 = or
      c C-ENUM = or if USE-OUT-CELL USE then
      p c READER USE
      exit
   then
   c C-BOOL = if USE-PASS-BOOL USE then
   c C-UNKNOWN = c C-TYPED = or if USE-UNKNOWN-N USE then
   c C-ARRAY = if USE-ARRAY-N USE then
   c C-VARIANT = if USE-COPY USE then ;

: CHECK-PARAM ( ^entry ^COM:func n -- )
   {: e:^ f:^ i:n :}
   f COM-FUNC:PARAMS @ i VEC:AT {: p:^ :}
   p PARAM-CLASS {: c:n :}
   c C-NONE = if e f i REJECT-PARAM then
   p c NOTE-USES
   e f i p VALUE-DESC NOTE-TYPES ;

: CHECK-FUNC ( ^entry ^COM:func -- )
   {: e:^ f:^ :}
   f COM-FUNC:RESULT @ COM-DESC:VT @ VT-HRESULT <> if e f REJECT-RESULT then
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

: BIND-ENTRY ( ^entry -- )
   {: e:^ :}
   e ENTRY-IFACE @ {: iname:str :}
   e iname IFACE-TYPE-OF BIND-IN 0<> if exit then
   e ENTRY-OPEN
   s" names no member of " REJECTION:EMIT-STR  iname REJECTION:EMIT-STR
   s"  or its bases" REJECTION:EMIT-STR
   s" name a member the type library declares" STOP-DATA ;

: BIND-ENTRIES ( -- )
   JOB @ JOB-ENTRIES @ {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT BIND-ENTRY loop ;

: +HEAD ( -- )
   s" \ COM bindings written by tools/com-bind.f; do not edit." +LINE
   s" \ Library: " +$ LIB-NAME +$ s"  " +$ +LIB-ID s" " +LINE
   s" \ Manifest: " +$ JOB @ JOB-MANIFEST @ +LINE
   s" HB-TARGET-WINDOWS? ?TARGET" +LINE
   s" require src/lib/com.f" +LINE
   s" require src/lib/com-variant.f" +LINE
   s" require src/lib/arena.f" +LINE
   s" require src/lib/ffi-abi.f" +LINE
   s" require src/lib/float32.f" +LINE
   s" require src/lib/ieee754.f" +LINE
   s" require src/lib/le.f" +LINE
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

\ Rejects the entry's interface's type name, written from `at`, when Habu
\ cannot declare it.
: REJECT-TYPE-NAME ( ^entry n -- )
   {: e:^ at:n :}
   at WRITTEN {: s:str :}
   s DECLARABLE? if exit then
   e ENTRY-OPEN
   s" names interface `" REJECTION:EMIT-STR  e ENTRY-IFACE @ REJECTION:EMIT-STR
   s" `, which strips to " REJECTION:EMIT-STR  s STRIPS-TO
   s" give a shorter --strip" STOP-DATA ;

: +IFACE ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   f IFACE-FROM @ {: e:^ :}
   s" " +LINE
   s" NEWTYPE " +$ TEXT-COUNT {: at:n :}
   s +TYPE-NAME e at REJECT-TYPE-NAME s" " +LINE
   s" GUID: " +$ e [: s +STEM s" -IID" +$ ;] +NAMED s"  " +$
   f IFACE-TYPE @ COM-TYPE:GUID @ +GUID s" " +LINE ;

: +CASTS ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   s" CAST: UNKNOWN>" +$ s +STEM s"  ( COM:unknown -- " +$ s +TYPE-NAME s"  )" +LINE
   s" CAST: " +$ s +STEM s" >UNKNOWN ( " +$ s +TYPE-NAME s"  -- COM:unknown )" +LINE ;

: +QUERY ( ^iface -- )
   {: f:^ :}
   f IFACE-NAME @ {: s:str :}
   s" " +LINE
   s" : " +$ f IFACE-FROM @ [: s" >" +$ s +STEM ;] +NAMED
   s"  ( ^ARENA:arena COM:unknown -- " +$ s +TYPE-NAME s"  )" +LINE
   s"    " +$ s +STEM s" -IID COM:QUERY UNKNOWN>" +$ s +STEM s"  ;" +LINE ;

: USES? ( n -- bool ) JOB @ JOB-USES @ and 0<> ;

: HELPER-LINE ( n -- str )
   case
      USE-UNKNOWN-N of s" CAST: UNKNOWN>N ( COM:unknown -- n )" endof
      USE-ARRAY-N of s" CAST: ARRAY>N ( COM:array -- n )" endof
      USE-PASS-BOOL of s" : PASS-BOOL ( COM:call bool -- COM:call ) bool>n COM:PASS ;" endof
      USE-BSTR-AT of s" : BSTR@ ( ^ARENA:arena ^n -- str ) @ COM:BSTR> ;" endof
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
      s" " swap
   endcase ;

: HELPER-NAME ( n -- str )
   HELPER-LINE [char] ( 2 STR:SPLIT-NEXT drop drop STR:TRIM ;

: +LINES ( -- )
   USE-ARRAY-AT 2 * 1 ?do
      i USES? if i HELPER-LINE +LINE then
   i +loop ;

: +OUT-CELL ( -- )
   USE-OUT-CELL USES? 0= if exit then
   s" " +LINE
   s" \ A zeroed cell an out-parameter's value is written into." +LINE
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

: +RECORD ( ^noted -- )
   {: n:^ :}
   n NOTED-NAME @ {: s:str :}
   n NOTED-FROM @ {: e:^ :}
   ARENA@ JOB @ JOB-LIB @ s COM:FIND-TYPE drop {: ti:COM:unknown :}
   ARENA@ ti COM:READ-TYPE {: t:^ :}
   t COM-TYPE:VARS @ {: v:^ :}
   s" " +LINE
   s" \ record " +$ s +LINE
   t COM-TYPE:SIZE @ s s" Size" e +CONSTANT
   v VEC:COUNT 0 ?do
      v i VEC:AT {: x:^ :}
      x COM-VAR:OFFSET @ s x COM-VAR:NAME @ e +CONSTANT
   loop ;

: PARAM ( ^bind n -- ^COM:param ) swap BIND-FUNC @ COM-FUNC:PARAMS @ swap VEC:AT ;

: PARAM-COUNT ( ^bind -- n ) BIND-FUNC @ COM-FUNC:PARAMS @ VEC:COUNT ;

: +LOCAL ( n -- ) s" p" +$ 1+ +N ;

\ The type a value of the class crosses as.
: +TOKEN ( ^COM:param n -- )
   {: p:^ c:n :}
   c case
      C-STR of s" str" +$ endof
      C-INT of s" n" +$ endof
      C-ENUM of s" n" +$ endof
      C-BOOL of s" bool" +$ endof
      C-R8 of s" r" +$ endof
      C-R4 of s" r" +$ endof
      C-UNKNOWN of s" COM:unknown" +$ endof
      C-TYPED of p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +TYPE-NAME endof
      C-VARIANT of s" ^COM:value" +$ endof
      C-VARIANT-REF of s" ^COM:value" +$ endof
      C-ARRAY of s" COM:array" +$ endof
   endcase ;

: PARAM-TOKEN ( ^COM:param -- ) dup PARAM-CLASS +TOKEN ;

: +INS ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? 0= if s"  " +$ p PARAM-TOKEN then
   loop ;

\ The [retval]'s type when `ret` is true, else the other out-parameters' in
\ order.
: +OUTS ( ^bind bool -- )
   {: b:^ ret:bool :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT?  p RETVAL? bool>n ret bool>n = and if
         s"  " +$ p PARAM-TOKEN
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
         c C-VARIANT = c C-VARIANT-REF = or if s" ^" +$ else p c +TOKEN then
      then
   loop
   s"  :}" +$ ;

\ The out-parameter's cell, slot or VARIANT, bound to its local.
: +OUT-SLOT ( ^COM:param n -- )
   {: p:^ i:n :}
   +IN s" a " +$
   p PARAM-CLASS case
      C-UNKNOWN of s" COM:OUT-SLOT" endof
      C-TYPED of s" COM:OUT-SLOT" endof
      C-VARIANT of s" COM:VARIANT" endof
      C-ARRAY of s" COM:ARRAY-SLOT" endof
      s" OUT-CELL" swap
   endcase +$
   s"  {: " +$ i +LOCAL s" :^ :}" +$ ;

: +OUT-SLOTS ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? if p i +OUT-SLOT then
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
   c C-STR = if s" a " +$ i +LOCAL s"  COM:>BSTR COM:PASS" +$ exit then
   c C-VARIANT = if s" a " +$ i +LOCAL s"  VALUE-COPY COM:PASS" +$ exit then
   i +LOCAL
   c case
      C-BOOL of s"  PASS-BOOL" endof
      C-R8 of s"  COM:PASS-R" endof
      C-R4 of s"  COM:PASS-R4" endof
      C-UNKNOWN of s"  UNKNOWN>N COM:PASS" endof
      C-VARIANT-REF of s"  FFI:>CELL COM:PASS" endof
      C-ARRAY of s"  ARRAY>N COM:PASS" endof
      C-TYPED of
         s"  " +$ p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +STEM
         s" >UNKNOWN UNKNOWN>N COM:PASS"
      endof
      s"  COM:PASS" swap
   endcase +$ ;

: +PASSES ( ^bind -- )
   {: b:^ :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT? if +IN i +LOCAL s"  FFI:>CELL COM:PASS" +$ else p i +PASS-IN then
   loop ;

: +ANSWER ( ^COM:param n -- )
   {: p:^ i:n :}
   +IN
   p PARAM-CLASS {: c:n :}
   c C-STR = if s" a " +$ then
   i +LOCAL
   p c READER {: r:n :}
   r 0<> if s"  " +$ r HELPER-NAME +$ then
   c C-TYPED = if
      s"  UNKNOWN>" +$ p VALUE-DESC INNER-TYPE COM-DESC:NAME @ +STEM
   then ;

\ The [retval]'s value when `ret` is true, else the other out-parameters' in
\ order.
: +ANSWERS ( ^bind bool -- )
   {: b:^ ret:bool :}
   b PARAM-COUNT 0 ?do
      b i PARAM {: p:^ :}
      p OUT?  p RETVAL? bool>n ret bool>n = and if p i +ANSWER then
   loop ;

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
   b +GROUP b +OUT-SLOTS b +METHOD b +PASSES
   +IN s" COM:DONE" +$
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
   USE-ARRAY-AT 2 * 1- USES? if s" " +LINE +LINES then
   +OUT-CELL +COPY
   s" " +LINE ;

: +BODY ( -- )
   JOB @ {: j:^ :}
   +HEAD +HELPERS
   s" public" +LINE
   [: +IFACE ;] EACH-IFACE
   s" " +LINE s" private" +LINE s" " +LINE
   [: +CASTS ;] EACH-IFACE
   s" " +LINE s" public" +LINE
   [: +QUERY ;] EACH-IFACE
   j JOB-ENUMS @ {: ev:^ :}
   ev VEC:COUNT 0 ?do ev i VEC:AT +ENUM loop
   j JOB-RECORDS @ {: rv:^ :}
   rv VEC:COUNT 0 ?do rv i VEC:AT +RECORD loop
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
   al 0 [type] bind VEC:NEW j JOB-BINDS !
   al 0 [type] noted VEC:NEW j JOB-ENUMS !
   al 0 [type] noted VEC:NEW j JOB-RECORDS !
   al 0 [type] named VEC:NEW j JOB-NAMES !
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

\ Rejects the k-th name when an earlier one is the same in any case.
: REPEAT-OF ( n -- )
   {: k:n :}
   JOB @ JOB-NAMES @ {: v:^ :}
   v k VEC:AT {: r:^ :}
   k 0 ?do
      v i VEC:AT {: q:^ :}
      q NAMED$ r NAMED$ STR:=CI if q r REJECT-REPEAT then
   loop ;

: CHECK-NAMES ( -- )
   JOB @ JOB-NAMES @ {: v:^ :}
   v VEC:COUNT 0 ?do i REPEAT-OF loop ;

: RUN ( ^ARENA:arena -- )
   NEW-JOB
   OPTIONS
   READ-MANIFEST
   OPEN-LIB
   ADD-IFACES
   BIND-ENTRIES
   +BODY
   CHECK-NAMES
   JOB @ {: j:^ :}
   j JOB-OUT @ j JOB-TEXT @ VEC:BYTES FS:ATOMIC-WRITE-FILE
   s" com-bind: " type j JOB-BINDS @ VEC:COUNT FMT:INT$ type
   s"  words written to " type j JOB-OUT @ type cr ;

public

: MAIN ( -- ) [: RUN ;] COM:WITH-STA ;

;package
