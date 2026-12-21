\ com-typelib.f - COM type libraries, package COM: load one by path or by its
\ registered LIBID, walk its types by index or name, read an ITypeInfo into
\ records in the caller's arena, and find a registered record's IRecordInfo
\ by its GUID. Each TLIBATTR, TYPEATTR, FUNCDESC and VARDESC is released by
\ the word that fetched it, so no record points into the library.
\ Offsets are x64 oleaut32's.
\ STORAGE CLASS. CALLER-OWNED: records, strings and the interfaces the public
\ words answer live in the arena each takes.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-variant.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/adt/nullable.f

package COM
public

\ TYPEKIND, a type's kind.
0 constant TKIND-ENUM
1 constant TKIND-RECORD
2 constant TKIND-MODULE
3 constant TKIND-INTERFACE
4 constant TKIND-DISPATCH
5 constant TKIND-COCLASS
6 constant TKIND-ALIAS
7 constant TKIND-UNION

\ A TYPEDESC: its VARTYPE; for VT_PTR and VT_SAFEARRAY the type pointed at or
\ held, else none; for VT_USERDEFINED the referenced type's name and TKIND,
\ and for an alias the type it names in inner.
STRUCTURE desc DERIVE addr
   FIELD vt n
   FIELD inner nullable<desc>
   FIELD name str
   FIELD kind n
;STRUCTURE

\ flags: PARAMFLAG bits, in 1, out 2, retval 8, optional 16. A name the
\ library does not keep, such as a property put's value, is empty.
STRUCTURE param DERIVE addr
   FIELD name str
   FIELD desc ^desc
   FIELD flags n
;STRUCTURE

\ offset: the vtable byte offset (oVft); invoke: INVOKEKIND, func 1, get 2,
\ put 4, putref 8.
STRUCTURE func DERIVE addr
   FIELD name str
   FIELD id n
   FIELD offset n
   FIELD invoke n
   FIELD result ^desc
   FIELD params ^VEC:vector<param>
;STRUCTURE

\ A VARDESC: offset is a record or union field's byte offset (oInst), value a
\ constant's, an enum's included; each is 0 where the other applies.
STRUCTURE var DERIVE addr
   FIELD name str
   FIELD desc ^desc
   FIELD offset n
   FIELD value n
;STRUCTURE

\ guid: 16 bytes; size: cbSizeInstance; vft: cbSizeVft; flags: wTypeFlags;
\ bases: the implemented types' names, a coclass's interfaces or an
\ interface's base.
STRUCTURE type DERIVE addr
   FIELD name str
   FIELD kind n
   FIELD guid ^u8
   FIELD size n
   FIELD vft n
   FIELD flags n
   FIELD bases ^VEC:vector<str>
   FIELD funcs ^VEC:vector<func>
   FIELD vars ^VEC:vector<var>
;STRUCTURE

private

LIBRARY oleaut32.dll
FUNCTION: LOAD-TYPELIB-EX LoadTypeLibEx ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: LOAD-REG-TYPELIB LoadRegTypeLib ( ^u8 n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: COERCE-VARIANT VariantChangeType ( ^u8 n n n -- i32 ) ;FUNCTION

2 constant REGKIND-NONE
0 constant VAR-PERINSTANCE
2 constant VAR-CONST
$40 constant TYPEFLAG-DUAL
-1 constant MEMBER-NIL
24 constant VARIANT-BYTES
\ ITypeLib's vtable byte offsets.
24 constant LIB-COUNT-SLOT
32 constant LIB-INFO-SLOT
48 constant LIB-GUID-INFO-SLOT     \ GetTypeInfoOfGuid
56 constant LIB-ATTR-SLOT
72 constant LIB-DOC-SLOT
96 constant LIB-FREE-SLOT
\ ITypeInfo's.
24 constant GET-ATTR-SLOT
40 constant GET-FUNC-SLOT
48 constant GET-VAR-SLOT
56 constant GET-NAMES-SLOT
64 constant IMPL-REF-SLOT
96 constant INFO-DOC-SLOT
112 constant REF-INFO-SLOT
152 constant FREE-ATTR-SLOT
160 constant FREE-FUNC-SLOT
168 constant FREE-VAR-SLOT

ARENA DESCS desc
ARENA TYPES type

\ A library-owned TLIBATTR, TYPEATTR, FUNCDESC, VARDESC, TYPEDESC or VARIANT.
CAST: >FOREIGN ( n -- ^u8 )

: OUT-CELL ( ^ARENA:arena -- ^n ) 1 cells ARENA:ALLOC drop CELL-VIEW ;

\ ITypeLib::GetDocumentation's or ITypeInfo::GetDocumentation's name.
: DOC-NAME ( ^ARENA:arena ^ARENA:arena unknown n n -- str )
   {: a:^ w:^ u:unknown slot:n i:n :}
   w OUT-CELL {: out:^ :}
   w u slot 5 METHOD i PASS out FFI:>CELL PASS 0 PASS 0 PASS 0 PASS DONE
   a out @ BSTR> ;

: LIB-NAME ( ^ARENA:arena ^ARENA:arena unknown n -- str ) LIB-DOC-SLOT swap DOC-NAME ;

: INFO-NAME ( ^ARENA:arena ^ARENA:arena unknown n -- str ) INFO-DOC-SLOT swap DOC-NAME ;

: FETCH-INFO ( ^ARENA:arena unknown n ^unknown -- )
   {: a:^ lib:unknown i:n out:^ :}
   a lib LIB-INFO-SLOT 2 METHOD i PASS out FFI:>CELL PASS DONE ;

: COUNT-IN ( unknown ^ARENA:arena -- n ) swap LIB-COUNT-SLOT 0 METHOD DONE-N ;

\ The index of the type named `name`, -1 when none is.
: INDEX-OF ( unknown str ^ARENA:arena -- n )
   {: lib:unknown name:str w:^ :}
   lib w COUNT-IN {: count:n :}
   count 0 ?do
      w w lib i LIB-NAME name STR:= if i unloop exit then
   loop -1 ;

: REF-INFO ( ^ARENA:arena unknown n -- unknown )
   {: w:^ ti:unknown href:n :}
   w OUT-SLOT {: out:^ :}
   w ti REF-INFO-SLOT 2 METHOD href PASS out FFI:>CELL PASS DONE
   out @ ;

: IMPL-REF ( ^ARENA:arena unknown n -- n )
   {: w:^ ti:unknown i:n :}
   w OUT-CELL {: out:^ :}
   w ti IMPL-REF-SLOT 2 METHOD i PASS out FFI:>CELL PASS DONE
   out BYTE-VIEW LE:U32@ ;

: ATTR-OPEN ( ^ARENA:arena unknown -- ^u8 )
   {: w:^ ti:unknown :}
   w OUT-CELL {: out:^ :}
   w ti GET-ATTR-SLOT 1 METHOD out FFI:>CELL PASS DONE
   out @ >FOREIGN ;

: ATTR-CLOSE ( ^ARENA:arena unknown ^u8 -- )
   {: w:^ ti:unknown p:^ :}
   w ti FREE-ATTR-SLOT 1 METHOD p FFI:>CELL PASS DONE-N drop ;

: ATTR-KIND ( ^u8 -- n ) 44 + LE:U32@ ;

: ATTR-FLAGS ( ^u8 -- n ) 58 + LE:U16@ ;

\ An alias's tdescAlias, whose hrefs are relative to the alias's ITypeInfo.
: ATTR-ALIAS ( ^u8 -- ^u8 ) 64 + ;

: KIND-OF ( ^ARENA:arena unknown -- n )
   {: w:^ ti:unknown :}
   w ti ATTR-OPEN {: p:^ :}
   [: p ATTR-KIND ;] [: w ti p ATTR-CLOSE ;] finally ;

: DUAL? ( ^ARENA:arena unknown -- bool )
   {: w:^ ti:unknown :}
   w ti ATTR-OPEN {: p:^ :}
   [: p ATTR-KIND TKIND-DISPATCH =
      p ATTR-FLAGS TYPEFLAG-DUAL and 0<>  and ;]
   [: w ti p ATTR-CLOSE ;] finally ;

: REFERENCED ( ^ARENA:arena ^ARENA:arena unknown n ^desc -- unknown )
   {: a:^ w:^ ti:unknown href:n d:^ :}
   w ti href REF-INFO {: ref:unknown :}
   a w ref MEMBER-NIL INFO-NAME d COM-DESC:NAME !
   w ref KIND-OF d COM-DESC:KIND !
   ref ;

\ The TYPEDESC at `td`: vt at 8; at 0, the inner TYPEDESC's address or the
\ HREFTYPE.
: READ-DESC ( ^ARENA:arena ^ARENA:arena unknown ^u8 -- ^desc )
   {: a:^ w:^ ti:unknown td:^ :}
   a DESCS-NEW {: d:^ :}
   td 8 + LE:U16@ {: vt:n :}
   vt d COM-DESC:VT !
   vt VT-PTR =  vt VT-SAFEARRAY =  or if
      a w ti td LE:U64@ >FOREIGN RECURSE NULLABLE:SOME d COM-DESC:INNER !
   then
   vt VT-USERDEFINED = if
      a w ti td LE:U32@ d REFERENCED {: ref:unknown :}
      d COM-DESC:KIND @ TKIND-ALIAS = if
         w ref ATTR-OPEN {: p:^ :}
         [: a w ref p ATTR-ALIAS RECURSE NULLABLE:SOME d COM-DESC:INNER ! ;]
         [: w ref p ATTR-CLOSE ;] finally
      then
   then
   d ;

\ A TYPEATTR: cbSizeInstance at 40, typekind 44, cFuncs 48, cVars 50,
\ cImplTypes 52, cbSizeVft 54, wTypeFlags 58.
: COPY-ATTR ( ^ARENA:arena ^u8 ^type -- )
   {: a:^ p:^ t:^ :}
   p ATTR-KIND t COM-TYPE:KIND !
   a 16 ARENA:ALLOC drop {: g:^ :}
   p g 16 BYTE-COPY  g t COM-TYPE:GUID !
   p 40 + LE:U32@ t COM-TYPE:SIZE !
   p 54 + LE:U16@ t COM-TYPE:VFT !
   p ATTR-FLAGS t COM-TYPE:FLAGS !
   a ARENA:ALLOCATOR p 48 + LE:U16@ [type] func VEC:NEW-N t COM-TYPE:FUNCS !
   a ARENA:ALLOCATOR p 50 + LE:U16@ [type] var VEC:NEW-N t COM-TYPE:VARS !
   a ARENA:ALLOCATOR p 52 + LE:U16@ [type] str VEC:NEW-N t COM-TYPE:BASES ! ;

: READ-ATTR ( ^ARENA:arena ^ARENA:arena unknown ^type -- )
   {: a:^ w:^ ti:unknown t:^ :}
   w ti ATTR-OPEN {: p:^ :}
   [: a p t COPY-ATTR ;] [: w ti p ATTR-CLOSE ;] finally ;

: READ-BASES ( ^ARENA:arena ^ARENA:arena unknown ^type -- )
   {: a:^ w:^ ti:unknown t:^ :}
   t COM-TYPE:BASES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      w ti w ti i IMPL-REF REF-INFO {: base:unknown :}
      a w base MEMBER-NIL INFO-NAME  v i VEC:AT !
   loop ;

\ The function's name then its parameters' names, as many as the library
\ keeps, into `names`, `count` + 1 cells.
: GET-NAMES ( ^ARENA:arena unknown n ^n n -- )
   {: w:^ ti:unknown id:n names:^ count:n :}
   w OUT-CELL {: got:^ :}
   w ti GET-NAMES-SLOT 4 METHOD id PASS names FFI:>CELL PASS count 1+ PASS
   got FFI:>CELL PASS DONE ;

\ The function's name; the parameters' names go into `v`. Every BSTR
\ GetNames answers is freed before any other call can throw.
: FUNC-NAMES ( ^ARENA:arena ^ARENA:arena unknown n ^VEC:vector<param> -- str )
   {: a:^ w:^ ti:unknown id:n v:^ :}
   v VEC:COUNT {: count:n :}
   w count 1+ cells ARENA:ALLOC drop CELL-VIEW {: names:^ :}
   w ti id names count GET-NAMES
   a names @ BSTR>
   count 0 ?do
      a names i 1+ cells + @ BSTR> v i VEC:AT COM-PARAM:NAME !
   loop ;

\ The parameters' ELEMDESCs at `elems`, 32 bytes each, PARAMFLAGs at 24.
: READ-PARAMS ( ^ARENA:arena ^ARENA:arena unknown ^u8 ^VEC:vector<param> -- )
   {: a:^ w:^ ti:unknown elems:^ v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT {: pr:^ :}
      elems i 32 * + {: e:^ :}
      a w ti e READ-DESC pr COM-PARAM:DESC !
      e 24 + LE:U16@ pr COM-PARAM:FLAGS !
   loop ;

\ A FUNCDESC: memid at 0, the parameters' ELEMDESCs at 16, invkind at 28,
\ cParams at 36, oVft at 40, the result at 48.
: COPY-FUNC ( ^ARENA:arena ^ARENA:arena unknown ^u8 ^func -- )
   {: a:^ w:^ ti:unknown fd:^ f:^ :}
   fd LE:S32@ {: id:n :}
   id f COM-FUNC:ID !
   fd 40 + LE:U16@ f COM-FUNC:OFFSET !
   fd 28 + LE:U32@ f COM-FUNC:INVOKE !
   a ARENA:ALLOCATOR fd 36 + LE:U16@ [type] param VEC:NEW-N {: v:^ :}
   v f COM-FUNC:PARAMS !
   a w ti id v FUNC-NAMES f COM-FUNC:NAME !
   a w ti fd 48 + READ-DESC f COM-FUNC:RESULT !
   a w ti fd 16 + LE:U64@ >FOREIGN v READ-PARAMS ;

: READ-FUNC ( ^ARENA:arena ^ARENA:arena unknown n ^func -- )
   {: a:^ w:^ ti:unknown i:n f:^ :}
   w OUT-CELL {: out:^ :}
   w ti GET-FUNC-SLOT 2 METHOD i PASS out FFI:>CELL PASS DONE
   out @ >FOREIGN {: fd:^ :}
   [: a w ti fd f COPY-FUNC ;]
   [: w ti FREE-FUNC-SLOT 1 METHOD fd FFI:>CELL PASS DONE-N drop ;] finally ;

: INTEGER-VT? ( n -- bool )
   {: vt:n :}
   vt 2 =  vt 3 = or  vt 11 = or
   vt 16 < 0= vt 23 > 0= and or ;

\ An integer constant VARIANT's value as VT_I8; another constant's is 0,
\ its type in desc.
: CONSTANT-VALUE ( ^ARENA:arena ^u8 -- n )
   {: w:^ src:^ :}
   src LE:U16@ INTEGER-VT? 0= if 0 exit then
   w VARIANT-BYTES ARENA:ALLOC drop {: dst:^ :}
   FRESH
   dst src FFI:>CELL 0 VT-I8 COERCE-VARIANT CHECKED
   dst 8 + LE:U64@ ;

\ A VARDESC: memid at 0, oInst or the constant VARIANT's address at 16, the
\ ELEMDESC at 24, varkind at 60.
: COPY-VAR ( ^ARENA:arena ^ARENA:arena unknown ^u8 ^var -- )
   {: a:^ w:^ ti:unknown vd:^ v:^ :}
   a w ti vd LE:S32@ INFO-NAME v COM-VAR:NAME !
   a w ti vd 24 + READ-DESC v COM-VAR:DESC !
   vd 60 + LE:U32@ {: kind:n :}
   kind VAR-PERINSTANCE = if vd 16 + LE:U32@ v COM-VAR:OFFSET ! then
   kind VAR-CONST = if
      w vd 16 + LE:U64@ >FOREIGN CONSTANT-VALUE v COM-VAR:VALUE !
   then ;

: READ-VAR ( ^ARENA:arena ^ARENA:arena unknown n ^var -- )
   {: a:^ w:^ ti:unknown i:n v:^ :}
   w OUT-CELL {: out:^ :}
   w ti GET-VAR-SLOT 2 METHOD i PASS out FFI:>CELL PASS DONE
   out @ >FOREIGN {: vd:^ :}
   [: a w ti vd v COPY-VAR ;]
   [: w ti FREE-VAR-SLOT 1 METHOD vd FFI:>CELL PASS DONE-N drop ;] finally ;

\ `w`, released when READ-TYPE returns, holds the calls and the referenced
\ ITypeInfos; the type lives in `a`.
: READ-IN ( ^ARENA:arena unknown ^ARENA:arena -- ^type )
   {: a:^ ti:unknown w:^ :}
   a TYPES-NEW {: t:^ :}
   a w ti MEMBER-NIL INFO-NAME t COM-TYPE:NAME !
   a w ti t READ-ATTR
   a w ti t READ-BASES
   t COM-TYPE:FUNCS @ {: fv:^ :}
   fv VEC:COUNT 0 ?do a w ti i fv i VEC:AT READ-FUNC loop
   t COM-TYPE:VARS @ {: vv:^ :}
   vv VEC:COUNT 0 ?do a w ti i vv i VEC:AT READ-VAR loop
   t ;

: VTABLE-IN ( ^ARENA:arena unknown ^unknown ^ARENA:arena -- bool )
   {: a:^ ti:unknown out:^ w:^ :}
   w ti DUAL? 0= if false exit then
   w ti -1 IMPL-REF {: href:n :}
   a ti REF-INFO-SLOT 2 METHOD href PASS out FFI:>CELL PASS DONE
   true ;

\ A TLIBATTR: the LIBID at 0, the major and minor version at 24 and 26.
: COPY-LIB-ATTR ( ^u8 ^u8 -- n n )
   {: p:^ g:^ :}
   p g 16 BYTE-COPY
   p 24 + LE:U16@ p 26 + LE:U16@ ;

: ID-IN ( unknown ^u8 ^ARENA:arena -- n n )
   {: lib:unknown g:^ w:^ :}
   w OUT-CELL {: out:^ :}
   w lib LIB-ATTR-SLOT 1 METHOD out FFI:>CELL PASS DONE
   out @ >FOREIGN {: p:^ :}
   [: p g COPY-LIB-ATTR ;]
   [: w lib LIB-FREE-SLOT 1 METHOD p FFI:>CELL PASS DONE-N drop ;] finally ;

: NAME-IN ( ^ARENA:arena unknown ^ARENA:arena -- str )
   {: a:^ lib:unknown w:^ :}
   a w lib MEMBER-NIL LIB-NAME ;

public

\ The type library at the path, loaded without registering it.
: LOAD-TYPELIB ( ^ARENA:arena str -- unknown )
   {: a:^ path:str :}
   a OUT-SLOT {: out:^ :}
   a path >BSTR {: b:n :}
   FRESH
   b REGKIND-NONE out BYTE-VIEW LOAD-TYPELIB-EX CHECKED
   out @ ;

\ The registered type library of the LIBID's 16 bytes, at that major and minor
\ version, LCID 0.
: REGISTERED-TYPELIB ( ^ARENA:arena ^u8 n n -- unknown )
   {: a:^ libid:^ major:n minor:n :}
   a OUT-SLOT {: out:^ :}
   FRESH
   libid major minor 0 out BYTE-VIEW LOAD-REG-TYPELIB CHECKED
   out @ ;

\ The library's own name.
: TYPELIB-NAME ( ^ARENA:arena unknown -- str ) [: NAME-IN ;] ARENA:WITH ;

\ The library's LIBID into 16 bytes, then its major and minor version.
: TYPELIB-ID ( unknown ^u8 -- n n ) [: ID-IN ;] ARENA:WITH ;

: TYPE-COUNT ( unknown -- n ) [: COUNT-IN ;] ARENA:WITH ;

\ The library's n-th ITypeInfo.
: TYPE-INFO ( ^ARENA:arena unknown n -- unknown )
   {: a:^ lib:unknown i:n :}
   a OUT-SLOT {: out:^ :}
   a lib i out FETCH-INFO
   out @ ;

\ The ITypeInfo of the type named exactly `name`, and true; 0 and false when
\ the library has none.
: FIND-TYPE ( ^ARENA:arena unknown str -- unknown bool )
   {: a:^ lib:unknown name:str :}
   a OUT-SLOT {: out:^ :}
   lib name [: INDEX-OF ;] ARENA:WITH {: i:n :}
   i 0< if out @ false exit then
   a lib i out FETCH-INFO
   out @ true ;

private

\ The ITypeInfo of the type whose GUID's 16 bytes are at guid.
: GUID-TYPE ( ^ARENA:arena unknown ^u8 -- unknown )
   {: a:^ lib:unknown guid:^ :}
   a OUT-SLOT {: out:^ :}
   a lib LIB-GUID-INFO-SLOT 2 METHOD
   guid FFI:>CELL PASS out FFI:>CELL PASS DONE
   out @ ;

: REGISTERED-OR-HIGHEST ( ^ARENA:arena ^u8 n n -- unknown )
   {: a:^ libid:^ major:n minor:n :}
   a OUT-SLOT {: out:^ :}
   FRESH
   libid major minor 0 out BYTE-VIEW LOAD-REG-TYPELIB
   FAILED? 0= if out @ exit then
   FRESH
   libid $FFFF $FFFF 0 out BYTE-VIEW LOAD-REG-TYPELIB CHECKED
   out @ ;

\ `w`, released when REGISTERED-RECORD-INFO returns, holds the
\ library and the ITypeInfo; the IRecordInfo lives in `a`.
: RECORD-INFO-IN ( ^ARENA:arena ^u8 n n ^u8 ^ARENA:arena -- unknown )
   {: a:^ libid:^ major:n minor:n guid:^ w:^ :}
   w libid major minor REGISTERED-OR-HIGHEST {: lib:unknown :}
   a  w lib guid GUID-TYPE  RECORD-INFO ;

public

\ The IRecordInfo of the record whose GUID's 16 bytes are at
\ the last address, in the type library registered for the
\ LIBID's 16 bytes at the major and minor version or, after
\ any failure, at the highest version registered, as .NET
\ finds one for a record array going in; the second failure
\ is the one thrown.
: REGISTERED-RECORD-INFO ( ^ARENA:arena ^u8 n n ^u8 -- unknown )
   [: RECORD-INFO-IN ;] ARENA:WITH ;

\ A dual dispinterface's vtable interface, and true; 0 and false for any other
\ type.
: VTABLE-TYPE ( ^ARENA:arena unknown -- unknown bool )
   {: a:^ ti:unknown :}
   a OUT-SLOT {: out:^ :}
   a ti out [: VTABLE-IN ;] ARENA:WITH {: found:bool :}
   out @ found ;

: READ-TYPE ( ^ARENA:arena unknown -- ^type )
   {: a:^ ti:unknown :}
   a ti [: READ-IN ;] ARENA:WITH ;

;package
