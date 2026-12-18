\ COM bindings written by tools/com-bind.f; do not edit.
\ Library: Scripting {420B2830-E718-11CF-893D-00A0C9054228} 1.0
\ Manifest: test/fixtures/com-bind-scripting.members
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-variant.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/float32.f
require src/lib/ieee754.f
require src/lib/le.f

package SCRIPTING
private

: BSTR@ ( ^ARENA:arena ^n -- str ) @ COM:BSTR> ;
: I4@ ( ^n -- n ) BYTE-VIEW LE:S32@ ;
: BOOL@ ( ^n -- bool ) @ $FFFF and 0<> ;
: UNKNOWN@ ( ^COM:unknown -- COM:unknown ) @ ;

\ A zeroed cell an out-parameter's value is written into; an [in, out]
\ number is stored in it first and read back from it after the call.
: OUT-CELL ( ^ARENA:arena -- ^n )
   1 cells ARENA:ALLOC drop CELL-VIEW 0 over ! ;

public

NEWTYPE drive-collection
GUID: DRIVE-COLLECTION-IID {C7C3F5A1-88A3-11D0-ABCB-00A0C90FFFC0}

NEWTYPE file-collection
GUID: FILE-COLLECTION-IID {C7C3F5A5-88A3-11D0-ABCB-00A0C90FFFC0}

NEWTYPE file-system3
GUID: FILE-SYSTEM3-IID {2A0B9D10-4B87-11D3-A97A-00104B365C9F}

NEWTYPE folder
GUID: FOLDER-IID {C7C3F5A2-88A3-11D0-ABCB-00A0C90FFFC0}

private

CAST: UNKNOWN>DRIVE-COLLECTION ( COM:unknown -- drive-collection )
CAST: DRIVE-COLLECTION>UNKNOWN ( drive-collection -- COM:unknown )
CAST: UNKNOWN>FILE-COLLECTION ( COM:unknown -- file-collection )
CAST: FILE-COLLECTION>UNKNOWN ( file-collection -- COM:unknown )
CAST: UNKNOWN>FILE-SYSTEM3 ( COM:unknown -- file-system3 )
CAST: FILE-SYSTEM3>UNKNOWN ( file-system3 -- COM:unknown )
CAST: UNKNOWN>FOLDER ( COM:unknown -- folder )
CAST: FOLDER>UNKNOWN ( folder -- COM:unknown )

public

: >DRIVE-COLLECTION ( ^ARENA:arena COM:unknown -- drive-collection )
   DRIVE-COLLECTION-IID COM:QUERY UNKNOWN>DRIVE-COLLECTION ;

: >FILE-COLLECTION ( ^ARENA:arena COM:unknown -- file-collection )
   FILE-COLLECTION-IID COM:QUERY UNKNOWN>FILE-COLLECTION ;

: >FILE-SYSTEM3 ( ^ARENA:arena COM:unknown -- file-system3 )
   FILE-SYSTEM3-IID COM:QUERY UNKNOWN>FILE-SYSTEM3 ;

: >FOLDER ( ^ARENA:arena COM:unknown -- folder )
   FOLDER-IID COM:QUERY UNKNOWN>FOLDER ;

\ IDriveCollection.Count, get
: DRIVE-COLLECTION-GET-COUNT ( ^ARENA:arena drive-collection -- n )
   {: a:^ obj:drive-collection :}
   a OUT-CELL {: p1:^ :}
   a obj DRIVE-COLLECTION>UNKNOWN 72 1 COM:METHOD
   p1 FFI:>CELL COM:PASS
   COM:DONE
   p1 I4@ ;

\ IFileCollection.Count, get
: FILE-COLLECTION-GET-COUNT ( ^ARENA:arena file-collection -- n )
   {: a:^ obj:file-collection :}
   a OUT-CELL {: p1:^ :}
   a obj FILE-COLLECTION>UNKNOWN 72 1 COM:METHOD
   p1 FFI:>CELL COM:PASS
   COM:DONE
   p1 I4@ ;

\ IFileSystem3.BuildPath
: FILE-SYSTEM3-BUILD-PATH ( ^ARENA:arena file-system3 str str -- str )
   {: a:^ obj:file-system3 p1:str p2:str :}
   a OUT-CELL {: p3:^ :}
   a obj FILE-SYSTEM3>UNKNOWN 64 3 COM:METHOD
   a p1 COM:>BSTR COM:PASS
   a p2 COM:>BSTR COM:PASS
   p3 FFI:>CELL COM:PASS
   COM:DONE
   a p3 BSTR@ ;

\ IFileSystem3.Drives, get
: FILE-SYSTEM3-GET-DRIVES ( ^ARENA:arena file-system3 -- drive-collection )
   {: a:^ obj:file-system3 :}
   a COM:OUT-SLOT {: p1:^ :}
   a obj FILE-SYSTEM3>UNKNOWN 56 1 COM:METHOD
   p1 FFI:>CELL COM:PASS
   COM:DONE
   p1 UNKNOWN@ UNKNOWN>DRIVE-COLLECTION ;

\ IFileSystem3.FolderExists
: FILE-SYSTEM3-FOLDER-EXISTS ( ^ARENA:arena file-system3 str -- bool )
   {: a:^ obj:file-system3 p1:str :}
   a OUT-CELL {: p2:^ :}
   a obj FILE-SYSTEM3>UNKNOWN 144 2 COM:METHOD
   a p1 COM:>BSTR COM:PASS
   p2 FFI:>CELL COM:PASS
   COM:DONE
   p2 BOOL@ ;

\ IFileSystem3.GetFolder
: FILE-SYSTEM3-GET-FOLDER ( ^ARENA:arena file-system3 str -- folder )
   {: a:^ obj:file-system3 p1:str :}
   a COM:OUT-SLOT {: p2:^ :}
   a obj FILE-SYSTEM3>UNKNOWN 168 2 COM:METHOD
   a p1 COM:>BSTR COM:PASS
   p2 FFI:>CELL COM:PASS
   COM:DONE
   p2 UNKNOWN@ UNKNOWN>FOLDER ;

\ IFileSystem3.GetTempName
: FILE-SYSTEM3-GET-TEMP-NAME ( ^ARENA:arena file-system3 -- str )
   {: a:^ obj:file-system3 :}
   a OUT-CELL {: p1:^ :}
   a obj FILE-SYSTEM3>UNKNOWN 120 1 COM:METHOD
   p1 FFI:>CELL COM:PASS
   COM:DONE
   a p1 BSTR@ ;

\ IFolder.Files, get
: FOLDER-GET-FILES ( ^ARENA:arena folder -- file-collection )
   {: a:^ obj:folder :}
   a COM:OUT-SLOT {: p1:^ :}
   a obj FOLDER>UNKNOWN 208 1 COM:METHOD
   p1 FFI:>CELL COM:PASS
   COM:DONE
   p1 UNKNOWN@ UNKNOWN>FILE-COLLECTION ;

\ IFolder.Name, get
: FOLDER-GET-NAME ( ^ARENA:arena folder -- str )
   {: a:^ obj:folder :}
   a OUT-CELL {: p1:^ :}
   a obj FOLDER>UNKNOWN 64 1 COM:METHOD
   p1 FFI:>CELL COM:PASS
   COM:DONE
   a p1 BSTR@ ;

\ IFolder.Name, put
: FOLDER-SET-NAME ( ^ARENA:arena folder str -- )
   {: a:^ obj:folder p1:str :}
   a obj FOLDER>UNKNOWN 72 1 COM:METHOD
   a p1 COM:>BSTR COM:PASS
   COM:DONE ;

;package
