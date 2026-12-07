\ A two-member public ZIP consumer for source and native builds.
require src/lib/string.f
require src/lib/zip.f
require src/lib/test/assert.f
require src/lib/zip-types.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package ZIP-REMOVE-CONSUMER

512 constant RAW-CAP
create RAW RAW-CAP allot
create ROOT PATH-CAP allot
variable ROOT-LEN
create PATH PATH-CAP allot
create BACKUP PATH-CAP allot
variable FILL-CALLS

: STORED$ ( -- str )
   S\" PK\x03\x04\x14\x00\x00\x00\x00\x00\x00\x00!P\xE2/\x8Ay\x90\x00\x00\x00\x90\x00\x00\x00\x08\x00\x00\x00keep.txtkept member bytes kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes PK\x03\x04\x14\x00\x00\x00\x00\x00\x00\x00!PY\xEF\xACI\x22\x00\x00\x00\x22\x00\x00\x00\x0B\x00\x00\x00preview.binZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6PK\x01\x02\x14\x03\x14\x00\x00\x00\x00\x00\x00\x00!P\xE2/\x8Ay\x90\x00\x00\x00\x90\x00\x00\x00\x08\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x80\x01\x00\x00\x00\x00keep.txtPK\x01\x02\x14\x03\x14\x00\x00\x00\x00\x00\x00\x00!PY\xEF\xACI\x22\x00\x00\x00\x22\x00\x00\x00\x0B\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x80\x01\xB6\x00\x00\x00preview.binPK\x05\x06\x00\x00\x00\x00\x02\x00\x02\x00o\x00\x00\x00\x01\x01\x00\x00\x00\x00" ;

: DEFLATED$ ( -- str )
   S\" PK\x03\x04\x14\x00\x00\x00\x08\x00\x00\x00!P\xE2/\x8Ay\x17\x00\x00\x00\x90\x00\x00\x00\x08\x00\x00\x00keep.txt\xCBN-(Q\xC8M\xCDMJ-RH\xAA,I-V\xC8\x1EP\x11\x00PK\x03\x04\x14\x00\x00\x00\x00\x00\x00\x00!PY\xEF\xACI\x22\x00\x00\x00\x22\x00\x00\x00\x0B\x00\x00\x00preview.binZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6PK\x01\x02\x14\x03\x14\x00\x00\x00\x08\x00\x00\x00!P\xE2/\x8Ay\x17\x00\x00\x00\x90\x00\x00\x00\x08\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x80\x01\x00\x00\x00\x00keep.txtPK\x01\x02\x14\x03\x14\x00\x00\x00\x00\x00\x00\x00!PY\xEF\xACI\x22\x00\x00\x00\x22\x00\x00\x00\x0B\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x80\x01=\x00\x00\x00preview.binPK\x05\x06\x00\x00\x00\x00\x02\x00\x02\x00o\x00\x00\x00\x88\x00\x00\x00\x00\x00" ;

\ Original first local record lengths, including their compressed payloads.
: STORED-LOCAL$ ( -- str ) STORED$ STR:DATA $B6 >str ;
: DEFLATED-LOCAL$ ( -- str ) DEFLATED$ STR:DATA $3D >str ;

: ROOT$ ( -- str ) ROOT ROOT-LEN @ >str ;
: FILE$ ( str -- str ) ROOT$ swap PATH FS:JOIN-PATH PATH swap >str ;
: ARCHIVE$ ( -- str ) s" cleaned.zip" FILE$ ;
: SAVED$ ( -- str )
   ROOT$ s" saved.zip" BACKUP FS:JOIN-PATH BACKUP swap >str ;
: KEPT$ ( -- str )
   s" kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes kept member bytes " ;

: SETUP ( -- )
   s" habu-zip-remove" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA ROOT dir STR:LEN BYTE-COPY dir STR:LEN ROOT-LEN !
   ROOT$ FS:CLEANUP-TREE+ ;

: POST-REMOVE-REPLACE ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup s" resurrect" ZIP:REPLACE ;
: COUNT-FILL ( n SPAN:span<u8> -- ) 2drop 1 FILL-CALLS +! ;
: POST-REMOVE-FILL ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup 4 0 [: COUNT-FILL ;] ZIP:REPLACE-WITH ;
: TRY-REMOVE ( ZIP:archive ZIP:entry -- ZIP:archive ZIP:entry )
   2dup ZIP:REMOVE ;
: TRY-COMMIT ( ZIP:archive -- ZIP:archive ) dup ZIP:COMMIT ;
: NO-TEMP ( str -- ) FS:BASENAME s" .tmp-" STR:STARTS-WITH? TFALSE ;

: CHECK-ARTIFACT ( str -- ) {: local:str :}
   ARCHIVE$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW local STR:LEN >str local T$=
   RAW size >str s" ZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6" STR:CONTAINS? TFALSE
   RAW size >str s" preview.bin" STR:CONTAINS? TFALSE
   ARCHIVE$ ZIP:OPEN {: archive:ZIP:archive :}
   archive ZIP:COUNT 1 T=
   archive 0 ZIP:ENTRY {: entry:ZIP:entry :}
   archive entry ZIP:NAME$ s" keep.txt" T$=
   archive entry ZIP:READ KEPT$ T$=
   archive ZIP:CLOSE ;

: REMOVE-ONE ( str str -- )
   {: fixture:str local:str :}
   ARCHIVE$ fixture FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive ZIP:COUNT 2 T=
   archive 1 ZIP:ENTRY {: preview:ZIP:entry :}
   archive preview ZIP:REMOVE
   archive preview ZIP:REMOVE
   archive ZIP:COUNT 2 T=
   archive preview ZIP:NAME$ s" preview.bin" T$=
   archive preview ZIP:READ s" ZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6" T$=
   archive preview ZIP:OPEN-ENTRY ZIP:CLOSE-ENTRY
   archive preview [: POST-REMOVE-REPLACE ;] catch ZIP:E-ENTRY T= 2drop
   0 FILL-CALLS !
   archive preview [: POST-REMOVE-FILL ;] catch ZIP:E-ENTRY T= 2drop
   FILL-CALLS @ 0 T=
   archive ZIP:COMMIT
   archive preview [: TRY-REMOVE ;] catch ZIP:E-HANDLE T= 2drop
   local CHECK-ARTIFACT ;

: READONLY-AND-DISCARD ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:OPEN {: archive:ZIP:archive :}
   archive 1 ZIP:ENTRY {: preview:ZIP:entry :}
   archive preview [: TRY-REMOVE ;] catch ZIP:E-READONLY T= 2drop
   ARCHIVE$ ZIP:OPEN {: other:ZIP:archive :}
   other preview [: TRY-REMOVE ;] catch ZIP:E-ENTRY T= 2drop
   other ZIP:CLOSE archive ZIP:CLOSE
   ARCHIVE$ ZIP:EDIT {: edit:ZIP:archive :}
   edit edit 1 ZIP:ENTRY ZIP:REMOVE edit ZIP:CLOSE
   ARCHIVE$ ZIP:OPEN {: result:ZIP:archive :}
   result ZIP:COUNT 2 T= result ZIP:CLOSE ;

: REPLACE-THEN-REMOVE ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive 1 ZIP:ENTRY {: preview:ZIP:entry :}
   archive preview s" staged preview" ZIP:REPLACE
   archive preview ZIP:REMOVE
   archive preview ZIP:READ s" staged preview" T$=
   archive ZIP:COMMIT
   STORED-LOCAL$ CHECK-ARTIFACT ;

: FAILED-INSTALL ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive 1 ZIP:ENTRY {: preview:ZIP:entry :}
   archive preview ZIP:REMOVE
   ARCHIVE$ SAVED$ FS:RENAME-FILE
   ARCHIVE$ FS:MAKE-DIR
   archive [: TRY-COMMIT ;] catch ZIP:E-COMMIT T= drop
   ROOT$ [: NO-TEMP ;] FS:WALK-FILES
   archive ZIP:COUNT 2 T=
   archive preview ZIP:READ s" ZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6" T$=
   ARCHIVE$ FS:REMOVE-DIR
   SAVED$ ARCHIVE$ FS:RENAME-FILE
   archive ZIP:COMMIT
   STORED-LOCAL$ CHECK-ARTIFACT ;

: REMOVE-ALL ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive archive 0 ZIP:ENTRY ZIP:REMOVE
   archive archive 1 ZIP:ENTRY ZIP:REMOVE
   archive ZIP:COMMIT
   ARCHIVE$ ZIP:OPEN {: result:ZIP:archive :}
   result ZIP:COUNT 0 T= result ZIP:CLOSE
   ARCHIVE$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str s" ZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6" STR:CONTAINS? TFALSE
   RAW size >str s" kept member bytes" STR:CONTAINS? TFALSE ;

: PREVIEW$ ( -- str ) s" ZIP-REMOVED-PREVIEW-PAYLOAD-9C52E6" ;
: ADDED$ ( -- str ) s" ZIP-ADDED-MEMBER-BYTES-41D7" ;
: ACCENT$ ( -- str ) S\" n\xC3\xA9.txt" ;
: EMPTY$ ( -- str ) RAW 0 >str ;

\ The records COMMIT makes for ACCENT$ holding ADDED$ after DEFLATED$'s members.
: ADDED-LOCAL$ ( -- str )
   S\" PK\x03\x04\x14\x00\x00\x08\x00\x00\x00\x00!\x00\x94\x1D_\xA4\x1B\x00\x00\x00\x1B\x00\x00\x00\x07\x00\x00\x00n\xC3\xA9.txtZIP-ADDED-MEMBER-BYTES-41D7" ;
: ADDED-CENTRAL$ ( -- str )
   S\" PK\x01\x02\x14\x03\x14\x00\x00\x08\x00\x00\x00\x00!\x00\x94\x1D_\xA4\x1B\x00\x00\x00\x1B\x00\x00\x00\x07\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\xA4\x81\x88\x00\x00\x00n\xC3\xA9.txt" ;

\ DEFLATED$'s two local records end at $88, where its $6F bytes of central
\ records start.
: DEFLATED-LOCALS$ ( -- str ) DEFLATED$ STR:DATA $88 >str ;
: DEFLATED-CENTRALS$ ( -- str ) DEFLATED$ STR:DATA $88 + $6F >str ;

: RAW-AT ( n str -- ) {: off:n want:str :}
   RAW off + want STR:LEN >str want T$= ;

: MEMBER= ( ZIP:archive n str str -- )
   {: archive:ZIP:archive idx:n name:str data:str :}
   archive idx ZIP:ENTRY {: entry:ZIP:entry :}
   archive entry ZIP:NAME$ name T$=
   archive entry ZIP:READ data T$= ;

: ADD-DEFLATED ( -- )
   ARCHIVE$ DEFLATED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive ACCENT$ ADDED$ ZIP:ADD
   archive ZIP:COUNT 2 T=
   archive ZIP:COMMIT
   ARCHIVE$ RAW RAW-CAP FS:READ-ALL drop
   0 DEFLATED-LOCALS$ RAW-AT
   $88 ADDED-LOCAL$ RAW-AT
   $88 ADDED-LOCAL$ STR:LEN + {: directory:n :}
   directory DEFLATED-CENTRALS$ RAW-AT
   directory $6F + ADDED-CENTRAL$ RAW-AT
   ARCHIVE$ ZIP:OPEN {: result:ZIP:archive :}
   result ZIP:COUNT 3 T=
   result 0 s" keep.txt" KEPT$ MEMBER=
   result 1 s" preview.bin" PREVIEW$ MEMBER=
   result 2 ACCENT$ ADDED$ MEMBER=
   result ZIP:CLOSE ;

: ADD-TWO ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive s" z-first.txt" ADDED$ ZIP:ADD
   archive s" a-empty.bin" EMPTY$ ZIP:ADD
   archive ZIP:COMMIT
   ARCHIVE$ ZIP:OPEN {: result:ZIP:archive :}
   result ZIP:COUNT 4 T=
   result 0 s" keep.txt" KEPT$ MEMBER=
   result 2 s" z-first.txt" ADDED$ MEMBER=
   result 3 s" a-empty.bin" EMPTY$ MEMBER=
   result ZIP:CLOSE ;

: ADD-REFUSED ( ZIP:archive str -- ) {: archive:ZIP:archive name:str :}
   [: archive name ADDED$ ZIP:ADD ;] ZIP:E-ENTRY TTHROWSQ ;

: ADD-CHANGED ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:EDIT {: archive:ZIP:archive :}
   archive archive 0 ZIP:ENTRY s" replaced keep" ZIP:REPLACE
   archive s" keep.txt" ADD-REFUSED
   archive s" preview.bin" ADD-REFUSED
   archive archive 1 ZIP:ENTRY ZIP:REMOVE
   archive s" preview.bin" s" new preview" ZIP:ADD
   archive s" preview.bin" ADD-REFUSED
   archive EMPTY$ ADD-REFUSED
   archive S\" \xFF.txt" ADD-REFUSED
   archive s" /extra.bin" ADD-REFUSED
   archive s" extra.bin" ADDED$ ZIP:ADD
   archive ZIP:COMMIT
   ARCHIVE$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str PREVIEW$ STR:CONTAINS? TFALSE
   ARCHIVE$ ZIP:OPEN {: result:ZIP:archive :}
   result ZIP:COUNT 3 T=
   result 0 s" keep.txt" s" replaced keep" MEMBER=
   result 1 s" preview.bin" s" new preview" MEMBER=
   result 2 s" extra.bin" ADDED$ MEMBER=
   result ZIP:CLOSE ;

: ADD-READONLY-AND-DISCARD ( -- )
   ARCHIVE$ STORED$ FS:WRITE-ALL
   ARCHIVE$ ZIP:OPEN {: archive:ZIP:archive :}
   [: archive s" extra.bin" ADDED$ ZIP:ADD ;] ZIP:E-READONLY TTHROWSQ
   archive ZIP:CLOSE
   ARCHIVE$ ZIP:EDIT {: edit:ZIP:archive :}
   edit s" extra.bin" ADDED$ ZIP:ADD edit ZIP:CLOSE
   ARCHIVE$ RAW RAW-CAP FS:READ-ALL {: size:n :}
   RAW size >str STORED$ T$= ;


public
: RUN ( -- )
   T-RESET FS:CLEANUP-RESET SETUP
   s" native STORE omits removed member bytes" T-LABEL
   STORED$ STORED-LOCAL$ REMOVE-ONE
   s" compressed archive omits removed member bytes" T-LABEL
   DEFLATED$ DEFLATED-LOCAL$ REMOVE-ONE
   s" readonly and discarded removal preserve source" T-LABEL
   READONLY-AND-DISCARD
   s" removal wins over an earlier replacement" T-LABEL
   REPLACE-THEN-REMOVE
   s" failed install retains removal for retry" T-LABEL
   FAILED-INSTALL
   s" removing every member builds a valid empty archive" T-LABEL
   REMOVE-ALL
   s" added member follows untouched deflated records" T-LABEL
   ADD-DEFLATED
   s" members commit in the order added, an empty one too" T-LABEL
   ADD-TWO
   s" addition beside a replacement and a removal" T-LABEL
   ADD-CHANGED
   s" readonly and discarded addition preserve source" T-LABEL
   ADD-READONLY-AND-DISCARD
   FS:CLEANUP-RUN T-REPORT ;
;package

: MAIN ( -- ) ZIP-REMOVE-CONSUMER:RUN ;
