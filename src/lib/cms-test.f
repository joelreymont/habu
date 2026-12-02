\ cms-test.f - CMS:CONTENT on files openssl signed (test/fixtures/cms/), each
\ case ending in the file CONTENT wrote under a fresh temporary directory.
require src/lib/test/assert.f
require src/lib/cms.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/os-file.f
require src/lib/string.f

package CMS-TEST
private

create BASE PATH-CAP allot
variable BASE-LEN
create PATH-BUF PATH-CAP allot

\ stream.p7s holds the content from byte 56 to byte 5060, in pieces of 4096
\ and 904 bytes (openssl asn1parse), so its first 2600 bytes end in the first.
2600 constant CUT-LEN
\ The end-of-contents closing its constructed eContent starts at byte 5060;
\ $81 put before its second zero makes it a long-form length of 0.
5061 constant LONG-AT
\ The [0] around the eContent starts at byte 48, as A0 80 (indefinite).
48 constant WRAP-AT
1 constant SEEK-CUR                  \ the same number on every host

: BASE$ ( -- str ) BASE BASE-LEN @ >str ;
: PATH$ ( str -- str )
   BASE$ swap PATH-BUF FS:JOIN-PATH PATH-BUF swap >str ;
: OUT$ ( -- str ) s" cms-out.bin" PATH$ ;
: CUT$ ( -- str ) s" cms-cut.p7s" PATH$ ;
: LONG$ ( -- str ) s" cms-long-eoc.p7s" PATH$ ;
: SHORT$ ( -- str ) s" cms-short-wrap.p7s" PATH$ ;

: SETUP ( -- )
   s" habu-cms" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA BASE dir STR:LEN BYTE-COPY dir STR:LEN BASE-LEN !
   BASE$ FS:CLEANUP-TREE+ ;

: FILE ( str -- ^VEC:vector<u8> ) {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   path v FS:READ-FILE+ TTRUE v ;

: SAME-BYTES ( str str -- ) {: got:str want:str :}
   got FILE {: a:^ :} want FILE {: b:^ :}
   a VEC:BYTES b VEC:BYTES T$=
   a VEC:DELETE b VEC:DELETE ;

: IN-FD ( str -- fd ) FS:OPEN-SIZED TTRUE drop ;
: OUT-FD ( -- fd ) OUT$ s" " FS:WRITE-ALL OUT$ FS:OPEN-APPEND-FD >FD ;
: CLOSE ( fd -- ) FD>N OS-FILE:CLOSE ;
\ Where the descriptor's next read begins.
: OFFSET ( fd -- n ) FD>N 0 SEEK-CUR OS-FILE:LSEEK ;

: CONTENT ( str -- n bool ) {: path:str :}
   path IN-FD OUT-FD {: in:fd out:fd :}
   in out CMS:CONTENT
   in CLOSE out CLOSE ;

: REJECTED ( str -- ) {: path:str :}
   path IN-FD OUT-FD {: in:fd out:fd :}
   [: in out CMS:CONTENT drop drop ;] CMS:E-FORMAT TTHROWSQ
   in CLOSE out CLOSE ;

\ n: the eContent's end in the file (openssl asn1parse), where reading stops.
: COPIES ( str n -- ) {: path:str end:n :}
   path IN-FD OUT-FD {: in:fd out:fd :}
   in out CMS:CONTENT TTRUE 5000 T=
   in OFFSET end T=
   in CLOSE out CLOSE
   OUT$ s" test/fixtures/cms/content.bin" SAME-BYTES ;

: STREAMED ( -- )
   s" indefinite lengths and a chunked eContent give the content" T-LABEL
   s" test/fixtures/cms/stream.p7s" 5062 COPIES ;

: DEFINITE ( -- )
   s" definite lengths and one OCTET STRING give the content" T-LABEL
   s" test/fixtures/cms/der.p7s" 5064 COPIES ;

: DETACHED ( -- )
   s" a detached signature answers 0 false and writes nothing" T-LABEL
   s" test/fixtures/cms/detached.p7s" CONTENT TFALSE 0 T=
   OUT$ FILE {: v:^ :} v VEC:COUNT 0 T= v VEC:DELETE ;

: ENVELOPED ( -- )
   s" an EnvelopedData is CMS:E-FORMAT" T-LABEL
   s" test/fixtures/cms/enveloped.p7m" REJECTED ;

: CUT ( -- )
   s" a signed file cut inside its content is CMS:E-FORMAT" T-LABEL
   s" test/fixtures/cms/stream.p7s" FILE {: v:^ :}
   CUT$ v VEC:BYTES STR:DATA CUT-LEN >str FS:WRITE-ALL
   v VEC:DELETE
   CUT$ REJECTED ;

\ Writes stream.p7s to path with its skip bytes from at replaced by with.
: PATCHED ( str n n str -- ) {: path:str at:n skip:n with:str :}
   s" test/fixtures/cms/stream.p7s" FILE {: v:^ :}
   v VEC:BYTES {: all:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: w:^ :}
   all 0 at STR:SLICE w VEC:APPEND
   with w VEC:APPEND
   all at skip + all STR:LEN at - skip - STR:SLICE w VEC:APPEND
   path w VEC:BYTES FS:WRITE-ALL
   v VEC:DELETE w VEC:DELETE ;

: LONG-EOC ( -- )
   s" an end-of-contents with a long-form length is CMS:E-FORMAT" T-LABEL
   LONG$ LONG-AT 0 s\" \x81" PATCHED
   LONG$ REJECTED ;

\ A0 82 13 93 makes the [0] definite and one byte shorter than its 5012.
: PAST-END ( -- )
   s" an element running past its definite container is CMS:E-FORMAT" T-LABEL
   SHORT$ WRAP-AT 2 s\" \xA0\x82\x13\x93" PATCHED
   SHORT$ REJECTED ;

public
: RUN ( -- )
   T-RESET SETUP
   STREAMED DEFINITE DETACHED ENVELOPED CUT LONG-EOC PAST-END
   FS:CLEANUP-RUN T-REPORT ;
;package

CMS-TEST:RUN
