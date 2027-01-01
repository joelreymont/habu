\ file-objects-min.f: product-level incremental linker contract. One generated
\ program, a cold/warm edit and independent output oracle, an unchanged object
\ witness, and two damaged saved files. Candidate, not a replacement for all
\ legacy file-objects coverage until the unique fault matrix is checked.
require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-identity.f
require src/lib/process-command.f
require src/lib/process.f
require src/lib/engine-candidate.f
require src/lib/test/assert.f
require src/lib/time.f
require src/lib/arena.f
require src/lib/codesign.f
package FILE-OBJECTS-MIN
PATH-CAP BUFFER: ROOT variable ROOT-U
PATH-CAP BUFFER: PATH
PATH-CAP BUFFER: B-OBJ variable B-U
PATH-CAP BUFFER: C-OBJ variable C-U
PATH-CAP BUFFER: T-OBJ variable T-U
variable T-ID-DEV variable T-ID-INO variable T-CHANGE variable T-NS
variable BS variable CS
variable C-ID-DEV variable C-ID-INO variable C-CHANGE variable C-NS
variable B-ID-DEV variable B-ID-INO variable B-CHANGE variable B-NS
variable BROKEN variable ADDED variable REVERSED
variable PROG-INO variable PROG-CS variable PROG-NS
64 constant CASES
: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: AT$ ( str -- str ) ROOT$ swap PATH FS:JOIN-PATH PATH swap >str ;
: B$ ( -- str ) B-OBJ B-U @ >str ;
: C$ ( -- str ) C-OBJ C-U @ >str ;
: T$ ( -- str ) T-OBJ T-U @ >str ;
: NL ( -- ) 10 SB-APPEND-C ;
: NUM ( n -- ) FMT:SB-INT ;
: NAME ( str n -- ) {: p:str i:n :} p SB-APPEND i NUM ;
: OLD ( n -- n ) 3 * 7 + ;
: NEW ( n -- n ) 5 * 13 + ;
: FIXED ( n -- n ) 7 * 19 + ;
: VALUE ( n bool -- n ) if NEW else OLD then ;
: WRITE$ ( str -- ) AT$ SB$ FS:WRITE-ALL ;
: REQ ( str -- ) s" require " SB-APPEND AT$ SB-APPEND NL ;
: AX ( bool -- ) {: edit:bool :}
   SB-RESET s\" package MIN-A\n" SB-APPEND
   CASES 0 do s" : " SB-APPEND s" H" i NAME s"  ( -- n ) " SB-APPEND i edit VALUE NUM s\"  ;\n" SB-APPEND loop
   s\" public\n" SB-APPEND
   CASES 0 do
      i 0<> BROKEN @ 0= or if
         s" : " SB-APPEND s" V" i NAME s"  ( -- n ) " SB-APPEND s" H" i NAME s\"  ;\n" SB-APPEND
      then
      s" : " SB-APPEND s" U" i NAME s"  ( -- n ) " SB-APPEND i FIXED NUM s\"  ;\n" SB-APPEND
   loop ADDED @ if s\" : EXTRA ( -- n ) 32 ;\n" SB-APPEND
      CASES 0 do i 3 mod 0= if s" : " SB-APPEND s" P" i NAME s\"  ( -- n ) 1 ;\n" SB-APPEND then loop
   then
   s\" ;package\nVALUE-RECORD min-value x n " SB-APPEND
   edit if s" y n " SB-APPEND then s\" END-VALUE-RECORD\n" SB-APPEND s" a.f" WRITE$ ;
: BX ( -- )
   SB-RESET s" a.f" REQ s\" package MIN-B public\n" SB-APPEND
   CASES 0 do
      s" MIN-A:" SB-APPEND s" V" i NAME s"  constant " SB-APPEND s" K" i NAME NL
      s" : " SB-APPEND s" R" i NAME s"  ( -- n ) MIN-A:" SB-APPEND s" V" i NAME 32 SB-APPEND-C
      s" K" i NAME s\"  + ;\n" SB-APPEND
   loop s\" ;package\n" SB-APPEND s" b.f" WRITE$ ;
: CX ( -- )
   SB-RESET s" a.f" REQ s\" package MIN-C\n" SB-APPEND
   CASES 0 do s" : " SB-APPEND s" H" i NAME s"  ( -- n ) " SB-APPEND i FIXED NUM s\"  ;\n" SB-APPEND loop
   s\" public\n" SB-APPEND
   CASES 0 do
      s" MIN-A:" SB-APPEND s" U" i NAME s"  constant " SB-APPEND s" K" i NAME NL
      s" : " SB-APPEND s" R" i NAME s"  ( -- n ) " SB-APPEND s" H" i NAME 32 SB-APPEND-C
      s" K" i NAME s\"  + ;\n" SB-APPEND
   loop s\" ;package\n" SB-APPEND s" c.f" WRITE$ ;
\ Probe generated names as data, not source tokens. Their answers change only
\ when the previously missing exports appear, then disappear.
: DX ( -- )
   SB-RESET s" a.f" REQ s\" package MIN-D\n" SB-APPEND
   s\" : PRESENT ( str -- n ) scope-find drop drop drop MATCH nullable none OF 0 ENDOF some OF drop 1 ENDOF ;MATCH ;\npublic\n" SB-APPEND
   CASES 0 do
      s\" s\" " SB-APPEND
      i 2 mod 0= if s" MIN-A:P" else s" min-a:p" then i NAME
      s\" \" PRESENT constant " SB-APPEND s" Q" i NAME NL
   loop s\" ;package\n" SB-APPEND s" d.f" WRITE$ ;
: TYPE-USE ( -- )
   SB-RESET s" a.f" REQ
   s\" : DEF-T ( -- ) s\" : MIN-T-ID ( min-value -- min-value ) ;\" evaluate-closed ;\nDEF-T\n" SB-APPEND
   s" type-use.f" WRITE$ ;
: PX ( bool -- ) {: edit:bool :}
   SB-RESET s\" package MIN-P\ncreate PAD " SB-APPEND edit if 128 else 32 then NUM s\"  allot\n" SB-APPEND
   edit if s\" : EXTRA ( -- n ) 17 ;\n" SB-APPEND then
   s\" ;package\n" SB-APPEND s" p.f" WRITE$ ;
: STATES ( -- )
   SB-RESET s\" package MIN-STATE public variable V ;package\n" SB-APPEND s" state.f" WRITE$
   SB-RESET s" state.f" REQ s\" 11 MIN-STATE:V !\n" SB-APPEND s" s1.f" WRITE$
   SB-RESET s" state.f" REQ s\" 29 MIN-STATE:V !\n" SB-APPEND s" s2.f" WRITE$
   SB-RESET s" state.f" REQ s\" package MIN-READ public MIN-STATE:V @ constant V ;package\n" SB-APPEND s" read.f" WRITE$ ;
\ Three distinct invalidation paths: a directly installed quotation, a
\ quotation returned by another file then stored by a third, and a persisted
\ pointer table's address/data changes. Keep independent consumers so one
\ changed field cannot accidentally exercise another field's guard.
: QUOTES ( bool -- ) {: edit:bool :}
   SB-RESET s\" package MIN-OWN public defer HOOK ( -- n )\n: INSTALL ( -- ) [: " SB-APPEND
   edit if 47 else 41 then NUM s\"  ;] is HOOK ; INSTALL ;package\n" SB-APPEND s" own.f" WRITE$
   SB-RESET s" own.f" REQ s\" package MIN-OWN-R public MIN-OWN:HOOK constant Q ;package\n" SB-APPEND s" own-r.f" WRITE$
   SB-RESET s\" package MIN-THROUGH public defer HOOK ( -- n ) ;package\n" SB-APPEND s" through.f" WRITE$
   SB-RESET s\" package MIN-MAKE public : MAKE ( -- [ -- n ] ) [: " SB-APPEND
   edit if 73 else 61 then NUM s\"  ;] ; ;package\n" SB-APPEND s" make.f" WRITE$
   SB-RESET s" through.f" REQ s" make.f" REQ s\" package MIN-INSTALL : STORE ( -- ) MIN-MAKE:MAKE is MIN-THROUGH:HOOK ; STORE ;package\n" SB-APPEND s" install.f" WRITE$
   SB-RESET s" through.f" REQ s" install.f" REQ s\" package MIN-THROUGH-R public MIN-THROUGH:HOOK constant Q ;package\n" SB-APPEND s" through-r.f" WRITE$ ;
: ALIAS-TRANSITIVE ( -- )
   SB-RESET s" a.f" REQ s\" package MIN-ALIAS public EXPORT MIN-A:V0 ;package\n" SB-APPEND s" alias.f" WRITE$
   SB-RESET s" alias.f" REQ s\" package MIN-ALIAS-R public MIN-ALIAS:V0 constant Q ;package\n" SB-APPEND s" alias-r.f" WRITE$
   SB-RESET s" b.f" REQ s\" package MIN-TRANSITIVE public MIN-B:R0 constant Q ;package\n" SB-APPEND s" transitive.f" WRITE$
   SB-RESET s" a.f" REQ s\" package MIN-WRAP public : W ( -- n ) MIN-A:V1 ; ;package\n" SB-APPEND s" wrap.f" WRITE$
   SB-RESET s" wrap.f" REQ s\" package MIN-WRAP-R public MIN-WRAP:W constant Q ;package\n" SB-APPEND s" wrap-r.f" WRITE$ ;
: PTR-STORES ( bool -- ) {: edit:bool :}
   SB-RESET s\" require src/core/pointer-storage.f\npackage MIN-PTR-H public PERSISTED-PTR-U8-TABLE-VARIABLE TABLE ;package\n" SB-APPEND s" ptr-h.f" WRITE$
   SB-RESET s\" require src/core/pointer-storage.f\n" SB-APPEND s" ptr-h.f" REQ
   s\" package MIN-PTR-S public : A ( -- str ) s\" alpha\" ; : B ( -- str ) s\" beta\" ; 1 PERSISTED-PTR-U8-TABLE T ;package\nMIN-PTR-S:" SB-APPEND
   edit if s" B" else s" A" then SB-APPEND s\"  str> drop MIN-PTR-S:T 0 ptr-field !\nMIN-PTR-S:T MIN-PTR-H:TABLE !\n" SB-APPEND s" ptr-s.f" WRITE$
   SB-RESET s" ptr-h.f" REQ s" ptr-s.f" REQ s\" package MIN-PTR-R public MIN-PTR-H:TABLE @ 0 ptr-field @ c@ constant Q ;package\n" SB-APPEND s" ptr-r.f" WRITE$
   SB-RESET s\" require src/core/pointer-storage.f\npackage MIN-TEXT-H public PERSISTED-PTR-U8-TABLE-VARIABLE TABLE ;package\n" SB-APPEND s" text-h.f" WRITE$
   SB-RESET s\" require src/core/pointer-storage.f\n" SB-APPEND s" text-h.f" REQ s\" package MIN-TEXT-S public : A ( -- str ) s\" " SB-APPEND
   edit if s" olpha" else s" alpha" then SB-APPEND
   s\" \" ; 1 PERSISTED-PTR-U8-TABLE T ;package\nMIN-TEXT-S:A str> drop MIN-TEXT-S:T 0 ptr-field !\nMIN-TEXT-S:T MIN-TEXT-H:TABLE !\n" SB-APPEND s" text-s.f" WRITE$
   SB-RESET s" text-h.f" REQ s" text-s.f" REQ s\" package MIN-TEXT-R public MIN-TEXT-H:TABLE @ 0 ptr-field @ c@ constant Q ;package\n" SB-APPEND s" text-r.f" WRITE$
   SB-RESET s\" package MIN-NUM-H public variable N ;package\n" SB-APPEND s" num-h.f" WRITE$
   SB-RESET s" num-h.f" REQ edit if 17 else 11 then NUM s\"  MIN-NUM-H:N !\n" SB-APPEND s" num-s.f" WRITE$
   SB-RESET s" num-h.f" REQ s" num-s.f" REQ s\" package MIN-NUM-R public MIN-NUM-H:N @ constant Q ;package\n" SB-APPEND s" num-r.f" WRITE$ ;
: GAIN ( bool -- ) {: added:bool :}
   SB-RESET s\" package MIN-GAIN-H public variable SLOT variable SEEN ;package\n" SB-APPEND s" gain-h.f" WRITE$
   SB-RESET s" gain-h.f" REQ s\" 7 MIN-GAIN-H:SEEN !\n" SB-APPEND
   added if s\" 9 MIN-GAIN-H:SLOT !\n" SB-APPEND then s" gain-s.f" WRITE$
   SB-RESET s" gain-h.f" REQ s" gain-s.f" REQ s\" package MIN-GAIN-R public MIN-GAIN-H:SLOT @ constant Q MIN-GAIN-H:SEEN @ constant S ;package\n" SB-APPEND s" gain-r.f" WRITE$ ;
: ENTRY-FIXTURES ( -- )
   SB-RESET s" a.f" REQ s\" : MAIN ( -- ) MIN-A:V0 . ;\n" SB-APPEND s" intermediate.f" WRITE$
   SB-RESET s\" require src/lib/process.f\nrequire src/lib/task.f\npackage MIN-PATH PROCESS:OWN-PATH drop TASK:SELF TASK:WAKE public : SHOW ( -- ) PROCESS:OWN-PATH type cr TASK:SELF TASK:WAKE ; ;package\n" SB-APPEND s" own-path.f" WRITE$ ;
: MX ( bool -- ) {: edit:bool :}
   SB-RESET s" p.f" REQ s" b.f" REQ s" c.f" REQ s" d.f" REQ s" type-use.f" REQ
   edit REVERSED @ 0= and if s" s2.f" REQ s" s1.f" REQ else s" s1.f" REQ s" s2.f" REQ then
   s" read.f" REQ s" own-r.f" REQ s" through-r.f" REQ s" alias-r.f" REQ s" transitive.f" REQ
   s" ptr-r.f" REQ s" text-r.f" REQ s" num-r.f" REQ s" wrap-r.f" REQ s" gain-r.f" REQ s" own-path.f" REQ s\" : MAIN ( -- )\n" SB-APPEND
   CASES 0 do s" MIN-B:" SB-APPEND s" R" i NAME s"  . MIN-C:" SB-APPEND s" R" i NAME s"  . MIN-D:" SB-APPEND s" Q" i NAME s\"  .\n" SB-APPEND loop
   s\" MIN-READ:V . MIN-OWN-R:Q . MIN-THROUGH-R:Q . MIN-ALIAS-R:Q . MIN-TRANSITIVE:Q . MIN-PTR-R:Q . MIN-TEXT-R:Q . MIN-NUM-R:Q . MIN-WRAP-R:Q . MIN-GAIN-R:Q . MIN-GAIN-R:S . MIN-PATH:SHOW ;\n" SB-APPEND s" main.f" WRITE$ ;
: EXPECTED$ ( bool -- str ) {: edit:bool :}
   SB-RESET CASES 0 do i edit VALUE 2 * NUM NL i FIXED 2 * NUM NL i 3 mod 0= ADDED @ 0<> and if 1 else 0 then NUM NL loop
   edit REVERSED @ 0= and if 11 else 29 then NUM NL
   edit if 47 else 41 then NUM NL edit if 73 else 61 then NUM NL
   0 edit VALUE NUM NL 0 edit VALUE 2 * NUM NL
   edit if 98 else 97 then NUM NL edit if 111 else 97 then NUM NL edit if 17 else 11 then NUM NL
   1 edit VALUE NUM NL edit REVERSED @ 0= and if 9 else 0 then NUM NL 7 NUM NL s" program" AT$ SB-APPEND NL SB$ ;
: BUILD-SOURCE ( CMD:command str str -- CMD:command n ) {: out:str src:str :}
   CMD:RESET s" HABU_OUT" out AT$ CMD:ENV+
   s" --load" CMD:ARG+ s" tools/hb-build.f" CMD:ARG+ s" --" CMD:ARG+
   src AT$ CMD:ARG+ s" -o" CMD:ARG+ s" program" AT$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N ;
: BUILD-STATUS ( CMD:command str -- CMD:command n ) s" main.f" BUILD-SOURCE ;
: BUILD ( CMD:command str -- CMD:command bool )
   BUILD-STATUS {: rc:n :}
   rc 0<> if CMD:OUT$ type CMD:ERR$ type then
   s" build succeeds" T-LABEL rc 0 T= rc 0= ;
: EXECUTE-CHECK ( CMD:command bool -- CMD:command ) {: edit:bool :}
   CMD:RESET s" program" AT$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N 0 T=
   s" generated program matches independent arithmetic model" T-LABEL CMD:OUT$ edit EXPECTED$ T$= ;
: DISCOVER ( str -- ) {: p:str :}
   p s" /b..f.hfo" STR:ENDS-WITH? if p STR:DATA B-OBJ p STR:LEN BYTE-COPY p STR:LEN B-U ! 1 BS +! then
   p s" /c..f.hfo" STR:ENDS-WITH? if p STR:DATA C-OBJ p STR:LEN BYTE-COPY p STR:LEN C-U ! 1 CS +! then
   p s" /type-use..f.hfo" STR:ENDS-WITH? if p STR:DATA T-OBJ p STR:LEN BYTE-COPY p STR:LEN T-U ! then ;
: KEEP-C ( -- )
   s" warm" AT$ ['] DISCOVER FS:WALK-FILES
   BS @ 1 T= CS @ 1 T=
   C$ FS:PATH-IDENTITY C-ID-INO ! C-ID-DEV !
   C$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs C-CHANGE ! cns C-NS ! ;
: KEEP-T ( -- )
   T$ FS:PATH-IDENTITY T-ID-INO ! T-ID-DEV !
   T$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs T-CHANGE ! cns T-NS ! ;
: T-KEPT? ( -- bool )
   T$ FS:PATH-IDENTITY T-ID-INO @ = swap T-ID-DEV @ = and
   T$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs T-CHANGE @ = cns T-NS @ = and and ;
: C-KEPT ( -- )
   s" unrelated dependency reuses its actual object" T-LABEL
   C$ FS:PATH-IDENTITY C-ID-INO @ = swap C-ID-DEV @ = and TTRUE
   C$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs C-CHANGE @ = cns C-NS @ = and TTRUE ;
: KEEP-B ( -- )
   B$ FS:PATH-IDENTITY B-ID-INO ! B-ID-DEV !
   B$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs B-CHANGE ! cns B-NS ! ;
: B-KEPT ( -- )
   s" unrelated newly exported name does not invalidate existing users" T-LABEL
   B$ FS:PATH-IDENTITY B-ID-INO @ = swap B-ID-DEV @ = and TTRUE
   B$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs B-CHANGE @ = cns B-NS @ = and TTRUE ;
: WHOLE ( ^ARENA:arena str -- str ) {: a:^ s:str :}
   a s FS:FILE-SIZE ARENA:ALLOC {: ptr:^ cap:n :} ptr s ptr cap FS:READ-ALL >str ;
: SAVE ( -- )
   [: dup s" program" AT$ WHOLE s" saved" AT$ swap FS:WRITE-ALL
      s" program.map" AT$ WHOLE s" saved.map" AT$ swap FS:WRITE-ALL ;] ARENA:WITH ;
: SAME ( -- )
   s" warm, cold and recovered program and map are byte-identical" T-LABEL
   [: dup s" program" AT$ WHOLE over s" saved" AT$ WHOLE STR:= TTRUE
      dup s" program.map" AT$ WHOLE swap s" saved.map" AT$ WHOLE STR:= TTRUE ;] ARENA:WITH ;
: FLIP-C ( ^ARENA:arena -- )
   C$ WHOLE {: bytes:str :}
   bytes STR:LEN 256 > TTRUE
   bytes STR:DATA 256 + dup c@ $FF xor >U8 swap c!
   C$ bytes FS:WRITE-ALL ;
: DAMAGE ( -- )
   B$ s" cut" FS:WRITE-ALL ['] FLIP-C ARENA:WITH ;
: BAD ( CMD:command -- CMD:command )
   1 BROKEN ! true AX
   s" stale cached dependent cannot hide a missing definition" T-LABEL
   s" warm" BUILD-STATUS 70 T=
   CMD:ERR$ s" error[E-UNDEFINED]: cannot find word `MIN-A:V0`" STR:CONTAINS? TTRUE ;
: KEEP-PROGRAM ( -- )
   s" program" AT$ FS:PATH-IDENTITY nip PROG-INO !
   s" program" AT$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs PROG-CS ! cns PROG-NS ! ;
: PROGRAM-KEPT? ( -- bool )
   s" program" AT$ FS:PATH-IDENTITY nip PROG-INO @ =
   s" program" AT$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs PROG-CS @ = cns PROG-NS @ = and and ;
: INTERMEDIATE ( CMD:command -- CMD:command )
   s" warm" s" intermediate.f" BUILD-SOURCE 0 T=
   CMD:RESET s" program" AT$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N 0 T=
   CMD:OUT$ s\" 13\n" T$= ;
: CHECKS ( CMD:command -- CMD:command )
   false PX false AX BX CX DX TYPE-USE STATES false QUOTES ALIAS-TRANSITIVE false PTR-STORES false GAIN ENTRY-FIXTURES false MX
   s" warm" BUILD 0= if exit then false EXECUTE-CHECK KEEP-C KEEP-T KEEP-PROGRAM
   true PX true AX true QUOTES true PTR-STORES true GAIN true MX INTERMEDIATE s" warm" BUILD 0= if exit then true EXECUTE-CHECK C-KEPT
   s" changed evaluated signature type invalidates its object" T-LABEL T-KEPT? TFALSE KEEP-T
   s" changed output is installed and signed" T-LABEL PROGRAM-KEPT? TFALSE
   s" program" AT$ CODESIGN:TEAM-SIGNED? TTRUE SAVE
   s" reference" BUILD 0= if exit then true EXECUTE-CHECK SAME KEEP-PROGRAM
   s" warm" BUILD 0= if exit then SAME C-KEPT KEEP-B
   s" unchanged output retains the installed program and valid signature" T-LABEL
   PROGRAM-KEPT? TTRUE s" program" AT$ CODESIGN:VERIFY-RC 0 T=
   1 ADDED ! 1 REVERSED ! true AX false GAIN true MX
   s" warm" BUILD 0= if exit then true EXECUTE-CHECK C-KEPT B-KEPT
   s" unchanged evaluated signature type reuses its object" T-LABEL T-KEPT? TTRUE
   0 ADDED ! 0 REVERSED ! true AX true GAIN true MX
   s" warm" BUILD 0= if exit then true EXECUTE-CHECK SAME
   DAMAGE s" warm" BUILD 0= if exit then true EXECUTE-CHECK SAME
   s" corrupted objects were replaced" T-LABEL B$ FS:FILE-SIZE 3 > TTRUE BAD ;
: CLEAN ( -- ) ROOT$ FS:REMOVE-TREE ;
: RUN-CHECKS ( -- ) ['] CHECKS CMD:WITH-COMMAND ;
public
: RUN ( -- )
   T-RESET 0 BS ! 0 CS ! 0 BROKEN ! 0 ADDED ! 0 REVERSED ! s" habu-min-objects" FS:MKTEMP-DIR {: root:str :}
   root STR:DATA ROOT root STR:LEN BYTE-COPY root STR:LEN ROOT-U !
   ['] RUN-CHECKS ['] CLEAN finally T-REPORT ;
;package
FILE-OBJECTS-MIN:RUN
