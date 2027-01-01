\ The loader rejects each of these calls from code run at load time.
\ Catch each real rejection and check its own return code, then let the
\ application's build reject the top-level action that sent the records.
package FILE-OBJECTS-WORD-REQUIRED
: TRY-PROVIDE ( -- ) s" test/fixtures/file-objects/word-load-inc.f" provided ;
: TRY-REQUIRE ( -- ) s" test/fixtures/file-objects/word-load-inc.f" required ;
: READ-INC ( -- )
   s" test/fixtures/file-objects/word-load-inc.f" SOURCE-ROOT:RESOLVE drop
   SOURCE-ROOT:READ-OS drop ;
: REJECTS ( [ -- ] -- ) catch 70 <> if 12347 throw then ;
public
: RUN ( -- ) ['] TRY-PROVIDE REJECTS ['] TRY-REQUIRE REJECTS ['] READ-INC REJECTS ;
;package
FILE-OBJECTS-WORD-REQUIRED:RUN
: MAIN ( -- ) ;
