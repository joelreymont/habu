\ Rewinds code under `hb --memory-profile`: MEMORY-PROFILE-OLD, defined in a
\ build, takes a page and the build's close rewinds its code; then its twin
\ MEMORY-PROFILE-NEW, defined in a second build at the same address and
\ ordinal, takes a page. Each close gives its page back. Ends with status 1
\ when NEW's code is not where OLD's was. test/memory-profile.f reads the file.
require src/core/exit-status.f
require src/habu/xref.f
require src/compiler/target/model.f
require src/habu/linker.f

package MEMORY-PROFILE-REWIND
private

variable OLD-AT
variable NEW-AT

: START-OF ( str -- n )
   XREF-FIND MATCH nullable
      none OF s" memory-profile rewind: a word the fixture defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

: OLD ( -- )
   s" : MEMORY-PROFILE-OLD ( -- ) 4096 map-anon drop drop ;  MEMORY-PROFILE-OLD" evaluate-closed
   s" MEMORY-PROFILE-OLD" START-OF OLD-AT ! ;

: NEW ( -- )
   s" : MEMORY-PROFILE-NEW ( -- ) 4096 map-anon drop drop ;  MEMORY-PROFILE-NEW" evaluate-closed
   s" MEMORY-PROFILE-NEW" START-OF NEW-AT ! ;

\ Both builds are defined before either runs, so each opens at the same CP.
: BUILD-OLD ( -- ) s" test" RTARGET:HOST-TARGET [: OLD ;] LINKER:WITH ;
: BUILD-NEW ( -- ) s" test" RTARGET:HOST-TARGET [: NEW ;] LINKER:WITH ;

public

: RUN ( -- )
   BUILD-OLD BUILD-NEW
   NEW-AT @ OLD-AT @ <> if
      s" memory-profile rewind: the new word's code is not where the old one's was" EXIT-STATUS:FAILURE die
   then ;

;package

MEMORY-PROFILE-REWIND:RUN
