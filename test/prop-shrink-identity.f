\ A fixed seed reproduces the same failure, not the smaller unrelated bug.
require src/lib/process.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/time.f

package PROP-SHRINK-IDENTITY
private

: RUN ( -- )
   T-RESET
   s" require test/fixtures/prop-shrink-identity.f" {: source:str :}
   source TIME:FOREVER SUBJECT:RUN {: out:str err:str ending :}
   source out err ending 0 T-ENDING-EXITED=
   s" changing reason text must not prevent a repeatable named shrink" T-LABEL
   out s\" prop:   n=8; \nprop:   failed: 8 (failure ID 17)\nprop:   rerun: seed 1\nprop: case 1 of 1 failed, seed 1; its reduced failing form:\nprop:   n=8; \nprop:   failed: 8 (failure ID 17)" STR:CONTAINS? TTRUE
   s" preserve the original exception code" T-LABEL
   out s\" prop:   n=8; \nprop:   threw -2811" STR:CONTAINS? TTRUE
   s" a false return must not shrink to a throw" T-LABEL
   out s\" prop:   n=8; \nprop:   rerun: seed 1" STR:CONTAINS? TTRUE
   s" a changed or vanished replay keeps the original report" T-LABEL
   out s\" prop:   original note\nprop:   failed: original diagnostic (failure ID 47)\nprop:   the reduced case failed differently on replay" STR:CONTAINS? TTRUE
   out s\" prop:   original note\nprop:   failed: original diagnostic (failure ID 47)\nprop:   the reduced case passed on replay" STR:CONTAINS? TTRUE
   s" even the same failure ID must replay the same draws" T-LABEL
   out s\" prop:   original note\nprop:   failed: original diagnostic (failure ID 47)\nprop:   the reduced case drew a different tape on replay" STR:CONTAINS? TTRUE
   s" a nested check cannot interfere with the outer tape" T-LABEL
   out s" prop:   threw -2704 PROP:E-PROP-NESTED" STR:CONTAINS? TTRUE
   T-REPORT ;

RUN
;package
