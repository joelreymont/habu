\ allow-root-type.f - the policy harness whose admitted package declares a
\ type inside the source root: admit PTYPE, seal, load the design named after
\ `--` by script-required. RUN is defined before dep.f loads, so no record
\ comes between dep.f's last type and the seal.
require src/lib/vocabulary.f
using VOCABULARY

: RUN ( -- )
   s" test/policy/typed" SOURCE-ROOT!
   s" PTYPE" ALLOW-PACKAGE
   RESTRICT
   0 SCRIPT-ARGV$ script-required ;
;using
require test/policy/typed/dep.f
RUN
