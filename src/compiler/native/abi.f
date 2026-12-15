\ abi.f - the binding a Habu word is compiled under on the host: the host
\ target's contract with its numerical policy.

require src/lib/prelude.f
require src/compiler/target/native-binding.f
require src/compiler/target/model.f
require src/compiler/binding.f

package NABI
public

: BINDING ( -- CBIND:binding )
   RTARGET:HOST-TARGET RTARGET:NATIVE-BINDING ;

seal-package

;package
