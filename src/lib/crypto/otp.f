\ otp.f - RFC 6238 time-based one-time passwords, the six-digit codes an
\ authenticator app shows: the HMAC-SHA-1, under the secret's bytes, of the
\ count of 30-second steps since the Unix epoch as eight big-endian bytes, cut
\ to six digits by RFC 4226's dynamic truncation (section 5.3). An otpauth://
\ secret gives the key in base32 (BASE32:DECODE+).
\ STORAGE CLASS. None: the count and its MAC live for one call, on the wiping
\ heap.

require src/lib/heap.f
require src/lib/vector.f
require src/lib/be.f
require src/lib/crypto/evp.f

package OTP
private

30 constant STEP                 \ seconds per code, RFC 6238's X
8 constant COUNT-BYTES
20 constant MAC-BYTES            \ HMAC-SHA-1
1000000 constant MODULUS         \ six digits

\ The low four bits of the MAC's last byte pick four bytes; their value less
\ its top bit is the code before the modulus.
: TRUNCATE ( str -- n ) {: mac:str :}
   mac STR:DATA MAC-BYTES 1- + c@ $0F and {: off:n :}
   mac STR:DATA off + BE:U32@ $7FFFFFFF and ;

\ The code of the step count, written to v with its MAC appended after it.
: STEP-CODE ( str n ^VEC:vector<u8> -- n ) {: key:str steps:n v:^ :}
   steps v COUNT-BYTES VEC:EXTEND SPAN:$ STR:DATA BE:U64!
   key v VEC:BYTES v CRYPTO:HMAC-SHA1
   v COUNT-BYTES VEC:AT MAC-BYTES >str TRUNCATE MODULUS mod ;

public

\ The code for the key at a Unix time in seconds, at or after the epoch.
: TOTP ( str n -- n ) {: key:str time:n :}
   HEAP:WIPING VEC:NEW-BYTES {: v:^ :}
   [: key time STEP / v STEP-CODE ;] [: v VEC:DELETE ;] finally ;

;package
