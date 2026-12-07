\ otp-test.f - RFC 6238 time-based codes: appendix B's SHA-1 times, their
\ eight-digit codes cut to six, and RFC 4226 appendix D's counters 0 to 9,
\ each at the time that counter's 30-second step starts. Both use the RFC's
\ key, the ASCII bytes "12345678901234567890".
\ Run: bin/hb --load src/lib/crypto/otp-test.f

require src/lib/test/assert.f
require src/lib/crypto/otp.f

package OTP-TEST

: KEY ( -- str ) s" 12345678901234567890" ;

: AT-TIME ( n n -- ) {: time:n want:n :}
   KEY time OTP:TOTP want T= ;

\ RFC 6238 appendix B, SHA-1 rows.
: TIMES ( -- )
   s" RFC 6238 appendix B, SHA-1" T-LABEL
   59 287082 AT-TIME
   1111111109 81804 AT-TIME
   1111111111 50471 AT-TIME
   1234567890 5924 AT-TIME
   2000000000 279037 AT-TIME
   20000000000 353130 AT-TIME ;

: AT-COUNT ( n n -- ) {: step:n want:n :}
   step 30 * want AT-TIME ;

\ RFC 4226 appendix D, the HOTP column.
: COUNTERS ( -- )
   s" RFC 4226 appendix D" T-LABEL
   0 755224 AT-COUNT
   1 287082 AT-COUNT
   2 359152 AT-COUNT
   3 969429 AT-COUNT
   4 338314 AT-COUNT
   5 254676 AT-COUNT
   6 287922 AT-COUNT
   7 162583 AT-COUNT
   8 399871 AT-COUNT
   9 520489 AT-COUNT ;

public

: RUN ( -- )
   T-RESET
   TIMES COUNTERS ;

;package

OTP-TEST:RUN
T-REPORT
