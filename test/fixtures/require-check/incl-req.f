\ incl-req.f - includes word.f, then requires it: the include recorded the
\ path, so the require composes nothing.
include test/fixtures/require-check/word.f
require test/fixtures/require-check/word.f
package RQC-INCL-REQ
public
: SEVEN ( -- n ) RQC-WORD:SEVEN ;
;package
