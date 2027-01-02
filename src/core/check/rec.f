\ check/rec.f - REC owns the recording ordinal. A step while recording is off
\ would advance an ordinal the tape is not reading.

package CHECK
private
package REC

public
variable REC-ON
\ the ordinal the next reported token takes
variable REC-IX

: REC-STEP ( -- )
   REC-ON @ 0= IF EXIT THEN
   REC-IX @ 1 + REC-IX ! ;
private

;package
;package
