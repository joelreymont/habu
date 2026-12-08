\ fdio.f - write a whole span to a file descriptor, or die naming the failure.
\ Its own file so a booted engine can require it: driver-io.f reaches MBUF and
\ the image writer. A short write is retried; a write returning zero or an
\ error stops the process, unretried and unlogged.

require src/core/exit-status.f

package FDIO

variable WR                \ bytes the last write accepted
variable OFF               \ bytes handed over so far
variable FD
TYPED-VARIABLE TEXT str SCRATCH-ONLY

: LEFT ( -- n ) TEXT @ STR:LEN OFF @ - ;
: DST ( -- ^u8 ) TEXT @ STR:DATA OFF @ + ;
: MORE? ( -- bool ) OFF @ TEXT @ STR:LEN < ;

: STEP ( -- )
   FD @ DST LEFT >str write WR !
   WR @ 0 <= if s" fdio: write failed" EXIT-STATUS:IOERR die then
   OFF @ WR @ + OFF ! ;

public

: WALL ( n str -- )
   TEXT !
   FD !
   0 OFF !
   begin MORE? while STEP repeat ;

;package
