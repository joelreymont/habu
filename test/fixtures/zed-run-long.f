\ zed-run-long.f - test/tool-buffers-test.f runs this with ZED_SSH an echo of
\ its arguments, ZED_SCP a command that succeeds and a ZED_HOST past a
\ kilobyte: the scratch path the echo answers holds the host, the upload's
\ destination holds the path, and the remote command runs past four kilobytes.
\ Prints the scratch path, then the command's status.

require src/lib/string.f
require tools/zed-run-lib.f

4096 constant TOOL-BUFFERS-CMD-U
create TOOL-BUFFERS-CMD TOOL-BUFFERS-CMD-U allot

: TOOL-BUFFERS-ZED ( -- )
   TOOL-BUFFERS-CMD-U 0 ?do [char] x TOOL-BUFFERS-CMD i + c! loop
   ZED:SCRATCH-MK
   ZED:SCRATCH$ type cr
   s" /dev/null" ZED:PUT-FILE
   TOOL-BUFFERS-CMD TOOL-BUFFERS-CMD-U >str ZED:RUN-IN RC>N
   s" run " type . cr
   ZED:SCRATCH-RM ;

TOOL-BUFFERS-ZED
