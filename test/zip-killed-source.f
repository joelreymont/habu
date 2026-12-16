\ Writes the archive at its argv path, opens it and sends itself SIGKILL, so
\ none of its exit path runs.
require src/lib/zip.f
require src/lib/zip-test-fixture.f
require src/lib/fs.f
require src/lib/process.f
require src/lib/process-argv.f

package ZIP-TEST

public
: KILLED-RUN ( -- )
   0 SCRIPT-ARGV$ {: path:str :}
   path ORIGINAL$ FS:WRITE-ALL
   path ZIP:OPEN drop
   getpid >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop ;

;package

ZIP-TEST:KILLED-RUN
