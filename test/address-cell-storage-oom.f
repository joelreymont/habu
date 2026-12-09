\ A growth of the address-cell table that fails runs in a child: its zero
\ address-space limit is process-wide and its uncaught throw ends it.
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/process-argv.f
require src/lib/engine-candidate.f
require src/lib/process.f
require src/lib/adt/result.f
require src/lib/time.f
package ADDRESS-CELL-STORAGE-OOM
create OUT 1024 allot
create ERR 4096 allot
: RUN ( -- )
   T-RESET
   HB-TARGET-LINUX? 0= if
      s" address-cell-storage-oom: the address-space limit applies to Linux" type cr
   else
      PROC-ARGV-RESET
      s" --load" PROC-ARGV+
      s" test/address-cell-oom-child.f" PROC-ARGV+
      ENGINE-CANDIDATE:PATH$ OUT 1024 >LEN ERR 4096 >LEN TIME:FOREVER
      RUN-ARGV-CAPTURE
      MATCH result
         ok OF PCAP-CAPTURED:UNMAKE {: outu:len erru:len :}
            OUT outu LEN>N >str type ERR erru LEN>N >str type
            s" the uncaught throw ends the child" T-LABEL
            0 85 T=
         ENDOF
         err OF PCAP-FAILED:UNMAKE {: outu:len erru:len rc:rc :}
            s" a definer throws before its name; a duplicate allocates nothing; a caught grow leaves the table usable" T-LABEL
            OUT outu LEN>N >str
            S\" address-cell-oom: definer -9855\naddress-cell-oom: unread OOM-NAME\naddress-cell-oom: name-free 7\naddress-cell-oom: ready\naddress-cell-oom: duplicate-ok\naddress-cell-oom: caught -9855\naddress-cell-oom: after-catch-ok\n" T$=
            s" the uncaught throw prints the E-XTCELL-GROW record" T-LABEL
            ERR erru LEN>N >str s" error[E-XTCELL-GROW]" STR:STARTS-WITH? TTRUE
            s" the uncaught throw ends the child" T-LABEL
            rc RC>N 85 T=
         ENDOF
      ;MATCH
   then
   T-REPORT ;
RUN
;package
