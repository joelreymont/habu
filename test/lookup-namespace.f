\ lookup-namespace.f - a test's child engine run under `unshare -rnm`, in user,
\ network and mount namespaces of its own where lo is up and a resolv.conf and
\ nsswitch.conf written here are bound over /etc's: its hosts come from files,
\ then from the one nameserver on 127.0.0.1:DNS-PORT, which the child holds,
\ tried once for 30 s, far past any case's deadline, so only the child's answer
\ ends a lookup. nsswitch.conf keeps the lookup off any resolver but
\ resolv.conf's, as the host's may send it to systemd-resolved over a socket.
\ The process removes the files' directory at exit.
\ STORAGE CLASS. PROCESS-WIDE: the path of the last run's directory; one run at
\ a time.
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/adt/result.f

package LOOKUP-NAMESPACE
private

create DIR PATH-CAP allot
variable DIR-U
create FILE PATH-CAP allot

: DIR$ ( -- str ) DIR DIR-U @ >str ;

: WRITE ( str str -- ) {: name:str text:str :}
   DIR$ name FILE FS:JOIN-PATH {: n:n :}
   FILE n >str text FS:WRITE-ALL ;

: FILES ( -- )
   s" lookup-namespace" FS:MKTEMP-DIR {: s:str :}
   s FS:CLEANUP-TREE+
   s STR:DATA DIR s STR:LEN BYTE-COPY  s STR:LEN DIR-U !
   s" resolv.conf"
   S\" nameserver 127.0.0.1\noptions timeout:30 attempts:1\n" WRITE
   s" nsswitch.conf" S\" hosts: files dns\n" WRITE ;

\ $1 the directory of the two files, then the command it runs.
: SCRIPT$ ( -- str )
   S\" ip link set lo up && mount --bind \"$1/resolv.conf\" /etc/resolv.conf && mount --bind \"$1/nsswitch.conf\" /etc/nsswitch.conf && shift && exec \"$@\" </dev/null" ;

\ The exit code of a run: 0 for a clean exit.
: CODE ( result<n,n> -- n )
   MATCH result ok OF ENDOF err OF ENDOF ;MATCH ;

public

53 constant DNS-PORT

\ Whether this host lets a program make the namespaces: a direct try of
\ `unshare -rnm`, which Ubuntu's kernel.apparmor_restrict_unprivileged_userns,
\ kernel.unprivileged_userns_clone=0 and user.max_user_namespaces=0 refuse.
: AVAILABLE? ( -- bool )
   s" /usr/bin/unshare" FS:EXECUTABLE? 0= if false exit then
   [: s" -rnm" CMD:ARG+  s" /bin/true" CMD:ARG+
      s" /usr/bin/unshare" TIME:FOREVER CMD:RUN-RC CODE swap ;] CMD:WITH-COMMAND
   0= ;

\ Runs the candidate engine in the namespaces, with the arguments the
\ quotation adds after it, and answers its exit code; CMD:OUT$ and CMD:ERR$
\ hold its output.
: RUN ( CMD:command [ CMD:command -- CMD:command ] -- CMD:command n )
   >r
   FILES
   s" -rnm" CMD:ARG+  s" /bin/sh" CMD:ARG+  s" -c" CMD:ARG+
   SCRIPT$ CMD:ARG+  s" sh" CMD:ARG+
   DIR$ CMD:ARG+  ENGINE-CANDIDATE:PATH$ CMD:ARG+
   r> execute
   s" /usr/bin/unshare" TIME:FOREVER CMD:RUN-RC CODE ;

;package
