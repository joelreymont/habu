\ fs-atomic-faults.f - atomic writes under host failures a preloaded shim makes.
\ A directory fsync the host accepted fails with EIO: the file's sync passes,
\ the rename lands and the reopened directory's sync fails, so the write is
\ E-FS-SYNC, the target holding the new bytes. renameat2 fails with EINVAL, as
\ on NFS: a claim of a free name is E-FS-IO, the name free and no sibling left,
\ and FS:ATOMIC-CREATE-FILES publishes none of its group's names.
\ With ATOMIC_FAIL_FILE set a regular file's fsync fails with EIO too, so each
\ call is E-FS-IO before its rename and every file keeps its old bytes,
\ FS:ATOMIC-CREATE-FILES publishes none of its group's names and
\ FS:PUBLISH-CACHED changes neither target of its group of two.
\ A second child turns one fault at a time on for a staged write or a reclaim:
\ a stage directory or the effective user is another's, or the disk is full.
HB-TARGET-LINUX? ?TARGET

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/fmt.f
require src/lib/codegen.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/test/c-library.f
require src/lib/time.f

package ATOMIC-FAULTS-TEST
private

$1000 constant IO-CAP
5 constant EIO
22 constant EINVAL

CODEGEN:BUFFER SHIM
CODEGEN:BUFFER PROG
CODEGEN:BUFFER STAGE-PROG
create ROOT PATH-CAP allot   variable ROOT-U
create SHIM-C PATH-CAP allot   variable SHIM-C-U
create SHIM-SO PATH-CAP allot   variable SHIM-SO-U
create TARGET PATH-CAP allot   variable TARGET-U
create FREE PATH-CAP allot   variable FREE-U
create STAGED PATH-CAP allot   variable STAGED-U
create CACHED PATH-CAP allot   variable CACHED-U
create PUB-A PATH-CAP allot   variable PUB-A-U
create PUB-B PATH-CAP allot   variable PUB-B-U
create MANY PATH-CAP allot   variable MANY-U
create OUT IO-CAP allot
create ERR IO-CAP allot
create GOT IO-CAP allot
create IN-ROOT PATH-CAP allot
create STAGE PATH-CAP allot   variable STAGE-U
variable SIBLINGS
variable STAGES

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: SHIM-C$ ( -- str ) SHIM-C SHIM-C-U @ >str ;
: SHIM-SO$ ( -- str ) SHIM-SO SHIM-SO-U @ >str ;
: TARGET$ ( -- str ) TARGET TARGET-U @ >str ;
: FREE$ ( -- str ) FREE FREE-U @ >str ;
: STAGED$ ( -- str ) STAGED STAGED-U @ >str ;
: CACHED$ ( -- str ) CACHED CACHED-U @ >str ;
: PUB-A$ ( -- str ) PUB-A PUB-A-U @ >str ;
: PUB-B$ ( -- str ) PUB-B PUB-B-U @ >str ;
: MANY$ ( -- str ) MANY MANY-U @ >str ;
: STAGE$ ( -- str ) STAGE STAGE-U @ >str ;

\ The path stays until the next call.
: IN-ROOT$ ( str -- str ) {: name:str :}
   ROOT$ name IN-ROOT FS:JOIN-PATH {: u:n :}
   IN-ROOT u >str ;

: C+ ( str -- )
   SHIM CODEGEN:APPEND-STRING
   10 SHIM CODEGEN:APPEND-BYTE ;

: P+ ( str -- )
   PROG CODEGEN:APPEND-STRING
   10 PROG CODEGEN:APPEND-BYTE ;

: S+ ( str -- )
   STAGE-PROG CODEGEN:APPEND-STRING
   10 STAGE-PROG CODEGEN:APPEND-BYTE ;

\ stage_fault turns one fault on: 1 gives the first directory fstat meets
\ another owner; 2 makes every geteuid another user, 3 only the second; 4
\ fails the create of a file named f, by path or descriptor, with ENOSPC.
: STAGE-SHIM ( -- )
   s" static int fault, calls;" C+
   s" static ino_t first;" C+
   s" void stage_fault(int kind) { fault = kind; calls = 0; }" C+
   s" int fstat(int fd, struct stat *st) {" C+
   s"    int (*real)(int, struct stat *) =" C+
   S\"       (int (*)(int, struct stat *))dlsym(RTLD_NEXT, \"fstat\");" C+
   s"    int rc = real(fd, st);" C+
   s"    if (rc != 0 || fault != 1 || !S_ISDIR(st->st_mode)) return rc;" C+
   s"    if (first == 0) first = st->st_ino;" C+
   s"    if (st->st_ino == first) st->st_uid++;" C+
   s"    return rc; }" C+
   s" uid_t geteuid(void) {" C+
   s"    uid_t (*real)(void) =" C+
   S\"       (uid_t (*)(void))dlsym(RTLD_NEXT, \"geteuid\");" C+
   s"    calls++;" C+
   s"    return real() + (fault == 2 || (fault == 3 && calls == 2)); }" C+
   s" static int open_mode(int dir, const char *path, int flags, mode_t mode) {" C+
   s"    int (*real)(int, const char *, int, ...) =" C+
   S\"       (int (*)(int, const char *, int, ...))dlsym(RTLD_NEXT, \"openat\");" C+
   s"    const char *slash = strrchr(path, '/');" C+
   s"    if (fault == 4 && (flags & O_CREAT) &&" C+
   S\"        strcmp(slash ? slash + 1 : path, \"f\") == 0) {" C+
   s"       errno = ENOSPC; return -1; }" C+
   s"    return real(dir, path, flags, mode); }" C+
   s" int openat(int dir, const char *path, int flags, ...) {" C+
   s"    va_list ap; va_start(ap, flags);" C+
   s"    mode_t mode = va_arg(ap, mode_t); va_end(ap);" C+
   s"    return open_mode(dir, path, flags, mode); }" C+
   s" int open(const char *path, int flags, ...) {" C+
   s"    va_list ap; va_start(ap, flags);" C+
   s"    mode_t mode = va_arg(ap, mode_t); va_end(ap);" C+
   s"    return open_mode(AT_FDCWD, path, flags, mode); }" C+ ;

: SHIM-SOURCE ( -- )
   SHIM CODEGEN:RESET
   s" #define _GNU_SOURCE" C+
   s" #include <dlfcn.h>" C+
   s" #include <errno.h>" C+
   s" #include <fcntl.h>" C+
   s" #include <stdarg.h>" C+
   s" #include <stdlib.h>" C+
   s" #include <string.h>" C+
   s" #include <sys/stat.h>" C+
   s" #include <unistd.h>" C+
   s" int fsync(int fd) {" C+
   s"    int (*real)(int) =" C+
   S\"       (int (*)(int))dlsym(RTLD_NEXT, \"fsync\");" C+
   s"    int rc = real(fd);" C+
   s"    struct stat st;" C+
   s"    if (rc != 0 || fstat(fd, &st) != 0) return rc;" C+
   s"    if (S_ISDIR(st.st_mode) ||" C+
   S\"        (S_ISREG(st.st_mode) && getenv(\"ATOMIC_FAIL_FILE\"))) {" C+
   s"       errno = EIO; return -1; }" C+
   s"    return rc; }" C+
   s" int renameat2(int olddirfd, const char *oldpath, int newdirfd," C+
   s"               const char *newpath, unsigned int flags) {" C+
   s"    errno = EINVAL; return -1; }" C+
   STAGE-SHIM ;

\ The child prints a pair of lines per call (write, claim, staged, cached, create,
\ publish): the code it threw, then FS:ERRNO.
: CHILD-SOURCE ( -- )
   PROG CODEGEN:RESET
   s" require src/lib/fs-mutate.f" P+
   s" require src/lib/fmt.f" P+
   s" require src/lib/vector.f" P+
   s" require src/lib/heap.f" P+
   s" : SHOW ( n -- )" P+
   s"    FS:ERRNO {: code:n e:n :}" P+
   s"    code FMT:INT$ type cr" P+
   s"    e FMT:INT$ type cr ;" P+
   s" : GO ( -- )" P+
   S\"    s\" ATOMIC_TARGET\" GETENV drop {: p :}" P+
   S\"    [: p s\" new bytes\" FS:ATOMIC-WRITE-FILE ;]" P+
   s"    catch SHOW" P+
   S\"    s\" ATOMIC_FREE\" GETENV drop {: f :}" P+
   S\"    [: f s\" new bytes\"" P+
   s"       FS:ATOMIC-CREATE-PRIVATE drop ;]" P+
   s"    catch SHOW" P+
   S\"    s\" ATOMIC_STAGED\" GETENV drop {: sp :}" P+
   S\"    [: sp [: s\" staged bytes\" FS:WRITE-ALL ;]" P+
   s"    FS:REPLACE-STAGED ;] catch SHOW" P+
   S\"    s\" ATOMIC_CACHED\" GETENV drop {: cp :}" P+
   S\"    [: cp [: s\" cached bytes\" FS:WRITE-ALL ;]" P+
   s"    FS:REPLACE-CACHED ;] catch SHOW" P+
   S\"    s\" ATOMIC_MANY\" GETENV drop {: m :}" P+
   S\"    [: m 3 [: FMT:INT$ s\" many bytes\" ;]" P+
   s"    FS:ATOMIC-CREATE-FILES 2drop ;] catch SHOW" P+
   s"    HEAP:ALLOCATOR VEC:NEW-BYTES {: g :}" P+
   S\"    s\" ATOMIC_PUB_A\" GETENV drop {: pa :}" P+
   S\"    s\" ATOMIC_PUB_B\" GETENV drop {: pb :}" P+
   S\"    s\" ATOMIC_DIR\" GETENV drop {: pd :}" P+
   S\"    [: pa s\" group bytes\" pd g FS:STAGE-CACHED" P+
   S\"       pb s\" group bytes\" pd g FS:STAGE-CACHED" P+
   s"       g FS:PUBLISH-CACHED ;] catch SHOW" P+
   s"    g VEC:DELETE ;" P+
   s" GO" P+ ;

\ The child prints each call's code, and FS:ERRNO after one that is not 0.
: STAGE-SOURCE ( -- )
   STAGE-PROG CODEGEN:RESET
   s" require src/lib/fs-mutate.f" S+
   s" require src/lib/fmt.f" S+
   s" require src/lib/ffi-abi.f" S+
   s" PROCESS-SYMBOLS" S+
   s" FUNCTION: FAULT stage_fault ( n -- ) ;FUNCTION" S+
   s" create PATH PATH-CAP allot" S+
   s" : IN ( str -- str ) {: name:str :}" S+
   S\"    s\" ATOMIC_DIR\" GETENV drop name PATH FS:JOIN-PATH" S+
   s"    PATH swap >str ;" S+
   s" : SHOW ( n -- )" S+
   s"    FS:ERRNO {: code:n e:n :}" S+
   s"    code FMT:INT$ type cr" S+
   s"    code 0<> if e FMT:INT$ type cr then ;" S+
   s" : REPLACE ( str n -- ) {: name:str kind:n :}" S+
   s"    name IN {: path:str :}" S+
   s"    kind FAULT" S+
   S\"    [: path [: s\" new bytes\" FS:WRITE-ALL ;]" S+
   s"       FS:REPLACE-CACHED ;] catch SHOW" S+
   s"    0 FAULT ;" S+
   s" : RECLAIM ( str n -- ) {: name:str kind:n :}" S+
   s"    name IN {: path:str :}" S+
   s"    kind FAULT" S+
   s"    [: path FS:RECLAIM-STAGED ;] catch SHOW" S+
   s"    0 FAULT ;" S+
   S\" s\" foreign/out\" 1 REPLACE" S+
   S\" s\" other\" 2 RECLAIM" S+
   S\" s\" late\" 3 RECLAIM" S+
   S\" s\" full/out\" 4 REPLACE" S+ ;

: OLD-BYTES ( -- )
   TARGET$ s" old bytes" FS:WRITE-ALL
   STAGED$ s" old bytes" FS:WRITE-ALL
   CACHED$ s" old bytes" FS:WRITE-ALL
   PUB-A$ s" old bytes" FS:WRITE-ALL
   PUB-B$ s" old bytes" FS:WRITE-ALL ;

: SETUP ( -- )
   FS:CLEANUP-RESET
   s" habu-atomic-faults" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA ROOT dir STR:LEN BYTE-COPY  dir STR:LEN ROOT-U !
   ROOT$ FS:CLEANUP-TREE+
   ROOT$ s" shim.c" SHIM-C FS:JOIN-PATH SHIM-C-U !
   ROOT$ s" shim.so" SHIM-SO FS:JOIN-PATH SHIM-SO-U !
   ROOT$ s" target" TARGET FS:JOIN-PATH TARGET-U !
   ROOT$ s" free" FREE FS:JOIN-PATH FREE-U !
   ROOT$ s" staged" STAGED FS:JOIN-PATH STAGED-U !
   ROOT$ s" cached" CACHED FS:JOIN-PATH CACHED-U !
   ROOT$ s" many" MANY FS:JOIN-PATH MANY-U !
   ROOT$ s" pub-a" PUB-A FS:JOIN-PATH PUB-A-U !
   ROOT$ s" pub-b" PUB-B FS:JOIN-PATH PUB-B-U !
   MANY$ FS:MAKE-DIR
   SHIM-SOURCE
   SHIM-C$ SHIM CODEGEN:CONTENTS FS:WRITE-ALL
   SHIM-C$ SHIM-SO$ C-LIBRARY:BUILD
   CHILD-SOURCE
   OLD-BYTES ;

\ A fresh engine: LD_PRELOAD reaches only a process it starts.
: RUN ( str bool -- n n n )   \ outu erru rc
   {: prog:str fail-file?:bool :}
   ENGINE-CANDIDATE:PATH$ {: engine:str :}
   PROC-ARGV-ENV-RESET
   s" LD_PRELOAD" SHIM-SO$ PROC-ENV+
   s" ATOMIC_TARGET" TARGET$ PROC-ENV+
   s" ATOMIC_FREE" FREE$ PROC-ENV+
   s" ATOMIC_STAGED" STAGED$ PROC-ENV+
   s" ATOMIC_CACHED" CACHED$ PROC-ENV+
   s" ATOMIC_MANY" MANY$ PROC-ENV+
   s" ATOMIC_PUB_A" PUB-A$ PROC-ENV+
   s" ATOMIC_PUB_B" PUB-B$ PROC-ENV+
   s" ATOMIC_DIR" ROOT$ PROC-ENV+
   fail-file? if
      s" ATOMIC_FAIL_FILE" s" 1" PROC-ENV+
   then
   PROC-ENV-INHERIT-MISSING
   engine prog
   OUT IO-CAP >LEN ERR IO-CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME
   PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   outu LEN>N erru LEN>N rc ;

: WANT$ ( -- str )
   SB-RESET
   E-FS-SYNC FMT:SB-INT 10 SB-APPEND-C
   EIO FMT:SB-INT 10 SB-APPEND-C
   E-FS-IO FMT:SB-INT 10 SB-APPEND-C
   EINVAL FMT:SB-INT 10 SB-APPEND-C
   E-FS-SYNC FMT:SB-INT 10 SB-APPEND-C
   EIO FMT:SB-INT 10 SB-APPEND-C
   0 FMT:SB-INT 10 SB-APPEND-C
   0 FMT:SB-INT 10 SB-APPEND-C
   E-FS-IO FMT:SB-INT 10 SB-APPEND-C
   EINVAL FMT:SB-INT 10 SB-APPEND-C
   0 FMT:SB-INT 10 SB-APPEND-C
   0 FMT:SB-INT 10 SB-APPEND-C
   SB$ ;

: FILE-WANT$ ( -- str )
   SB-RESET
   6 0 ?do
      E-FS-IO FMT:SB-INT 10 SB-APPEND-C
      EIO FMT:SB-INT 10 SB-APPEND-C
   loop
   SB$ ;

: COUNT-SIBLING ( str -- )
   s" .tmp-" STR:STARTS-WITH? if 1 SIBLINGS +! then ;

: NO-LEFTOVER ( -- )
   s" ... and the claimed name is still free" T-LABEL
   FREE$ FS:TRY-LSTAT TFALSE
   s" ... and no sibling is left" T-LABEL
   0 SIBLINGS !  ROOT$ [: COUNT-SIBLING ;] FS-LIST:EACH
   SIBLINGS @ 0 T= ;

\ None of the three names FS:ATOMIC-CREATE-FILES was given is in MANY$, and
\ no sibling is left there.
: MANY-NONE ( -- )
   s" ... and no name FS:ATOMIC-CREATE-FILES was given is published" T-LABEL
   3 0 ?do
      MANY$ i FMT:INT$ GOT FS:JOIN-PATH GOT swap >str
      FS:TRY-LSTAT TFALSE
   loop
   s" ... and no sibling of theirs is left" T-LABEL
   0 SIBLINGS !  MANY$ [: COUNT-SIBLING ;] FS-LIST:EACH
   SIBLINGS @ 0 T= ;

: FAULTS-CASE ( -- )
   PROG CODEGEN:CONTENTS false RUN {: outu:n erru:n rc:n :}
   OUT outu >str {: out:str :}
   out WANT$ STR:= 0= rc 0 <> or if ERR erru >str type cr then
   s" write E-FS-SYNC, EIO; claim E-FS-IO, EINVAL; staged E-FS-SYNC, EIO; cached 0, 0; create E-FS-IO, EINVAL; publish 0, 0"
   T-LABEL
   out WANT$ T$=
   s" the child engine exits cleanly" T-LABEL
   rc 0 T=
   s" ... and the target holds the new bytes" T-LABEL
   TARGET$ GOT IO-CAP FS:READ-ALL {: gotu:n :}
   GOT gotu >str s" new bytes" T$=
   s" ... and staged holds the staged bytes" T-LABEL
   STAGED$ GOT IO-CAP FS:READ-ALL {: stagedu:n :}
   GOT stagedu >str s" staged bytes" T$=
   s" ... and cached holds the cached bytes" T-LABEL
   CACHED$ GOT IO-CAP FS:READ-ALL {: cachedu:n :}
   GOT cachedu >str s" cached bytes" T$=
   s" ... and both targets of the group hold its bytes" T-LABEL
   PUB-A$ GOT IO-CAP FS:READ-ALL {: pau:n :}
   GOT pau >str s" group bytes" T$=
   PUB-B$ GOT IO-CAP FS:READ-ALL {: pbu:n :}
   GOT pbu >str s" group bytes" T$=
   MANY-NONE
   NO-LEFTOVER ;

: HOLDS-OLD ( str -- )
   GOT IO-CAP FS:READ-ALL {: gotu:n :}
   GOT gotu >str s" old bytes" T$= ;

: FILE-FAULTS-CASE ( -- )
   OLD-BYTES
   PROG CODEGEN:CONTENTS true RUN {: outu:n erru:n rc:n :}
   OUT outu >str {: out:str :}
   out FILE-WANT$ STR:= 0= rc 0 <> or if ERR erru >str type cr then
   s" a file fsync's EIO: write, claim, staged, cached, create, publish E-FS-IO, EIO"
   T-LABEL
   out FILE-WANT$ T$=
   s" the child engine exits cleanly" T-LABEL
   rc 0 T=
   s" ... and the target holds the old bytes" T-LABEL
   TARGET$ HOLDS-OLD
   s" ... and staged holds the old bytes" T-LABEL
   STAGED$ HOLDS-OLD
   s" ... and cached holds the old bytes" T-LABEL
   CACHED$ HOLDS-OLD
   s" ... and neither target of the group changed" T-LABEL
   PUB-A$ HOLDS-OLD
   PUB-B$ HOLDS-OLD
   MANY-NONE
   NO-LEFTOVER ;

\ Another user's stage denies the open: `a`, closed to its owner, stands for it.
: STAGE-FIXTURE ( -- )
   s" foreign" IN-ROOT$ FS:MAKE-DIR
   s" foreign/out" IN-ROOT$ s" old bytes" FS:WRITE-ALL
   s" other" IN-ROOT$ FS:MAKE-DIR
   s" other/.habu-stage-0000000a" IN-ROOT$ FS:MAKE-DIR
   s" other/.habu-stage-0000000a" IN-ROOT$ 0 FS:CHMOD-MODE
   s" other/.habu-stage-0000000b" IN-ROOT$ FS:MAKE-DIR
   s" late" IN-ROOT$ FS:MAKE-DIR
   s" late/.habu-stage-0000000a" IN-ROOT$ FS:MAKE-DIR
   s" full" IN-ROOT$ FS:MAKE-DIR
   s" full/out" IN-ROOT$ s" old bytes" FS:WRITE-ALL ;

: STAGE-WANT$ ( -- str )
   SB-RESET
   3 0 ?do 0 FMT:SB-INT 10 SB-APPEND-C loop
   E-FS-OPEN FMT:SB-INT 10 SB-APPEND-C
   FS:ENOSPC FMT:SB-INT 10 SB-APPEND-C
   SB$ ;

: SEE-STAGE ( str str -- ) {: name:str dir:str :}
   name s" .habu-stage-" STR:STARTS-WITH? 0= if exit then
   1 STAGES +!
   dir name STAGE FS:JOIN-PATH STAGE-U ! ;

\ How many stages the directory holds; STAGE$ is the last one listed.
: STAGES-IN ( str -- n ) {: dir:str :}
   0 STAGES !  dir [: dir SEE-STAGE ;] FS-LIST:EACH
   STAGES @ ;

: STAGE-FAULTS-CASE ( -- )
   STAGE-SOURCE
   STAGE-FIXTURE
   STAGE-PROG CODEGEN:CONTENTS false RUN {: outu:n erru:n rc:n :}
   s" staged write 0, reclaims 0 and 0, full disk E-FS-OPEN, ENOSPC" T-LABEL
   OUT outu >str STAGE-WANT$ T$=
   s" ... and the child says nothing and exits cleanly" T-LABEL
   ERR erru >str s" " T$=
   rc 0 T=
   s" a first stage with another owner is kept, empty, and a second one used"
   T-LABEL
   s" foreign/out" IN-ROOT$ GOT IO-CAP FS:READ-ALL {: gotu:n :}
   GOT gotu >str s" new bytes" T$=
   s" foreign" IN-ROOT$ STAGES-IN 1 T=
   STAGE$ s" f" GOT FS:JOIN-PATH GOT swap >str FS:TRY-LSTAT TFALSE
   s" another user's stages are not reclaimed" T-LABEL
   s" other" IN-ROOT$ STAGES-IN 2 T=
   s" a stage that is another user's once locked is not reclaimed" T-LABEL
   s" late" IN-ROOT$ STAGES-IN 1 T=
   s" a create of f that fails leaves no stage and the old bytes" T-LABEL
   s" full" IN-ROOT$ STAGES-IN 0 T=
   s" full/out" IN-ROOT$ HOLDS-OLD
   s" other/.habu-stage-0000000a" IN-ROOT$ FS:MODE-PRIVATE-DIR FS:CHMOD-MODE ;

public

: ATOMIC-FAULTS-TEST-MAIN ( -- )
   T-RESET
   SETUP
   FAULTS-CASE
   FILE-FAULTS-CASE
   STAGE-FAULTS-CASE
   FS:CLEANUP-RUN
   T-REPORT
   s" fs-atomic-faults: ok" type cr ;

;package

ATOMIC-FAULTS-TEST:ATOMIC-FAULTS-TEST-MAIN
